use std::ops::Range;

use language::{BufferSnapshot, CodeLabel, Node, Point, ToOffset as _};
use lsp::{
    CompletionItem, CompletionItemKind, CompletionItemLabelDetails, InsertTextFormat,
    LanguageServerId,
};
use project::{Completion, CompletionGroup, CompletionSource};

const GROUP_KEY: &str = "csharp-postfix";
const MAX_EXPRESSION_BYTES: usize = 4096;

#[derive(Clone, Copy)]
enum Template {
    Variable,
    If,
    Null,
    ForEach,
}

impl Template {
    const ALL: [Self; 4] = [Self::Variable, Self::If, Self::Null, Self::ForEach];

    fn keyword(self) -> &'static str {
        match self {
            Self::Variable => "var",
            Self::If => "if",
            Self::Null => "null",
            Self::ForEach => "foreach",
        }
    }

    fn description(self) -> &'static str {
        match self {
            Self::Variable => "Declare a local variable",
            Self::If => "Wrap in an if statement",
            Self::Null => "Check for null",
            Self::ForEach => "Iterate with foreach",
        }
    }

    fn expand(self, receiver: &str, parenthesize: bool) -> String {
        let mut escaped = String::with_capacity(receiver.len());
        for character in receiver.chars() {
            if matches!(character, '\\' | '$' | '}') {
                escaped.push('\\');
            }
            escaped.push(character);
        }
        match self {
            Self::Variable => format!("var ${{1:value}} = {escaped};$0"),
            Self::If => format!("if ({escaped})\n{{\n\t$0\n}}"),
            Self::Null if parenthesize => format!("if (({escaped}) == null)\n{{\n\t$0\n}}"),
            Self::Null => format!("if ({escaped} == null)\n{{\n\t$0\n}}"),
            Self::ForEach => format!("foreach (var ${{1:item}} in {escaped})\n{{\n\t$0\n}}"),
        }
    }
}

pub(super) fn is_postfix(completion: &Completion) -> bool {
    completion
        .group
        .as_ref()
        .is_some_and(|group| group.key == GROUP_KEY)
}

pub(super) fn completions(buffer: &BufferSnapshot, position: text::Anchor) -> Vec<Completion> {
    let offset = position.to_offset(buffer);
    let prefix_len = buffer
        .reversed_chars_at(offset)
        .take("foreach".len() + 1)
        .take_while(|character| character.is_ascii_alphabetic())
        .count();
    let Some(keyword_start) = offset.checked_sub(prefix_len) else {
        return Vec::new();
    };
    let Some(dot) = keyword_start.checked_sub(1).filter(|dot| *dot > 0) else {
        return Vec::new();
    };
    if prefix_len > "foreach".len()
        || !buffer.contains_str_at(dot, ".")
        || buffer.reversed_chars_at(dot).next() == Some('?')
    {
        return Vec::new();
    }
    let prefix = buffer
        .text_for_range(keyword_start..offset)
        .collect::<String>();
    let templates = Template::ALL
        .into_iter()
        .filter(|template| template.keyword().starts_with(&prefix));
    if templates.clone().next().is_none() {
        return Vec::new();
    }
    let Some(layer) = buffer.syntax_layer_at(dot) else {
        return Vec::new();
    };
    if layer.language.name().as_ref() != "CSharp" {
        return Vec::new();
    }
    let Some(replace_end) = replace_suffix_end(buffer, offset) else {
        return Vec::new();
    };
    let root = layer.node();
    let Some((receiver_range, parenthesize)) = receiver_range(buffer, root, dot, replace_end)
    else {
        return Vec::new();
    };
    let receiver = buffer
        .text_for_range(receiver_range.clone())
        .collect::<String>();
    let replace_range =
        buffer.anchor_before(receiver_range.start)..buffer.anchor_after(replace_end);

    templates
        .map(|template| {
            let keyword = template.keyword();
            let label = format!(".{keyword}");
            Completion {
                replace_range: replace_range.clone(),
                new_text: template.expand(&receiver, parenthesize),
                label: CodeLabel {
                    filter_range: 1..label.len(),
                    text: label.clone(),
                    runs: Vec::new(),
                },
                source: CompletionSource::Lsp {
                    insert_range: None,
                    server_id: LanguageServerId(usize::MAX),
                    resolved: true,
                    lsp_completion: Box::new(CompletionItem {
                        label,
                        filter_text: Some(keyword.into()),
                        kind: Some(CompletionItemKind::SNIPPET),
                        insert_text_format: Some(InsertTextFormat::SNIPPET),
                        label_details: Some(CompletionItemLabelDetails {
                            detail: None,
                            description: Some(template.description().into()),
                        }),
                        ..Default::default()
                    }),
                    lsp_defaults: None,
                },
                match_start: Some(buffer.anchor_before(keyword_start)),
                snippet_deduplication_key: None,
                icon_path: None,
                icon_color: None,
                documentation: None,
                insert_text_mode: None,
                confirm: None,
                group: Some(CompletionGroup {
                    key: GROUP_KEY.into(),
                    label: None,
                }),
            }
        })
        .collect()
}

fn replace_suffix_end(buffer: &BufferSnapshot, offset: usize) -> Option<usize> {
    let mut cursor = offset;
    let mut semicolon = None;
    let mut chars = buffer.chars_at(offset).peekable();
    while let Some(character) = chars.next() {
        match character {
            ' ' | '\t' => {}
            ';' if semicolon.is_none() => semicolon = Some(cursor + 1),
            '\r' | '\n' | '}' => break,
            '/' if chars.peek() == Some(&'/') => break,
            _ => return None,
        }
        cursor += character.len_utf8();
    }
    Some(semicolon.unwrap_or(offset))
}

fn receiver_range(
    buffer: &BufferSnapshot,
    root: Node<'_>,
    dot: usize,
    replace_end: usize,
) -> Option<(Range<usize>, bool)> {
    let at_dot = root.descendant_for_byte_range(dot, dot + 1)?;
    if std::iter::successors(Some(at_dot), Node::parent).any(|node| {
        matches!(
            node.kind(),
            "comment" | "interpolated_string_expression" | "character_literal"
        ) || node.kind().contains("string_literal")
    }) {
        return None;
    }
    let preceding = root.descendant_for_byte_range(dot - 1, dot)?;
    let mut start = None;
    for node in std::iter::successors(Some(preceding), Node::parent) {
        if matches!(
            node.kind(),
            "block" | "global_statement" | "compilation_unit"
        ) {
            break;
        }
        if node.end_byte() > dot
            && matches!(
                node.kind(),
                "argument"
                    | "argument_list"
                    | "bracketed_argument_list"
                    | "initializer_expression"
                    | "variable_declaration"
                    | "arrow_expression_clause"
                    | "interpolation"
                    | "attribute"
                    | "parameter"
                    | "return_statement"
                    | "throw_statement"
                    | "assignment_expression"
            )
        {
            return None;
        }
        let possible_start = node.start_byte();
        if node.is_named()
            && possible_start < dot
            && dot - possible_start <= MAX_EXPRESSION_BYTES
            && node.end_byte() <= replace_end
            && (node.kind().ends_with("_expression")
                || node.kind().ends_with("_literal")
                || matches!(node.kind(), "identifier" | "this" | "base" | "generic_name"))
        {
            start = Some(possible_start);
        }
    }
    let start = start?;
    let row = buffer.offset_to_point(start).row;
    let line_start = buffer.point_to_offset(Point::new(row, 0));
    let prefix = buffer.text_for_range(line_start..start).collect::<String>();
    let prefix = prefix.trim_end();
    if !prefix.is_empty() && !prefix.ends_with(['{', '}', ';']) {
        return None;
    }

    // Validating only the receiver avoids interpreting an incomplete postfix keyword as C# syntax.
    let receiver = buffer.text_for_range(start..dot).collect::<String>();
    let parenthesize = language::with_parser(|parser| {
        parser.set_language(&root.language()).ok()?;
        let source = format!("class C {{ void M() {{ var result = {receiver}; }} }}");
        let tree = parser.parse(&source, None)?;
        let parsed = tree.root_node();
        if parsed.has_error() {
            return None;
        }
        let expression_start = "class C { void M() { var result = ".len();
        let mut expression = parsed
            .descendant_for_byte_range(expression_start, expression_start + receiver.len())?;
        while let Some(parent) = expression
            .parent()
            .filter(|parent| parent.byte_range() == expression.byte_range())
        {
            expression = parent;
        }
        Some(matches!(
            expression.kind(),
            "binary_expression"
                | "conditional_expression"
                | "lambda_expression"
                | "query_expression"
                | "switch_expression"
        ))
    })?;
    Some((start..dot, parenthesize))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn postfix_snippets_preserve_dollars_backslashes_and_braces() {
        let receiver = r#"Get($"{{{name}}}\path\$0")"#;
        let snippet = snippet::Snippet::parse(&Template::Variable.expand(receiver, false))
            .expect("valid postfix snippet");
        assert_eq!(snippet.text, format!("var value = {receiver};"));
        assert_eq!(snippet.tabstops.len(), 2);
    }
}
