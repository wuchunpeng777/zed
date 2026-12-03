use std::ops::Range;

use language::{BufferSnapshot, Node};

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub(super) enum ReferenceAccess {
    Read,
    Write,
    ReadWrite,
    Unknown,
}

pub(super) fn classify(buffer: &BufferSnapshot, reference_range: Range<usize>) -> ReferenceAccess {
    let Some(layer) = buffer.syntax_layer_at(reference_range.start) else {
        return ReferenceAccess::Unknown;
    };
    if layer.language.name().as_ref() != "CSharp" || reference_range.is_empty() {
        return ReferenceAccess::Unknown;
    }
    let root = layer.node();
    let Some(node) =
        root.named_descendant_for_byte_range(reference_range.start, reference_range.end)
    else {
        return ReferenceAccess::Unknown;
    };
    classify_node(node, |node, expected| {
        node.byte_range().len() == expected.len()
            && buffer.contains_str_at(node.start_byte(), expected)
    })
}

fn classify_node(
    mut node: Node<'_>,
    text_matches: impl Fn(Node<'_>, &str) -> bool,
) -> ReferenceAccess {
    use ReferenceAccess::*;

    if !matches!(
        node.kind(),
        "identifier" | "generic_name" | "element_access_expression" | "element_binding_expression"
    ) {
        return Unknown;
    }

    while let Some(parent) = node.parent() {
        if parent.is_error()
            || parent.child_by_field_name("type") == Some(node)
            || parent.child_by_field_name("returns") == Some(node)
        {
            return Unknown;
        }
        let is_field = |field| parent.child_by_field_name(field) == Some(node);
        let has_token = |token| {
            let mut cursor = parent.walk();
            parent
                .children(&mut cursor)
                .any(|child| !child.is_named() && child.kind() == token)
        };
        match parent.kind() {
            "assignment_expression" => {
                return if !is_field("left")
                    || parent
                        .child_by_field_name("right")
                        .is_some_and(|right| right.kind() == "initializer_expression")
                {
                    // A nested object initializer reads the existing instance through its getter.
                    Read
                } else {
                    match parent
                        .child_by_field_name("operator")
                        .map(|token| token.kind())
                    {
                        Some("=") => Write,
                        Some(_) => ReadWrite,
                        None => Unknown,
                    }
                };
            }
            "with_initializer" => {
                return if parent.named_child(0) == Some(node) {
                    Write
                } else {
                    Read
                };
            }
            "prefix_unary_expression" | "postfix_unary_expression" => {
                if has_token("++") || has_token("--") {
                    return ReadWrite;
                }
                if has_token("&") {
                    return Unknown;
                }
                if parent.kind() != "postfix_unary_expression" || !has_token("!") {
                    return Read;
                }
            }
            "argument" if is_field("name") => return Unknown,
            "argument" => {
                if parent
                    .parent()
                    .is_none_or(|parameters| parameters.kind() != "tuple_expression")
                {
                    if parent
                        .parent()
                        .and_then(|parameters| parameters.parent())
                        .filter(|invocation| invocation.kind() == "invocation_expression")
                        .and_then(|invocation| invocation.child_by_field_name("function"))
                        .is_some_and(|function| {
                            function.kind() == "identifier" && text_matches(function, "nameof")
                        })
                    {
                        return Unknown;
                    }
                    return if has_token("out") {
                        Write
                    } else if has_token("ref") {
                        ReadWrite
                    } else {
                        Read
                    };
                }
            }
            "member_access_expression" | "member_binding_expression" if !is_field("name") => {
                return Read;
            }
            "conditional_access_expression" if is_field("condition") => return Read,
            "element_access_expression" => return Read,
            "as_expression" if is_field("right") => return Unknown,
            "declaration_pattern" if is_field("name") => return Write,
            "foreach_statement" => return if is_field("left") { Write } else { Read },
            "variable_declarator" if is_field("name") || node.kind() == "tuple_pattern" => {
                return if has_token("=") { Write } else { Unknown };
            }
            "variable_declarator" => return Read,
            "ref_expression" => return Unknown,
            "parenthesized_expression"
            | "member_access_expression"
            | "member_binding_expression"
            | "conditional_access_expression"
            | "tuple_expression"
            | "tuple_pattern"
            | "declaration_expression"
            | "qualified_name"
            | "alias_qualified_name"
            | "generic_name" => {}
            kind if kind.ends_with("_expression")
                || matches!(
                    kind,
                    "return_statement"
                        | "yield_statement"
                        | "while_statement"
                        | "if_statement"
                        | "do_statement"
                        | "for_statement"
                        | "switch_statement"
                        | "lock_statement"
                        | "using_statement"
                        | "equals_value_clause"
                        | "subpattern"
                        | "constant_pattern"
                        | "interpolation"
                        | "where_clause"
                        | "select_clause"
                        | "orderby_clause"
                ) =>
            {
                return Read;
            }
            _ => return Unknown,
        }
        node = parent;
    }
    Unknown
}
