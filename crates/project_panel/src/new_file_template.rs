use fs::Fs;
use futures::StreamExt as _;
use quick_xml::{Reader, escape::unescape, events::Event};
use std::path::{Path, PathBuf};
use unicode_general_category::{GeneralCategory, get_general_category};
use util::ResultExt as _;

#[derive(Clone, Copy, Debug)]
pub(crate) enum CSharpTemplate {
    Class,
    Interface,
    Enum,
    UnityScript,
}

impl CSharpTemplate {
    pub(crate) fn is_valid_file_stem(stem: &str) -> bool {
        is_identifier(stem)
    }

    pub(crate) async fn contents(self, fs: &dyn Fs, path: &Path, worktree_root: &Path) -> String {
        let namespace = match path.parent() {
            Some(directory) => match directory_namespace(fs, directory).await {
                Some(namespace) => namespace,
                None => project_namespace(fs, directory, worktree_root)
                    .await
                    .unwrap_or(Namespace::Global),
            },
            None => Namespace::Global,
        };
        let stem = path
            .file_stem()
            .and_then(|stem| stem.to_str())
            .unwrap_or_default();
        self.render(stem, namespace)
    }

    fn render(self, stem: &str, namespace: Namespace) -> String {
        let name = escape_identifier(stem);
        let declaration = match self {
            Self::Class => format!("public class {name}"),
            Self::Interface => format!("public interface {name}"),
            Self::Enum => format!("public enum {name}"),
            Self::UnityScript => format!("public class {name} : global::UnityEngine.MonoBehaviour"),
        };
        match namespace {
            Namespace::Global => format!("{declaration}\n{{\n}}\n"),
            Namespace::Named {
                name,
                style: NamespaceStyle::FileScoped,
            } => format!("namespace {name};\n\n{declaration}\n{{\n}}\n"),
            Namespace::Named {
                name,
                style: NamespaceStyle::Block,
            } => format!("namespace {name}\n{{\n    {declaration}\n    {{\n    }}\n}}\n"),
        }
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum NamespaceStyle {
    FileScoped,
    Block,
}

#[derive(Debug, PartialEq, Eq)]
enum Namespace {
    Global,
    Named { name: String, style: NamespaceStyle },
}

fn merge_namespace(candidate: &mut Option<Namespace>, namespace: Namespace) -> Option<()> {
    match (candidate.as_mut(), namespace) {
        (None, namespace) => *candidate = Some(namespace),
        (Some(Namespace::Global), Namespace::Global) => {}
        (
            Some(Namespace::Named { name, style }),
            Namespace::Named {
                name: other_name,
                style: other_style,
            },
        ) if *name == other_name => {
            if *style != other_style {
                *style = NamespaceStyle::Block;
            }
        }
        _ => return None,
    }
    Some(())
}

async fn files_with_extension(
    fs: &dyn Fs,
    directory: &Path,
    extension: &str,
) -> Option<Vec<PathBuf>> {
    if !fs.is_dir(directory).await {
        return Some(Vec::new());
    }
    let mut files = Vec::new();
    let mut entries = fs.read_dir(directory).await.log_err()?;
    while let Some(entry) = entries.next().await {
        let path = entry.log_err()?;
        if path
            .extension()
            .is_some_and(|candidate| candidate.eq_ignore_ascii_case(extension))
            && fs.is_file(&path).await
        {
            files.push(path);
        }
    }
    Some(files)
}

async fn directory_namespace(fs: &dyn Fs, directory: &Path) -> Option<Namespace> {
    let mut candidate = None;
    for path in files_with_extension(fs, directory, "cs").await? {
        let source = fs.load(&path).await.log_err()?;
        if let Some(namespace) = source_namespace(&source)? {
            merge_namespace(&mut candidate, namespace)?;
        }
    }
    candidate
}

async fn project_namespace(
    fs: &dyn Fs,
    directory: &Path,
    worktree_root: &Path,
) -> Option<Namespace> {
    for ancestor in directory.ancestors() {
        ancestor.strip_prefix(worktree_root).ok()?;
        let mut candidate = None;
        for path in files_with_extension(fs, ancestor, "csproj").await? {
            let source = fs.load(&path).await.log_err()?;
            let root_namespace = project_root_namespace(&source)?;
            let mut name = qualified_identifier(root_namespace.trim().split('.'))?;
            for component in directory.strip_prefix(ancestor).ok()?.components() {
                let component = component.as_os_str().to_str()?;
                if !is_identifier(component) {
                    return None;
                }
                name.push('.');
                name.push_str(&escape_identifier(component));
            }
            merge_namespace(
                &mut candidate,
                Namespace::Named {
                    name,
                    style: NamespaceStyle::Block,
                },
            )?;
        }
        if candidate.is_some() {
            return candidate;
        }
    }
    None
}

fn project_root_namespace(source: &str) -> Option<String> {
    let mut reader = Reader::from_str(source);
    let mut namespace = None;
    let mut depth = 0usize;
    let mut property_group = false;
    let mut conditional_group = false;
    loop {
        match reader.read_event().ok()? {
            Event::Start(element) => {
                depth += 1;
                let name = element.local_name();
                match depth {
                    1 if name.as_ref() != b"Project" => return None,
                    2 => {
                        property_group = name.as_ref() == b"PropertyGroup";
                        conditional_group = element.try_get_attribute("Condition").ok()?.is_some();
                    }
                    3 if property_group && name.as_ref() == b"RootNamespace" => {
                        if conditional_group
                            || element.try_get_attribute("Condition").ok()?.is_some()
                        {
                            return None;
                        }
                        let value = reader.read_text(element.name()).ok()?.decode().ok()?;
                        let value = unescape(value.trim()).ok()?;
                        if namespace
                            .as_deref()
                            .is_some_and(|previous| previous != value)
                        {
                            return None;
                        }
                        namespace = Some(value.into_owned());
                        depth -= 1;
                    }
                    _ => {}
                }
            }
            Event::Empty(element)
                if depth == 2
                    && property_group
                    && element.local_name().as_ref() == b"RootNamespace" =>
            {
                return None;
            }
            Event::End(_) => depth = depth.checked_sub(1)?,
            Event::Eof => return (depth == 0).then_some(namespace).flatten(),
            _ => {}
        }
    }
}

struct NamespaceScope {
    name: String,
    depth: usize,
    has_nested_namespace: bool,
    has_type: bool,
}

fn source_namespace(source: &str) -> Option<Option<Namespace>> {
    let mut tokens = CSharpTokens(source).peekable();
    let mut namespace = None;
    let mut scopes = Vec::<NamespaceScope>::new();
    let mut depth = 0;
    let mut has_global_type = false;

    while let Some(token) = tokens.next() {
        match token {
            "namespace" if depth == scopes.last().map_or(0, |scope| scope.depth) => {
                let identifier = tokens.next()?;
                let mut segments = vec![identifier];
                while tokens.next_if_eq(&".").is_some() {
                    segments.push(tokens.next()?);
                }
                let mut name = qualified_identifier(segments)?;
                match tokens.next()? {
                    ";" if scopes.is_empty() => {
                        scopes.push(NamespaceScope {
                            name,
                            depth,
                            has_nested_namespace: false,
                            has_type: false,
                        });
                    }
                    "{" => {
                        if let Some(parent) = scopes.last_mut() {
                            parent.has_nested_namespace = true;
                            name = format!("{}.{name}", parent.name);
                        }
                        depth += 1;
                        scopes.push(NamespaceScope {
                            name,
                            depth,
                            has_nested_namespace: false,
                            has_type: false,
                        });
                    }
                    _ => return None,
                }
            }
            "{" => depth += 1,
            "}" => {
                if scopes.last().is_some_and(|scope| scope.depth == depth) {
                    let scope = scopes.pop()?;
                    if !scope.has_nested_namespace || scope.has_type {
                        merge_namespace(
                            &mut namespace,
                            Namespace::Named {
                                name: scope.name,
                                style: NamespaceStyle::Block,
                            },
                        )?;
                    }
                }
                depth = depth.checked_sub(1)?;
            }
            token
                if depth == scopes.last().map_or(0, |scope| scope.depth)
                    && (matches!(
                        token,
                        "class" | "struct" | "interface" | "enum" | "delegate"
                    ) || token == "record"
                        && tokens.peek().is_some_and(|token| {
                            is_identifier(token.strip_prefix('@').unwrap_or(token))
                        })) =>
            {
                if let Some(scope) = scopes.last_mut() {
                    scope.has_type = true;
                } else {
                    has_global_type = true;
                }
            }
            _ => {}
        }
    }
    if depth != 0 {
        return None;
    }
    if let Some(scope) = scopes.pop() {
        if scope.has_nested_namespace {
            return None;
        }
        merge_namespace(
            &mut namespace,
            Namespace::Named {
                name: scope.name,
                style: NamespaceStyle::FileScoped,
            },
        )?;
    }
    if has_global_type {
        merge_namespace(&mut namespace, Namespace::Global)?;
    }
    Some(namespace)
}

struct CSharpTokens<'a>(&'a str);

impl<'a> Iterator for CSharpTokens<'a> {
    type Item = &'a str;

    fn next(&mut self) -> Option<Self::Item> {
        self.0 = self.0.trim_start_matches(|character: char| {
            character.is_whitespace() || character == '\u{feff}'
        });
        while self.0.starts_with("//") || self.0.starts_with("/*") || self.0.starts_with('#') {
            self.0 = if let Some(comment) = self.0.strip_prefix("/*") {
                comment
                    .split_once("*/")
                    .map_or("", |(_, remaining)| remaining)
            } else {
                self.0
                    .split_once(['\r', '\n'])
                    .map_or("", |(_, remaining)| remaining)
            }
            .trim_start();
        }
        let source = self.0;
        let first = source.chars().next()?;
        let raw_string = source.trim_start_matches('$');
        if raw_string.starts_with("\"\"\"") {
            let delimiter_length = raw_string.bytes().take_while(|byte| *byte == b'"').count();
            let delimiter = &raw_string[..delimiter_length];
            self.0 = raw_string[delimiter_length..]
                .split_once(delimiter)
                .map_or("", |(_, remaining)| remaining);
            return Some("<literal>");
        }
        for prefix in ["@$", "$@", "@", ""] {
            if let Some(quoted) = source
                .strip_prefix(prefix)
                .and_then(|text| text.strip_prefix('"'))
            {
                self.0 = if prefix.contains('@') {
                    skip_verbatim_string(quoted)
                } else {
                    skip_quoted_literal(quoted, '"')
                };
                return Some("<literal>");
            }
        }
        if let Some(quoted) = source.strip_prefix('\'') {
            self.0 = skip_quoted_literal(quoted, '\'');
            return Some("<literal>");
        }
        let length = if is_identifier_start(first) || first == '@' {
            source[first.len_utf8()..]
                .find(|character| !is_identifier_continue(character))
                .map_or(source.len(), |index| first.len_utf8() + index)
        } else {
            first.len_utf8()
        };
        let (token, remaining) = source.split_at(length);
        self.0 = remaining;
        Some(token)
    }
}

fn skip_verbatim_string(mut source: &str) -> &str {
    while let Some((_, remaining)) = source.split_once('"') {
        match remaining.strip_prefix('"') {
            Some(escaped) => source = escaped,
            None => return remaining,
        }
    }
    ""
}

fn skip_quoted_literal(source: &str, quote: char) -> &str {
    let mut escaped = false;
    for (index, character) in source.char_indices() {
        if !escaped && character == quote {
            return &source[index + character.len_utf8()..];
        }
        escaped = !escaped && character == '\\';
    }
    ""
}

fn qualified_identifier<'a>(segments: impl IntoIterator<Item = &'a str>) -> Option<String> {
    let mut name = String::new();
    for segment in segments {
        let segment = segment.strip_prefix('@').unwrap_or(segment);
        if !is_identifier(segment) {
            return None;
        }
        if !name.is_empty() {
            name.push('.');
        }
        name.push_str(&escape_identifier(segment));
    }
    Some(name)
}

fn is_identifier(name: &str) -> bool {
    let mut characters = name.chars();
    characters.next().is_some_and(is_identifier_start) && characters.all(is_identifier_continue)
}

fn is_identifier_start(character: char) -> bool {
    character == '_'
        || matches!(
            get_general_category(character),
            GeneralCategory::UppercaseLetter
                | GeneralCategory::LowercaseLetter
                | GeneralCategory::TitlecaseLetter
                | GeneralCategory::ModifierLetter
                | GeneralCategory::OtherLetter
                | GeneralCategory::LetterNumber
        )
}

fn is_identifier_continue(character: char) -> bool {
    is_identifier_start(character)
        || matches!(
            get_general_category(character),
            GeneralCategory::NonspacingMark
                | GeneralCategory::SpacingMark
                | GeneralCategory::DecimalNumber
                | GeneralCategory::ConnectorPunctuation
                | GeneralCategory::Format
        )
}

fn escape_identifier(name: &str) -> std::borrow::Cow<'_, str> {
    const KEYWORDS: &str = "abstract as base bool break byte case catch char checked class const \
        continue decimal default delegate do double else enum event explicit extern false finally \
        fixed float for foreach goto if implicit in int interface internal is lock long namespace \
        new null object operator out override params private protected public readonly ref return \
        sbyte sealed short sizeof stackalloc static string struct switch this throw true try typeof \
        uint ulong unchecked unsafe ushort using virtual void volatile while";

    if KEYWORDS
        .split_ascii_whitespace()
        .any(|keyword| keyword == name)
    {
        format!("@{name}").into()
    } else {
        name.into()
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn infers_namespace_style_from_source() {
        let file_scoped = r####"
            /* namespace Comment; */
            #nullable enable
            namespace Game /* data */ . Inventory;
            public class Existing
            {
                const string Example = """
                    }
                    namespace Sample;
                    """;
            }
        "####;
        assert_eq!(
            source_namespace(file_scoped),
            Some(Some(Namespace::Named {
                name: "Game.Inventory".into(),
                style: NamespaceStyle::FileScoped,
            }))
        );
        assert_eq!(
            source_namespace("namespace Game { namespace Inventory { public record Item; } }"),
            Some(Some(Namespace::Named {
                name: "Game.Inventory".into(),
                style: NamespaceStyle::Block,
            }))
        );
        assert_eq!(source_namespace("// namespace Comment;"), Some(None));
        assert_eq!(
            source_namespace("global using System; [assembly: CLSCompliant(true)]"),
            Some(None)
        );
        assert_eq!(
            source_namespace("public class Existing {}"),
            Some(Some(Namespace::Global))
        );
        assert_eq!(source_namespace("namespace One {} namespace Two {}"), None);
        assert_eq!(
            source_namespace("namespace One {} public record Global;"),
            None
        );
    }

    #[test]
    fn reads_unconditional_project_root_namespace() {
        let project = r#"<Project Sdk="Microsoft.NET.Sdk">
            <!-- <RootNamespace>Ignored</RootNamespace> -->
            <PropertyGroup>
                <RootNamespace> Game&#46;Editor </RootNamespace>
            </PropertyGroup>
        </Project>"#;
        assert_eq!(
            project_root_namespace(project).as_deref(),
            Some("Game.Editor")
        );
        let project = r#"<Project>
            <PropertyGroup Condition="'$(Configuration)' == 'Debug'">
                <RootNamespace>Game.Debug</RootNamespace>
            </PropertyGroup>
        </Project>"#;
        assert_eq!(project_root_namespace(project), None);
    }
}
