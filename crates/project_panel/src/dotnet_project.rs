use std::{
    collections::HashSet,
    path::{Component, Path, PathBuf},
};

use anyhow::{Context as _, Result, ensure};
use globset::{GlobBuilder, GlobMatcher};
use quick_xml::{
    Reader, XmlVersion,
    escape::escape,
    events::{BytesStart, Event},
};
use util::paths::SanitizedPath;

#[derive(Clone, Debug, PartialEq, Eq)]
pub(crate) struct SolutionProject {
    pub(crate) name: String,
    pub(crate) path: PathBuf,
}

pub(crate) fn solution_projects(path: &Path, source: &str) -> Result<Vec<SolutionProject>> {
    let mut projects = Vec::new();
    let mut seen = HashSet::new();
    let mut add_project = |name: Option<&str>, include: &str| {
        let Some(project_path) = resolve_solution_path(path, include) else {
            return;
        };
        if !project_path
            .extension()
            .and_then(|extension| extension.to_str())
            .is_some_and(|extension| extension.to_ascii_lowercase().ends_with("proj"))
            || !seen.insert(path_key(&project_path))
        {
            return;
        }
        let name = name.unwrap_or_else(|| {
            project_path
                .file_stem()
                .and_then(|name| name.to_str())
                .unwrap_or_default()
        });
        projects.push(SolutionProject {
            name: name.to_owned(),
            path: project_path,
        });
    };

    if path
        .extension()
        .is_some_and(|extension| extension.eq_ignore_ascii_case("slnx"))
    {
        for_each_element(source, "Solution", |event, parents| {
            if event.local_name().as_ref() == b"Project"
                && parents.first().is_some_and(|name| name == "Solution")
                && parents.iter().skip(1).all(|name| name == "Folder")
                && let Some(include) = attribute(event, "Path")?
            {
                add_project(attribute(event, "DisplayName")?.as_deref(), &include);
            }
            Ok(())
        })?;
    } else {
        for line in source.trim_start_matches('\u{feff}').lines() {
            let Some((_, fields)) = line
                .trim_start()
                .strip_prefix("Project(")
                .and_then(|line| line.split_once('='))
            else {
                continue;
            };
            let Some((name, fields)) = sln_quoted_field(fields) else {
                continue;
            };
            let Some((include, _)) = fields
                .trim_start()
                .strip_prefix(',')
                .and_then(sln_quoted_field)
            else {
                continue;
            };
            add_project(Some(&name), &include);
        }
    }
    Ok(projects)
}

fn sln_quoted_field(input: &str) -> Option<(String, &str)> {
    let mut rest = input.trim_start().strip_prefix('"')?;
    let mut result = String::new();
    loop {
        let (field, following) = rest.split_once('"')?;
        result.push_str(field);
        if let Some(escaped) = following.strip_prefix('"') {
            result.push('"');
            rest = escaped;
        } else {
            return Some((result, following));
        }
    }
}

pub(crate) struct DotnetProject {
    pub(crate) legacy: bool,
    pub(crate) references: Vec<String>,
    pub(crate) assembly_references: Vec<String>,
    pub(crate) package_references: Vec<String>,
    included_directories: HashSet<String>,
    literal_items: HashSet<(bool, String)>,
    item_rules: Vec<ItemRule>,
    has_removals: bool,
    root: XmlRoot,
}

struct ItemRule {
    kind: String,
    path: ItemPattern,
    operation: ItemOperation,
}

enum ItemOperation {
    Include(Vec<ItemPattern>),
    Remove,
}

enum ItemPattern {
    Literal(String),
    Glob(GlobMatcher),
}

impl ItemPattern {
    fn parse(value: &str) -> Option<Self> {
        if is_dynamic_path(value) {
            return None;
        }
        let normalized = normalize_item_path(value);
        if !normalized.contains(['*', '?']) {
            return Some(Self::Literal(path_match_key(msbuild_unescape(&normalized))));
        }
        let mut pattern = String::new();
        let mut remaining = normalized.as_str();
        while let Some(character) = remaining.chars().next() {
            if let Some((escaped, tail)) = msbuild_escape_at_start(remaining) {
                push_glob_literal(&mut pattern, escaped);
                remaining = tail;
            } else {
                if matches!(character, '*' | '?') {
                    pattern.push(character);
                } else {
                    push_glob_literal(&mut pattern, character);
                }
                remaining = &remaining[character.len_utf8()..];
            }
        }
        let glob = GlobBuilder::new(&pattern)
            .literal_separator(true)
            .backslash_escape(true)
            .case_insensitive(cfg!(windows))
            .build()
            .ok()?;
        Some(Self::Glob(glob.compile_matcher()))
    }

    fn matches(&self, path: &str, key: &str) -> bool {
        match self {
            Self::Literal(pattern) => pattern == key,
            Self::Glob(pattern) => pattern.is_match(path),
        }
    }
}

fn push_glob_literal(output: &mut String, character: char) {
    if matches!(character, '\\' | '*' | '?' | '[' | ']' | '{' | '}') {
        output.push('\\');
    }
    output.push(character);
}

impl DotnetProject {
    /// Checks items declared directly by the project, without evaluating MSBuild conditions or imports.
    pub(crate) fn includes_path(&self, project_relative_path: &Path) -> bool {
        self.includes_item(project_relative_path, false)
    }

    pub(crate) fn includes_folder(&self, project_relative_path: &Path) -> bool {
        self.included_directories
            .contains(&path_key(project_relative_path))
            || self.includes_item(project_relative_path, true)
    }

    pub(super) fn removes_sdk_item(&self, relative: &Path, is_directory: bool) -> bool {
        let path = normalize_item_path(&relative.to_string_lossy());
        let key = path_match_key(path.clone());
        let item_kind = default_file_item(relative);
        let default_excluded = path.split('/').next().is_some_and(|component| {
            matches!(component.to_ascii_lowercase().as_str(), "bin" | "obj")
        });
        if is_directory {
            let directory = format!("{path}/");
            return default_excluded
                || self.item_rules.iter().any(|rule| {
                    rule.kind == "None"
                        && matches!(rule.operation, ItemOperation::Remove)
                        && (rule.path.matches(&path, &key) || rule.path.matches(&directory, &key))
                });
        }

        let mut includes = !default_excluded;
        for rule in &self.item_rules {
            if rule.kind != item_kind || !rule.path.matches(&path, &key) {
                continue;
            }
            match &rule.operation {
                ItemOperation::Include(excludes) => {
                    includes |= !excludes.iter().any(|exclude| exclude.matches(&path, &key));
                }
                ItemOperation::Remove => includes = false,
            }
        }
        !includes
    }

    fn includes_item(&self, path: &Path, folder: bool) -> bool {
        let Some(path) = path.to_str() else {
            return false;
        };
        let path = normalize_item_path(path);
        let key = path_match_key(path.clone());
        if !self.has_removals && self.literal_items.contains(&(folder, key.clone())) {
            return true;
        }

        let mut included_types = HashSet::new();
        for rule in &self.item_rules {
            if (rule.kind == "Folder") != folder || !rule.path.matches(&path, &key) {
                continue;
            }
            match &rule.operation {
                ItemOperation::Include(excludes) => {
                    if !excludes.iter().any(|exclude| exclude.matches(&path, &key)) {
                        included_types.insert(&rule.kind);
                    }
                }
                ItemOperation::Remove => {
                    included_types.remove(&rule.kind);
                }
            }
        }
        !included_types.is_empty()
    }
}

pub(crate) fn parse_project(source: &str) -> Result<DotnetProject> {
    let mut legacy = true;
    let mut references = Vec::new();
    let mut assembly_references = Vec::new();
    let mut package_references = Vec::new();
    let mut all_literal_paths = HashSet::new();
    let mut literal_items = HashSet::new();
    let mut item_rules = Vec::new();
    let mut has_removals = false;

    let root = for_each_element(source, "Project", |element, parents| {
        let local_name = element.local_name();
        let name = std::str::from_utf8(local_name.as_ref())?;
        if (parents.is_empty() || parents.len() == 1 && name == "Import")
            && attribute(element, "Sdk")?.is_some_and(|sdk| !sdk.trim().is_empty())
            || parents.len() == 1 && name == "Sdk"
        {
            legacy = false;
        }
        if parents.last().is_none_or(|parent| parent != "ItemGroup")
            || parents.iter().any(|parent| parent == "Target")
        {
            return Ok(());
        }

        let include = attribute(element, "Include")?;
        let destination = match name {
            "ProjectReference" => Some(&mut references),
            "Reference" => Some(&mut assembly_references),
            "PackageReference" => Some(&mut package_references),
            _ => None,
        };
        if let Some(destination) = destination {
            destination.extend(item_specs(include.as_deref()).map(str::to_owned));
            return Ok(());
        }
        if !is_file_item(name) {
            return Ok(());
        }

        let excludes = attribute(element, "Exclude")?;
        for path in item_specs(include.as_deref()) {
            let Some(pattern) = ItemPattern::parse(path) else {
                continue;
            };
            let excludes = item_specs(excludes.as_deref())
                .filter_map(ItemPattern::parse)
                .collect::<Vec<_>>();
            if let ItemPattern::Literal(key) = &pattern {
                let folder = name == "Folder";
                all_literal_paths.insert((
                    folder,
                    lexical_path(Path::new(&msbuild_unescape(&path.replace('\\', "/")))),
                ));
                if excludes.is_empty() {
                    literal_items.insert((folder, key.clone()));
                }
            }
            item_rules.push(ItemRule {
                kind: name.into(),
                path: pattern,
                operation: ItemOperation::Include(excludes),
            });
        }
        let remove = attribute(element, "Remove")?;
        for pattern in item_specs(remove.as_deref()).filter_map(ItemPattern::parse) {
            has_removals = true;
            item_rules.push(ItemRule {
                kind: name.into(),
                path: pattern,
                operation: ItemOperation::Remove,
            });
        }
        Ok(())
    })?;

    if !has_removals {
        item_rules.retain(|rule| {
            !matches!((&rule.path, &rule.operation), (ItemPattern::Literal(_), ItemOperation::Include(excludes)) if excludes.is_empty())
        });
    }

    let mut project = DotnetProject {
        legacy,
        references,
        assembly_references,
        package_references,
        included_directories: HashSet::new(),
        literal_items,
        item_rules,
        has_removals,
        root,
    };
    for (folder, path) in all_literal_paths {
        if project.includes_item(&path, folder) {
            project
                .included_directories
                .extend(path.ancestors().skip(1).map(path_key));
        }
    }
    Ok(project)
}

pub(crate) fn add_project_reference(
    source: &str,
    project_path: &Path,
    referenced_path: &Path,
) -> Result<Option<String>> {
    ensure!(
        referenced_path
            .extension()
            .is_some_and(|extension| extension.eq_ignore_ascii_case("csproj")),
        "Choose a C# project file"
    );
    let project = parse_project(source)?;
    let key = path_key(referenced_path);
    ensure!(
        key != path_key(project_path),
        "A project cannot reference itself"
    );
    if project.references.iter().any(|existing| {
        resolve_project_path(project_path, existing).is_some_and(|path| path_key(&path) == key)
    }) {
        return Ok(None);
    }
    let path = relative_path(project_path, referenced_path)?;
    Ok(Some(project.root.insert(
        source,
        &[NewItem {
            kind: "ProjectReference",
            include: project.msbuild_path(&path)?,
            hint_path: None,
        }],
    )))
}

pub(crate) fn add_assembly_reference(
    source: &str,
    project_path: &Path,
    name: &str,
    hint_path: Option<&Path>,
) -> Result<Option<String>> {
    let name = name.trim();
    ensure!(
        !name.is_empty() && !name.chars().any(char::is_control),
        "Enter a valid assembly name"
    );
    let project = parse_project(source)?;
    let assembly_name =
        |value: &str| msbuild_unescape(value.split(',').next().unwrap_or_default().trim());
    if project
        .assembly_references
        .iter()
        .any(|reference| assembly_name(reference).eq_ignore_ascii_case(&assembly_name(name)))
    {
        return Ok(None);
    }
    let hint_path = hint_path
        .map(|hint_path| -> Result<_> {
            project.msbuild_path(&relative_path(project_path, hint_path)?)
        })
        .transpose()?;
    Ok(Some(project.root.insert(
        source,
        &[NewItem {
            kind: "Reference",
            include: msbuild_escape(name),
            hint_path,
        }],
    )))
}

pub(crate) fn include_paths(
    source: &str,
    project_path: &Path,
    paths: &[(PathBuf, bool)],
) -> Result<Option<String>> {
    let project = parse_project(source)?;
    if !project.legacy {
        return Ok(None);
    }

    let mut items = Vec::new();
    let mut seen = HashSet::new();
    for (path, folder) in paths {
        let relative = relative_path(project_path, path)?;
        if relative.as_os_str().is_empty() {
            continue;
        }
        ensure!(
            !relative.is_absolute() && !relative.starts_with(".."),
            "{} is outside the project directory",
            path.display()
        );
        if !seen.insert((*folder, path_key(&relative)))
            || project.includes_item(&relative, *folder)
            || project.includes_item(path, *folder)
        {
            continue;
        }
        let kind = if *folder {
            "Folder"
        } else {
            default_file_item(path)
        };
        let mut include = project.msbuild_path(&relative)?;
        if *folder {
            include.push('\\');
        }
        items.push(NewItem {
            kind,
            include,
            hint_path: None,
        });
    }
    Ok((!items.is_empty()).then(|| project.root.insert(source, &items)))
}

impl DotnetProject {
    fn msbuild_path(&self, path: &Path) -> Result<String> {
        let path = path.to_str().context("The path is not valid UTF-8")?;
        ensure!(
            !path.chars().any(char::is_control),
            "The path contains control characters"
        );
        let path = if self.legacy {
            path.replace('/', "\\")
        } else {
            path.replace('\\', "/")
        };
        Ok(msbuild_escape(&path))
    }
}

struct NewItem {
    kind: &'static str,
    include: String,
    hint_path: Option<String>,
}

struct XmlRoot {
    tag: String,
    close_start: usize,
    empty_end: Option<usize>,
    first_child: Option<usize>,
}

impl XmlRoot {
    fn insert(&self, source: &str, items: &[NewItem]) -> String {
        let newline = if source.contains("\r\n") {
            "\r\n"
        } else {
            "\n"
        };
        let closing_indent = indent_at(source, self.close_start).unwrap_or_default();
        let indent_unit = self
            .first_child
            .and_then(|offset| indent_at(source, offset))
            .and_then(|indent| indent.strip_prefix(closing_indent))
            .filter(|indent| !indent.is_empty())
            .unwrap_or("  ");
        let group_indent = format!("{closing_indent}{indent_unit}");
        let item_indent = format!("{group_indent}{indent_unit}");
        let hint_indent = format!("{item_indent}{indent_unit}");
        let prefix = self
            .tag
            .rsplit_once(':')
            .map_or(String::new(), |(prefix, _)| format!("{prefix}:"));
        let mut new_items = format!("{group_indent}<{prefix}ItemGroup>{newline}");
        for item in items {
            let kind = item.kind;
            let include = escape(item.include.as_str());
            if let Some(hint) = &item.hint_path {
                let hint = escape(hint.as_str());
                new_items.push_str(&format!("{item_indent}<{prefix}{kind} Include=\"{include}\">{newline}{hint_indent}<{prefix}HintPath>{hint}</{prefix}HintPath>{newline}{item_indent}</{prefix}{kind}>{newline}"));
            } else {
                new_items.push_str(&format!(
                    "{item_indent}<{prefix}{kind} Include=\"{include}\" />{newline}"
                ));
            }
        }
        new_items.push_str(&format!("{group_indent}</{prefix}ItemGroup>{newline}"));
        let mut updated =
            String::with_capacity(source.len() + new_items.len() + self.tag.len() + 4);
        if let Some(end) = self.empty_end {
            updated.push_str(source[..self.close_start].trim_end_matches([' ', '\t']));
            updated.push('>');
            updated.push_str(newline);
            updated.push_str(&new_items);
            updated.push_str(closing_indent);
            updated.push_str("</");
            updated.push_str(&self.tag);
            updated.push('>');
            updated.push_str(&source[end..]);
        } else if let Some(indent) = indent_at(source, self.close_start) {
            let line_start = self.close_start - indent.len();
            updated.push_str(&source[..line_start]);
            updated.push_str(&new_items);
            updated.push_str(&source[line_start..]);
        } else {
            updated.push_str(&source[..self.close_start]);
            updated.push_str(newline);
            updated.push_str(&new_items);
            updated.push_str(&source[self.close_start..]);
        }
        updated
    }
}

fn indent_at(source: &str, offset: usize) -> Option<&str> {
    let line_prefix = source.get(..offset)?.rsplit('\n').next()?;
    line_prefix
        .chars()
        .all(|character| matches!(character, ' ' | '\t'))
        .then_some(line_prefix)
}

fn for_each_element(
    source: &str,
    expected_root: &str,
    mut visit: impl FnMut(&BytesStart<'_>, &[String]) -> Result<()>,
) -> Result<XmlRoot> {
    let xml = source.strip_prefix('\u{feff}').unwrap_or(source);
    let prefix_length = source.len() - xml.len();
    let mut reader = Reader::from_str(xml);
    let mut parents = Vec::new();
    let mut root: Option<XmlRoot> = None;
    loop {
        let start = prefix_length + reader.buffer_position() as usize;
        let event = reader.read_event()?;
        let end = prefix_length + reader.buffer_position() as usize;
        match event {
            Event::Start(ref element) | Event::Empty(ref element) => {
                let local_name = element.local_name();
                let name = std::str::from_utf8(local_name.as_ref())?;
                if parents.is_empty() {
                    ensure!(
                        root.is_none() && name == expected_root,
                        "Expected one {expected_root} root element"
                    );
                    let empty = matches!(event, Event::Empty(_));
                    root = Some(XmlRoot {
                        tag: std::str::from_utf8(element.name().as_ref())?.to_owned(),
                        close_start: if empty { end - 2 } else { 0 },
                        empty_end: empty.then_some(end),
                        first_child: None,
                    });
                } else if parents.len() == 1
                    && let Some(root) = &mut root
                {
                    root.first_child.get_or_insert(start);
                }
                visit(element, &parents)?;
                if matches!(event, Event::Start(_)) {
                    parents.push(name.to_owned());
                }
            }
            Event::End(_) => {
                parents.pop().context("Unexpected closing XML tag")?;
                if parents.is_empty()
                    && let Some(root) = &mut root
                {
                    root.close_start = start;
                }
            }
            Event::Eof => break,
            _ => {}
        }
    }
    ensure!(
        parents.is_empty(),
        "The {expected_root} element is not closed"
    );
    root.context(format!("Missing {expected_root} element"))
}

fn attribute(element: &BytesStart<'_>, name: &str) -> Result<Option<String>> {
    element
        .try_get_attribute(name)?
        .map(|value| {
            Ok(value
                .normalized_value(XmlVersion::Implicit1_0)?
                .into_owned())
        })
        .transpose()
}

fn is_file_item(name: &str) -> bool {
    matches!(
        name,
        "Compile"
            | "None"
            | "Content"
            | "EmbeddedResource"
            | "Resource"
            | "AdditionalFiles"
            | "Folder"
            | "Page"
            | "ApplicationDefinition"
            | "SplashScreen"
            | "Analyzer"
            | "EditorConfigFiles"
            | "TypeScriptCompile"
    )
}

fn default_file_item(path: &Path) -> &'static str {
    let extension = path
        .extension()
        .and_then(|extension| extension.to_str())
        .unwrap_or_default();
    if extension.eq_ignore_ascii_case("cs") {
        "Compile"
    } else if extension.eq_ignore_ascii_case("resx") {
        "EmbeddedResource"
    } else {
        "None"
    }
}

fn item_specs(value: Option<&str>) -> impl Iterator<Item = &str> {
    value
        .into_iter()
        .flat_map(|value| value.split(';'))
        .map(str::trim)
        .filter(|entry| !entry.is_empty())
}

fn is_dynamic_path(value: &str) -> bool {
    value.contains("$(") || value.contains("@(") || value.contains("%(")
}

pub(crate) fn resolve_project_path(project_path: &Path, include: &str) -> Option<PathBuf> {
    if is_dynamic_path(include) || include.contains(['*', '?']) {
        return None;
    }
    resolve_solution_path(project_path, &msbuild_unescape(include))
}

fn resolve_solution_path(base_file: &Path, include: &str) -> Option<PathBuf> {
    let include = include.replace('\\', "/");
    let path = base_file.parent()?.join(include);
    Some(lexical_path(&path))
}

fn lexical_path(path: &Path) -> PathBuf {
    let mut normalized = PathBuf::new();
    for component in path.components() {
        match component {
            Component::CurDir => {}
            Component::ParentDir if normalized.file_name().is_some_and(|name| name != "..") => {
                normalized.pop();
            }
            Component::ParentDir if normalized.has_root() => {}
            component => normalized.push(component.as_os_str()),
        }
    }
    normalized
}

pub(super) fn relative_path(project_file: &Path, target: &Path) -> Result<PathBuf> {
    let project_file = SanitizedPath::new(project_file).as_path();
    let base = lexical_path(
        project_file
            .parent()
            .context("The project has no parent directory")?,
    );
    let target = lexical_path(SanitizedPath::new(target).as_path());
    let mut base_components = base.components().peekable();
    let mut target_components = target.components().peekable();
    while let (Some(base), Some(target)) = (base_components.peek(), target_components.peek()) {
        let equal = if cfg!(windows) {
            base.as_os_str()
                .to_string_lossy()
                .eq_ignore_ascii_case(&target.as_os_str().to_string_lossy())
        } else {
            base == target
        };
        if !equal {
            break;
        }
        base_components.next();
        target_components.next();
    }
    if target_components
        .peek()
        .is_some_and(|component| matches!(component, Component::Prefix(_) | Component::RootDir))
    {
        return Ok(target);
    }
    let mut path = PathBuf::new();
    for _ in base_components {
        path.push("..");
    }
    path.extend(target_components);
    Ok(path)
}

pub(super) fn path_key(path: &Path) -> String {
    let path = SanitizedPath::new(path).as_path();
    path_match_key(normalize_item_path(&path.to_string_lossy()))
}

fn path_match_key(path: String) -> String {
    if cfg!(windows) {
        path.to_lowercase()
    } else {
        path
    }
}

fn normalize_item_path(path: &str) -> String {
    lexical_path(Path::new(&path.replace('\\', "/")))
        .to_string_lossy()
        .replace('\\', "/")
}

fn msbuild_escape(value: &str) -> String {
    let mut escaped = String::new();
    for character in value.chars() {
        let escape = match character {
            '%' => "%25",
            '$' => "%24",
            '@' => "%40",
            '\'' => "%27",
            '(' => "%28",
            ')' => "%29",
            ';' => "%3B",
            '?' => "%3F",
            '*' => "%2A",
            other => {
                escaped.push(other);
                continue;
            }
        };
        escaped.push_str(escape);
    }
    escaped
}

fn msbuild_escape_at_start(value: &str) -> Option<(char, &str)> {
    let hex = value.strip_prefix('%')?.get(..2)?;
    let decoded = u8::from_str_radix(hex, 16).ok()?;
    Some((char::from(decoded), value.get(3..)?))
}

fn msbuild_unescape(mut value: &str) -> String {
    let mut decoded = String::new();
    while let Some(character) = value.chars().next() {
        if let Some((character, rest)) = msbuild_escape_at_start(value) {
            decoded.push(character);
            value = rest;
        } else {
            decoded.push(character);
            value = &value[character.len_utf8()..];
        }
    }
    decoded
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn reads_solution_projects_relative_to_the_solution() -> Result<()> {
        let source = r#"
Microsoft Visual Studio Solution File, Format Version 12.00
Project("{TYPE}") = "Application", "code\Application\App.csproj", "{APP}"
EndProject
Project("{FOLDER}") = "Tests", "Tests", "{TESTS}"
EndProject
Project("{TYPE}") = "Library", "code/Library.csproj", "{LIB}"
EndProject
Project("{TYPE}") = "Library", "code/../code/Library.csproj", "{LIB}"
EndProject
"#;
        let root = Path::new("repo");
        let projects = solution_projects(&root.join("App.sln"), source)?;
        assert_eq!(projects.len(), 2);
        assert_eq!(projects[0].name, "Application");
        assert_eq!(projects[1].path, root.join("code").join("Library.csproj"));

        let source = r#"<Solution><Folder Name="/Tests/"><Project Path="Tests&amp;More/App.Tests.csproj"/></Folder></Solution>"#;
        let projects = solution_projects(&root.join("App.slnx"), source)?;
        assert_eq!(
            projects,
            vec![SolutionProject {
                name: "App.Tests".into(),
                path: root.join("Tests&More").join("App.Tests.csproj"),
            }]
        );
        Ok(())
    }

    #[test]
    fn legacy_inclusion_respects_project_items_and_preserves_xml() -> Result<()> {
        let source = concat!(
            "\u{feff}<?xml version=\"1.0\" encoding=\"utf-8\"?>\r\n",
            "<ms:Project xmlns:ms=\"http://schemas.microsoft.com/developer/msbuild/2003\">\r\n",
            "\t<!-- keep this comment -->\r\n",
            "\t<ms:ItemGroup Condition=\"'$(Configuration)'=='Debug'\">\r\n",
            "\t\t<ms:Compile Include=\"Source\\**\\*.cs\" Exclude=\"Source\\Excluded.cs\" />\r\n",
            "\t\t<ms:Compile Remove=\"Source\\Removed.cs\" />\r\n",
            "\t\t<ms:None Include=\"Existing\\Nested\\Existing.txt\" />\r\n",
            "\t</ms:ItemGroup>\r\n</ms:Project>\r\n",
        );
        let root = Path::new("repo");
        let project_path = root.join("App.csproj");
        let project = parse_project(source)?;
        assert!(project.legacy);
        assert!(project.includes_folder(Path::new("Existing")));
        assert!(project.includes_folder(Path::new("Existing/Nested")));
        assert!(!project.includes_folder(Path::new("Missing")));
        assert!(project.includes_path(Path::new("Source/Nested/Included.cs")));
        assert!(!project.includes_path(Path::new("Source/Excluded.cs")));
        assert!(!project.includes_path(Path::new("Source/Removed.cs")));
        let items = [
            (root.join("Source/Nested/Included.cs"), false),
            (root.join("Source/Excluded.cs"), false),
            (root.join("Existing/Nested/Existing.txt"), false),
            (root.join("Assets"), true),
            (root.join("Assets/A&B;.resx"), false),
        ];
        let updated =
            include_paths(source, &project_path, &items)?.context("expected new items")?;
        assert!(updated.starts_with(source.split_once("</ms:Project>").context("closing tag")?.0));
        assert!(updated.contains("<ms:Compile Include=\"Source\\Excluded.cs\" />\r\n"));
        assert!(updated.contains("<ms:Folder Include=\"Assets\\\" />\r\n"));
        assert!(
            updated.contains("<ms:EmbeddedResource Include=\"Assets\\A&amp;B%3B.resx\" />\r\n")
        );
        assert!(!updated.contains("Source\\Nested\\Included.cs"));
        assert!(parse_project(&updated)?.includes_folder(Path::new("Assets")));
        assert_eq!(include_paths(&updated, &project_path, &items)?, None);
        Ok(())
    }

    #[test]
    fn references_use_relative_paths_and_sdk_inclusion_is_untouched() -> Result<()> {
        let source = r#"<Project Sdk="Microsoft.NET.Sdk" />"#;
        let project_path = Path::new("repo/App/App.csproj");
        let target = Path::new("repo/Lib/A&B;.csproj");
        assert!(!parse_project(source)?.legacy);
        assert_eq!(
            include_paths(
                source,
                project_path,
                &[(PathBuf::from("repo/App/A.cs"), false)]
            )?,
            None
        );
        assert!(add_project_reference(source, project_path, project_path).is_err());
        let updated = add_project_reference(source, project_path, target)?
            .context("expected project reference")?;
        assert!(updated.contains("<ProjectReference Include=\"../Lib/A&amp;B%3B.csproj\" />"));
        let project = parse_project(&updated)?;
        assert_eq!(project.references, ["../Lib/A&B%3B.csproj"]);
        assert_eq!(
            resolve_project_path(project_path, &project.references[0]).as_deref(),
            Some(lexical_path(target).as_path())
        );
        assert_eq!(add_project_reference(&updated, project_path, target)?, None);
        let library = Path::new("repo/Bin/A&B.dll");
        let updated = add_assembly_reference(&updated, project_path, "A&B", Some(library))?
            .context("expected assembly reference")?;
        assert!(updated.contains("<Reference Include=\"A&amp;B\">"));
        assert!(updated.contains("<HintPath>../Bin/A&amp;B.dll</HintPath>"));
        assert_eq!(
            add_assembly_reference(&updated, project_path, "A&B", None)?,
            None
        );
        Ok(())
    }
}
