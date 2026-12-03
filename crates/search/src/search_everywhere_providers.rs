use fuzzy::StringMatchCandidate;
use fuzzy_nucleo::{MaxResults, PathMatchOptions};
use gpui::{App, Entity, Task};
use project::lsp_store::SymbolLocation;
use project::{Candidates, PathMatchCandidateSet, Project, ProjectPath, Symbol, WorktreeId};
use settings::SettingsStore;
use std::{sync::atomic::AtomicBool, time::Duration};
use util::{
    paths::PathStyle,
    rel_path::{RelPath, RelPathBuf},
};
use workspace::Workspace;

mod document_symbols;
mod text;

pub(crate) use document_symbols::{DocumentSymbolMatch, search_document_symbols};
pub(crate) use text::{TextMatch, search_text};

const MAX_MATCHES: usize = 30;
const MAX_RECENT_FILES: usize = 15;
const SYMBOL_SEARCH_DELAY: Duration = Duration::from_millis(150);

#[derive(Clone)]
pub(crate) struct FileMatch {
    pub(crate) project_path: ProjectPath,
    pub(crate) label: String,
    pub(crate) description: String,
    pub(crate) positions: Vec<usize>,
}

pub(crate) struct SymbolMatch {
    pub(crate) symbol: Symbol,
    pub(crate) description: String,
    pub(crate) positions: Vec<usize>,
}

impl FileMatch {
    fn new(
        project_path: ProjectPath,
        display_path: &RelPath,
        path_style: PathStyle,
        positions: Vec<usize>,
    ) -> Option<Self> {
        let file_name = display_path.file_name()?;
        let file_name_start = display_path.as_unix_str().len() - file_name.len();
        Some(Self {
            project_path,
            label: file_name.to_owned(),
            description: display_path.parent().map_or_else(String::new, |parent| {
                parent.display(path_style).into_owned()
            }),
            positions: positions
                .into_iter()
                .filter_map(|position| position.checked_sub(file_name_start))
                .collect(),
        })
    }
}

fn include_file_root_name(project: &Project, cx: &App) -> bool {
    let hide_root = cx
        .global::<SettingsStore>()
        .merged_settings()
        .project_panel
        .as_ref()
        .and_then(|settings| settings.hide_root)
        .unwrap_or_default();
    !hide_root
        || project
            .visible_worktrees(cx)
            .filter(|worktree| !worktree.read(cx).is_single_file())
            .nth(1)
            .is_some()
}

fn project_display_path(
    project: &Project,
    project_path: &ProjectPath,
    include_root_name: bool,
    cx: &App,
) -> RelPathBuf {
    if let Some(worktree) = project.worktree_for_id(project_path.worktree_id, cx) {
        let worktree = worktree.read(cx);
        if include_root_name || worktree.is_single_file() {
            return worktree.root_name().join(&project_path.path);
        }
    }
    project_path.path.to_rel_path_buf()
}

pub(crate) fn recent_files(workspace: &Workspace, cx: &App) -> Vec<FileMatch> {
    let project = workspace.project().read(cx);
    let path_style = project.path_style(cx);
    let include_root_name = include_file_root_name(project, cx);

    workspace
        .recent_navigation_history_iter(cx)
        .filter_map(|(project_path, _)| {
            let display_path = project_display_path(project, &project_path, include_root_name, cx);
            FileMatch::new(project_path, &display_path, path_style, Vec::new())
        })
        .take(MAX_RECENT_FILES)
        .collect()
}

pub(crate) fn search_files(
    project: &Entity<Project>,
    query: &str,
    relative_to: Option<ProjectPath>,
    cx: &App,
) -> Task<Vec<FileMatch>> {
    if query.is_empty() {
        return Task::ready(Vec::new());
    }

    let project = project.read(cx);
    let worktree_store = project.worktree_store();
    let worktrees = worktree_store
        .read(cx)
        .visible_worktrees_and_single_files(cx)
        .map(|worktree| worktree.read(cx))
        .collect::<Vec<_>>();
    let include_root_name = include_file_root_name(project, cx);
    let single_file_worktrees = worktrees
        .iter()
        .filter(|worktree| worktree.is_single_file())
        .map(|worktree| worktree.id())
        .collect::<Vec<_>>();
    let candidate_sets = worktrees
        .into_iter()
        .map(|worktree| PathMatchCandidateSet {
            snapshot: worktree.snapshot(),
            include_ignored: worktree.root_entry().is_some_and(|entry| entry.is_ignored),
            include_root_name,
            candidates: Candidates::Files,
        })
        .collect::<Vec<_>>();
    let path_style = project.path_style(cx);
    let relative_to = relative_to.map(|project_path| project_path.path);
    let query = query.to_owned();
    let executor = cx.background_executor().clone();

    cx.background_executor().spawn(async move {
        fuzzy_nucleo::match_path_sets(
            &candidate_sets,
            &query,
            &relative_to,
            PathMatchOptions {
                max_results: MaxResults::limit::<MAX_MATCHES>(),
                ..Default::default()
            },
            executor,
        )
        .await
        .into_iter()
        .filter_map(|path_match| {
            let worktree_id = WorktreeId::from_usize(path_match.worktree_id);
            let display_path = path_match.path_prefix.join(&path_match.path);
            // Opening a single-file worktree requires its empty root path.
            let path = if single_file_worktrees.contains(&worktree_id) {
                RelPath::empty_arc()
            } else {
                path_match.path
            };
            FileMatch::new(
                ProjectPath { worktree_id, path },
                &display_path,
                path_style,
                path_match.positions,
            )
        })
        .collect()
    })
}

pub(crate) fn search_symbols(
    project: &Entity<Project>,
    query: &str,
    cx: &mut App,
) -> Task<anyhow::Result<Vec<SymbolMatch>>> {
    if query.is_empty() {
        return Task::ready(Ok(Vec::new()));
    }

    let project = project.clone();
    let query = query.to_owned();
    cx.spawn(async move |cx| {
        let executor = cx.background_executor().clone();
        executor.timer(SYMBOL_SEARCH_DELAY).await;
        let symbols = project
            .update(cx, |project, cx| project.symbols(&query, cx))
            .await?;
        let (visible, external) = cx.update(|cx| {
            let project = project.read(cx);
            let mut visible = Vec::new();
            let mut external = Vec::new();
            for (index, symbol) in symbols.iter().enumerate() {
                let candidates = if let SymbolLocation::InProject(path) = &symbol.path
                    && project
                        .entry_for_path(path, cx)
                        .is_some_and(|entry| !entry.is_ignored)
                {
                    &mut visible
                } else {
                    &mut external
                };
                candidates.push(StringMatchCandidate::new(index, symbol.label.filter_text()));
            }
            (visible, external)
        });
        // Preserve the language server's qualified query and fuzzy-match only the unqualified name.
        let query = query
            .rsplit_once("::")
            .map_or(query.as_str(), |(_, name)| name)
            .to_owned();
        let matches = executor
            .spawn({
                let executor = executor.clone();
                async move {
                    let cancel_flag = AtomicBool::default();
                    let mut matches = fuzzy::match_strings(
                        &visible,
                        &query,
                        false,
                        true,
                        MAX_MATCHES,
                        &cancel_flag,
                        executor.clone(),
                    )
                    .await;
                    if matches.len() < MAX_MATCHES {
                        let external = fuzzy::match_strings(
                            &external,
                            &query,
                            false,
                            true,
                            MAX_MATCHES - matches.len(),
                            &cancel_flag,
                            executor,
                        )
                        .await;
                        matches.extend(external);
                    }
                    matches.truncate(MAX_MATCHES);
                    matches
                }
            })
            .await;

        Ok(cx.update(|cx| {
            let project = project.read(cx);
            let include_root_name = project.visible_worktrees(cx).nth(1).is_some();
            let path_style = project.path_style(cx);
            matches
                .into_iter()
                .filter_map(|matched| {
                    let symbol = symbols.get(matched.candidate_id)?;
                    let path = match &symbol.path {
                        SymbolLocation::InProject(path) => {
                            project_display_path(project, path, include_root_name, cx)
                                .display(path_style)
                                .into_owned()
                        }
                        SymbolLocation::OutsideProject { abs_path, .. } => {
                            abs_path.to_string_lossy().into_owned()
                        }
                    };
                    let line = symbol.range.start.0.row + 1;
                    let filter_start = symbol.label.filter_range.start;
                    Some(SymbolMatch {
                        symbol: symbol.clone(),
                        description: format!("{path}:{line}"),
                        positions: matched
                            .positions
                            .into_iter()
                            .map(|position| position + filter_start)
                            .collect(),
                    })
                })
                .collect()
        }))
    })
}
