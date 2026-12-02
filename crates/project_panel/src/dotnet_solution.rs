use std::{
    collections::BTreeSet,
    ops::Range,
    path::{Path, PathBuf},
    sync::Arc,
    time::Duration,
};

use anyhow::{Context as _, Result, ensure};
use editor::Editor;
use futures::StreamExt as _;
use gpui::{
    Action, DismissEvent, Entity, EventEmitter, FocusHandle, Focusable, PathPromptOptions,
    Subscription, Task, TaskExt as _, UniformListScrollHandle, WeakEntity, actions, uniform_list,
};
use project::Project;
use ui::{ContextMenu, ListItem, ListItemSpacing, PopoverMenu, Tooltip, prelude::*};
use util::ResultExt as _;
use workspace::{
    ModalView, OpenOptions, Workspace,
    dock::{DockPosition, Panel, PanelEvent},
};

use crate::{
    dotnet_build,
    dotnet_creation::edit_project_file,
    dotnet_project::{
        DotnetProject, add_assembly_reference, add_project_reference, include_paths, parse_project,
        resolve_project_path, solution_projects,
    },
};

actions!(
    workspace,
    [
        /// Opens the .NET solution and project panel.
        ToggleDotnetSolutionPanel,
        /// Opens a solution or C# project in the .NET solution panel.
        OpenDotnetSolution,
    ]
);

pub(super) fn init(cx: &mut App) {
    cx.observe_new(|workspace: &mut Workspace, _, _: &mut Context<Workspace>| {
        workspace.register_action(|workspace, _: &ToggleDotnetSolutionPanel, window, cx| {
            if workspace.panel::<SolutionPanel>(cx).is_some() {
                workspace.toggle_panel_focus::<SolutionPanel>(window, cx);
            } else {
                show(workspace, window, cx);
            }
        });
        workspace.register_action(|workspace, _: &OpenDotnetSolution, window, cx| {
            if let Some(panel) = show(workspace, window, cx) {
                panel.update(cx, |panel, cx| panel.open_solution(window, cx));
            }
        });
    })
    .detach();
}

fn show(
    workspace: &mut Workspace,
    window: &mut Window,
    cx: &mut Context<Workspace>,
) -> Option<Entity<SolutionPanel>> {
    if !workspace.project().read(cx).is_local() {
        workspace.show_error("The .NET solution panel requires a local workspace", cx);
        return None;
    }
    let panel = workspace.panel::<SolutionPanel>(cx).unwrap_or_else(|| {
        let project = workspace.project().clone();
        let workspace_handle = cx.weak_entity();
        let panel = cx.new(|cx| SolutionPanel::new(project, workspace_handle, window, cx));
        workspace.add_panel(panel.clone(), window, cx);
        panel
    });
    workspace.focus_panel::<SolutionPanel>(window, cx);
    Some(panel)
}

pub(super) fn open_path(
    workspace: &mut Workspace,
    path: PathBuf,
    window: &mut Window,
    cx: &mut Context<Workspace>,
) {
    if let Some(panel) = show(workspace, window, cx) {
        panel.update(cx, |panel, cx| panel.select_solution(path, window, cx));
    }
}

fn is_project(path: &Path) -> bool {
    has_extension(path, &["csproj"])
}

fn is_solution(path: &Path) -> bool {
    has_extension(path, &["sln", "slnx"])
}

fn has_extension(path: &Path, extensions: &[&str]) -> bool {
    path.extension()
        .and_then(|extension| extension.to_str())
        .is_some_and(|extension| {
            extensions
                .iter()
                .any(|expected| extension.eq_ignore_ascii_case(expected))
        })
}

fn file_name(path: &Path) -> SharedString {
    path.file_name()
        .unwrap_or(path.as_os_str())
        .to_string_lossy()
        .into_owned()
        .into()
}

fn generated_directory(path: &Path) -> bool {
    path.file_name()
        .and_then(|name| name.to_str())
        .is_some_and(|name| {
            [".git", ".vs", ".zed", "bin", "obj"]
                .iter()
                .any(|excluded| name.eq_ignore_ascii_case(excluded))
        })
}

fn unity_generated_directory(path: &Path) -> bool {
    let mut components = path.components();
    let Some(name) = components.next().and_then(|part| part.as_os_str().to_str()) else {
        return false;
    };
    ["Library", "Temp", "Logs", "UserSettings"]
        .iter()
        .any(|generated| name.eq_ignore_ascii_case(generated))
}

struct ProjectRow {
    path: PathBuf,
    name: SharedString,
    model: Result<DotnetProject>,
}

struct SolutionData {
    solutions: Vec<PathBuf>,
    target: Option<PathBuf>,
    projects: Vec<ProjectRow>,
}

#[derive(Clone, PartialEq, Eq, PartialOrd, Ord)]
enum TreeEntry {
    Project(PathBuf),
    Dependencies(PathBuf),
    Directory { project: PathBuf, path: PathBuf },
    File { project: PathBuf, path: PathBuf },
    ProjectReference { project: PathBuf, path: PathBuf },
    AssemblyReference { project: PathBuf, name: String },
}

struct Row {
    entry: TreeEntry,
    label: SharedString,
    depth: usize,
    excluded: bool,
}

#[derive(Clone, Copy)]
enum ProjectEdit {
    AddProjectReference,
    AddAssemblyReference,
    IncludeFiles,
    IncludeFolder,
    IncludeSelected,
}

struct SolutionPanel {
    workspace: WeakEntity<Workspace>,
    project: Entity<Project>,
    focus: FocusHandle,
    scroll: UniformListScrollHandle,
    selected_solution: Option<PathBuf>,
    data: Option<SolutionData>,
    error: Option<SharedString>,
    expanded: BTreeSet<TreeEntry>,
    selected: Option<TreeEntry>,
    selected_project: Option<PathBuf>,
    refreshing: Task<()>,
    _project_events: Subscription,
}

impl SolutionPanel {
    fn new(
        project: Entity<Project>,
        workspace: WeakEntity<Workspace>,
        window: &mut Window,
        cx: &mut Context<Self>,
    ) -> Self {
        let project_events =
            cx.subscribe_in(
                &project,
                window,
                |panel, _, event, window, cx| match event {
                    project::Event::WorktreeAdded(_) | project::Event::WorktreeRemoved(_) => {
                        panel.refresh(Duration::from_millis(100), window, cx);
                    }
                    project::Event::WorktreeUpdatedEntries(_, entries) => {
                        if entries.iter().any(|(path, _, _)| {
                            let path = path.as_std_path();
                            is_solution(path) || is_project(path)
                        }) {
                            panel.refresh(Duration::from_millis(150), window, cx);
                        } else {
                            cx.notify();
                        }
                    }
                    _ => {}
                },
            );
        let mut panel = Self {
            workspace,
            project,
            focus: cx.focus_handle(),
            scroll: UniformListScrollHandle::new(),
            selected_solution: None,
            data: None,
            error: None,
            selected: None,
            selected_project: None,
            expanded: BTreeSet::new(),
            refreshing: Task::ready(()),
            _project_events: project_events,
        };
        panel.refresh(Duration::ZERO, window, cx);
        panel
    }

    fn refresh(&mut self, delay: Duration, window: &mut Window, cx: &mut Context<Self>) {
        let project = self.project.read(cx);
        let snapshots = project
            .visible_worktrees(cx)
            .map(|worktree| worktree.read(cx).snapshot())
            .collect::<Vec<_>>();
        let fs = project.fs().clone();
        let selected = self.selected_solution.clone();
        self.refreshing = cx.spawn_in(window, async move |panel, cx| {
            cx.background_executor().timer(delay).await;
            let data = cx
                .background_executor()
                .spawn(async move {
                    let mut solutions = Vec::new();
                    let mut discovered = Vec::new();
                    for snapshot in snapshots {
                        for entry in snapshot.files(false, 0) {
                            let path = entry.path.as_std_path();
                            if is_solution(path) {
                                solutions.push(snapshot.absolutize(&entry.path));
                            } else if is_project(path) {
                                discovered.push(snapshot.absolutize(&entry.path));
                            }
                        }
                    }
                    solutions
                        .sort_by_key(|solution| (solution.components().count(), solution.clone()));
                    solutions.dedup();
                    discovered.sort();
                    discovered.dedup();
                    let target = selected.or_else(|| solutions.first().cloned());
                    let projects = if let Some(target) = &target {
                        if is_solution(target) {
                            solution_projects(target, &fs.load(target).await?)?
                                .into_iter()
                                .filter(|project| is_project(&project.path))
                                .map(|project| (project.name.into(), project.path))
                                .collect::<Vec<_>>()
                        } else {
                            vec![(file_name(target), target.clone())]
                        }
                    } else {
                        discovered
                            .into_iter()
                            .map(|path| (file_name(&path), path))
                            .collect()
                    };
                    let mut projects = futures::stream::iter(projects)
                        .map(|(name, path)| {
                            let fs = fs.clone();
                            async move {
                                let model = match fs.load(&path).await {
                                    Ok(contents) => parse_project(&contents),
                                    Err(error) => Err(error),
                                };
                                ProjectRow { path, name, model }
                            }
                        })
                        .buffered(8)
                        .collect::<Vec<_>>()
                        .await;
                    projects.sort_by(|left, right| {
                        left.name
                            .cmp(&right.name)
                            .then_with(|| left.path.cmp(&right.path))
                    });
                    Ok::<_, anyhow::Error>(SolutionData {
                        solutions,
                        target,
                        projects,
                    })
                })
                .await;
            panel
                .update(cx, |panel, cx| {
                    match data {
                        Ok(data) => {
                            panel.error = None;
                            if !panel.selected_project.as_ref().is_some_and(|selected| {
                                data.projects
                                    .iter()
                                    .any(|project| &project.path == selected)
                            }) {
                                panel.selected_project =
                                    data.projects.first().map(|project| project.path.clone());
                                panel.selected =
                                    panel.selected_project.clone().map(TreeEntry::Project);
                            }
                            panel.data = Some(data);
                        }
                        Err(error) => {
                            panel.error = Some(format!("{error:#}").into());
                            panel.data = None;
                        }
                    }
                    cx.notify();
                })
                .log_err();
        });
        cx.notify();
    }

    fn select_solution(&mut self, path: PathBuf, window: &mut Window, cx: &mut Context<Self>) {
        self.selected_solution = Some(path);
        self.data = None;
        self.error = None;
        self.selected = None;
        self.selected_project = None;
        self.expanded.clear();
        self.refresh(Duration::ZERO, window, cx);
    }

    fn open_solution(&mut self, window: &mut Window, cx: &mut Context<Self>) {
        let prompt = cx.prompt_for_paths(PathPromptOptions {
            files: true,
            directories: false,
            multiple: false,
            prompt: Some("Open Solution or Project".into()),
        });
        let project = self.project.clone();
        let workspace = self.workspace.clone();
        cx.spawn_in(window, async move |panel, cx| {
            let result = async {
                let Some(path) = prompt.await??.and_then(|paths| paths.into_iter().next()) else {
                    return Ok(());
                };
                ensure!(
                    is_solution(&path) || is_project(&path),
                    "Choose a .sln, .slnx, or .csproj file"
                );
                let parent = path
                    .parent()
                    .context("The selected file has no parent folder")?
                    .to_path_buf();
                let add_folder = project.update(cx, |project, cx| {
                    project
                        .find_worktree(&parent, cx)
                        .is_none()
                        .then(|| project.find_or_create_worktree(&parent, true, cx))
                });
                if let Some(add_folder) = add_folder {
                    add_folder.await?;
                }
                panel.update_in(cx, |panel, window, cx| {
                    panel.select_solution(path, window, cx)
                })?;
                Ok::<(), anyhow::Error>(())
            }
            .await;
            if let Err(error) = result {
                workspace
                    .update(cx, |workspace, cx| workspace.show_error(error, cx))
                    .log_err();
            }
        })
        .detach();
    }

    fn build_target(&self) -> Option<(PathBuf, bool)> {
        let data = self.data.as_ref()?;
        let legacy = |project: &ProjectRow| project.model.as_ref().is_ok_and(|model| model.legacy);
        if let Some(target) = &data.target {
            Some((target.clone(), data.projects.iter().any(legacy)))
        } else {
            let selected = self.selected_project.as_ref()?;
            let project = data
                .projects
                .iter()
                .find(|project| &project.path == selected)?;
            Some((selected.clone(), legacy(project)))
        }
    }

    fn show_build(&mut self, window: &mut Window, cx: &mut Context<Self>) {
        if let Some((target, legacy)) = self.build_target() {
            self.workspace
                .update(cx, |workspace, cx| {
                    dotnet_build::show(workspace, target, legacy, window, cx);
                })
                .log_err();
        }
    }

    fn show_project_build(&mut self, window: &mut Window, cx: &mut Context<Self>) {
        if let Some(path) = self.selected_project.clone()
            && let Some(legacy) = self.selected_model().map(|model| model.legacy)
        {
            self.workspace
                .update(cx, |workspace, cx| {
                    dotnet_build::show(workspace, path, legacy, window, cx);
                })
                .log_err();
        }
    }

    fn new_entry(&mut self, directory: bool, window: &mut Window, cx: &mut Context<Self>) {
        let Some(project_path) = self.selected_project.clone() else {
            return;
        };
        let parent = match &self.selected {
            Some(TreeEntry::Directory { path, .. }) => Some(path.as_path()),
            Some(TreeEntry::File { path, .. }) => path.parent(),
            _ => project_path.parent(),
        };
        let Some(parent) = parent.map(Path::to_path_buf) else {
            return;
        };
        let project = self.project.clone();
        let workspace_handle = self.workspace.clone();
        let panel = cx.weak_entity();
        self.workspace
            .update(cx, |workspace, cx| {
                workspace.toggle_modal(window, cx, |window, cx| {
                    let title = if directory { "New Folder" } else { "New File" };
                    let input = cx.new(|cx| {
                        let mut input = Editor::single_line(window, cx);
                        input.set_placeholder_text(
                            if directory {
                                "Folder name"
                            } else {
                                "File name"
                            },
                            window,
                            cx,
                        );
                        input
                    });
                    NewProjectEntry {
                        input,
                        title,
                        directory,
                        parent,
                        project_path,
                        project,
                        workspace: workspace_handle,
                        panel,
                    }
                });
            })
            .log_err();
    }

    fn open_file(&self, path: PathBuf, window: &mut Window, cx: &mut Context<Self>) {
        self.workspace
            .update(cx, |workspace, cx| {
                let open = workspace.open_abs_path(path, OpenOptions::default(), window, cx);
                cx.spawn(async move |workspace, cx| {
                    if let Err(error) = open.await {
                        workspace
                            .update(cx, |workspace, cx| workspace.show_error(error, cx))
                            .log_err();
                    }
                })
                .detach();
            })
            .log_err();
    }

    fn edit(&mut self, operation: ProjectEdit, window: &mut Window, cx: &mut Context<Self>) {
        let Some(project_path) = self.selected_project.clone() else {
            return;
        };
        let existing = if matches!(operation, ProjectEdit::IncludeSelected) {
            match &self.selected {
                Some(TreeEntry::Directory { path, .. } | TreeEntry::File { path, .. }) => {
                    Some(path.clone())
                }
                _ => return,
            }
        } else {
            None
        };
        let prompt = existing.is_none().then(|| {
            let (label, directories, multiple) = match operation {
                ProjectEdit::AddProjectReference => ("Choose C# Project", false, false),
                ProjectEdit::AddAssemblyReference => ("Choose Assembly (.dll)", false, false),
                ProjectEdit::IncludeFiles => ("Include Existing Files", false, true),
                ProjectEdit::IncludeFolder | ProjectEdit::IncludeSelected => {
                    ("Include Existing Folder", true, false)
                }
            };
            cx.prompt_for_paths(PathPromptOptions {
                files: !directories,
                directories,
                multiple,
                prompt: Some(label.into()),
            })
        });
        let workspace = self.workspace.clone();
        let project = self.project.clone();
        let fs = project.read(cx).fs().clone();
        cx.spawn_in(window, async move |panel, cx| {
            let result = async {
                let paths = if let Some(prompt) = prompt {
                    prompt.await??.unwrap_or_default()
                } else {
                    existing.into_iter().collect()
                };
                let Some(path) = paths.first() else {
                    return Ok(());
                };
                match operation {
                    ProjectEdit::AddProjectReference => {
                        ensure!(is_project(path), "Choose a .csproj file");
                        ensure!(path != &project_path, "A project cannot reference itself");
                        parse_project(&fs.load(path).await?)
                            .context("Reading the referenced project")?;
                        edit_project_file(&project, &project_path, cx, |source| {
                            add_project_reference(source, &project_path, path)
                        })
                        .await?;
                    }
                    ProjectEdit::AddAssemblyReference => {
                        ensure!(has_extension(path, &["dll"]), "Choose a .dll assembly");
                        let name = path
                            .file_stem()
                            .and_then(|name| name.to_str())
                            .context("Invalid assembly filename")?;
                        edit_project_file(&project, &project_path, cx, |source| {
                            add_assembly_reference(source, &project_path, name, Some(path))
                        })
                        .await?;
                    }
                    _ => {
                        let items =
                            collect_include_items(fs.as_ref(), &project_path, paths).await?;
                        edit_project_file(&project, &project_path, cx, |source| {
                            include_paths(source, &project_path, &items)
                        })
                        .await?;
                    }
                }
                panel.update_in(cx, |panel, window, cx| {
                    panel.refresh(Duration::ZERO, window, cx)
                })?;
                Ok::<(), anyhow::Error>(())
            }
            .await;
            if let Err(error) = result {
                workspace
                    .update(cx, |workspace, cx| workspace.show_error(error, cx))
                    .log_err();
            }
        })
        .detach();
    }

    fn rows(&self, cx: &App) -> Vec<Row> {
        let mut rows = Vec::new();
        let Some(data) = &self.data else {
            return rows;
        };
        let project_entity = self.project.read(cx);
        for project in &data.projects {
            let project_entry = TreeEntry::Project(project.path.clone());
            let project_expanded = self.expanded.contains(&project_entry);
            rows.push(Row {
                entry: project_entry,
                label: project.name.clone(),
                depth: 0,
                excluded: false,
            });
            if !project_expanded {
                continue;
            }
            let Ok(model) = &project.model else {
                continue;
            };
            let dependencies = TreeEntry::Dependencies(project.path.clone());
            let dependencies_expanded = self.expanded.contains(&dependencies);
            rows.push(Row {
                entry: dependencies,
                label: "Dependencies".into(),
                depth: 1,
                excluded: false,
            });
            if dependencies_expanded {
                rows.extend(model.references.iter().filter_map(|reference| {
                    let path = resolve_project_path(&project.path, reference)?;
                    Some(Row {
                        label: file_name(&path),
                        entry: TreeEntry::ProjectReference {
                            project: project.path.clone(),
                            path,
                        },
                        depth: 2,
                        excluded: false,
                    })
                }));
                rows.extend(model.assembly_references.iter().map(|name| Row {
                    entry: TreeEntry::AssemblyReference {
                        project: project.path.clone(),
                        name: name.clone(),
                    },
                    label: name.clone().into(),
                    depth: 2,
                    excluded: false,
                }));
            }
            let Some(root) = project.path.parent() else {
                continue;
            };
            let Some((worktree, relative)) = project_entity.find_worktree(root, cx) else {
                continue;
            };
            let snapshot = worktree.read(cx).snapshot();
            let unity_project =
                util::rel_path::RelPath::from_unix_str("ProjectSettings/ProjectVersion.txt")
                    .is_ok_and(|marker| snapshot.entry_for_path(&relative.join(marker)).is_some());
            let mut pending = vec![(relative, 1)];
            while let Some((parent, depth)) = pending.pop() {
                for entry in snapshot.child_entries(&parent).filter(|entry| {
                    !entry.is_ignored
                        && (!entry.is_dir() || !generated_directory(entry.path.as_std_path()))
                }) {
                    let path = snapshot.absolutize(&entry.path);
                    if path == project.path || is_solution(&path) || is_project(&path) {
                        continue;
                    }
                    let Ok(relative_to_project) = path.strip_prefix(root) else {
                        continue;
                    };
                    if unity_project && unity_generated_directory(relative_to_project) {
                        continue;
                    }
                    let (entry, included) = if entry.is_dir() {
                        let directory = TreeEntry::Directory {
                            project: project.path.clone(),
                            path: path.clone(),
                        };
                        if self.expanded.contains(&directory) {
                            pending.push((entry.path.clone(), depth + 1));
                        }
                        (directory, model.includes_folder(relative_to_project))
                    } else {
                        (
                            TreeEntry::File {
                                project: project.path.clone(),
                                path: path.clone(),
                            },
                            model.includes_path(relative_to_project),
                        )
                    };
                    rows.push(Row {
                        entry,
                        label: file_name(&path),
                        depth,
                        excluded: model.legacy && !included,
                    });
                }
            }
            // Breadth-first collection keeps filesystem traversal iterative. Path order
            // places each expanded directory directly before its descendants.
            let file_rows = rows
                .iter()
                .rposition(|row| {
                    !matches!(
                        row.entry,
                        TreeEntry::Directory { .. } | TreeEntry::File { .. }
                    )
                })
                .map_or(0, |index| index + 1);
            rows[file_rows..]
                .sort_by(|left, right| tree_path(&left.entry).cmp(&tree_path(&right.entry)));
        }
        rows
    }

    fn select_row(
        &mut self,
        entry: TreeEntry,
        click: &gpui::ClickEvent,
        window: &mut Window,
        cx: &mut Context<Self>,
    ) {
        match &entry {
            TreeEntry::Project(project)
            | TreeEntry::Directory { project, .. }
            | TreeEntry::Dependencies(project)
            | TreeEntry::File { project, .. }
            | TreeEntry::ProjectReference { project, .. }
            | TreeEntry::AssemblyReference { project, .. } => {
                self.selected_project = Some(project.clone());
            }
        }
        self.selected = Some(entry.clone());
        match &entry {
            TreeEntry::Project(_) | TreeEntry::Dependencies(_) | TreeEntry::Directory { .. } => {
                if !self.expanded.remove(&entry) {
                    let directory = match &entry {
                        TreeEntry::Project(path) => path.parent(),
                        TreeEntry::Directory { path, .. } => Some(path.as_path()),
                        _ => None,
                    };
                    if let Some(directory) = directory {
                        self.project.update(cx, |project, cx| {
                            if let Some((worktree, relative)) = project.find_worktree(directory, cx)
                                && let Some(entry) = worktree.read(cx).entry_for_path(&relative)
                            {
                                let entry_id = entry.id;
                                if let Some(task) = worktree
                                    .update(cx, |worktree, cx| worktree.expand_entry(entry_id, cx))
                                {
                                    task.detach_and_log_err(cx);
                                }
                            }
                        });
                    }
                    self.expanded.insert(entry);
                }
            }
            TreeEntry::File { path, .. } | TreeEntry::ProjectReference { path, .. }
                if click.click_count() > 1 =>
            {
                self.open_file(path.clone(), window, cx);
            }
            _ => {}
        }
        cx.notify();
    }

    fn selected_model(&self) -> Option<&DotnetProject> {
        let selected = self.selected_project.as_ref()?;
        self.data
            .as_ref()?
            .projects
            .iter()
            .find(|project| &project.path == selected)?
            .model
            .as_ref()
            .ok()
    }

    fn render_row(&self, index: usize, row: &Row, cx: &mut Context<Self>) -> ListItem {
        let collapsible = matches!(
            row.entry,
            TreeEntry::Project(_) | TreeEntry::Dependencies(_) | TreeEntry::Directory { .. }
        );
        let opened = self.expanded.contains(&row.entry);
        let icon = match row.entry {
            TreeEntry::Project(_) | TreeEntry::ProjectReference { .. } => IconName::FileCode,
            TreeEntry::Directory { .. } if opened => IconName::FolderOpen,
            TreeEntry::Directory { .. } => IconName::Folder,
            TreeEntry::Dependencies(_) | TreeEntry::AssemblyReference { .. } => IconName::Box,
            TreeEntry::File { .. } => IconName::File,
        };
        let entry = row.entry.clone();
        ListItem::new(index)
            .inset(true)
            .spacing(ListItemSpacing::Sparse)
            .toggle_state(self.selected.as_ref() == Some(&row.entry))
            .on_click(cx.listener(move |panel, click, window, cx| {
                panel.select_row(entry.clone(), click, window, cx);
            }))
            .child(
                h_flex()
                    .w_full()
                    .min_w_0()
                    .gap_1()
                    .pl(rems(row.depth as f32 * 0.8))
                    .child(div().w_3().flex_shrink_0().when(collapsible, |this| {
                        this.child(
                            Icon::new(if opened {
                                IconName::ChevronDown
                            } else {
                                IconName::ChevronRight
                            })
                            .size(IconSize::Small),
                        )
                    }))
                    .child(Icon::new(icon).size(IconSize::Small).color(Color::Muted))
                    .child(
                        Label::new(row.label.clone())
                            .size(LabelSize::Small)
                            .truncate()
                            .color(if row.excluded {
                                Color::Muted
                            } else {
                                Color::Default
                            }),
                    )
                    .when(row.excluded, |this| {
                        this.child(
                            Label::new("Not included")
                                .size(LabelSize::XSmall)
                                .color(Color::Muted),
                        )
                    }),
            )
    }
}

fn tree_path(entry: &TreeEntry) -> Option<&Path> {
    match entry {
        TreeEntry::Directory { path, .. } | TreeEntry::File { path, .. } => Some(path),
        _ => None,
    }
}

async fn collect_include_items(
    fs: &dyn fs::Fs,
    project_path: &Path,
    mut pending: Vec<PathBuf>,
) -> Result<Vec<(PathBuf, bool)>> {
    let root = project_path
        .parent()
        .context("The project file has no parent folder")?;
    let unity_project = fs
        .is_file(&root.join("ProjectSettings/ProjectVersion.txt"))
        .await;
    let mut items = Vec::new();
    let mut seen = BTreeSet::new();
    while let Some(path) = pending.pop() {
        let relative = path
            .strip_prefix(root)
            .with_context(|| format!("{} is outside the project directory", path.display()))?;
        if is_project(&path)
            || is_solution(&path)
            || unity_project && unity_generated_directory(relative)
            || relative
                .components()
                .any(|part| generated_directory(Path::new(part.as_os_str())))
            || !seen.insert(path.clone())
        {
            continue;
        }
        let metadata = fs
            .metadata(&path)
            .await?
            .with_context(|| format!("{} does not exist", path.display()))?;
        if metadata.is_symlink || metadata.is_fifo {
            continue;
        }
        if metadata.is_dir {
            let mut entries = fs.read_dir(&path).await?;
            while let Some(entry) = entries.next().await {
                pending.push(entry?);
            }
        }
        if !relative.as_os_str().is_empty() {
            items.push((path, metadata.is_dir));
        }
    }
    items.sort();
    Ok(items)
}

struct NewProjectEntry {
    input: Entity<Editor>,
    title: &'static str,
    directory: bool,
    parent: PathBuf,
    project_path: PathBuf,
    project: Entity<Project>,
    workspace: WeakEntity<Workspace>,
    panel: WeakEntity<SolutionPanel>,
}

impl NewProjectEntry {
    fn create(&mut self, window: &mut Window, cx: &mut Context<Self>) {
        let text = self.input.read(cx).text(cx);
        let name = text.trim();
        let valid = !name.is_empty()
            && name != "."
            && name != ".."
            && !name.contains(['/', '\\', ':'])
            && !name.chars().any(char::is_control);
        if !valid {
            self.workspace
                .update(cx, |workspace, cx| {
                    workspace.show_error("Enter a single file or folder name", cx)
                })
                .log_err();
            return;
        }
        let path = self.parent.join(name);
        let directory = self.directory;
        let project = self.project.clone();
        let project_path = self.project_path.clone();
        let workspace = self.workspace.clone();
        let panel = self.panel.clone();
        cx.emit(DismissEvent);
        cx.spawn_in(window, async move |_, cx| {
            let result = async {
                let fs = project.read_with(cx, |project, _| project.fs().clone());
                ensure!(
                    fs.metadata(&path).await?.is_none(),
                    "{} already exists",
                    path.display()
                );
                if directory {
                    fs.create_dir(&path).await?;
                } else {
                    fs.create_file(&path, Default::default()).await?;
                }
                let item = (path.clone(), directory);
                edit_project_file(&project, &project_path, cx, |source| {
                    include_paths(source, &project_path, &[item])
                })
                .await
                .context("The entry was created, but could not be included in the project")?;
                panel.update_in(cx, |panel, window, cx| {
                    panel.refresh(Duration::ZERO, window, cx);
                    if !directory {
                        panel.open_file(path, window, cx);
                    }
                })?;
                Ok::<(), anyhow::Error>(())
            }
            .await;
            if let Err(error) = result {
                workspace
                    .update(cx, |workspace, cx| workspace.show_error(error, cx))
                    .log_err();
            }
        })
        .detach();
    }
}

impl Focusable for NewProjectEntry {
    fn focus_handle(&self, cx: &App) -> FocusHandle {
        self.input.focus_handle(cx)
    }
}
impl EventEmitter<DismissEvent> for NewProjectEntry {}
impl ModalView for NewProjectEntry {}

impl Render for NewProjectEntry {
    fn render(&mut self, _: &mut Window, cx: &mut Context<Self>) -> impl IntoElement {
        v_flex()
            .w(rems(25.))
            .gap_2()
            .p_3()
            .elevation_3(cx)
            .key_context("DotnetNewEntry")
            .on_action(
                cx.listener(|dialog, _: &menu::Confirm, window, cx| dialog.create(window, cx)),
            )
            .on_action(cx.listener(|_, _: &menu::Cancel, _, cx| cx.emit(DismissEvent)))
            .child(Label::new(self.title))
            .child(
                div()
                    .border_1()
                    .border_color(cx.theme().colors().border)
                    .rounded_sm()
                    .px_2()
                    .py_1()
                    .child(self.input.clone()),
            )
            .child(
                h_flex()
                    .justify_end()
                    .gap_2()
                    .child(
                        Button::new("cancel", "Cancel")
                            .on_click(cx.listener(|_, _, _, cx| cx.emit(DismissEvent))),
                    )
                    .child(
                        Button::new("create", "Create").on_click(
                            cx.listener(|dialog, _, window, cx| dialog.create(window, cx)),
                        ),
                    ),
            )
    }
}

impl Focusable for SolutionPanel {
    fn focus_handle(&self, _: &App) -> FocusHandle {
        self.focus.clone()
    }
}

impl EventEmitter<PanelEvent> for SolutionPanel {}

impl Panel for SolutionPanel {
    fn persistent_name() -> &'static str {
        "DotnetSolutionPanel"
    }
    fn panel_key() -> &'static str {
        ".NET Solution"
    }
    fn position(&self, _: &Window, _: &App) -> DockPosition {
        DockPosition::Left
    }
    fn position_is_valid(&self, position: DockPosition) -> bool {
        position == DockPosition::Left
    }
    fn set_position(&mut self, _: DockPosition, _: &mut Window, _: &mut Context<Self>) {}
    fn default_size(&self, _: &Window, _: &App) -> Pixels {
        px(320.)
    }
    fn icon(&self, _: &Window, _: &App) -> Option<IconName> {
        Some(IconName::ListTree)
    }
    fn icon_tooltip(&self, _: &Window, _: &App) -> Option<&'static str> {
        Some(".NET Solution")
    }
    fn toggle_action(&self) -> Box<dyn Action> {
        Box::new(ToggleDotnetSolutionPanel)
    }
    fn activation_priority(&self) -> u32 {
        9
    }
}

impl Render for SolutionPanel {
    fn render(&mut self, _: &mut Window, cx: &mut Context<Self>) -> impl IntoElement {
        let rows = self.rows(cx);
        let build_available = self.build_target().is_some();
        let selected_model = self.selected_model();
        let legacy = selected_model.is_some_and(|model| model.legacy);
        let can_edit = selected_model.is_some();
        let selected_path = self.selected_project.clone();
        let can_include = legacy && self.selected.as_ref().and_then(tree_path).is_some();
        let panel = cx.weak_entity();
        let operations = PopoverMenu::new("dotnet-project-actions")
            .trigger(
                Button::new("project-actions", "Project")
                    .size(ButtonSize::Compact)
                    .disabled(selected_path.is_none()),
            )
            .menu(move |window, cx| {
                let panel = panel.clone();
                Some(ContextMenu::build(window, cx, |mut menu, _, _| {
                    if can_edit {
                        let create_file = panel.clone();
                        let create_folder = panel.clone();
                        let build_project = panel.clone();
                        menu = menu
                            .entry("New File…", None, move |window, cx| {
                                create_file
                                    .update(cx, |panel, cx| panel.new_entry(false, window, cx))
                                    .log_err();
                            })
                            .entry("New Folder…", None, move |window, cx| {
                                create_folder
                                    .update(cx, |panel, cx| panel.new_entry(true, window, cx))
                                    .log_err();
                            })
                            .entry("Show Project Build", None, move |window, cx| {
                                build_project
                                    .update(cx, |panel, cx| panel.show_project_build(window, cx))
                                    .log_err();
                            })
                            .separator();
                    }
                    let mut operations = if can_edit {
                        vec![
                            ("Add Project Reference…", ProjectEdit::AddProjectReference),
                            ("Add Assembly Reference…", ProjectEdit::AddAssemblyReference),
                        ]
                    } else {
                        Vec::new()
                    };
                    if legacy {
                        if can_include {
                            operations.push((
                                "Include Selection in Project",
                                ProjectEdit::IncludeSelected,
                            ));
                        }
                        operations.push(("Include Existing Files…", ProjectEdit::IncludeFiles));
                        operations.push(("Include Existing Folder…", ProjectEdit::IncludeFolder));
                    }
                    for (label, operation) in operations {
                        let panel = panel.clone();
                        menu = menu.entry(label, None, move |window, cx| {
                            panel
                                .update(cx, |panel, cx| panel.edit(operation, window, cx))
                                .log_err();
                        });
                    }
                    if let Some(path) = selected_path.clone() {
                        menu =
                            menu.separator()
                                .entry("Edit Project File", None, move |window, cx| {
                                    panel
                                        .update(cx, |panel, cx| {
                                            panel.open_file(path.clone(), window, cx)
                                        })
                                        .log_err();
                                });
                    }
                    menu
                }))
            });

        let solution_panel = cx.weak_entity();
        let solution_name = self
            .data
            .as_ref()
            .and_then(|data| data.target.as_deref())
            .map(file_name)
            .unwrap_or_else(|| "Workspace projects".into());
        let solutions = self
            .data
            .as_ref()
            .map(|data| data.solutions.clone())
            .unwrap_or_default();
        let solution_menu = PopoverMenu::new("dotnet-solutions")
            .trigger(Button::new("choose-solution", solution_name).size(ButtonSize::Compact))
            .menu(move |window, cx| {
                let panel = solution_panel.clone();
                Some(ContextMenu::build(window, cx, |mut menu, _, _| {
                    for solution in &solutions {
                        let panel = panel.clone();
                        let solution = solution.clone();
                        menu = menu.entry(file_name(&solution), None, move |window, cx| {
                            panel
                                .update(cx, |panel, cx| {
                                    panel.select_solution(solution.clone(), window, cx)
                                })
                                .log_err();
                        });
                    }
                    menu.entry("Open Solution or Project…", None, move |window, cx| {
                        panel
                            .update(cx, |panel, cx| panel.open_solution(window, cx))
                            .log_err();
                    })
                }))
            });

        let selection_error = self
            .data
            .as_ref()
            .and_then(|data| {
                let selected = self.selected_project.as_ref()?;
                data.projects
                    .iter()
                    .find(|project| &project.path == selected)?
                    .model
                    .as_ref()
                    .err()
            })
            .map(|error| SharedString::from(format!("{error:#}")));
        let show_error = self.error.is_some() || selection_error.is_some();
        let empty_message = self.error.clone().or(selection_error).unwrap_or_else(|| {
            if self.data.is_some() {
                "No C# projects found".into()
            } else {
                "Loading .NET projects…".into()
            }
        });
        let has_rows = !rows.is_empty();
        let rows = Arc::new(rows);
        v_flex()
            .size_full()
            .min_h_0()
            .track_focus(&self.focus)
            .on_action(cx.listener(
                |panel, _: &menu::Confirm, window, cx| match &panel.selected {
                    Some(
                        TreeEntry::File { path, .. } | TreeEntry::ProjectReference { path, .. },
                    ) => panel.open_file(path.clone(), window, cx),
                    _ => cx.propagate(),
                },
            ))
            .child(
                h_flex()
                    .gap_1()
                    .px_2()
                    .h_8()
                    .justify_between()
                    .child(Label::new(".NET Solution"))
                    .child(
                        IconButton::new("refresh-dotnet-solution", IconName::RefreshTitle)
                            .icon_size(IconSize::Small)
                            .tooltip(Tooltip::text("Refresh Solution"))
                            .on_click(cx.listener(|panel, _, window, cx| {
                                panel.refresh(Duration::ZERO, window, cx)
                            })),
                    ),
            )
            .child(
                h_flex()
                    .px_2()
                    .pb_1()
                    .gap_1()
                    .child(solution_menu)
                    .child(operations)
                    .child(
                        Button::new("open-dotnet-build", "Build")
                            .size(ButtonSize::Compact)
                            .disabled(!build_available)
                            .on_click(
                                cx.listener(|panel, _, window, cx| panel.show_build(window, cx)),
                            ),
                    ),
            )
            .when(has_rows, |element| {
                element.child(
                    uniform_list(
                        "dotnet-project-tree",
                        rows.len(),
                        cx.processor(move |panel, range: Range<usize>, _, cx| {
                            range
                                .filter_map(|index| {
                                    rows.get(index).map(|row| panel.render_row(index, row, cx))
                                })
                                .collect()
                        }),
                    )
                    .flex_1()
                    .min_h_0()
                    .track_scroll(&self.scroll),
                )
            })
            .when(!has_rows || show_error, |element| {
                element.child(
                    div()
                        .p_2()
                        .child(Label::new(empty_message).color(Color::Muted)),
                )
            })
    }
}
