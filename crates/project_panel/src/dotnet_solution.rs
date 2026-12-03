use std::{
    collections::BTreeSet,
    path::{Path, PathBuf},
};

use anyhow::{Context as _, Result, ensure};
use futures::StreamExt as _;
use gpui::{App, Entity, PathPromptOptions, WeakEntity, Window};
use project::{Fs, Project};
use util::ResultExt as _;
use workspace::Workspace;

use crate::{
    dotnet_creation::edit_project_file,
    dotnet_project::{add_assembly_reference, add_project_reference, include_paths, parse_project},
};

#[derive(Clone)]
pub(super) enum ProjectEdit {
    AddProjectReference,
    AddAssemblyReference,
    IncludeFiles,
    IncludeFolder,
    IncludeSelection(Vec<PathBuf>),
}

impl ProjectEdit {
    pub(super) fn label(&self) -> &'static str {
        match self {
            Self::AddProjectReference => "Add Project Reference…",
            Self::AddAssemblyReference => "Add Assembly Reference…",
            Self::IncludeFiles => "Include Existing Files…",
            Self::IncludeFolder => "Include Existing Folder…",
            Self::IncludeSelection(_) => "Include in Project",
        }
    }
}

pub(super) fn edit(
    workspace: WeakEntity<Workspace>,
    project: Entity<Project>,
    project_path: PathBuf,
    mut operation: ProjectEdit,
    window: &mut Window,
    cx: &mut App,
) {
    let prompt = match &operation {
        ProjectEdit::AddProjectReference => Some(("Choose C# Project", false, false)),
        ProjectEdit::AddAssemblyReference => Some(("Choose Assembly (.dll)", false, false)),
        ProjectEdit::IncludeFiles => Some(("Include Existing Files", false, true)),
        ProjectEdit::IncludeFolder => Some(("Include Existing Folder", true, false)),
        ProjectEdit::IncludeSelection(_) => None,
    }
    .map(|(label, directories, multiple)| {
        cx.prompt_for_paths(PathPromptOptions {
            files: !directories,
            directories,
            multiple,
            prompt: Some(label.into()),
        })
    });
    let fs = project.read(cx).fs().clone();
    window
        .spawn(cx, async move |cx| {
            let result = async {
                let paths = match (&mut operation, prompt) {
                    (_, Some(prompt)) => prompt.await??.unwrap_or_default(),
                    (ProjectEdit::IncludeSelection(paths), None) => std::mem::take(paths),
                    _ => Vec::new(),
                };
                let Some(path) = paths.first() else {
                    return Ok(());
                };
                match operation {
                    ProjectEdit::AddProjectReference => {
                        ensure!(has_extension(path, &["csproj"]), "Choose a .csproj file");
                        parse_project(&fs.load(path).await?)
                            .context("Reading the referenced project")?;
                        edit_project_file(&project, &project_path, cx, |source| {
                            add_project_reference(source, &project_path, path)
                        })
                        .await?;
                    }
                    ProjectEdit::AddAssemblyReference => {
                        ensure!(has_extension(path, &["dll"]), "Choose a .dll assembly");
                        ensure!(fs.is_file(path).await, "{} does not exist", path.display());
                        let name = path
                            .file_stem()
                            .and_then(|name| name.to_str())
                            .context("Invalid assembly filename")?;
                        edit_project_file(&project, &project_path, cx, |source| {
                            add_assembly_reference(source, &project_path, name, Some(path))
                        })
                        .await?;
                    }
                    ProjectEdit::IncludeFiles
                    | ProjectEdit::IncludeFolder
                    | ProjectEdit::IncludeSelection(_) => {
                        let items =
                            collect_include_items(fs.as_ref(), &project_path, paths).await?;
                        edit_project_file(&project, &project_path, cx, |source| {
                            include_paths(source, &project_path, &items)
                        })
                        .await?;
                    }
                }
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

async fn collect_include_items(
    fs: &dyn Fs,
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
        if has_extension(&path, &["csproj", "sln", "slnx"])
            || (unity_project && unity_generated_directory(relative))
            || relative
                .components()
                .any(|part| generated_directory(part.as_os_str()))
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

fn has_extension(path: &Path, extensions: &[&str]) -> bool {
    path.extension().is_some_and(|extension| {
        extensions
            .iter()
            .any(|expected| extension.eq_ignore_ascii_case(expected))
    })
}

fn generated_directory(name: &std::ffi::OsStr) -> bool {
    [".git", ".vs", ".zed", "bin", "obj"]
        .iter()
        .any(|excluded| name.eq_ignore_ascii_case(excluded))
}

fn unity_generated_directory(path: &Path) -> bool {
    path.components().next().is_some_and(|component| {
        ["Library", "Temp", "Logs", "UserSettings"]
            .iter()
            .any(|generated| component.as_os_str().eq_ignore_ascii_case(generated))
    })
}
