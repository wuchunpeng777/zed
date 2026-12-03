use std::{
    path::{Path, PathBuf},
    sync::{Arc, LazyLock},
};

use anyhow::{Context as _, Result, bail, ensure};
use futures::{StreamExt as _, lock::Mutex};
use gpui::{AsyncWindowContext, Entity};
use project::{Fs, Project};

use crate::dotnet_project::{include_paths, parse_project};

static PROJECT_FILE_EDITS: LazyLock<Mutex<()>> = LazyLock::new(|| Mutex::new(()));

pub(crate) async fn edit_project_file(
    project: &Entity<Project>,
    project_file: &Path,
    cx: &mut AsyncWindowContext,
    edit: impl FnOnce(&str) -> Result<Option<String>>,
) -> Result<bool> {
    let _edit_guard = PROJECT_FILE_EDITS.lock().await;
    let fs = cx.update(|_, cx| {
        let project = project.read(cx);
        ensure!(
            project.is_local(),
            "Editing .NET project files requires a local workspace"
        );
        ensure_project_file_is_saved(project, project_file, cx)?;
        Ok::<_, anyhow::Error>(project.fs().clone())
    })??;

    let metadata = fs
        .metadata(project_file)
        .await?
        .with_context(|| format!("Project file {} no longer exists", project_file.display()))?;
    ensure!(
        !metadata.is_dir && !metadata.is_symlink && !metadata.is_fifo,
        "{} must be a regular project file",
        project_file.display(),
    );
    let source = fs
        .load(project_file)
        .await
        .with_context(|| format!("Could not read {}", project_file.display()))?;
    let Some(updated) = edit(&source)? else {
        return Ok(false);
    };

    ensure!(
        fs.load(project_file).await? == source,
        "{} was changed while preparing the project edit. Try again.",
        project_file.display(),
    );
    cx.update(|_, cx| ensure_project_file_is_saved(project.read(cx), project_file, cx))??;
    fs.atomic_write(project_file.to_path_buf(), updated)
        .await
        .with_context(|| format!("Could not update {}", project_file.display()))?;
    Ok(true)
}

fn ensure_project_file_is_saved(
    project: &Project,
    project_file: &Path,
    cx: &gpui::App,
) -> Result<()> {
    if let Some(path) = project.project_path_for_absolute_path(project_file, cx)
        && let Some(buffer) = project.get_open_buffer(&path, cx)
        && (buffer.read(cx).is_dirty() || buffer.read(cx).has_conflict())
    {
        bail!(
            "Save and resolve any conflicts in {} before editing it",
            project_file.display()
        );
    }
    Ok(())
}

pub(super) enum CreationTarget {
    Project(PathBuf),
    Worktree(Arc<Path>),
}

pub(super) async fn include_created_entry(
    project: &Entity<Project>,
    target: CreationTarget,
    path: PathBuf,
    is_directory: bool,
    cx: &mut AsyncWindowContext,
) -> Result<()> {
    let project_file = match target {
        CreationTarget::Project(project_file) => {
            let Some(root) = project_file.parent() else {
                return Ok(());
            };
            if !should_include_created_path(root, &path) {
                return Ok(());
            }
            project_file
        }
        CreationTarget::Worktree(worktree_root) => {
            let fs = project.read_with(cx, |project, _| project.fs().clone());
            let Some(project_file) =
                nearest_legacy_project(fs.as_ref(), &worktree_root, &path).await?
            else {
                return Ok(());
            };
            project_file
        }
    };
    edit_project_file(project, &project_file, cx, |source| {
        include_paths(source, &project_file, &[(path, is_directory)])
    })
    .await
    .with_context(|| {
        format!(
            "The entry was created, but could not be included in {}",
            project_file.display()
        )
    })?;
    Ok(())
}

async fn nearest_legacy_project(
    fs: &dyn Fs,
    worktree_root: &Path,
    created: &Path,
) -> Result<Option<PathBuf>> {
    if !should_include_created_path(worktree_root, created) {
        return Ok(None);
    }

    for directory in created
        .ancestors()
        .skip(1)
        .take_while(|directory| directory.starts_with(worktree_root))
    {
        let mut entries = fs.read_dir(directory).await?;
        let mut project_files = Vec::new();
        while let Some(entry) = entries.next().await {
            let entry = entry?;
            if entry
                .extension()
                .is_some_and(|extension| extension.eq_ignore_ascii_case("csproj"))
                && fs.is_file(&entry).await
            {
                project_files.push(entry);
            }
        }

        match project_files.as_slice() {
            [] => continue,
            [project_file] => {
                let source = fs.load(project_file).await?;
                let project = parse_project(&source).with_context(|| {
                    format!(
                        "Could not read project metadata from {}",
                        project_file.display()
                    )
                })?;
                return Ok(project.legacy.then(|| project_file.clone()));
            }
            _ => return Ok(None),
        }
    }
    Ok(None)
}

fn should_include_created_path(root: &Path, created: &Path) -> bool {
    created.strip_prefix(root).is_ok_and(|relative| {
        !relative.components().any(|component| {
            let part = component.as_os_str();
            [".git", ".zed", ".vs", "bin", "obj"]
                .iter()
                .any(|ignored| part.eq_ignore_ascii_case(ignored))
        }) && !crate::is_dotnet_path(created)
    })
}
