use std::{
    path::{Component, Path, PathBuf},
    sync::Arc,
};

use anyhow::{Context as _, Result, ensure};
use futures::StreamExt as _;
use project::Fs;

use crate::dotnet_project::{
    DotnetProject, SolutionProject, parse_project, path_key, relative_path, solution_projects,
};

pub(super) struct DotnetTree {
    pub(super) target: PathBuf,
    pub(super) projects: Vec<DotnetTreeProject>,
}

pub(super) struct DotnetTreeProject {
    pub(super) path: PathBuf,
    pub(super) name: String,
    pub(super) model: Result<DotnetProject>,
    key: String,
}

pub(super) fn is_solution_file(path: &Path) -> bool {
    path.extension().is_some_and(|extension| {
        extension.eq_ignore_ascii_case("sln") || extension.eq_ignore_ascii_case("slnx")
    })
}

pub(super) fn is_project_file(path: &Path) -> bool {
    path.extension()
        .is_some_and(|extension| extension.eq_ignore_ascii_case("csproj"))
}

pub(super) fn is_dotnet_file(path: &Path) -> bool {
    is_solution_file(path) || is_project_file(path)
}

impl DotnetTree {
    pub(super) async fn load(target: PathBuf, fs: Arc<dyn Fs>) -> Result<Self> {
        ensure!(
            target.is_absolute() && is_dotnet_file(&target),
            "Choose a .sln, .slnx, or .csproj file"
        );
        let projects = if is_solution_file(&target) {
            let source = fs
                .load(&target)
                .await
                .with_context(|| format!("Could not read {}", target.display()))?;
            solution_projects(&target, &source)
                .with_context(|| format!("Could not parse {}", target.display()))?
        } else {
            vec![SolutionProject {
                path: target.clone(),
                name: target
                    .file_stem()
                    .unwrap_or_default()
                    .to_string_lossy()
                    .into_owned(),
            }]
        };
        let mut projects = futures::stream::iter(
            projects
                .into_iter()
                .filter(|project| is_project_file(&project.path)),
        )
        .map(|SolutionProject { path, name }| {
            let fs = fs.clone();
            async move {
                let model = async {
                    let source = fs.load(&path).await?;
                    parse_project(&source)
                }
                .await
                .with_context(|| format!("Could not load {}", path.display()));
                DotnetTreeProject {
                    key: path_key(&path),
                    path,
                    name,
                    model,
                }
            }
        })
        .buffered(8)
        .collect::<Vec<_>>()
        .await;
        projects.sort_by(|left, right| left.name.cmp(&right.name).then(left.path.cmp(&right.path)));
        Ok(Self { target, projects })
    }

    pub(super) fn root_folder(&self) -> &Path {
        self.target.parent().unwrap_or(self.target.as_path())
    }

    pub(super) fn build_target(&self) -> (&Path, bool) {
        (
            &self.target,
            self.projects.iter().any(DotnetTreeProject::legacy),
        )
    }

    pub(super) fn project(&self, path: &Path) -> Option<&DotnetTreeProject> {
        let key = path_key(path);
        self.projects.iter().find(|project| project.key == key)
    }

    pub(super) fn shows_path(&self, path: &Path, is_directory: bool) -> bool {
        if is_dotnet_file(path) && !is_directory {
            return path_key(path) == path_key(&self.target) || self.project(path).is_some();
        }
        if is_directory && path_starts_with(&self.target, path) {
            return true;
        }
        self.projects.iter().any(|project| {
            let Some(root) = project.path.parent() else {
                return false;
            };
            if is_directory {
                return path_starts_with(root, path) || path_starts_with(path, root);
            }
            if let Ok(relative) = path.strip_prefix(root) {
                return project.shows_file(relative);
            }
            relative_path(&project.path, path).is_ok_and(|relative| project.shows_file(&relative))
        })
    }

    pub(super) fn project_for_path(
        &self,
        path: &Path,
        is_directory: bool,
    ) -> Option<&DotnetTreeProject> {
        if let Some(project) = self.project(path) {
            return Some(project);
        }

        let mut best = None;
        let mut best_score = None;
        for project in &self.projects {
            let Some(root) = project.path.parent() else {
                continue;
            };
            let Ok(relative) = relative_path(&project.path, path) else {
                continue;
            };
            let under_root = is_within_project(&relative);
            let declared = project.model.as_ref().is_ok_and(|model| {
                if is_directory {
                    model.includes_folder(&relative)
                } else {
                    model.includes_path(&relative)
                }
            });
            if !under_root && !declared {
                continue;
            }
            let score = (declared, under_root, root.components().count());
            if best_score.is_none_or(|best_score| score > best_score) {
                best = Some(project);
                best_score = Some(score);
            } else if best_score == Some(score) {
                // Several projects can share a directory (for example the Unity editor and runtime
                // projects). A file without a unique owner must not be added to an arbitrary project.
                best = None;
            }
        }
        best
    }
}

impl DotnetTreeProject {
    pub(super) fn legacy(&self) -> bool {
        self.model.as_ref().is_ok_and(|model| model.legacy)
    }

    fn shows_file(&self, relative: &Path) -> bool {
        let under_root = is_within_project(relative);
        self.model.as_ref().map_or(under_root, |model| {
            (under_root && !model.legacy) || model.includes_path(relative)
        })
    }
}

fn is_within_project(relative: &Path) -> bool {
    !relative.is_absolute() && !matches!(relative.components().next(), Some(Component::ParentDir))
}

fn path_starts_with(path: &Path, base: &Path) -> bool {
    if path.starts_with(base) {
        return true;
    }
    if cfg!(windows) {
        let base = path_key(base);
        return path_key(path)
            .strip_prefix(base.trim_end_matches('/'))
            .is_some_and(|suffix| suffix.is_empty() || suffix.starts_with('/'));
    }
    false
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn project_ownership_prefers_declarations_and_preserves_ambiguity() -> Result<()> {
        let root = if cfg!(windows) { "C:/game" } else { "/game" };
        let root = Path::new(root);
        let make_project = |path: &str, source| -> Result<DotnetTreeProject> {
            let path = root.join(path);
            Ok(DotnetTreeProject {
                key: path_key(&path),
                name: String::new(),
                path,
                model: Ok(parse_project(source)?),
            })
        };
        let tree = DotnetTree {
            target: root.join("Game.sln"),
            projects: vec![
                make_project(
                    "Runtime.csproj",
                    r#"<Project><ItemGroup><Compile Include="Assets/Runtime/**" /></ItemGroup></Project>"#,
                )?,
                make_project(
                    "Editor.csproj",
                    r#"<Project><ItemGroup><Compile Include="Assets/Editor/**" /><Compile Include="../Shared/Link.cs" /></ItemGroup></Project>"#,
                )?,
                make_project(
                    "Tests/Tests.csproj",
                    r#"<Project Sdk="Microsoft.NET.Sdk" />"#,
                )?,
            ],
        };
        let owner = |path: &Path| {
            tree.project_for_path(path, false)
                .map(|project| project.path.as_path())
        };
        assert_eq!(
            owner(&root.join("Assets/Editor/Window.cs")),
            Some(root.join("Editor.csproj").as_path())
        );
        assert_eq!(
            owner(&root.join("../Shared/Link.cs")),
            Some(root.join("Editor.csproj").as_path())
        );
        assert_eq!(
            owner(&root.join("Tests/Test.cs")),
            Some(root.join("Tests/Tests.csproj").as_path())
        );
        assert_eq!(owner(&root.join("Unowned.cs")), None);
        assert_eq!(
            owner(&root.join("Runtime.csproj")),
            Some(root.join("Runtime.csproj").as_path())
        );
        Ok(())
    }

    #[cfg(windows)]
    #[test]
    fn sdk_membership_ignores_windows_path_case() -> Result<()> {
        let path = PathBuf::from("C:/game/Client/Client.csproj");
        let tree = DotnetTree {
            target: path.clone(),
            projects: vec![DotnetTreeProject {
                key: path_key(&path),
                name: "Client".into(),
                path,
                model: Ok(parse_project(r#"<Project Sdk="Microsoft.NET.Sdk" />"#)?),
            }],
        };
        assert!(tree.shows_path(Path::new("C:/GAME/CLIENT"), true));
        assert!(tree.shows_path(Path::new("C:/GAME/CLIENT/Source"), true));
        assert!(tree.shows_path(Path::new("C:/GAME/CLIENT/Source/Main.cs"), false));
        assert!(!tree.shows_path(Path::new("C:/GAME/CLIENT_BACKUP"), true));
        assert!(!tree.shows_path(Path::new("C:/GAME/CLIENT_BACKUP/Main.cs"), false));
        Ok(())
    }
}
