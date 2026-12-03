use std::{
    collections::VecDeque,
    ops::Range,
    path::{Path, PathBuf},
    process::{Command, ExitStatus, Stdio},
};

use anyhow::{Context as _, Result};
use futures::{
    AsyncBufReadExt as _, AsyncRead,
    channel::oneshot,
    future::{self, Either},
    io::BufReader,
};
use gpui::{
    Action, AsyncWindowContext, ClipboardItem, Entity, EventEmitter, FocusHandle, Focusable,
    ListHorizontalSizingBehavior, UniformListScrollHandle, WeakEntity, actions, uniform_list,
};
use project::{Project, Worktree, trusted_worktrees::TrustedWorktrees};
use ui::{IconButtonShape, Tooltip, prelude::*};
use util::{ResultExt as _, command::new_std_command, process::Child};
use workspace::{
    Workspace,
    dock::{DockPosition, Panel, PanelEvent},
};

actions!(
    workspace,
    [
        /// Shows the .NET Build panel.
        ToggleDotnetBuildPanel,
    ]
);

const MAX_OUTPUT_LINES: usize = 10_000;

#[derive(Clone, Copy)]
pub(super) enum BuildAction {
    Build,
    Stop,
    Rebuild,
}

pub(super) fn init(cx: &mut App) {
    cx.observe_new(|workspace: &mut Workspace, _, _: &mut Context<Workspace>| {
        workspace.register_action(|workspace, _: &ToggleDotnetBuildPanel, window, cx| {
            ensure_panel(workspace, window, cx);
            workspace.toggle_panel_focus::<DotnetBuildPanel>(window, cx);
        });
    })
    .detach();
}

pub(super) fn activate(
    workspace: &mut Workspace,
    target: PathBuf,
    legacy: bool,
    action: BuildAction,
    window: &mut Window,
    cx: &mut Context<Workspace>,
) {
    match action {
        BuildAction::Build | BuildAction::Rebuild => {
            ensure_panel(workspace, window, cx).update(cx, |panel, cx| {
                panel.select_target(target, legacy, cx);
                panel.start(matches!(action, BuildAction::Rebuild), window, cx);
            });
            workspace.reveal_panel::<DotnetBuildPanel>(window, cx);
        }
        BuildAction::Stop => {
            if let Some(panel) = workspace.panel::<DotnetBuildPanel>(cx) {
                panel.update(cx, |panel, cx| panel.stop(cx));
            }
        }
    }
}

pub(super) fn is_running(workspace: &Workspace, cx: &App) -> bool {
    workspace
        .panel::<DotnetBuildPanel>(cx)
        .is_some_and(|panel| panel.read(cx).status == BuildStatus::Running)
}

pub(super) fn is_active(workspace: &Workspace, cx: &App) -> bool {
    workspace
        .panel::<DotnetBuildPanel>(cx)
        .is_some_and(|panel| panel.read(cx).status.is_active())
}

fn ensure_panel(
    workspace: &mut Workspace,
    window: &mut Window,
    cx: &mut Context<Workspace>,
) -> Entity<DotnetBuildPanel> {
    if let Some(panel) = workspace.panel::<DotnetBuildPanel>(cx) {
        return panel;
    }
    let project = workspace.project().clone();
    let panel = cx.new(|cx| DotnetBuildPanel {
        focus: cx.focus_handle(),
        project,
        target: None,
        output: VecDeque::new(),
        scroll: UniformListScrollHandle::new(),
        status: BuildStatus::Idle,
        stop: None,
    });
    let mut last_status = BuildStatus::Idle;
    cx.observe(&panel, move |_, panel, cx| {
        let status = panel.read(cx).status;
        if status != last_status {
            last_status = status;
            cx.notify();
        }
    })
    .detach();
    workspace.add_panel(panel.clone(), window, cx);
    panel
}

#[derive(Clone)]
struct BuildTarget {
    path: PathBuf,
    legacy: bool,
}

#[derive(Clone, Copy, PartialEq, Eq)]
enum BuildStatus {
    Idle,
    Running,
    Stopping,
    Stopped,
    Succeeded,
    Failed,
}

impl BuildStatus {
    fn is_active(self) -> bool {
        matches!(self, Self::Running | Self::Stopping)
    }

    fn label(self) -> &'static str {
        match self {
            Self::Idle => "",
            Self::Running => "Building…",
            Self::Stopping => "Stopping…",
            Self::Stopped => "Stopped",
            Self::Succeeded => "Succeeded",
            Self::Failed => "Failed",
        }
    }

    fn color(self) -> Color {
        match self {
            Self::Failed => Color::Error,
            Self::Succeeded => Color::Success,
            _ => Color::Muted,
        }
    }
}

struct DotnetBuildPanel {
    focus: FocusHandle,
    project: Entity<Project>,
    target: Option<BuildTarget>,
    output: VecDeque<SharedString>,
    scroll: UniformListScrollHandle,
    status: BuildStatus,
    stop: Option<oneshot::Sender<()>>,
}

impl DotnetBuildPanel {
    fn select_target(&mut self, path: PathBuf, legacy: bool, cx: &mut Context<Self>) {
        if self.status.is_active() {
            return;
        }
        if self
            .target
            .as_ref()
            .is_some_and(|current| current.path != path)
        {
            self.status = BuildStatus::Idle;
            self.output.clear();
            self.scroll = UniformListScrollHandle::new();
        }
        self.target = Some(BuildTarget { path, legacy });
        cx.notify();
    }

    fn start(&mut self, rebuild: bool, window: &mut Window, cx: &mut Context<Self>) {
        if self.status.is_active() {
            return;
        }
        let Some(target) = self.target.clone() else {
            return;
        };
        self.output.clear();
        self.scroll = UniformListScrollHandle::new();
        let worktree = match self.validate_target(&target.path, cx) {
            Ok(worktree) => worktree,
            Err(error) => {
                self.status = BuildStatus::Failed;
                self.push_line(format!("{error:#}"), cx);
                return;
            }
        };
        let environment = self.project.read(cx).environment().clone();
        let environment = environment.update(cx, |environment, cx| {
            environment.worktree_environment(worktree, cx)
        });

        let (stop, stop_requested) = oneshot::channel();
        self.stop = Some(stop);
        self.status = BuildStatus::Running;
        let verb = if rebuild { "Rebuilding" } else { "Building" };
        self.push_line(format!("{verb} {}", target.path.display()), cx);
        cx.spawn_in(window, async move |panel, cx| {
            let preparation = async {
                let mut command = build_command(&target, rebuild).await?;
                if let Some(environment) = environment.await {
                    command.envs(environment);
                }
                command
                    .env("MSBUILDDISABLENODEREUSE", "1")
                    .env("MSBUILDTERMINALLOGGER", "off");
                Ok(command)
            };
            let outcome = run_build(target.legacy, preparation, stop_requested, &panel, cx).await;
            panel
                .update(cx, |panel, cx| {
                    panel.stop.take();
                    let (status, message) = match outcome {
                        Ok(None) => (BuildStatus::Stopped, "Build stopped.".to_owned()),
                        Ok(Some(exit)) if exit.success() => {
                            (BuildStatus::Succeeded, "Build succeeded.".to_owned())
                        }
                        Ok(Some(exit)) => (BuildStatus::Failed, format!("Build failed ({exit}).")),
                        Err(error) => (BuildStatus::Failed, format!("Build failed: {error:#}")),
                    };
                    panel.status = status;
                    panel.push_line(message, cx);
                })
                .log_err();
        })
        .detach();
    }

    fn validate_target(&self, path: &Path, cx: &mut App) -> Result<Entity<Worktree>> {
        let project = self.project.read(cx);
        anyhow::ensure!(project.is_local(), ".NET builds require a local workspace.");
        let (worktree, _) = project
            .find_worktree(path, cx)
            .context("The build target is outside the workspace.")?;
        let worktree_id = worktree.read(cx).id();
        let worktree_store = project.worktree_store();
        if let Some(trust) = TrustedWorktrees::try_get_global(cx) {
            anyhow::ensure!(
                trust.update(cx, |trust, cx| trust.can_trust(
                    &worktree_store,
                    worktree_id,
                    cx
                )),
                "Trust this project before running its build."
            );
        }
        Ok(worktree)
    }

    fn stop(&mut self, cx: &mut Context<Self>) {
        if let Some(stop) = self.stop.take() {
            self.status = BuildStatus::Stopping;
            if stop.send(()).is_err() {
                log::debug!(".NET build exited before cancellation was delivered");
            }
            cx.notify();
        }
    }

    fn push_line(&mut self, line: impl Into<SharedString>, cx: &mut Context<Self>) {
        if self.output.len() == MAX_OUTPUT_LINES {
            self.output.pop_front();
        }
        self.output.push_back(line.into());
        self.scroll.scroll_to_bottom();
        cx.notify();
    }
}

async fn run_build(
    legacy: bool,
    preparation: impl Future<Output = Result<Command>>,
    stop: oneshot::Receiver<()>,
    panel: &WeakEntity<DotnetBuildPanel>,
    cx: &mut AsyncWindowContext,
) -> Result<Option<ExitStatus>> {
    let (command, stop) = match future::select(Box::pin(preparation), stop).await {
        Either::Left((command, stop)) => (command?, stop),
        Either::Right(_) => return Ok(None),
    };
    let tool = command.get_program().to_string_lossy().into_owned();
    panel.update(cx, |panel, cx| panel.push_line(tool, cx))?;
    let mut child = Child::spawn(command, Stdio::null(), Stdio::piped(), Stdio::piped()).context(
        if legacy {
            "Install Visual Studio Build Tools or the .NET SDK to build this project"
        } else {
            "Install the .NET SDK to build this project"
        },
    )?;
    let stdout = child.stdout.take().context("Build output is unavailable")?;
    let stderr = child
        .stderr
        .take()
        .context("Build error output is unavailable")?;
    let wait = async move {
        let status = {
            let status = child.status();
            futures::pin_mut!(status);
            match future::select(status, stop).await {
                Either::Left((status, _)) => Some(status?),
                Either::Right(_) => None,
            }
        };
        if status.is_none() {
            child.kill().context("Stopping the .NET build")?;
            child
                .status()
                .await
                .context("Waiting for the stopped build")?;
        }
        drop(child);
        Ok::<_, anyhow::Error>(status)
    };
    let mut stderr_context = cx.clone();
    let (status, stdout, stderr) = futures::join!(
        wait,
        stream_output(stdout, panel, cx),
        stream_output(stderr, panel, &mut stderr_context),
    );
    let status = status?;
    if status.is_some() {
        stdout?;
        stderr?;
    }
    Ok(status)
}

async fn stream_output(
    stream: impl AsyncRead + Unpin,
    panel: &WeakEntity<DotnetBuildPanel>,
    cx: &mut AsyncWindowContext,
) -> Result<()> {
    let mut reader = BufReader::new(stream);
    let mut bytes = Vec::new();
    while reader.read_until(b'\n', &mut bytes).await? > 0 {
        let line = String::from_utf8_lossy(&bytes)
            .trim_end_matches(['\r', '\n'])
            .to_owned();
        panel.update(cx, |panel, cx| panel.push_line(line, cx))?;
        bytes.clear();
    }
    Ok(())
}

async fn build_command(target: &BuildTarget, rebuild: bool) -> Result<Command> {
    let directory = target
        .path
        .parent()
        .context("The build target has no containing directory")?;
    #[cfg(windows)]
    let msbuild = if target.legacy {
        find_windows_msbuild().await
    } else {
        None
    };
    #[cfg(not(windows))]
    let msbuild: Option<PathBuf> = None;
    let mut command = if let Some(msbuild) = msbuild {
        let mut command = new_std_command(msbuild);
        command.arg(&target.path).args([
            "-restore",
            "-nologo",
            "-verbosity:minimal",
            "-property:RestorePackagesConfig=true",
        ]);
        command
    } else {
        let mut command = new_std_command("dotnet");
        command
            .arg("build")
            .arg(&target.path)
            .args(["--nologo", "--verbosity", "minimal"]);
        command
    };
    if rebuild {
        command.arg("-target:Rebuild");
    }
    command
        .arg("-property:UseSharedCompilation=false")
        .current_dir(directory);
    Ok(command)
}

#[cfg(windows)]
async fn find_windows_msbuild() -> Option<PathBuf> {
    let installer = std::env::var_os("ProgramFiles(x86)").map(|directory| {
        PathBuf::from(directory)
            .join("Microsoft Visual Studio")
            .join("Installer")
            .join("vswhere.exe")
    });
    if let Some(installer) = installer {
        match util::command::new_command(installer)
            .args([
                "-latest",
                "-prerelease",
                "-products",
                "*",
                "-requires",
                "Microsoft.Component.MSBuild",
                "-find",
                r"MSBuild\**\Bin\MSBuild.exe",
                "-utf8",
            ])
            .kill_on_drop(true)
            .output()
            .await
        {
            Ok(output) if output.status.success() => {
                let path = String::from_utf8_lossy(&output.stdout);
                if let Some(msbuild) = path
                    .lines()
                    .map(|line| PathBuf::from(line.trim()))
                    .find(|path| path.is_absolute() && path.is_file())
                {
                    return Some(msbuild);
                }
            }
            Ok(output) => log::debug!(
                "Could not discover Visual Studio MSBuild: {}",
                output.status
            ),
            Err(error) => log::debug!("Could not start Visual Studio locator: {error}"),
        }
    }
    std::env::var_os("PATH").and_then(|path| {
        std::env::split_paths(&path)
            .filter(|path| path.is_absolute())
            .map(|path| path.join("MSBuild.exe"))
            .find(|path| path.is_file())
    })
}

impl Focusable for DotnetBuildPanel {
    fn focus_handle(&self, _: &App) -> FocusHandle {
        self.focus.clone()
    }
}

impl EventEmitter<PanelEvent> for DotnetBuildPanel {}

impl Panel for DotnetBuildPanel {
    fn persistent_name() -> &'static str {
        "DotnetBuildPanel"
    }

    fn panel_key() -> &'static str {
        ".NET Build"
    }

    fn position(&self, _: &Window, _: &App) -> DockPosition {
        DockPosition::Bottom
    }

    fn position_is_valid(&self, position: DockPosition) -> bool {
        position == DockPosition::Bottom
    }

    fn set_position(&mut self, _: DockPosition, _: &mut Window, _: &mut Context<Self>) {}

    fn default_size(&self, _: &Window, _: &App) -> Pixels {
        px(250.)
    }

    fn min_size(&self, _: &Window, _: &App) -> Option<Pixels> {
        Some(px(120.))
    }

    fn icon(&self, _: &Window, _: &App) -> Option<IconName> {
        Some(IconName::ToolHammer)
    }

    fn icon_tooltip(&self, _: &Window, _: &App) -> Option<&'static str> {
        Some(".NET Build")
    }

    fn toggle_action(&self) -> Box<dyn Action> {
        Box::new(ToggleDotnetBuildPanel)
    }

    fn activation_priority(&self) -> u32 {
        9
    }
}

impl Render for DotnetBuildPanel {
    fn render(&mut self, _: &mut Window, cx: &mut Context<Self>) -> impl IntoElement {
        let can_start = self.target.is_some() && !self.status.is_active();
        let target_name = self
            .target
            .as_ref()
            .and_then(|target| target.path.file_name());
        let controls = h_flex()
            .h_8()
            .flex_none()
            .px_2()
            .gap_2()
            .border_b_1()
            .border_color(cx.theme().colors().border_variant)
            .child(Label::new("Build"))
            .when_some(target_name, |row, name| {
                row.child(
                    Label::new(name.to_string_lossy().into_owned())
                        .color(Color::Muted)
                        .truncate(),
                )
            })
            .child(div().flex_1())
            .when(self.status != BuildStatus::Idle, |row| {
                row.child(Label::new(self.status.label()).color(self.status.color()))
            })
            .child(
                Button::new("dotnet-build", "Build")
                    .disabled(!can_start)
                    .on_click(cx.listener(|panel, _, window, cx| panel.start(false, window, cx))),
            )
            .child(
                Button::new("dotnet-stop", "Stop")
                    .disabled(self.status != BuildStatus::Running)
                    .on_click(cx.listener(|panel, _, _, cx| panel.stop(cx))),
            )
            .child(
                Button::new("dotnet-rebuild", "Rebuild")
                    .disabled(!can_start)
                    .on_click(cx.listener(|panel, _, window, cx| panel.start(true, window, cx))),
            )
            .child(
                IconButton::new("copy-dotnet-output", IconName::Copy)
                    .shape(IconButtonShape::Square)
                    .icon_size(IconSize::Small)
                    .disabled(self.output.is_empty())
                    .tooltip(Tooltip::text("Copy Build Output"))
                    .on_click(cx.listener(|panel, _, _, cx| {
                        let output = panel
                            .output
                            .iter()
                            .map(|line| line.as_ref())
                            .collect::<Vec<_>>()
                            .join("\n");
                        cx.write_to_clipboard(ClipboardItem::new_string(output));
                    })),
            )
            .child(
                IconButton::new("close-dotnet-build", IconName::Close)
                    .shape(IconButtonShape::Square)
                    .icon_size(IconSize::Small)
                    .tooltip(Tooltip::text("Close Build Panel"))
                    .on_click(cx.listener(|_, _, _, cx| cx.emit(PanelEvent::Close))),
            );

        v_flex()
            .size_full()
            .track_focus(&self.focus)
            .child(controls)
            .when_else(
                self.output.is_empty(),
                |view| {
                    let message = if self.target.is_some() {
                        "Run Build or Rebuild to see output."
                    } else {
                        "Select a solution or project to build."
                    };
                    view.child(div().p_2().child(Label::new(message).color(Color::Muted)))
                },
                |view| {
                    let widest_line = self
                        .output
                        .iter()
                        .enumerate()
                        .max_by_key(|(_, line)| line.len())
                        .map(|(index, _)| index);
                    view.child(
                        uniform_list(
                            "dotnet-build-output",
                            self.output.len(),
                            cx.processor(|panel, range: Range<usize>, _, cx| {
                                range
                                    .filter_map(|index| panel.output.get(index))
                                    .map(|line| {
                                        div().h_5().px_2().overflow_hidden().child(
                                            Label::new(line.clone())
                                                .size(LabelSize::Small)
                                                .buffer_font(cx),
                                        )
                                    })
                                    .collect()
                            }),
                        )
                        .flex_1()
                        .min_h_0()
                        .with_width_from_item(widest_line)
                        .with_horizontal_sizing_behavior(
                            ListHorizontalSizingBehavior::Unconstrained,
                        )
                        .track_scroll(&self.scroll),
                    )
                },
            )
    }
}
