use std::{
    net::{IpAddr, Ipv4Addr, Ipv6Addr, SocketAddr},
    path::{Path, PathBuf},
    sync::Arc,
};

use anyhow::{Context as _, Result, bail, ensure};
use collections::HashMap;
use dap::{
    DapRegistry,
    adapters::{
        DapDelegate, DebugAdapter, DebugAdapterBinary, DebugAdapterName, DebugTaskDefinition,
        StartDebuggingRequestArguments, StartDebuggingRequestArgumentsRequest,
    },
};
use db::kvp::KeyValueStore;
use gpui::{AsyncApp, AsyncWindowContext, Entity, PathPromptOptions, WeakEntity};
use serde_json::json;
use sysinfo::{ProcessRefreshKind, RefreshKind, System, UpdateKind};
use task::{DebugScenario, TaskContext, VariableName, ZedDebugConfig};
use ui::{Tooltip, prelude::*};
use util::{
    command::new_std_command,
    paths::{PathStyle, SanitizedPath},
};
use workspace::Workspace;

use crate::{attach_modal::AttachModal, debugger_panel::DebugPanel};

const ADAPTER: &str = "unity";
const WINDOWS_ADAPTER: &str = "unity-direct";
const ADAPTER_PATH_KEY: &str = "unity-attach-adapter-path";

#[derive(Clone)]
pub(crate) struct UnityTarget {
    pub(crate) pid: u32,
    pub(crate) name: String,
    pub(crate) endpoint: SocketAddr,
    pub(crate) project_path: Option<PathBuf>,
}

pub fn render_unity_attach(
    workspace: Entity<Workspace>,
    beside_build: bool,
    cx: &App,
) -> Option<AnyElement> {
    let project = workspace.read(cx).project().read(cx);
    if !project.is_local() || project.visible_worktrees(cx).next().is_none() {
        return None;
    }
    if !beside_build
        && cx
            .try_global::<DapRegistry>()
            .and_then(|registry| registry.adapter(ADAPTER))
            .is_none()
    {
        return None;
    }
    let workspace = workspace.downgrade();
    Some(
        Button::new("unity-attach-trigger", "Attach Unity")
            .size(ButtonSize::Compact)
            .start_icon(Icon::new(IconName::Debug).size(IconSize::Small))
            .end_icon(Icon::new(IconName::ChevronDown).size(IconSize::XSmall))
            .tooltip(Tooltip::text("Attach to a running Unity Editor or Player"))
            .on_click(move |_, window, cx| {
                let workspace = workspace.clone();
                window.defer(cx, move |window, cx| {
                    if let Some(workspace) = workspace.upgrade() {
                        workspace.update(cx, |workspace, cx| show_picker(workspace, window, cx));
                    }
                });
            })
            .into_any_element(),
    )
}

fn show_picker(workspace: &mut Workspace, window: &mut Window, cx: &mut Context<Workspace>) {
    let roots = workspace
        .project()
        .read(cx)
        .visible_worktrees(cx)
        .map(|worktree| worktree.read(cx).abs_path().to_path_buf())
        .collect();
    let weak_workspace = cx.weak_entity();
    workspace.toggle_modal(window, cx, |window, cx| {
        AttachModal::new_unity(weak_workspace, roots, window, cx)
    });
}

pub(crate) fn discover(roots: Vec<PathBuf>) -> Result<Vec<UnityTarget>> {
    let listeners = local_listeners()?;
    let system = System::new_with_specifics(
        RefreshKind::nothing().with_processes(
            ProcessRefreshKind::nothing()
                .without_tasks()
                .with_cmd(UpdateKind::Always)
                .with_exe(UpdateKind::Always),
        ),
    );
    let mut targets = listeners
        .into_iter()
        .filter_map(|(pid, endpoint)| {
            let process = system.process(sysinfo::Pid::from_u32(pid))?;
            let executable = process.exe()?;
            let executable_name = executable.file_name()?.to_str()?;
            let editor = executable_name.eq_ignore_ascii_case("Unity")
                || executable_name.eq_ignore_ascii_case("Unity.exe");
            let project_path = if editor {
                process.cmd().windows(2).find_map(|pair| {
                    pair[0]
                        .eq_ignore_ascii_case("-projectPath")
                        .then(|| PathBuf::from(&pair[1]))
                })
            } else if is_unity_player(executable) {
                None
            } else {
                return None;
            };
            let name = match project_path.as_ref().and_then(|path| path.file_name()) {
                Some(name) => format!("Unity Editor · {}", name.to_string_lossy()),
                None if editor => "Unity Editor".to_owned(),
                None => format!(
                    "Unity Player · {}",
                    executable.file_stem()?.to_string_lossy()
                ),
            };
            Some(UnityTarget {
                pid,
                name,
                endpoint,
                project_path,
            })
        })
        .collect::<Vec<_>>();
    targets.sort_by(|left, right| {
        let in_workspace = |target: &UnityTarget| {
            target
                .project_path
                .as_ref()
                .is_some_and(|path| roots.iter().any(|root| related_paths(root, path)))
        };
        in_workspace(right)
            .cmp(&in_workspace(left))
            .then_with(|| left.name.cmp(&right.name))
            .then_with(|| left.pid.cmp(&right.pid))
            .then_with(|| left.endpoint.cmp(&right.endpoint))
    });
    targets.dedup_by_key(|target| (target.pid, target.endpoint));
    Ok(targets)
}

fn related_paths(left: &Path, right: &Path) -> bool {
    let left = SanitizedPath::new(left).as_path();
    let right = SanitizedPath::new(right).as_path();
    let style = PathStyle::local();
    style.strip_prefix(left, right).is_ok() || style.strip_prefix(right, left).is_ok()
}

fn is_unity_player(executable: &Path) -> bool {
    executable.with_file_name("UnityPlayer.dll").is_file()
        || executable.with_file_name("UnityPlayer.so").is_file()
        || executable
            .parent()
            .and_then(Path::parent)
            .is_some_and(|contents| contents.join("Frameworks/UnityPlayer.dylib").is_file())
}

fn unity_endpoint(mut address: SocketAddr) -> Option<SocketAddr> {
    // The Unity extension searches this same port range. The process owner's PID disambiguates editors.
    if !(56000..=56999).contains(&address.port()) {
        return None;
    }
    if address.ip().is_unspecified() {
        address.set_ip(if address.is_ipv4() {
            IpAddr::V4(Ipv4Addr::LOCALHOST)
        } else {
            IpAddr::V6(Ipv6Addr::LOCALHOST)
        });
    }
    address.ip().is_loopback().then_some(address)
}

#[cfg(windows)]
fn local_listeners() -> Result<Vec<(u32, SocketAddr)>> {
    let output = new_std_command("netstat.exe")
        .arg("-ano")
        .output()
        .context("Could not list local debug ports")?;
    ensure!(output.status.success(), "Could not list local debug ports");
    Ok(String::from_utf8_lossy(&output.stdout)
        .lines()
        .filter_map(netstat_listener)
        .collect())
}

#[cfg(windows)]
fn netstat_listener(line: &str) -> Option<(u32, SocketAddr)> {
    let mut fields = line.split_whitespace();
    if fields.next()? != "TCP" {
        return None;
    }
    let address = unity_endpoint(fields.next()?.parse().ok()?)?;
    let peer: SocketAddr = fields.next()?.parse().ok()?;
    if peer.port() != 0 || !peer.ip().is_unspecified() {
        return None;
    }
    let pid = fields.last()?.parse().ok()?;
    Some((pid, address))
}

#[cfg(not(windows))]
fn local_listeners() -> Result<Vec<(u32, SocketAddr)>> {
    let output = new_std_command("lsof")
        .args(["-nP", "-a", "-iTCP:56000-56999", "-sTCP:LISTEN", "-Fpn"])
        .output()
        .context("Could not list local Unity debug ports with lsof")?;
    ensure!(
        output.status.success() || output.status.code() == Some(1),
        "Could not list local Unity debug ports"
    );
    let mut pid = None;
    Ok(String::from_utf8_lossy(&output.stdout)
        .lines()
        .filter_map(|line| {
            if let Some(value) = line.strip_prefix('p') {
                pid = value.parse().ok();
                return None;
            }
            let address = line.strip_prefix('n')?;
            let address = address
                .strip_prefix("*:")
                .map_or_else(|| address.to_owned(), |port| format!("127.0.0.1:{port}"));
            Some((pid?, unity_endpoint(address.parse().ok()?)?))
        })
        .collect())
}

pub(crate) async fn attach(
    workspace: WeakEntity<Workspace>,
    target: UnityTarget,
    cx: &mut AsyncWindowContext,
) -> Result<()> {
    let (panel, worktree, mut scenario, default_project, store) =
        workspace.read_with(cx, |workspace, cx| {
            let panel = workspace
                .panel::<DebugPanel>(cx)
                .context("The Debug panel is still loading")?;
            let project = workspace.project().read(cx);
            let worktree = project
                .visible_worktrees(cx)
                .find(|worktree| {
                    target.project_path.as_ref().is_some_and(|path| {
                        related_paths(worktree.read(cx).abs_path().as_ref(), path)
                    })
                })
                .or_else(|| project.visible_worktrees(cx).next())
                .context("Open a Unity project before attaching")?;
            let worktree = worktree.read(cx);
            let scenario = project
                .task_store()
                .read(cx)
                .task_inventory()
                .and_then(|inventory| {
                    inventory
                        .read(cx)
                        .configured_debug_scenarios(Some(worktree.id()))
                        .map(|(_, scenario)| scenario)
                        .find(|scenario| {
                            scenario.adapter.as_ref() == ADAPTER
                                && scenario
                                    .config
                                    .get("request")
                                    .and_then(|request| request.as_str())
                                    == Some("attach")
                        })
                })
                .unwrap_or_else(|| DebugScenario {
                    adapter: ADAPTER.into(),
                    label: target.name.clone().into(),
                    build: None,
                    config: json!({"request": "attach"}),
                    tcp_connection: None,
                });
            Ok::<_, anyhow::Error>((
                panel,
                worktree.id(),
                scenario,
                worktree.abs_path().to_path_buf(),
                KeyValueStore::global(cx),
            ))
        })??;

    let config = scenario
        .config
        .as_object_mut()
        .context("Unity attach configuration must be an object")?;
    scenario.build = None;
    config.insert("endPoint".into(), json!(target.endpoint.to_string()));
    if let Some(path) = target.project_path.as_ref() {
        config.insert("projectPath".into(), json!(path));
    } else {
        config
            .entry("projectPath")
            .or_insert_with(|| json!(default_project));
    }

    if !config
        .get("adapterPath")
        .and_then(|path| path.as_str())
        .is_some_and(|path| !path.is_empty())
    {
        let default_adapter = paths::debug_adapters_dir().join("unity-dap/unity-debug-adapter.exe");
        let adapter = store
            .read_kvp(ADAPTER_PATH_KEY)?
            .map(PathBuf::from)
            .filter(|path| path.is_file())
            .or_else(|| default_adapter.is_file().then_some(default_adapter));
        let adapter = if let Some(adapter) = adapter {
            adapter
        } else {
            let prompt = cx.update(|_, cx| {
                cx.prompt_for_paths(PathPromptOptions {
                    files: true,
                    directories: false,
                    multiple: false,
                    prompt: Some("Select a Unity debug adapter (.exe or .dll)".into()),
                })
            })?;
            let Some(adapter) = prompt.await??.and_then(|paths| paths.into_iter().next()) else {
                return Ok(());
            };
            ensure!(
                adapter.is_file()
                    && adapter
                        .extension()
                        .is_some_and(|extension| extension.eq_ignore_ascii_case("exe")
                            || extension.eq_ignore_ascii_case("dll")),
                "Select a Unity debug adapter (.exe or .dll)"
            );
            store
                .write_kvp(
                    ADAPTER_PATH_KEY.into(),
                    adapter.to_string_lossy().into_owned(),
                )
                .await?;
            adapter
        };
        config.insert("adapterPath".into(), json!(adapter));
    }

    let endpoint = target.endpoint;
    let pid = target.pid;
    let use_windows_adapter = cfg!(windows)
        && scenario.tcp_connection.is_none()
        && config
            .get("adapterPath")
            .and_then(|path| path.as_str())
            .and_then(|path| Path::new(path).extension())
            .is_some_and(|extension| extension.eq_ignore_ascii_case("exe"));
    if use_windows_adapter {
        // Older versions of the Unity extension try to run .NET Framework adapters through Mono on Windows.
        scenario.adapter = WINDOWS_ADAPTER.into();
    } else {
        let installed = cx.update(|_, cx| DapRegistry::global(cx).adapter(ADAPTER).is_some())?;
        ensure!(
            installed,
            "Install the Unity Debugger extension for this Unity adapter"
        );
    }
    let still_listening = cx
        .background_spawn(async move {
            local_listeners().map(|listeners| listeners.contains(&(pid, endpoint)))
        })
        .await?;
    ensure!(
        still_listening,
        "The selected Unity process is no longer available. Reopen Attach Unity and select a process."
    );
    scenario.label = format!("{} ({})", target.name, target.pid).into();
    let task_context = TaskContext {
        task_variables: [(
            VariableName::WorktreeRoot,
            default_project.to_string_lossy().into_owned(),
        )]
        .into_iter()
        .collect(),
        cwd: Some(default_project),
        ..Default::default()
    };
    panel.update_in(cx, |panel, window, cx| {
        panel.start_session(
            scenario,
            task_context.into(),
            None,
            Some(worktree),
            window,
            cx,
        );
    })?;
    Ok(())
}

struct WindowsUnityAdapter;

pub(crate) fn register_adapter(cx: &mut App) {
    if cfg!(windows) {
        DapRegistry::global(cx).add_adapter(Arc::new(WindowsUnityAdapter));
    }
}

#[async_trait::async_trait(?Send)]
impl DebugAdapter for WindowsUnityAdapter {
    fn name(&self) -> DebugAdapterName {
        DebugAdapterName(WINDOWS_ADAPTER.into())
    }

    fn dap_schema(&self) -> serde_json::Value {
        json!({"type": "object", "properties": {"request": {"const": "attach"}, "endPoint": {"type": "string"}, "adapterPath": {"type": "string"}}})
    }

    async fn config_from_zed_format(&self, _: ZedDebugConfig) -> Result<DebugScenario> {
        bail!("Choose a Unity Editor or Player from Attach Unity")
    }

    async fn get_binary(
        &self,
        _: &Arc<dyn DapDelegate>,
        task: &DebugTaskDefinition,
        user_installed_path: Option<PathBuf>,
        user_args: Option<Vec<String>>,
        user_env: Option<HashMap<String, String>>,
        _: &mut AsyncApp,
    ) -> Result<DebugAdapterBinary> {
        let mut config = task
            .config
            .as_object()
            .cloned()
            .context("Unity attach configuration must be an object")?;
        let configured_path = config
            .remove("adapterPath")
            .and_then(|path| path.as_str().map(PathBuf::from));
        let command = user_installed_path
            .or(configured_path)
            .context("Set the path to the Unity debug adapter")?;
        ensure!(
            command.is_file(),
            "Unity debug adapter is missing: {}",
            command.display()
        );
        let endpoint: SocketAddr = config
            .remove("endPoint")
            .and_then(|address| address.as_str()?.parse().ok())
            .context("Unity attach requires a valid IP address and port")?;
        let configured_args = config
            .remove("adapterArgs")
            .map(serde_json::from_value::<Vec<String>>)
            .transpose()?;
        config.remove("projectPath");
        config.insert("address".into(), json!(endpoint.ip().to_string()));
        config.insert("port".into(), json!(endpoint.port()));
        Ok(DebugAdapterBinary {
            command: Some(command.to_string_lossy().into_owned()),
            arguments: user_args.or(configured_args).unwrap_or_default(),
            envs: user_env.unwrap_or_default(),
            cwd: None,
            connection: None,
            request_args: StartDebuggingRequestArguments {
                configuration: serde_json::Value::Object(config),
                request: StartDebuggingRequestArgumentsRequest::Attach,
            },
        })
    }
}

#[cfg(all(test, windows))]
mod tests {
    use super::netstat_listener;

    #[test]
    fn only_local_debug_listeners_are_selected() {
        assert_eq!(
            netstat_listener("TCP 0.0.0.0:56800 0.0.0.0:0 LISTENING 1234"),
            Some((1234, "127.0.0.1:56800".parse().expect("valid address"))),
        );
        assert_eq!(
            netstat_listener("TCP [::1]:56801 [::]:0 LISTENING 2345"),
            Some((2345, "[::1]:56801".parse().expect("valid address"))),
        );
        for line in [
            "TCP 127.0.0.1:56800 127.0.0.1:443 ESTABLISHED 1234",
            "TCP 127.0.0.1:55555 0.0.0.0:0 LISTENING 1234",
            "TCP 192.168.1.5:56800 0.0.0.0:0 LISTENING 1234",
            "UDP 127.0.0.1:56800 *:* 1234",
        ] {
            assert!(netstat_listener(line).is_none(), "{line}");
        }
    }
}
