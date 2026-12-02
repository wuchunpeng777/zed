use std::{sync::Arc, time::Duration};

use editor::Editor;
use futures::StreamExt as _;
use gpui::{Entity, Focusable, Modifiers, TestAppContext, VisualContext, VisualTestContext};
use language::{FakeLspAdapter, Language, LanguageConfig, LanguageMatcher, Point};
use picker::Picker;
use project::Project;
use serde_json::json;
use settings::KeymapFile;
use util::path;
use workspace::{AppState, MultiWorkspace, Workspace};

use super::{SearchEverywhereDelegate, SearchResult, Toggle, init};

async fn test_project(files: serde_json::Value, cx: &mut TestAppContext) -> Entity<Project> {
    let app_state = cx.update(|cx| {
        let app_state = AppState::test(cx);
        editor::init(cx);
        workspace::init(app_state.clone(), cx);
        init(cx);

        let keymap = if cfg!(target_os = "windows") {
            "keymaps/default-windows.json"
        } else if cfg!(target_os = "macos") {
            "keymaps/default-macos.json"
        } else {
            "keymaps/default-linux.json"
        };
        cx.bind_keys(
            KeymapFile::load_asset_allow_partial_failure(keymap, cx)
                .expect("the default keymap should load"),
        );
        app_state
    });

    let path = path!("/project");
    app_state.fs.as_fake().insert_tree(path, files).await;
    Project::test(app_state.fs.clone(), [path.as_ref()], cx).await
}

fn test_workspace(
    project: Entity<Project>,
    cx: &mut TestAppContext,
) -> (Entity<Workspace>, &mut VisualTestContext) {
    let (multi_workspace, cx) =
        cx.add_window_view(|window, cx| MultiWorkspace::test_new(project, window, cx));
    let workspace = multi_workspace.read_with(cx, |workspace, _| workspace.workspace().clone());
    (workspace, cx)
}

fn report_files() -> serde_json::Value {
    json!({
        "apricot-report.txt": "apricot-report.txt",
        "peach-report.txt": "peach-report.txt",
    })
}

fn wait_for_search(cx: &mut VisualTestContext) {
    cx.run_until_parked();
    cx.executor().advance_clock(Duration::from_secs(1));
    cx.run_until_parked();
}

#[gpui::test]
async fn test_double_shift_opens_search_and_keyboard_selection_opens_file(cx: &mut TestAppContext) {
    let project = test_project(report_files(), cx).await;
    let (workspace, cx) = test_workspace(project, cx);

    cx.simulate_modifiers_change(Modifiers::shift());
    cx.simulate_modifiers_change(Modifiers::none());
    workspace.read_with(cx, |workspace, cx| {
        assert!(
            workspace
                .active_modal::<Picker<SearchEverywhereDelegate>>(cx)
                .is_none()
        );
    });
    cx.simulate_modifiers_change(Modifiers::shift());
    cx.simulate_modifiers_change(Modifiers::none());
    let picker = workspace.read_with(cx, |workspace, cx| {
        workspace
            .active_modal::<Picker<SearchEverywhereDelegate>>(cx)
            .expect("double Shift should open Search Everywhere")
    });

    cx.simulate_input("report.txt");
    wait_for_search(cx);
    let first_index = picker.read_with(cx, |picker, _| picker.delegate.selected_index);
    cx.simulate_keystrokes("down");
    let selected_file = picker.read_with(cx, |picker, _| {
        let delegate = &picker.delegate;
        assert_ne!(delegate.selected_index, first_index);
        let Some(SearchResult::File(file)) = delegate.results.get(delegate.selected_index) else {
            panic!("the selected result should be a file");
        };
        file.label.clone()
    });

    cx.simulate_keystrokes("enter");
    workspace.read_with(cx, |workspace, cx| {
        assert!(
            workspace
                .active_modal::<Picker<SearchEverywhereDelegate>>(cx)
                .is_none()
        );
        let editor = workspace
            .active_item_as::<Editor>(cx)
            .expect("confirming the result should open an editor");
        assert_eq!(editor.read(cx).text(cx), selected_file);
    });
}

#[gpui::test]
async fn test_confirm_command_restores_editor_focus(cx: &mut TestAppContext) {
    let project = test_project(json!({}), cx).await;
    let (workspace, cx) = test_workspace(project, cx);
    let editor = cx.new_window_entity(Editor::single_line);
    workspace.update_in(cx, |workspace, window, cx| {
        workspace.add_item_to_active_pane(Box::new(editor.clone()), None, true, window, cx);
        editor.read(cx).focus_handle(cx).focus(window, cx);
    });
    cx.simulate_input("abc");

    cx.dispatch_action(Toggle);
    cx.simulate_input("backspace");
    wait_for_search(cx);
    cx.simulate_keystrokes("enter");

    workspace.update_in(cx, |workspace, window, cx| {
        assert!(
            workspace
                .active_modal::<Picker<SearchEverywhereDelegate>>(cx)
                .is_none()
        );
        let editor = editor.read(cx);
        assert!(editor.focus_handle(cx).is_focused(window));
        assert_eq!(editor.text(cx), "ab");
    });
}

#[gpui::test]
async fn test_new_query_clears_previous_file_results(cx: &mut TestAppContext) {
    let project = test_project(report_files(), cx).await;
    let (workspace, cx) = test_workspace(project, cx);
    cx.dispatch_action(Toggle);
    let picker = workspace.read_with(cx, |workspace, cx| {
        workspace
            .active_modal::<Picker<SearchEverywhereDelegate>>(cx)
            .expect("the search action should open the picker")
    });
    cx.simulate_input("apricot-report.txt");
    wait_for_search(cx);
    picker.read_with(cx, |picker, _| {
        assert!(picker.delegate.results.iter().any(
            |result| matches!(result, SearchResult::File(file) if file.label == "apricot-report.txt")
        ));
    });

    picker.update_in(cx, |picker, window, cx| {
        picker.set_query("peach-report.txt", window, cx);
    });
    wait_for_search(cx);
    picker.read_with(cx, |picker, _| {
        assert!(matches!(
            picker.delegate.results.as_slice(),
            [SearchResult::File(file)] if file.label == "peach-report.txt"
        ));
    });
    cx.simulate_keystrokes("escape");
    workspace.read_with(cx, |workspace, cx| {
        assert!(
            workspace
                .active_modal::<Picker<SearchEverywhereDelegate>>(cx)
                .is_none()
        );
        assert!(workspace.active_item_as::<Editor>(cx).is_none());
    });
}

#[gpui::test]
async fn test_confirm_symbol_opens_file_at_language_server_position(cx: &mut TestAppContext) {
    let prefix = "/* 🐚 */ fn ";
    let project = test_project(
        json!({ "symbols.rs": format!("fn first() {{}}\n{prefix}locate_target() {{}}\n") }),
        cx,
    )
    .await;
    let languages = project.read_with(cx, |project, _| project.languages().clone());
    languages.add(Arc::new(Language::new(
        LanguageConfig {
            name: "Rust".into(),
            matcher: LanguageMatcher {
                path_suffixes: vec!["rs".into()],
                ..Default::default()
            }
            .into(),
            ..Default::default()
        },
        None,
    )));
    let mut fake_servers = languages.register_fake_lsp(
        "Rust",
        FakeLspAdapter {
            capabilities: lsp::ServerCapabilities {
                workspace_symbol_provider: Some(lsp::OneOf::Left(true)),
                ..Default::default()
            },
            ..Default::default()
        },
    );
    let path = path!("/project/symbols.rs");
    let _buffer = project
        .update(cx, |project, cx| {
            project.open_local_buffer_with_lsp(path, cx)
        })
        .await
        .expect("the Rust buffer should open");
    let fake_server = fake_servers.next().await.expect("the server should start");
    let symbol_start = lsp::Position::new(1, prefix.encode_utf16().count() as u32);
    #[allow(deprecated)]
    let symbol = lsp::SymbolInformation {
        name: "locate_target".into(),
        kind: lsp::SymbolKind::FUNCTION,
        tags: None,
        deprecated: None,
        container_name: None,
        location: lsp::Location::new(
            lsp::Uri::from_file_path(path.as_ref()).expect("the fake path should be valid"),
            lsp::Range::new(symbol_start, symbol_start),
        ),
    };
    let _requests =
        fake_server.set_request_handler::<lsp::WorkspaceSymbolRequest, _, _>(move |params, _| {
            let symbol = symbol.clone();
            async move {
                Ok((params.query == "locatetarget")
                    .then(|| lsp::WorkspaceSymbolResponse::Flat(vec![symbol])))
            }
        });

    let (workspace, cx) = test_workspace(project, cx);
    cx.dispatch_action(Toggle);
    cx.simulate_input("locatetarget");
    wait_for_search(cx);
    cx.simulate_keystrokes("enter");

    workspace.read_with(cx, |workspace, cx| {
        let editor = workspace
            .active_item_as::<Editor>(cx)
            .expect("confirming the symbol should open its file");
        let editor = editor.read(cx);
        let selection = editor
            .selections
            .newest::<Point>(&editor.display_snapshot(cx));
        let expected = Point::new(1, prefix.len() as u32);
        assert_eq!(selection.range(), expected..expected);
    });
}
