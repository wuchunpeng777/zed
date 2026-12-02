use editor::actions::QuickDefinition;
use editor::test::editor_lsp_test_context::EditorLspTestContext;
use gpui::{KeyBinding, TestAppContext};
use indoc::indoc;
use text::Point;

use super::QuickDefinitionPopup;

#[gpui::test]
async fn test_quick_definition_previews_a_single_target_until_explicit_open(
    cx: &mut TestAppContext,
) {
    cx.update(|cx| {
        crate::init(cx);
        cx.bind_keys([KeyBinding::new("escape", menu::Cancel, None)]);
    });
    let mut cx = EditorLspTestContext::new_rust(
        lsp::ServerCapabilities {
            definition_provider: Some(lsp::OneOf::Left(true)),
            ..Default::default()
        },
        cx,
    )
    .await;
    let source = indoc! {"
        fn target() {}
        fn caller() { taˇrget(); }
    "};
    cx.set_state(source);
    let _requests = cx
        .lsp
        .set_request_handler::<lsp::request::GotoDefinition, _, _>(|params, _| async move {
            Ok(Some(lsp::GotoDefinitionResponse::Scalar(lsp::Location {
                uri: params.text_document_position_params.text_document.uri,
                range: lsp::Range::new(lsp::Position::new(0, 3), lsp::Position::new(0, 9)),
            })))
        });

    let workspace = cx.workspace.clone();
    cx.dispatch_action(QuickDefinition);
    cx.run_until_parked();
    cx.update(|_, cx| {
        let popup = workspace
            .read(cx)
            .active_modal::<QuickDefinitionPopup>(cx)
            .expect("a single definition must open a preview");
        assert_eq!(popup.read(cx).locations.len(), 1);
    });
    cx.assert_editor_state(source);

    cx.simulate_keystrokes("escape");
    cx.run_until_parked();
    cx.update(|_, cx| {
        assert!(
            workspace
                .read(cx)
                .active_modal::<QuickDefinitionPopup>(cx)
                .is_none()
        );
    });
    cx.assert_editor_state(source);

    cx.dispatch_action(QuickDefinition);
    cx.run_until_parked();
    cx.dispatch_action(menu::Confirm);
    cx.run_until_parked();
    cx.update(|_, cx| {
        assert!(
            workspace
                .read(cx)
                .active_modal::<QuickDefinitionPopup>(cx)
                .is_none()
        );
    });
    cx.editor(|editor, _, cx| {
        let selection = editor
            .selections
            .newest::<Point>(&editor.display_snapshot(cx));
        assert_eq!(selection.start, Point::new(0, 3));
    });
}
