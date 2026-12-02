use std::{collections::HashSet, sync::Arc};

use editor::{Editor, GotoDefinitionKind};
use gpui::{
    Bounds, DismissEvent, EventEmitter, FocusHandle, Focusable, MouseButton, Task, TaskExt as _,
    WeakEntity, anchored, point,
};
use picker::{MatchLocation, PreviewBackend, PreviewLayout, PreviewUpdate};
use project::{Location, Project};
use text::{ToOffset as _, ToPoint as _};
use ui::{Tooltip, prelude::*};
use util::ResultExt as _;
use workspace::{Item, ModalView};

#[cfg(test)]
mod tests;

pub(super) fn open(editor: &WeakEntity<Editor>, window: &mut Window, cx: &mut App) {
    let Some(editor) = editor.upgrade() else {
        return;
    };
    let source = editor.read(cx);
    let Some(workspace) = source.workspace() else {
        return;
    };
    if !source.lsp_data_enabled() {
        return;
    }
    let caret_bounds = source
        .pixel_position_of_cursor(cx)
        .and_then(|position| super::popup_anchor_bounds(source, position, cx));

    if workspace
        .read(cx)
        .active_modal::<QuickDefinitionPopup>(cx)
        .is_some()
    {
        workspace.update(cx, |workspace, cx| workspace.hide_modal(window, cx));
        return;
    }

    let request = editor.update(cx, |editor, cx| {
        editor.definition_locations_of_kind(GotoDefinitionKind::Symbol, cx)
    });
    let project = workspace.read(cx).project().clone();
    let editor = editor.downgrade();
    workspace.update(cx, |workspace, cx| {
        workspace.toggle_modal(window, cx, move |window, cx| {
            QuickDefinitionPopup::new(editor, project, caret_bounds, request, window, cx)
        });
    });
}

pub(super) struct QuickDefinitionPopup {
    source: WeakEntity<Editor>,
    focus_handle: FocusHandle,
    caret_bounds: Option<Bounds<Pixels>>,
    preview: Arc<dyn PreviewBackend>,
    locations: Vec<Location>,
    selected_index: usize,
    filename_and_line: SharedString,
    status: Option<SharedString>,
    _request: Option<Task<()>>,
}

impl QuickDefinitionPopup {
    fn new(
        source: WeakEntity<Editor>,
        project: gpui::Entity<Project>,
        caret_bounds: Option<Bounds<Pixels>>,
        request: Option<Task<anyhow::Result<Vec<Location>>>>,
        window: &mut Window,
        cx: &mut Context<Self>,
    ) -> Self {
        let status = if request.is_some() {
            "Looking up definition…"
        } else {
            "No definition found"
        };
        let request = request.map(|request| {
            cx.spawn_in(window, async move |this, cx| {
                let result = request.await;
                this.update_in(cx, |this, window, cx| {
                    match result {
                        Ok(mut locations) => {
                            let mut seen = HashSet::new();
                            locations.retain(|location| {
                                seen.insert((location.buffer.entity_id(), location.range.clone()))
                            });
                            this.locations = locations;
                            if this.locations.is_empty() {
                                this.status = Some("No definition found".into());
                            } else {
                                this.status = None;
                                this.show_selected(window, cx);
                            }
                        }
                        Err(error) => {
                            this.status = Some(format!("Could not find definition. {error}").into())
                        }
                    }
                    cx.notify();
                })
                .log_err();
            })
        });
        Self {
            source,
            focus_handle: cx.focus_handle(),
            caret_bounds,
            preview: picker_preview::scrollable_editor_preview(project, window, cx),
            locations: Vec::new(),
            selected_index: 0,
            filename_and_line: SharedString::default(),
            status: Some(status.into()),
            _request: request,
        }
    }

    fn show_selected(&mut self, window: &mut Window, cx: &mut Context<Self>) {
        let Some(location) = self.locations.get(self.selected_index) else {
            return;
        };
        let snapshot = location.buffer.read(cx).snapshot();
        let mut anchor_range = location.range.clone();
        let start = anchor_range.start.to_offset(&snapshot);
        let end = anchor_range.end.to_offset(&snapshot);
        if start > end {
            std::mem::swap(&mut anchor_range.start, &mut anchor_range.end);
        }
        let line = anchor_range.start.to_point(&snapshot).row + 1;
        self.filename_and_line = if let Some(file) = snapshot.file() {
            format!("{}:{line}", file.full_path(cx).display()).into()
        } else {
            format!("Line {line}").into()
        };
        self.preview.update(
            PreviewUpdate::from_buffer(
                location.buffer.clone(),
                MatchLocation {
                    anchor_range,
                    range: start.min(end)..start.max(end),
                },
            ),
            window,
            cx,
        );
        cx.notify();
    }

    fn select_adjacent(&mut self, previous: bool, window: &mut Window, cx: &mut Context<Self>) {
        let count = self.locations.len();
        if count < 2 {
            return;
        }
        self.selected_index = if previous {
            self.selected_index.checked_sub(1).unwrap_or(count - 1)
        } else {
            (self.selected_index + 1) % count
        };
        self.show_selected(window, cx);
    }

    fn open_selected(&mut self, window: &mut Window, cx: &mut Context<Self>) {
        let Some(location) = self.locations.get(self.selected_index).cloned() else {
            return;
        };
        let source = self.source.clone();
        cx.emit(DismissEvent);
        window.defer(cx, move |window, cx| {
            if let Some(source) = source.upgrade() {
                source
                    .update(cx, |editor, cx| {
                        editor.open_location(location, false, window, cx)
                    })
                    .detach_and_log_err(cx);
            }
        });
    }
}

impl Focusable for QuickDefinitionPopup {
    fn focus_handle(&self, _: &App) -> FocusHandle {
        self.focus_handle.clone()
    }
}

impl EventEmitter<DismissEvent> for QuickDefinitionPopup {}

impl ModalView for QuickDefinitionPopup {}

impl Render for QuickDefinitionPopup {
    fn render(&mut self, window: &mut Window, cx: &mut Context<Self>) -> impl IntoElement {
        let count = self.locations.len();
        let popup_width = (window.viewport_size().width - px(16.)).clamp(px(1.), px(680.));
        let body_height = (window.viewport_size().height * 0.48).clamp(px(1.), px(340.));
        let body = if let Some(status) = &self.status {
            div()
                .p_3()
                .child(Label::new(status.clone()).color(Color::Muted))
                .into_any_element()
        } else {
            div()
                .h(body_height)
                .overflow_hidden()
                .child(self.preview.render(PreviewLayout::Below, cx))
                .into_any_element()
        };
        let popup = v_flex()
            .id("quick-definition-popup")
            .w(popup_width)
            .overflow_hidden()
            .occlude()
            .track_focus(&self.focus_handle)
            .key_context("QuickDefinition")
            .elevation_3(cx)
            .on_mouse_down(MouseButton::Left, |_, _, cx| cx.stop_propagation())
            .on_action(cx.listener(|this, _: &menu::SelectPrevious, window, cx| {
                this.select_adjacent(true, window, cx)
            }))
            .on_action(cx.listener(|this, _: &menu::SelectNext, window, cx| {
                this.select_adjacent(false, window, cx)
            }))
            .on_action(
                cx.listener(|this, _: &menu::Confirm, window, cx| this.open_selected(window, cx)),
            )
            .on_action(cx.listener(|_, _: &menu::Cancel, _, cx| cx.emit(DismissEvent)))
            .child(
                h_flex()
                    .w_full()
                    .min_w_0()
                    .gap_2()
                    .p_2()
                    .border_b_1()
                    .border_color(cx.theme().colors().border_variant)
                    .child(Label::new("Quick Definition").size(LabelSize::Small))
                    .child(
                        div().flex_1().min_w_0().child(
                            Label::new(self.filename_and_line.clone())
                                .size(LabelSize::Small)
                                .color(Color::Muted)
                                .truncate_start(),
                        ),
                    )
                    .when(count > 1, |header| {
                        header
                            .child(
                                IconButton::new("previous-definition", IconName::ChevronLeft)
                                    .icon_size(IconSize::Small)
                                    .tooltip(Tooltip::text("Previous definition"))
                                    .on_click(cx.listener(|this, _, window, cx| {
                                        this.select_adjacent(true, window, cx)
                                    })),
                            )
                            .child(
                                Label::new(format!("{} / {count}", self.selected_index + 1))
                                    .size(LabelSize::Small),
                            )
                            .child(
                                IconButton::new("next-definition", IconName::ChevronRight)
                                    .icon_size(IconSize::Small)
                                    .tooltip(Tooltip::text("Next definition"))
                                    .on_click(cx.listener(|this, _, window, cx| {
                                        this.select_adjacent(false, window, cx)
                                    })),
                            )
                    })
                    .when(count > 0, |header| {
                        header.child(
                            Button::new("open-definition", "Open")
                                .size(ButtonSize::Compact)
                                .on_click(cx.listener(|this, _, window, cx| {
                                    this.open_selected(window, cx)
                                })),
                        )
                    })
                    .child(
                        IconButton::new("close-definition", IconName::Close)
                            .icon_size(IconSize::Small)
                            .tooltip(Tooltip::text("Close Quick Definition"))
                            .on_click(cx.listener(|_, _, _, cx| cx.emit(DismissEvent))),
                    ),
            )
            .child(body);
        if let Some(caret_bounds) = self.caret_bounds {
            anchored()
                .attach(caret_bounds, gpui::Anchor::BottomLeft)
                .offset(point(px(0.), px(4.)))
                .snap_to_window_with_margin(px(8.))
                .child(popup)
                .into_any_element()
        } else {
            popup.into_any_element()
        }
    }
}
