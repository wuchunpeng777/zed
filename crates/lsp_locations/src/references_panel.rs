use std::ops::Range;

use editor::{Editor, hover_links::HoverLink};
use file_icons::FileIcons;
use gpui::{
    Action, Entity, EventEmitter, FocusHandle, Focusable, ScrollStrategy, TaskExt as _,
    UniformListScrollHandle, WeakEntity, actions, uniform_list,
};
use project::{Location, LocationLink, Project};
use settings::Settings as _;
use ui::{IconButtonShape, ListItem, ListItemSpacing, Tooltip, prelude::*};
use util::ResultExt as _;
use workspace::{
    Workspace,
    dock::{DockPosition, Panel, PanelEvent},
    item::ItemSettings,
    pane::NavigationEntry,
};

use crate::{LocationMatch, render_matched_line};

actions!(
    workspace,
    [
        /// Toggles focus for the bottom References panel.
        ToggleReferencesPanel,
    ]
);

pub(super) fn init(cx: &mut App) {
    menu::init();
    cx.observe_new(|workspace: &mut Workspace, _, _: &mut Context<Workspace>| {
        workspace.register_action(|workspace, _: &ToggleReferencesPanel, window, cx| {
            ensure_panel(workspace, window, cx);
            workspace.toggle_panel_focus::<ReferencesPanel>(window, cx);
        });
    })
    .detach();
}

pub(super) fn show(
    matches: Vec<LocationMatch>,
    origin: Option<NavigationEntry>,
    workspace: &mut Workspace,
    window: &mut Window,
    cx: &mut Context<Workspace>,
) {
    ensure_panel(workspace, window, cx).update(cx, |panel, cx| {
        panel.set_matches(matches, origin);
        cx.notify();
    });
    workspace.reveal_panel::<ReferencesPanel>(window, cx);
    workspace.focus_panel::<ReferencesPanel>(window, cx);
}

fn ensure_panel(
    workspace: &mut Workspace,
    window: &mut Window,
    cx: &mut Context<Workspace>,
) -> Entity<ReferencesPanel> {
    if let Some(panel) = workspace.panel::<ReferencesPanel>(cx) {
        return panel;
    }
    let workspace_handle = cx.weak_entity();
    let project = workspace.project().clone();
    let panel = cx.new(|cx| ReferencesPanel {
        focus_handle: cx.focus_handle(),
        scroll_handle: UniformListScrollHandle::new(),
        workspace: workspace_handle,
        project,
        matches: Vec::new(),
        rows: Vec::new(),
        selected_row: None,
        file_count: 0,
        origin: None,
        has_results: false,
    });
    workspace.add_panel(panel.clone(), window, cx);
    panel
}

enum ReferenceRow {
    File { first_match: usize, count: usize },
    Match(usize),
}

pub(super) struct ReferencesPanel {
    focus_handle: FocusHandle,
    scroll_handle: UniformListScrollHandle,
    workspace: WeakEntity<Workspace>,
    project: Entity<Project>,
    matches: Vec<LocationMatch>,
    rows: Vec<ReferenceRow>,
    selected_row: Option<usize>,
    file_count: usize,
    origin: Option<NavigationEntry>,
    has_results: bool,
}

impl ReferencesPanel {
    fn set_matches(&mut self, matches: Vec<LocationMatch>, origin: Option<NavigationEntry>) {
        self.rows.clear();
        self.file_count = 0;
        let mut first_match = 0;
        for group in matches.chunk_by(|left, right| left.path == right.path) {
            let count = group.len();
            self.rows.push(ReferenceRow::File { first_match, count });
            self.rows
                .extend((first_match..first_match + count).map(ReferenceRow::Match));
            first_match += count;
            self.file_count += 1;
        }
        self.selected_row = self
            .rows
            .iter()
            .position(|row| matches!(row, ReferenceRow::Match(_)));
        self.matches = matches;
        self.origin = origin;
        self.has_results = true;
        self.scroll_handle = UniformListScrollHandle::new();
    }

    pub(super) fn result_count(&self) -> usize {
        self.matches.len()
    }

    pub(super) fn file_count(&self) -> usize {
        self.file_count
    }

    fn close(&mut self, window: &mut Window, cx: &mut Context<Self>) {
        if self.focus_handle.contains_focused(window, cx) {
            self.workspace
                .update(cx, |workspace, cx| {
                    let pane = workspace.active_pane().read(cx);
                    pane.focus_handle(cx).focus(window, cx);
                })
                .log_err();
        }
        cx.emit(PanelEvent::Close);
    }

    fn select_adjacent(&mut self, previous: bool, cx: &mut Context<Self>) {
        let Some(selected) = self.selected_row else {
            return;
        };
        let is_match = |row: &ReferenceRow| matches!(row, ReferenceRow::Match(_));
        let adjacent = if previous {
            self.rows
                .get(..selected)
                .and_then(|rows| rows.iter().rposition(is_match))
        } else {
            self.rows
                .get(selected + 1..)
                .and_then(|rows| rows.iter().position(is_match))
                .map(|index| selected + 1 + index)
        };
        if let Some(adjacent) = adjacent {
            self.selected_row = Some(adjacent);
            self.scroll_handle
                .scroll_to_item(adjacent, ScrollStrategy::Center);
            cx.notify();
        }
    }

    pub(super) fn open_selected(&mut self, window: &mut Window, cx: &mut Context<Self>) {
        let Some(ReferenceRow::Match(index)) = self.selected_row.and_then(|row| self.rows.get(row))
        else {
            return;
        };
        let Some(location_match) = self.matches.get(*index) else {
            return;
        };
        let location = Location {
            buffer: location_match.buffer.clone(),
            range: location_match.anchor_range.clone(),
        };
        let origin = self.origin.take();
        let workspace = self.workspace.clone();
        cx.spawn_in(window, async move |_, cx| {
            let editor = workspace.update_in(cx, |workspace, window, cx| {
                workspace.active_item_as::<Editor>(cx).unwrap_or_else(|| {
                    workspace.open_project_item::<Editor>(
                        None,
                        location.buffer.clone(),
                        true,
                        true,
                        true,
                        false,
                        window,
                        cx,
                    )
                })
            })?;
            let jump = editor.update_in(cx, |editor, window, cx| {
                editor.focus_handle(cx).focus(window, cx);
                if let Some(origin) = origin {
                    editor.navigate_to_hover_links(
                        None,
                        vec![HoverLink::Text(LocationLink {
                            origin: None,
                            target: location,
                        })],
                        Some(origin),
                        false,
                        window,
                        cx,
                    )
                } else {
                    editor.open_location(location, false, window, cx)
                }
            });
            let result = match jump {
                Ok(jump) => jump.await,
                Err(error) => Err(error),
            };
            if let Err(error) = result {
                workspace.update(cx, |workspace, cx| workspace.show_error(error, cx))?;
            }
            anyhow::Ok(())
        })
        .detach_and_log_err(cx);
    }

    fn render_row(&self, index: usize, cx: &mut Context<Self>) -> Option<AnyElement> {
        let row = match *self.rows.get(index)? {
            ReferenceRow::File { first_match, count } => {
                let location = self.matches.get(first_match)?;
                let path = &location.path;
                let project = self.project.read(cx);
                let path_style = project.path_style(cx);
                let root = project.worktree_for_id(path.worktree_id, cx);
                let file_name = path
                    .path
                    .file_name()
                    .map(str::to_owned)
                    .or_else(|| {
                        root.as_ref()
                            .map(|root| root.read(cx).root_name().display(path_style).into_owned())
                    })
                    .unwrap_or_default();
                let directory = path.path.parent().and_then(|parent| {
                    if project.visible_worktrees(cx).nth(1).is_some()
                        && let Some(root) = &root
                    {
                        return Some(
                            root.read(cx)
                                .root_name()
                                .join(parent)
                                .display(path_style)
                                .into_owned(),
                        );
                    }
                    (!parent.is_empty()).then(|| parent.display(path_style).into_owned())
                });
                let file_icon = ItemSettings::get_global(cx)
                    .file_icons
                    .then(|| FileIcons::get_icon(path.path.as_std_path(), cx))
                    .flatten();
                h_flex()
                    .size_full()
                    .min_w_0()
                    .px_3()
                    .gap_2()
                    .child(
                        file_icon
                            .map_or_else(|| Icon::new(IconName::File), Icon::from_path)
                            .size(IconSize::Small)
                            .color(Color::Muted),
                    )
                    .child(Label::new(file_name).size(LabelSize::Small).truncate())
                    .when_some(directory, |this, directory| {
                        this.child(
                            Label::new(directory)
                                .size(LabelSize::Small)
                                .color(Color::Muted)
                                .truncate_start(),
                        )
                    })
                    .child(
                        Label::new(count.to_string())
                            .size(LabelSize::Small)
                            .color(Color::Muted),
                    )
                    .bg(cx.theme().colors().surface_background)
                    .into_any_element()
            }
            ReferenceRow::Match(match_index) => {
                let location = self.matches.get(match_index)?;
                ListItem::new(index)
                    .spacing(ListItemSpacing::Sparse)
                    .inset(true)
                    .toggle_state(self.selected_row == Some(index))
                    .on_click(cx.listener(move |panel, _, window, cx| {
                        panel.selected_row = Some(index);
                        panel.open_selected(window, cx);
                        cx.notify();
                    }))
                    .child(
                        h_flex()
                            .w_full()
                            .min_w_0()
                            .gap_2()
                            .child(
                                Label::new(location.line_number.to_string())
                                    .size(LabelSize::Small)
                                    .color(Color::Muted),
                            )
                            .child(
                                div()
                                    .min_w_0()
                                    .truncate()
                                    .child(render_matched_line(location, cx)),
                            ),
                    )
                    .into_any_element()
            }
        };
        Some(div().h_7().w_full().child(row).into_any_element())
    }
}

impl Focusable for ReferencesPanel {
    fn focus_handle(&self, _: &App) -> FocusHandle {
        self.focus_handle.clone()
    }
}

impl EventEmitter<PanelEvent> for ReferencesPanel {}

impl Panel for ReferencesPanel {
    fn persistent_name() -> &'static str {
        "ReferencesPanel"
    }

    fn panel_key() -> &'static str {
        Self::persistent_name()
    }

    fn position(&self, _: &Window, _: &App) -> DockPosition {
        DockPosition::Bottom
    }

    fn position_is_valid(&self, position: DockPosition) -> bool {
        position == DockPosition::Bottom
    }

    fn set_position(&mut self, _: DockPosition, _: &mut Window, _: &mut Context<Self>) {}

    fn default_size(&self, _: &Window, _: &App) -> Pixels {
        px(260.)
    }

    fn min_size(&self, _: &Window, _: &App) -> Option<Pixels> {
        Some(px(140.))
    }

    fn icon(&self, _: &Window, _: &App) -> Option<IconName> {
        Some(IconName::ListTree)
    }

    fn icon_tooltip(&self, _: &Window, _: &App) -> Option<&'static str> {
        Some("References")
    }

    fn toggle_action(&self) -> Box<dyn Action> {
        Box::new(ToggleReferencesPanel)
    }

    fn activation_priority(&self) -> u32 {
        8
    }
}

impl Render for ReferencesPanel {
    fn render(&mut self, _: &mut Window, cx: &mut Context<Self>) -> impl IntoElement {
        let count = self.result_count();
        let files = self.file_count();
        let results_label = format!(
            "{count} {} in {files} {}",
            if count == 1 {
                "reference"
            } else {
                "references"
            },
            if files == 1 { "file" } else { "files" },
        );
        v_flex()
            .size_full()
            .min_h_0()
            .track_focus(&self.focus_handle)
            .key_context("ReferencesPanel")
            .on_action(cx.listener(|panel, _: &menu::SelectPrevious, _, cx| {
                panel.select_adjacent(true, cx);
            }))
            .on_action(cx.listener(|panel, _: &menu::SelectNext, _, cx| {
                panel.select_adjacent(false, cx);
            }))
            .on_action(cx.listener(|panel, _: &menu::Confirm, window, cx| {
                panel.open_selected(window, cx);
            }))
            .on_action(cx.listener(|panel, _: &menu::Cancel, window, cx| {
                panel.close(window, cx);
            }))
            .child(
                h_flex()
                    .flex_none()
                    .h_8()
                    .px_2()
                    .gap_2()
                    .border_b_1()
                    .border_color(cx.theme().colors().border_variant)
                    .child(Label::new("References"))
                    .when(count > 0, |this| {
                        this.child(
                            Label::new(results_label)
                                .size(LabelSize::Small)
                                .color(Color::Muted),
                        )
                    })
                    .child(div().flex_1())
                    .child(
                        IconButton::new("close-references", IconName::Close)
                            .shape(IconButtonShape::Square)
                            .icon_size(IconSize::Small)
                            .tooltip(Tooltip::text("Close References"))
                            .on_click(cx.listener(|panel, _, window, cx| panel.close(window, cx))),
                    ),
            )
            .when_else(
                count == 0,
                |this| {
                    let message = if self.has_results {
                        "No references found"
                    } else {
                        "Run Find References to see results"
                    };
                    this.child(div().p_3().child(Label::new(message).color(Color::Muted)))
                },
                |this| {
                    this.child(
                        uniform_list(
                            "references-results",
                            self.rows.len(),
                            cx.processor(|this, range: Range<usize>, _, cx| {
                                range
                                    .filter_map(|index| this.render_row(index, cx))
                                    .collect()
                            }),
                        )
                        .flex_1()
                        .min_h_0()
                        .track_scroll(&self.scroll_handle),
                    )
                },
            )
    }
}
