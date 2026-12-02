use std::ops::Range;

use editor::{Editor, hover_links::HoverLink};
use file_icons::FileIcons;
use gpui::{
    Action, Entity, EventEmitter, FocusHandle, Focusable, ScrollStrategy, TaskExt as _,
    UniformListScrollHandle, WeakEntity, actions, uniform_list,
};
use project::{Location, LocationLink, Project};
use settings::Settings as _;
use ui::{
    IconButtonShape, ListItem, ListItemSpacing, Tab, TabBar, TabPosition, Tooltip, prelude::*,
};
use util::ResultExt as _;
use workspace::{
    Workspace,
    dock::{DockPosition, Panel, PanelEvent},
    item::ItemSettings,
    pane::NavigationEntry,
};

use crate::{LocationMatch, ReferenceQuery, render_matched_line};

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

#[derive(Clone, Copy, PartialEq, Eq)]
pub(super) enum OpenReferenceTab {
    Background,
    Activate,
    Pin,
}

pub(super) fn show(
    query: ReferenceQuery,
    matches: Vec<LocationMatch>,
    origin: Option<NavigationEntry>,
    disposition: OpenReferenceTab,
    workspace: &mut Workspace,
    window: &mut Window,
    cx: &mut Context<Workspace>,
) {
    let reveal = ensure_panel(workspace, window, cx).update(cx, |panel, cx| {
        panel.open_tab(query, matches, origin, disposition, cx)
    });
    if reveal {
        workspace.reveal_panel::<ReferencesPanel>(window, cx);
        workspace.focus_panel::<ReferencesPanel>(window, cx);
    }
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
        tab_scroll_handle: gpui::ScrollHandle::new(),
        workspace: workspace_handle,
        project,
        tabs: Vec::new(),
        active_tab: None,
        next_tab_id: 0,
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
    tab_scroll_handle: gpui::ScrollHandle,
    workspace: WeakEntity<Workspace>,
    project: Entity<Project>,
    tabs: Vec<ReferenceTab>,
    active_tab: Option<usize>,
    next_tab_id: usize,
}

struct ReferenceTab {
    id: usize,
    query: ReferenceQuery,
    pinned: bool,
    scroll_handle: UniformListScrollHandle,
    matches: Vec<LocationMatch>,
    rows: Vec<ReferenceRow>,
    selected_row: Option<usize>,
    file_count: usize,
    origin: Option<NavigationEntry>,
}

impl ReferenceTab {
    fn new(
        id: usize,
        query: ReferenceQuery,
        pinned: bool,
        matches: Vec<LocationMatch>,
        origin: Option<NavigationEntry>,
    ) -> Self {
        let mut rows = Vec::new();
        let mut file_count = 0;
        let mut first_match = 0;
        for group in matches.chunk_by(|left, right| left.path == right.path) {
            let count = group.len();
            rows.push(ReferenceRow::File { first_match, count });
            rows.extend((first_match..first_match + count).map(ReferenceRow::Match));
            first_match += count;
            file_count += 1;
        }
        let selected_row = rows
            .iter()
            .position(|row| matches!(row, ReferenceRow::Match(_)));
        Self {
            id,
            query,
            pinned,
            scroll_handle: UniformListScrollHandle::new(),
            matches,
            rows,
            selected_row,
            file_count,
            origin,
        }
    }
}

impl ReferencesPanel {
    fn open_tab(
        &mut self,
        query: ReferenceQuery,
        matches: Vec<LocationMatch>,
        origin: Option<NavigationEntry>,
        disposition: OpenReferenceTab,
        cx: &mut Context<Self>,
    ) -> bool {
        let pinned = disposition == OpenReferenceTab::Pin;
        let reusable = self
            .tabs
            .iter()
            .enumerate()
            .filter(|(_, tab)| !tab.pinned && tab.query.matches_source(&query, cx))
            .max_by_key(|(_, tab)| tab.query.order);

        let index = match reusable {
            Some((index, tab)) if tab.query.order <= query.order => {
                self.tabs[index] = ReferenceTab::new(tab.id, query, pinned, matches, origin);
                index
            }
            Some(_) if !pinned => return false,
            _ => {
                let index = self.tabs.len();
                let id = self.next_tab_id;
                self.next_tab_id += 1;
                self.tabs
                    .push(ReferenceTab::new(id, query, pinned, matches, origin));
                index
            }
        };

        let reveal = disposition != OpenReferenceTab::Background;
        if reveal || self.active_tab.is_none() {
            self.activate_tab(index, cx);
        } else {
            cx.notify();
        }
        reveal
    }

    fn active_results(&self) -> Option<&ReferenceTab> {
        self.tabs.get(self.active_tab?)
    }

    fn active_results_mut(&mut self) -> Option<&mut ReferenceTab> {
        self.tabs.get_mut(self.active_tab?)
    }

    fn tab_index(&self, id: usize) -> Option<usize> {
        self.tabs.iter().position(|tab| tab.id == id)
    }

    pub(super) fn activate_tab(&mut self, index: usize, cx: &mut Context<Self>) {
        if index < self.tabs.len() {
            self.active_tab = Some(index);
            self.tab_scroll_handle.scroll_to_item(index);
            cx.notify();
        }
    }

    pub(super) fn close_tab(&mut self, index: usize, cx: &mut Context<Self>) {
        if index >= self.tabs.len() {
            return;
        }
        self.tabs.remove(index);
        if let Some(active) = self.active_tab {
            self.active_tab = if self.tabs.is_empty() {
                None
            } else if index < active {
                Some(active - 1)
            } else {
                Some(active.min(self.tabs.len() - 1))
            };
        }
        if let Some(active) = self.active_tab {
            self.tab_scroll_handle.scroll_to_item(active);
        }
        cx.notify();
    }

    pub(super) fn toggle_active_tab_pin(&mut self, cx: &mut Context<Self>) {
        if let Some(tab) = self.active_results_mut() {
            tab.pinned = !tab.pinned;
            cx.notify();
        }
    }

    #[cfg(test)]
    pub(super) fn tab_count(&self) -> usize {
        self.tabs.len()
    }

    #[cfg(test)]
    pub(super) fn active_tab_index(&self) -> Option<usize> {
        self.active_tab
    }

    #[cfg(test)]
    pub(super) fn active_tab_is_pinned(&self) -> bool {
        self.active_results().is_some_and(|tab| tab.pinned)
    }

    pub(super) fn result_count(&self) -> usize {
        self.active_results().map_or(0, |tab| tab.matches.len())
    }

    pub(super) fn file_count(&self) -> usize {
        self.active_results().map_or(0, |tab| tab.file_count)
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
        let Some(tab) = self.active_results_mut() else {
            return;
        };
        let Some(selected) = tab.selected_row else {
            return;
        };
        let is_match = |row: &ReferenceRow| matches!(row, ReferenceRow::Match(_));
        let adjacent = if previous {
            tab.rows
                .get(..selected)
                .and_then(|rows| rows.iter().rposition(is_match))
        } else {
            tab.rows
                .get(selected + 1..)
                .and_then(|rows| rows.iter().position(is_match))
                .map(|index| selected + 1 + index)
        };
        if let Some(adjacent) = adjacent {
            tab.selected_row = Some(adjacent);
            tab.scroll_handle
                .scroll_to_item(adjacent, ScrollStrategy::Center);
            cx.notify();
        }
    }

    pub(super) fn open_selected(&mut self, window: &mut Window, cx: &mut Context<Self>) {
        let Some(tab) = self.active_results_mut() else {
            return;
        };
        let Some(ReferenceRow::Match(index)) = tab.selected_row.and_then(|row| tab.rows.get(row))
        else {
            return;
        };
        let Some(location_match) = tab.matches.get(*index) else {
            return;
        };
        let location = Location {
            buffer: location_match.buffer.clone(),
            range: location_match.anchor_range.clone(),
        };
        let origin = tab.origin.take();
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
        let tab = self.active_results()?;
        let row = match *tab.rows.get(index)? {
            ReferenceRow::File { first_match, count } => {
                let location = tab.matches.get(first_match)?;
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
                let location = tab.matches.get(match_index)?;
                let tab_id = tab.id;
                ListItem::new(index)
                    .spacing(ListItemSpacing::Sparse)
                    .inset(true)
                    .toggle_state(tab.selected_row == Some(index))
                    .on_click(cx.listener(move |panel, _, window, cx| {
                        let Some(active) =
                            panel.active_results_mut().filter(|tab| tab.id == tab_id)
                        else {
                            return;
                        };
                        active.selected_row = Some(index);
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

impl ReferencesPanel {
    fn render_tab_bar(&self, cx: &mut Context<Self>) -> TabBar {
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
        let active_tab = self.active_results();

        TabBar::new("reference-query-tabs")
            .track_scroll(&self.tab_scroll_handle)
            .start_child(Label::new("References"))
            .children(self.tabs.iter().enumerate().map(|(index, tab)| {
                let tab_id = tab.id;
                let active = Some(index) == self.active_tab;
                let tab_position = if index == 0 {
                    TabPosition::First
                } else if index + 1 == self.tabs.len() {
                    TabPosition::Last
                } else if let Some(active_index) = self.active_tab {
                    TabPosition::Middle(index.cmp(&active_index))
                } else {
                    TabPosition::Last
                };
                Tab::new(("reference-query-tab", tab_id))
                    .position(tab_position)
                    .toggle_state(active)
                    .start_slot::<Icon>(tab.pinned.then(|| {
                        Icon::new(IconName::Pin)
                            .size(IconSize::Small)
                            .color(Color::Muted)
                    }))
                    .child(
                        div().max_w(rems(12.)).child(
                            Label::new(tab.query.title.clone())
                                .size(LabelSize::Small)
                                .truncate(),
                        ),
                    )
                    .tooltip(Tooltip::text(tab.query.tooltip.clone()))
                    .on_click(cx.listener(move |panel, _, window, cx| {
                        if let Some(index) = panel.tab_index(tab_id) {
                            panel.activate_tab(index, cx);
                            panel.focus_handle.focus(window, cx);
                        }
                    }))
                    .end_slot(
                        IconButton::new("close-reference-tab", IconName::Close)
                            .shape(IconButtonShape::Square)
                            .size(ButtonSize::None)
                            .icon_size(IconSize::Small)
                            .icon_color(Color::Muted)
                            .tooltip(Tooltip::text("Close Query Tab"))
                            .on_click(cx.listener(move |panel, _, _, cx| {
                                cx.stop_propagation();
                                if let Some(index) = panel.tab_index(tab_id) {
                                    panel.close_tab(index, cx);
                                }
                            })),
                    )
            }))
            .end_child(
                h_flex()
                    .gap_1()
                    .when(count > 0, |this| {
                        this.child(
                            Label::new(results_label)
                                .size(LabelSize::Small)
                                .color(Color::Muted),
                        )
                    })
                    .when_some(active_tab, |this, tab| {
                        let tab_id = tab.id;
                        let (icon, tooltip) = if tab.pinned {
                            (IconName::Unpin, "Unpin Query")
                        } else {
                            (IconName::Pin, "Pin Query")
                        };
                        this.child(
                            IconButton::new("pin-reference-tab", icon)
                                .shape(IconButtonShape::Square)
                                .icon_size(IconSize::Small)
                                .tooltip(Tooltip::text(tooltip))
                                .on_click(cx.listener(move |panel, _, _, cx| {
                                    if panel.active_results().is_some_and(|tab| tab.id == tab_id) {
                                        panel.toggle_active_tab_pin(cx);
                                    }
                                })),
                        )
                    })
                    .child(
                        IconButton::new("close-references", IconName::Close)
                            .shape(IconButtonShape::Square)
                            .icon_size(IconSize::Small)
                            .tooltip(Tooltip::text("Close References"))
                            .on_click(cx.listener(|panel, _, window, cx| panel.close(window, cx))),
                    ),
            )
    }
}

impl Render for ReferencesPanel {
    fn render(&mut self, _: &mut Window, cx: &mut Context<Self>) -> impl IntoElement {
        let tab_bar = self.render_tab_bar(cx);
        let results = if let Some(tab) = self.active_results().filter(|tab| !tab.rows.is_empty()) {
            uniform_list(
                ("references-results", tab.id),
                tab.rows.len(),
                cx.processor(|panel, range: Range<usize>, _, cx| {
                    range
                        .filter_map(|index| panel.render_row(index, cx))
                        .collect()
                }),
            )
            .flex_1()
            .min_h_0()
            .track_scroll(&tab.scroll_handle)
            .into_any_element()
        } else {
            let message = if self.active_results().is_some() {
                "No references found"
            } else {
                "Run Find References to see results"
            };
            div()
                .p_3()
                .child(Label::new(message).color(Color::Muted))
                .into_any_element()
        };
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
            .child(tab_bar)
            .child(results)
    }
}
