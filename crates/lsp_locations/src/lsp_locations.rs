use std::any::TypeId;
use std::ops::Range;
use std::sync::Arc;

use collections::HashMap;
use editor::actions::{
    FindAllReferences, FindReferencesInPanel, GoToDeclaration, GoToDefinition, GoToImplementation,
    GoToTypeDefinition, QuickDefinition, ShowReferences,
};
use editor::hover_links::{HoverLink, OpenDefinitionLocations, OpenReferenceLens};
use editor::{Editor, EditorSettings, GotoDefinitionKind, OpenResultsIn};
use file_icons::FileIcons;
use fuzzy::StringMatchCandidate;
use gpui::{
    AnyElement, App, AppContext, AsyncWindowContext, Bounds, Context, DismissEvent, DispatchPhase,
    Entity, EventEmitter, FocusHandle, Focusable, Global, HighlightStyle, StyledText, Subscription,
    Task, TextStyle, WeakEntity, anchored, point, prelude::*, size,
};
use language::{Buffer, CharKind, HighlightId, LanguageAwareStyling};
use picker::{Picker, PickerDelegate};
use project::{Location, LocationLink, Project, ProjectPath};
use settings::{GoToDefinitionFallback, Settings as _};
use text::{Anchor, Point, ToPoint as _};
use theme_settings::ThemeSettings;
use ui::{Divider, FluentBuilder};
use ui::{ListItem, ListItemSpacing, prelude::*};
use util::ResultExt as _;
use workspace::item::ItemSettings;
use workspace::notifications::NotificationId;
use workspace::pane::NavigationEntry;
use workspace::{Item, ModalView, Toast, Workspace};

mod quick_definition;
mod reference_access;
mod references_panel;
use references_panel::OpenReferenceTab;

pub fn init(cx: &mut App) {
    references_panel::init(cx);
    cx.observe_new(register).detach();
}

fn register(editor: &mut Editor, _window: Option<&mut Window>, cx: &mut Context<Editor>) {
    if !editor.mode().is_full() {
        return;
    }
    editor
        .register_action_renderer(|editor, window, _| {
            if editor.lsp_data_enabled() {
                window.on_action(
                    TypeId::of::<OpenDefinitionLocations>(),
                    |action, phase, window, cx| {
                        if phase == DispatchPhase::Bubble {
                            handle_definition_locations(
                                action.downcast_ref().expect("definition action"),
                                window,
                                cx,
                            );
                        }
                    },
                );
                window.on_action(
                    TypeId::of::<OpenReferenceLens>(),
                    |action, phase, window, cx| {
                        if phase == DispatchPhase::Bubble
                            && let Some(action) = action.downcast_ref::<OpenReferenceLens>()
                        {
                            find_references(
                                &action.editor,
                                ReferencesDestination::Lens(action),
                                window,
                                cx,
                            );
                        }
                    },
                );
            }
        })
        .detach();
    let handle = cx.entity().downgrade();
    editor
        .register_action({
            let handle = handle.clone();
            move |_: &QuickDefinition, window, cx| {
                quick_definition::open(&handle, window, cx);
            }
        })
        .detach();
    editor
        .register_action({
            let handle = handle.clone();
            move |action: &GoToDefinition, window, cx| {
                handle_nav_action(
                    action.open_results_in,
                    LspPickerKind::Definition,
                    &handle,
                    window,
                    cx,
                );
            }
        })
        .detach();
    editor
        .register_action({
            let handle = handle.clone();
            move |action: &GoToDeclaration, window, cx| {
                handle_nav_action(
                    action.open_results_in,
                    LspPickerKind::Declaration,
                    &handle,
                    window,
                    cx,
                );
            }
        })
        .detach();
    editor
        .register_action({
            let handle = handle.clone();
            move |action: &GoToImplementation, window, cx| {
                handle_nav_action(
                    action.open_results_in,
                    LspPickerKind::Implementation,
                    &handle,
                    window,
                    cx,
                );
            }
        })
        .detach();
    editor
        .register_action({
            let handle = handle.clone();
            move |action: &GoToTypeDefinition, window, cx| {
                handle_nav_action(
                    action.open_results_in,
                    LspPickerKind::TypeDefinition,
                    &handle,
                    window,
                    cx,
                );
            }
        })
        .detach();
    editor
        .register_action({
            let handle = handle.clone();
            move |action: &FindAllReferences, window, cx| {
                handle_nav_action(
                    action.open_results_in,
                    LspPickerKind::References,
                    &handle,
                    window,
                    cx,
                );
            }
        })
        .detach();
    editor
        .register_action({
            let handle = handle.clone();
            move |_: &ShowReferences, window, cx| {
                find_references(&handle, ReferencesDestination::Popup, window, cx);
            }
        })
        .detach();
    editor
        .register_action(move |_: &FindReferencesInPanel, window, cx| {
            find_references(&handle, ReferencesDestination::Panel, window, cx);
        })
        .detach();
}

#[derive(Clone, Copy)]
enum ReferencesDestination<'a> {
    Popup,
    Panel,
    Lens(&'a OpenReferenceLens),
}

#[derive(Clone, Copy, PartialEq, Eq)]
enum ReferenceQueryKind {
    References,
    Usages,
    SuppliedLocations,
}

#[derive(Clone)]
struct ReferenceQuery {
    title: SharedString,
    tooltip: SharedString,
    order: u64,
    source: Option<(Entity<Buffer>, Anchor)>,
    kind: ReferenceQueryKind,
}

impl ReferenceQuery {
    fn at(editor: &Editor, position: editor::Anchor, kind: ReferenceQueryKind, cx: &App) -> Self {
        let mut query = Self {
            title: "References".into(),
            tooltip: "References".into(),
            order: 0,
            source: None,
            kind,
        };
        let multi_buffer = editor.buffer().read(cx);
        let snapshot = multi_buffer.snapshot(cx);
        if !snapshot.can_resolve(&position) {
            return query;
        }
        let Some((position, snapshot)) = snapshot.anchor_to_buffer_anchor(position) else {
            return query;
        };
        let Some(buffer) = multi_buffer.buffer(snapshot.remote_id()) else {
            return query;
        };
        let (word, word_kind) = snapshot.surrounding_word(position, None);
        let position = if word_kind == Some(CharKind::Word) {
            query.title = snapshot
                .text_for_range(word.clone())
                .collect::<String>()
                .into();
            snapshot.anchor_after(word.start)
        } else {
            position
        };
        let point = position.to_point(snapshot);
        if let Some(file) = snapshot.file() {
            let path = file.full_path(cx);
            query.tooltip =
                format!("{} — {}:{}", query.title, path.display(), point.row + 1).into();
        } else {
            query.tooltip = query.title.clone();
        }
        query.source = Some((buffer, position));
        query
    }

    fn matches_source(&self, other: &Self, cx: &App) -> bool {
        let (Some((buffer, position)), Some((other_buffer, other_position))) =
            (&self.source, &other.source)
        else {
            return false;
        };
        if self.kind != other.kind || self.title != other.title || buffer != other_buffer {
            return false;
        }
        let snapshot = buffer.read(cx).snapshot();
        snapshot.can_resolve(position)
            && snapshot.can_resolve(other_position)
            && snapshot.summary_for_anchor::<usize>(position)
                == snapshot.summary_for_anchor::<usize>(other_position)
    }
}

#[derive(Default)]
struct ReferenceRequests {
    latest: HashMap<WeakEntity<Workspace>, u64>,
    next_order: u64,
}

impl Global for ReferenceRequests {}

impl ReferenceRequests {
    fn next_order(&mut self) -> u64 {
        self.next_order += 1;
        self.next_order
    }
}

fn find_references(
    editor: &WeakEntity<Editor>,
    destination: ReferencesDestination<'_>,
    window: &mut Window,
    cx: &mut App,
) {
    let Some(source_editor) = editor.upgrade() else {
        return;
    };
    let Some(workspace) = source_editor.read(cx).workspace() else {
        return;
    };
    let project = workspace.read(cx).project().clone();
    let source = source_editor.read(cx);
    let (anchor, query_kind) = match destination {
        ReferencesDestination::Lens(action) => (
            action.anchor,
            if action.locations.is_some() {
                ReferenceQueryKind::SuppliedLocations
            } else {
                ReferenceQueryKind::Usages
            },
        ),
        _ => (
            source.selections.newest_anchor().head(),
            ReferenceQueryKind::References,
        ),
    };
    let mut reference_query = ReferenceQuery::at(source, anchor, query_kind, cx);
    let Some(query) = source_editor.update(cx, |editor, cx| match destination {
        ReferencesDestination::Lens(action) => match &action.locations {
            Some((server_id, locations)) => {
                Some(editor.resolve_reference_lens_locations(locations, *server_id, window, cx))
            }
            None => editor.find_references_locations_at(action.anchor, &project, cx),
        },
        _ => editor.find_all_references_locations(&project, cx),
    }) else {
        return;
    };

    let source = source_editor.read(cx);
    let popup_position = match destination {
        ReferencesDestination::Popup => source.pixel_position_of_cursor(cx),
        ReferencesDestination::Lens(action) => action.position,
        ReferencesDestination::Panel => None,
    };
    let caret_bounds =
        popup_position.and_then(|position| popup_anchor_bounds(source, position, cx));
    let show_in_panel = matches!(destination, ReferencesDestination::Panel);
    let editor = editor.clone();
    let workspace = workspace.downgrade();
    let requests = cx.default_global::<ReferenceRequests>();
    reference_query.order = requests.next_order();
    requests
        .latest
        .retain(|workspace, _| workspace.upgrade().is_some());
    requests
        .latest
        .insert(workspace.clone(), reference_query.order);

    window
        .spawn(cx, async move |cx| {
            let locations = query.await;
            workspace
                .update_in(cx, |this, window, cx| {
                    let latest = &mut cx.global_mut::<ReferenceRequests>().latest;
                    let should_activate = latest.get(&workspace) == Some(&reference_query.order);
                    if should_activate {
                        latest.remove(&workspace);
                    } else if !show_in_panel {
                        return;
                    }

                    let matches = match locations {
                        Ok(locations) => build_location_matches(&locations, cx),
                        Err(error) => {
                            this.show_error(error, cx);
                            return;
                        }
                    };
                    if show_in_panel {
                        let disposition = if should_activate {
                            OpenReferenceTab::Activate
                        } else {
                            OpenReferenceTab::Background
                        };
                        references_panel::show(
                            reference_query,
                            matches,
                            None,
                            disposition,
                            this,
                            window,
                            cx,
                        );
                    } else if matches.is_empty() {
                        show_no_results(this, LspPickerKind::References, cx);
                    } else if editor.upgrade().is_some() {
                        this.toggle_modal(window, cx, move |window, cx| {
                            LspLocationsPicker::references_popup(
                                reference_query,
                                matches,
                                project,
                                editor,
                                caret_bounds,
                                window,
                                cx,
                            )
                        });
                    }
                })
                .log_err();
        })
        .detach();
}

fn popup_anchor_bounds(
    editor: &Editor,
    position: gpui::Point<Pixels>,
    cx: &App,
) -> Option<Bounds<Pixels>> {
    if !editor.last_bounds()?.contains(&position) {
        return None;
    }
    let settings = ThemeSettings::get_global(cx);
    let line_height = settings.buffer_font_size(cx) * settings.line_height();
    Some(Bounds::new(
        point(position.x, position.y - line_height / 2.),
        size(px(1.), line_height),
    ))
}

/// Either opens the picker for the editor, or propagates the action so the
/// editor's built-in (multibuffer) handler runs. A `None` argument falls back to
/// the `lsp_results_location` setting.
fn handle_nav_action(
    open_results_in: Option<OpenResultsIn>,
    kind: LspPickerKind,
    editor: &WeakEntity<Editor>,
    window: &mut Window,
    cx: &mut App,
) {
    let open_results_in =
        open_results_in.unwrap_or_else(|| EditorSettings::get_global(cx).lsp_results_location);
    if open_results_in != OpenResultsIn::Picker {
        cx.propagate();
        return;
    }
    LspLocationsPicker::open_for_editor(kind, editor.clone(), window, cx);
}

fn handle_definition_locations(
    action: &OpenDefinitionLocations,
    window: &mut Window,
    cx: &mut App,
) {
    let action = &action.0;
    let Some(editor) = action.editor.upgrade() else {
        return;
    };
    if !editor.read(cx).lsp_data_enabled()
        || !editor
            .read(cx)
            .buffer()
            .read(cx)
            .snapshot(cx)
            .can_resolve(&action.position)
    {
        return;
    }
    let Some(workspace) = editor.read(cx).workspace() else {
        cx.propagate();
        return;
    };
    if EditorSettings::get_global(cx).lsp_results_location != OpenResultsIn::Picker
        || action
            .locations
            .iter()
            .any(|location| location.buffer.read(cx).file().is_none())
    {
        cx.propagate();
        return;
    }
    let matches = build_location_matches(&action.locations, cx);
    if matches.len() < 2 {
        cx.propagate();
        return;
    }
    let kind = match action.kind {
        GotoDefinitionKind::Symbol => LspPickerKind::Definition,
        GotoDefinitionKind::Type => LspPickerKind::TypeDefinition,
        GotoDefinitionKind::Declaration => LspPickerKind::Declaration,
        GotoDefinitionKind::Implementation => LspPickerKind::Implementation,
    };
    workspace.update(cx, |workspace, cx| {
        let project = workspace.project().clone();
        workspace.toggle_modal(window, cx, |window, cx| {
            LspLocationsPicker::new(
                kind,
                matches,
                project,
                action.editor.clone(),
                action.origin.clone(),
                None,
                window,
                cx,
            )
        });
    });
}

/// Runs the LSP query for `kind` and returns the raw locations. Returns `None`
/// (and reports any error) when there is nothing to query, so the caller stops
/// without an empty-results toast. Deduplication and dropping fileless results
/// happen later in [`build_location_matches`].
async fn run_picker_query(
    kind: LspPickerKind,
    editor: &WeakEntity<Editor>,
    workspace: &WeakEntity<Workspace>,
    project: &Entity<Project>,
    cx: &mut AsyncWindowContext,
) -> Option<Vec<Location>> {
    let query = editor
        .update(cx, |editor, cx| kind.run_query(editor, project, cx))
        .ok()
        .flatten()?;
    match query.await {
        Ok(locations) => Some(locations),
        Err(error) => {
            log::error!("LSP {kind:?} query failed: {error:#}");
            workspace
                .update(cx, |workspace, cx| workspace.show_error(error, cx))
                .log_err();
            None
        }
    }
}

/// Runs the query for `kind` and builds the displayable, deduped matches.
async fn run_picker_matches(
    kind: LspPickerKind,
    editor: &WeakEntity<Editor>,
    workspace: &WeakEntity<Workspace>,
    project: &Entity<Project>,
    cx: &mut AsyncWindowContext,
) -> Option<Vec<LocationMatch>> {
    let locations = run_picker_query(kind, editor, workspace, project, cx).await?;
    editor
        .update(cx, |_, cx| build_location_matches(&locations, cx))
        .ok()
}

fn show_no_results_toast(
    workspace: &WeakEntity<Workspace>,
    kind: LspPickerKind,
    cx: &mut AsyncWindowContext,
) {
    workspace
        .update(cx, |workspace, cx| {
            show_no_results(workspace, kind, cx);
        })
        .log_err();
}

fn show_no_results(workspace: &mut Workspace, kind: LspPickerKind, cx: &mut Context<Workspace>) {
    struct NoLspResults;
    workspace.show_toast(
        Toast::new(
            NotificationId::unique::<NoLspResults>(),
            kind.empty_message(),
        )
        .autohide(),
        cx,
    );
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum LspPickerKind {
    References,
    Definition,
    Declaration,
    Implementation,
    TypeDefinition,
}

impl LspPickerKind {
    fn placeholder(self) -> &'static str {
        match self {
            LspPickerKind::References => "Filter references…",
            LspPickerKind::Definition => "Filter definitions…",
            LspPickerKind::Declaration => "Filter declarations…",
            LspPickerKind::Implementation => "Filter implementations…",
            LspPickerKind::TypeDefinition => "Filter type definitions…",
        }
    }

    /// Message shown when the query produces no results, so the command does not
    /// appear to silently do nothing.
    fn empty_message(self) -> &'static str {
        match self {
            LspPickerKind::References => "No references found",
            LspPickerKind::Definition => "No definitions found",
            LspPickerKind::Declaration => "No declarations found",
            LspPickerKind::Implementation => "No implementations found",
            LspPickerKind::TypeDefinition => "No type definitions found",
        }
    }

    /// Runs the query for this kind against the active editor, returning the raw
    /// locations to populate the picker.
    fn run_query(
        self,
        editor: &mut Editor,
        project: &Entity<Project>,
        cx: &mut Context<Editor>,
    ) -> Option<Task<anyhow::Result<Vec<Location>>>> {
        match self {
            LspPickerKind::References => editor.find_all_references_locations(project, cx),
            LspPickerKind::Definition => {
                editor.definition_locations_of_kind(GotoDefinitionKind::Symbol, cx)
            }
            LspPickerKind::Declaration => {
                editor.definition_locations_of_kind(GotoDefinitionKind::Declaration, cx)
            }
            LspPickerKind::Implementation => {
                editor.definition_locations_of_kind(GotoDefinitionKind::Implementation, cx)
            }
            LspPickerKind::TypeDefinition => {
                editor.definition_locations_of_kind(GotoDefinitionKind::Type, cx)
            }
        }
    }
}

pub struct LspLocationsPicker {
    picker: Entity<Picker<LspLocationsDelegate>>,
    caret_bounds: Option<Bounds<Pixels>>,
    _subscription: Subscription,
}

impl LspLocationsPicker {
    fn open_for_editor(
        kind: LspPickerKind,
        editor: WeakEntity<Editor>,
        window: &mut Window,
        cx: &mut App,
    ) {
        let Some(editor) = editor.upgrade() else {
            return;
        };
        let Some(workspace) = editor.read(cx).workspace() else {
            return;
        };
        workspace.update(cx, |workspace, cx| {
            Self::open(kind, editor, workspace, window, cx);
        });
    }

    /// Opens the picker for `kind`: runs a fresh LSP query and shows the
    /// results. An empty definitions query falls back to references when the
    /// `go_to_definition_fallback` setting calls for it, matching
    /// [`Editor::go_to_definition`].
    fn open(
        kind: LspPickerKind,
        editor: Entity<Editor>,
        workspace: &mut Workspace,
        window: &mut Window,
        cx: &mut Context<Workspace>,
    ) {
        let project = workspace.project().clone();
        let fallback = EditorSettings::get_global(cx).go_to_definition_fallback;
        let editor = editor.downgrade();
        cx.spawn_in(window, async move |workspace, cx| {
            // The kind the user invoked, kept for user-facing messages even if
            // the query below falls back to references.
            let invoked_kind = kind;
            let mut kind = kind;
            let reference_query = |kind, cx: &mut AsyncWindowContext| {
                if kind == LspPickerKind::References {
                    editor
                        .read_with(cx, |editor, cx| {
                            ReferenceQuery::at(
                                editor,
                                editor.selections.newest_anchor().head(),
                                ReferenceQueryKind::References,
                                cx,
                            )
                        })
                        .log_err()
                } else {
                    None
                }
            };
            let mut query = reference_query(kind, cx);

            // Count on the built matches (not raw locations): they are deduped by
            // range and exclude fileless results, so a single distinct result
            // jumps directly and a fileless-only result reports "no results"
            // instead of opening a blank picker.
            let Some(mut matches) =
                run_picker_matches(kind, &editor, &workspace, &project, cx).await
            else {
                return;
            };

            if matches.is_empty()
                && kind == LspPickerKind::Definition
                && fallback == GoToDefinitionFallback::FindAllReferences
            {
                kind = LspPickerKind::References;
                query = reference_query(kind, cx);
                let Some(references) =
                    run_picker_matches(kind, &editor, &workspace, &project, cx).await
                else {
                    return;
                };
                matches = references;
            }

            if matches.is_empty() {
                show_no_results_toast(&workspace, invoked_kind, cx);
                return;
            }

            if matches.len() == 1 {
                if let Some(location_match) = matches.into_iter().next() {
                    let location = Location {
                        buffer: location_match.buffer,
                        range: location_match.anchor_range,
                    };
                    if let Ok(task) = editor.update_in(cx, |editor, window, cx| {
                        editor.open_location(location, false, window, cx)
                    }) {
                        task.await.log_err();
                    }
                }
                return;
            }

            workspace
                .update_in(cx, |workspace, window, cx| {
                    workspace.toggle_modal(window, cx, |window, cx| {
                        Self::new(kind, matches, project, editor, None, query, window, cx)
                    });
                })
                .log_err();
        })
        .detach();
    }

    fn new(
        kind: LspPickerKind,
        matches: Vec<LocationMatch>,
        project: Entity<Project>,
        editor: WeakEntity<Editor>,
        origin: Option<NavigationEntry>,
        reference_query: Option<ReferenceQuery>,
        window: &mut Window,
        cx: &mut Context<Self>,
    ) -> Self {
        let preview = picker_preview::editor_preview(project.clone(), window, cx);
        let delegate =
            LspLocationsDelegate::new(kind, matches, project, editor, origin, reference_query);
        let picker = cx.new(|cx| Picker::list_with_preview(delegate, preview, window, cx));
        Self::with_picker(picker, None, cx)
    }

    fn references_popup(
        query: ReferenceQuery,
        matches: Vec<LocationMatch>,
        project: Entity<Project>,
        editor: WeakEntity<Editor>,
        caret_bounds: Option<Bounds<Pixels>>,
        window: &mut Window,
        cx: &mut Context<Self>,
    ) -> Self {
        let delegate = LspLocationsDelegate::new(
            LspPickerKind::References,
            matches,
            project,
            editor,
            None,
            Some(query),
        );
        let picker = cx.new(|cx| {
            Picker::list(delegate, window, cx)
                .max_height(rems(17.))
                .reopenable(false, cx)
                .show_scrollbar(true)
        });
        Self::with_picker(picker, caret_bounds, cx)
    }

    fn with_picker(
        picker: Entity<Picker<LspLocationsDelegate>>,
        caret_bounds: Option<Bounds<Pixels>>,
        cx: &mut Context<Self>,
    ) -> Self {
        let subscription = cx.subscribe(&picker, |_, _, _: &DismissEvent, cx| {
            cx.emit(DismissEvent);
        });
        Self {
            picker,
            caret_bounds,
            _subscription: subscription,
        }
    }
}

impl ModalView for LspLocationsPicker {}

impl EventEmitter<DismissEvent> for LspLocationsPicker {}

impl Focusable for LspLocationsPicker {
    fn focus_handle(&self, cx: &App) -> FocusHandle {
        self.picker.focus_handle(cx)
    }
}

impl Render for LspLocationsPicker {
    fn render(&mut self, _window: &mut Window, _cx: &mut Context<Self>) -> impl IntoElement {
        match self.caret_bounds {
            Some(caret_bounds) => anchored()
                .attach(caret_bounds, gpui::Anchor::BottomLeft)
                .offset(point(px(0.), px(4.)))
                .snap_to_window_with_margin(px(8.))
                .child(
                    div()
                        .occlude()
                        .child(self.picker.clone())
                        .on_mouse_down(gpui::MouseButton::Left, |_, _, cx| cx.stop_propagation()),
                )
                .into_any_element(),
            None => v_flex().child(self.picker.clone()).into_any_element(),
        }
    }
}

#[derive(Clone)]
struct LocationMatch {
    path: ProjectPath,
    buffer: Entity<Buffer>,
    anchor_range: Range<Anchor>,
    range: Range<usize>,
    display_text: String,
    syntax_highlights: Vec<(Range<usize>, HighlightId)>,
    match_range: Range<usize>,
    line_number: u32,
}

impl LocationMatch {
    fn preview_update(&self) -> picker::PreviewUpdate {
        picker::PreviewUpdate::from_buffer(
            self.buffer.clone(),
            picker::MatchLocation {
                anchor_range: self.anchor_range.clone(),
                range: self.range.clone(),
            },
        )
    }
}

/// A row in the grouped display list: a non-selectable file header, a match, or
/// a separator between file groups. `selected_index` indexes into this list.
enum Entry {
    Header(ProjectPath),
    Match(usize),
    Separator,
}

struct LspLocationsDelegate {
    kind: LspPickerKind,
    project: Entity<Project>,
    editor: WeakEntity<Editor>,
    origin: Option<NavigationEntry>,
    reference_query: Option<ReferenceQuery>,
    all_matches: Vec<LocationMatch>,
    candidates: Arc<[StringMatchCandidate]>,
    matches: Vec<usize>,
    entries: Vec<Entry>,
    selected_index: usize,
    max_line_number: u32,
}

impl LspLocationsDelegate {
    fn new(
        kind: LspPickerKind,
        all_matches: Vec<LocationMatch>,
        project: Entity<Project>,
        editor: WeakEntity<Editor>,
        origin: Option<NavigationEntry>,
        reference_query: Option<ReferenceQuery>,
    ) -> Self {
        // Match against the line text and the file path, mirroring the fuzzy
        // matching every other Zed picker uses.
        let candidates = all_matches
            .iter()
            .enumerate()
            .map(|(index, location_match)| {
                StringMatchCandidate::new(
                    index,
                    &format!(
                        "{} {}",
                        location_match.display_text,
                        location_match.path.path.as_unix_str()
                    ),
                )
            })
            .collect();
        let matches = (0..all_matches.len()).collect();
        let mut this = Self {
            kind,
            project,
            editor,
            origin,
            reference_query,
            all_matches,
            candidates,
            matches,
            entries: Vec::new(),
            selected_index: 0,
            max_line_number: 0,
        };
        this.rebuild_entries();
        this
    }

    /// Rebuilds the grouped [`Self::entries`] from the filtered [`Self::matches`]:
    /// one header per file, its matches, and a separator before every group
    /// after the first. Selection snaps to the first selectable row.
    fn rebuild_entries(&mut self) {
        let mut entries = Vec::with_capacity(self.matches.len());
        let mut last_path: Option<&ProjectPath> = None;
        let mut max_line_number = 0;
        for &match_index in &self.matches {
            let location_match = &self.all_matches[match_index];
            if last_path != Some(&location_match.path) {
                if last_path.is_some() {
                    entries.push(Entry::Separator);
                }
                entries.push(Entry::Header(location_match.path.clone()));
                last_path = Some(&location_match.path);
            }
            max_line_number = max_line_number.max(location_match.line_number);
            entries.push(Entry::Match(match_index));
        }
        self.entries = entries;
        self.max_line_number = max_line_number;
        self.selected_index = self.first_selectable_index().unwrap_or(0);
    }

    fn first_selectable_index(&self) -> Option<usize> {
        self.entries
            .iter()
            .position(|entry| matches!(entry, Entry::Match(_)))
    }

    fn selected_match_index(&self) -> Option<usize> {
        match self.entries.get(self.selected_index)? {
            Entry::Match(match_index) => Some(*match_index),
            Entry::Header(_) | Entry::Separator => None,
        }
    }

    fn selected_location_match(&self) -> Option<&LocationMatch> {
        self.all_matches.get(self.selected_match_index()?)
    }

    fn open_selected(&mut self, split: bool, window: &mut Window, cx: &mut Context<Picker<Self>>) {
        let Some(location_match) = self.selected_location_match() else {
            return;
        };
        let location = Location {
            buffer: location_match.buffer.clone(),
            range: location_match.anchor_range.clone(),
        };
        let Some(editor) = self.editor.upgrade() else {
            return;
        };
        editor
            .update(cx, |editor, cx| {
                if let Some(origin) = self.origin.take() {
                    editor.navigate_to_hover_links(
                        None,
                        vec![HoverLink::Text(LocationLink {
                            origin: None,
                            target: location,
                        })],
                        Some(origin),
                        split,
                        window,
                        cx,
                    )
                } else {
                    editor.open_location(location, split, window, cx)
                }
            })
            .detach_and_log_err(cx);
        cx.emit(DismissEvent);
    }

    fn pin_to_panel(&mut self, window: &mut Window, cx: &mut Context<Picker<Self>>) {
        let Some(mut query) = self.reference_query.clone() else {
            return;
        };
        let Some(workspace) = self
            .editor
            .upgrade()
            .and_then(|editor| editor.read(cx).workspace())
        else {
            return;
        };
        let matches = self.all_matches.clone();
        let selected_match = self.selected_match_index();
        let origin = self.origin.clone();
        let requests = cx.default_global::<ReferenceRequests>();
        requests.latest.remove(&workspace.downgrade());
        query.order = requests.next_order();
        window.defer(cx, move |window, cx| {
            workspace.update(cx, |workspace, cx| {
                if workspace.active_modal::<LspLocationsPicker>(cx).is_some() {
                    workspace.hide_modal(window, cx);
                }
                references_panel::show(
                    query,
                    matches,
                    origin,
                    OpenReferenceTab::Pin { selected_match },
                    workspace,
                    window,
                    cx,
                );
            });
        });
    }
}

fn build_location_matches(locations: &[Location], cx: &App) -> Vec<LocationMatch> {
    use gpui::EntityId;
    let mut snapshots: HashMap<EntityId, language::BufferSnapshot> = HashMap::default();
    let mut matches = Vec::with_capacity(locations.len());

    for location in locations {
        let snapshot = snapshots
            .entry(location.buffer.entity_id())
            .or_insert_with(|| location.buffer.read(cx).snapshot());

        let Some(file) = snapshot.file() else {
            continue;
        };
        let path = ProjectPath {
            worktree_id: file.worktree_id(cx),
            path: file.path().clone(),
        };

        let start_offset: usize = snapshot.summary_for_anchor(&location.range.start);
        let end_offset: usize = snapshot.summary_for_anchor(&location.range.end);
        let row = snapshot.offset_to_point(start_offset).row;
        let line_start = snapshot.point_to_offset(Point::new(row, 0));
        let line_end = snapshot.point_to_offset(Point::new(row, snapshot.line_len(row)));
        let full_line: String = snapshot.text_for_range(line_start..line_end).collect();

        // The row shows the line with leading indentation trimmed. Offsets below
        // are relative to that displayed text.
        let display_text = full_line.trim_start().to_string();
        let visible_start = line_end.saturating_sub(display_text.len());
        let visible_end = line_end;

        // Precompute syntax highlights for the displayed text so rendering a row
        // never re-snapshots the buffer or re-runs highlighting.
        let mut syntax_highlights = Vec::new();
        let mut offset = 0;
        for chunk in snapshot.chunks(
            visible_start..visible_end,
            LanguageAwareStyling {
                tree_sitter: true,
                diagnostics: false,
            },
        ) {
            let chunk_len = chunk.text.len();
            if let Some(id) = chunk.syntax_highlight_id {
                syntax_highlights.push((offset..offset + chunk_len, id));
            }
            offset += chunk_len;
        }

        // The match span, clamped into the displayed text. `clamp` bounds each
        // endpoint to the line; `min`/`max` then keep the range well-ordered even
        // for a malformed/inverted LSP range (clamping alone preserves bounds but
        // not `start <= end`).
        let clamped_start = start_offset.clamp(visible_start, visible_end) - visible_start;
        let clamped_end = end_offset.clamp(visible_start, visible_end) - visible_start;
        let match_range = clamped_start.min(clamped_end)..clamped_start.max(clamped_end);

        matches.push(LocationMatch {
            path,
            buffer: location.buffer.clone(),
            anchor_range: location.range.clone(),
            range: start_offset..end_offset,
            display_text,
            syntax_highlights,
            match_range,
            line_number: row + 1,
        });
    }

    // Group by file and order by position so the grouped display list is stable,
    // then drop exact-duplicate ranges a server may report more than once.
    matches.sort_by(|a, b| a.path.cmp(&b.path).then(a.range.start.cmp(&b.range.start)));
    matches.dedup_by(|a, b| a.path == b.path && a.range == b.range);
    matches
}

impl PickerDelegate for LspLocationsDelegate {
    type ListItem = AnyElement;

    fn name() -> &'static str {
        "lsp locations picker"
    }

    fn placeholder_text(&self, _window: &mut Window, _cx: &mut App) -> std::sync::Arc<str> {
        self.kind.placeholder().into()
    }

    fn searchbar_trailer(
        &self,
        _: &mut Window,
        cx: &mut Context<Picker<Self>>,
    ) -> Option<AnyElement> {
        self.reference_query.as_ref().map(|_| {
            Button::new("pin-references", "Pin to Bottom")
                .size(ButtonSize::Compact)
                .on_click(cx.listener(|picker, _, window, cx| {
                    picker.delegate.pin_to_panel(window, cx);
                }))
                .into_any_element()
        })
    }

    fn match_count(&self) -> usize {
        self.entries.len()
    }

    fn can_select(&self, ix: usize, _window: &mut Window, _cx: &mut Context<Picker<Self>>) -> bool {
        matches!(self.entries.get(ix), Some(Entry::Match(_)))
    }

    fn selected_index(&self) -> usize {
        self.selected_index
    }

    fn select_on_hover(&self) -> bool {
        false
    }

    fn set_selected_index(
        &mut self,
        ix: usize,
        _window: &mut Window,
        _cx: &mut Context<Picker<Self>>,
    ) {
        self.selected_index = ix;
    }

    fn update_matches(
        &mut self,
        query: String,
        _window: &mut Window,
        cx: &mut Context<Picker<Self>>,
    ) -> Task<()> {
        let query = query.trim().to_owned();
        let candidates = self.candidates.clone();
        cx.spawn(async move |picker, cx| {
            let matches = if query.is_empty() {
                (0..candidates.len()).collect()
            } else {
                let string_matches = fuzzy::match_strings(
                    &candidates,
                    &query,
                    false,
                    true,
                    candidates.len(),
                    &Default::default(),
                    cx.background_executor().clone(),
                )
                .await;
                let mut indices = string_matches
                    .into_iter()
                    .map(|string_match| string_match.candidate_id)
                    .collect::<Vec<_>>();
                // Restore the file-grouped, positional order (fuzzy returns by score).
                indices.sort_unstable();
                indices
            };
            picker
                .update(cx, |picker, cx| {
                    picker.delegate.matches = matches;
                    picker.delegate.rebuild_entries();
                    cx.notify();
                })
                .ok();
        })
    }

    fn confirm(&mut self, secondary: bool, window: &mut Window, cx: &mut Context<Picker<Self>>) {
        self.open_selected(secondary, window, cx);
    }

    fn dismissed(&mut self, _window: &mut Window, cx: &mut Context<Picker<Self>>) {
        cx.emit(DismissEvent);
    }

    fn try_get_preview_data_for_match(&self, _cx: &App) -> Option<picker::PreviewUpdate> {
        self.selected_location_match()
            .map(LocationMatch::preview_update)
    }

    fn render_match(
        &self,
        ix: usize,
        selected: bool,
        _window: &mut Window,
        cx: &mut Context<Picker<Self>>,
    ) -> Option<Self::ListItem> {
        match self.entries.get(ix)? {
            Entry::Separator => Some(
                div()
                    .py(DynamicSpacing::Base04.rems(cx))
                    .child(Divider::horizontal())
                    .into_any_element(),
            ),
            Entry::Header(path) => {
                let path_style = self.project.read(cx).path_style(cx);
                let file_name = path
                    .path
                    .file_name()
                    .map(|name| name.to_string())
                    .unwrap_or_default();
                let directory = path
                    .path
                    .parent()
                    .map(|parent| parent.display(path_style))
                    .map(SharedString::new)
                    .unwrap_or_default();
                let file_icon = ItemSettings::get_global(cx)
                    .file_icons
                    .then(|| FileIcons::get_icon(path.path.as_std_path(), cx))
                    .flatten()
                    .map(|icon| {
                        Icon::from_path(icon)
                            .color(Color::Muted)
                            .size(IconSize::Small)
                    });
                Some(
                    h_flex()
                        .w_full()
                        .min_w_0()
                        .px(DynamicSpacing::Base06.rems(cx))
                        .py_1()
                        .gap_1p5()
                        .children(file_icon)
                        .child(
                            h_flex()
                                .gap_1()
                                .child(Label::new(file_name).size(LabelSize::Small))
                                .when(!directory.is_empty(), |this| {
                                    this.child(
                                        Label::new(directory)
                                            .size(LabelSize::Small)
                                            .color(Color::Muted)
                                            .truncate_start(),
                                    )
                                }),
                        )
                        .into_any_element(),
                )
            }
            Entry::Match(match_index) => {
                let location_match = self.all_matches.get(*match_index)?;
                Some(
                    ListItem::new(ix)
                        .spacing(ListItemSpacing::Sparse)
                        .inset(true)
                        .toggle_state(selected)
                        .child(
                            h_flex()
                                .w_full()
                                .min_w_0()
                                .gap_2p5()
                                .text_sm()
                                .child(
                                    h_flex()
                                        .w(rems(
                                            (self.max_line_number.max(1).ilog10() + 1) as f32 * 0.5,
                                        ))
                                        .justify_end()
                                        .child(
                                            Label::new(location_match.line_number.to_string())
                                                .color(Color::Custom(
                                                    cx.theme().colors().text_muted.opacity(0.5),
                                                )),
                                        ),
                                )
                                .child(
                                    div()
                                        .flex_1()
                                        .min_w_0()
                                        .truncate()
                                        .child(render_matched_line(location_match, cx)),
                                ),
                        )
                        .into_any_element(),
                )
            }
        }
    }
}

/// Renders the precomputed displayed line, resolving the stored syntax highlight
/// ids against the current theme and overlaying the match with a highlighted
/// background and bold weight.
fn render_matched_line(location_match: &LocationMatch, cx: &App) -> StyledText {
    let settings = ThemeSettings::get_global(cx);
    let text_style = TextStyle {
        color: cx.theme().colors().text,
        font_family: settings.buffer_font.family.clone(),
        font_features: settings.buffer_font.features.clone(),
        font_fallbacks: settings.buffer_font.fallbacks.clone(),
        font_size: settings.buffer_font_size(cx).into(),
        font_weight: settings.buffer_font.weight,
        line_height: relative(1.),
        ..Default::default()
    };

    let syntax_theme = cx.theme().syntax();
    let syntax_highlights = location_match
        .syntax_highlights
        .iter()
        .filter_map(|(range, id)| Some((range.clone(), syntax_theme.get(*id).copied()?)))
        .collect::<Vec<_>>();

    let match_style = HighlightStyle {
        background_color: Some(cx.theme().colors().search_match_background),
        font_weight: Some(gpui::FontWeight::BOLD),
        ..Default::default()
    };
    let match_highlight = (location_match.match_range.clone(), match_style);

    let highlights = gpui::combine_highlights(syntax_highlights, [match_highlight]);
    StyledText::new(location_match.display_text.clone())
        .with_default_highlights(&text_style, highlights)
}

#[cfg(test)]
mod tests {
    use super::*;
    use editor::test::editor_lsp_test_context::EditorLspTestContext;
    use gpui::{Modifiers, TestAppContext};
    use indoc::indoc;
    use std::sync::atomic::{AtomicUsize, Ordering};
    use std::{sync::Mutex, time::Duration};
    use text::OffsetRangeExt as _;
    use workspace::Item as _;

    async fn rust_cx(
        capabilities: lsp::ServerCapabilities,
        cx: &mut TestAppContext,
    ) -> EditorLspTestContext {
        EditorLspTestContext::new_rust(capabilities, cx).await
    }

    fn open(cx: &mut EditorLspTestContext, kind: LspPickerKind) {
        let editor = cx.editor.clone();
        let workspace = cx.workspace.clone();
        cx.update(|window, cx| {
            workspace.update(cx, |workspace, cx| {
                LspLocationsPicker::open(kind, editor, workspace, window, cx);
            });
        });
        cx.run_until_parked();
    }

    fn active_picker(cx: &mut EditorLspTestContext) -> Option<Entity<LspLocationsPicker>> {
        let workspace = cx.workspace.clone();
        cx.update(|_window, cx| workspace.read(cx).active_modal::<LspLocationsPicker>(cx))
    }

    fn references(uri: lsp::Uri, ranges: &[(u32, u32, u32)]) -> Vec<lsp::Location> {
        ranges
            .iter()
            .map(|&(row, start, end)| lsp::Location {
                uri: uri.clone(),
                range: lsp::Range::new(
                    lsp::Position::new(row, start),
                    lsp::Position::new(row, end),
                ),
            })
            .collect()
    }

    const SOURCE: &str = indoc! {r#"
        fn main() {
            let aˇbc = 123;
            let xyz = abc;
        }
    "#};

    #[gpui::test]
    async fn test_multiple_references_open_picker(cx: &mut TestAppContext) {
        let mut cx = rust_cx(
            lsp::ServerCapabilities {
                references_provider: Some(lsp::OneOf::Left(true)),
                ..Default::default()
            },
            cx,
        )
        .await;
        cx.set_state(SOURCE);
        cx.lsp
            .set_request_handler::<lsp::request::References, _, _>(async move |params, _| {
                let uri = params.text_document_position.text_document.uri;
                Ok(Some(references(uri, &[(1, 8, 11), (2, 14, 17)])))
            });

        open(&mut cx, LspPickerKind::References);

        assert!(
            active_picker(&mut cx).is_some(),
            "multiple references should open the picker"
        );
    }

    #[gpui::test]
    async fn test_single_result_jumps_without_picker(cx: &mut TestAppContext) {
        let mut cx = rust_cx(
            lsp::ServerCapabilities {
                references_provider: Some(lsp::OneOf::Left(true)),
                ..Default::default()
            },
            cx,
        )
        .await;
        cx.set_state(SOURCE);
        cx.lsp
            .set_request_handler::<lsp::request::References, _, _>(async move |params, _| {
                let uri = params.text_document_position.text_document.uri;
                Ok(Some(references(uri, &[(2, 14, 17)])))
            });

        open(&mut cx, LspPickerKind::References);

        assert!(
            active_picker(&mut cx).is_none(),
            "a single result should jump directly instead of opening the picker"
        );
        // The lone result at row 2 should be selected directly, moving the
        // cursor off its starting position on row 1.
        cx.assert_editor_state(indoc! {r#"
            fn main() {
                let abc = 123;
                let xyz = «abcˇ»;
            }
        "#});
    }

    #[gpui::test]
    async fn test_no_results_does_not_open_picker(cx: &mut TestAppContext) {
        let mut cx = rust_cx(
            lsp::ServerCapabilities {
                references_provider: Some(lsp::OneOf::Left(true)),
                ..Default::default()
            },
            cx,
        )
        .await;
        cx.set_state(SOURCE);
        cx.lsp
            .set_request_handler::<lsp::request::References, _, _>(async move |_params, _| {
                Ok(Some(Vec::new()))
            });

        open(&mut cx, LspPickerKind::References);

        assert!(
            active_picker(&mut cx).is_none(),
            "an empty result should not open the picker"
        );
    }

    async fn single_reference_test_context(
        cx: &mut TestAppContext,
    ) -> (EditorLspTestContext, Arc<AtomicUsize>) {
        cx.update(crate::init);
        let mut cx = rust_cx(
            lsp::ServerCapabilities {
                references_provider: Some(lsp::OneOf::Left(true)),
                ..Default::default()
            },
            cx,
        )
        .await;
        cx.set_state(SOURCE);
        let requests = Arc::new(AtomicUsize::new(0));
        cx.lsp
            .set_request_handler::<lsp::request::References, _, _>({
                let requests = requests.clone();
                move |params, _| {
                    requests.fetch_add(1, Ordering::SeqCst);
                    async move {
                        let uri = params.text_document_position.text_document.uri;
                        Ok(Some(references(uri, &[(2, 14, 17)])))
                    }
                }
            });
        (cx, requests)
    }

    fn visible_references_panel(
        cx: &mut EditorLspTestContext,
    ) -> Option<Entity<references_panel::ReferencesPanel>> {
        let workspace = cx.workspace.clone();
        cx.update(|_, cx| {
            let workspace = workspace.read(cx);
            let panel = workspace.panel::<references_panel::ReferencesPanel>(cx)?;
            let dock = workspace
                .dock_at_position(workspace::dock::DockPosition::Bottom)
                .read(cx);
            let visible_panel = dock.visible_panel()?;
            (visible_panel.panel_id() == panel.entity_id()).then_some(panel)
        })
    }

    #[gpui::test]
    async fn test_reference_lens_queries_its_declaration_without_moving_caret(
        cx: &mut TestAppContext,
    ) {
        cx.update(crate::init);
        let mut cx = rust_cx(
            lsp::ServerCapabilities {
                references_provider: Some(lsp::OneOf::Left(true)),
                ..Default::default()
            },
            cx,
        )
        .await;
        let source = indoc! {r#"
            fn main() {
                let abc = 123;
                let xˇyz = abc;
            }
        "#};
        cx.set_state(source);
        cx.lsp
            .set_request_handler::<lsp::request::References, _, _>(async move |params, _| {
                assert_eq!(
                    params.text_document_position.position,
                    lsp::Position::new(1, 8)
                );
                Ok(Some(references(
                    params.text_document_position.text_document.uri,
                    &[(1, 8, 11), (2, 14, 17)],
                )))
            });

        let editor = cx.editor.clone();
        let anchor = cx.update(|_, cx| {
            editor
                .read(cx)
                .buffer()
                .read(cx)
                .snapshot(cx)
                .anchor_before(Point::new(1, 8))
        });
        cx.dispatch_action(OpenReferenceLens {
            editor: editor.downgrade(),
            anchor,
            position: None,
            locations: None,
        });
        cx.run_until_parked();

        let popup = active_picker(&mut cx).expect("a lens should open even a single usage");
        cx.update(|_, cx| {
            let matches = &popup.read(cx).picker.read(cx).delegate.all_matches;
            assert_eq!(matches.len(), 1);
            assert_eq!(
                matches.first().map(|location| location.line_number),
                Some(3)
            );
        });
        cx.assert_editor_state(source);
    }

    #[gpui::test]
    async fn test_reference_lens_uses_supplied_locations_without_a_reference_request(
        cx: &mut TestAppContext,
    ) {
        let (mut cx, requests) = single_reference_test_context(cx).await;
        let editor = cx.editor.clone();
        let anchor = cx.update(|_, cx| editor.read(cx).selections.newest_anchor().head());
        let server_id = cx.lsp.server.server_id();
        let locations = references(cx.buffer_lsp_url.clone(), &[(1, 8, 11), (2, 14, 17)]);
        cx.dispatch_action(OpenReferenceLens {
            editor: editor.downgrade(),
            anchor,
            position: None,
            locations: Some((server_id, locations.into())),
        });
        cx.run_until_parked();

        let popup = active_picker(&mut cx).expect("the supplied locations should open a picker");
        cx.update(|window, cx| {
            let picker = popup.read(cx).picker.clone();
            picker.update(cx, |picker, cx| {
                assert_eq!(picker.delegate.all_matches.len(), 2);
                let second = picker
                    .delegate
                    .entries
                    .iter()
                    .position(|entry| matches!(entry, Entry::Match(1)))
                    .expect("second result is selectable");
                picker.set_selected_index(second, None, true, window, cx);
                picker.delegate.pin_to_panel(window, cx);
            });
        });
        cx.run_until_parked();

        let panel = visible_references_panel(&mut cx).expect("pinning opens the bottom panel");
        assert_eq!(
            cx.update(|_, cx| panel.read(cx).selected_line_number()),
            Some(3)
        );
        cx.dispatch_action(menu::SelectPrevious);
        cx.run_until_parked();
        assert_eq!(
            cx.update(|_, cx| panel.read(cx).selected_line_number()),
            Some(2)
        );
        cx.assert_editor_state(SOURCE);
        assert_eq!(requests.load(Ordering::SeqCst), 0);
    }

    #[gpui::test]
    async fn test_pin_single_reference_popup_reuses_results(cx: &mut TestAppContext) {
        let (mut cx, requests) = single_reference_test_context(cx).await;
        cx.dispatch_action(editor::actions::ShowReferences);
        cx.run_until_parked();
        let popup = active_picker(&mut cx).expect("Show References opens even a single result");
        assert!(visible_references_panel(&mut cx).is_none());
        let picker = cx.update(|_, cx| popup.read(cx).picker.clone());
        cx.update(|window, cx| {
            picker.update(cx, |picker, cx| picker.delegate.pin_to_panel(window, cx));
        });
        cx.run_until_parked();

        assert!(active_picker(&mut cx).is_none());
        let panel = visible_references_panel(&mut cx).expect("pinning opens the bottom panel");
        cx.update(|_, cx| {
            assert_eq!(panel.read(cx).tab_count(), 1);
            assert!(panel.read(cx).active_tab_is_pinned());
            assert_eq!(panel.read(cx).result_count(), 1);
            assert_eq!(panel.read(cx).file_count(), 1);
        });
        assert_eq!(requests.load(Ordering::SeqCst), 1);
    }

    #[gpui::test]
    async fn test_reference_tabs_keep_pinned_results_and_reuse_unpinned_queries(
        cx: &mut TestAppContext,
    ) {
        cx.update(crate::init);
        let mut cx = rust_cx(
            lsp::ServerCapabilities {
                references_provider: Some(lsp::OneOf::Left(true)),
                ..Default::default()
            },
            cx,
        )
        .await;
        cx.set_state(indoc! {r#"
            fn main() {
                let alˇpha = 1;
                let beta = 2;
                let _ = alpha;
                let _ = beta + beta;
            }
        "#});
        let alpha_requests = Arc::new(AtomicUsize::new(0));
        let beta_requests = Arc::new(AtomicUsize::new(0));
        cx.lsp
            .set_request_handler::<lsp::request::References, _, _>({
                let alpha_requests = alpha_requests.clone();
                let beta_requests = beta_requests.clone();
                move |params, _| {
                    let position = params.text_document_position.position;
                    let ranges: &[(u32, u32, u32)] = match position.line {
                        1 => match alpha_requests.fetch_add(1, Ordering::SeqCst) {
                            0 => &[(3, 12, 17)],
                            1 => &[(1, 8, 13), (3, 12, 17)],
                            _ => &[],
                        },
                        2 => {
                            beta_requests.fetch_add(1, Ordering::SeqCst);
                            &[(2, 8, 12), (4, 12, 16), (4, 19, 23)]
                        }
                        _ => panic!("unexpected reference query position {position:?}"),
                    };
                    async move {
                        Ok(Some(references(
                            params.text_document_position.text_document.uri,
                            ranges,
                        )))
                    }
                }
            });

        fn query(cx: &mut EditorLspTestContext, at: Point) {
            cx.update_editor(|editor, window, cx| {
                editor.focus_handle(cx).focus(window, cx);
                editor.change_selections(Default::default(), window, cx, |selections| {
                    selections.select_ranges([at..at]);
                });
            });
            cx.run_until_parked();
            cx.dispatch_action(editor::actions::FindReferencesInPanel);
            cx.run_until_parked();
        }

        query(&mut cx, Point::new(1, 9));
        query(&mut cx, Point::new(2, 9));
        let panel =
            visible_references_panel(&mut cx).expect("the references panel should be visible");
        cx.update(|window, cx| {
            assert_eq!(panel.read(cx).tab_count(), 2);
            assert_eq!(panel.read(cx).active_tab_index(), Some(1));
            assert_eq!(panel.read(cx).result_count(), 3);
            panel.update(cx, |panel, cx| panel.activate_tab(0, window, cx));
            assert_eq!(panel.read(cx).result_count(), 1);
        });
        assert_eq!(alpha_requests.load(Ordering::SeqCst), 1);
        assert_eq!(beta_requests.load(Ordering::SeqCst), 1);

        query(&mut cx, Point::new(1, 11));
        cx.update(|_, cx| {
            assert_eq!(panel.read(cx).tab_count(), 2);
            assert_eq!(panel.read(cx).active_tab_index(), Some(0));
            assert_eq!(panel.read(cx).result_count(), 2);
            panel.update(cx, |panel, cx| panel.toggle_active_tab_pin(cx));
            assert!(panel.read(cx).active_tab_is_pinned());
        });

        query(&mut cx, Point::new(1, 9));
        cx.update(|window, cx| {
            assert_eq!(panel.read(cx).tab_count(), 3);
            assert_eq!(panel.read(cx).active_tab_index(), Some(2));
            assert_eq!(panel.read(cx).result_count(), 0);
            assert!(!panel.read(cx).active_tab_is_pinned());
            panel.update(cx, |panel, cx| panel.activate_tab(0, window, cx));
            assert_eq!(panel.read(cx).result_count(), 2);
            assert!(panel.read(cx).active_tab_is_pinned());
            panel.update(cx, |panel, cx| panel.close_tab(2, window, cx));
            assert_eq!(panel.read(cx).tab_count(), 2);
            assert_eq!(panel.read(cx).active_tab_index(), Some(0));
        });
        assert_eq!(alpha_requests.load(Ordering::SeqCst), 3);
        assert_eq!(beta_requests.load(Ordering::SeqCst), 1);
    }

    #[gpui::test]
    async fn test_find_reference_in_panel_navigates_and_preserves_results(cx: &mut TestAppContext) {
        let (mut cx, requests) = single_reference_test_context(cx).await;
        cx.dispatch_action(editor::actions::FindReferencesInPanel);
        cx.run_until_parked();

        assert!(active_picker(&mut cx).is_none());
        let panel = visible_references_panel(&mut cx).expect("the bottom panel should be visible");
        cx.update(|window, cx| {
            assert_eq!(panel.read(cx).result_count(), 1);
            panel.update(cx, |panel, cx| panel.open_selected(window, cx));
        });
        cx.run_until_parked();
        cx.assert_editor_state(indoc! {r#"
            fn main() {
                let abc = 123;
                let xyz = «abcˇ»;
            }
        "#});
        assert_eq!(visible_references_panel(&mut cx), Some(panel.clone()));

        let workspace = cx.workspace.clone();
        cx.update(|window, cx| {
            workspace.update(cx, |workspace, cx| {
                workspace.close_panel::<references_panel::ReferencesPanel>(window, cx);
            });
        });
        assert!(visible_references_panel(&mut cx).is_none());
        cx.dispatch_action(references_panel::ToggleReferencesPanel);
        cx.run_until_parked();
        assert_eq!(visible_references_panel(&mut cx), Some(panel.clone()));
        assert_eq!(cx.update(|_, cx| panel.read(cx).result_count()), 1);
        assert_eq!(requests.load(Ordering::SeqCst), 1);
    }

    #[gpui::test]
    async fn test_definition_falls_back_to_references_picker(cx: &mut TestAppContext) {
        let mut cx = rust_cx(
            lsp::ServerCapabilities {
                definition_provider: Some(lsp::OneOf::Left(true)),
                references_provider: Some(lsp::OneOf::Left(true)),
                ..Default::default()
            },
            cx,
        )
        .await;
        cx.set_state(SOURCE);
        cx.lsp
            .set_request_handler::<lsp::request::GotoDefinition, _, _>(async move |_params, _| {
                Ok(None)
            });
        cx.lsp
            .set_request_handler::<lsp::request::References, _, _>(async move |params, _| {
                let uri = params.text_document_position.text_document.uri;
                Ok(Some(references(uri, &[(1, 8, 11), (2, 14, 17)])))
            });

        open(&mut cx, LspPickerKind::Definition);

        assert!(
            active_picker(&mut cx).is_some(),
            "an empty definition query should fall back to the references picker"
        );
    }

    #[gpui::test]
    async fn test_fuzzy_filter_matches_subsequence(cx: &mut TestAppContext) {
        let mut cx = rust_cx(
            lsp::ServerCapabilities {
                references_provider: Some(lsp::OneOf::Left(true)),
                ..Default::default()
            },
            cx,
        )
        .await;
        cx.set_state(SOURCE);
        cx.lsp
            .set_request_handler::<lsp::request::References, _, _>(async move |params, _| {
                let uri = params.text_document_position.text_document.uri;
                Ok(Some(references(uri, &[(1, 8, 11), (2, 14, 17)])))
            });

        open(&mut cx, LspPickerKind::References);
        let modal = active_picker(&mut cx).expect("multiple references should open the picker");
        let picker = cx.update(|_window, cx| modal.read(cx).picker.clone());

        let matches = |cx: &mut EditorLspTestContext, query: &str| -> usize {
            cx.update(|window, cx| {
                picker.update(cx, |picker, cx| picker.set_query(query, window, cx));
            });
            cx.run_until_parked();
            cx.update(|_window, cx| picker.read(cx).delegate.matches.len())
        };

        // "lx" is a subsequence of "let xyz" but not a substring of either line,
        // so it only matches with fuzzy matching.
        assert_eq!(matches(&mut cx, "lx"), 1);
        assert_eq!(matches(&mut cx, "zzzz"), 0);
        assert_eq!(matches(&mut cx, ""), 2);
    }

    #[gpui::test]
    async fn test_cmd_click_fallback_honors_lsp_results_location(cx: &mut TestAppContext) {
        cx.update(crate::init);
        let mut cx = rust_cx(
            lsp::ServerCapabilities {
                definition_provider: Some(lsp::OneOf::Left(true)),
                references_provider: Some(lsp::OneOf::Left(true)),
                ..Default::default()
            },
            cx,
        )
        .await;
        cx.update(|_window, cx| {
            cx.update_global::<settings::SettingsStore, _>(|settings, cx| {
                settings.update_user_settings(cx, |settings| {
                    settings.editor.lsp_results_location = Some(OpenResultsIn::Picker);
                });
            });
        });
        cx.set_state(SOURCE);
        cx.lsp
            .set_request_handler::<lsp::request::GotoDefinition, _, _>(async move |_params, _| {
                Ok(None)
            });
        cx.lsp
            .set_request_handler::<lsp::request::References, _, _>(async move |params, _| {
                let uri = params.text_document_position.text_document.uri;
                Ok(Some(references(uri, &[(1, 8, 11), (2, 14, 17)])))
            });

        let screen_coord = cx
            .editor(|editor, _, cx| editor.pixel_position_of_cursor(cx))
            .unwrap();
        let modifiers = cx.read(gpui::Modifiers::secondary_key);
        cx.simulate_click(screen_coord, modifiers);
        cx.run_until_parked();

        assert!(
            active_picker(&mut cx).is_some(),
            "the cmd-click go-to-definition fallback should open the references picker when lsp_results_location is picker"
        );
    }

    #[gpui::test]
    async fn test_cmd_click_cold_locations(cx: &mut TestAppContext) {
        cx.update(crate::init);
        for results in [OpenResultsIn::Picker, OpenResultsIn::MultiBuffer] {
            for shift in [false, true] {
                for split in [false, true] {
                    assert_cmd_click(cx, None, shift, false, results, split, false).await;
                }
            }
            assert_cmd_click(cx, None, false, false, results, false, true).await;
        }
    }

    #[gpui::test]
    async fn test_cmd_click_cached_locations(cx: &mut TestAppContext) {
        cx.update(crate::init);
        for results in [OpenResultsIn::Picker, OpenResultsIn::MultiBuffer] {
            for shift in [false, true] {
                for split in [false, true] {
                    assert_cmd_click(cx, Some(shift), shift, false, results, split, false).await;
                }
                for pending in [false, true] {
                    assert_cmd_click(cx, Some(!shift), shift, pending, results, false, false).await;
                }
            }
        }
    }

    #[gpui::test]
    async fn test_cmd_click_empty_hover_requeries(cx: &mut TestAppContext) {
        cx.update(crate::init);
        for count in [1, 0, 2] {
            let targets = vec![(2, 14, 17); count];
            let (mut cx, requests) = cmd_click_request(cx, true, &targets).await;
            let target = SOURCE.replace('ˇ', "").replace("= abc", "= «abcˇ»");
            cx.assert_editor_state(if count == 0 { SOURCE } else { &target });
            assert!(active_picker(&mut cx).is_none());
            cx.update_workspace(|workspace, _, cx| assert_eq!(workspace.items(cx).count(), 1));
            assert_eq!(requests.load(Ordering::SeqCst), 2);
            cx.update(|window, _| window.remove_window());
            cx.run_until_parked();
        }
    }

    #[gpui::test]
    async fn test_cmd_click_pending_hidden_source(cx: &mut TestAppContext) {
        cx.update(crate::init);
        let (mut cx, requests) = cmd_click_request(cx, false, &[(2, 14, 17)]).await;
        let other = cx
            .update_workspace(Editor::new_in_workspace)
            .await
            .expect("tab");
        cx.update(|window, cx| window.draw(cx).clear(cx));
        cx.update_workspace(|workspace, _, cx| {
            assert_eq!(workspace.active_item_as::<Editor>(cx), Some(other.clone()));
        });
        cx.executor().advance_clock(Duration::from_secs(1));
        cx.run_until_parked();
        cx.update_workspace(|workspace, _, cx| {
            assert_eq!(workspace.active_item_as::<Editor>(cx), Some(other));
        });
        cx.assert_editor_state(&SOURCE.replace('ˇ', "").replace("= abc", "= «abcˇ»"));
        assert_eq!(requests.load(Ordering::SeqCst), 1);
    }

    #[gpui::test]
    async fn test_cmd_click_pending_preserves_tag_origin(cx: &mut TestAppContext) {
        cx.update(crate::init);
        let (mut cx, requests) = cmd_click_request(cx, false, &[(0, 3, 7), (2, 14, 17)]).await;
        let moved = format!("ˇ{}", SOURCE.replace('ˇ', ""));
        cx.set_selections_state(&moved);
        assert!(active_picker(&mut cx).is_none());
        cx.assert_editor_state(&moved);
        cx.executor().advance_clock(Duration::from_secs(1));
        cx.run_until_parked();
        cx.assert_editor_state(&moved);
        let modal = active_picker(&mut cx).expect("locations picker");
        cx.update(|window, cx| {
            modal.read(cx).picker.clone().update(cx, |picker, cx| {
                let matches = &picker.delegate.all_matches;
                let ranges = matches.iter().map(|location| location.range.clone());
                assert_eq!(ranges.collect::<Vec<_>>(), vec![3..7, 45..48]);
                picker.delegate.confirm(false, window, cx);
            });
        });
        cx.run_until_parked();
        cx.assert_editor_state(&SOURCE.replace('ˇ', "").replace("main", "«mainˇ»"));
        cx.dispatch_action(workspace::ReopenLastPicker);
        cx.run_until_parked();
        let modal = active_picker(&mut cx).expect("reopened locations picker");
        cx.update(|window, cx| {
            modal.read(cx).picker.clone().update(cx, |picker, cx| {
                picker.set_selected_index(2, None, true, window, cx);
                picker.delegate.confirm(false, window, cx);
            });
        });
        cx.run_until_parked();
        cx.assert_editor_state(&SOURCE.replace('ˇ', "").replace("= abc", "= «abcˇ»"));
        cx.dispatch_action(workspace::pane::GoToOlderTag);
        cx.assert_editor_state(&SOURCE.replace('ˇ', "").replace("main", "mainˇ"));
        cx.dispatch_action(workspace::pane::GoToOlderTag);
        cx.assert_editor_state(SOURCE);
        assert_eq!(requests.load(Ordering::SeqCst), 1);
    }

    #[gpui::test]
    async fn test_type_definition_honors_lsp_results_location(cx: &mut TestAppContext) {
        cx.update(crate::init);
        let mut cx = rust_cx(
            lsp::ServerCapabilities {
                type_definition_provider: Some(lsp::TypeDefinitionProviderCapability::Simple(true)),
                ..Default::default()
            },
            cx,
        )
        .await;
        cx.update(|_window, cx| {
            cx.update_global::<settings::SettingsStore, _>(|settings, cx| {
                settings.update_user_settings(cx, |settings| {
                    settings.editor.lsp_results_location = Some(OpenResultsIn::Picker);
                });
            });
        });
        cx.set_state(indoc! {r#"
            fn main() {
                struct Foo<T>(T);
                struct Bar;
                let fˇoo: Foo<Bar>;
            }
        "#});
        cx.lsp
            .set_request_handler::<lsp::request::GotoTypeDefinition, _, _>(
                async move |params, _| {
                    let uri = params.text_document_position_params.text_document.uri;
                    Ok(Some(lsp::GotoDefinitionResponse::Array(references(
                        uri,
                        &[(1, 11, 14), (2, 11, 14)],
                    ))))
                },
            );

        cx.dispatch_action(GoToTypeDefinition::default());

        assert!(
            active_picker(&mut cx).is_some(),
            "type definition should open the picker when lsp_results_location is picker"
        );
    }

    #[gpui::test]
    async fn test_declaration_honors_lsp_results_location(cx: &mut TestAppContext) {
        cx.update(crate::init);
        let mut cx = rust_cx(
            lsp::ServerCapabilities {
                declaration_provider: Some(lsp::DeclarationCapability::Simple(true)),
                ..Default::default()
            },
            cx,
        )
        .await;
        cx.update(|_window, cx| {
            cx.update_global::<settings::SettingsStore, _>(|settings, cx| {
                settings.update_user_settings(cx, |settings| {
                    settings.editor.lsp_results_location = Some(OpenResultsIn::Picker);
                });
            });
        });
        cx.set_state(indoc! {r#"
            fn main() {
                let foo = ();
                let foo = ();
                let bar = fˇoo;
            }
        "#});
        cx.lsp
            .set_request_handler::<lsp::request::GotoDeclaration, _, _>(async move |params, _| {
                let uri = params.text_document_position_params.text_document.uri;
                Ok(Some(lsp::GotoDefinitionResponse::Array(references(
                    uri,
                    &[(1, 8, 11), (2, 8, 11)],
                ))))
            });

        cx.dispatch_action(GoToDeclaration::default());

        assert!(
            active_picker(&mut cx).is_some(),
            "declaration should open the picker when lsp_results_location is picker"
        );
    }

    async fn assert_cmd_click(
        cx: &mut TestAppContext,
        hover: Option<bool>,
        shift: bool,
        pending: bool,
        results: OpenResultsIn,
        split: bool,
        disabled: bool,
    ) {
        let mut cx = rust_cx(
            lsp::ServerCapabilities {
                definition_provider: Some(lsp::OneOf::Left(true)),
                type_definition_provider: Some(lsp::TypeDefinitionProviderCapability::Simple(true)),
                ..lsp::ServerCapabilities::default()
            },
            cx,
        )
        .await;
        let scenario = format!(
            "hover={hover:?}, shift={shift}, pending={pending}, results={results:?}, split={split}, disabled={disabled}"
        );
        cx.update_global::<settings::SettingsStore, _>(|settings, cx| {
            settings.update_user_settings(cx, |settings| {
                settings.editor.lsp_results_location = Some(results);
                settings.editor.excerpt_context_lines = Some(0);
            });
        });
        let source = indoc! {r#"
            fn main() {
                let foo = ();

                let foo = ();
                let bar = fˇoo;
            }
        "#}
        .replace("\n    let bar", "\n\n\n\n\n\n    let bar");
        cx.set_state(&source);
        if disabled {
            cx.update_editor(|editor, _, _| {
                editor.set_mode(editor::EditorMode::AutoHeight {
                    min_lines: 1,
                    max_lines: None,
                })
            });
        }
        let position = cx
            .editor(|editor, _, cx| editor.pixel_position_of_cursor(cx))
            .expect("click pixel");
        cx.set_selections_state(&source.replace('ˇ', "").replace("main", "ˇmain"));
        cx.assert_editor_selections(vec![3..3]);
        let buffer = cx.multibuffer(|buffer, _| buffer.as_singleton().expect("source buffer"));
        let requests = Arc::new(Mutex::new(Vec::new()));
        let completed = Arc::new(AtomicUsize::new(0));
        let delay = Duration::from_secs(1);
        for kind in [false, true] {
            let requests = requests.clone();
            let completed = completed.clone();
            let handler = move |params: lsp::GotoDefinitionParams, app: gpui::AsyncApp| {
                let requests = requests.clone();
                let completed = completed.clone();
                async move {
                    let params = params.text_document_position_params;
                    requests.lock().expect("lock").push((kind, params.clone()));
                    if pending && kind == shift {
                        app.background_executor().timer(delay).await;
                    }
                    completed.fetch_add(1, Ordering::SeqCst);
                    let (start, end) = if kind { (14, 16) } else { (8, 11) };
                    Ok(Some(lsp::GotoDefinitionResponse::Array(references(
                        params.text_document.uri,
                        &[(1, start, end), (3, start, end)],
                    ))))
                }
            };
            if kind {
                cx.lsp
                    .set_request_handler::<lsp::request::GotoTypeDefinition, _, _>(handler);
            } else {
                cx.lsp
                    .set_request_handler::<lsp::request::GotoDefinition, _, _>(handler);
            }
        }
        let modifiers = Modifiers {
            shift,
            alt: split,
            ..cx.read(Modifiers::secondary_key)
        };
        let mut expected_requests = Vec::new();
        let query = lsp::TextDocumentPositionParams {
            text_document: lsp::TextDocumentIdentifier::new(cx.buffer_lsp_url.clone()),
            position: lsp::Position::new(9, 15),
        };
        if let Some(shift) = hover {
            let mut modifiers = modifiers;
            modifiers.shift = shift;
            cx.simulate_mouse_move(position, None, modifiers);
            expected_requests.push((shift, query.clone()));
        }
        if pending {
            cx.simulate_mouse_move(position, None, modifiers);
            expected_requests.push((shift, query.clone()));
        }
        assert_eq!(*requests.lock().expect("requests"), expected_requests);
        assert_eq!(
            completed.load(Ordering::SeqCst),
            usize::from(hover.is_some())
        );
        cx.simulate_click(position, modifiers);
        if pending {
            cx.executor().advance_clock(delay);
        }
        cx.run_until_parked();
        if !disabled && hover != Some(shift) {
            expected_requests.push((shift, query));
        }
        assert_eq!(
            *requests.lock().expect("requests"),
            expected_requests,
            "{scenario}"
        );
        let picker = active_picker(&mut cx);
        let source_editor = cx.editor.clone();
        let (start, end) = if shift { (14, 16) } else { (8, 11) };
        let expected_ranges = vec![
            Point::new(1, start)..Point::new(1, end),
            Point::new(3, start)..Point::new(3, end),
        ];
        cx.update_workspace(|workspace, _, cx| {
            assert_eq!(workspace.panes().len(), 1 + usize::from(split));
            let active = workspace.active_item_as::<Editor>(cx).expect("editor");
            if disabled {
                assert!(picker.is_none());
                assert_eq!(active, source_editor);
                assert_eq!(workspace.items(cx).count(), 1);
                return;
            }
            let actual_ranges = if results == OpenResultsIn::Picker && !split {
                let picker = picker.expect("locations picker");
                let delegate = &picker.read(cx).picker.read(cx).delegate;
                let kind = match shift {
                    true => LspPickerKind::TypeDefinition,
                    false => LspPickerKind::Definition,
                };
                assert_eq!(delegate.kind, kind);
                assert_eq!(workspace.items(cx).count(), 1);
                delegate
                    .all_matches
                    .iter()
                    .map(|location| {
                        assert_eq!(location.buffer, buffer);
                        location.anchor_range.to_point(buffer.read(cx))
                    })
                    .collect::<Vec<_>>()
            } else {
                assert!(picker.is_none());
                let multibuffer = active.read(cx).buffer().read(cx);
                assert!(!multibuffer.is_singleton());
                assert_eq!(
                    multibuffer.all_buffers_iter().collect::<Vec<_>>(),
                    vec![buffer.clone()]
                );
                assert_eq!(workspace.items(cx).count(), 2);
                multibuffer
                    .snapshot(cx)
                    .excerpts()
                    .map(|excerpt| excerpt.primary.to_point(buffer.read(cx)))
                    .collect::<Vec<_>>()
            };
            assert_eq!(actual_ranges, expected_ranges);
        });
        cx.update(|window, _| window.remove_window());
        cx.run_until_parked();
    }

    async fn cmd_click_request(
        cx: &mut TestAppContext,
        empty_hover: bool,
        targets: &[(u32, u32, u32)],
    ) -> (EditorLspTestContext, Arc<AtomicUsize>) {
        let mut cx = rust_cx(
            lsp::ServerCapabilities {
                definition_provider: Some(lsp::OneOf::Left(true)),
                ..lsp::ServerCapabilities::default()
            },
            cx,
        )
        .await;
        cx.update_global::<settings::SettingsStore, _>(|settings, cx| {
            settings.update_user_settings(cx, |settings| {
                settings.editor.lsp_results_location = Some(OpenResultsIn::Picker);
                settings.editor.go_to_definition_fallback = Some(GoToDefinitionFallback::None);
            });
        });
        cx.set_state(SOURCE);
        let requests = Arc::new(AtomicUsize::new(0));
        let locations = references(cx.buffer_lsp_url.clone(), targets);
        cx.set_request_handler::<lsp::request::GotoDefinition, _, _>({
            let requests = requests.clone();
            move |uri, params, app| {
                let params = params.text_document_position_params;
                assert_eq!(params.text_document.uri, uri);
                assert_eq!(params.position, lsp::Position::new(1, 9));
                let empty = requests.fetch_add(1, Ordering::SeqCst) == 0 && empty_hover;
                let locations = locations.clone();
                async move {
                    if !empty_hover {
                        app.background_executor()
                            .timer(Duration::from_secs(1))
                            .await;
                    }
                    Ok(Some(lsp::GotoDefinitionResponse::Array(if empty {
                        Vec::new()
                    } else {
                        locations
                    })))
                }
            }
        });
        let position = cx
            .editor(|editor, _, cx| editor.pixel_position_of_cursor(cx))
            .expect("click pixel");
        if empty_hover {
            let modifiers = cx.read(Modifiers::secondary_key);
            cx.simulate_mouse_move(position, None, modifiers);
        }
        let modifiers = cx.read(Modifiers::secondary_key);
        cx.simulate_click(position, modifiers);
        cx.simulate_modifiers_change(Modifiers::none());
        (cx, requests)
    }
}
