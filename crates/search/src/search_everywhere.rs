use std::sync::Arc;

use command_palette::{humanize_action_name, normalize_action_query};
use command_palette_hooks::CommandPaletteFilter;
use editor::{Bias, Editor, SelectionEffects, scroll::Autoscroll};
use fuzzy_nucleo::{MaxResults, StringMatch, StringMatchCandidate, StringMatchOptions};
use gpui::{
    Action, DismissEvent, Entity, FocusHandle, Focusable, Task, TaskExt as _, WeakEntity, actions,
};
use picker::{Picker, PickerDelegate};
use project::{Project, ProjectPath};
use ui::{HighlightedLabel, KeyBinding, ListItem, ListItemSpacing, TintColor, prelude::*};
use workspace::{Workspace, searchable::SearchableItem};

use crate::search_everywhere_providers::{
    DocumentSymbolMatch, FileMatch, SymbolMatch, TextMatch, recent_files, search_document_symbols,
    search_files, search_symbols, search_text,
};

#[cfg(test)]
mod tests;

actions!(
    search_everywhere,
    [
        /// Searches workspace files, symbols, and editor commands in one picker.
        Toggle,
        /// Opens Search Everywhere for file names.
        OpenFiles,
        /// Opens Search Everywhere for text in workspace files.
        OpenText,
        /// Opens Search Everywhere for symbols across the workspace.
        OpenSymbols,
        /// Opens Search Everywhere for symbols in the active editor.
        OpenDocumentSymbols,
    ]
);

const ALL_RESULTS_PER_CATEGORY: usize = 6;

pub(crate) fn init(cx: &mut App) {
    cx.observe_new(|workspace: &mut Workspace, _, _: &mut Context<Workspace>| {
        workspace.register_action(toggle);
        workspace.register_action(|workspace, _: &OpenFiles, window, cx| {
            open_picker(workspace, Some(Category::Files), window, cx);
        });
        workspace.register_action(|workspace, _: &OpenText, window, cx| {
            open_picker(workspace, Some(Category::Text), window, cx);
        });
        workspace.register_action(|workspace, _: &OpenSymbols, window, cx| {
            open_picker(workspace, Some(Category::Symbols), window, cx);
        });
        workspace.register_action(|workspace, _: &OpenDocumentSymbols, window, cx| {
            open_picker(workspace, Some(Category::DocumentSymbols), window, cx);
        });
    })
    .detach();
}

fn toggle(workspace: &mut Workspace, _: &Toggle, window: &mut Window, cx: &mut Context<Workspace>) {
    open_picker(workspace, None, window, cx);
}

fn open_picker(
    workspace: &mut Workspace,
    category: Option<Category>,
    window: &mut Window,
    cx: &mut Context<Workspace>,
) {
    if let Some(picker) = workspace.active_modal::<Picker<SearchEverywhereDelegate>>(cx) {
        if let Some(category) = category {
            picker.update(cx, |picker, cx| {
                select_category(picker, category, window, cx)
            });
        } else {
            workspace.hide_modal(window, cx);
        }
        return;
    }
    if workspace.has_active_modal(window, cx) && !workspace.hide_modal(window, cx) {
        return;
    }

    let Some(previous_focus) = window.focused(cx) else {
        return;
    };
    let filter = CommandPaletteFilter::try_global(cx);
    let mut commands = window
        .available_actions(cx)
        .into_iter()
        .filter(|action| {
            !matches!(
                action.name(),
                "search_everywhere::Toggle"
                    | "search_everywhere::OpenFiles"
                    | "search_everywhere::OpenText"
                    | "search_everywhere::OpenSymbols"
                    | "search_everywhere::OpenDocumentSymbols"
            ) && !filter.is_some_and(|filter| filter.is_hidden(action.as_ref()))
        })
        .map(|action| (humanize_action_name(action.name()), action))
        .collect::<Vec<_>>();
    commands.sort_unstable_by(|(left, _), (right, _)| left.cmp(right));
    let (command_candidates, commands) = commands
        .into_iter()
        .enumerate()
        .map(|(index, (label, action))| (StringMatchCandidate::new(index, label), action))
        .unzip();

    let active_editor = workspace
        .active_item(cx)
        .and_then(|item| item.act_as::<Editor>(cx));
    let query = if category == Some(Category::Text) {
        active_editor
            .as_ref()
            .map(|editor| editor.update(cx, |editor, cx| editor.query_suggestion(None, window, cx)))
            .filter(|query| !query.is_empty() && !query.contains(['\n', '\r']))
    } else {
        None
    };
    let delegate = SearchEverywhereDelegate {
        workspace: cx.weak_entity(),
        project: workspace.project().clone(),
        relative_to: workspace
            .active_item(cx)
            .and_then(|item| item.project_path(cx)),
        active_editor,
        previous_focus,
        category: category.unwrap_or(Category::All),
        commands,
        command_candidates,
        recent_files: recent_files(workspace, cx),
        results: Vec::new(),
        selected_index: 0,
        symbol_search: SymbolSearch::Idle,
        symbol_task: None,
        text_search: TextSearch::Idle,
    };
    workspace.toggle_modal(window, cx, move |window, cx| {
        let picker = Picker::uniform_list(delegate, window, cx)
            .initial_width(rems(42.0))
            .reopenable(false, cx)
            .show_scrollbar(true);
        if let Some(query) = query {
            picker.set_query(&query, window, cx);
            picker.select_query(window, cx);
        }
        picker
    });
}

#[derive(Clone, Copy, PartialEq, Eq)]
enum Category {
    All,
    Files,
    Symbols,
    DocumentSymbols,
    Text,
    Commands,
}

impl Category {
    fn label(self) -> &'static str {
        match self {
            Self::All => "All",
            Self::Files => "Files",
            Self::Symbols => "Symbols",
            Self::DocumentSymbols => "File Symbols",
            Self::Text => "Text",
            Self::Commands => "Commands",
        }
    }
}

fn select_category(
    picker: &mut Picker<SearchEverywhereDelegate>,
    category: Category,
    window: &mut Window,
    cx: &mut Context<Picker<SearchEverywhereDelegate>>,
) {
    if picker.delegate.category != category {
        picker.delegate.category = category;
        picker.refresh_placeholder(window, cx);
        picker.refresh(window, cx);
    }
    picker.focus(window, cx);
}

#[derive(PartialEq, Eq)]
enum SymbolSearch {
    Idle,
    Searching,
    Failed,
}

#[derive(Default)]
enum TextSearch {
    #[default]
    Idle,
    Searching,
    Failed,
}

enum SearchResult {
    File(FileMatch),
    Symbol(SymbolMatch),
    DocumentSymbol(DocumentSymbolMatch),
    Text(TextMatch),
    Command(StringMatch),
}

struct SearchEverywhereDelegate {
    workspace: WeakEntity<Workspace>,
    project: Entity<Project>,
    relative_to: Option<ProjectPath>,
    active_editor: Option<Entity<Editor>>,
    previous_focus: FocusHandle,
    category: Category,
    commands: Vec<Box<dyn Action>>,
    command_candidates: Vec<StringMatchCandidate>,
    recent_files: Vec<FileMatch>,
    results: Vec<SearchResult>,
    selected_index: usize,
    symbol_search: SymbolSearch,
    symbol_task: Option<Task<()>>,
    text_search: TextSearch,
}

impl PickerDelegate for SearchEverywhereDelegate {
    type ListItem = ListItem;

    fn name() -> &'static str {
        "search everywhere"
    }

    fn placeholder_text(&self, _: &mut Window, _: &mut App) -> Arc<str> {
        match self.category {
            Category::All => "Search Everywhere",
            Category::Files => "Search files…",
            Category::Symbols => "Search symbols…",
            Category::DocumentSymbols => "Search symbols in this file…",
            Category::Text => "Search text in workspace files…",
            Category::Commands => "Search commands…",
        }
        .into()
    }

    fn no_matches_text(&self, _: &mut Window, _: &mut App) -> Option<SharedString> {
        Some(
            match (self.category, &self.symbol_search, &self.text_search) {
                (Category::Text, _, TextSearch::Searching) => "Searching workspace files…",
                (Category::Text, _, TextSearch::Failed) => "Couldn't search workspace files",
                (Category::DocumentSymbols, _, _) if self.active_editor.is_none() => {
                    "Open a file to search its symbols"
                }
                (_, SymbolSearch::Searching, _) => "Searching workspace symbols…",
                (_, SymbolSearch::Failed, _) => "Couldn't search workspace symbols",
                _ => "No matches",
            }
            .into(),
        )
    }

    fn match_count(&self) -> usize {
        self.results.len()
    }

    fn selected_index(&self) -> usize {
        self.selected_index
    }

    fn set_selected_index(&mut self, index: usize, _: &mut Window, _: &mut Context<Picker<Self>>) {
        self.selected_index = index;
    }

    fn searchbar_trailer(
        &self,
        _: &mut Window,
        cx: &mut Context<Picker<Self>>,
    ) -> Option<AnyElement> {
        Some(
            h_flex()
                .flex_shrink_0()
                .gap_1()
                .children(
                    [
                        Category::All,
                        Category::Files,
                        Category::Symbols,
                        Category::DocumentSymbols,
                        Category::Text,
                        Category::Commands,
                    ]
                    .map(|category| {
                        Button::new(category.label(), category.label())
                            .size(ButtonSize::Compact)
                            .toggle_state(self.category == category)
                            .selected_style(ButtonStyle::Tinted(TintColor::Accent))
                            .on_click(cx.listener(move |picker, _, window, cx| {
                                select_category(picker, category, window, cx);
                            }))
                    }),
                )
                .into_any_element(),
        )
    }

    fn update_matches(
        &mut self,
        query: String,
        window: &mut Window,
        cx: &mut Context<Picker<Self>>,
    ) -> Task<()> {
        self.symbol_task = None;
        self.symbol_search = SymbolSearch::Idle;
        self.text_search = TextSearch::Idle;
        self.selected_index = 0;
        self.results.clear();

        let category = self.category;
        if category == Category::DocumentSymbols {
            let Some(editor) = &self.active_editor else {
                return Task::ready(());
            };
            let symbols = search_document_symbols(editor, query.trim(), cx);
            return cx.spawn(async move |picker, cx| {
                let symbols = symbols.await;
                if let Err(error) = picker.update(cx, |picker, _| {
                    picker.delegate.results = symbols
                        .into_iter()
                        .map(SearchResult::DocumentSymbol)
                        .collect();
                }) {
                    log::debug!("Search Everywhere picker closed: {error:#}");
                }
            });
        }
        if category == Category::Text {
            if query.is_empty() {
                return Task::ready(());
            }
            self.text_search = TextSearch::Searching;
            let matches = search_text(&self.project, &query, cx);
            return cx.spawn(async move |picker, cx| {
                let matches = matches.await;
                if let Err(error) = picker.update(cx, |picker, _| {
                    let delegate = &mut picker.delegate;
                    match matches {
                        Ok(matches) => {
                            delegate.text_search = TextSearch::Idle;
                            delegate.results =
                                matches.into_iter().map(SearchResult::Text).collect();
                        }
                        Err(error) => {
                            delegate.text_search = TextSearch::Failed;
                            log::warn!("Search Everywhere text search failed: {error:#}");
                        }
                    }
                }) {
                    log::debug!("Search Everywhere picker closed: {error:#}");
                }
            });
        }
        let query = query.trim();
        let find_files = matches!(category, Category::All | Category::Files);
        let find_commands =
            category == Category::Commands || (category == Category::All && !query.is_empty());
        let all_categories = category == Category::All;
        let limit = if all_categories {
            ALL_RESULTS_PER_CATEGORY
        } else {
            usize::MAX
        };

        let commands = if find_commands {
            fuzzy_nucleo::match_strings(
                &self.command_candidates,
                &normalize_action_query(query),
                StringMatchOptions {
                    max_results: if all_categories {
                        MaxResults::limit::<ALL_RESULTS_PER_CATEGORY>()
                    } else {
                        MaxResults::limit::<100>()
                    },
                    ..Default::default()
                },
            )
        } else {
            Vec::new()
        };

        if query.is_empty() {
            if find_files {
                self.results
                    .extend(self.recent_files.iter().cloned().map(SearchResult::File));
            }
            self.results
                .extend(commands.into_iter().map(SearchResult::Command));
            return Task::ready(());
        }

        let files =
            find_files.then(|| search_files(&self.project, query, self.relative_to.clone(), cx));
        let symbols = matches!(category, Category::All | Category::Symbols)
            .then(|| search_symbols(&self.project, query, cx));
        if symbols.is_some() {
            self.symbol_search = SymbolSearch::Searching;
        }

        cx.spawn_in(window, async move |picker, cx| {
            let files = match files {
                Some(files) => files.await,
                None => Vec::new(),
            };
            picker
                .update_in(cx, |picker, window, cx| {
                    let delegate = &mut picker.delegate;
                    delegate
                        .results
                        .extend(files.into_iter().take(limit).map(SearchResult::File));
                    delegate
                        .results
                        .extend(commands.into_iter().map(SearchResult::Command));

                    if let Some(symbols) = symbols {
                        // Symbols can arrive later than files. Append them so the selected row stays put.
                        delegate.symbol_task =
                            Some(cx.spawn_in(window, async move |picker, cx| {
                                let symbols = symbols.await;
                                if let Err(error) = picker.update(cx, |picker, cx| {
                                    let delegate = &mut picker.delegate;
                                    match symbols {
                                        Ok(symbols) => {
                                            delegate.symbol_search = SymbolSearch::Idle;
                                            delegate.results.extend(
                                                symbols
                                                    .into_iter()
                                                    .take(limit)
                                                    .map(SearchResult::Symbol),
                                            );
                                        }
                                        Err(error) => {
                                            delegate.symbol_search = SymbolSearch::Failed;
                                            log::warn!(
                                                "Search Everywhere symbol search failed: {error:#}"
                                            );
                                        }
                                    }
                                    cx.notify();
                                }) {
                                    log::debug!("Search Everywhere picker closed: {error:#}");
                                }
                            }));
                    }
                })
                .unwrap_or_else(|error| log::debug!("Search Everywhere picker closed: {error:#}"));
        })
    }

    fn render_match(
        &self,
        index: usize,
        selected: bool,
        _: &mut Window,
        cx: &mut Context<Picker<Self>>,
    ) -> Option<Self::ListItem> {
        let (icon, label, positions, description, key_binding) = match self.results.get(index)? {
            SearchResult::File(result) => (
                IconName::File,
                SharedString::from(result.label.clone()),
                result.positions.clone(),
                Some(result.description.clone()),
                None,
            ),
            SearchResult::Symbol(result) => (
                IconName::Code,
                SharedString::from(result.symbol.label.text.clone()),
                result.positions.clone(),
                Some(result.description.clone()),
                None,
            ),
            SearchResult::DocumentSymbol(result) => (
                IconName::Code,
                SharedString::from(result.label.clone()),
                result.positions.clone(),
                Some(result.description.clone()),
                None,
            ),
            SearchResult::Text(result) => (
                IconName::MagnifyingGlass,
                SharedString::from(result.label.clone()),
                result.positions.clone(),
                Some(result.description.clone()),
                None,
            ),
            SearchResult::Command(result) => (
                IconName::Command,
                result.string.clone(),
                result.positions.clone(),
                None,
                Some(KeyBinding::for_action_in(
                    self.commands.get(result.candidate_id)?.as_ref(),
                    &self.previous_focus,
                    cx,
                )),
            ),
        };

        Some(
            ListItem::new(index)
                .inset(true)
                .spacing(ListItemSpacing::Sparse)
                .toggle_state(selected)
                .start_slot(Icon::new(icon).size(IconSize::Small).color(Color::Muted))
                .child(
                    h_flex()
                        .gap_2()
                        .w_full()
                        .min_w_0()
                        .child(HighlightedLabel::new(label, positions).truncate())
                        .when_some(description, |this, description| {
                            this.child(
                                Label::new(description)
                                    .size(LabelSize::Small)
                                    .color(Color::Muted)
                                    .truncate(),
                            )
                        })
                        .when_some(key_binding, |this, key_binding| {
                            this.child(div().ml_auto().flex_shrink_0().child(key_binding))
                        }),
                ),
        )
    }

    fn render_footer(&self, _: &mut Window, _: &mut Context<Picker<Self>>) -> Option<AnyElement> {
        (self.symbol_search == SymbolSearch::Failed && !self.results.is_empty()).then(|| {
            div()
                .px_2p5()
                .py_1()
                .child(
                    Label::new("Couldn't search workspace symbols")
                        .size(LabelSize::Small)
                        .color(Color::Muted),
                )
                .into_any_element()
        })
    }

    fn confirm(&mut self, _: bool, window: &mut Window, cx: &mut Context<Picker<Self>>) {
        let Some(result) = self.results.get(self.selected_index) else {
            return;
        };

        let workspace = self.workspace.clone();
        match result {
            SearchResult::Command(result) => {
                let Some(action) = self.commands.get(result.candidate_id) else {
                    return;
                };
                window.focus(&self.previous_focus, cx);
                cx.emit(DismissEvent);
                window.dispatch_action(action.boxed_clone(), cx);
            }
            SearchResult::File(result) => {
                let path = result.project_path.clone();
                cx.emit(DismissEvent);
                window
                    .spawn(cx, async move |cx| {
                        let open = workspace.update_in(cx, |workspace, window, cx| {
                            workspace.open_path(path, None, true, window, cx)
                        })?;
                        if let Err(error) = open.await {
                            workspace.update(cx, |workspace, cx| {
                                workspace.show_error(format!("Couldn't open file: {error}"), cx);
                            })?;
                        }
                        anyhow::Ok(())
                    })
                    .detach_and_log_err(cx);
            }
            SearchResult::DocumentSymbol(result) => {
                let Some(editor) = &self.active_editor else {
                    return;
                };
                let target = result.target;
                editor.update(cx, |editor, cx| {
                    editor.change_selections(
                        SelectionEffects::scroll(Autoscroll::center()).unfold(),
                        window,
                        cx,
                        |selections| selections.select_ranges([target..target]),
                    );
                    window.focus(&editor.focus_handle(cx), cx);
                });
                cx.emit(DismissEvent);
            }
            SearchResult::Text(result) => {
                let buffer = result.buffer.clone();
                let range = result.range.clone();
                cx.emit(DismissEvent);
                window
                    .spawn(cx, async move |cx| {
                        workspace.update_in(cx, |workspace, window, cx| {
                            let editor = workspace.open_project_item::<Editor>(
                                None, buffer, true, true, true, false, window, cx,
                            );
                            editor.update(cx, |editor, cx| {
                                let snapshot = editor.buffer().read(cx).snapshot(cx);
                                let anchors = snapshot
                                    .anchor_in_buffer(range.start)
                                    .zip(snapshot.anchor_in_buffer(range.end));
                                if let Some((start, end)) = anchors {
                                    editor.change_selections(
                                        SelectionEffects::scroll(Autoscroll::center()).unfold(),
                                        window,
                                        cx,
                                        |selections| selections.select_ranges([start..end]),
                                    );
                                }
                            });
                        })
                    })
                    .detach_and_log_err(cx);
            }
            SearchResult::Symbol(result) => {
                let symbol = result.symbol.clone();
                let open = self.project.update(cx, |project, cx| {
                    project.open_buffer_for_symbol(&symbol, cx)
                });
                cx.emit(DismissEvent);
                window
                    .spawn(cx, async move |cx| {
                        let buffer = match open.await {
                            Ok(buffer) => buffer,
                            Err(error) => {
                                return workspace.update(cx, |workspace, cx| {
                                    workspace
                                        .show_error(format!("Couldn't open symbol: {error}"), cx);
                                });
                            }
                        };
                        workspace.update_in(cx, |workspace, window, cx| {
                            let position = buffer
                                .read(cx)
                                .clip_point_utf16(symbol.range.start, Bias::Left);
                            let editor = workspace.open_project_item::<Editor>(
                                None, buffer, true, true, true, false, window, cx,
                            );
                            editor.update(cx, |editor, cx| {
                                let snapshot = editor.buffer().read(cx).snapshot(cx);
                                let Some(buffer_snapshot) = snapshot.as_singleton() else {
                                    return;
                                };
                                let Some(anchor) = snapshot
                                    .anchor_in_buffer(buffer_snapshot.anchor_before(position))
                                else {
                                    return;
                                };
                                editor.change_selections(
                                    SelectionEffects::scroll(Autoscroll::center()).unfold(),
                                    window,
                                    cx,
                                    |selections| selections.select_ranges([anchor..anchor]),
                                );
                            });
                        })
                    })
                    .detach_and_log_err(cx);
            }
        }
    }

    fn dismissed(&mut self, _: &mut Window, _: &mut Context<Picker<Self>>) {}
}
