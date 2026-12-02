use crate::{
    Vim,
    motion::Motion,
    state::{Mode, Operator},
};
use collections::HashSet;
use editor::{
    Bias, Editor, HighlightKey, MultiBufferOffset, NavigationOverlayKey, NavigationOverlayLabel,
    NavigationTargetOverlay, ToOffset, display_map::DisplaySnapshot,
};
use gpui::{Action, App, Context, HighlightStyle, Hsla, Window, actions, hsla};
use regex::RegexBuilder;
use std::ops::Range;
use theme::ActiveTheme as _;

actions!(
    vim,
    [
        /// Search the visible editor and jump to a match by typing its label.
        FlashJump,
        /// Remove the last character of the Flash query.
        FlashBackspace,
        /// Jump to the first Flash match.
        FlashConfirm,
        /// Select a label when every first letter also continues the query.
        FlashSelectLabel,
    ]
);

enum FlashNavigationOverlay {}

const FLASH_OVERLAY_KEY: NavigationOverlayKey =
    NavigationOverlayKey::unique::<FlashNavigationOverlay>();
const LABELS: &[u8] = b"asdfghjklqwertyuiopzxcvbnmASDFGHJKLQWERTYUIOPZXCVBNM";

#[derive(Default)]
pub(super) struct FlashJumpState {
    query: String,
    visible: Vec<Range<MultiBufferOffset>>,
    matches: Vec<(String, Range<MultiBufferOffset>)>,
    label_prefix: String,
    label_selection: bool,
    needs_label_trigger: bool,
}

impl FlashJumpState {
    fn active_matches(&self) -> impl Iterator<Item = &(String, Range<MultiBufferOffset>)> {
        self.matches
            .iter()
            .filter(|(label, _)| label.starts_with(&self.label_prefix))
    }
}

pub(super) fn register(editor: &mut Editor, cx: &mut Context<Vim>) {
    Vim::action(editor, cx, |vim, _: &FlashJump, window, cx| {
        if !matches!(vim.mode, Mode::Normal) && !vim.mode.is_visual() {
            return;
        }
        if vim
            .active_operator()
            .is_some_and(|operator| operator.is_waiting(vim.mode))
        {
            return;
        }
        vim.flash_jump = Some(FlashJumpState::default());
        vim.push_operator(Operator::FlashJump, window, cx);
        vim.update_flash_jump(cx);
    });
    Vim::action(editor, cx, |vim, _: &FlashBackspace, _, cx| {
        if let Some(state) = &mut vim.flash_jump {
            if state.label_prefix.pop().is_some() || std::mem::take(&mut state.label_selection) {
                vim.render_flash_jump(cx);
            } else {
                state.query.pop();
                vim.update_flash_jump(cx);
            }
        }
    });
    Vim::action(editor, cx, |vim, _: &FlashConfirm, window, cx| {
        if let Some(target) = vim.flash_jump.as_ref().and_then(|state| {
            state
                .active_matches()
                .next()
                .map(|(_, range)| range.clone())
        }) {
            vim.finish_flash_jump(target, window, cx);
        }
    });
    Vim::action(editor, cx, |vim, _: &FlashSelectLabel, _, cx| {
        if let Some(state) = &mut vim.flash_jump
            && state.needs_label_trigger
        {
            state.label_selection = true;
            vim.render_flash_jump(cx);
        }
    });
}

pub(super) fn is_input_action(action: &dyn Action) -> bool {
    action.as_any().is::<FlashBackspace>()
        || action.as_any().is::<FlashConfirm>()
        || action.as_any().is::<FlashSelectLabel>()
}

pub(super) fn clear_overlays(editor: &mut Editor, cx: &mut Context<Editor>) {
    editor.clear_navigation_overlays(FLASH_OVERLAY_KEY, cx);
    editor.clear_highlights(HighlightKey::VimFlashBackdrop, cx);
    editor.clear_highlights(HighlightKey::VimFlashCurrent, cx);
    editor.clear_highlights(HighlightKey::VimFlashMatch, cx);
}

impl Vim {
    pub(super) fn clear_flash_jump(&mut self, cx: &mut Context<Self>) {
        if self.flash_jump.take().is_some() {
            self.status_label = None;
            self.update_editor(cx, |_, editor, cx| clear_overlays(editor, cx));
        }
    }

    pub(super) fn flash_jump_input(
        &mut self,
        text: &str,
        window: &mut Window,
        cx: &mut Context<Self>,
    ) {
        let Some(state) = self.flash_jump.as_mut() else {
            return;
        };
        if !state.needs_label_trigger || state.label_selection {
            let prefix = format!("{}{text}", state.label_prefix);
            if let Some((label, target)) = state
                .matches
                .iter()
                .find(|(label, _)| label.starts_with(&prefix))
            {
                if label == &prefix {
                    let target = target.clone();
                    self.finish_flash_jump(target, window, cx);
                } else {
                    state.label_prefix = prefix;
                    self.render_flash_jump(cx);
                }
                return;
            }
        }
        if !state.label_prefix.is_empty() || state.label_selection {
            return;
        }

        state
            .query
            .extend(text.chars().filter(|character| !character.is_control()));
        self.update_flash_jump(cx);
    }

    fn update_flash_jump(&mut self, cx: &mut Context<Self>) {
        self.update_editor(cx, |vim, editor, cx| {
            let Some(state) = &mut vim.flash_jump else {
                return;
            };
            let display = editor.display_snapshot(cx);
            let buffer = display.buffer_snapshot();
            state.visible = visible_buffer_ranges(editor, &display, cx);
            state.label_prefix.clear();
            state.label_selection = false;
            let mut matches = Vec::new();
            let mut continuations = HashSet::default();
            if !state.query.is_empty()
                && let Ok(pattern) = RegexBuilder::new(&regex::escape(&state.query))
                    .case_insensitive(!state.query.chars().any(char::is_uppercase))
                    .build()
            {
                for range in &state.visible {
                    let text: String = buffer.text_for_range(range.clone()).collect();
                    let mut next_start = 0;
                    while let Some(found) = pattern.find_at(&text, next_start) {
                        let Some(first) = found.as_str().chars().next() else {
                            break;
                        };
                        // Advancing from the start also considers overlapping matches.
                        next_start = found.start() + first.len_utf8();
                        if let Some(next) = text[found.end()..].chars().next() {
                            continuations.insert(next.to_ascii_lowercase());
                        }
                        matches.push((range.start + found.start())..(range.start + found.end()));
                    }
                }
            }
            let safe_first_letters = LABELS
                .iter()
                .copied()
                .filter(|label| !continuations.contains(&char::from(label.to_ascii_lowercase())))
                .collect::<Vec<_>>();
            state.needs_label_trigger = !matches.is_empty() && safe_first_letters.is_empty();
            let first_letters = if state.needs_label_trigger {
                LABELS
            } else {
                &safe_first_letters
            };
            state.matches = jump_labels(matches.len(), first_letters)
                .into_iter()
                .zip(matches)
                .collect();
        });
        self.render_flash_jump(cx);
    }

    fn render_flash_jump(&mut self, cx: &mut Context<Self>) {
        self.update_editor(cx, |vim, editor, cx| {
            let Some(state) = &vim.flash_jump else { return };
            let display = editor.display_snapshot(cx);
            let buffer = display.buffer_snapshot();
            let to_anchors = |range: &Range<MultiBufferOffset>| {
                buffer.anchor_after(range.start)..buffer.anchor_before(range.end)
            };
            let colors = cx.theme().colors();
            let (badge_background, badge_foreground) = if colors.editor_background.l < 0.5 {
                (hsla(0.92, 0.76, 0.68, 1.0), Hsla::black())
            } else {
                (hsla(0.92, 0.73, 0.37, 1.0), Hsla::white())
            };
            let match_background = colors
                .editor_background
                .blend(colors.text_accent.alpha(0.28));
            let current_background = colors.editor_background.blend(hsla(0.09, 0.87, 0.56, 0.44));
            let active: Vec<_> = state.active_matches().collect();
            let backdrop = backdrop_ranges(&state.visible, active.iter().map(|(_, range)| range));
            let show_labels = !state.needs_label_trigger || state.label_selection;
            let overlays = active
                .iter()
                .filter_map(|(label, range)| {
                    show_labels.then(|| NavigationTargetOverlay {
                        target_range: to_anchors(range),
                        label: NavigationOverlayLabel {
                            text: label[state.label_prefix.len()..].to_owned().into(),
                            text_color: badge_foreground,
                            x_offset: gpui::px(0.0),
                            scale_factor: 1.0,
                        },
                        covered_text_range: None,
                    })
                })
                .collect();
            let current: Vec<_> = active
                .first()
                .map(|(_, range)| to_anchors(range))
                .into_iter()
                .collect();
            let match_ranges = active
                .iter()
                .skip(1)
                .map(|(_, range)| to_anchors(range))
                .collect();
            let backdrop = backdrop.iter().map(to_anchors).collect();
            editor.highlight_text(
                HighlightKey::VimFlashBackdrop,
                backdrop,
                HighlightStyle {
                    fade_out: Some(0.55),
                    ..Default::default()
                },
                cx,
            );
            editor.highlight_text(
                HighlightKey::VimFlashMatch,
                match_ranges,
                HighlightStyle {
                    background_color: Some(match_background),
                    ..Default::default()
                },
                cx,
            );
            editor.highlight_text(
                HighlightKey::VimFlashCurrent,
                current,
                HighlightStyle {
                    background_color: Some(current_background),
                    ..Default::default()
                },
                cx,
            );
            editor.set_navigation_overlays_with_background(
                FLASH_OVERLAY_KEY,
                overlays,
                badge_background,
                cx,
            );
            let suffix = if !state.label_prefix.is_empty() {
                format!("  › {}", state.label_prefix)
            } else if state.needs_label_trigger && !state.label_selection {
                "  ·  Tab to select a label".into()
            } else {
                String::new()
            };
            vim.status_label = Some(format!("Flash /{}{}", state.query, suffix).into());
        });
        cx.notify();
    }

    fn finish_flash_jump(
        &mut self,
        target: Range<MultiBufferOffset>,
        window: &mut Window,
        cx: &mut Context<Self>,
    ) {
        let destination = self
            .update_editor(cx, |_, editor, cx| {
                let display = editor.display_snapshot(cx);
                let buffer = display.buffer_snapshot();
                visible_buffer_ranges(editor, &display, cx)
                    .iter()
                    .any(|range| range.start <= target.start && target.end <= range.end)
                    .then(|| buffer.anchor_after(target.start))
            })
            .flatten();
        self.clear_flash_jump(cx);
        self.pop_operator(window, cx);
        if let Some(anchor) = destination {
            self.motion(
                Motion::Jump {
                    anchor,
                    line: false,
                },
                window,
                cx,
            );
        } else {
            self.clear_operator(window, cx);
        }
    }
}

fn jump_labels(count: usize, first_letters: &[u8]) -> Vec<String> {
    if count == 0 || first_letters.is_empty() {
        return Vec::new();
    }
    let mut combinations_per_first = 1usize;
    while first_letters.len().saturating_mul(combinations_per_first) < count {
        combinations_per_first = combinations_per_first.saturating_mul(LABELS.len());
    }

    // Equal-length labels keep every prefix unambiguous when adding another digit.
    (0..count)
        .map(|index| {
            let mut label = String::new();
            label.push(char::from(first_letters[index / combinations_per_first]));
            let mut remaining = index % combinations_per_first;
            let mut divisor = combinations_per_first;
            while divisor > 1 {
                divisor /= LABELS.len();
                label.push(char::from(LABELS[remaining / divisor]));
                remaining %= divisor;
            }
            label
        })
        .collect()
}

fn backdrop_ranges<'a>(
    visible: &[Range<MultiBufferOffset>],
    matches: impl Iterator<Item = &'a Range<MultiBufferOffset>>,
) -> Vec<Range<MultiBufferOffset>> {
    let mut matches = matches.peekable();
    let mut backdrop = Vec::new();
    for visible_range in visible {
        let mut start = visible_range.start;
        while let Some(target) = matches
            .peek()
            .filter(|range| range.start < visible_range.end)
        {
            if start < target.start {
                backdrop.push(start..target.start);
            }
            start = start.max(target.end);
            matches.next();
        }
        if start < visible_range.end {
            backdrop.push(start..visible_range.end);
        }
    }
    backdrop
}

fn visible_buffer_ranges(
    editor: &Editor,
    display: &DisplaySnapshot,
    cx: &App,
) -> Vec<Range<MultiBufferOffset>> {
    let visible = editor.visible_text_ranges();
    let Some((first, last)) = visible.first().zip(visible.last()) else {
        return Vec::new();
    };
    let buffer = display.buffer_snapshot();
    let search_range = display.display_point_to_anchor(first.start, Bias::Right)
        ..display.display_point_to_anchor(last.end, Bias::Left);
    let mut hidden: Vec<_> = editor
        .redacted_ranges(search_range.clone(), display, cx)
        .into_iter()
        .map(|range| {
            range.start.to_offset(display, Bias::Left)..range.end.to_offset(display, Bias::Right)
        })
        .chain(
            display
                .folds_in_range(search_range)
                .map(|fold| fold.range.start.to_offset(buffer)..fold.range.end.to_offset(buffer)),
        )
        .collect();
    hidden.sort_unstable_by_key(|range| range.start);
    let mut hidden = hidden.into_iter().peekable();
    let mut ranges: Vec<Range<MultiBufferOffset>> = Vec::new();
    let mut append = |range: Range<MultiBufferOffset>| {
        if range.start < range.end {
            if let Some(previous) = ranges.last_mut()
                && previous.end == range.start
            {
                previous.end = range.end;
            } else {
                ranges.push(range);
            }
        }
    };
    for row in visible {
        let mut start = row.start.to_offset(display, Bias::Right);
        let end = row.end.to_offset(display, Bias::Left);
        while let Some(hidden_range) = hidden.peek().filter(|range| range.start < end) {
            append(start..hidden_range.start);
            start = start.max(hidden_range.end);
            if hidden_range.end > end {
                break;
            }
            hidden.next();
        }
        append(start..end);
    }
    ranges
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn test_flash_jump_label_capacity_with_restricted_first_letter() {
        let labels = jump_labels(LABELS.len() + 1, b"z");
        assert_eq!(labels.first().map(String::as_str), Some("zaa"));
        assert_eq!(labels.last().map(String::as_str), Some("zsa"));
        assert_eq!(labels.iter().collect::<HashSet<_>>().len(), labels.len());
    }
}
