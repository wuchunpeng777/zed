use std::{ops::Range, time::Duration};

use editor::EditorSettings;
use gpui::{App, Entity, Task};
use language::{Anchor, Bias, Buffer, BufferSnapshot, Point, ToOffset, ToPoint};
use project::search::SearchResult;
use project::{Project, ProjectPath};
use settings::Settings;
use util::paths::PathMatcher;

use super::{MAX_MATCHES, project_display_path};
use crate::SearchOptions;

const SEARCH_DEBOUNCE: Duration = Duration::from_millis(150);
const PREVIEW_PREFIX_BYTES: usize = 48;
const PREVIEW_BYTES: usize = 240;

pub(crate) struct TextMatch {
    pub(crate) label: String,
    pub(crate) description: String,
    pub(crate) positions: Vec<usize>,
    pub(crate) buffer: Entity<Buffer>,
    pub(crate) range: Range<Anchor>,
}

pub(crate) fn search_text(
    project: &Entity<Project>,
    query: &str,
    cx: &mut App,
) -> Task<anyhow::Result<Vec<TextMatch>>> {
    if query.is_empty() {
        return Task::ready(Ok(Vec::new()));
    }

    let settings = EditorSettings::get_global(cx);
    let mut options = SearchOptions::from_settings(&settings.search);
    if settings.use_smartcase_search {
        options.set(
            SearchOptions::CASE_SENSITIVE,
            query.chars().any(char::is_uppercase),
        );
    }
    let project = project.clone();
    let include_root = project.read(cx).visible_worktrees(cx).nth(1).is_some();
    let query = options.build_query(
        query,
        PathMatcher::default(),
        PathMatcher::default(),
        include_root,
        None,
    );

    cx.spawn(async move |cx| {
        let query = query?;
        cx.background_executor().timer(SEARCH_DEBOUNCE).await;
        let search = project.update(cx, |project, cx| project.search(query, cx));
        let mut matches = Vec::new();

        while matches.len() < MAX_MATCHES {
            let Ok(result) = search.rx.recv().await else {
                break;
            };
            if let SearchResult::Buffer { buffer, ranges } = result {
                buffer.read_with(cx, |document, cx| {
                    let project = project.read(cx);
                    let snapshot = document.snapshot();
                    let path = document.file().map(|file| {
                        let project_path = ProjectPath {
                            worktree_id: file.worktree_id(cx),
                            path: file.path().clone(),
                        };
                        project_display_path(project, &project_path, include_root, cx)
                            .display(project.path_style(cx))
                            .into_owned()
                    });
                    let path = path.as_deref().unwrap_or("Untitled");
                    let available_slots = MAX_MATCHES - matches.len();
                    matches.extend(ranges.into_iter().take(available_slots).map(|range| {
                        let point = range.start.to_point(&snapshot);
                        let (label, positions) = line_preview(&snapshot, &range, point);
                        TextMatch {
                            label,
                            description: format!("{path}:{}", point.row + 1),
                            positions,
                            buffer: buffer.clone(),
                            range,
                        }
                    }));
                });
            }
        }
        Ok(matches)
    })
}

fn line_preview(
    snapshot: &BufferSnapshot,
    range: &Range<Anchor>,
    point: Point,
) -> (String, Vec<usize>) {
    let start = range.start.to_offset(snapshot);
    let end = range.end.to_offset(snapshot);
    let line_start = start.saturating_sub(point.column as usize);
    let line_end = snapshot.point_to_offset(Point::new(point.row, snapshot.line_len(point.row)));
    // Keep the match visible and bound the work for very long lines in generated files.
    let preview_start = snapshot.clip_offset(
        start.saturating_sub(PREVIEW_PREFIX_BYTES).max(line_start),
        Bias::Left,
    );
    let preview_end = snapshot.clip_offset(
        preview_start.saturating_add(PREVIEW_BYTES).min(line_end),
        Bias::Right,
    );
    let preview = snapshot
        .text_for_range(preview_start..preview_end)
        .collect::<String>();
    let prefix = if preview_start > line_start {
        "…"
    } else {
        ""
    };
    let suffix = if preview_end < line_end { "…" } else { "" };
    let positions = preview
        .char_indices()
        .filter_map(|(index, _)| {
            (start..end)
                .contains(&(preview_start + index))
                .then_some(prefix.len() + index)
        })
        .collect();
    (format!("{prefix}{preview}{suffix}"), positions)
}
