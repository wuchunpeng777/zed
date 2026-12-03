use editor::{Anchor, Editor};
use gpui::{App, Entity, Task};
use language::{Outline, OutlineItem, OutlineSearchEntry};
use text::ToPoint as _;

pub(crate) struct DocumentSymbolMatch {
    pub(crate) label: String,
    pub(crate) description: String,
    pub(crate) positions: Vec<usize>,
    pub(crate) target: Anchor,
}

pub(crate) fn search_document_symbols(
    editor: &Entity<Editor>,
    query: &str,
    cx: &mut App,
) -> Task<Vec<DocumentSymbolMatch>> {
    let multibuffer = editor.read(cx).buffer().read(cx).snapshot(cx);
    let Some(buffer) = multibuffer.as_singleton() else {
        return Task::ready(Vec::new());
    };
    let buffer_id = buffer.remote_id();
    let items = editor.update(cx, |editor, cx| editor.buffer_outline_items(buffer_id, cx));
    let query = query.trim().to_owned();
    let executor = cx.background_executor().clone();

    cx.background_executor().spawn(async move {
        let items = items.await;
        let Some(buffer) = multibuffer.as_singleton() else {
            return Vec::new();
        };
        let to_match = |item: &OutlineItem<text::Anchor>, positions| {
            let anchor = item.selection_range.start;
            if !buffer.can_resolve(&anchor) {
                return None;
            }
            Some(DocumentSymbolMatch {
                label: item.text.to_string(),
                description: format!("Line {}", anchor.to_point(buffer).row + 1),
                positions,
                target: multibuffer.anchor_in_buffer(anchor)?,
            })
        };
        if query.is_empty() {
            return items
                .iter()
                .filter_map(|item| to_match(item, Vec::new()))
                .collect();
        }

        let outline = Outline::new(items);
        let mut matches = outline
            .search(&query, executor)
            .await
            .into_iter()
            .filter_map(OutlineSearchEntry::into_match)
            .collect::<Vec<_>>();
        matches.sort_by(|left, right| right.score.total_cmp(&left.score));
        matches
            .into_iter()
            .filter_map(|matched| {
                let item = outline.items.get(matched.candidate_id)?;
                to_match(item, matched.positions)
            })
            .collect()
    })
}
