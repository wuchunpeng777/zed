use super::{GitStore, GitStoreEvent, decode_git_text};
use anyhow::{Context as _, Result, bail, ensure};
use buffer_diff::BufferDiff;
use collections::HashMap;
use fs::Fs;
use futures::{FutureExt, StreamExt, future::Shared};
use git::status::{GitSummary, StatusCode};
use gpui::{App, AppContext, Context, Entity, Task, WeakEntity};
use language::Buffer;
use quick_xml::{
    Reader, XmlVersion,
    escape::unescape,
    events::{BytesStart, Event},
    name::QName,
};
use settings::WorktreeId;
use std::{
    ffi::OsString,
    ops::Range,
    path::{Path, PathBuf},
    sync::Arc,
    time::Duration,
};
use text::{BufferId, LineEnding};
use time::{OffsetDateTime, format_description::well_known::Rfc3339};
use util::{command::new_command, paths::PathStyle, rel_path::RelPath};
use worktree::{File, Worktree};

#[derive(Default)]
pub(super) struct SvnStore {
    worktrees: HashMap<WorktreeId, SvnWorktree>,
    buffers: HashMap<BufferId, SvnBuffer>,
}

struct SvnWorktree {
    root: Arc<Path>,
    database: Option<PathBuf>,
    metadata_watch: Option<Task<()>>,
    statuses: Option<SvnStatuses>,
    blame: HashMap<BufferId, CachedSvnBlame>,
    refresh: Option<Task<()>>,
    pending_refresh: Option<bool>,
    last_error: Option<String>,
}

impl SvnWorktree {
    fn has_pristine(&self, path: &RelPath) -> bool {
        self.database.is_some()
            && self
                .statuses
                .as_ref()
                .is_some_and(|statuses| statuses.base_kind(path) == BaseKind::Pristine)
    }
}

type SvnBlameTask = Shared<Task<Result<Arc<SvnBlame>, String>>>;

struct CachedSvnBlame {
    path: Arc<RelPath>,
    task: SvnBlameTask,
}

#[derive(Debug)]
pub struct SvnBlame {
    pub entries: Vec<SvnBlameLine>,
    pub base_text: Arc<str>,
}

#[derive(Debug, PartialEq, Eq)]
pub struct SvnBlameLine {
    pub range: Range<u32>,
    pub revision: u64,
    pub author: Option<String>,
    pub author_time: Option<i64>,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum BaseKind {
    Pristine,
    Added,
    Untracked,
    Unavailable,
}

#[derive(Default)]
struct SvnStatuses {
    summaries: HashMap<Arc<RelPath>, GitSummary>,
    base_kinds: HashMap<Arc<RelPath>, BaseKind>,
}

impl SvnStatuses {
    fn summary(&self, path: &RelPath) -> GitSummary {
        self.summaries.get(path).copied().unwrap_or_else(|| {
            if self.base_kind(path) == BaseKind::Untracked {
                GitSummary::UNTRACKED
            } else {
                GitSummary::UNCHANGED
            }
        })
    }

    fn base_kind(&self, path: &RelPath) -> BaseKind {
        let mut path = Some(path);
        while let Some(current) = path {
            if let Some(kind) = self.base_kinds.get(current) {
                return *kind;
            }
            path = current.parent();
        }
        BaseKind::Pristine
    }
}

struct SvnBuffer {
    buffer: WeakEntity<Buffer>,
    diff: WeakEntity<BufferDiff>,
    worktree_id: WorktreeId,
    path: Arc<RelPath>,
    requested_base: Option<BaseKind>,
    // The inner None is an added file with no BASE revision.
    base: Option<Option<Arc<str>>>,
    load: Option<Task<()>>,
    recalculate: Option<Task<()>>,
}

impl SvnBuffer {
    fn set_base(&mut self, base: Option<Option<Arc<str>>>, cx: &mut App) {
        if self.base == base {
            return;
        }
        self.base = base;
        if self.base.is_some() {
            self.recalculate(cx);
        } else if let (Some(buffer), Some(diff)) = (self.buffer.upgrade(), self.diff.upgrade()) {
            let snapshot = buffer.read(cx).text_snapshot();
            self.recalculate.take();
            self.recalculate = Some(diff.update(cx, |diff, cx| {
                diff.set_base_text(Some(snapshot.text().into()), snapshot, cx)
            }));
        }
    }

    fn recalculate(&mut self, cx: &mut App) {
        if let (Some(base), Some(buffer), Some(diff)) =
            (&self.base, self.buffer.upgrade(), self.diff.upgrade())
        {
            let snapshot = buffer.read(cx).text_snapshot();
            self.recalculate.take();
            self.recalculate = Some(diff.update(cx, |diff, cx| {
                diff.set_base_text(base.clone(), snapshot, cx)
            }));
        }
    }
}

impl SvnStore {
    pub(super) fn track(
        &mut self,
        worktree: &Entity<Worktree>,
        fs: &Arc<dyn Fs>,
        cx: &mut Context<GitStore>,
    ) {
        let worktree = worktree.read(cx);
        if fs.is_fake() || !worktree.is_visible() || worktree.is_single_file() {
            return;
        }

        let id = worktree.id();
        let root = worktree.abs_path();
        if !self
            .worktrees
            .get(&id)
            .is_some_and(|worktree| worktree.root == root)
        {
            self.remove_worktree(id, cx);
            self.worktrees.insert(
                id,
                SvnWorktree {
                    root,
                    database: None,
                    metadata_watch: None,
                    statuses: None,
                    blame: HashMap::default(),
                    refresh: None,
                    pending_refresh: None,
                    last_error: None,
                },
            );
        }
        self.schedule_refresh(id, false, fs.clone(), cx);
    }

    pub(super) fn remove_worktree(&mut self, id: WorktreeId, cx: &mut Context<GitStore>) {
        if let Some(worktree) = self.worktrees.remove(&id) {
            if worktree.statuses.is_some() {
                cx.emit(GitStoreEvent::SvnStatusesChanged);
            }
            if worktree.database.is_some() {
                cx.emit(GitStoreEvent::SvnBlameChanged(id));
            }
        }
        self.buffers.retain(|_, buffer| {
            if buffer.worktree_id != id {
                return true;
            }
            buffer.set_base(None, cx);
            if let Some(clear) = buffer.recalculate.take() {
                clear.detach();
            }
            false
        });
    }

    pub(super) fn summary(&self, id: WorktreeId, path: &RelPath) -> GitSummary {
        self.worktrees
            .get(&id)
            .and_then(|worktree| worktree.statuses.as_ref())
            .map(|statuses| statuses.summary(path))
            .unwrap_or_default()
    }

    pub(super) fn blame_root(&self, id: WorktreeId, path: &RelPath) -> Option<Arc<Path>> {
        let worktree = self.worktrees.get(&id)?;
        worktree.has_pristine(path).then(|| worktree.root.clone())
    }

    pub(super) fn blame(
        &mut self,
        id: WorktreeId,
        buffer_id: BufferId,
        path: Arc<RelPath>,
        cx: &mut Context<GitStore>,
    ) -> Task<Result<Option<Arc<SvnBlame>>>> {
        let Some(worktree) = self
            .worktrees
            .get_mut(&id)
            .filter(|worktree| worktree.has_pristine(&path))
        else {
            return Task::ready(Ok(None));
        };

        let task = if let Some(cached) = worktree.blame.get(&buffer_id)
            && cached.path == path
            && !cached.task.peek().is_some_and(Result::is_err)
        {
            cached.task.clone()
        } else {
            let root = worktree.root.clone();
            let task = cx
                .background_spawn({
                    let path = path.clone();
                    async move {
                        blame(&root, &path)
                            .await
                            .map(Arc::new)
                            .map_err(|error| format!("{error:#}"))
                    }
                })
                .shared();
            worktree.blame.insert(
                buffer_id,
                CachedSvnBlame {
                    path,
                    task: task.clone(),
                },
            );
            task
        };

        cx.background_spawn(async move { task.await.map(Some).map_err(anyhow::Error::msg) })
    }

    fn schedule_refresh(
        &mut self,
        id: WorktreeId,
        metadata_changed: bool,
        fs: Arc<dyn Fs>,
        cx: &mut Context<GitStore>,
    ) {
        let Some(worktree) = self.worktrees.get_mut(&id) else {
            return;
        };
        worktree.pending_refresh =
            Some(worktree.pending_refresh.unwrap_or_default() || metadata_changed);
        if worktree.refresh.is_some() {
            return;
        }

        let root = worktree.root.clone();
        worktree.refresh = Some(cx.spawn(async move |this, cx| {
            loop {
                cx.background_executor()
                    .timer(Duration::from_millis(150))
                    .await;
                let Ok(Some((metadata_changed, old_database))) = this.update(cx, |this, _| {
                    let worktree = this.svn.worktrees.get_mut(&id)?;
                    match worktree.pending_refresh.take() {
                        Some(changed) => Some((changed, worktree.database.clone())),
                        None => {
                            worktree.refresh.take();
                            None
                        }
                    }
                }) else {
                    break;
                };

                let database = cx
                    .background_spawn({
                        let root = root.clone();
                        let fs = fs.clone();
                        async move {
                            root.ancestors()
                                .map(|directory| directory.join(".svn").join("wc.db"))
                                .find(|path| fs.path_exists(path))
                        }
                    })
                    .await;
                let database_changed = old_database != database;
                if database_changed
                    && this
                        .update(cx, |this, cx| {
                            this.svn
                                .watch_database(id, database.clone(), fs.clone(), cx);
                        })
                        .is_err()
                {
                    break;
                }
                let results = match database {
                    Some(_) => {
                        cx.background_spawn({
                            let root = root.clone();
                            async move { read_statuses(&root).await.map(Some) }
                        })
                        .await
                    }
                    None => Ok(None),
                };
                if this
                    .update(cx, |this, cx| match results {
                        Ok(statuses) => {
                            this.svn.update_statuses(
                                id,
                                statuses,
                                metadata_changed || database_changed,
                                cx,
                            );
                        }
                        Err(error) => {
                            let message = format!(
                                "Could not refresh SVN status in {}: {error:#}",
                                root.display()
                            );
                            if let Some(worktree) = this.svn.worktrees.get_mut(&id)
                                && worktree.last_error.as_ref() != Some(&message)
                            {
                                log::warn!("{message}");
                                worktree.last_error = Some(message.clone());
                                if let Some(project) =
                                    this.project.as_ref().and_then(WeakEntity::upgrade)
                                {
                                    project.update(cx, |_, cx| {
                                        cx.emit(crate::Event::Toast {
                                            notification_id: format!(
                                                "svn-status-{}",
                                                id.to_proto()
                                            )
                                            .into(),
                                            message,
                                            link: None,
                                        });
                                    });
                                }
                            }
                        }
                    })
                    .is_err()
                {
                    break;
                }
            }
        }));
    }

    fn watch_database(
        &mut self,
        id: WorktreeId,
        database: Option<PathBuf>,
        fs: Arc<dyn Fs>,
        cx: &mut Context<GitStore>,
    ) {
        let Some(worktree) = self.worktrees.get_mut(&id) else {
            return;
        };
        worktree.database = database.clone();
        worktree.metadata_watch = database.map(|database| {
            cx.spawn(async move |this, cx| {
                let (mut changes, _) = fs.watch(&database, Duration::from_millis(100)).await;
                while let Some(changes) = changes.next().await {
                    if changes.iter().any(|change| change.kind.is_some())
                        && this
                            .update(cx, |this, cx| {
                                this.svn.schedule_refresh(id, true, fs.clone(), cx);
                            })
                            .is_err()
                    {
                        break;
                    }
                }
            })
        });
    }

    fn update_statuses(
        &mut self,
        id: WorktreeId,
        statuses: Option<SvnStatuses>,
        reload_bases: bool,
        cx: &mut Context<GitStore>,
    ) {
        let Some(worktree) = self.worktrees.get_mut(&id) else {
            return;
        };
        worktree.last_error = None;
        if worktree.statuses.is_none() && statuses.is_some() {
            cx.emit(GitStoreEvent::SvnWorkingCopyAdded(id));
        }
        if worktree.statuses.as_ref().map(|s| &s.summaries)
            != statuses.as_ref().map(|s| &s.summaries)
        {
            cx.emit(GitStoreEvent::SvnStatusesChanged);
        }
        if reload_bases && worktree.statuses.is_some() {
            worktree.blame.clear();
            cx.emit(GitStoreEvent::SvnBlameChanged(id));
        }
        worktree.statuses = statuses;
        for (buffer_id, buffer) in &mut self.buffers {
            if buffer.worktree_id == id && buffer.diff.upgrade().is_some() {
                Self::load_base(*buffer_id, buffer, Some(worktree), reload_bases, cx);
            }
        }
    }

    pub(super) fn open_diff(
        &mut self,
        buffer: &Entity<Buffer>,
        cx: &mut Context<GitStore>,
    ) -> Option<Entity<BufferDiff>> {
        let source = buffer.read(cx);
        let file = File::from_dyn(source.file())?;
        let worktree_id = file.worktree_id(cx);
        let worktree = self.worktrees.get(&worktree_id)?;
        worktree.statuses.as_ref()?;

        let buffer_id = source.remote_id();
        if let Some(diff) = self
            .buffers
            .get(&buffer_id)
            .and_then(|buffer| buffer.diff.upgrade())
        {
            return Some(diff);
        }

        let path = file.path.clone();
        let snapshot = source.text_snapshot();
        let language = source.language().cloned();
        let language_registry = source.language_registry();
        let diff = cx.new(|cx| BufferDiff::new(&snapshot, language, language_registry, cx));
        let mut state = SvnBuffer {
            buffer: buffer.downgrade(),
            diff: diff.downgrade(),
            worktree_id,
            path,
            requested_base: None,
            base: None,
            load: None,
            recalculate: None,
        };
        Self::load_base(buffer_id, &mut state, Some(worktree), false, cx);
        self.buffers.insert(buffer_id, state);
        Some(diff)
    }

    pub(super) fn remove_buffer(&mut self, id: BufferId) {
        self.buffers.remove(&id);
        self.remove_blame(id);
    }

    fn remove_blame(&mut self, id: BufferId) {
        for worktree in self.worktrees.values_mut() {
            worktree.blame.remove(&id);
        }
    }

    pub(super) fn file_changed(&mut self, buffer: &Entity<Buffer>, cx: &mut Context<GitStore>) {
        let source = buffer.read(cx);
        let id = source.remote_id();
        self.remove_blame(id);
        let Some(state) = self.buffers.get_mut(&id) else {
            return;
        };
        let Some(file) = File::from_dyn(source.file()) else {
            state.load.take();
            state.requested_base = None;
            state.set_base(None, cx);
            return;
        };
        state.worktree_id = file.worktree_id(cx);
        state.path = file.path.clone();
        state.load.take();
        state.requested_base = None;
        state.set_base(None, cx);
        Self::load_base(id, state, self.worktrees.get(&state.worktree_id), false, cx);
    }

    pub(super) fn recalculate(&mut self, buffer: &Entity<Buffer>, cx: &mut App) {
        if let Some(state) = self.buffers.get_mut(&buffer.read(cx).remote_id()) {
            state.recalculate(cx);
        }
    }

    fn load_base(
        id: BufferId,
        buffer: &mut SvnBuffer,
        worktree: Option<&SvnWorktree>,
        reload: bool,
        cx: &mut Context<GitStore>,
    ) {
        let base_kind = worktree
            .and_then(|worktree| worktree.statuses.as_ref())
            .map_or(BaseKind::Unavailable, |statuses| {
                statuses.base_kind(&buffer.path)
            });
        let base_kind = if buffer
            .buffer
            .upgrade()
            .is_some_and(|buffer| GitStore::buffer_is_symlink(&buffer, cx))
        {
            BaseKind::Unavailable
        } else {
            base_kind
        };
        if buffer.requested_base == Some(base_kind) && !(reload && base_kind == BaseKind::Pristine)
        {
            return;
        }
        buffer.requested_base = Some(base_kind);
        buffer.load.take();

        match base_kind {
            BaseKind::Unavailable => buffer.set_base(None, cx),
            BaseKind::Added | BaseKind::Untracked => buffer.set_base(Some(None), cx),
            BaseKind::Pristine => {
                let Some(worktree) = worktree else { return };
                let root = worktree.root.clone();
                let path = buffer.path.clone();
                buffer.load = Some(cx.spawn(async move |this, cx| {
                    let base = cx
                        .background_spawn(async move { read_base(&root, &path).await })
                        .await;
                    if let Err(error) = this.update(cx, |this, cx| {
                        let Some(buffer) = this.svn.buffers.get_mut(&id) else {
                            return;
                        };
                        match base {
                            Ok(text) => buffer.set_base(Some(Some(text)), cx),
                            Err(error) => {
                                log::debug!(
                                    "Could not load SVN BASE for {}: {error:#}",
                                    buffer.path
                                );
                                buffer.requested_base = None;
                            }
                        }
                    }) {
                        log::trace!("Could not apply SVN BASE: {error:#}");
                    }
                }));
            }
        }
    }
}

async fn svn_command(root: &Path, args: &[&str], target: &std::ffi::OsStr) -> Result<Vec<u8>> {
    let svn = which::which("svn").context("SVN requires the svn executable on PATH")?;
    let output = new_command(svn)
        .current_dir(root)
        .kill_on_drop(true)
        .arg("--non-interactive")
        .args(args)
        .arg("--")
        .arg(target)
        .output()
        .await
        .context("could not run svn")?;
    ensure!(
        output.status.success(),
        "{}",
        String::from_utf8_lossy(&output.stderr).trim()
    );
    Ok(output.stdout)
}

async fn read_statuses(root: &Path) -> Result<SvnStatuses> {
    // Using the opened folder as the target keeps status work bounded to that
    // subtree even when its wc.db is in an ancestor.
    let output = svn_command(
        root,
        &["status", "--xml", "--no-ignore", "--ignore-externals"],
        std::ffi::OsStr::new(".@"),
    )
    .await?;
    parse_statuses(&output, PathStyle::local())
}

fn working_target(path: &RelPath) -> OsString {
    let mut target = OsString::from(path.as_std_path());
    // Keep the default working-copy peg so a scheduled copy follows its source.
    target.push("@");
    target
}

async fn read_base(root: &Path, path: &RelPath) -> Result<Arc<str>> {
    let target = working_target(path);
    let output = svn_command(root, &["cat", "--revision", "BASE"], &target).await?;
    decode_git_text(output).map(Arc::from)
}

async fn blame(root: &Path, path: &RelPath) -> Result<SvnBlame> {
    let target = working_target(path);
    // Pin both queries to the same revision if the working copy is updated while they run.
    let output = svn_command(root, &["info", "--show-item", "revision"], &target).await?;
    let revision = std::str::from_utf8(&output)?
        .trim()
        .parse::<u64>()
        .context("invalid SVN BASE revision")?;
    let revision_range = format!("0:{revision}");
    let revision = revision.to_string();
    let cat_args = ["cat", "--revision", &revision];
    let blame_args = ["blame", "--xml", "--revision", &revision_range];
    let (base_text, output) = futures::try_join!(
        svn_command(root, &cat_args, &target),
        svn_command(root, &blame_args, &target),
    )?;
    Ok(SvnBlame {
        entries: parse_blame(&output)?,
        base_text: LineEnding::normalize_arc(decode_git_text(base_text)?.into()),
    })
}

pub(super) async fn revision_details(
    root: &Path,
    path: &RelPath,
    revision: u64,
) -> Result<Option<String>> {
    let target = working_target(path);
    let output = svn_command(
        root,
        &["log", "--xml", "--revision", &revision.to_string()],
        &target,
    )
    .await?;
    parse_revision_message(&output)
}

fn parse_blame(xml: &[u8]) -> Result<Vec<SvnBlameLine>> {
    let mut reader = Reader::from_reader(xml);
    reader.config_mut().expand_empty_elements = true;
    let mut entries: Vec<SvnBlameLine> = Vec::new();
    loop {
        match reader.read_event()? {
            Event::Start(entry) if entry.name().as_ref() == b"entry" => {
                let number = xml_number(&entry, "line-number", &reader)?;
                let Some(line) = parse_blame_line(&mut reader, number)? else {
                    continue;
                };
                if let Some(previous) = entries.last_mut()
                    && previous.revision == line.revision
                    && previous.range.end == line.range.start
                {
                    previous.range.end = line.range.end;
                } else {
                    entries.push(line);
                }
            }
            Event::Eof => return Ok(entries),
            _ => {}
        }
    }
}

fn parse_blame_line(reader: &mut Reader<&[u8]>, number: u32) -> Result<Option<SvnBlameLine>> {
    let row = number.checked_sub(1).context("invalid SVN line number")?;
    let mut revision = None;
    let mut author = None;
    let mut author_time = None;
    loop {
        match reader.read_event()? {
            Event::Start(field) => match field.name().as_ref() {
                b"commit" => revision = Some(xml_number(&field, "revision", reader)?),
                b"author" => author = Some(read_xml_text(reader, field.name())?),
                b"date" => {
                    let date = read_xml_text(reader, field.name())?;
                    author_time = Some(OffsetDateTime::parse(&date, &Rfc3339)?.unix_timestamp());
                }
                _ => {}
            },
            Event::End(entry) if entry.name().as_ref() == b"entry" => break,
            Event::Eof => bail!("missing SVN blame entry end"),
            _ => {}
        }
    }
    Ok(revision.map(|revision| SvnBlameLine {
        range: row..number,
        revision,
        author,
        author_time,
    }))
}

fn parse_revision_message(xml: &[u8]) -> Result<Option<String>> {
    let mut reader = Reader::from_reader(xml);
    loop {
        match reader.read_event()? {
            Event::Start(message) if message.name().as_ref() == b"msg" => {
                return Ok(Some(read_xml_text(&mut reader, message.name())?));
            }
            Event::Empty(message) if message.name().as_ref() == b"msg" => {
                return Ok(Some(String::new()));
            }
            Event::Eof => return Ok(None),
            _ => {}
        }
    }
}

fn xml_number<T>(element: &BytesStart<'_>, name: &str, reader: &Reader<&[u8]>) -> Result<T>
where
    T: std::str::FromStr,
    T::Err: std::error::Error + Send + Sync + 'static,
{
    let attribute = element
        .try_get_attribute(name)?
        .with_context(|| format!("missing SVN {name}"))?;
    Ok(attribute
        .decoded_and_normalized_value(XmlVersion::Implicit1_0, reader.decoder())?
        .parse()?)
}

fn read_xml_text(reader: &mut Reader<&[u8]>, name: QName<'_>) -> Result<String> {
    let content = reader.read_text(name)?.xml10_content()?;
    Ok(unescape(&content)?.into_owned())
}

fn parse_statuses(xml: &[u8], path_style: PathStyle) -> Result<SvnStatuses> {
    let mut statuses = SvnStatuses::default();
    let mut reader = Reader::from_reader(xml);
    let mut path = None;
    loop {
        match reader.read_event()? {
            Event::Start(entry) if entry.name().as_ref() == b"entry" => {
                let attribute = entry
                    .try_get_attribute("path")?
                    .context("missing SVN entry path")?;
                let name = attribute
                    .decoded_and_normalized_value(XmlVersion::Implicit1_0, reader.decoder())?;
                path = Some(RelPath::new(Path::new(name.as_ref()), path_style)?.into_owned());
            }
            Event::Start(status) | Event::Empty(status)
                if status.name().as_ref() == b"wc-status" =>
            {
                let Some(path) = &path else { continue };
                let item = status
                    .try_get_attribute("item")?
                    .context("missing SVN status item")?;
                let has_attribute = |name: &str, value: &[u8]| -> Result<bool> {
                    Ok(status
                        .try_get_attribute(name)?
                        .is_some_and(|attribute| attribute.value.as_ref() == value))
                };
                let (summary, base) = match item.value.as_ref() {
                    b"unversioned" => (GitSummary::UNTRACKED, Some(BaseKind::Untracked)),
                    b"ignored" | b"external" => {
                        (GitSummary::UNCHANGED, Some(BaseKind::Unavailable))
                    }
                    b"added" | b"replaced" => (
                        if item.value.as_ref() == b"added" {
                            StatusCode::Added.index().summary()
                        } else {
                            StatusCode::Modified.worktree().summary()
                        },
                        (!has_attribute("copied", b"true")?).then_some(BaseKind::Added),
                    ),
                    b"deleted" | b"missing" | b"incomplete" => {
                        (StatusCode::Deleted.worktree().summary(), None)
                    }
                    b"modified" | b"obstructed" => {
                        (StatusCode::Modified.worktree().summary(), None)
                    }
                    _ => (GitSummary::UNCHANGED, None),
                };
                let summary = if item.value.as_ref() == b"conflicted"
                    || has_attribute("tree-conflicted", b"true")?
                    || has_attribute("props", b"conflicted")?
                {
                    GitSummary::CONFLICT
                } else if summary == GitSummary::UNCHANGED && has_attribute("props", b"modified")? {
                    StatusCode::Modified.worktree().summary()
                } else {
                    summary
                };
                if let Some(base) = base {
                    statuses.base_kinds.insert(Arc::from(path.as_ref()), base);
                }
                if summary != GitSummary::UNCHANGED {
                    let mut ancestor = Some(path.as_ref());
                    while let Some(path) = ancestor {
                        *statuses.summaries.entry(Arc::from(path)).or_default() += summary;
                        ancestor = path.parent();
                    }
                }
            }
            Event::End(entry) if entry.name().as_ref() == b"entry" => path = None,
            Event::Eof => break,
            _ => {}
        }
    }
    Ok(statuses)
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::{ffi::OsStr, fs};

    #[test]
    fn parses_svn_blame_and_revision_messages() -> Result<()> {
        let entries = parse_blame(
            br#"<blame><target path="folder/a &amp; b@.txt">
                <entry line-number="1"><commit revision="2">
                    <author>Alex &amp; Sam</author><date>1970-01-01T00:00:02.012345Z</date>
                </commit></entry>
                <entry line-number="2"><commit revision="2">
                    <author>Alex &amp; Sam</author><date>1970-01-01T00:00:02.012345Z</date>
                </commit></entry>
                <entry line-number="3"/>
                <entry line-number="4"><commit revision="2"/></entry>
                <entry line-number="5"><commit revision="8"/></entry>
            </target></blame>"#,
        )?;
        assert_eq!(
            entries,
            vec![
                SvnBlameLine {
                    range: 0..2,
                    revision: 2,
                    author: Some("Alex & Sam".into()),
                    author_time: Some(2),
                },
                SvnBlameLine {
                    range: 3..4,
                    revision: 2,
                    author: None,
                    author_time: None,
                },
                SvnBlameLine {
                    range: 4..5,
                    revision: 8,
                    author: None,
                    author_time: None,
                },
            ],
        );
        assert_eq!(
            parse_revision_message(
                b"<log><logentry revision=\"2\"><msg>Fix &lt;file&gt; &amp; test\r\nDetails</msg></logentry></log>",
            )?,
            Some("Fix <file> & test\nDetails".into()),
        );
        assert_eq!(
            parse_revision_message(b"<log><logentry><msg/></logentry></log>")?,
            Some(String::new())
        );
        assert_eq!(parse_revision_message(b"<log/>")?, None);
        Ok(())
    }

    #[test]
    fn parses_and_aggregates_svn_status() -> Result<()> {
        let statuses = parse_statuses(
            br#"<status><target path=".">
                <entry path="."><wc-status item="normal" props="modified"/></entry>
                <entry path="folder\a &amp; b@.txt"><wc-status item="modified" props="none"/></entry>
                <entry path="folder/deleted"><wc-status item="missing" props="none"/></entry>
                <entry path="folder/conflict"><wc-status item="normal" tree-conflicted="true"/></entry>
                <entry path="added"><wc-status item="added" props="none"/></entry>
                <entry path="copy"><wc-status item="added" copied="true"/></entry>
                <entry path="replacement"><wc-status item="replaced" revision="1"/></entry>
                <entry path="untracked"><wc-status item="unversioned" props="none"/></entry>
                <entry path="ignored"><wc-status item="ignored" props="none"/></entry>
            </target></status>"#,
            PathStyle::Windows,
        )?;
        let path = RelPath::new_test;
        let summary = |name| statuses.summaries.get(path(name).as_ref()).copied();
        assert_eq!(
            summary("folder/a & b@.txt")
                .context("modified file")?
                .worktree
                .modified,
            1
        );
        let folder = summary("folder").context("folder summary")?;
        assert_eq!(folder.worktree.modified, 1);
        assert_eq!(folder.worktree.deleted, 1);
        assert_eq!(folder.conflict, 1);
        assert_eq!(summary("").context("root summary")?.worktree.modified, 3);
        assert_eq!(summary("untracked"), Some(GitSummary::UNTRACKED));
        assert_eq!(summary("ignored"), None);
        assert_eq!(
            statuses.base_kind(&path("untracked/child")),
            BaseKind::Untracked
        );
        assert_eq!(
            statuses.summary(&path("untracked/child")),
            GitSummary::UNTRACKED
        );
        assert_eq!(
            statuses.base_kind(&path("ignored/child")),
            BaseKind::Unavailable
        );
        assert_eq!(statuses.base_kind(&path("added")), BaseKind::Added);
        assert_eq!(statuses.base_kind(&path("copy")), BaseKind::Pristine);
        assert_eq!(statuses.base_kind(&path("replacement")), BaseKind::Added);
        assert_eq!(statuses.base_kind(&path("clean")), BaseKind::Pristine);
        Ok(())
    }

    #[test]
    #[ignore = "requires svn and svnadmin on PATH"]
    fn scans_only_the_open_folder_and_reads_local_base() -> Result<()> {
        smol::block_on(async {
            let temp = tempfile::tempdir()?;
            let repository = temp.path().join("repository");
            let output = new_command(which::which("svnadmin")?)
                .arg("create")
                .arg(&repository)
                .output()
                .await?;
            ensure!(output.status.success(), "svnadmin create failed");
            let url = url::Url::from_directory_path(&repository)
                .ok()
                .context("invalid test repository path")?;
            svn_command(
                temp.path(),
                &["checkout", url.as_str()],
                OsStr::new("working-copy"),
            )
            .await?;
            let working_copy = temp.path().join("working-copy");
            let opened = working_copy.join("opened folder");
            let sibling = working_copy.join("sibling");
            fs::create_dir(&opened)?;
            fs::create_dir(&sibling)?;
            let file = opened.join("a & b@.txt");
            let sibling_file = sibling.join("unrelated.txt");
            fs::write(&file, "original\r\nunchanged\r\n")?;
            fs::write(&sibling_file, "original\n")?;
            svn_command(&working_copy, &["add", "--force"], OsStr::new(".@")).await?;
            svn_command(
                &working_copy,
                &["commit", "-m", "initial"],
                OsStr::new(".@"),
            )
            .await?;

            fs::write(&file, "edited\r\nunchanged\r\n")?;
            fs::write(&sibling_file, "unrelated change\n")?;
            let statuses = read_statuses(&opened).await?;
            assert_eq!(statuses.summaries.len(), 2);
            let file_path = RelPath::new_test("a & b@.txt");
            assert_eq!(
                statuses
                    .summaries
                    .get(file_path.as_ref())
                    .context("file status")?
                    .worktree
                    .modified,
                1
            );
            assert_eq!(
                &*read_base(&opened, &file_path).await?,
                "original\r\nunchanged\r\n"
            );

            let message = "only this folder\n\nSVN <details> & text";
            svn_command(
                &opened,
                &["commit", "--username", "Alex & Sam", "-m", message],
                OsStr::new(".@"),
            )
            .await?;
            assert!(read_statuses(&opened).await?.summaries.is_empty());
            assert!(!read_statuses(&sibling).await?.summaries.is_empty());

            fs::write(&file, "inserted\r\nedited\r\nunchanged\r\n")?;
            let blame = blame(&opened, &file_path).await?;
            assert_eq!(&*blame.base_text, "edited\nunchanged\n");
            let [edited, unchanged] = blame.entries.as_slice() else {
                bail!("expected two blame entries");
            };
            assert_eq!(edited.range, 0..1);
            assert_eq!(edited.revision, 2);
            assert_eq!(edited.author.as_deref(), Some("Alex & Sam"));
            assert!(edited.author_time.is_some());
            assert_eq!(unchanged.range, 1..2);
            assert_eq!(unchanged.revision, 1);
            assert_eq!(
                revision_details(&opened, &file_path, edited.revision)
                    .await?
                    .as_deref(),
                Some(message)
            );

            svn_command(&opened, &["copy", "a & b@.txt@"], OsStr::new("copied.txt")).await?;
            let copy_path = RelPath::new_test("copied.txt");
            let copy_blame = super::blame(&opened, &copy_path).await?;
            assert_eq!(copy_blame.entries, blame.entries);
            assert_eq!(
                revision_details(&opened, &copy_path, edited.revision)
                    .await?
                    .as_deref(),
                Some(message)
            );
            Ok(())
        })
    }
}
