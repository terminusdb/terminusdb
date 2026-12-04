//! Indexer push architecture: Rust-side IndexerRegistry and per-commit tasks.
//!
//! Global round-robin scheduler with per-commit tokio tasks:
//! - `IndexerRegistry`: global registry with a pending queue and current branch
//! - Only one commit task runs at a time globally
//! - Branches are picked round-robin from the pending queue
//! - Each task processes exactly one commit, then returns control to the scheduler
//! - Indexer work routes through `DispatchMessage::Pipe` → worker pool
//!
//! FFI predicates registered for Prolog:
//! - `indexer_notify(+Path, +BranchName, +StoreClustering, +HasEmbeddings)`: notify that a commit happened
//! - `indexer_set_config(+VectorlinkUrl, +AuthHeader)`: set vectorlink URL/auth
//! - `indexer_progress(+Path, +BranchName, -Progress)`: query progress
//! - `indexer_abort_domain(+Domain)`: abort all tasks for a domain

use crate::index_handoff::{self, IndexTaskKind, TaskFileState};
use axum::body::Bytes;
use axum::http::{HeaderMap, Method};
use futures::future::BoxFuture;
use futures::{FutureExt, StreamExt};
use std::collections::{HashMap, HashSet, VecDeque};
use std::os::fd::IntoRawFd;
use std::sync::atomic::{AtomicU64, Ordering};
use std::sync::{Arc, Mutex as StdMutex};
use std::time::{Duration, Instant};
use swipl::prelude::*;
use tokio::io::AsyncReadExt;
use tokio::net::unix::pipe::Receiver as PipeReceiver;
use tokio::sync::mpsc;

// ───────────────────────── Engine transport ─────────────────────────

/// A byte stream that can be shared across threads.
pub type ByteStream =
    std::pin::Pin<Box<dyn futures::Stream<Item = Result<Bytes, String>> + Send + Sync + 'static>>;

/// Wrap any `Send` byte stream so it also satisfies `Sync`.
///
/// Streams are only ever polled sequentially, so the mutex never
/// contends — it exists purely to satisfy the `Sync` bound that
/// `reqwest::Body::wrap` and axum request bodies require.
pub fn boxed_sync_stream<S>(stream: S) -> ByteStream
where
    S: futures::Stream<Item = Result<Bytes, String>> + Send + 'static,
{
    struct SyncStream<S> {
        inner: StdMutex<S>,
    }
    impl<S: futures::Stream + Unpin> futures::Stream for SyncStream<S> {
        type Item = S::Item;
        fn poll_next(
            self: std::pin::Pin<&mut Self>,
            cx: &mut std::task::Context<'_>,
        ) -> std::task::Poll<Option<Self::Item>> {
            std::pin::Pin::new(&mut *self.get_mut().inner.lock().unwrap()).poll_next(cx)
        }
    }
    Box::pin(SyncStream {
        inner: StdMutex::new(Box::pin(stream)),
    })
}

/// A request to the vectorlink engine, transport-agnostic.
///
/// `path` carries the path + query string only (e.g.
/// "/push?domain=a%2Fb&branch=main&target_commit=c&stream=true") — the
/// transport decides how it is delivered (remote HTTP vs in-process).
pub struct EngineRequest {
    pub method: Method,
    pub path: String,
    /// Request body as a byte stream (used by /push for NDJSON).
    pub body: Option<ByteStream>,
    /// Content-Type header value when a body is present.
    pub content_type: Option<String>,
    /// Per-request timeout. Applied by the HTTP transport; the embedded
    /// transport executes in-process where socket timeouts do not apply.
    pub timeout: Option<Duration>,
}

/// A response from the vectorlink engine.
pub struct EngineResponse {
    pub status: u16,
    pub headers: HeaderMap,
    pub body: ByteStream,
}

/// Transport to the vectorlink engine.
///
/// Two implementations exist:
/// - `HttpTransport` (this module) — talks to a remote vectorlink server
///   over reqwest, installed via `indexer_set_config`.
/// - An in-process implementation installed by the `terminusdb-vectorlink`
///   shim crate via `set_engine_transport` when the embedded backend is
///   active (`TERMINUSDB_INDEXER_BACKEND=vectorlink`). It routes the same
///   requests through vectorlink's own axum router without a socket.
pub trait EngineTransport: Send + Sync + 'static {
    fn execute<'a>(&'a self, req: EngineRequest) -> BoxFuture<'a, Result<EngineResponse, String>>;

    /// True when the engine behind this transport cannot accept index
    /// writes locally — the vectorlink data dir is write-locked by
    /// another process, so this instance answers reads only. Only the
    /// embedded vectorlink transport can report this; remote transports
    /// are read/write by definition.
    fn is_read_only(&self) -> bool {
        false
    }

    /// Directory shared with other TerminusDB instances for index-task
    /// handoff files (`<data_dir>/index_tasks`). `Some` only for engines
    /// on this filesystem — the embedded vectorlink transport. A remote
    /// engine shares no directory and returns `None`.
    fn index_task_dir(&self) -> Option<std::path::PathBuf> {
        None
    }

    /// Downcast support for tests and diagnostics.
    fn as_any(&self) -> &dyn std::any::Any;
}

/// HTTP transport to a remote vectorlink server.
struct HttpTransport {
    client: reqwest::Client,
    /// Scheme + authority, no trailing slash (e.g. "http://127.0.0.1:7372").
    base_url: String,
    auth_header: String,
}

impl EngineTransport for HttpTransport {
    fn execute<'a>(&'a self, req: EngineRequest) -> BoxFuture<'a, Result<EngineResponse, String>> {
        Box::pin(async move {
            use http_body::Frame;
            use http_body_util::StreamBody;

            let method = req.method.clone();
            let url = format!("{}{}", self.base_url, req.path);
            let mut builder = self
                .client
                .request(req.method, &url)
                .header("Authorization", &self.auth_header);
            if let Some(ct) = req.content_type {
                builder = builder.header("Content-Type", ct);
            }
            if let Some(timeout) = req.timeout {
                builder = builder.timeout(timeout);
            }
            if let Some(body) = req.body {
                let stream = StreamBody::new(body.map(|r| {
                    r.map(Frame::data)
                        .map_err(|e| std::io::Error::new(std::io::ErrorKind::Other, e))
                }));
                builder = builder.body(reqwest::Body::wrap(stream));
            }
            let resp = builder
                .send()
                .await
                .map_err(|e| format!("{} {} failed: {}", method, url, e))?;
            Ok(EngineResponse {
                status: resp.status().as_u16(),
                headers: resp.headers().clone(),
                body: boxed_sync_stream(resp.bytes_stream().map(|r| r.map_err(|e| e.to_string()))),
            })
        })
    }

    fn as_any(&self) -> &dyn std::any::Any {
        self
    }
}

/// Collect a response body stream into a single buffer.
async fn collect_body(mut stream: ByteStream) -> Result<Vec<u8>, String> {
    let mut out = Vec::new();
    while let Some(chunk) = stream.next().await {
        out.extend_from_slice(&chunk?);
    }
    Ok(out)
}

// ───────────────────────── Data structures ─────────────────────────

/// A branch identified by its resource path and branch name.
#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub struct BranchKey {
    pub path: String,
    pub branch: String,
}

impl BranchKey {
    /// Extract the domain (first two segments: org/db) from the full
    /// branch path (e.g. "admin/db/local/branch/main" → "admin/db").
    /// vectorlink expects the domain as org/db, not the full branch path.
    fn domain(&self) -> &str {
        let parts: Vec<&str> = self.path.splitn(3, '/').collect();
        if parts.len() >= 2 {
            // Re-borrow from the original string to avoid allocation
            let second_slash = parts[0].len() + 1 + parts[1].len();
            &self.path[..second_slash]
        } else {
            &self.path
        }
    }
}

/// Result of processing a single commit.
#[derive(Clone, Debug)]
enum TaskResult {
    /// There is a next commit to process.
    NextCommit(String),
    /// We're at HEAD — no more commits.
    AtHead,
    /// An error occurred.
    Error(String),
    /// vectorlink returned 503 (compaction in progress). Retry the same commit.
    Retry,
}

/// Progress tracking for a branch task.
pub struct BranchProgress {
    completed: AtomicU64,
    total: AtomicU64,
    status: StdMutex<IndexStatus>,
    /// The commit ID currently being processed (None when idle).
    current_commit: StdMutex<Option<String>>,
    /// Documents indexed by vectorlink so far in the current commit
    /// (from vectorlink response stream progress updates).
    processed_documents: AtomicU64,
    /// Total documents to process in the current commit.
    total_documents: AtomicU64,
    /// NDJSON lines sent over the pipe to vectorlink so far.
    /// This is a throughput metric — it reflects how many documents
    /// have been streamed, not how many have been embedded.
    documents_sent: AtomicU64,
    /// Timestamp of the last document processed (for dead man's switch).
    last_progress_at: StdMutex<Option<Instant>>,
    /// When the current 503-retry cycle started (for max retry duration).
    retry_started_at: StdMutex<Option<Instant>>,
    /// Cached flag: true means this domain has no embedding types in its
    /// schema. Set by run_commit_task after reading X-Has-Embedding-Types
    /// header from Prolog. When true, future notify() calls with
    /// has_embeddings=false return immediately without spawning tasks.
    no_embedding: std::sync::atomic::AtomicBool,
}

impl BranchProgress {
    fn new() -> Arc<Self> {
        Arc::new(Self {
            completed: AtomicU64::new(0),
            total: AtomicU64::new(0),
            status: StdMutex::new(IndexStatus::Indexing),
            current_commit: StdMutex::new(None),
            processed_documents: AtomicU64::new(0),
            total_documents: AtomicU64::new(0),
            documents_sent: AtomicU64::new(0),
            last_progress_at: StdMutex::new(None),
            retry_started_at: StdMutex::new(None),
            no_embedding: std::sync::atomic::AtomicBool::new(false),
        })
    }

    fn set_total(&self, n: u64) {
        self.total.store(n, Ordering::SeqCst);
    }

    #[allow(dead_code)]
    fn reset_to_indexing(&self) {
        let mut s = self.status.lock().unwrap();
        *s = IndexStatus::Indexing;
        self.completed.store(0, Ordering::SeqCst);
    }

    /// Set status to Indexing without resetting completed counter.
    /// Used when re-enqueueing for the next commit in a chain.
    fn set_status_indexing(&self) {
        let mut s = self.status.lock().unwrap();
        *s = IndexStatus::Indexing;
    }

    fn increment_completed(&self) {
        self.completed.fetch_add(1, Ordering::SeqCst);
    }

    fn set_error(&self, msg: String) {
        let mut s = self.status.lock().unwrap();
        *s = IndexStatus::Error(msg);
    }

    fn set_completed(&self) {
        let mut s = self.status.lock().unwrap();
        *s = IndexStatus::Completed;
    }

    fn set_current_commit(&self, commit: String) {
        *self.current_commit.lock().unwrap() = Some(commit);
        // Reset progress timestamp when a new commit starts.
        *self.last_progress_at.lock().unwrap() = Some(Instant::now());
    }

    /// Set the pending commit ID without starting the dead man's switch timer.
    /// Used before the dispatch is sent to the worker, so the status API
    /// can report which commit is upcoming. The timer starts when
    /// set_current_commit is called after CGI headers are read.
    fn set_pending_commit(&self, commit: String) {
        *self.current_commit.lock().unwrap() = Some(commit);
    }

    fn clear_current_commit(&self) {
        *self.current_commit.lock().unwrap() = None;
        *self.last_progress_at.lock().unwrap() = None;
    }

    /// Mark the start of a 503-retry cycle for max-duration tracking.
    fn start_retry_timer(&self) {
        *self.retry_started_at.lock().unwrap() = Some(Instant::now());
    }

    /// Clear the retry timer (called when the push succeeds).
    fn clear_retry_timer(&self) {
        *self.retry_started_at.lock().unwrap() = None;
    }

    /// Returns how long the current retry cycle has been going, or None.
    fn retry_duration(&self) -> Option<Duration> {
        self.retry_started_at.lock().unwrap().map(|t| t.elapsed())
    }

    /// Update the progress timestamp to now. Called when a document is processed.
    fn touch_progress(&self) {
        *self.last_progress_at.lock().unwrap() = Some(Instant::now());
    }

    /// Returns the elapsed time since the last progress update, or None if
    /// no progress has been recorded (e.g. task is idle).
    fn progress_age(&self) -> Option<Duration> {
        self.last_progress_at.lock().unwrap().map(|t| t.elapsed())
    }

    fn set_total_documents(&self, n: u64) {
        self.total_documents.store(n, Ordering::SeqCst);
    }

    /// Set the processed documents counter to an absolute value.
    /// Used to sync with vectorlink's real indexing progress from its
    /// response stream (indexed count), which reflects actual embedding
    /// completion rather than just NDJSON lines sent over the pipe.
    fn set_processed_documents(&self, n: u64) {
        self.processed_documents.store(n, Ordering::SeqCst);
        self.touch_progress();
    }

    fn increment_documents_sent(&self, n: u64) {
        self.documents_sent.fetch_add(n, Ordering::SeqCst);
    }

    fn reset_document_counters(&self) {
        self.processed_documents.store(0, Ordering::SeqCst);
        self.total_documents.store(0, Ordering::SeqCst);
        self.documents_sent.store(0, Ordering::SeqCst);
        *self.last_progress_at.lock().unwrap() = Some(Instant::now());
    }

    /// Set the no_embedding cache flag. Called by run_commit_task after
    /// reading X-Has-Embedding-Types from CGI headers.
    fn set_no_embedding(&self, value: bool) {
        self.no_embedding.store(value, Ordering::SeqCst);
    }

    /// Get the no_embedding cache flag.
    #[allow(dead_code)]
    fn is_no_embedding(&self) -> bool {
        self.no_embedding.load(Ordering::SeqCst)
    }

    fn snapshot(&self) -> (u64, u64, IndexStatus, Option<String>, u64, u64, u64) {
        let completed = self.completed.load(Ordering::SeqCst);
        let total = self.total.load(Ordering::SeqCst);
        let status = self.status.lock().unwrap().clone();
        let current_commit = self.current_commit.lock().unwrap().clone();
        let processed_docs = self.processed_documents.load(Ordering::SeqCst);
        let total_docs = self.total_documents.load(Ordering::SeqCst);
        let docs_sent = self.documents_sent.load(Ordering::SeqCst);
        (
            completed,
            total,
            status,
            current_commit,
            processed_docs,
            total_docs,
            docs_sent,
        )
    }
}

/// Status of an indexing task.
#[derive(Clone, Debug)]
pub enum IndexStatus {
    Indexing,
    Completed,
    Error(String),
}

/// A running branch task.
struct BranchTask {
    progress: Arc<BranchProgress>,
    notify_count: AtomicU64,
    /// The next commit to process (set by on_task_complete from X-Next-Commit header).
    next_commit: StdMutex<Option<String>>,
    /// Cancellation token — when set, the task should exit.
    cancel: tokio_util::sync::CancellationToken,
    /// Whether to request clustering embeddings from vectorlink on push.
    /// Read from the schema @context @metadata.terminusdb.options at notify time.
    store_clustering: std::sync::atomic::AtomicBool,
    /// When true, the next on_task_complete(NextCommit) should ignore
    /// the X-Next-Commit header and set next_commit = None instead,
    /// forcing a fresh /last-indexed query. Set by notify() when a
    /// re-index is requested while indexing is ongoing.
    reset_chain: std::sync::atomic::AtomicBool,
}

/// The global indexer registry.
/// Dead man's switch decision: is a task stalled past the deadline?
/// Pure so the rule is unit-testable — the abort itself stays in
/// check_dead_mans_switch.
///
/// A task is stalled only when it is mid-push (`has_current_commit`,
/// armed by set_current_commit), it has not finished its expected
/// documents (a task waiting for the terminal line is not stuck), and
/// the engine has reported no batch progress or heartbeat within the
/// deadline. `progress_age` is None between a pending commit and the
/// push start — that is not a stall.
fn dead_man_violation(
    has_current_commit: bool,
    processed_docs: u64,
    total_docs: u64,
    progress_age: Option<Duration>,
    deadline: Duration,
) -> bool {
    has_current_commit
        && !(total_docs > 0 && processed_docs >= total_docs)
        && matches!(progress_age, Some(age) if age > deadline)
}

pub struct IndexerRegistry {
    tasks: StdMutex<HashMap<BranchKey, Arc<BranchTask>>>,
    pending_queue: StdMutex<VecDeque<BranchKey>>,
    current_branch: StdMutex<Option<BranchKey>>,
    /// How indexer traffic reaches the vectorlink engine. Set either by
    /// `indexer_set_config` (remote HTTP) or `set_engine_transport`
    /// (embedded, installed by the terminusdb-vectorlink shim crate).
    transport: StdMutex<Option<Arc<dyn EngineTransport>>>,
    /// Cache of domains known to have no embedding types in their schema.
    /// Keyed by the path portion of BranchKey (e.g. "admin/db/local/branch/main").
    /// When a domain is in this set, notify() with has_embeddings=false
    /// returns immediately without creating a task. Cleared when
    /// notify() is called with has_embeddings=true (e.g. from post_commit_hook
    /// which has already verified embedding metadata exists).
    no_embedding_cache: StdMutex<HashSet<String>>,
    /// Notifies received while no engine transport is installed (embedded
    /// engine still initializing, or indexer_set_config pending). A notify
    /// is one-shot intent: dropping it here means the commit it carried is
    /// never indexed, so entries are parked and replayed by set_transport
    /// the moment an engine lands. Keyed by branch so repeated notifies
    /// merge instead of queueing unboundedly.
    pending_notifies: StdMutex<HashMap<BranchKey, PendingNotify>>,
}

/// A notify that arrived before the engine transport existed. Replayed
/// verbatim through notify() on transport install so handoff, cache and
/// scheduling semantics stay identical to a live notify.
#[derive(Default)]
struct PendingNotify {
    notify_count: u64,
    store_clustering: bool,
    has_embeddings: bool,
}

impl IndexerRegistry {
    fn new() -> Self {
        Self {
            tasks: StdMutex::new(HashMap::new()),
            pending_queue: StdMutex::new(VecDeque::new()),
            current_branch: StdMutex::new(None),
            transport: StdMutex::new(None),
            no_embedding_cache: StdMutex::new(HashSet::new()),
            pending_notifies: StdMutex::new(HashMap::new()),
        }
    }

    /// Configure the remote HTTP vectorlink backend (called from the
    /// `indexer_set_config` FFI predicate).
    fn set_config(&self, url: String, auth: String) {
        if url.trim().is_empty() {
            // An empty URL means "not configured": drop the transport so
            // get_transport() reports the error at use time, and cancel
            // any queued work — pending tasks would otherwise keep
            // firing against an endpoint that is gone (e.g. a stopped
            // test stub).
            *self.transport.lock().unwrap() = None;
            for (_, task) in self.tasks.lock().unwrap().drain() {
                task.cancel.cancel();
            }
            self.pending_queue.lock().unwrap().clear();
            self.pending_notifies.lock().unwrap().clear();
            *self.current_branch.lock().unwrap() = None;
            return;
        }
        let client = reqwest::Client::builder()
            .timeout(std::time::Duration::from_secs(300))
            .build()
            .expect("failed to build reqwest client");
        self.install_transport(Arc::new(HttpTransport {
            client,
            base_url: url.trim_end_matches('/').to_string(),
            auth_header: auth,
        }));
    }

    /// Install an engine transport directly. Used by the embedded
    /// vectorlink backend (see the terminusdb-vectorlink crate).
    fn set_transport(&self, transport: Arc<dyn EngineTransport>) {
        self.install_transport(transport);
    }

    /// Install the transport and replay every notify parked while no
    /// engine existed. Each parked entry re-enters notify() so cache,
    /// handoff and scheduling semantics match a live notify; the merged
    /// repeat count is restored onto the spawned task afterwards.
    fn install_transport(&self, transport: Arc<dyn EngineTransport>) {
        *self.transport.lock().unwrap() = Some(transport);
        let parked: Vec<(BranchKey, PendingNotify)> =
            self.pending_notifies.lock().unwrap().drain().collect();
        for (key, pending) in parked {
            crate::log::log_info(format!(
                "[indexer] engine installed — replaying parked notify for {}",
                key.path
            ));
            if self
                .notify(
                    key.path.clone(),
                    key.branch.clone(),
                    pending.store_clustering,
                    pending.has_embeddings,
                )
                .is_ok()
                && pending.notify_count > 1
            {
                if let Some(task) = self.tasks.lock().unwrap().get(&key) {
                    task.notify_count
                        .fetch_add(pending.notify_count - 1, Ordering::SeqCst);
                }
            }
        }
    }

    fn get_transport(&self) -> Result<Arc<dyn EngineTransport>, String> {
        self.transport
            .lock()
            .unwrap()
            .clone()
            .ok_or_else(|| "engine transport not configured".to_string())
    }

    /// Notify that a commit happened on a branch. If a task already exists,
    /// increment its notify_count. If not, create a new task and enqueue it.
    ///
    /// When has_embeddings=false and the domain is in the no_embedding_cache,
    /// returns Ok(()) immediately without creating a task — making nudges
    /// for domains without embedding metadata nearly cost-free.
    /// When has_embeddings=true, clears the no_embedding cache for this domain
    /// (embeddings were just added to the schema).
    fn notify(
        &self,
        path: String,
        branch: String,
        store_clustering: bool,
        has_embeddings: bool,
    ) -> Result<(), String> {
        let key = BranchKey {
            path: path.clone(),
            branch,
        };

        // No engine transport installed — the embedded engine may still be
        // initializing, so park the notify instead of dropping it: a notify
        // is one-shot intent and a dropped one is indexing work that is
        // silently never done. install_transport replays these the moment
        // an engine lands.
        if self.transport.lock().unwrap().is_none() {
            let mut pendings = self.pending_notifies.lock().unwrap();
            let pending = pendings.entry(key.clone()).or_default();
            pending.notify_count += 1;
            if has_embeddings {
                pending.has_embeddings = true;
                pending.store_clustering = store_clustering;
            }
            crate::log::log_debug(format!(
                "[indexer] notify for {} parked — engine transport not installed yet",
                key.path
            ));
            return Ok(());
        }

        // Fast path: if the caller doesn't know whether embeddings exist
        // (has_embeddings=false, e.g. from maybe_nudge_push), check the cache.
        if !has_embeddings {
            let cache = self.no_embedding_cache.lock().unwrap();
            if cache.contains(&path) {
                return Ok(());
            }
            drop(cache);
        } else {
            // Embeddings confirmed by caller (e.g. post_commit_hook which
            // checked validation_is_index_enabled). Clear the cache so
            // future nudges from maybe_nudge_push will proceed.
            let mut cache = self.no_embedding_cache.lock().unwrap();
            cache.remove(&path);
            drop(cache);
        }

        // Read-only engine: this instance cannot write to the shared data
        // dir — hand the request to the lock holder via the task queue.
        if self.handoff_if_read_only(
            &key.path,
            &key.branch,
            store_clustering,
            IndexTaskKind::Index,
            "auto:notify",
        )? {
            return Ok(());
        }

        let mut tasks = self.tasks.lock().unwrap();

        if let Some(task) = tasks.get(&key) {
            // Task exists — increment notify_count.
            task.notify_count.fetch_add(1, Ordering::SeqCst);
            // Only update store_clustering when has_embeddings=true (schema
            // commit confirmed store_indices). For document-only commits
            // (has_embeddings=false), keep the existing value — the CGI
            // header X-Store-Clustering from the worker will update it.
            if has_embeddings {
                task.store_clustering
                    .store(store_clustering, Ordering::SeqCst);
                // Clear the no_embedding flag on the existing task (schema
                // was updated to add store_indices).
                task.progress.set_no_embedding(false);
            }
            // A task at rest — Completed or dead from an earlier Error —
            // is re-enqueued for scheduling so the new commits get
            // processed. Without the Error arm a failed task would stay
            // dead no matter how many notifies arrive.
            let at_rest = matches!(
                *task.progress.status.lock().unwrap(),
                IndexStatus::Completed | IndexStatus::Error(_)
            );
            if at_rest {
                task.progress.set_status_indexing();
                *task.next_commit.lock().unwrap() = None;
                drop(tasks);
                self.enqueue_for_scheduling(&key);
            } else {
                // Task is still Indexing — set reset_chain so the next
                // on_task_complete(NextCommit) will ignore the stale
                // X-Next-Commit header and query /last-indexed fresh.
                task.reset_chain.store(true, Ordering::SeqCst);
            }
            return Ok(());
        }

        // No task — create one.
        let progress = BranchProgress::new();
        progress.set_total(1);
        let cancel = tokio_util::sync::CancellationToken::new();
        let task = Arc::new(BranchTask {
            progress: progress.clone(),
            notify_count: AtomicU64::new(1),
            next_commit: StdMutex::new(None),
            cancel: cancel.clone(),
            store_clustering: std::sync::atomic::AtomicBool::new(store_clustering),
            reset_chain: std::sync::atomic::AtomicBool::new(false),
        });
        tasks.insert(key.clone(), task);
        drop(tasks);

        // Enqueue for scheduling.
        self.enqueue_for_scheduling(&key);

        Ok(())
    }

    /// Re-index a branch from scratch. Aborts any running task for this
    /// branch, calls DELETE /domain on vectorlink to wipe all document data
    /// and tags (so /last-indexed returns null), then creates a fresh task
    /// that will start from the oldest commit.
    fn reindex(&self, path: String, branch: String, store_clustering: bool) -> Result<(), String> {
        // Read-only engine: hand the rebuild to the lock holder via the
        // task queue instead of issuing doomed writes against the
        // shared data dir.
        if self.handoff_if_read_only(
            &path,
            &branch,
            store_clustering,
            IndexTaskKind::Reindex,
            "api:index",
        )? {
            return Ok(());
        }

        let key = BranchKey {
            path: path.clone(),
            branch: branch.clone(),
        };

        // 0. Clear no_embedding cache — reindex implies embeddings exist.
        self.no_embedding_cache.lock().unwrap().remove(&path);

        // 1. Cancel and remove any existing task for this branch.
        {
            let mut tasks = self.tasks.lock().unwrap();
            if let Some(task) = tasks.remove(&key) {
                task.cancel.cancel();
            }
        }
        {
            let mut queue = self.pending_queue.lock().unwrap();
            queue.retain(|k| k != &key);
        }
        // Clear current_branch if it matches.
        {
            let mut current = self.current_branch.lock().unwrap();
            if current.as_ref() == Some(&key) {
                *current = None;
            }
        }

        // 2. Call DELETE /domain on vectorlink (async), then create
        //    a fresh task and enqueue it after the delete completes.
        let transport = self.get_transport()?;
        let domain = key.domain().to_string();
        let branch_clone = branch.clone();
        let path_clone = path.clone();

        match crate::dispatch::tokio_handle() {
            Some(h) => {
                let registry = match INDEXER_REGISTRY.get() {
                    Some(r) => r.clone(),
                    None => return Err("registry not initialized".to_string()),
                };
                h.spawn(async move {
                    // Delete the entire domain on vectorlink. This removes all
                    // document data, tags, and in-memory state — not just the
                    // branch tags. Using /domain (not /branch-index) ensures
                    // old documents are wiped, so re-indexed pushes insert
                    // fresh data instead of silently upserting existing docs.
                    let delete_path = format!("/domain?domain={}", urlencoding::encode(&domain),);
                    crate::log::log_info(format!(
                        "[indexer] reindex: DELETE {} for {} {}",
                        delete_path, path_clone, branch_clone
                    ));
                    let resp = transport
                        .execute(EngineRequest {
                            method: Method::DELETE,
                            path: delete_path,
                            body: None,
                            content_type: None,
                            timeout: Some(Duration::from_secs(30)),
                        })
                        .await;
                    match resp {
                        Ok(r) if (200..300).contains(&r.status) => {
                            crate::log::log_info(format!(
                                "[indexer] reindex: domain deleted for {} {}",
                                path_clone, branch_clone
                            ));
                        }
                        Ok(r) => {
                            crate::log::log_error(format!(
                                "[indexer] reindex: DELETE domain returned {}: {}",
                                r.status, path_clone
                            ));
                        }
                        Err(e) => {
                            crate::log::log_error(format!(
                                "[indexer] reindex: DELETE domain failed: {} ({})",
                                e, path_clone
                            ));
                        }
                    }

                    // 3. Create a fresh task and enqueue it.
                    //    next_commit = None → run_commit_task will query
                    //    /last-indexed, which now returns null → starts from
                    //    the oldest commit.
                    let key = BranchKey {
                        path: path_clone.clone(),
                        branch: branch_clone.clone(),
                    };
                    let progress = BranchProgress::new();
                    progress.set_total(1);
                    progress.set_status_indexing();
                    let task = Arc::new(BranchTask {
                        progress: progress,
                        notify_count: AtomicU64::new(1),
                        next_commit: StdMutex::new(None),
                        cancel: tokio_util::sync::CancellationToken::new(),
                        store_clustering: std::sync::atomic::AtomicBool::new(store_clustering),
                        reset_chain: std::sync::atomic::AtomicBool::new(false),
                    });
                    registry.tasks.lock().unwrap().insert(key.clone(), task);
                    registry.enqueue_for_scheduling(&key);
                    registry.try_spawn_next();
                });
            }
            None => return Err("tokio runtime not available".to_string()),
        }

        Ok(())
    }

    /// If the installed engine is read-only, write an index-task file
    /// into the shared handoff directory for the lock holder to execute
    /// and return `Ok(true)`. Returns `Ok(false)` when the engine is
    /// writable (the caller proceeds with local indexing) or no
    /// transport is installed. An engine that is read-only but exposes
    /// no task dir is a configuration bug — logged loudly; the caller
    /// then falls through to the local path which fails on its own
    /// terms. A failed write returns `Err` — the requester must see the
    /// failure, not a silent drop.
    fn handoff_if_read_only(
        &self,
        path: &str,
        branch: &str,
        store_clustering: bool,
        kind: IndexTaskKind,
        requester: &str,
    ) -> Result<bool, String> {
        let transport = match self.transport.lock().unwrap().clone() {
            Some(t) => t,
            None => return Ok(false),
        };
        if !transport.is_read_only() {
            return Ok(false);
        }
        let Some(dir) = transport.index_task_dir() else {
            crate::log::log_error(format!(
                "[indexer] engine is read-only but exposes no index task dir — \
                 index request for {} {} has nowhere to go",
                path, branch
            ));
            return Ok(false);
        };
        let task = index_handoff::IndexTask::new(path, branch, store_clustering, kind, requester);
        match index_handoff::enqueue(&dir, &task) {
            Ok(index_handoff::EnqueueOutcome::Enqueued) => crate::log::log_info(format!(
                "[indexer] read-only: handed off {} task for {} {}",
                kind.as_str(),
                path,
                branch
            )),
            Ok(index_handoff::EnqueueOutcome::Pending) => crate::log::log_info(format!(
                "[indexer] read-only: {} task for {} {} already queued",
                kind.as_str(),
                path,
                branch
            )),
            Ok(index_handoff::EnqueueOutcome::Underway) => crate::log::log_info(format!(
                "[indexer] read-only: {} task for {} {} already underway",
                kind.as_str(),
                path,
                branch
            )),
            Err(e) => {
                return Err(format!(
                    "read-only: failed to write {} handoff task for {} {}: {}",
                    kind.as_str(),
                    path,
                    branch,
                    e
                ))
            }
        }
        Ok(true)
    }

    /// Add a branch to the pending queue if not already queued.
    fn enqueue_for_scheduling(&self, key: &BranchKey) {
        let mut queue = self.pending_queue.lock().unwrap();
        if !queue.iter().any(|k| k == key) {
            queue.push_back(key.clone());
        }
        drop(queue);
        self.try_spawn_next();
    }

    /// Try to spawn the next task from the queue.
    /// Only spawns if no task is currently running and the queue is not empty.
    fn try_spawn_next(&self) {
        // Check if a task is already running.
        {
            let current = self.current_branch.lock().unwrap();
            if let Some(ref c) = *current {
                crate::log::log_info(format!(
                    "[indexer] try_spawn_next: skipping, current_branch is {} {}",
                    c.path, c.branch
                ));
                return;
            }
        }

        // Pop the next branch from the queue (round-robin).
        let key = {
            let mut queue = self.pending_queue.lock().unwrap();
            queue.pop_front()
        };

        let key = match key {
            Some(k) => {
                crate::log::log_info(format!(
                    "[indexer] try_spawn_next: spawning task for {} {}",
                    k.path, k.branch
                ));
                k
            }
            None => return,
        };

        // Set as current branch.
        *self.current_branch.lock().unwrap() = Some(key.clone());

        // Get the task data.
        let (progress, cancel, next_commit, store_clustering, task) = {
            let tasks = self.tasks.lock().unwrap();
            match tasks.get(&key) {
                Some(task) => {
                    let nc = task.next_commit.lock().unwrap().clone();
                    // Clear next_commit after reading so progress() doesn't
                    // report a stale scheduling value while the task runs.
                    // on_task_complete will set it from X-Next-Commit header.
                    *task.next_commit.lock().unwrap() = None;
                    let sc = task.store_clustering.load(Ordering::SeqCst);
                    (
                        task.progress.clone(),
                        task.cancel.clone(),
                        nc,
                        sc,
                        task.clone(),
                    )
                }
                None => {
                    // Rescheduling can encounter more removed tasks and needs this lock again.
                    drop(tasks);
                    *self.current_branch.lock().unwrap() = None;
                    self.try_spawn_next();
                    return;
                }
            }
        };

        progress.set_status_indexing();

        // Set pending commit for the status API, but do NOT start the
        // dead man's switch timer yet. The timer starts only after CGI
        // headers are read (set_current_commit at line ~769), which is
        // when the push actually begins. This prevents false positives
        // when the worker is busy with other requests and the dispatch
        // sits in the queue for a long time.
        if let Some(ref c) = next_commit {
            progress.set_pending_commit(c.clone());
        }

        let transport = match self.get_transport() {
            Ok(t) => t,
            Err(e) => {
                crate::log::log_error(format!("[indexer] engine transport not set: {}", e));
                progress.set_error(e);
                *self.current_branch.lock().unwrap() = None;
                self.remove_task(&key);
                self.try_spawn_next();
                return;
            }
        };

        let registry = match INDEXER_REGISTRY.get() {
            Some(r) => r.clone(),
            None => {
                crate::log::log_error("[indexer] registry not initialized".to_string());
                progress.set_error("registry not initialized".to_string());
                *self.current_branch.lock().unwrap() = None;
                self.remove_task(&key);
                self.try_spawn_next();
                return;
            }
        };

        match crate::dispatch::tokio_handle() {
            Some(h) => {
                let registry_clone = registry.clone();
                let key_clone = key.clone();
                h.spawn(async move {
                    let result = std::panic::AssertUnwindSafe(run_commit_task(
                        key_clone.clone(),
                        transport,
                        progress.clone(),
                        cancel,
                        next_commit,
                        store_clustering,
                    ))
                    .catch_unwind()
                    .await
                    .unwrap_or_else(|e| {
                        let msg = if let Some(s) = e.downcast_ref::<&str>() {
                            s.to_string()
                        } else if let Some(s) = e.downcast_ref::<String>() {
                            s.clone()
                        } else {
                            "panic in run_commit_task".to_string()
                        };
                        crate::log::log_error(format!(
                            "[indexer] panic in run_commit_task for {} {}: {}",
                            key_clone.path, key_clone.branch, msg
                        ));
                        progress.set_error(msg.clone());
                        TaskResult::Error(msg)
                    });
                    registry_clone.on_task_complete(&key_clone, result, &task);
                });
            }
            None => {
                crate::log::log_error("[indexer] tokio runtime not available".to_string());
                progress.set_error("tokio runtime not available".to_string());
                *self.current_branch.lock().unwrap() = None;
                self.remove_task(&key);
                self.try_spawn_next();
            }
        }
    }

    /// Called when a commit task completes. `task` is the BranchTask this
    /// run was spawned with — a task evicted by the dead man's switch (or
    /// abort_domain) can still complete afterwards, and by then its key may
    /// have been re-registered by a new notify. Only the currently registered
    /// task may mutate the registry or free the scheduler slot; a stale
    /// completion would otherwise cancel or corrupt its replacement.
    fn on_task_complete(&self, key: &BranchKey, result: TaskResult, task: &Arc<BranchTask>) {
        let (registered_is_this_task, replacement_registered) = {
            let tasks = self.tasks.lock().unwrap();
            match tasks.get(key) {
                Some(t) if Arc::ptr_eq(t, task) => (true, false),
                Some(_) => (false, true),
                None => (false, false),
            }
        };
        if !registered_is_this_task {
            crate::log::log_info(format!(
                "[indexer] ignoring stale task completion for {} {}",
                key.path, key.branch
            ));
            // No replacement for this key: the slot may still name it —
            // free it so queued branches can run.
            if !replacement_registered {
                {
                    let mut current = self.current_branch.lock().unwrap();
                    if current.as_ref() == Some(key) {
                        *current = None;
                    }
                }
                self.try_spawn_next();
            }
            return;
        }

        // Clear current branch.
        *self.current_branch.lock().unwrap() = None;

        match result {
            TaskResult::NextCommit(next) => {
                crate::log::log_info(format!(
                    "[indexer] task for {} {} completed, next commit: {}",
                    key.path, key.branch, next
                ));
                let tasks = self.tasks.lock().unwrap();
                if let Some(task) = tasks.get(key) {
                    task.progress.clear_retry_timer();
                    // If reset_chain was requested (re-index while indexing),
                    // ignore the X-Next-Commit header and force a fresh
                    // /last-indexed query by setting next_commit = None.
                    let should_reset = task.reset_chain.swap(false, Ordering::SeqCst);
                    if should_reset {
                        *task.next_commit.lock().unwrap() = None;
                        task.progress.increment_completed();
                        drop(tasks);
                        self.enqueue_for_scheduling(key);
                        self.try_spawn_next();
                    } else {
                        *task.next_commit.lock().unwrap() = Some(next);
                        task.progress.increment_completed();
                        drop(tasks);
                        self.enqueue_for_scheduling(key);
                        self.try_spawn_next();
                    }
                } else {
                    drop(tasks);
                    self.try_spawn_next();
                }
            }
            TaskResult::AtHead => {
                crate::log::log_info(format!(
                    "[indexer] task for {} {} at HEAD, indexing complete",
                    key.path, key.branch
                ));
                let tasks = self.tasks.lock().unwrap();
                if let Some(task) = tasks.get(key) {
                    task.progress.clear_retry_timer();
                    task.progress.increment_completed();
                    let completed = task.progress.completed.load(Ordering::SeqCst);
                    task.progress.total.store(completed, Ordering::SeqCst);
                    // Drain ALL pending notifies at once. Without this,
                    // a high notify_count (e.g. 3413 from document inserts)
                    // causes an infinite loop: each AtHead only decrements
                    // by 1, re-enqueuing every time. swap(1) drains to
                    // baseline in one shot.
                    let prev = task.notify_count.swap(1, Ordering::SeqCst);
                    if prev > 1 {
                        // New commits may have arrived — re-enqueue once
                        // to check. If HEAD hasn't changed, the next AtHead
                        // will see prev==1 and mark completed.
                        *task.next_commit.lock().unwrap() = None;
                        drop(tasks);
                        self.enqueue_for_scheduling(key);
                        return;
                    } else {
                        // No new commits — mark completed but keep the
                        // task in the registry so the status API can
                        // report 'completed'. It will be re-enqueued
                        // when a new commit arrives via indexer_notify.
                        task.progress.set_completed();
                        *task.next_commit.lock().unwrap() = None;
                        drop(tasks);
                    }
                } else {
                    drop(tasks);
                }
                self.try_spawn_next();
            }
            TaskResult::Error(msg) => {
                crate::log::log_error(format!(
                    "[indexer] task error for {} {}: {}",
                    key.path, key.branch, msg
                ));
                let tasks = self.tasks.lock().unwrap();
                if let Some(task) = tasks.get(key) {
                    task.progress.set_error(msg);
                }
                drop(tasks);
                self.remove_task(key);
                self.try_spawn_next();
            }
            TaskResult::Retry => {
                // Maximum total retry duration before giving up (5 minutes).
                const MAX_RETRY_DURATION: Duration = Duration::from_secs(300);

                let tasks = self.tasks.lock().unwrap();
                if let Some(task) = tasks.get(key) {
                    // Check if we've exceeded the max retry duration.
                    if let Some(elapsed) = task.progress.retry_duration() {
                        if elapsed >= MAX_RETRY_DURATION {
                            drop(tasks);
                            let msg = format!(
                                "indexing task for {} {} failed: vectorlink returned 503 \
                                 (compaction in progress) for {}s — exceeded max retry duration of {}s",
                                key.path, key.branch,
                                elapsed.as_secs(), MAX_RETRY_DURATION.as_secs()
                            );
                            crate::log::log_error(format!("[indexer] {}", msg));
                            let tasks = self.tasks.lock().unwrap();
                            if let Some(task) = tasks.get(key) {
                                task.progress.set_error(msg);
                                task.progress.clear_retry_timer();
                            }
                            drop(tasks);
                            self.remove_task(key);
                            self.try_spawn_next();
                            return;
                        }
                    } else {
                        // First 503 in this cycle — start the retry timer.
                        task.progress.start_retry_timer();
                    }

                    let elapsed = task
                        .progress
                        .retry_duration()
                        .map(|d| d.as_secs())
                        .unwrap_or(0);
                    crate::log::log_info(format!(
                        "[indexer] task for {} {} will retry (503 from vectorlink, \
                         retry cycle {}s / {}s max)",
                        key.path,
                        key.branch,
                        elapsed,
                        MAX_RETRY_DURATION.as_secs()
                    ));

                    // Refresh the dead man's switch timer so it doesn't fire
                    // during the retry wait. We are intentionally waiting for
                    // compaction — this is not a stuck task.
                    task.progress.touch_progress();
                    // Keep current_commit set so the status API reports activity,
                    // but the refreshed timer prevents the dead man's switch.
                    *task.next_commit.lock().unwrap() = None;
                }
                drop(tasks);
                // Re-enqueue after a short delay to give compaction time to finish.
                let registry = Arc::clone(indexer_registry());
                let key_clone = key.clone();
                if let Some(handle) = crate::dispatch::tokio_handle() {
                    handle.spawn(async move {
                        tokio::time::sleep(std::time::Duration::from_secs(5)).await;
                        registry.enqueue_for_scheduling(&key_clone);
                        registry.try_spawn_next();
                    });
                }
            }
        }
    }

    /// Abort all tasks for a domain.
    /// Matches paths that are exactly the domain or have the domain as a
    /// prefix followed by '/' (e.g. "admin/db" matches "admin/db" and
    /// "admin/db/local/branch/main" but not "admin/dbfoo").
    fn abort_domain(&self, domain: &str) {
        let mut tasks = self.tasks.lock().unwrap();
        let keys_to_remove: Vec<BranchKey> = tasks
            .keys()
            .filter(|k| k.path == domain || k.path.starts_with(&format!("{}/", domain)))
            .cloned()
            .collect();
        for key in &keys_to_remove {
            if let Some(task) = tasks.remove(key) {
                task.cancel.cancel();
            }
        }
        drop(tasks);

        // Also remove from pending queue.
        let mut queue = self.pending_queue.lock().unwrap();
        queue.retain(|k| k.path != domain && !k.path.starts_with(&format!("{}/", domain)));
    }

    /// Get progress for a branch.
    fn progress(
        &self,
        path: &str,
        branch: &str,
    ) -> Option<(
        u64,
        u64,
        IndexStatus,
        Option<String>,
        Option<String>,
        u64,
        u64,
        u64,
    )> {
        let key = BranchKey {
            path: path.to_string(),
            branch: branch.to_string(),
        };
        let tasks = self.tasks.lock().unwrap();
        tasks.get(&key).map(|t| {
            let (completed, total, status, current_commit, processed_docs, total_docs, docs_sent) =
                t.progress.snapshot();
            let next_commit = t.next_commit.lock().unwrap().clone();
            (
                completed,
                total,
                status,
                current_commit,
                next_commit,
                processed_docs,
                total_docs,
                docs_sent,
            )
        })
    }

    /// Remove a task from the registry (called when the task exits).
    fn remove_task(&self, key: &BranchKey) {
        self.tasks.lock().unwrap().remove(key);
    }

    /// Dead man's switch: check all active tasks for progress violations.
    /// A task with a current_commit (actively processing) that reports no
    /// batch progress or heartbeat for longer than the deadline is stalled:
    /// cancel it, mark it failed, evict it from the registry, and free the
    /// scheduler slot so indexing for other branches continues. The commit
    /// is never tagged, so a re-push re-attempts it; the branch reports the
    /// error until a notify registers a fresh task.
    ///
    /// FATAL-level diagnostics (every task's snapshot plus the watchdog
    /// backtrace) are emitted first — a stall means the engine wedged on a
    /// call and the evidence must survive, but one stuck branch must not
    /// take the server or the other branches' indexing down with it.
    ///
    /// The deadline is configurable via TERMINUSDB_INDEXER_WATCHDOG_DEADLINE
    /// (default: 300 seconds). Heartbeats keep a slow-but-healthy embed call
    /// alive under it, so the deadline only needs to outlive a genuinely
    /// stalled batch.
    fn check_dead_mans_switch(&self) {
        let deadline_secs = std::env::var("TERMINUSDB_INDEXER_WATCHDOG_DEADLINE")
            .ok()
            .and_then(|s| s.parse::<u64>().ok())
            .unwrap_or(300);

        self.check_dead_mans_switch_with_deadline(Duration::from_secs(deadline_secs));
    }

    /// The deadline as a parameter so tests can exercise the switch without
    /// racing on the process-global environment variable.
    fn check_dead_mans_switch_with_deadline(&self, deadline: Duration) {
        // Collect stalled tasks under the lock; eviction and rescheduling
        // happen after it is dropped (try_spawn_next takes the same lock).
        let mut stalled: Vec<(BranchKey, String)> = Vec::new();
        {
            let tasks = self.tasks.lock().unwrap();
            for (key, task) in tasks.iter() {
                let (
                    completed,
                    total,
                    _status,
                    current_commit,
                    processed_docs,
                    total_docs,
                    _docs_sent,
                ) = task.progress.snapshot();

                // Only check tasks that are actively indexing (have a current_commit
                // and have started the push — last_progress_at is set by
                // set_current_commit, not set_pending_commit).
                if let Some(ref commit) = current_commit {
                    let age = task.progress.progress_age();
                    if dead_man_violation(
                        current_commit.is_some(),
                        processed_docs,
                        total_docs,
                        age,
                        deadline,
                    ) {
                        // Dead man's switch violation — abort the task, not the server.
                        let age = age.unwrap_or_default();
                        let msg = format!(
                            "[FATAL] Indexer dead man's switch violation: \
                             branch {} {} commit {} \
                             no batch progress for {:?} (deadline {:?}) \
                             processed_documents={} total_documents={} \
                             commits_processed={} total_commits={} \
                             — the engine reports batch progress or heartbeats \
                             while work is in flight; silence indicates a stuck \
                             call. Aborting this indexing task; the server continues",
                            key.path,
                            key.branch,
                            commit,
                            age,
                            deadline,
                            processed_docs,
                            total_docs,
                            completed,
                            total
                        );
                        eprintln!("{}", msg);
                        stalled.push((key.clone(), msg));
                    }
                }
            }

            // Dump every task's state while the lock is held — the snapshots
            // are the evidence for which branch wedged and what ran beside it.
            if !stalled.is_empty() {
                for (other_key, other_task) in tasks.iter() {
                    eprintln!(
                        "[FATAL] task {} {}: {:?}",
                        other_key.path,
                        other_key.branch,
                        other_task.progress.snapshot()
                    );
                }
            }
        }

        if stalled.is_empty() {
            return;
        }
        eprintln!(
            "[FATAL] watchdog thread backtrace:\n{}",
            std::backtrace::Backtrace::force_capture()
        );

        for (key, msg) in stalled {
            {
                let mut tasks = self.tasks.lock().unwrap();
                if let Some(task) = tasks.remove(&key) {
                    // Ask the task to exit at its next cancellation point.
                    // A task wedged in a non-cancellable await leaves its
                    // spawned tokio task behind, but eviction means it can
                    // no longer block the scheduler or poison a replacement.
                    task.cancel.cancel();
                    task.progress.set_error(msg);
                }
            }
            // Free the scheduler slot when the stalled task held it — the
            // one-at-a-time pipeline stays jammed otherwise.
            {
                let mut current = self.current_branch.lock().unwrap();
                if current.as_ref() == Some(&key) {
                    *current = None;
                }
            }
            self.try_spawn_next();
        }
    }
}

/// Global indexer registry singleton.
static INDEXER_REGISTRY: std::sync::OnceLock<Arc<IndexerRegistry>> = std::sync::OnceLock::new();

/// Install an engine transport into the global registry.
///
/// Called by the `terminusdb-vectorlink` shim crate when the embedded
/// vectorlink backend initializes (`TERMINUSDB_INDEXER_BACKEND=vectorlink`).
/// After this call, all indexer traffic (last-indexed, push, delete domain)
/// flows through the given transport instead of a remote HTTP server.
///
/// When the transport exposes an index-task directory and this process is
/// the write-lock holder, the handoff poller is started here — its first
/// scan runs immediately, draining tasks that accumulated while the
/// previous lock holder was down.
pub fn set_engine_transport(transport: Arc<dyn EngineTransport>) {
    indexer_registry().set_transport(transport.clone());
    maybe_start_handoff_poller(&transport);
}

// ─────────────────────── Index-task handoff poller ───────────────────────

/// Default interval for the index-task queue sweep. The directory is
/// watched for events so tasks are normally claimed as they land; the
/// interval remains as the fallback for platforms where the watcher
/// drops or never delivers events.
const HANDOFF_DEFAULT_POLL_SECS: u64 = 10;

static HANDOFF_POLLER_STARTED: std::sync::atomic::AtomicBool =
    std::sync::atomic::AtomicBool::new(false);

/// Start the handoff poller when this transport shares a task directory
/// and this process is the write-lock holder. Idempotent — one poller
/// per process regardless of how often the transport is reinstalled.
fn maybe_start_handoff_poller(transport: &Arc<dyn EngineTransport>) {
    if transport.is_read_only() {
        // This instance hands tasks off; it never executes them.
        return;
    }
    let Some(dir) = transport.index_task_dir() else {
        return;
    };
    if HANDOFF_POLLER_STARTED.swap(true, Ordering::SeqCst) {
        return;
    }
    let Some(handle) = crate::dispatch::tokio_handle() else {
        HANDOFF_POLLER_STARTED.store(false, Ordering::SeqCst);
        crate::log::log_error(
            "[indexer] index-task handoff unavailable: no tokio runtime".to_string(),
        );
        return;
    };
    crate::log::log_info(format!(
        "[indexer] index-task handoff active: polling {}",
        dir.display()
    ));
    let registry = indexer_registry().clone();
    handle.spawn(handoff_poller_loop(dir, registry));
}

/// A task file signals by appearing, changing or disappearing: create,
/// remove, and data or rename events wake the scan. Everything else must
/// not — the poller's own claim_pending opens the watched directory on
/// every scan, which inotify reports as Access(Open), and strictatime
/// mounts can add atime Modify(Metadata) from the same reads. Waking on
/// an event the scan itself emits loops forever.
fn handoff_event_wakes(event: &notify::Event) -> bool {
    match event.kind {
        notify::EventKind::Create(_) | notify::EventKind::Remove(_) => true,
        notify::EventKind::Modify(kind) => matches!(
            kind,
            notify::event::ModifyKind::Any
                | notify::event::ModifyKind::Data(_)
                | notify::event::ModifyKind::Name(_)
        ),
        _ => false,
    }
}

/// Poll the handoff directory: claim pending task files and deliver each
/// to the registry, deleting the file once the signal is accepted. The
/// file is the signal and only the signal — like `indexer_notify`, once
/// the registry has the task the requester is done, and the registry
/// owns the task's lifecycle from there. A delivery error drops the
/// claim so the file stays pending and is retried on the next scan. The
/// first interval tick fires immediately — that is the startup drain, so
/// tasks enqueued while no lock holder was alive start without waiting
/// one interval. The engine transport is fetched from the registry per
/// task so a reinstalled engine never leaves deletes hitting a stale
/// router.
async fn handoff_poller_loop(dir: std::path::PathBuf, registry: Arc<IndexerRegistry>) {
    let poll_secs = std::env::var("TERMINUSDB_INDEXER_HANDOFF_POLL_SECS")
        .ok()
        .and_then(|s| s.parse::<u64>().ok())
        .unwrap_or(HANDOFF_DEFAULT_POLL_SECS);
    let mut interval = tokio::time::interval(Duration::from_secs(poll_secs));
    // Only task-file mutations wake the scan early — handoff_event_wakes
    // drops the access and metadata events the scan emits itself. The
    // channel also absorbs bursts — a flood of events collapses into
    // one scan.
    let (event_tx, mut event_rx) = tokio::sync::mpsc::channel::<()>(64);
    // The closure gets a clone so event_tx outlives a failed watcher —
    // a dropped sender would close the channel and spin the select loop.
    let watcher_tx = event_tx.clone();
    // The task dir may not exist until the first enqueue — create it so
    // the watcher always has a path instead of degrading to sweep-only.
    let _ = std::fs::create_dir_all(&dir);
    let _watcher = match notify::recommended_watcher(move |res: notify::Result<notify::Event>| {
        if let Ok(event) = res {
            if handoff_event_wakes(&event) {
                let _ = watcher_tx.try_send(());
            }
        }
    }) {
        Ok(mut w) => {
            match notify::Watcher::watch(&mut w, &dir, notify::RecursiveMode::NonRecursive) {
                Ok(()) => Some(w),
                Err(e) => {
                    crate::log::log_error(format!(
                        "[indexer] handoff: cannot watch {}: {} — sweep interval only",
                        dir.display(),
                        e
                    ));
                    None
                }
            }
        }
        Err(e) => {
            crate::log::log_error(format!(
                "[indexer] handoff: no filesystem watcher: {} — sweep interval only",
                e
            ));
            None
        }
    };
    loop {
        tokio::select! {
            _ = interval.tick() => {}
            _ = event_rx.recv() => {
                while event_rx.try_recv().is_ok() {}
            }
        }
        let fresh = match index_handoff::claim_pending(&dir, index_handoff::POISON_GRACE) {
            Ok(f) => f,
            Err(e) => {
                crate::log::log_error(format!(
                    "[indexer] handoff: failed to scan {}: {}",
                    dir.display(),
                    e
                ));
                continue;
            }
        };
        if fresh.is_empty() {
            continue;
        }
        // A reindex covers every pending index task for the same ref —
        // once one starts, the cheaper incremental tasks can be dropped
        // instead of executed.
        let mut sorted = fresh;
        index_handoff::sort_for_execution(&mut sorted);
        let mut reindexed: HashSet<BranchKey> = HashSet::new();
        for claimed in sorted {
            let task = claimed.task;
            let key = BranchKey {
                path: task.path.clone(),
                branch: task.branch.clone(),
            };
            if task.kind == IndexTaskKind::Index && reindexed.contains(&key) {
                crate::log::log_info(format!(
                    "[indexer] handoff: dropping {} task for {} {} — covered by reindex",
                    task.kind.as_str(),
                    key.path,
                    key.branch
                ));
                if let Err(e) = std::fs::remove_file(&claimed.file_path) {
                    crate::log::log_error(format!(
                        "[indexer] handoff: failed to remove {}: {}",
                        claimed.file_path.display(),
                        e
                    ));
                }
                continue;
            }
            crate::log::log_info(format!(
                "[indexer] handoff: executing {} task for {} {} (requester {})",
                task.kind.as_str(),
                key.path,
                key.branch,
                task.requester
            ));
            let result = match task.kind {
                IndexTaskKind::Index => registry.notify(
                    task.path.clone(),
                    task.branch.clone(),
                    task.store_clustering,
                    true,
                ),
                IndexTaskKind::Reindex => registry.reindex(
                    task.path.clone(),
                    task.branch.clone(),
                    task.store_clustering,
                ),
                IndexTaskKind::Delete => {
                    // task.path carries the domain (org/db). The delete runs
                    // inline — it is a single local engine call, and the
                    // claim flock is held for its duration so requesters
                    // still see `underway`.
                    match registry.get_transport() {
                        Ok(t) => execute_domain_delete(&t, &task.path).await,
                        Err(e) => Err(e),
                    }
                }
            };
            match result {
                Ok(()) => {
                    if task.kind == IndexTaskKind::Reindex {
                        reindexed.insert(key.clone());
                    }
                    // Signal consumed — the registry owns the work now.
                    if let Err(e) = std::fs::remove_file(&claimed.file_path) {
                        crate::log::log_error(format!(
                            "[indexer] handoff: failed to remove {}: {}",
                            claimed.file_path.display(),
                            e
                        ));
                    }
                }
                Err(e) => {
                    crate::log::log_error(format!(
                        "[indexer] handoff: failed to start {} task for {} {}: {} — \
                         will retry next poll",
                        task.kind.as_str(),
                        key.path,
                        key.branch,
                        e
                    ));
                    // claimed.file drops here, releasing the lock; the file
                    // stays pending for the next poll.
                }
            }
        }
    }
}

/// Issue DELETE /domain?domain=X through the engine transport — the same
/// call a local DELETE /api/index makes on a writable engine. 404 counts
/// as success: the domain being gone already satisfies the request.
async fn execute_domain_delete(
    transport: &Arc<dyn EngineTransport>,
    domain: &str,
) -> Result<(), String> {
    let delete_path = format!("/domain?domain={}", urlencoding::encode(domain));
    match transport
        .execute(EngineRequest {
            method: Method::DELETE,
            path: delete_path.clone(),
            body: None,
            content_type: None,
            timeout: Some(Duration::from_secs(30)),
        })
        .await
    {
        Ok(r) if (200..300).contains(&r.status) || r.status == 404 => Ok(()),
        Ok(r) => Err(format!("DELETE {} returned {}", delete_path, r.status)),
        Err(e) => Err(format!("DELETE {} failed: {}", delete_path, e)),
    }
}

/// Get the global indexer registry, initializing it if needed.
/// Also spawns the dead man's switch watchdog task on first init.
fn indexer_registry() -> &'static Arc<IndexerRegistry> {
    INDEXER_REGISTRY.get_or_init(|| {
        let registry = Arc::new(IndexerRegistry::new());

        // Spawn the dead man's switch watchdog.
        // Checks every 5 seconds (configurable via env) for tasks that
        // haven't made progress within the deadline.
        let registry_clone = registry.clone();
        if let Some(handle) = crate::dispatch::tokio_handle() {
            handle.spawn(async move {
                let interval_secs = std::env::var("TERMINUSDB_INDEXER_WATCHDOG_INTERVAL")
                    .ok()
                    .and_then(|s| s.parse::<u64>().ok())
                    .unwrap_or(5);
                let mut interval = tokio::time::interval(Duration::from_secs(interval_secs));
                interval.tick().await; // skip first immediate tick
                loop {
                    interval.tick().await;
                    registry_clone.check_dead_mans_switch();
                }
            });
        }

        registry
    })
}

// ───────────────────────── run_commit_task ─────────────────────────

/// Process a single commit: dispatch to Prolog via Pipe, read CGI headers
/// (extracting X-Next-Commit), then raw-forward the NDJSON body to
/// vectorlink /push.
///
/// Returns the TaskResult so the scheduler can decide what to do next.
async fn run_commit_task(
    key: BranchKey,
    transport: Arc<dyn EngineTransport>,
    progress: Arc<BranchProgress>,
    cancel: tokio_util::sync::CancellationToken,
    next_commit: Option<String>,
    store_clustering: bool,
) -> TaskResult {
    if cancel.is_cancelled() {
        return TaskResult::Error("task cancelled".to_string());
    }

    // 1. Determine which commit to process.
    // If next_commit is None, query vectorlink /last-indexed to find the starting point.
    // mode=next means "find the next commit after the given one" (used when
    //   the commit is the last-indexed commit from vectorlink).
    // mode=process means "process this commit directly" (used when
    //   the commit comes from the NextCommit chain).
    // mode=first means "find the first commit in the branch" (used when
    //   vectorlink has never indexed this branch, commit is empty).
    let (commit_id, mode) = match next_commit {
        Some(c) => (c, "process"),
        None => {
            let last_indexed = {
                let cancel_clone = cancel.clone();
                tokio::select! {
                    result = get_last_indexed(&transport, &key) => result,
                    _ = cancel_clone.cancelled() => return TaskResult::Error("task cancelled".to_string()),
                }
            };
            match last_indexed {
                Ok(c) if !c.is_empty() => {
                    // We have a last-indexed commit. We need to find the next commit
                    // after it. The Prolog handler will do this — we pass the
                    // last-indexed commit as the "current" commit and Prolog
                    // will find the next one via X-Next-Commit header.
                    (c, "next")
                }
                Ok(_) => {
                    // Never indexed — start from the beginning.
                    // Prolog will find the first commit.
                    (String::new(), "first")
                }
                Err(e) => {
                    return TaskResult::Error(format!("get_last_indexed failed: {}", e));
                }
            }
        }
    };

    // 2. Create pipe for CGI + NDJSON streaming (Prolog → tokio).
    let (output_read, output_write) = match nix::unistd::pipe() {
        Ok(p) => p,
        Err(e) => {
            return TaskResult::Error(format!("pipe creation failed: {}", e));
        }
    };

    let output_worker_write_fd = output_write.into_raw_fd();

    #[cfg(target_os = "linux")]
    unsafe {
        libc::fcntl(output_worker_write_fd, libc::F_SETPIPE_SZ, 1_048_576);
    }

    // 3. Build the PipeDispatchRequest for the indexer_worker handler.
    let request_json = serde_json::json!({
        "method": "POST",
        "path": &key.path,
        "query": format!("branch={}&commit={}&mode={}", &key.branch, &commit_id, mode),
        "headers": {},
        "body": "",
        "params": {},
    });

    let dispatch_req = crate::dispatch::PipeDispatchRequest {
        request_json,
        handler_module: "indexer_worker".to_string(),
        handler_name: "indexer_process_commit_handler".to_string(),
        input_read_fd: None,
        output_worker_write_fd,
        binary: false,
        request_id: crate::dispatch::next_request_id("POST", &key.path),
        indexer_worker: true,
    };

    // 4. Send to the dispatch queue (DispatchMessage::Pipe).
    crate::log::log_info(format!(
        "[indexer] sending dispatch for {} {} commit={} mode={}",
        key.path, key.branch, commit_id, mode
    ));
    let queue = crate::dispatch::dispatch_queue();
    if queue
        .send(crate::dispatch::DispatchMessage::Pipe(dispatch_req))
        .await
        .is_err()
    {
        return TaskResult::Error("dispatch queue closed".to_string());
    }
    crate::log::log_info(format!(
        "[indexer] dispatch sent for {} {} commit={}",
        key.path, key.branch, commit_id
    ));

    // 5. Read from the pipe: parse CGI headers, extract X-Next-Commit,
    //    then raw-forward the body to vectorlink /push.
    let mut pipe_receiver = match PipeReceiver::from_owned_fd(output_read) {
        Ok(r) => r,
        Err(e) => {
            return TaskResult::Error(format!("from_owned_fd failed: {}", e));
        }
    };

    // Read CGI headers from the pipe.
    let (status, headers, leftover_body) = {
        let cancel_clone = cancel.clone();
        tokio::select! {
            result = crate::dispatch::read_cgi_headers(&mut pipe_receiver) => {
                match result {
                    Ok(s) => s,
                    Err(e) => return TaskResult::Error(format!("read_cgi_headers failed: {}", e)),
                }
            }
            _ = cancel_clone.cancelled() => {
                return TaskResult::Error("task cancelled".to_string());
            }
        }
    };

    if status != 200 {
        return TaskResult::Error(format!("Prolog handler returned status {}", status));
    }

    crate::log::log_info(format!(
        "[indexer] CGI headers: status={}, leftover_body_len={}, headers={:?}",
        status,
        leftover_body.len(),
        headers
    ));

    // Extract X-Commit-Id (the actual commit processed by Prolog) and
    // X-Next-Commit (the next commit to process, or "None" if at HEAD).
    let actual_commit_id = headers
        .get("x-commit-id")
        .and_then(|v| v.to_str().ok())
        .map(|s| s.to_string())
        .unwrap_or_else(|| commit_id.clone());

    // Track which commit is being processed for the status endpoint.
    progress.set_current_commit(actual_commit_id.clone());

    // Read X-Commit-Count (total commits in branch history) and update
    // the progress total so the status API reports meaningful progress.
    if let Some(count_str) = headers.get("x-commit-count").and_then(|v| v.to_str().ok()) {
        if let Ok(count) = count_str.trim().parse::<u64>() {
            if count > 0 {
                progress.set_total(count);
            }
        }
    }

    // Read X-Document-Count (total documents to process in this commit).
    // Reset document counters AFTER reading the new total so the status API
    // never sees a 0/0 gap between commits.
    let new_doc_count = headers
        .get("x-document-count")
        .and_then(|v| v.to_str().ok())
        .and_then(|s| s.trim().parse::<u64>().ok());
    progress.reset_document_counters();
    if let Some(doc_count) = new_doc_count {
        progress.set_total_documents(doc_count);
    }

    // Read X-Store-Indices to cache whether this domain has indexing enabled
    // via @metadata.terminusdb.options store_indices. When false, future
    // notify() calls with has_embeddings=false will skip immediately without
    // dispatching to Prolog.
    let store_indices = headers
        .get("x-store-indices")
        .and_then(|v| v.to_str().ok())
        .map(|s| s.trim().eq_ignore_ascii_case("true"))
        .unwrap_or(false);
    if store_indices {
        progress.set_no_embedding(false);
    } else {
        progress.set_no_embedding(true);
        // Add to the registry's no_embedding_cache so future nudges skip.
        if let Some(registry) = INDEXER_REGISTRY.get() {
            registry
                .no_embedding_cache
                .lock()
                .unwrap()
                .insert(key.path.clone());
        }
    }

    // Read X-Store-Clustering to update the task's store_clustering flag
    // from the schema. This ensures the correct value is used even after
    // a server restart where the first commit is document-only.
    if let Some(sc_str) = headers
        .get("x-store-clustering")
        .and_then(|v| v.to_str().ok())
    {
        let sc = sc_str.trim().eq_ignore_ascii_case("true");
        if let Some(registry) = INDEXER_REGISTRY.get() {
            let tasks = registry.tasks.lock().unwrap();
            if let Some(task) = tasks.get(&key) {
                task.store_clustering.store(sc, Ordering::SeqCst);
            }
        }
    }

    let next_commit_header = headers
        .get("x-next-commit")
        .and_then(|v| v.to_str().ok())
        .map(|s| s.to_string());

    let parent_commit = headers
        .get("x-parent-commit")
        .and_then(|v| v.to_str().ok())
        .map(|s| s.to_string())
        .unwrap_or_else(|| "none".to_string());

    let next_commit_result = match next_commit_header.as_deref() {
        Some("None") | None => TaskResult::AtHead,
        Some(commit) => TaskResult::NextCommit(commit.to_string()),
    };

    // 6. Stream the NDJSON body (leftover + remaining pipe data) to vectorlink /push.
    let push_result = {
        let cancel_clone = cancel.clone();
        tokio::select! {
            result = post_push_stream(
                &transport,
                &key,
                &actual_commit_id,
                &parent_commit,
                leftover_body,
                pipe_receiver,
                &cancel,
                &progress,
                store_clustering,
                new_doc_count,
            ) => result,
            _ = cancel_clone.cancelled() => Err("task cancelled".to_string()),
        }
    };

    // Clear the current commit marker — the task is done.
    progress.clear_current_commit();

    match push_result {
        Ok(_) => next_commit_result,
        Err(e) => {
            if e == "RETRY_503" || e.contains("truncated push") {
                TaskResult::Retry
            } else {
                TaskResult::Error(e)
            }
        }
    }
}

// ───────────────────────── HTTP helpers ─────────────────────────

/// GET /last-indexed from vectorlink.
/// Returns the commit ID string, or empty string if never indexed (null).
async fn get_last_indexed(
    transport: &Arc<dyn EngineTransport>,
    key: &BranchKey,
) -> Result<String, String> {
    let resp = transport
        .execute(EngineRequest {
            method: Method::GET,
            path: format!(
                "/last-indexed?domain={}&branch={}",
                urlencoding::encode(key.domain()),
                urlencoding::encode(&key.branch),
            ),
            body: None,
            content_type: None,
            timeout: Some(Duration::from_secs(5)),
        })
        .await?;

    let status = resp.status;
    let body_bytes = collect_body(resp.body).await.unwrap_or_default();
    let body_text = String::from_utf8_lossy(&body_bytes).to_string();
    if !(200..300).contains(&status) {
        return Err(format!(
            "GET /last-indexed returned {}: {}",
            status, body_text
        ));
    }

    let body: serde_json::Value = serde_json::from_str(&body_text)
        .map_err(|e| format!("failed to parse /last-indexed response: {}", e))?;

    let commit = body.get("commit").and_then(|c| c.as_str());
    Ok(commit.unwrap_or("").to_string())
}

/// True when the NDJSON line is an Error op that is not a proven content
/// failure. A missing or unrecognised kind defaults to retryable: when in
/// doubt, abort and let the commit be retried rather than silently dropped.
fn error_op_needs_abort(line: &[u8]) -> bool {
    const ERROR_OP_MARKER: &[u8] = b"\"op\":\"Error\"";
    if !line
        .windows(ERROR_OP_MARKER.len())
        .any(|w| w == ERROR_OP_MARKER)
    {
        return false;
    }
    let Ok(v) = serde_json::from_slice::<serde_json::Value>(line) else {
        return false;
    };
    v.get("op").and_then(|o| o.as_str()) == Some("Error")
        && v.get("kind").and_then(|k| k.as_str()) != Some("content")
}

/// Scans outgoing NDJSON for Error ops that are not proven content failures.
/// Content errors are permanent for the document version: the engine tags
/// them as skips and advances, so aborting the push would discard the whole
/// commit untagged while the indexer still advances past it.
struct ErrorOpScanner {
    line_buf: Vec<u8>,
    abort_needed: bool,
}

impl ErrorOpScanner {
    fn new() -> Self {
        Self {
            line_buf: Vec::new(),
            abort_needed: false,
        }
    }

    fn push(&mut self, bytes: &[u8]) {
        if self.abort_needed {
            return;
        }
        self.line_buf.extend_from_slice(bytes);
        let mut start = 0;
        while let Some(rel) = self.line_buf[start..].iter().position(|&b| b == b'\n') {
            let end = start + rel;
            if error_op_needs_abort(&self.line_buf[start..end]) {
                self.abort_needed = true;
                break;
            }
            start = end + 1;
        }
        self.line_buf.drain(..start);
    }

    fn finish(&mut self) {
        if !self.abort_needed && !self.line_buf.is_empty() {
            self.abort_needed = error_op_needs_abort(&self.line_buf);
            self.line_buf.clear();
        }
    }
}

/// POST NDJSON stream to vectorlink /push.
///
/// Takes leftover bytes (from CGI header reading) and the pipe receiver,
/// and streams all remaining bytes as the request body.
/// Appends Abort only when a non-content Error op was seen.
///
/// Returns Ok(()) on success (2xx or 409), Err on failure.
async fn post_push_stream(
    transport: &Arc<dyn EngineTransport>,
    key: &BranchKey,
    commit_id: &str,
    parent_commit: &str,
    leftover: Vec<u8>,
    mut receiver: PipeReceiver,
    cancel: &tokio_util::sync::CancellationToken,
    progress: &Arc<BranchProgress>,
    store_clustering: bool,
    expected_docs: Option<u64>,
) -> Result<(), String> {
    let clustering_param = if store_clustering {
        "&store_clustering=true"
    } else {
        ""
    };
    // Forward the producer's declared doc count so the engine can reject a
    // truncated stream instead of tagging a partial commit as indexed.
    let expected_param = expected_docs
        .map(|n| format!("&expected_docs={}", n))
        .unwrap_or_default();

    let path = if parent_commit == "none" || parent_commit.is_empty() {
        format!(
            "/push?domain={}&branch={}&target_commit={}&stream=true{}{}",
            urlencoding::encode(key.domain()),
            urlencoding::encode(&key.branch),
            urlencoding::encode(commit_id),
            clustering_param,
            expected_param,
        )
    } else {
        format!(
            "/push?domain={}&branch={}&target_commit={}&parent_commit={}&stream=true{}{}",
            urlencoding::encode(key.domain()),
            urlencoding::encode(&key.branch),
            urlencoding::encode(commit_id),
            urlencoding::encode(parent_commit),
            clustering_param,
            expected_param,
        )
    };

    let mut error_scanner = ErrorOpScanner::new();
    error_scanner.push(&leftover);

    // Build a stream from the leftover bytes + pipe data.
    let (body_tx, body_rx) = mpsc::channel::<Result<axum::body::Bytes, std::io::Error>>(1024);

    // Send leftover bytes first.
    if !leftover.is_empty() {
        if body_tx
            .send(Ok(axum::body::Bytes::from(leftover)))
            .await
            .is_err()
        {
            return Err("body channel closed before sending leftover".to_string());
        }
    }

    let cancel_clone = cancel.clone();
    let progress_clone = progress.clone();
    tokio::spawn(async move {
        let mut buf = [0u8; 8192];
        let mut total_bytes_sent: usize = 0;
        let mut total_lines_sent: usize = 0;
        loop {
            tokio::select! {
                _ = cancel_clone.cancelled() => {
                    break;
                }
                read_result = receiver.read(&mut buf) => {
                    match read_result {
                        Ok(0) => {
                            // EOF — if a non-content error was detected, send abort.
                            error_scanner.finish();
                            if error_scanner.abort_needed {
                                let abort = axum::body::Bytes::from(
                                    b"{\"op\":\"Abort\"}\n".to_vec()
                                );
                                let _ = body_tx.send(Ok(abort)).await;
                            }
                            break;
                        }
                        Ok(n) => {
                            error_scanner.push(&buf[..n]);
                            // Count NDJSON lines as documents sent (pipe throughput).
                            let newlines = buf[..n].iter().filter(|&&b| b == b'\n').count();
                            progress_clone.increment_documents_sent(newlines as u64);
                            total_bytes_sent += n;
                            total_lines_sent += newlines;
                            if body_tx.send(Ok(axum::body::Bytes::from(buf[..n].to_vec()))).await.is_err() {
                                break;
                            }
                        }
                        Err(_) => {
                            // Pipe read error — send abort if we can.
                            error_scanner.finish();
                            if error_scanner.abort_needed {
                                let abort = axum::body::Bytes::from(
                                    b"{\"op\":\"Abort\"}\n".to_vec()
                                );
                                let _ = body_tx.send(Ok(abort)).await;
                            }
                            break;
                        }
                    }
                }
            }
        }
        crate::log::log_info(format!(
            "[indexer] pipe reader done: total_bytes_sent={}, total_lines_sent={}, abort_needed={}",
            total_bytes_sent, total_lines_sent, error_scanner.abort_needed
        ));
        drop(body_tx);
    });

    let stream = tokio_stream::wrappers::ReceiverStream::new(body_rx)
        .map(|r| r.map_err(|e: std::io::Error| e.to_string()));

    crate::log::log_info(format!("[indexer] POST /push path: {}", path));

    let resp = transport
        .execute(EngineRequest {
            method: Method::POST,
            path,
            body: Some(boxed_sync_stream(stream)),
            content_type: Some("application/x-ndjson".to_string()),
            timeout: Some(Duration::from_secs(600)),
        })
        .await?;

    let status = resp.status;

    // Log X-Task-Id from response header if present.
    if let Some(task_id) = resp.headers.get("X-Task-Id") {
        crate::log::log_info(format!(
            "[indexer] POST /push X-Task-Id: {}",
            task_id.to_str().unwrap_or("<invalid>")
        ));
    }

    if !(200..300).contains(&status) {
        // Non-streaming error response (e.g. 409, 422, 400, 503) — read as text.
        let resp_body =
            String::from_utf8_lossy(&collect_body(resp.body).await.unwrap_or_default()).to_string();
        crate::log::log_info(format!(
            "[indexer] POST /push response status: {}, body: {}",
            status, resp_body
        ));
        if status == 409 {
            // 409 Conflict: commit already indexed by vectorlink.
            // This is a safe no-op — treat as success.
            return Ok(());
        }
        if status == 422 {
            return Err(format!("POST /push returned 422 (abort): {}", resp_body));
        }
        if status == 503 {
            crate::log::log_info(format!(
                "[indexer] POST /push returned 503 (compaction in progress), will retry"
            ));
            return Err("RETRY_503".to_string());
        }
        return Err(format!("POST /push returned {}: {}", status, resp_body));
    }

    // Stream the NDJSON response body, parsing each line as a ProgressUpdate.
    // Progress lines: {"status":"progress","indexed":N,"total_seen":M,"skipped":K}
    // Terminal lines: {"status":"complete",...} or {"status":"error",...} or {"status":"aborted"}
    let mut resp_stream = resp.body;
    let mut ndjson_buf = String::new();
    let mut terminal_status: Option<String> = None;
    let mut terminal_error: Option<String> = None;
    let mut terminal_indexed: u64 = 0;
    let mut terminal_skipped: Option<(usize, String, bool)> = None;

    while let Some(chunk_result) = resp_stream.next().await {
        match chunk_result {
            Ok(chunk) => {
                ndjson_buf.push_str(&String::from_utf8_lossy(&chunk));
                // Process complete lines.
                while let Some(nl_pos) = ndjson_buf.find('\n') {
                    let line = ndjson_buf[..nl_pos].trim().to_owned();
                    ndjson_buf.drain(..=nl_pos);
                    if line.is_empty() {
                        continue;
                    }
                    match serde_json::from_str::<serde_json::Value>(&line) {
                        Ok(json) => {
                            let status_val = json
                                .get("status")
                                .and_then(|s| s.as_str())
                                .unwrap_or("unknown");
                            match status_val {
                                "progress" => {
                                    let indexed =
                                        json.get("indexed").and_then(|v| v.as_u64()).unwrap_or(0);
                                    let total_seen = json
                                        .get("total_seen")
                                        .and_then(|v| v.as_u64())
                                        .unwrap_or(0);
                                    let skipped =
                                        json.get("skipped").and_then(|v| v.as_u64()).unwrap_or(0);
                                    // Update BranchProgress with the real
                                    // indexing progress from vectorlink.
                                    // This reflects actual embedding completion,
                                    // not just NDJSON lines sent over the pipe.
                                    progress.set_processed_documents(indexed);
                                    crate::log::log_info(format!(
                                        "[indexer] progress: indexed={}, total_seen={}, skipped={}",
                                        indexed, total_seen, skipped
                                    ));
                                }
                                "complete" => {
                                    let indexed_documents = json
                                        .get("indexed_documents")
                                        .and_then(|v| v.as_u64())
                                        .unwrap_or(0);
                                    crate::log::log_info(format!(
                                        "[indexer] push complete: indexed_documents={}",
                                        indexed_documents
                                    ));
                                    // Ensure processed_documents reflects the
                                    // final count from vectorlink.
                                    progress.set_processed_documents(indexed_documents);
                                    terminal_indexed = indexed_documents;
                                    // SkippedDoc[] — count + first reason +
                                    // whether every skip is a proven content
                                    // failure, for surfacing a systemic
                                    // all-skip push as an error.
                                    terminal_skipped = json
                                        .get("skipped")
                                        .and_then(|v| v.as_array())
                                        .filter(|arr| !arr.is_empty())
                                        .map(|arr| {
                                            let first = arr[0]
                                                .get("message")
                                                .and_then(|m| m.as_str())
                                                .unwrap_or("unknown")
                                                .to_owned();
                                            let all_content = arr.iter().all(|doc| {
                                                doc.get("kind").and_then(|k| k.as_str())
                                                    == Some("content")
                                            });
                                            (arr.len(), first, all_content)
                                        });
                                    terminal_status = Some("complete".to_owned());
                                }
                                "error" => {
                                    let error = json
                                        .get("error")
                                        .and_then(|v| v.as_str())
                                        .unwrap_or("unknown error");
                                    crate::log::log_error(format!(
                                        "[indexer] push error: {}",
                                        error
                                    ));
                                    terminal_status = Some("error".to_owned());
                                    terminal_error = Some(error.to_owned());
                                }
                                "aborted" => {
                                    crate::log::log_info(
                                        "[indexer] push aborted by client".to_string(),
                                    );
                                    terminal_status = Some("aborted".to_owned());
                                }
                                _ => {
                                    crate::log::log_info(format!(
                                        "[indexer] unknown progress status: {}",
                                        status_val
                                    ));
                                }
                            }
                        }
                        Err(e) => {
                            crate::log::log_info(format!(
                                "[indexer] failed to parse progress line: {} — {}",
                                line, e
                            ));
                        }
                    }
                }
            }
            Err(e) => {
                crate::log::log_error(format!("[indexer] response stream error: {}", e));
                break;
            }
        }
    }

    match terminal_status.as_deref() {
        Some("complete") => {
            // The engine tags the commit even when every streamed doc was
            // skipped (RISK-26: advance catch-up past empty commits). An
            // all-skipped outcome with zero stored documents is not an
            // empty commit when the skips are unclassified or systemic —
            // a dead endpoint or misconfigured provider would otherwise
            // surface as a misleading status=completed with 0 searchable
            // documents. Skips proven to be permanent content failures for
            // this commit's document versions (bad embedding query,
            // template or render) are skipped deliberately and must not
            // block the branch. Skips are failures only — delete ops do
            // not land here.
            match terminal_skipped {
                Some((count, reason, all_content))
                    if terminal_indexed == 0 && !all_content =>
                {
                    Err(format!(
                        "POST /push indexed no documents: all {} sent docs were skipped (first: {})",
                        count.max(progress.documents_sent.load(Ordering::SeqCst) as usize),
                        reason
                    ))
                }
                _ => Ok(()),
            }
        }
        Some("aborted") => Ok(()),
        Some("error") => Err(format!(
            "POST /push pipeline error: {}",
            terminal_error.unwrap_or_else(|| "unknown".to_owned())
        )),
        _ => {
            if (200..300).contains(&status) {
                crate::log::log_info(
                    "[indexer] response stream ended without terminal status, treating as success"
                        .to_string(),
                );
                Ok(())
            } else {
                Err(format!(
                    "POST /push returned {} with no terminal status",
                    status
                ))
            }
        }
    }
}

// ───────────────────────── FFI Predicates ─────────────────────────

predicates! {
    /// Set the vectorlink URL and auth header for the IndexerRegistry.
    /// Called once at startup from Prolog.
    /// Signature: indexer_set_config(+VectorlinkUrl, +AuthHeader)
    #[module("$appserver")]
    pub semidet fn indexer_set_config(_context, url_term, auth_term) {
        let url: PrologText = url_term.get_ex()?;
        let auth: PrologText = auth_term.get_ex()?;
        indexer_registry().set_config(url.into_inner(), auth.into_inner());
        Ok(())
    }

    /// Notify the indexer that a commit happened on a branch.
    /// If a task already exists, increments notify_count and returns immediately.
    /// If no task exists, creates one and enqueues it for scheduling.
    ///
    /// When HasEmbeddings is false and the domain is in the no_embedding_cache,
    /// returns immediately without creating a task. When HasEmbeddings is true,
    /// clears the no_embedding cache for this domain.
    #[module("$appserver")]
    /// Signature: indexer_notify(+Path, +BranchName, +StoreClustering, +HasEmbeddings)
    pub semidet fn indexer_notify(_context, path_term, branch_term, store_clustering_term, has_embeddings_term) {
        let path: PrologText = path_term.get_ex()?;
        let branch: PrologText = branch_term.get_ex()?;
        let store_clustering: bool = store_clustering_term.get_ex()?;
        let has_embeddings: bool = has_embeddings_term.get_ex()?;
        indexer_registry().notify(path.into_inner(), branch.into_inner(), store_clustering, has_embeddings).map_err(|e| {
            crate::log::log_error(format!("[indexer] notify failed: {}", e));
            PrologError::Failure
        })
    }

    /// Query indexing progress for a branch.
    /// Returns a dict with status, error, and branch_processing sub-dict containing
    /// current_commit, upcoming_commit, total_commits, commits_processed.
    /// Signature: indexer_progress(+Path, +BranchName, -Progress)
    #[module("$appserver")]
    pub semidet fn indexer_progress(_context, path_term, branch_term, progress_term) {
        let path: PrologText = path_term.get_ex()?;
        let branch: PrologText = branch_term.get_ex()?;

        let registry = indexer_registry();
        #[derive(serde::Serialize)]
        struct BranchProcessing {
            commits_processed: u64,
            total_commits: u64,
            #[serde(skip_serializing_if = "Option::is_none")]
            current_commit: Option<String>,
            #[serde(skip_serializing_if = "Option::is_none")]
            upcoming_commit: Option<String>,
            processed_documents: u64,
            total_documents: u64,
            documents_sent: u64,
        }
        #[derive(serde::Serialize)]
        struct Progress {
            status: &'static str,
            #[serde(skip_serializing_if = "Option::is_none")]
            error: Option<String>,
            #[serde(skip_serializing_if = "Option::is_none")]
            branch_processing: Option<BranchProcessing>,
            /// True when this instance's engine is read-only — index
            /// writes are handed off to the lock holder, so a local
            /// not_found does not mean indexing was never requested.
            read_only: bool,
            /// Handoff queue state for this ref on a read-only instance:
            /// "pending" (file queued, awaiting the lock holder) or
            /// "underway" (claimed by the lock holder). Absent otherwise.
            #[serde(skip_serializing_if = "Option::is_none")]
            handoff: Option<&'static str>,
        }
        let transport = registry.get_transport().ok();
        let read_only = transport
            .as_ref()
            .map(|t| t.is_read_only())
            .unwrap_or(false);
        let handoff = if read_only {
            transport
                .as_ref()
                .and_then(|t| t.index_task_dir())
                .and_then(|dir| match index_handoff::probe_task_file(&dir, &path) {
                    TaskFileState::Pending => Some("pending"),
                    TaskFileState::Underway => Some("underway"),
                    TaskFileState::Absent => None,
                })
        } else {
            None
        };
        let progress = match registry.progress(&path, &branch) {
            Some((completed, total, status, current_commit, next_commit, processed_docs, total_docs, docs_sent)) => {
                let (s, e) = match status {
                    IndexStatus::Indexing => ("indexing", None),
                    IndexStatus::Completed => ("completed", None),
                    IndexStatus::Error(msg) => ("error", Some(msg)),
                };
                Progress {
                    status: s,
                    error: e,
                    branch_processing: Some(BranchProcessing {
                        commits_processed: completed,
                        total_commits: total,
                        current_commit,
                        upcoming_commit: next_commit,
                        processed_documents: processed_docs,
                        total_documents: total_docs,
                        documents_sent: docs_sent,
                    }),
                    read_only,
                    handoff,
                }
            }
            None => Progress { status: "not_found", error: None, branch_processing: None, read_only, handoff },
        };

        // Serialize to a JSON string (respects skip_serializing_if),
        // then let Prolog parse it with atom_json_dict.
        // swipl-rs's serialize_to_term doesn't respect skip_serializing_if
        // and can't handle serde_json::Number natively.
        let json_str = serde_json::to_string(&progress)
            .map_err(|_| PrologError::Failure)?;
        progress_term.unify(&json_str).map_err(|_| PrologError::Failure)
    }

    /// Abort all indexing tasks for a domain.
    /// Called from post_delete_db_hook after io_delete_domain/2 does the
    /// vectorlink DELETE.
    /// Signature: indexer_abort_domain(+Domain)
    #[module("$appserver")]
    pub semidet fn indexer_abort_domain(_context, domain_term) {
        let domain: PrologText = domain_term.get_ex()?;
        indexer_registry().abort_domain(&domain.into_inner());
        Ok(())
    }

    /// Succeeds when the installed engine transport is read-only —
    /// the vectorlink data dir is write-locked by another process and
    /// index requests are handed off via the task queue instead of
    /// executing locally. Fails when no transport is installed or the
    /// engine is writable.
    /// Signature: indexer_engine_read_only
    #[module("$appserver")]
    pub semidet fn indexer_engine_read_only(_context) {
        match indexer_registry().get_transport() {
            Ok(t) if t.is_read_only() => Ok(()),
            _ => Err(PrologError::Failure),
        }
    }

    /// Enqueue a domain-index delete as a handoff task file for the
    /// write-lock holder to execute. Only succeeds when the installed
    /// transport is read-only and shares a task directory.
    /// Signature: indexer_enqueue_delete(+Domain)
    #[module("$appserver")]
    pub semidet fn indexer_enqueue_delete(_context, domain_term) {
        let domain: PrologText = domain_term.get_ex()?;
        let transport = indexer_registry()
            .get_transport()
            .map_err(|_| PrologError::Failure)?;
        if !transport.is_read_only() {
            return Err(PrologError::Failure);
        }
        let dir = transport.index_task_dir().ok_or(PrologError::Failure)?;
        let task = index_handoff::IndexTask::new(
            &domain.into_inner(),
            "",
            false,
            IndexTaskKind::Delete,
            "api:index-delete",
        );
        match index_handoff::enqueue(&dir, &task) {
            Ok(_) => Ok(()),
            Err(e) => {
                crate::log::log_error(format!(
                    "[indexer] read-only: failed to write delete handoff task: {}",
                    e
                ));
                Err(PrologError::Failure)
            }
        }
    }

    /// Re-index a branch from scratch. Aborts any running task, wipes the
    /// branch's index on vectorlink, then starts fresh from the oldest commit.
    /// Signature: indexer_reindex(+Path, +BranchName, +StoreClustering)
    #[module("$appserver")]
    pub semidet fn indexer_reindex(_context, path_term, branch_term, store_clustering_term) {
        let path: PrologText = path_term.get_ex()?;
        let branch: PrologText = branch_term.get_ex()?;
        let store_clustering: bool = store_clustering_term.get_ex()?;
        indexer_registry().reindex(path.into_inner(), branch.into_inner(), store_clustering).map_err(|e| {
            crate::log::log_error(format!("[indexer] reindex failed: {}", e));
            PrologError::Failure
        })
    }
}

/// Register all indexer FFI predicates.
pub fn register() {
    register_indexer_set_config();
    register_indexer_notify();
    register_indexer_progress();
    register_indexer_abort_domain();
    register_indexer_engine_read_only();
    register_indexer_enqueue_delete();
    register_indexer_reindex();
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn test_indexer_registry_new() {
        let registry = IndexerRegistry::new();
        assert!(
            registry.get_transport().is_err(),
            "transport should be unset"
        );
    }

    #[test]
    fn test_error_op_scanner_content_errors_do_not_abort() {
        let mut scanner = ErrorOpScanner::new();
        scanner.push(b"{\"kind\":\"content\",\"message\":\"bad template\",\"op\":\"Error\"}\n");
        scanner.push(b"{\"id\":\"Doc/1\",\"op\":\"Inserted\",\"string\":\"text\"}\n");
        scanner.finish();
        assert!(!scanner.abort_needed);
    }

    #[test]
    fn test_error_op_scanner_retryable_and_unknown_errors_abort() {
        for line in [
            "{\"kind\":\"retryable\",\"message\":\"provider 500\",\"op\":\"Error\"}",
            "{\"message\":\"legacy error without kind\",\"op\":\"Error\"}",
            "{\"kind\":\"bogus\",\"message\":\"unknown kind\",\"op\":\"Error\"}",
        ] {
            let mut scanner = ErrorOpScanner::new();
            scanner.push(format!("{}\n", line).as_bytes());
            scanner.finish();
            assert!(scanner.abort_needed, "line must abort: {}", line);
        }
    }

    #[test]
    fn test_error_op_scanner_handles_split_lines_and_decoy_text() {
        let mut scanner = ErrorOpScanner::new();
        let error_line = "{\"kind\":\"retryable\",\"message\":\"boom\",\"op\":\"Error\"}\n";
        let (head, tail) = error_line.split_at(error_line.len() / 2);
        scanner.push(head.as_bytes());
        assert!(!scanner.abort_needed, "incomplete line must not abort yet");
        scanner.push(tail.as_bytes());
        assert!(scanner.abort_needed);

        // An Inserted op whose text mentions an Error op is not an error.
        let mut decoy = ErrorOpScanner::new();
        decoy.push(b"{\"id\":\"Doc/1\",\"op\":\"Inserted\",\"string\":\"see {\\\"op\\\":\\\"Error\\\"} here\"}\n");
        decoy.finish();
        assert!(!decoy.abort_needed);
    }

    #[test]
    fn test_dead_man_violation_idle_task_is_safe() {
        // No current commit — the task is idle, the switch stays quiet.
        assert!(!dead_man_violation(
            false,
            0,
            0,
            Some(Duration::from_secs(3600)),
            Duration::from_secs(60)
        ));
    }

    #[test]
    fn test_dead_man_violation_pending_commit_is_safe() {
        // current_commit set via set_pending_commit leaves last_progress_at
        // unset — age None means the push has not started, not a stall.
        assert!(!dead_man_violation(
            true,
            0,
            0,
            None,
            Duration::from_secs(60)
        ));
    }

    #[test]
    fn test_dead_man_violation_fresh_progress_is_safe() {
        assert!(!dead_man_violation(
            true,
            10,
            100,
            Some(Duration::from_secs(30)),
            Duration::from_secs(60)
        ));
    }

    #[test]
    fn test_dead_man_violation_stalled_task_trips() {
        assert!(dead_man_violation(
            true,
            1120,
            23_000,
            Some(Duration::from_secs(61)),
            Duration::from_secs(60)
        ));
    }

    #[test]
    fn test_dead_man_violation_fully_processed_is_safe() {
        // All documents embedded — the task waits for the terminal line,
        // which is not a stall even past the deadline.
        assert!(!dead_man_violation(
            true,
            100,
            100,
            Some(Duration::from_secs(3600)),
            Duration::from_secs(60)
        ));
    }

    #[test]
    fn test_dead_man_violation_zero_total_still_trips() {
        // No expected count yet: a silent push past the deadline is a stall.
        assert!(dead_man_violation(
            true,
            0,
            0,
            Some(Duration::from_secs(61)),
            Duration::from_secs(60)
        ));
    }

    fn stalled_branch_task(progress: &Arc<BranchProgress>) -> Arc<BranchTask> {
        progress.set_total_documents(10);
        progress.set_current_commit("commit1".to_string());
        Arc::new(BranchTask {
            progress: progress.clone(),
            notify_count: AtomicU64::new(1),
            next_commit: StdMutex::new(None),
            cancel: tokio_util::sync::CancellationToken::new(),
            store_clustering: std::sync::atomic::AtomicBool::new(false),
            reset_chain: std::sync::atomic::AtomicBool::new(false),
        })
    }

    #[test]
    fn test_dead_mans_switch_evicts_stalled_task_and_frees_scheduler() {
        // A task silent past the deadline loses its registry entry, its
        // cancellation token fires, its status goes Error, and the
        // one-at-a-time scheduler slot is freed for other branches — the
        // server itself keeps running.
        let registry = IndexerRegistry::new();
        let key = BranchKey {
            path: "admin/db/local/branch/main".to_string(),
            branch: "main".to_string(),
        };
        let progress = BranchProgress::new();
        let task = stalled_branch_task(&progress);
        // Backdate the last progress past any deadline — set_current_commit
        // armed the timer at "now", the stall is the elapsed silence.
        *progress.last_progress_at.lock().unwrap() = Some(Instant::now() - Duration::from_secs(1));
        registry
            .tasks
            .lock()
            .unwrap()
            .insert(key.clone(), task.clone());
        *registry.current_branch.lock().unwrap() = Some(key.clone());

        registry.check_dead_mans_switch_with_deadline(Duration::ZERO);

        assert!(registry.tasks.lock().unwrap().get(&key).is_none());
        assert!(task.cancel.is_cancelled());
        let (_, _, status, _, _, _, _) = progress.snapshot();
        assert!(matches!(status, IndexStatus::Error(_)));
        assert!(registry.current_branch.lock().unwrap().is_none());
    }

    #[test]
    fn test_dead_mans_switch_keeps_task_with_recent_progress() {
        // A task still reporting progress inside the deadline stays
        // registered, uncancelled, and keeps the scheduler slot.
        let registry = IndexerRegistry::new();
        let key = BranchKey {
            path: "admin/db/local/branch/main".to_string(),
            branch: "main".to_string(),
        };
        let progress = BranchProgress::new();
        let task = stalled_branch_task(&progress);
        registry
            .tasks
            .lock()
            .unwrap()
            .insert(key.clone(), task.clone());
        *registry.current_branch.lock().unwrap() = Some(key.clone());

        registry.check_dead_mans_switch_with_deadline(Duration::from_secs(300));

        assert!(registry.tasks.lock().unwrap().get(&key).is_some());
        assert!(!task.cancel.is_cancelled());
        assert_eq!(registry.current_branch.lock().unwrap().as_ref(), Some(&key));
    }

    #[test]
    fn test_on_task_complete_ignores_stale_completion_with_replacement() {
        // The dead man's switch evicted the old task and a notify already
        // registered a replacement under the same key. The old task's late
        // completion must not clear the replacement's scheduler slot, mark
        // its progress, or remove it.
        let registry = IndexerRegistry::new();
        let key = BranchKey {
            path: "admin/db/local/branch/main".to_string(),
            branch: "main".to_string(),
        };
        let old_task = Arc::new(BranchTask {
            progress: BranchProgress::new(),
            notify_count: AtomicU64::new(1),
            next_commit: StdMutex::new(None),
            cancel: tokio_util::sync::CancellationToken::new(),
            store_clustering: std::sync::atomic::AtomicBool::new(false),
            reset_chain: std::sync::atomic::AtomicBool::new(false),
        });
        let new_progress = BranchProgress::new();
        let new_task = Arc::new(BranchTask {
            progress: new_progress.clone(),
            notify_count: AtomicU64::new(1),
            next_commit: StdMutex::new(None),
            cancel: tokio_util::sync::CancellationToken::new(),
            store_clustering: std::sync::atomic::AtomicBool::new(false),
            reset_chain: std::sync::atomic::AtomicBool::new(false),
        });
        registry
            .tasks
            .lock()
            .unwrap()
            .insert(key.clone(), new_task.clone());
        *registry.current_branch.lock().unwrap() = Some(key.clone());

        registry.on_task_complete(&key, TaskResult::Error("late error".to_string()), &old_task);

        assert!(
            registry
                .tasks
                .lock()
                .unwrap()
                .get(&key)
                .is_some_and(|t| Arc::ptr_eq(t, &new_task)),
            "the replacement task must stay registered"
        );
        assert_eq!(
            registry.current_branch.lock().unwrap().as_ref(),
            Some(&key),
            "the replacement's scheduler slot must not be freed"
        );
        let (_, _, status, _, _, _, _) = new_progress.snapshot();
        assert!(
            matches!(status, IndexStatus::Indexing),
            "the replacement's status must not be overwritten by the stale error"
        );
    }

    #[test]
    fn test_on_task_complete_stale_without_replacement_frees_slot() {
        // An evicted task completing late with no replacement still frees
        // a scheduler slot left naming its key, so queued branches run.
        let registry = IndexerRegistry::new();
        let key = BranchKey {
            path: "admin/db/local/branch/main".to_string(),
            branch: "main".to_string(),
        };
        let old_task = Arc::new(BranchTask {
            progress: BranchProgress::new(),
            notify_count: AtomicU64::new(1),
            next_commit: StdMutex::new(None),
            cancel: tokio_util::sync::CancellationToken::new(),
            store_clustering: std::sync::atomic::AtomicBool::new(false),
            reset_chain: std::sync::atomic::AtomicBool::new(false),
        });
        *registry.current_branch.lock().unwrap() = Some(key.clone());

        registry.on_task_complete(&key, TaskResult::Error("late error".to_string()), &old_task);

        assert!(registry.current_branch.lock().unwrap().is_none());
        assert!(registry.tasks.lock().unwrap().get(&key).is_none());
    }

    #[test]
    fn stale_completion_skips_removed_tasks_during_config_cleanup() {
        let registry = Arc::new(IndexerRegistry::new());
        let key = BranchKey {
            path: "admin/cancelled/local/branch/main".to_string(),
            branch: "main".to_string(),
        };
        let task = stalled_branch_task(&BranchProgress::new());
        task.cancel.cancel();
        *registry.current_branch.lock().unwrap() = Some(key.clone());
        // set_config clears tasks before the queue; a cancelled task can finish between them.
        for database in ["removed-first", "removed-second"] {
            registry.pending_queue.lock().unwrap().push_back(BranchKey {
                path: format!("admin/{database}/local/branch/main"),
                branch: "main".to_string(),
            });
        }

        let (finished, completion) = std::sync::mpsc::channel();
        let completing_registry = registry.clone();
        let worker = std::thread::spawn(move || {
            completing_registry.on_task_complete(
                &key,
                TaskResult::Error("task cancelled".to_string()),
                &task,
            );
            finished.send(()).unwrap();
        });

        completion
            .recv_timeout(Duration::from_secs(2))
            .expect("stale completion must skip removed tasks without deadlocking cleanup");
        worker.join().unwrap();
        assert!(registry.current_branch.lock().unwrap().is_none());
        assert!(registry.pending_queue.lock().unwrap().is_empty());
        registry.set_config(String::new(), String::new());
    }

    #[test]
    fn test_indexer_registry_set_get_config() {
        let registry = IndexerRegistry::new();
        registry.set_config("http://localhost:8080".to_string(), "Basic abc".to_string());
        let transport = registry.get_transport().expect("transport should be set");
        let transport = transport
            .as_any()
            .downcast_ref::<HttpTransport>()
            .expect("set_config installs an HttpTransport");
        assert_eq!(transport.base_url, "http://localhost:8080");
        assert_eq!(transport.auth_header, "Basic abc");
    }

    #[test]
    fn test_indexer_registry_set_config_empty_url_leaves_transport_unset() {
        let registry = IndexerRegistry::new();
        registry.set_config("".to_string(), "Basic abc".to_string());
        assert!(registry.get_transport().is_err());
    }

    struct PendingEngineTransport;

    impl EngineTransport for PendingEngineTransport {
        fn execute<'a>(
            &'a self,
            _req: EngineRequest,
        ) -> BoxFuture<'a, Result<EngineResponse, String>> {
            Box::pin(std::future::pending())
        }

        fn as_any(&self) -> &dyn std::any::Any {
            self
        }
    }

    #[tokio::test]
    async fn test_run_commit_task_cancel_interrupts_engine_http() {
        let transport = Arc::new(PendingEngineTransport);
        let progress = BranchProgress::new();
        let cancel = tokio_util::sync::CancellationToken::new();
        let task = tokio::spawn(run_commit_task(
            BranchKey {
                path: "admin/db/local/branch/main".to_string(),
                branch: "main".to_string(),
            },
            transport,
            progress,
            cancel.clone(),
            None,
            false,
        ));

        tokio::time::sleep(Duration::from_millis(10)).await;
        cancel.cancel();

        let result = tokio::time::timeout(Duration::from_secs(1), task)
            .await
            .expect("cancelled task must not wait for the engine")
            .expect("task join");
        assert!(matches!(result, TaskResult::Error(err) if err.contains("cancelled")));
    }

    #[test]
    fn test_branch_progress_initial_state() {
        let progress = BranchProgress::new();
        assert_eq!(progress.completed.load(Ordering::Relaxed), 0);
        assert_eq!(progress.total.load(Ordering::Relaxed), 0);
        let (_, _, status, _, _, _, _) = progress.snapshot();
        assert!(matches!(status, IndexStatus::Indexing));
    }

    #[test]
    fn test_branch_progress_update() {
        let progress = BranchProgress::new();
        progress.set_total(10);
        progress.increment_completed();
        progress.increment_completed();
        progress.increment_completed();
        progress.increment_completed();
        progress.increment_completed();
        let (completed, total, status, _, _, _, _) = progress.snapshot();
        assert_eq!(completed, 5);
        assert_eq!(total, 10);
        assert!(matches!(status, IndexStatus::Indexing));
    }

    #[test]
    fn test_branch_progress_error() {
        let progress = BranchProgress::new();
        progress.set_error("test error".to_string());
        let (_, _, status, _, _, _, _) = progress.snapshot();
        assert!(matches!(status, IndexStatus::Error(ref msg) if msg == "test error"));
    }

    #[test]
    fn test_branch_progress_completed() {
        let progress = BranchProgress::new();
        progress.set_completed();
        let (_, _, status, _, _, _, _) = progress.snapshot();
        assert!(matches!(status, IndexStatus::Completed));
    }

    #[test]
    fn test_branch_progress_current_commit() {
        let progress = BranchProgress::new();
        let (_, _, _, current, _, _, _) = progress.snapshot();
        assert!(current.is_none(), "current_commit should start as None");

        progress.set_current_commit("abc123".to_string());
        let (_, _, _, current, _, _, _) = progress.snapshot();
        assert_eq!(current.as_deref(), Some("abc123"));

        progress.clear_current_commit();
        let (_, _, _, current, _, _, _) = progress.snapshot();
        assert!(
            current.is_none(),
            "current_commit should be None after clear"
        );
    }

    #[test]
    fn test_branch_progress_set_total_overrides_guess() {
        let progress = BranchProgress::new();
        // Initial notify sets total = 1
        progress.set_total(1);
        let (_, total, _, _, _, _, _) = progress.snapshot();
        assert_eq!(total, 1);

        // X-Commit-Count header provides the real total
        progress.set_total(5);
        let (_, total, _, _, _, _, _) = progress.snapshot();
        assert_eq!(total, 5, "set_total should override the initial guess");

        // Simulate processing commits
        progress.increment_completed();
        progress.increment_completed();
        let (completed, total, _, _, _, _, _) = progress.snapshot();
        assert_eq!(completed, 2);
        assert_eq!(
            total, 5,
            "total should remain 5 after incrementing completed"
        );
    }

    #[test]
    fn test_branch_progress_reset_to_indexing() {
        let progress = BranchProgress::new();
        progress.set_total(5);
        progress.increment_completed();
        progress.increment_completed();
        progress.set_completed();
        let (completed, _, status, _, _, _, _) = progress.snapshot();
        assert_eq!(completed, 2);
        assert!(matches!(status, IndexStatus::Completed));

        progress.reset_to_indexing();
        let (completed, total, status, _, _, _, _) = progress.snapshot();
        assert_eq!(completed, 0);
        assert_eq!(total, 5);
        assert!(matches!(status, IndexStatus::Indexing));
    }

    #[test]
    fn test_branch_key_equality() {
        let a = BranchKey {
            path: "admin/db".to_string(),
            branch: "main".to_string(),
        };
        let b = BranchKey {
            path: "admin/db".to_string(),
            branch: "main".to_string(),
        };
        let c = BranchKey {
            path: "admin/db".to_string(),
            branch: "dev".to_string(),
        };
        assert_eq!(a, b);
        assert_ne!(a, c);
    }

    #[test]
    fn test_task_result_variants() {
        let next = TaskResult::NextCommit("abc123".to_string());
        assert!(matches!(next, TaskResult::NextCommit(ref c) if c == "abc123"));

        let head = TaskResult::AtHead;
        assert!(matches!(head, TaskResult::AtHead));

        let err = TaskResult::Error("boom".to_string());
        assert!(matches!(err, TaskResult::Error(ref m) if m == "boom"));
    }

    #[test]
    fn test_pending_queue_enqueue_dedup() {
        let registry = IndexerRegistry::new();
        // Prevent try_spawn_next from popping by setting current_branch.
        *registry.current_branch.lock().unwrap() = Some(BranchKey {
            path: "dummy".to_string(),
            branch: "dummy".to_string(),
        });
        let key1 = BranchKey {
            path: "admin/db".to_string(),
            branch: "main".to_string(),
        };

        registry.enqueue_for_scheduling(&key1);
        assert_eq!(registry.pending_queue.lock().unwrap().len(), 1);

        // Enqueueing the same key should not duplicate.
        registry.enqueue_for_scheduling(&key1);
        assert_eq!(registry.pending_queue.lock().unwrap().len(), 1);

        let key2 = BranchKey {
            path: "admin/db".to_string(),
            branch: "dev".to_string(),
        };
        registry.enqueue_for_scheduling(&key2);
        assert_eq!(registry.pending_queue.lock().unwrap().len(), 2);
    }

    #[test]
    fn test_abort_domain_cleans_pending_queue() {
        let registry = IndexerRegistry::new();
        *registry.current_branch.lock().unwrap() = Some(BranchKey {
            path: "dummy".to_string(),
            branch: "dummy".to_string(),
        });
        let key1 = BranchKey {
            path: "admin/db/local/branch/main".to_string(),
            branch: "main".to_string(),
        };
        let key2 = BranchKey {
            path: "admin/db/local/branch/dev".to_string(),
            branch: "dev".to_string(),
        };
        let key3 = BranchKey {
            path: "other/db/local/branch/main".to_string(),
            branch: "main".to_string(),
        };

        registry.enqueue_for_scheduling(&key1);
        registry.enqueue_for_scheduling(&key2);
        registry.enqueue_for_scheduling(&key3);
        assert_eq!(registry.pending_queue.lock().unwrap().len(), 3);

        registry.abort_domain("admin/db");
        let queue = registry.pending_queue.lock().unwrap();
        assert_eq!(queue.len(), 1);
        assert!(queue.iter().any(|k| k.path == "other/db/local/branch/main"));
    }

    #[test]
    fn test_round_robin_order() {
        let registry = IndexerRegistry::new();
        *registry.current_branch.lock().unwrap() = Some(BranchKey {
            path: "dummy".to_string(),
            branch: "dummy".to_string(),
        });
        let key1 = BranchKey {
            path: "admin/db".to_string(),
            branch: "main".to_string(),
        };
        let key2 = BranchKey {
            path: "admin/db".to_string(),
            branch: "dev".to_string(),
        };
        let key3 = BranchKey {
            path: "admin/db".to_string(),
            branch: "feature".to_string(),
        };

        registry.enqueue_for_scheduling(&key1);
        registry.enqueue_for_scheduling(&key2);
        registry.enqueue_for_scheduling(&key3);

        // Pop in FIFO order (round-robin).
        let popped1 = registry.pending_queue.lock().unwrap().pop_front().unwrap();
        let popped2 = registry.pending_queue.lock().unwrap().pop_front().unwrap();
        let popped3 = registry.pending_queue.lock().unwrap().pop_front().unwrap();

        assert_eq!(popped1, key1);
        assert_eq!(popped2, key2);
        assert_eq!(popped3, key3);
    }

    #[test]
    fn test_set_status_indexing_preserves_counters() {
        let progress = BranchProgress::new();
        progress.set_total(3);
        progress.increment_completed();
        progress.increment_completed();
        let (completed, total, _, _, _, _, _) = progress.snapshot();
        assert_eq!(completed, 2);
        assert_eq!(total, 3);

        progress.set_status_indexing();
        let (completed, total, status, _, _, _, _) = progress.snapshot();
        assert_eq!(completed, 2, "set_status_indexing must not reset completed");
        assert_eq!(total, 3, "set_status_indexing must not reset total");
        assert!(matches!(status, IndexStatus::Indexing));
    }

    #[test]
    fn test_progress_not_reset_on_reschedule() {
        let registry = IndexerRegistry::new();
        registry.set_config("http://localhost:8080".to_string(), "Basic abc".to_string());

        let key = BranchKey {
            path: "admin/db/local/branch/main".to_string(),
            branch: "main".to_string(),
        };

        // Simulate task creation via notify.
        // We can't call notify because it requires INDEXER_REGISTRY to be set,
        // so we manually create the task.
        let progress = BranchProgress::new();
        progress.set_total(1);
        let task = Arc::new(BranchTask {
            progress: progress.clone(),
            notify_count: AtomicU64::new(1),
            next_commit: StdMutex::new(None),
            cancel: tokio_util::sync::CancellationToken::new(),
            store_clustering: std::sync::atomic::AtomicBool::new(false),
            reset_chain: std::sync::atomic::AtomicBool::new(false),
        });
        registry.tasks.lock().unwrap().insert(key.clone(), task);

        // Simulate first commit completed with NextCommit.
        progress.increment_completed();
        progress.total.store(2, Ordering::SeqCst);

        // Simulate try_spawn_next calling set_status_indexing (not reset_to_indexing).
        progress.set_status_indexing();

        let (completed, total, status, _, _, _, _) = progress.snapshot();
        assert_eq!(
            completed, 1,
            "completed must not be reset when re-scheduling"
        );
        assert_eq!(total, 2);
        assert!(matches!(status, IndexStatus::Indexing));
    }

    #[test]
    fn test_total_updated_on_next_commit() {
        let progress = BranchProgress::new();
        // Simulate X-Commit-Count header set the real total.
        progress.set_total(5);

        // Simulate first commit completes with NextCommit.
        // total should NOT be overwritten — it stays at 5.
        progress.increment_completed();

        assert_eq!(progress.completed.load(Ordering::Relaxed), 1);
        assert_eq!(progress.total.load(Ordering::Relaxed), 5);

        // Simulate second commit completes with AtHead.
        progress.increment_completed();
        let completed = progress.completed.load(Ordering::SeqCst);
        progress.total.store(completed, Ordering::SeqCst);
        progress.set_completed();

        let (completed, total, status, _, _, _, _) = progress.snapshot();
        assert_eq!(completed, 2);
        assert_eq!(total, 2);
        assert!(matches!(status, IndexStatus::Completed));
    }

    #[test]
    fn test_scheduler_progresses_through_multiple_commits() {
        let registry = IndexerRegistry::new();
        registry.set_config("http://localhost:8080".to_string(), "Basic abc".to_string());

        let key = BranchKey {
            path: "admin/db/local/branch/main".to_string(),
            branch: "main".to_string(),
        };

        // Create a task manually.
        let progress = BranchProgress::new();
        progress.set_total(1);
        let task = Arc::new(BranchTask {
            progress: progress.clone(),
            notify_count: AtomicU64::new(1),
            next_commit: StdMutex::new(None),
            cancel: tokio_util::sync::CancellationToken::new(),
            store_clustering: std::sync::atomic::AtomicBool::new(false),
            reset_chain: std::sync::atomic::AtomicBool::new(false),
        });
        registry
            .tasks
            .lock()
            .unwrap()
            .insert(key.clone(), task.clone());

        // Simulate commit 1 completes with NextCommit("commit2"):
        // (replicating what on_task_complete does for NextCommit, without try_spawn_next)
        *task.next_commit.lock().unwrap() = Some("commit2".to_string());
        progress.increment_completed();
        progress.set_status_indexing();

        // Verify state after first commit.
        assert_eq!(
            *task.next_commit.lock().unwrap(),
            Some("commit2".to_string())
        );
        assert_eq!(progress.completed.load(Ordering::Relaxed), 1);
        assert_eq!(progress.total.load(Ordering::Relaxed), 1);
        let (_, _, status, _, _, _, _) = progress.snapshot();
        assert!(matches!(status, IndexStatus::Indexing));

        // Simulate commit 2 completes with AtHead:
        // (replicating what on_task_complete does for AtHead without pending notify)
        progress.increment_completed();
        let completed = progress.completed.load(Ordering::SeqCst);
        progress.total.store(completed, Ordering::SeqCst);
        progress.set_completed();

        let (completed, total, status, _, _, _, _) = progress.snapshot();
        assert_eq!(completed, 2, "both commits should be counted as completed");
        assert_eq!(total, 2);
        assert!(matches!(status, IndexStatus::Completed));
    }

    #[test]
    fn test_on_task_complete_next_commit_sets_next_commit() {
        let registry = IndexerRegistry::new();
        let key = BranchKey {
            path: "admin/db/local/branch/main".to_string(),
            branch: "main".to_string(),
        };

        let progress = BranchProgress::new();
        let task = Arc::new(BranchTask {
            progress: progress.clone(),
            notify_count: AtomicU64::new(1),
            next_commit: StdMutex::new(None),
            cancel: tokio_util::sync::CancellationToken::new(),
            store_clustering: std::sync::atomic::AtomicBool::new(false),
            reset_chain: std::sync::atomic::AtomicBool::new(false),
        });
        registry
            .tasks
            .lock()
            .unwrap()
            .insert(key.clone(), task.clone());

        // Block try_spawn_next from actually spawning by setting current_branch.
        *registry.current_branch.lock().unwrap() = Some(BranchKey {
            path: "dummy".to_string(),
            branch: "dummy".to_string(),
        });

        registry.on_task_complete(&key, TaskResult::NextCommit("next123".to_string()), &task);

        // on_task_complete clears current_branch, then try_spawn_next runs
        // and clears next_commit after reading it. We verify the side effects
        // that persist: completed was incremented. total is NOT overwritten
        // — it stays at the value set from X-Commit-Count header.
        assert_eq!(progress.completed.load(Ordering::Relaxed), 1);
    }

    #[test]
    fn test_on_task_complete_next_commit_triggers_spawn_attempt() {
        // After on_task_complete with NextCommit, try_spawn_next must be
        // called so the next commit is actually picked up from the queue.
        // Before the fix, the key was enqueued but try_spawn_next was never
        // called, leaving the indexer stuck after the first commit.
        //
        // We verify the fix by checking that try_spawn_next popped the key
        // from the queue (it will fail to spawn due to missing tokio handle,
        // but the important thing is that it was called at all).
        let registry = IndexerRegistry::new();
        registry.set_config("http://localhost:8080".to_string(), "Basic abc".to_string());
        let key = BranchKey {
            path: "admin/db/local/branch/main".to_string(),
            branch: "main".to_string(),
        };

        let progress = BranchProgress::new();
        let task = Arc::new(BranchTask {
            progress: progress.clone(),
            notify_count: AtomicU64::new(1),
            next_commit: StdMutex::new(None),
            cancel: tokio_util::sync::CancellationToken::new(),
            store_clustering: std::sync::atomic::AtomicBool::new(false),
            reset_chain: std::sync::atomic::AtomicBool::new(false),
        });
        registry
            .tasks
            .lock()
            .unwrap()
            .insert(key.clone(), task.clone());

        registry.on_task_complete(&key, TaskResult::NextCommit("next123".to_string()), &task);

        // try_spawn_next should have popped the key from the queue.
        assert!(
            registry.pending_queue.lock().unwrap().is_empty(),
            "NextCommit must trigger try_spawn_next which pops the key from the queue"
        );
        // completed must be incremented.
        assert_eq!(progress.completed.load(Ordering::Relaxed), 1);
        // next_commit is cleared by try_spawn_next after reading it (Bug 9 fix).
        assert_eq!(
            *task.next_commit.lock().unwrap(),
            None,
            "next_commit must be cleared by try_spawn_next after reading it"
        );
    }

    #[test]
    fn test_on_task_complete_error_removes_task() {
        let registry = IndexerRegistry::new();
        let key = BranchKey {
            path: "admin/db/local/branch/main".to_string(),
            branch: "main".to_string(),
        };

        let progress = BranchProgress::new();
        let task = Arc::new(BranchTask {
            progress: progress.clone(),
            notify_count: AtomicU64::new(1),
            next_commit: StdMutex::new(None),
            cancel: tokio_util::sync::CancellationToken::new(),
            store_clustering: std::sync::atomic::AtomicBool::new(false),
            reset_chain: std::sync::atomic::AtomicBool::new(false),
        });
        registry
            .tasks
            .lock()
            .unwrap()
            .insert(key.clone(), task.clone());

        // Block try_spawn_next from actually spawning.
        *registry.current_branch.lock().unwrap() = Some(BranchKey {
            path: "dummy".to_string(),
            branch: "dummy".to_string(),
        });

        registry.on_task_complete(&key, TaskResult::Error("test error".to_string()), &task);

        assert!(registry.tasks.lock().unwrap().get(&key).is_none());
        let (_, _, status, _, _, _, _) = progress.snapshot();
        assert!(matches!(status, IndexStatus::Error(ref m) if m == "test error"));
    }

    #[test]
    fn test_on_task_complete_at_head_with_pending_notify_re_enqueues() {
        // Verify the notify_count logic that determines re-enqueue vs completion.
        // When notify_count > 1, the task should be re-enqueued (not completed).
        let progress = BranchProgress::new();
        let task = Arc::new(BranchTask {
            progress: progress.clone(),
            notify_count: AtomicU64::new(2), // 2 notifies: one processed, one pending
            next_commit: StdMutex::new(None),
            cancel: tokio_util::sync::CancellationToken::new(),
            store_clustering: std::sync::atomic::AtomicBool::new(false),
            reset_chain: std::sync::atomic::AtomicBool::new(false),
        });

        // Simulate AtHead with pending notify:
        // fetch_sub returns the old value. If old > 1, re-enqueue.
        let prev = task.notify_count.fetch_sub(1, Ordering::SeqCst);
        assert_eq!(prev, 2, "fetch_sub should return old value");
        assert!(prev > 1, "should re-enqueue when notify_count was > 1");

        // next_commit should be reset for re-enqueue.
        *task.next_commit.lock().unwrap() = None;
        assert_eq!(*task.next_commit.lock().unwrap(), None);

        // Status should NOT be set to Completed (it stays Indexing).
        let (_, _, status, _, _, _, _) = progress.snapshot();
        assert!(
            matches!(status, IndexStatus::Indexing),
            "status should remain Indexing when re-enqueueing"
        );
    }

    #[test]
    fn test_spawn_task_clears_next_commit_after_reading() {
        // Bug 9: spawn_task must clear task.next_commit after reading it
        // so that progress() does not report a stale scheduling value
        // while the task is running.
        let registry = IndexerRegistry::new();
        registry.set_config("http://localhost:8080".to_string(), "Basic abc".to_string());

        let key = BranchKey {
            path: "admin/db/local/branch/main".to_string(),
            branch: "main".to_string(),
        };

        let progress = BranchProgress::new();
        progress.set_total(1);
        let task = Arc::new(BranchTask {
            progress: progress.clone(),
            notify_count: AtomicU64::new(1),
            next_commit: StdMutex::new(Some("commitB".to_string())),
            cancel: tokio_util::sync::CancellationToken::new(),
            store_clustering: std::sync::atomic::AtomicBool::new(false),
            reset_chain: std::sync::atomic::AtomicBool::new(false),
        });
        registry
            .tasks
            .lock()
            .unwrap()
            .insert(key.clone(), task.clone());

        // Simulate what spawn_task does: read next_commit, then clear it.
        let next_commit_read = {
            let tasks = registry.tasks.lock().unwrap();
            match tasks.get(&key) {
                Some(t) => {
                    let nc = t.next_commit.lock().unwrap().clone();
                    *t.next_commit.lock().unwrap() = None;
                    nc
                }
                None => None,
            }
        };

        // The value was read correctly.
        assert_eq!(next_commit_read, Some("commitB".to_string()));

        // The task's next_commit is now cleared — progress() will see None.
        assert_eq!(
            *task.next_commit.lock().unwrap(),
            None,
            "next_commit must be cleared after spawn reads it"
        );

        // progress() should report None for upcoming_commit while task runs.
        let prog = registry.progress(&key.path, &key.branch);
        assert!(prog.is_some());
        let (_, _, _, _, upcoming, _, _, _) = prog.unwrap();
        assert_eq!(
            upcoming, None,
            "progress() must not report stale next_commit while task is running"
        );
    }

    #[test]
    fn test_reset_chain_on_notify_while_indexing() {
        // When notify() is called on a task that is still Indexing,
        // reset_chain is set. The next on_task_complete(NextCommit)
        // should ignore the X-Next-Commit header and set next_commit=None,
        // forcing a fresh /last-indexed query.
        let registry = IndexerRegistry::new();
        registry.set_config("http://localhost:8080".to_string(), "Basic abc".to_string());

        let key = BranchKey {
            path: "admin/db/local/branch/main".to_string(),
            branch: "main".to_string(),
        };

        let progress = BranchProgress::new();
        progress.set_total(5);
        let task = Arc::new(BranchTask {
            progress: progress.clone(),
            notify_count: AtomicU64::new(1),
            next_commit: StdMutex::new(Some("commit2".to_string())),
            cancel: tokio_util::sync::CancellationToken::new(),
            store_clustering: std::sync::atomic::AtomicBool::new(false),
            reset_chain: std::sync::atomic::AtomicBool::new(false),
        });
        registry
            .tasks
            .lock()
            .unwrap()
            .insert(key.clone(), task.clone());

        // Simulate re-index while indexing: notify() sets reset_chain.
        task.reset_chain.store(true, Ordering::SeqCst);

        // Block try_spawn_next from actually spawning.
        *registry.current_branch.lock().unwrap() = Some(BranchKey {
            path: "dummy".to_string(),
            branch: "dummy".to_string(),
        });

        // on_task_complete with NextCommit should ignore "commit3" and
        // set next_commit = None because reset_chain is true.
        registry.on_task_complete(&key, TaskResult::NextCommit("commit3".to_string()), &task);

        assert_eq!(
            progress.completed.load(Ordering::Relaxed),
            1,
            "completed should be incremented after NextCommit with reset_chain"
        );

        // reset_chain should be cleared after being consumed.
        assert!(
            !task.reset_chain.load(Ordering::SeqCst),
            "reset_chain should be cleared after on_task_complete consumes it"
        );
    }

    #[test]
    fn test_no_embedding_flag_default_false() {
        let progress = BranchProgress::new();
        assert!(
            !progress.is_no_embedding(),
            "no_embedding should default to false"
        );
    }

    #[test]
    fn test_no_embedding_flag_set_and_clear() {
        let progress = BranchProgress::new();
        progress.set_no_embedding(true);
        assert!(
            progress.is_no_embedding(),
            "no_embedding should be true after set_no_embedding(true)"
        );
        progress.set_no_embedding(false);
        assert!(
            !progress.is_no_embedding(),
            "no_embedding should be false after set_no_embedding(false)"
        );
    }

    #[test]
    fn test_no_embedding_cache_skips_notify() {
        // When a domain is in the no_embedding_cache, notify() with
        // has_embeddings=false should return Ok(()) immediately without
        // creating a task.
        let registry = IndexerRegistry::new();
        registry.set_config("http://localhost:8080".to_string(), "Basic abc".to_string());

        let path = "admin/db/local/branch/main".to_string();
        let branch = "main".to_string();

        // Manually add to the no_embedding cache (simulating what
        // run_commit_task does after reading X-Has-Embedding-Types: false).
        registry
            .no_embedding_cache
            .lock()
            .unwrap()
            .insert(path.clone());

        // notify with has_embeddings=false should skip.
        let result = registry.notify(path.clone(), branch.clone(), false, false);
        assert!(result.is_ok(), "notify should succeed (skip)");
        assert!(
            registry.tasks.lock().unwrap().is_empty(),
            "no task should be created when domain is in no_embedding_cache"
        );
    }

    #[test]
    fn test_no_embedding_cache_cleared_by_has_embeddings_true() {
        // When notify() is called with has_embeddings=true, the domain
        // should be removed from the no_embedding_cache so indexing proceeds.
        let registry = IndexerRegistry::new();
        registry.set_config("http://localhost:8080".to_string(), "Basic abc".to_string());

        let path = "admin/db/local/branch/main".to_string();
        let branch = "main".to_string();

        // Add to cache, then clear with has_embeddings=true.
        registry
            .no_embedding_cache
            .lock()
            .unwrap()
            .insert(path.clone());
        assert!(registry.no_embedding_cache.lock().unwrap().contains(&path));

        // Block actual task spawning.
        *registry.current_branch.lock().unwrap() = Some(BranchKey {
            path: "dummy".to_string(),
            branch: "dummy".to_string(),
        });

        registry
            .notify(path.clone(), branch.clone(), false, true)
            .unwrap();
        assert!(
            !registry.no_embedding_cache.lock().unwrap().contains(&path),
            "no_embedding_cache should be cleared when has_embeddings=true"
        );
    }

    #[test]
    fn test_notify_revives_errored_task() {
        // A notify landing on a task dead from an earlier error must
        // re-enqueue it — otherwise one transient failure kills indexing
        // for the branch no matter how many commits follow.
        let dir = tempfile::tempdir().unwrap();
        let registry = IndexerRegistry::new();
        registry.set_transport(Arc::new(WritableTransport {
            task_dir: dir.path().to_path_buf(),
        }));

        let key = BranchKey {
            path: "admin/db/local/branch/main".to_string(),
            branch: "main".to_string(),
        };
        let progress = BranchProgress::new();
        progress.set_error("earlier failure".to_string());
        let task = Arc::new(BranchTask {
            progress,
            notify_count: AtomicU64::new(1),
            next_commit: StdMutex::new(Some("stale".to_string())),
            cancel: tokio_util::sync::CancellationToken::new(),
            store_clustering: std::sync::atomic::AtomicBool::new(false),
            reset_chain: std::sync::atomic::AtomicBool::new(false),
        });
        registry
            .tasks
            .lock()
            .unwrap()
            .insert(key.clone(), task.clone());

        // Keep try_spawn_next from dispatching — we only verify the task
        // is re-armed and queued.
        *registry.current_branch.lock().unwrap() = Some(BranchKey {
            path: "dummy".to_string(),
            branch: "dummy".to_string(),
        });

        registry
            .notify(key.path.clone(), key.branch.clone(), false, true)
            .unwrap();

        let (_, _, status, _, _, _, _) = task.progress.snapshot();
        assert!(
            matches!(status, IndexStatus::Indexing),
            "notify must re-arm an errored task, got {:?}",
            status
        );
        assert!(
            task.next_commit.lock().unwrap().is_none(),
            "a revived task must re-derive its position from /last-indexed"
        );
        assert!(
            registry.pending_queue.lock().unwrap().contains(&key),
            "a revived task must be queued for scheduling"
        );
    }

    #[test]
    fn test_notify_parked_while_no_transport() {
        // Embedded engine still initializing: a notify must be parked for
        // replay, not dropped — a dropped notify is indexing work that is
        // silently never done.
        let registry = IndexerRegistry::new();
        let key = BranchKey {
            path: "admin/db/local/branch/main".to_string(),
            branch: "main".to_string(),
        };

        registry
            .notify(key.path.clone(), key.branch.clone(), false, true)
            .unwrap();

        assert!(
            registry.tasks.lock().unwrap().is_empty(),
            "no task can spawn before an engine exists"
        );
        let pendings = registry.pending_notifies.lock().unwrap();
        let pending = pendings.get(&key).expect("notify must be parked");
        assert_eq!(pending.notify_count, 1);
        assert!(pending.has_embeddings);
    }

    #[test]
    fn test_set_transport_replays_parked_notify() {
        // The notify fired during engine init must produce a real task the
        // moment the transport lands — replayed through notify() so cache
        // and scheduling semantics match a live notify.
        let dir = tempfile::tempdir().unwrap();
        let registry = IndexerRegistry::new();
        let key = BranchKey {
            path: "admin/db/local/branch/main".to_string(),
            branch: "main".to_string(),
        };

        registry
            .notify(key.path.clone(), key.branch.clone(), false, true)
            .unwrap();
        registry
            .notify(key.path.clone(), key.branch.clone(), false, true)
            .unwrap();
        assert!(registry.tasks.lock().unwrap().is_empty());

        // Keep try_spawn_next from dispatching — we verify the task was
        // created and queued, not that it ran.
        *registry.current_branch.lock().unwrap() = Some(BranchKey {
            path: "dummy".to_string(),
            branch: "dummy".to_string(),
        });
        registry.set_transport(Arc::new(WritableTransport {
            task_dir: dir.path().to_path_buf(),
        }));

        assert!(
            registry.pending_notifies.lock().unwrap().is_empty(),
            "parked notifies must drain on transport install"
        );
        let task = registry
            .tasks
            .lock()
            .unwrap()
            .get(&key)
            .cloned()
            .expect("replayed notify must spawn the task");
        assert_eq!(
            task.notify_count.load(Ordering::SeqCst),
            2,
            "merged repeat count must be restored on the spawned task"
        );
        assert!(
            registry.pending_queue.lock().unwrap().contains(&key),
            "replayed task must be queued for scheduling"
        );
    }

    #[test]
    fn test_reindex_clears_no_embedding_cache() {
        // reindex() should clear the no_embedding_cache for the domain
        // since reindex implies embeddings exist.
        let registry = IndexerRegistry::new();
        registry.set_config("http://localhost:8080".to_string(), "Basic abc".to_string());

        let path = "admin/db/local/branch/main".to_string();
        registry
            .no_embedding_cache
            .lock()
            .unwrap()
            .insert(path.clone());
        assert!(registry.no_embedding_cache.lock().unwrap().contains(&path));

        // reindex will fail because there's no real vectorlink, but it
        // should still clear the cache first.
        let _ = registry.reindex(path.clone(), "main".to_string(), false);
        assert!(
            !registry.no_embedding_cache.lock().unwrap().contains(&path),
            "no_embedding_cache should be cleared by reindex"
        );
    }

    /// Engine transport that mimics the embedded vectorlink engine on a
    /// shared data dir whose write lock is held elsewhere: it reports
    /// read-only, exposes a task dir for handoffs, and records every
    /// engine call — handoff paths must not issue any index writes.
    struct ReadOnlyTransport {
        task_dir: std::path::PathBuf,
        calls: StdMutex<Vec<String>>,
    }

    impl ReadOnlyTransport {
        fn new(task_dir: std::path::PathBuf) -> Self {
            Self {
                task_dir,
                calls: StdMutex::new(Vec::new()),
            }
        }
    }

    impl EngineTransport for ReadOnlyTransport {
        fn execute<'a>(
            &'a self,
            req: EngineRequest,
        ) -> BoxFuture<'a, Result<EngineResponse, String>> {
            self.calls
                .lock()
                .unwrap()
                .push(format!("{} {}", req.method, req.path));
            Box::pin(
                async move { Err("read-only engine must not receive index writes".to_string()) },
            )
        }

        fn is_read_only(&self) -> bool {
            true
        }

        fn index_task_dir(&self) -> Option<std::path::PathBuf> {
            Some(self.task_dir.clone())
        }

        fn as_any(&self) -> &dyn std::any::Any {
            self
        }
    }

    /// Writable engine transport exposing a task dir — used to prove the
    /// handoff only fires on read-only engines.
    struct WritableTransport {
        task_dir: std::path::PathBuf,
    }

    impl EngineTransport for WritableTransport {
        fn execute<'a>(
            &'a self,
            _req: EngineRequest,
        ) -> BoxFuture<'a, Result<EngineResponse, String>> {
            Box::pin(async move { Err("no engine in unit test".to_string()) })
        }

        fn index_task_dir(&self) -> Option<std::path::PathBuf> {
            Some(self.task_dir.clone())
        }

        fn as_any(&self) -> &dyn std::any::Any {
            self
        }
    }

    #[test]
    fn test_notify_on_read_only_engine_writes_index_task_file() {
        let dir = tempfile::tempdir().unwrap();
        let registry = IndexerRegistry::new();
        let transport = Arc::new(ReadOnlyTransport::new(dir.path().to_path_buf()));
        registry.set_transport(transport.clone());

        let path = "admin/db/local/branch/main".to_string();
        registry
            .notify(path.clone(), "main".to_string(), false, true)
            .unwrap();

        assert_eq!(
            index_handoff::probe_task_file(dir.path(), &path),
            index_handoff::TaskFileState::Pending,
            "notify on a read-only engine must enqueue a pending task file"
        );
        assert!(
            registry.tasks.lock().unwrap().is_empty(),
            "no local branch task may be created on a read-only engine"
        );
        assert!(
            transport.calls.lock().unwrap().is_empty(),
            "read-only engine must not receive engine calls for notify"
        );
    }

    #[test]
    fn test_reindex_on_read_only_engine_writes_reindex_task_file() {
        let dir = tempfile::tempdir().unwrap();
        let registry = IndexerRegistry::new();
        let transport = Arc::new(ReadOnlyTransport::new(dir.path().to_path_buf()));
        registry.set_transport(transport.clone());

        let path = "admin/db/local/branch/main".to_string();
        registry
            .reindex(path.clone(), "main".to_string(), false)
            .unwrap();

        let file_path = dir
            .path()
            .join("admin%2Fdb%2Flocal%2Fbranch%2Fmain.reindex.json");
        assert!(
            file_path.exists(),
            "reindex on a read-only engine must enqueue a reindex task file"
        );
        let body = std::fs::read_to_string(&file_path).unwrap();
        let task: index_handoff::IndexTask = serde_json::from_str(&body).unwrap();
        assert_eq!(task.kind, index_handoff::IndexTaskKind::Reindex);
        assert_eq!(task.path, path);
        assert_eq!(task.branch, "main");
        assert_eq!(task.requester, "api:index");
        assert!(
            transport.calls.lock().unwrap().is_empty(),
            "read-only engine must not receive engine calls for reindex"
        );
        assert!(
            registry.tasks.lock().unwrap().is_empty(),
            "no local branch task may be created on a read-only engine"
        );
    }

    #[test]
    fn test_duplicate_handoff_requests_collapse_to_one_file() {
        let dir = tempfile::tempdir().unwrap();
        let registry = IndexerRegistry::new();
        registry.set_transport(Arc::new(ReadOnlyTransport::new(dir.path().to_path_buf())));

        let path = "admin/db/local/branch/main".to_string();
        registry
            .notify(path.clone(), "main".to_string(), false, true)
            .unwrap();
        registry
            .notify(path.clone(), "main".to_string(), false, true)
            .unwrap();
        registry
            .reindex(path.clone(), "main".to_string(), false)
            .unwrap();
        registry
            .reindex(path.clone(), "main".to_string(), false)
            .unwrap();

        let files: Vec<_> = std::fs::read_dir(dir.path()).unwrap().flatten().collect();
        assert_eq!(
            files.len(),
            2,
            "index and reindex requests must collapse onto one file each"
        );
    }

    #[test]
    fn test_notify_on_read_only_engine_propagates_enqueue_failure() {
        let dir = tempfile::tempdir().unwrap();
        // A file where the task dir should be: create_dir_all inside
        // enqueue must fail, and the failure must reach the caller —
        // reporting success while dropping the request is not allowed.
        let blocker = dir.path().join("blocker");
        std::fs::write(&blocker, b"not a dir").unwrap();
        let registry = IndexerRegistry::new();
        registry.set_transport(Arc::new(ReadOnlyTransport::new(blocker)));

        let err = registry.notify(
            "admin/db/local/branch/main".to_string(),
            "main".to_string(),
            false,
            true,
        );
        assert!(err.is_err(), "a failed handoff write must propagate");
        assert!(
            registry.tasks.lock().unwrap().is_empty(),
            "no local branch task may be created on a read-only engine"
        );
    }

    #[test]
    fn test_notify_on_writable_engine_does_not_handoff() {
        let dir = tempfile::tempdir().unwrap();
        let registry = IndexerRegistry::new();
        registry.set_transport(Arc::new(WritableTransport {
            task_dir: dir.path().to_path_buf(),
        }));
        // Block try_spawn_next so no task actually runs.
        *registry.current_branch.lock().unwrap() = Some(BranchKey {
            path: "dummy".to_string(),
            branch: "dummy".to_string(),
        });

        let path = "admin/db/local/branch/main".to_string();
        registry
            .notify(path.clone(), "main".to_string(), false, true)
            .unwrap();

        assert_eq!(
            index_handoff::probe_task_file(dir.path(), &path),
            index_handoff::TaskFileState::Absent,
            "a writable engine must not produce handoff task files"
        );
        assert!(
            registry.tasks.lock().unwrap().contains_key(&BranchKey {
                path: path.clone(),
                branch: "main".to_string(),
            }),
            "a writable engine must schedule a local branch task"
        );
    }

    #[test]
    fn test_handoff_events_from_own_scans_do_not_wake_poller() {
        use notify::event::{AccessKind, AccessMode, EventKind, MetadataKind, ModifyKind};
        // The poller's claim_pending opens and reads the watched directory
        // on every scan — inotify reports that as Access(Open), and
        // strictatime mounts add atime Modify(Metadata). Waking on either
        // loops forever; the scan must never wake on events it emits itself.
        for kind in [
            EventKind::Access(AccessKind::Open(AccessMode::Any)),
            EventKind::Access(AccessKind::Read),
            EventKind::Access(AccessKind::Close(AccessMode::Write)),
            EventKind::Access(AccessKind::Other),
            EventKind::Modify(ModifyKind::Metadata(MetadataKind::Any)),
            EventKind::Modify(ModifyKind::Other),
            EventKind::Any,
            EventKind::Other,
        ] {
            let event = notify::Event::new(kind);
            assert!(
                !handoff_event_wakes(&event),
                "{:?} must not wake the poller",
                kind
            );
        }
    }

    #[test]
    fn test_handoff_task_file_mutations_wake_poller() {
        use notify::event::{
            CreateKind, DataChange, EventKind, ModifyKind, RemoveKind, RenameMode,
        };
        for kind in [
            EventKind::Create(CreateKind::File),
            EventKind::Create(CreateKind::Any),
            EventKind::Remove(RemoveKind::File),
            EventKind::Remove(RemoveKind::Any),
            EventKind::Modify(ModifyKind::Data(DataChange::Any)),
            EventKind::Modify(ModifyKind::Name(RenameMode::To)),
            EventKind::Modify(ModifyKind::Name(RenameMode::Both)),
            EventKind::Modify(ModifyKind::Any),
        ] {
            let event = notify::Event::new(kind);
            assert!(
                handoff_event_wakes(&event),
                "{:?} must wake the poller",
                kind
            );
        }
    }

    /// Engine transport returning a canned status for delete execution.
    struct StubTransport {
        status: u16,
        calls: StdMutex<Vec<String>>,
    }

    impl EngineTransport for StubTransport {
        fn execute<'a>(
            &'a self,
            req: EngineRequest,
        ) -> BoxFuture<'a, Result<EngineResponse, String>> {
            self.calls
                .lock()
                .unwrap()
                .push(format!("{} {}", req.method, req.path));
            let status = self.status;
            Box::pin(async move {
                Ok(EngineResponse {
                    status,
                    headers: HeaderMap::new(),
                    body: boxed_sync_stream(futures::stream::empty()),
                })
            })
        }

        fn as_any(&self) -> &dyn std::any::Any {
            self
        }
    }

    #[tokio::test]
    async fn test_execute_domain_delete_issues_engine_delete() {
        let transport: Arc<dyn EngineTransport> = Arc::new(StubTransport {
            status: 200,
            calls: StdMutex::new(Vec::new()),
        });
        execute_domain_delete(&transport, "admin/db").await.unwrap();
        let stub = transport.as_any().downcast_ref::<StubTransport>().unwrap();
        assert_eq!(
            stub.calls.lock().unwrap().as_slice(),
            ["DELETE /domain?domain=admin%2Fdb"]
        );
    }

    #[tokio::test]
    async fn test_execute_domain_delete_tolerates_404_and_fails_500() {
        let t404: Arc<dyn EngineTransport> = Arc::new(StubTransport {
            status: 404,
            calls: StdMutex::new(Vec::new()),
        });
        execute_domain_delete(&t404, "admin/db").await.unwrap();
        let t500: Arc<dyn EngineTransport> = Arc::new(StubTransport {
            status: 500,
            calls: StdMutex::new(Vec::new()),
        });
        assert!(execute_domain_delete(&t500, "admin/db").await.is_err());
    }
}
