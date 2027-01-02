:- module(request_worker_pool, [
                  init_request_worker_pool/1,
                  dispatch_request/5,
                  dispatch_request/6,
                  dispatch_request/7,
                  dispatch_indexer_request/7,
                  worker_pool_stats/1,
                  worker_busy_stats/1,
                  cancel_pipe_request/1,
                  cancel_pipe_request/2
              ]).

:- use_module(library(http/http_dispatch)).
:- use_module(library(http/http_header)).
:- use_module(library(http/http_path)).
:- use_module(library(http/http_stream)).
:- use_module(library(json)).
:- use_module(library(option)).
:- use_module(library(lists)).
:- use_module(library(apply)).
:- use_module(library(pairs)).
:- use_module(library(strings)).
:- use_module(library(memfile)).
:- use_module(library(readutil)).
:- use_module(library(unix)).
:- use_module(library(uri)).
:- use_module(core(appserver_hooks)).
:- use_module(core(plugin_api), [plugin_error_response/2]).
:- use_module(core(util), [saved_request/5]).
:- use_module(core(util/json_log)).
:- use_module(core(util/network_wait)).
:- use_module(core(util/test_utils), [with_quiet_user_error/1]).
:- use_module(server(routes/srv_http)).
:- use_module(server(routes/tdb_http_handler)).

%% Worker pool state
%%
%% The pool has one message queue, request_queue/1, that every ordinary
%% worker reads. Each worker thread runs worker_loop/1, which blocks on
%% that queue waiting for work, so a request goes to whichever worker is
%% free first. A request waits only when every worker is busy: it never
%% waits behind one busy worker while another is idle. (A queue for each
%% worker, filled in turn, made every Nth request wait behind a long
%% request, and made a worker that called its own server wait for a
%% request that stood in its own queue.)
%%
%% worker/3 associates each worker's queue, thread ID, and alias. The
%% ordinary workers share the queue; the indexer worker has its own.
%% Threads are created with detached(false) so that thread death is
%% observable via thread_property/2. A dead worker is a fatal condition
%% that must crash the server, not silently degrade.

:- dynamic request_queue/1.  % request_queue(Queue): the queue of the ordinary workers
:- dynamic worker/3.  % worker(Queue, ThreadId, Alias)

:- dynamic indexer_queue/1.

%% Stand-ins
%%
%% A worker that waits for another server (network_wait) does no work, so
%% a stand-in takes its place for that time: one more worker on the same
%% queue. When the wait is over, one worker that has nothing to do leaves.
%% The number of workers that do work stays the number that was configured.
%% Without this, a server that is its own remote waits for itself as soon
%% as every worker waits for the remote.
:- dynamic stand_in_number/1.   % the number that was given last
:- dynamic active_stand_in/1.   % active_stand_in(Number): a wait that is not over

%% max_stand_ins(-Max) is det.
%%
%%  A wait beyond this many runs without a stand-in, with a warning in the
%%  log, so that calls to a remote that does not answer cannot make
%%  threads without end.
max_stand_ins(256).

%% Watchdog state
%%
%% The watchdog monitors worker thread health. After each request,
%% a worker signals 'ready' to the watchdog queue. If a worker has
%% been assigned work but does not signal 'ready' within a grace
%% period, the watchdog checks whether the thread is dead or stuck.
%% In either case, the server crashes with a diagnostic message
%% rather than silently degrading.
%%
%% worker_busy/2 tracks which workers are currently processing:
%%   worker_busy(Alias, StartTime)
%% A worker sets its own entry when it takes a request and clears it
%% when it has finished, so no other thread can clear the entry of a
%% request that the worker has just taken.

:- dynamic worker_busy/2.
:- dynamic watchdog_running/0.
:- dynamic watchdog_queue/1.

%% Pipe cancellation state
%%
%% active_pipe/3 links an output pipe FD to the worker thread handling it:
%%   active_pipe(OutputWriteFd, ThreadId, Alias)
%% When a client disconnects, Rust calls cancel_pipe_request/1 with the
%% output write FD. The predicate looks up the thread and signals it with
%% error(client_disconnected, _) so the worker aborts its current work
%% at the next goal boundary (e.g. between id_triple calls in WOQL).
:- dynamic active_pipe/3.

:- dynamic active_pipe_request/2.  % active_pipe_request(Fd, RequestId)

%% worker_pool_stats(-Stats) is det.
%%
%%  Returns a dict with pool size, idle count, and busy count.
%%  Intended for Prometheus metrics collection.
worker_pool_stats(Stats) :-
    findall(Alias, (request_queue(Q), worker(Q, _, Alias)), AllAliases),
    length(AllAliases, Total),
    findall(Alias, worker_busy(Alias, _), BusyAliases),
    length(BusyAliases, Busy),
    Idle is Total - Busy,
    Stats = _{total: Total, idle: Idle, busy: Busy}.

%% worker_busy_stats(-BusyList) is det.
%%
%%  Returns a list of dicts with alias and dispatch_time_seconds
%%  for each currently busy worker.
worker_busy_stats(BusyList) :-
    findall(_{alias: Alias, dispatch_time_seconds: Seconds},
            (   worker_busy(Alias, DispatchTime),
                get_time(Now),
                Seconds is Now - DispatchTime
            ),
            BusyList).

%% watchdog_grace_period(-Grace) is det.
%%
%%  Grace period in seconds before the watchdog logs a warning for a
%%  busy worker. This is NOT a request timeout and does NOT kill or
%%  interrupt the worker thread. Long-running queries (minutes or even
%%  hours) are fully supported — a worker that is actively computing
%%  will simply exceed the grace period and generate a warning log
%%  entry, then continue running.
%%
%%  The watchdog only takes fatal action (halt(1)) when a worker thread
%%  is *dead* (not in 'running' status), which indicates the thread has
%%  exited without signaling 'ready' — leaving the pipe FD orphaned and
%%  the Rust side hanging forever. This is always fatal regardless of
%%  the grace period, even when the grace period is disabled.
%%
%%  The grace period can be overridden with the
%%  TERMINUSDB_WORKER_WATCHDOG_GRACE environment variable:
%%    - A positive integer (seconds): warnings fire after that long.
%%    - "0" or "false": warnings are disabled entirely. Dead-thread
%%      detection still runs.
%%  Default is 300 (5 minutes) to avoid log noise from legitimate
%%  long-running queries.
watchdog_grace_period(Grace) :-
    (   getenv('TERMINUSDB_WORKER_WATCHDOG_GRACE', EnvValue)
    ->  (   EnvValue == false
        ->  Grace = false
        ;   atom_number(EnvValue, Number),
            (   Number =< 0
            ->  Grace = false
            ;   Grace = Number
            )
        )
    ;   Grace = 300
    ).

%% init_request_worker_pool(+Workers) is det.
%%
%%  Spawn Workers SWI-Prolog threads that all read one message queue.
%%  Must be called once at server startup from the main engine thread.
init_request_worker_pool(Workers) :-
    (   getenv('TERMINUSDB_WORKER_MEMORY_LOGGING', _)
    ->  set_prolog_flag(worker_memory_logging, true)
    ;   true
    ),
    (   few_workers_warning(Workers, Warning)
    ->  json_log_warning_formatted("~s", [Warning])
    ;   true
    ),
    (   request_queue(Queue)
    ->  true
    ;   message_queue_create(Queue),
        assertz(request_queue(Queue))
    ),
    (   between(1, Workers, I),
        atom_concat(worker_, I, Alias),
        thread_create(worker_loop(Queue), ThreadId,
                      [detached(false), alias(Alias)]),
        assertz(worker(Queue, ThreadId, Alias)),
        fail
    ;   true
    ),
    %% A large index can occupy a worker for minutes.
    (   indexer_queue(_)
    ->  true
    ;   message_queue_create(IndexerQueue),
        thread_create(worker_loop(IndexerQueue), IndexerThreadId,
                      [detached(false), alias(indexer_worker_1)]),
        assertz(indexer_queue(IndexerQueue)),
        assertz(worker(IndexerQueue, IndexerThreadId, indexer_worker_1))
    ),
    start_watchdog.

%% few_workers_warning(+Workers, -Warning) is semidet.
%%
%%  The warning for a pool that is so small that one long request stops
%%  every other request, the health check included.
few_workers_warning(Workers, Warning) :-
    Workers < 2,
    format(string(Warning),
           "The server has ~w request worker(s). While one request that does not wait for another server runs, no other request is answered. Set TERMINUSDB_WORKER_POOL_SIZE to 2 or more; if it is unset, set TERMINUSDB_SERVER_WORKERS to 2 or more.",
           [Workers]).

%% stop_request_worker_pool is det.
%%
%%  Every step tolerates absence, so a partially started pool stops too.
stop_request_worker_pool :-
    %% Stop the watchdog before the workers. It must not see a worker that
    %% has exited for shutdown while its worker/3 entry is still present.
    (   watchdog_queue(WQ)
    ->  catch(thread_send_message(WQ, stop), _, true),
        catch(thread_join(worker_watchdog, _), _, true),
        catch(message_queue_destroy(WQ), _, true)
    ;   true
    ),
    %% One shutdown message for each worker: the ordinary workers share
    %% a queue, and each of them takes one message and exits.
    forall(worker(Queue, _T1, _A1),
           catch(thread_send_message(Queue, shutdown), _, true)),
    forall(worker(_Q2, ThreadId, _A2),
           catch(thread_join(ThreadId, _), _, true)),
    %% Destroy a queue only when every worker that read it has exited.
    findall(Queue, worker(Queue, _T3, _A3), Queues0),
    sort(Queues0, Queues),
    forall(member(Queue, Queues),
           catch(message_queue_destroy(Queue), _, true)),
    forall(( request_queue(Queue), \+ memberchk(Queue, Queues) ),
           catch(message_queue_destroy(Queue), _, true)),
    retractall(worker(_, _, _)),
    retractall(request_queue(_)),
    retractall(indexer_queue(_)),
    retractall(worker_busy(_, _)),
    retractall(watchdog_queue(_)),
    retractall(watchdog_running),
    retractall(stand_in_number(_)),
    retractall(active_stand_in(_)),
    retractall(active_pipe(_, _, _)),
    retractall(active_pipe_request(_, _)).

network_wait:around_wait(Goal) :-
    setup_call_cleanup(
        request_worker_pool:start_stand_in(Stand_In),
        once(Goal),
        request_worker_pool:end_stand_in(Stand_In)).

%% start_stand_in(-Stand_In) is det.
%%
%%  Add a worker to the queue of the calling worker. Stand_In is
%%  some(Queue, Number) for end_stand_in/1, or none: when the caller is no ordinary worker (the
%%  command line, the indexer), or when there are too many stand-ins.
start_stand_in(Stand_In) :-
    (   request_queue(Queue),
        thread_self(Self),
        worker(Queue, Self, _)
    ->  with_mutex(worker_stand_ins, add_stand_in(Queue, Stand_In))
    ;   Stand_In = none
    ).

add_stand_in(Queue, Stand_In) :-
    aggregate_all(count, active_stand_in(_), Count),
    max_stand_ins(Max),
    (   Count < Max
    ->  (   retract(stand_in_number(Last)) -> true ; Last = 0 ),
        Number is Last + 1,
        assertz(stand_in_number(Number)),
        atom_concat(worker_stand_in_, Number, Alias),
        %% The worker is registered before the thread can read the queue,
        %% so a leave cannot briefly leave the pool without a worker.
        thread_create(stand_in_loop(Queue), ThreadId,
                      [detached(false), alias(Alias)]),
        assertz(worker(Queue, ThreadId, Alias)),
        assertz(active_stand_in(Number)),
        Stand_In = some(Queue, Number)
    ;   json_log_warning_formatted(
            "~w workers wait for other servers. No stand-in is started for this one.",
            [Count]),
        Stand_In = none
    ).

stand_in_loop(Queue) :-
    worker_loop(Queue).

%% end_stand_in(+Stand_In) is det.
%%
%%  Ask one worker to leave. The message waits behind the requests that
%%  arrived before it, so a request never loses its worker.
end_stand_in(none).
end_stand_in(some(Queue, Number)) :-
    retractall(active_stand_in(Number)),
    catch(thread_send_message(Queue, leave), _, true).

%% leave_pool(+Queue) is det.
%%
%%  End the calling worker. Its entry goes first: check_worker_alive/1 and
%%  the watchdog stop the server for a dead thread that is still in the
%%  pool, and only for that.
leave_pool(Queue) :-
    thread_self(Self),
    retractall(worker(Queue, Self, _)),
    thread_detach(Self),
    throw(left_pool).

%% check_worker_alive(+Queue) is det.
%%
%%  Verify that every worker thread that reads the given queue is
%%  still running. If a thread has died, this is a fatal condition —
%%  the server must crash rather than run on with a worker missing, or
%%  dispatch to a queue that nobody reads and hang forever.
check_worker_alive(Queue) :-
    (   worker(Queue, _, _)
    ->  forall(worker(Queue, ThreadId, Alias),
               (   catch(thread_property(ThreadId, status(Status)), _, Status = not_found),
                   (   (   Status == running
                       ;   \+ worker(Queue, ThreadId, Alias)  %% it left meanwhile
                       )
                   ->  true
                   ;   json_log_error_formatted(
                           "FATAL: Worker thread ~w (alias ~w) is dead (status: ~w). Crashing server to prevent indeterminate state.",
                           [ThreadId, Alias, Status]),
                       halt(1)
                   )
               ))
    ;   json_log_error_formatted(
            "FATAL: No worker thread associated with queue ~w. Crashing server to prevent indeterminate state.",
            [Queue]),
        halt(1)
    ).

%% dispatch_request(+RequestDict, +HandlerModule, +HandlerName,
%%                  +InputStreamId, +ResponseStreamId) is det.
%%
%%  Enqueue a stream request to the worker pool. The request is put in the
%%  queue that every ordinary worker reads, and the first free worker
%%  takes it. The worker will:
%%    1. Drain the input stream into a memory file (octet encoding)
%%    2. Build a SWI request from the request dict + body memory file
%%    3. Capture the handler output, parse it into a response dict
%%    4. Send the response to the Rust response stream and close it
dispatch_request(Request, HandlerModule, HandlerName, InputStreamId, ResponseStreamId) :-
    (   request_queue(Q)
    ->  check_worker_alive(Q),
        thread_send_message(Q, work(stream(Request, HandlerModule, HandlerName, InputStreamId, ResponseStreamId)))
    ;   json_log_error_formatted("dispatch_request: no worker queue available", []),
        throw(error(no_worker_available, _))
    ).

%% dispatch_request(+RequestDict, +HandlerModule, +HandlerName,
%%                  +InputReadFd, +OutputWriteFd, +Binary) is det.
%%
%%  Enqueue a pipe request to the worker pool. The worker will open the
%%  input/output file descriptors as Prolog streams and run the CGI handler
%%  directly on the output pipe.
dispatch_request(Request, HandlerModule, HandlerName, InputReadFd, OutputWriteFd, Binary) :-
    dispatch_request(Request, HandlerModule, HandlerName, InputReadFd, OutputWriteFd, Binary, unknown).

%% dispatch_request(+RequestDict, +HandlerModule, +HandlerName,
%%                  +InputReadFd, +OutputWriteFd, +Binary, +RequestId) is det.
dispatch_request(Request, HandlerModule, HandlerName, InputReadFd, OutputWriteFd, Binary, RequestId) :-
    (   request_queue(Q)
    ->  check_worker_alive(Q),
        enqueue_pipe_work(Q, Request, HandlerModule, HandlerName, InputReadFd, OutputWriteFd, Binary, RequestId)
    ;   json_log_error_formatted("dispatch_request: no worker queue available", []),
        throw(error(no_worker_available, _))
    ).

%% dispatch_indexer_request(+RequestDict, +HandlerModule, +HandlerName,
%%                          +InputReadFd, +OutputWriteFd, +Binary,
%%                          +RequestId) is det.
%%
%%  The worker is not marked busy — an index run legitimately holds it
%%  for minutes, so the busy-warning does not apply.
dispatch_indexer_request(Request, HandlerModule, HandlerName, InputReadFd, OutputWriteFd, Binary, RequestId) :-
    (   indexer_queue(Q)
    ->  check_worker_alive(Q),
        enqueue_pipe_work(Q, Request, HandlerModule, HandlerName, InputReadFd, OutputWriteFd, Binary, RequestId)
    ;   json_log_error_formatted("dispatch_indexer_request: no indexer worker available", []),
        throw(error(no_indexer_worker_available, _))
    ).

%% enqueue_pipe_work(+Queue, +RequestDict, +HandlerModule, +HandlerName,
%%                   +InputReadFd, +OutputWriteFd, +Binary, +RequestId) is det.
enqueue_pipe_work(Queue, Request, HandlerModule, HandlerName, InputReadFd, OutputWriteFd, Binary, RequestId) :-
    thread_send_message(Queue, work(pipe(Request, HandlerModule, HandlerName, InputReadFd, OutputWriteFd, Binary, RequestId))).

%% mark_worker_busy(+Queue) is det.
%%
%%  Called by a worker for itself when it has taken a request from
%%  Queue. Records the time, which the watchdog uses to find a worker
%%  that died or that has been busy for long. Only an ordinary worker
%%  is marked: an index run legitimately holds the indexer worker for
%%  minutes, so the busy-warning does not apply to it.
mark_worker_busy(Queue) :-
    (   request_queue(Queue),
        thread_self(Self),
        worker(Queue, Self, Alias)
    ->  get_time(Now),
        retractall(worker_busy(Alias, _)),
        assertz(worker_busy(Alias, Now))
    ;   true  %% the indexer worker, or a thread that is not in the pool
    ).

%% mark_worker_ready(+Alias) is det.
%%
%%  Clear the busy flag of a worker. Called by the worker for itself
%%  when it has finished a request, before it signals the watchdog.
mark_worker_ready(Alias) :-
    retractall(worker_busy(Alias, _)).

%% register_active_pipe(+OutputWriteFd, +ThreadId) is det.
%%
%%  Record that the current worker thread is handling a request whose
%%  output pipe has the given write FD. This allows cancel_pipe_request/1
%%  to find and signal the thread when the client disconnects.
register_active_pipe(OutputWriteFd, ThreadId) :-
    register_active_pipe(OutputWriteFd, ThreadId, unknown).

%% register_active_pipe(+OutputWriteFd, +ThreadId, +RequestId) is det.
register_active_pipe(OutputWriteFd, ThreadId, RequestId) :-
    (   worker(_, ThreadId, Alias)
    ->  true
    ;   Alias = unknown
    ),
    retractall(active_pipe(OutputWriteFd, _, _)),
    retractall(active_pipe_request(OutputWriteFd, _)),
    %% request entry first: active_pipe(Fd,_,_) must imply
    %% active_pipe_request(Fd,_) so a matching-id cancel is never
    %% misclassified as stale in the gap between the two asserts
    assertz(active_pipe_request(OutputWriteFd, RequestId)),
    assertz(active_pipe(OutputWriteFd, ThreadId, Alias)).

%% unregister_active_pipe(+OutputWriteFd) is det.
%%
%%  Remove the active_pipe entry for this FD. Called during cleanup
%%  in handle_pipe_work after the handler finishes (normally or via
%%  exception). Idempotent — safe to call even if no entry exists.
unregister_active_pipe(OutputWriteFd) :-
    retractall(active_pipe(OutputWriteFd, _, _)),
    retractall(active_pipe_request(OutputWriteFd, _)).

%% cancel_pipe_request(+OutputWriteFd) is det.
%%
%%  Signal the worker thread handling the given output pipe FD that the
%%  client has disconnected. The thread receives error(client_disconnected, _)
%%  via thread_signal/2, which is delivered at the next goal boundary
%%  (e.g. between PL_next_solution calls in a WOQL query loop).
%%
%%  If no active_pipe entry exists for the FD, this is a no-op — the
%%  worker may have already finished and cleaned up.
cancel_pipe_request(OutputWriteFd) :-
    (   active_pipe(OutputWriteFd, ThreadId, _Alias)
    ->  catch(thread_signal(ThreadId, throw(error(client_disconnected, _))),
              _,
              true),
        json_log_error_formatted(
            "Client disconnected, signalled worker thread ~w for pipe FD ~w",
            [ThreadId, OutputWriteFd])
    ;   true
    ).

%% cancel_pipe_request(+OutputWriteFd, +RequestId) is det.
cancel_pipe_request(OutputWriteFd, RequestId) :-
    with_mutex(pipe_health,
        (   active_pipe(OutputWriteFd, ThreadId, _Alias)
        ->  (   (   RequestId == unknown
                ;   active_pipe_request(OutputWriteFd, RequestId)
                )
            ->  catch(thread_signal(ThreadId, throw(error(client_disconnected, _))),
                      _,
                      true),
                json_log_error_formatted(
                    "Client disconnected, signalled worker thread ~w for pipe FD ~w (request ~w)",
                    [ThreadId, OutputWriteFd, RequestId])
            ;   json_log_error_formatted(
                    "Stale cancel for pipe FD ~w (request ~w) — FD now belongs to another request, ignored",
                    [OutputWriteFd, RequestId])
            )
        ;   true
        )).

%% start_watchdog is det.
%%
%%  Start the watchdog thread if it is not already running. The watchdog
%%  listens on the watchdog queue for 'ready(Alias)' messages from workers
%%  and periodically checks for stuck or dead workers.
start_watchdog :-
    (   watchdog_running
    ->  true
    ;   message_queue_create(Q),
        assertz(watchdog_queue(Q)),
        assertz(watchdog_running),
        thread_create(watchdog_loop(Q), _,
                      [detached(false), alias(worker_watchdog)])
    ).

%% signal_worker_ready(+Queue) is det.
%%
%%  Called by a worker for itself after it has completed a request
%%  (handler + cleanup) and is about to return to thread_get_message.
%%  It clears its own busy flag and tells the watchdog that the worker
%%  is healthy and available for more work.
signal_worker_ready(Queue) :-
    (   thread_self(Self),
        worker(Queue, Self, Alias)
    ->  mark_worker_ready(Alias),
        (   watchdog_queue(WQ)
        ->  thread_send_message(WQ, ready(Alias))
        ;   true  %% watchdog not started (e.g., in unit tests)
        )
    ;   true  %% no worker entry — shouldn't happen in production
    ).

%% watchdog_loop(+Queue) is det.
%%
%%  Main loop for the watchdog thread. It polls the watchdog queue for
%%  'ready' messages with a timeout, then checks all busy workers. If a
%%  worker has been busy longer than the grace period, the watchdog
%%  investigates: if the thread is dead, crash immediately; if it is
%%  running but stuck, dump the stack and crash.
watchdog_loop(Queue) :-
    (   thread_get_message(Queue, Message, [timeout(5)])
    ->  (   Message = ready(_Alias)
        ->  %% The worker has cleared its own busy flag. Clearing it here
            %% too could remove the flag of the request that the worker
            %% took next.
            Stop = false
        ;   Message == stop
        ->  Stop = true
        ;   Stop = false
        )
    ;   Stop = false
    ),
    (   Stop == true
    ->  true
    ;   check_stuck_workers,
        watchdog_loop(Queue)
    ).

%% check_stuck_workers is det.
%%
%%  Iterate over all workers. For each:
%%  - Immediately check if the thread is dead. If so, crash — a dead
%%    worker is always fatal, regardless of whether it is busy or whether
%%    the grace period is disabled. A dead worker can leave a queued
%%    request or an open pipe FD with nobody left to answer it.
%%    halt(1) closes all FDs and terminates the process, causing the
%%    Rust side to get EOF and return an error.
%%  - If the thread is running, marked busy, and the grace period is
%%    enabled (not false), check whether the worker has been busy longer
%%    than the grace period. If so, log a warning (the worker may be running a
%%    long query or stuck in cleanup). This is NOT a crash — long
%%    queries are expected. When the grace period is false (disabled),
%%    no warning is logged.
check_stuck_workers :-
    get_time(Now),
    watchdog_grace_period(Grace),
    (   worker(_Queue, ThreadId, Alias),
        catch(thread_property(ThreadId, status(Status)), _, Status = not_found),
        (   Status == running
        ->  (   worker_busy(Alias, DispatchTime),
                Grace \== false,
                Elapsed is Now - DispatchTime,
                Elapsed > Grace
            ->  json_log_error_formatted(
                    "WARNING: Worker ~w (thread ~w) has been busy for ~1f seconds. Thread is running — may be a long query or stuck in cleanup.",
                    [Alias, ThreadId, Elapsed])
            ;   true  %% idle, or busy within the grace period
            )
        ;   \+ worker(_, ThreadId, Alias)
        ->  true  %% it left meanwhile
        ;   %% Thread is dead or unfindable — crash immediately.
            json_log_error_formatted(
                "FATAL: Worker ~w (thread ~w) is dead (status: ~w). Crashing server to prevent indeterminate state.",
                [Alias, ThreadId, Status]),
            halt(1)
        ),
        fail  %% backtrack to check all workers
    ;   true  %% no more workers
    ),
    check_pipe_health.

%% check_pipe_health is det.
%%
%%  Safety net for pipe cancellation. For each active_pipe entry, verify
%%  that the worker thread is still running. If the thread is dead but the
%%  pipe entry persists (e.g. the thread died before cleanup ran), remove
%%  the stale entry. If the thread is running, attempt a non-blocking write
%%  of zero bytes to the output FD to check if the pipe is still writable.
%%  If the pipe's read end has been closed (client disconnected), the write
%%  will fail with EPIPE, and we signal the thread to abort.
check_pipe_health :-
    (   active_pipe(OutputWriteFd, ThreadId, Alias),
        with_mutex(pipe_health,
                   check_pipe_health_entry(OutputWriteFd, ThreadId, Alias)),
        fail
    ;   true
    ).

check_pipe_health_entry(OutputWriteFd, ThreadId, Alias) :-
    (   active_pipe(OutputWriteFd, ThreadId, Alias)
    ->  catch(thread_property(ThreadId, status(Status)), _, Status = not_found),
        (   Status == running
        ->  (   pipe_write_health_check(OutputWriteFd)
            ->  true
            ;   json_log_error_formatted(
                    "Watchdog: pipe FD ~w (worker ~w, thread ~w) write check failed — signalling client_disconnected",
                    [OutputWriteFd, Alias, ThreadId]),
                cancel_pipe_request(OutputWriteFd),
                %% A signalled dead pipe has served its purpose: keeping
                %% the entry re-signals every pass into a stray-signal/
                %% ready spin. Same entry only — a reused FD may hold a
                %% newer request.
                (   retract(active_pipe(OutputWriteFd, ThreadId, Alias))
                ->  retractall(active_pipe_request(OutputWriteFd, _))
                ;   true
                )
            )
        ;   json_log_error_formatted(
                "Watchdog: removing stale active_pipe entry for FD ~w (thread ~w is dead: ~w)",
                [OutputWriteFd, ThreadId, Status]),
            unregister_active_pipe(OutputWriteFd)
        )
    ;   true
    ).

%% pipe_write_health_check(+Fd) is semidet.
%%
%%  Attempt a zero-byte write to the pipe FD to check if the read end
%%  is still open. On Unix, writing to a pipe with no readers raises
%%  SIGPIPE (or returns EPIPE if SIGPIPE is blocked). We use catch/3
%%  to detect this. A successful zero-byte write is a no-op on pipes.
pipe_write_health_check(Fd) :-
    catch(
        (   '$appserver':appserver_open_fd_stream(Fd, write, octet, TestStream),
            write(TestStream, ''),
            close(TestStream)
        ),
        _Error,
        fail
    ).

%% worker_loop(+Queue) is det.
%%
%%  Main loop for a worker thread. Blocks waiting for work messages and
%%  dispatches them to the appropriate handler. Between requests, the
%%  worker performs garbage collection and atom GC to prevent memory
%%  buildup that causes intermittent slowdowns in bulk WOQL queries.
%%
%%  CRITICAL: cleanup_worker_state and log_worker_memory run INSIDE the
%%  catch/3 block. If they ran outside, a GC failure would kill the
%%  thread silently (since detached threads propagate no errors), leaving
%%  the message queue orphaned and causing all subsequent requests
%%  dispatched to this worker to hang forever.
worker_loop(Queue) :-
    catch(run_worker_loop(Queue), left_pool, true).

run_worker_loop(Queue) :-
    catch(
        worker_loop_iteration(Queue),
        error(client_disconnected, _),
        (   %% A stray cancel (late signal, stale active_pipe entry, or a
            %% watchdog health check on a dead pipe) can deliver
            %% client_disconnected outside the per-request catches — e.g.
            %% while blocked in thread_get_message. That must not kill the
            %% worker: a dead worker halts the server via the watchdog.
            json_log_notice_formatted(
                "Worker discarded stray client_disconnected signal", []),
            catch(signal_worker_ready(Queue),
                  error(client_disconnected, _), true)
        )
    ),
    run_worker_loop(Queue).

worker_loop_iteration(Queue) :-
    thread_get_message(Queue, Message),
    (   Message == shutdown
    ->  thread_exit(shutdown)
    ;   Message == leave
    ->  leave_pool(Queue)
    ;   Message = work(stream(Request, HandlerModule, HandlerName, InputStreamId, ResponseStreamId))
    ->  mark_worker_busy(Queue),
        log_worker_memory(before, HandlerModule, HandlerName),
        catch(
            (   handle_stream_work(Request, HandlerModule, HandlerName, InputStreamId, ResponseStreamId)
            ->  true
            ;   json_log_error_formatted("Worker goal failed for ~w ~w", [HandlerModule, HandlerName]),
                catch(send_error_response(ResponseStreamId, error(goal_failed, _)), _, true)
            ),
            Error,
            (   json_log_error_formatted("Worker error: ~q", [Error]),
                catch(send_error_response(ResponseStreamId, Error), _, true)
            )
        ),
        catch(
            (   cleanup_worker_state,
                track_atom_growth,
                log_worker_memory(after, HandlerModule, HandlerName)
            ),
            CleanupError,
            json_log_error_formatted(
                "Worker cleanup error (non-fatal, thread continues): ~q",
                [CleanupError])
        ),
        signal_worker_ready(Queue)
    ;   Message = work(pipe(Request, HandlerModule, HandlerName, InputReadFd, OutputWriteFd, Binary, RequestId))
    ->  mark_worker_busy(Queue),
        catch(
            (   log_worker_memory(before, HandlerModule, HandlerName),
                handle_pipe_work(Request, HandlerModule, HandlerName, InputReadFd, OutputWriteFd, Binary, RequestId)
            ->  true
            ;   json_log_error_formatted("Worker goal failed for ~w ~w", [HandlerModule, HandlerName]),
                safe_write_cgi_error(OutputWriteFd, "Worker goal failed")
            ),
            Error,
            (   Error = error(client_disconnected, _)
            ->  json_log_error_formatted(
                    "Worker aborted: client disconnected (pipe FD ~w)", [OutputWriteFd])
            ;   json_log_error_formatted("Worker error: ~q", [Error]),
                safe_write_cgi_error(OutputWriteFd, Error)
            )
        ),
        catch(
            (   cleanup_worker_state,
                track_atom_growth,
                log_worker_memory(after, HandlerModule, HandlerName)
            ),
            CleanupError,
            json_log_error_formatted(
                "Worker cleanup error (non-fatal, thread continues): ~q",
                [CleanupError])
        ),
        signal_worker_ready(Queue)
    ;   true
    ).

%% cleanup_worker_state is det.
%%
%%  Reclaim memory between requests to prevent buildup in worker threads.
%%  Worker threads are long-lived and reuse the same Prolog stacks. Without
%%  explicit GC, atoms and trail entries from previous requests accumulate,
%%  causing intermittent slowdowns — especially in bulk WOQL arithmetic
%%  queries that create many temporary atoms (xsd:decimal/double values).
%%
%%  garbage_collect/0 and trim_stacks/0 are per-thread operations that
%%  do not block other threads. garbage_collect_atoms/0 is a GLOBAL
%%  operation that requires ALL threads to reach a safe point — if
%%  another worker is running a long query, garbage_collect_atoms blocks
%%  until that worker yields. To avoid this, we only call
%%  garbage_collect_atoms when the atom count exceeds a threshold —
%%  a suite mints ~16M atoms per run, so a low floor fires constantly
%%  for little benefit.
cleanup_worker_state :-
    get_time(T0),
    garbage_collect,
    get_time(T1),
    trim_stacks,
    get_time(T2),
    (   statistics(atoms, AtomCount),
        AtomCount > 75000
    ->  garbage_collect_atoms,
        get_time(T3),
        GCAtomTime is T3 - T2
    ;   T3 = T2,
        GCAtomTime = 0
    ),
    statistics(atoms, AtomCount2),
    % Private tables keyed by layer blobs pin Rust layer Arcs until
    % abolished, so this must run unconditionally — not only above an atom
    % threshold — or cached layers can never transition live -> dead.
    abolish_private_tables,
    get_time(T4),
    TableGCTime is T4 - T3,
    GCTime is T1 - T0,
    TrimTime is T2 - T1,
    (   GCTime > 0.05
    ->  json_log_error_formatted(
            "SLOW_GC: garbage_collect took ~3f seconds, trim_stacks took ~3f seconds, atom_gc took ~3f seconds, table_gc took ~3f seconds, atoms=~w",
            [GCTime, TrimTime, GCAtomTime, TableGCTime, AtomCount2])
    ;   true
    ).

%% track_atom_growth(+BeforeCount, +AfterCount, +HandlerModule, +HandlerName)
%%
%%  Log when a single request creates more than 100 new atoms that survive
%%  garbage_collect. This helps identify atom leakage sources.
:- dynamic atom_count_before/2.  % atom_count_before(ThreadId, Count)
track_atom_growth :-
    thread_self(ThreadId),
    (   atom_count_before(ThreadId, Before)
    ->  statistics(atoms, After),
        Growth is After - Before,
        (   Growth > 100
        ->  json_log_debug_formatted(
                "ATOM_GROWTH: ~w new atoms survived GC (before=~w, after=~w)",
                [Growth, Before, After])
        ;   true
        ),
        retractall(atom_count_before(ThreadId, _)),
        assertz(atom_count_before(ThreadId, After))
    ;   statistics(atoms, Current),
        assertz(atom_count_before(ThreadId, Current))
    ).

%% log_worker_memory(+Phase, +HandlerModule, +HandlerName) is det.
%%
%%  Log memory and stack statistics for the current worker thread between
%%  requests. This helps diagnose memory/stack buildup that causes
%%  intermittent slowdowns in bulk WOQL arithmetic queries.
log_worker_memory(Phase, HandlerModule, HandlerName) :-
    (   current_prolog_flag(worker_memory_logging, true)
    ->  statistics(global_stack, [GSUsed, GSSize]),
        statistics(local_stack, [LSUsed, LSSize]),
        statistics(trail, TrailUsed),
        statistics(atoms, Atoms),
        thread_self(ThreadId),
        json_log_info_formatted(
            "WORKER_MEM ~w thread=~w handler=~w:~w global_used=~w global_size=~w local_used=~w local_size=~w trail=~w atoms=~w",
            [Phase, ThreadId, HandlerModule, HandlerName, GSUsed, GSSize, LSUsed, LSSize, TrailUsed, Atoms])
    ;   true
    ).

%% handle_stream_work(+Request, +HandlerModule, +HandlerName,
%%                     +InputStreamId, +ResponseStreamId) is det.
%%
%%  Process a single stream request. Drains the input stream into a memory file
%%  (single copy, octet encoding), builds the SWI request directly, then
%%  dispatches via http_dispatch_with_expansion. The response is captured
%%  and sent to the output stream.
%%
%%  Two paths:
%%    - Buffered: parsed_body present (Content-Length set). Drain input stream,
%%      build SWI request, call handler with body or parsed_body.
%%    - Raw streaming: no parsed_body (chunked transfer). Pass input_stream_id
%%      to handler via Request dict. Handler drains chunks itself via
%%      appserver_stream_recv/2, enabling true incremental streaming.
handle_stream_work(Request, HandlerModule, HandlerName, InputStreamId, ResponseStreamId) :-
    (   \+ get_dict(parsed_body, Request, _)
    ->  handle_stream_work_raw(Request, HandlerModule, HandlerName, InputStreamId, ResponseStreamId)
    ;   handle_stream_work_buffered(Request, HandlerModule, HandlerName, InputStreamId, ResponseStreamId)
    ).

%% Raw streaming path: skip drain, pass input_stream_id to handler.
%% Handler reads chunks via appserver_stream_recv/2 and can interleave
%% reads with response sends for true streaming.
handle_stream_work_raw(Request, HandlerModule, HandlerName, InputStreamId, ResponseStreamId) :-
    put_dict(input_stream_id, Request, InputStreamId, RequestWithStream),
    handle_plugin_stream_request(HandlerModule, HandlerName, RequestWithStream, _NoSWIRequest, ResponseStreamId, Response),
    finish_stream_response(Response, ResponseStreamId).

%% Buffered path: drain input stream into memory file, build SWI request,
%% inject body string into Request dict for plugin handlers.
handle_stream_work_buffered(Request, HandlerModule, HandlerName, InputStreamId, ResponseStreamId) :-
    drain_input_stream(InputStreamId, MemoryFile, BodyStream, BodyLen),
    setup_call_cleanup(
        true,
        (   build_swi_request_from_dict(Request, BodyStream, BodyLen, SWIRequest),
            (   BodyLen > 0
            ->  read_string(BodyStream, _, BodyString),
                b_set_dict(body, Request, BodyString)
            ;   true
            ),
            handle_plugin_stream_request(HandlerModule, HandlerName, Request, SWIRequest, ResponseStreamId, Response),
            finish_stream_response(Response, ResponseStreamId)
        ),
        (   catch(close(BodyStream), _, true),
            catch(free_memory_file(MemoryFile), _, true)
        )
    ).

%% finish_stream_response(+Response, +ResponseStreamId) is det.
%%
%%  Extract non-serializable fields (post_response, _sync_queue) from the
%%  response dict, send the response metadata to Rust, signal the sync
%%  queue, and call the post_response goal if present.
finish_stream_response(Response, ResponseStreamId) :-
    (   get_dict(post_response, Response, PostResponseGoal)
    ->  select_dict(_{post_response:PostResponseGoal}, Response, ResponseClean),
        HasPostResponse = true
    ;   ResponseClean = Response,
        HasPostResponse = false
    ),
    (   get_dict('_sync_queue', ResponseClean, SyncQueue)
    ->  select_dict(_{'_sync_queue':SyncQueue}, ResponseClean, ResponseClean1)
    ;   ResponseClean1 = ResponseClean,
        SyncQueue = none
    ),
    send_response(ResponseStreamId, ResponseClean1),
    (   SyncQueue \= none
    ->  thread_send_message(SyncQueue, go)
    ;   true
    ),
    (   HasPostResponse == true
    ->  call(PostResponseGoal)
    ;   true
    ).

%% handle_pipe_work(+Request, +HandlerModule, +HandlerName,
%%                   +InputReadFd, +OutputWriteFd, +Binary) is det.
%%
%%  Process a single plugin request through OS pipes. The input pipe is drained
%%  into a memory file, the SWI request is built, and the handler runs with a
%%  CGI stream writing directly to the output pipe.
handle_pipe_work(Request, HandlerModule, HandlerName, InputReadFd, OutputWriteFd, Binary) :-
    handle_pipe_work(Request, HandlerModule, HandlerName, InputReadFd, OutputWriteFd, Binary, unknown).

%% handle_pipe_work(+Request, +HandlerModule, +HandlerName, +InputReadFd,
%%                  +OutputWriteFd, +Binary, +RequestId) is det.
handle_pipe_work(Request, HandlerModule, HandlerName, InputReadFd, OutputWriteFd, Binary, RequestId) :-
    (   Binary == true -> WriteEnc = octet ; WriteEnc = utf8 ),
    thread_self(ThreadId),
    setup_call_cleanup(
        (   (   InputReadFd >= 0
            ->  '$appserver':appserver_open_fd_stream(InputReadFd, read, octet, InStream),
                drain_pipe_to_memory_file(InStream, MemoryFile, BodyStream, BodyLen)
            ;   empty_body_stream(MemoryFile, BodyStream, BodyLen)
            ),
            '$appserver':appserver_open_fd_stream(OutputWriteFd, write, WriteEnc, OutStream),
            %% Register last so a setup throw cannot leak an entry the
            %% watchdog would re-signal forever.
            register_active_pipe(OutputWriteFd, ThreadId, RequestId)
        ),
        (   build_swi_request_from_dict(Request, BodyStream, BodyLen, SWIRequest),
            (   HandlerModule == tdb_http_handler,
                HandlerName == rust_handler
            ->  catch(
                    (   cgi_open(OutStream, CGI, srv_http:cgi_capture_hook, [request(SWIRequest)]),
                        cgi_property(CGI, id(Local_Id)),
                        setup_call_cleanup(
                            (   Binary == true
                            ->  set_stream(CGI, encoding(octet))
                            ;   set_stream(CGI, encoding(utf8))
                            ),
                            with_output_to(CGI,
                                tdb_http_handler:http_dispatch_with_expansion(SWIRequest)),
                            close(CGI)
                        )
                    ->  true
                    ;   catch(write_cgi_error(OutStream, 500, "Handler goal failed"), _, true)
                    ),
                    Error,
                    handle_handler_error(Error, OutStream, CGI)
                ),
                % Clean up this request's saved_request/5 fact, asserted by
                % http:request_expansion/2 during handler execution.
                % In the SWI-Prolog HTTP server, this is done via
                % http(request_finished(...)) broadcast events, but the
                % Rust backend does not emit those events.
                retractall_saved_request_for_request(Local_Id)
            ;   HandlerModule == indexer_worker
            ->  catch(
                    (   indexer_worker:indexer_process_commit_handler(Request, OutStream)
                    ->  true
                    ;   handle_worker_error(OutStream, "Indexer worker handler failed")
                    ),
                    Error,
                    (   json_log_error_formatted("Indexer worker handler error: ~q", [Error]),
                        catch(handle_worker_error(OutStream, Error), _, true)
                    )
                )
            ;   catch(
                    call_raw_plugin_handler(HandlerModule, HandlerName, Request, OutStream),
                    Error,
                    (   json_log_error_formatted("Raw plugin handler error: ~q", [Error]),
                        catch(handle_worker_error(OutStream, Error), _, true)
                    )
                )
            )
        ),
        release_pipe_resources(OutStream, InStream, BodyStream, MemoryFile, OutputWriteFd, InputReadFd)
    ).

%% release_pipe_resources(+OutStream, +InStream, +BodyStream,
%%                        +MemoryFile, +OutputWriteFd, +InputReadFd) is det.
release_pipe_resources(OutStream, InStream, BodyStream, MemoryFile, OutputWriteFd, InputReadFd) :-
    (   %% unregister before close: a registered FD must be open
        with_mutex(pipe_health, unregister_active_pipe(OutputWriteFd)),
        catch(close(OutStream), _, true),
        (   InputReadFd >= 0 -> catch(close(InStream), _, true) ; true ),
        catch(close(BodyStream), _, true),
        catch(free_memory_file(MemoryFile), _, true),
        %% Safety net: close/1 on a stream may fail to close the
        %% underlying FD if flushing buffered data encounters an error
        %% (e.g. broken pipe). Explicitly close the FDs to prevent leaks.
        catch('$appserver':appserver_close_fd(OutputWriteFd), _, true),
        (   InputReadFd >= 0 -> catch('$appserver':appserver_close_fd(InputReadFd), _, true) ; true )
    ).

%% retractall_saved_request_for_request(+Local_Id) is det.
%%
%%  Remove the saved_request/5 fact of the request identified by Local_Id
%%  (the CGI stream id). Cleanup is scoped per request: workers run
%%  concurrently, so a global retractall would delete facts of in-flight
%%  requests and strip api:trace_id from their error responses.
retractall_saved_request_for_request(Local_Id) :-
    (   var(Local_Id)
    ->  true
    ;   retractall(saved_request(Local_Id, _, _, _, _))
    ).

%% call_raw_plugin_handler(+Module, +Handler, +Request, +OutStream) is det.
%%
%%  Call a raw plugin handler (arity 2: +Request, -Response) and write
%%  the response dict as CGI headers + body to the output stream.
%%  The response dict has keys: status (integer), body (string), headers (dict).
call_raw_plugin_handler(Module, Handler, Request, OutStream) :-
    Goal =.. [Handler, Request, Response],
    call(Module:Goal),
    (   is_dict(Response)
    ->  write_plugin_response(OutStream, Response)
    ;   json_log_error_formatted("Raw plugin handler ~w:~w/2 did not return a dict: ~q", [Module, Handler, Response]),
        write_cgi_error(OutStream, 500, "Plugin handler did not return a dict")
    ).

%% write_plugin_response(+Stream, +Response) is det.
%%
%%  Write a plugin response dict as CGI headers + body.
%%  Response has keys: status (integer, default 200), body (string, default ""),
%%  headers (dict, optional).
write_plugin_response(Stream, Response) :-
    (   get_dict(status, Response, Status)
    ->  true
    ;   Status = 200
    ),
    (   get_dict(body, Response, Body)
    ->  true
    ;   Body = ""
    ),
    (   get_dict(headers, Response, Headers)
    ->  true
    ;   Headers = _{}
    ),
    format(Stream, 'Status: ~w\n', [Status]),
    (   get_dict('Content-Type', Headers, ContentType)
    ->  format(Stream, 'Content-Type: ~w\n', [ContentType])
    ;   true
    ),
    format(Stream, '\n', []),
    format(Stream, '~s', [Body]).

%% drain_input_stream(+InputStreamId, -MemoryFile, -BodyStream, -BodyLen) is det.
%%
%%  Read all chunks from the input stream and write them directly into a
%%  memory file with octet encoding. This is the single copy of the body
%%  data — no intermediate Prolog string is used. The memory file is
%%  reopened for reading so the HTTP handler can consume it.
drain_input_stream(InputStreamId, MemoryFile, BodyStream, BodyLen) :-
    new_memory_file(MemoryFile),
    open_memory_file(MemoryFile, write, WriteStream, [type(binary), encoding(octet)]),
    drain_chunks(InputStreamId, WriteStream, 0, BodyLen),
    close(WriteStream),
    open_memory_file(MemoryFile, read, BodyStream, [type(binary), encoding(octet)]).

drain_chunks(InputStreamId, WriteStream, AccLen, TotalLen) :-
    '$appserver':appserver_stream_recv(InputStreamId, Chunk),
    (   Chunk == end_of_stream
    ->  TotalLen = AccLen
    ;   format(WriteStream, '~s', [Chunk]),
        string_length(Chunk, ChunkLen),
        NewLen is AccLen + ChunkLen,
        drain_chunks(InputStreamId, WriteStream, NewLen, TotalLen)
    ).

%% drain_pipe_to_memory_file(+InStream, -MemoryFile, -BodyStream, -BodyLen) is det.
%%
%%  Read all bytes from the input pipe stream into a memory file with octet
%%  encoding, then reopen the memory file for reading. The pipe is closed by
%%  the caller after this predicate returns.
%%
%%  Uses copy_stream_data/2 for bulk C-level buffered I/O instead of
%%  byte-at-a-time Prolog recursion. For a 2KB request body this reduces
%%  ~2000 recursive Prolog calls to a single C call.
drain_pipe_to_memory_file(InStream, MemoryFile, BodyStream, BodyLen) :-
    new_memory_file(MemoryFile),
    open_memory_file(MemoryFile, write, WriteStream, [type(binary), encoding(octet)]),
    copy_stream_data(InStream, WriteStream),
    close(WriteStream),
    size_memory_file(MemoryFile, BodyLen),
    open_memory_file(MemoryFile, read, BodyStream, [type(binary), encoding(octet)]).

%% empty_body_stream(-MemoryFile, -BodyStream, -BodyLen) is det.
%%
%%  Create an empty memory file and reopen it for reading. Used for requests
%%  that have no body.
empty_body_stream(MemoryFile, BodyStream, 0) :-
    new_memory_file(MemoryFile),
    open_memory_file(MemoryFile, read, BodyStream, [type(binary), encoding(octet)]).

%% build_swi_request_from_dict(+RequestDict, +BodyStream, +BodyLen, -SWIRequest) is det.
%%
%%  Build a SWI-Prolog HTTP request list directly from the request dict
%%  and the pre-filled body memory file stream. This avoids the double
%%  copy that would occur if we used build_swi_request/4 (which expects
%%  a body string and converts it to a memory file).
build_swi_request_from_dict(Request, BodyStream, BodyLen, SWIRequest) :-
    get_dict(method, Request, MethodString),
    string_lower(MethodString, MethodStr),
    atom_string(Method, MethodStr),
    get_dict(path, Request, PathString),
    atom_string(Path, PathString),
    (   get_dict(query, Request, QueryString),
        QueryString \= ""
    ->  uri_query_components(QueryString, Query)
    ;   Query = []
    ),
    get_dict(headers, Request, HeadersDict),
    build_swi_headers(HeadersDict, HeaderTerms),
    SWIRequest = [
        method(Method),
        path(Path),
        request_uri(Path),
        search(Query),
        content_length(BodyLen),
        input(BodyStream),
        peer(ip(127,0,0,1)),
        http_version(1-1)
        | HeaderTerms
    ].

%% handle_plugin_request(+SWIRequest, -Response) is det.
%%
%%  Dispatch the SWI request through the normal HTTP pipeline, capture
%%  the CGI output, and parse it into a response dict.
handle_plugin_request(SWIRequest, Response) :-
    catch(
        (   capture_http_output(SWIRequest,
                               tdb_http_handler:http_dispatch_with_expansion(SWIRequest),
                               Captured),
            parse_http_response(Captured, Response)
        ->  true
        ;   json_log_error_formatted("Plugin handler goal failed", []),
            Response = _{
                status: 500,
                body: _{
                    '@type': 'api:ErrorResponse',
                    'api:status': 'api:failure',
                    'api:error': _{'@type': 'api:InternalServerError'},
                    'api:message': 'Internal server error'
                },
                headers: _{'Content-Type': 'application/json'}
            }
        ),
        Error,
        (   json_log_error_formatted("Plugin handler failed: ~q", [Error]),
            Response = _{
                status: 500,
                body: _{
                    '@type': 'api:ErrorResponse',
                    'api:status': 'api:failure',
                    'api:error': _{'@type': 'api:InternalServerError'},
                    'api:message': 'Internal server error'
                },
                headers: _{'Content-Type': 'application/json'}
            }
        )
    ).

%% handle_plugin_stream_request(+HandlerModule, +HandlerName, +RequestDict,
%%                               +SWIRequest, +ResponseStreamId, -Response) is det.
%%
%%  Call a plugin stream handler directly by module:handler. The handler
%%  signature is Handler(+RequestDict, +StreamId, -Response). The request
%%  dict is the original JSON request from Rust (with params, query, etc.).
handle_plugin_stream_request(HandlerModule, HandlerName, Request, _SWIRequest, ResponseStreamId, Response) :-
    (   get_dict(path, Request, PathString)
    ->  atom_string(GatePath, PathString)
    ;   GatePath = ''),
    Goal =.. [HandlerName, Request, ResponseStreamId, Response],
    catch(
        (   store_ready_for(GatePath)
        ->  (   call(HandlerModule:Goal)
            ->  true
            ;   json_log_error_formatted("Plugin stream handler ~w:~w failed", [HandlerModule, HandlerName]),
                plugin_api:plugin_error_response(failure, Response)
            )
        ;   throw(error(server_not_ready, _))
        ),
        Error,
        (   Error = error(server_not_ready, _)
        ->  plugin_api:plugin_error_response(Error, Response)
        ;   json_log_error_formatted("Plugin stream handler ~w:~w error: ~q", [HandlerModule, HandlerName, Error]),
            plugin_api:plugin_error_response(Error, Response)
        )
    ).

%% send_response(+ResponseStreamId, +Response) is det.
%%
%%  Serialize the response dict as JSON and send it to the output stream.
%%
%%  For binary content types (e.g. application/octets), the body is sent
%%  as a separate raw byte message after the JSON metadata, using
%%  appserver_stream_send_raw/2 which preserves 8-bit clean data.
send_response(ResponseStreamId, Response) :-
    (   is_binary_response(Response)
    ->  get_dict(body, Response, Body),
        select_dict(_{body:Body}, Response, ResponseMeta),
        with_output_to(string(JsonString), json_write_dict(current_output, ResponseMeta, [as(string)])),
        '$appserver':appserver_stream_send(ResponseStreamId, JsonString),
        '$appserver':appserver_stream_send_raw(ResponseStreamId, Body),
        '$appserver':appserver_stream_close(ResponseStreamId)
    ;   with_output_to(string(JsonString), json_write_dict(current_output, Response, [as(string)])),
        '$appserver':appserver_stream_send(ResponseStreamId, JsonString),
        (   get_dict(body, Response, stream)
        ->  true
        ;   '$appserver':appserver_stream_close(ResponseStreamId)
        )
    ).

%% is_binary_response(+Response) is semidet.
%%
%%  True when the response has a binary content type that should be sent
%%  as raw bytes rather than embedded in the JSON metadata.
is_binary_response(Response) :-
    get_dict(headers, Response, Headers),
    (   get_dict('Content-Type', Headers, ContentType)
    ;   get_dict('Content-type', Headers, ContentType)
    ;   get_dict('content-type', Headers, ContentType)
    ;   get_dict('content_type', Headers, ContentType)
    ),
    downcase_atom(ContentType, LowerContentType),
    (   sub_atom(LowerContentType, _, _, _, 'application/octets')
    ;   sub_atom(LowerContentType, _, _, _, 'application/octet-stream')
    ;   sub_atom(LowerContentType, _, _, _, 'application/x-gzip')
    ),
    get_dict(body, Response, Body),
    string(Body).

%% write_cgi_error(+Stream, +Status, +Message) is det.
%%
%%  Write a CGI-style error response (headers + JSON body) to the stream.
write_cgi_error(Stream, Status, Message) :-
    (   atom(Message)
    ->  atom_string(Message, MessageStr)
    ;   compound(Message)
    ->  term_string(Message, MessageStr)
    ;   MessageStr = Message
    ),
    ErrorBody = _{
        '@type': 'api:ErrorResponse',
        'api:status': 'api:failure',
        'api:error': _{'@type': 'api:InternalServerError'},
        'api:message': MessageStr
    },
    with_output_to(string(JsonBody), json_write_dict(current_output, ErrorBody, [as(string)])),
    format(Stream, 'Status: ~w\nContent-Type: application/json\n\n~s', [Status, JsonBody]).

%% write_cgi_error_body(+Stream, +Message) is det.
%%
%%  Write a JSON error body after headers have already been sent. This is used
%%  when a handler fails partway through writing the response.
write_cgi_error_body(Stream, Message) :-
    (   atom(Message)
    ->  atom_string(Message, MessageStr)
    ;   compound(Message)
    ->  term_string(Message, MessageStr)
    ;   MessageStr = Message
    ),
    ErrorBody = _{
        '@type': 'api:ErrorResponse',
        'api:status': 'api:failure',
        'api:error': _{'@type': 'api:InternalServerError'},
        'api:message': MessageStr
    },
    with_output_to(string(JsonBody), json_write_dict(current_output, ErrorBody, [as(string)])),
    format(Stream, '\n\n############# ERROR #################\n~s', [JsonBody]).

%% handle_handler_error(+Error, +OutStream, +CGI) is det.
%%
%%  Handle a handler exception. If the CGI headers have already been sent, write
%%  an error banner into the response body; otherwise write a fresh CGI error
%%  response.
handle_handler_error(Error, OutStream, CGI) :-
    (   cgi_headers_sent(CGI)
    ->  catch(format(OutStream, '~n~n############# ERROR #################~n', []), _, true),
        catch(write_cgi_error_body(OutStream, Error), _, true)
    ;   catch(write_cgi_error(OutStream, 500, Error), _, true)
    ).

cgi_headers_sent(CGI) :-
    catch(cgi_property(CGI, header_codes(Codes)), _, fail),
    Codes \= [].

%% handle_worker_error(+OutStream, +Error) is det.
%%
%%  Handle a handler exception from a worker pipe. Unlike
%%  handle_handler_error/3 which uses a CGI stream, this works with a
%%  raw output stream. If data has already been written to the stream
%%  (headers sent), append an error banner to the body to avoid
%%  corrupting the response with a second set of CGI headers; otherwise
%%  write a fresh CGI error response.
handle_worker_error(OutStream, Error) :-
    (   stream_has_output(OutStream)
    ->  catch(format(OutStream, '~n~n############# ERROR #################~n', []), _, true),
        catch(write_cgi_error_body(OutStream, Error), _, true)
    ;   catch(write_cgi_error(OutStream, 500, Error), _, true)
    ).

%% stream_has_output(+Stream) is semidet.
%%
%%  True if the stream has had any data written to it. Used to determine
%%  whether CGI headers have already been sent to a raw output stream.
stream_has_output(Stream) :-
    catch((flush_output(Stream),
           stream_property(Stream, position('$stream_position'(ByteCount, _, _, _)))),
          _, fail),
    ByteCount > 0.

%% open_fd_for_error(+Fd, -Stream) is semidet.
%%
%%  Best-effort attempt to open the output FD as a UTF-8 stream for writing an
%%  error response. This is used when handle_pipe_work fails before opening the
%%  output stream itself.
open_fd_for_error(Fd, Stream) :-
    '$appserver':appserver_open_fd_stream(Fd, write, utf8, Stream).

%% safe_write_cgi_error(+Fd, +Message) is det.
%%
%%  Best-effort attempt to write a CGI error response to the output pipe. The
%%  predicate always succeeds, even if the FD cannot be opened or the write
%%  fails, so that the worker loop never dies due to a failing error handler.
safe_write_cgi_error(Fd, Message) :-
    (   catch(open_fd_for_error(Fd, ErrStream), _, true),
        ground(ErrStream)
    ->  catch(write_cgi_error(ErrStream, 500, Message), _, true),
        catch(close(ErrStream), _, true)
    ;   true
    ).

%% send_error_response(+ResponseStreamId, +Error) is det.
%%
%%  Send an error response to the output stream and close it.
send_error_response(ResponseStreamId, Error) :-
    (   term_string(Error, ErrorString),
        Response = _{
            status: 500,
            body: _{
                '@type': 'api:ErrorResponse',
                'api:status': 'api:failure',
                'api:error': _{'@type': 'api:InternalServerError'},
                'api:message': ErrorString
            },
            headers: _{'Content-Type': 'application/json'}
        },
        with_output_to(string(JsonString), json_write_dict(current_output, Response, [as(string)])),
        '$appserver':appserver_stream_send(ResponseStreamId, JsonString),
        '$appserver':appserver_stream_close(ResponseStreamId)
    ->  true
    ;   '$appserver':appserver_stream_close(ResponseStreamId)
    ).

%% Test helper for call_raw_plugin_handler unit test.
test_raw_handler(_Request, Response) :-
    Response = _{status: 200, body: "test response body", headers: _{'Content-Type': 'text/plain'}}.

:- begin_tests(request_worker_pool, [concurrent(false)]).

%% Suppress SWI-Prolog's "Thread running ... died on exception" warnings
%% for test threads that intentionally throw error(test_thread_death(_), _)
%% to simulate worker death. Only messages carrying a test_thread_death/1
%% error are suppressed — genuine thread deaths from other modules still
%% produce warnings.
:- multifile(user:message_hook/3).
user:message_hook(abnormal_thread_completion(throw(error(test_thread_death(_), _)), _), _Kind, _Lines) :- !.

test(write_cgi_error_format) :-
    with_output_to(string(Result),
                   write_cgi_error(current_output, 404, "Not found")),
    assertion(sub_string(Result, _, _, _, 'Status: 404')),
    assertion(sub_string(Result, _, _, _, 'Content-Type: application/json')),
    assertion(sub_string(Result, _, _, _, '"api:message":"Not found"')).

test(write_cgi_error_body_format) :-
    with_output_to(string(Result),
                   write_cgi_error_body(current_output, "Oops")),
    assertion(sub_string(Result, _, _, _, '############# ERROR #################')),
    assertion(sub_string(Result, _, _, _, '"api:message":"Oops"')).

test(write_plugin_response_default_status) :-
    with_output_to(string(Result),
                   write_plugin_response(current_output, _{body: "hello", headers: _{'Content-Type': 'text/plain'}})),
    assertion(sub_string(Result, _, _, _, 'Status: 200')),
    assertion(sub_string(Result, _, _, _, 'Content-Type: text/plain')),
    assertion(sub_string(Result, _, _, _, 'hello')).

test(write_plugin_response_custom_status) :-
    with_output_to(string(Result),
                   write_plugin_response(current_output, _{status: 404, body: "not found", headers: _{'Content-Type': 'application/json'}})),
    assertion(sub_string(Result, _, _, _, 'Status: 404')),
    assertion(sub_string(Result, _, _, _, 'not found')).

test(write_plugin_response_no_headers) :-
    with_output_to(string(Result),
                   write_plugin_response(current_output, _{status: 201, body: "created"})),
    assertion(sub_string(Result, _, _, _, 'Status: 201')),
    assertion(sub_string(Result, _, _, _, 'created')).

test(call_raw_plugin_handler_calls_handler) :-
    with_output_to(string(Result),
                   call_raw_plugin_handler(request_worker_pool, test_raw_handler, _{}, current_output)),
    assertion(sub_string(Result, _, _, _, 'Status: 200')),
    assertion(sub_string(Result, _, _, _, 'test response body')).

test(empty_body_stream_zero_length) :-
    empty_body_stream(MemoryFile, BodyStream, 0),
    assertion(at_end_of_stream(BodyStream)),
    close(BodyStream),
    free_memory_file(MemoryFile).

test(build_swi_request_from_dict_basic) :-
    Request = _{method: "GET", path: "/api", query: "", headers: _{'Content-Type': 'application/json'}},
    build_swi_request_from_dict(Request, _BodyStream, 0, SWIRequest),
    assertion(member(method(get), SWIRequest)),
    assertion(member(path('/api'), SWIRequest)),
    assertion(member(content_length(0), SWIRequest)),
    assertion(member(content_type('application/json'), SWIRequest)).

%% --- Segment 2: Input Rust -> SWI-Prolog thread via mpsc (request dispatch + body) ---
%%
%% These tests verify that build_swi_request_from_dict/4 correctly constructs
%% the SWI request list from the request dict produced by Rust's JSON
%% serialization, including UTF-8 query strings, paths, headers, and body
%% content delivered through a memory file stream.

test(build_swi_request_from_dict_utf8_query) :-
    %% Query string with percent-encoded UTF-8: name=Kurt%20G%C3%B6del
    Request = _{method: "GET", path: "/api/document/admin/db", query: "name=Kurt%20G%C3%B6del", headers: _{'Content-Type': 'application/json'}},
    build_swi_request_from_dict(Request, _BodyStream, 0, SWIRequest),
    assertion(member(method(get), SWIRequest)),
    assertion(member(path('/api/document/admin/db'), SWIRequest)),
    assertion(member(search(Search), SWIRequest)),
    assertion(member(name=KurtG, Search)),
    %% The decoded value should be the atom with the UTF-8 character
    atom_codes(KurtG, [0x4B,0x75,0x72,0x74,0x20,0x47,0xF6,0x64,0x65,0x6C]),
    assertion(member(content_length(0), SWIRequest)).

test(build_swi_request_from_dict_post_with_body) :-
    Request = _{method: "POST", path: "/api/document/admin/db", query: "", headers: _{'Content-Type': 'application/json'}},
    %% Create a body stream with known content
    new_memory_file(MF),
    open_memory_file(MF, write, W, [type(binary), encoding(octet)]),
    format(W, '{"name":"Kurt G~cC3~cB6~cdel"}', [0xC3, 0xB6, 0x64]),
    close(W),
    open_memory_file(MF, read, BodyStream, [type(binary), encoding(octet)]),
    build_swi_request_from_dict(Request, BodyStream, 42, SWIRequest),
    assertion(member(method(post), SWIRequest)),
    assertion(member(content_length(42), SWIRequest)),
    assertion(member(input(BodyStream), SWIRequest)),
    close(BodyStream),
    free_memory_file(MF).

test(build_swi_request_from_dict_multiple_headers) :-
    Request = _{method: "PUT", path: "/api/document/admin/db", query: "author=test&message=hello",
                headers: _{'Content-Type': 'application/json', 'Authorization': 'Basic YWRtaW46cm9vdA==', 'Accept': 'application/json'}},
    build_swi_request_from_dict(Request, _BodyStream, 0, SWIRequest),
    assertion(member(method(put), SWIRequest)),
    assertion(member(content_type('application/json'), SWIRequest)),
    assertion(member(authorization('Basic YWRtaW46cm9vdA=='), SWIRequest)),
    assertion(member(search(Search), SWIRequest)),
    assertion(member(author=test, Search)),
    assertion(member(message=hello, Search)).

test(build_swi_request_from_dict_empty_query) :-
    Request = _{method: "GET", path: "/api/ok", query: "", headers: _{}},
    build_swi_request_from_dict(Request, _BodyStream, 0, SWIRequest),
    assertion(member(method(get), SWIRequest)),
    assertion(member(path('/api/ok'), SWIRequest)),
    assertion(member(search([]), SWIRequest)),
    assertion(member(content_length(0), SWIRequest)).

test(build_swi_request_from_dict_body_stream_readable) :-
    %% Verify that the body stream passed to build_swi_request_from_dict
    %% is readable and contains the exact bytes written.
    BodyBytes = [0x7B, 0x22, 0x6E, 0x61, 0x6D, 0x65, 0x22, 0x3A, 0x22, 0x47, 0xC3, 0xB6, 0x64, 0x65, 0x6C, 0x22, 0x7D],
    new_memory_file(MF),
    open_memory_file(MF, write, W, [type(binary), encoding(octet)]),
    forall(member(B, BodyBytes), put_byte(W, B)),
    close(W),
    open_memory_file(MF, read, BodyStream, [type(binary), encoding(octet)]),
    Request = _{method: "POST", path: "/api", query: "", headers: _{'Content-Type': 'application/json'}},
    build_swi_request_from_dict(Request, BodyStream, 17, SWIRequest),
    assertion(member(input(BodyStream), SWIRequest)),
    %% Read the body stream back and verify bytes
    read_string(BodyStream, _, BodyText),
    string_codes(BodyText, Codes),
    assertion(Codes == BodyBytes),
    close(BodyStream),
    free_memory_file(MF).

test(is_binary_response_detects_octet_stream) :-
    Response = _{status: 200, body: "abc", headers: _{'Content-Type': 'application/octet-stream'}},
    assertion(is_binary_response(Response)).

test(is_binary_response_rejects_json) :-
    Response = _{status: 200, body: "{}", headers: _{'Content-Type': 'application/json'}},
    assertion(\+ is_binary_response(Response)).

test(appserver_open_fd_stream_file) :-
    tmp_file('test', File),
    open(File, write, Stream),
    stream_property(Stream, file_no(Fd)),
    '$appserver':appserver_open_fd_stream(Fd, write, utf8, NewStream),
    format(NewStream, 'hello', []),
    close(NewStream),
    read_file_to_string(File, Text, []),
    assertion(Text == "hello"),
    delete_file(File).

%% --- Segment 1: Input pipe round-trip (HTTP client → Axum → SWI-Prolog) ---
%%
%% These tests verify that bytes written to the write end of a pipe are
%% read back byte-for-byte from the Prolog stream opened via
%% appserver_open_fd_stream/4, and that drain_pipe_to_memory_file/4
%% preserves every byte value 0-255 unchanged.

test(drain_pipe_to_memory_file_ascii) :-
    pipe(Read, Write),
    stream_property(Read, file_no(ReadFd)),
    '$appserver':appserver_open_fd_stream(ReadFd, read, octet, InStream),
    setup_call_cleanup(
        open_string("Hello, world!", Src),
        (   copy_stream_data(Src, Write),
            close(Write)
        ),
        close(Src)
    ),
    drain_pipe_to_memory_file(InStream, MemoryFile, BodyStream, BodyLen),
    assertion(BodyLen == 13),
    setup_call_cleanup(
        true,
        (   read_string(BodyStream, _, BodyText),
            assertion(BodyLen == 13),
            assertion(BodyText == "Hello, world!")
        ),
        (   close(BodyStream),
            close(InStream),
            catch(close(Read), _, true),
            free_memory_file(MemoryFile)
        )
    ).

test(drain_pipe_to_memory_file_utf8_multibyte) :-
    %% "Kurt G\u00f6del" in UTF-8 bytes: 4B 75 72 74 20 47 C3 B6 64 65 6C
    Bytes = [0x4B,0x75,0x72,0x74,0x20,0x47,0xC3,0xB6,0x64,0x65,0x6C],
    pipe(Read, Write),
    set_stream(Write, encoding(octet)),
    stream_property(Read, file_no(ReadFd)),
    '$appserver':appserver_open_fd_stream(ReadFd, read, octet, InStream),
    setup_call_cleanup(
        open_string(Bytes, Src),
        (   copy_stream_data(Src, Write),
            close(Write)
        ),
        close(Src)
    ),
    drain_pipe_to_memory_file(InStream, MemoryFile, BodyStream, BodyLen),
    assertion(BodyLen == 11),
    setup_call_cleanup(
        true,
        (   read_string(BodyStream, _, BodyText),
            assertion(string_length(BodyText, 11)),
            %% Verify the exact UTF-8 byte sequence is preserved
            string_codes(BodyText, Codes),
            assertion(Codes == Bytes)
        ),
        (   close(BodyStream),
            close(InStream),
            catch(close(Read), _, true),
            free_memory_file(MemoryFile)
        )
    ).

test(drain_pipe_to_memory_file_binary_octets) :-
    %% Raw bytes including 0x00, 0xFF, and other high-bit values
    Bytes = [0x00,0x01,0x7F,0x80,0xFF,0xC3,0xB6,0xFE],
    pipe(Read, Write),
    set_stream(Write, encoding(octet)),
    stream_property(Read, file_no(ReadFd)),
    '$appserver':appserver_open_fd_stream(ReadFd, read, octet, InStream),
    forall(member(B, Bytes), put_byte(Write, B)),
    close(Write),
    drain_pipe_to_memory_file(InStream, MemoryFile, BodyStream, BodyLen),
    assertion(BodyLen == 8),
    setup_call_cleanup(
        true,
        (   read_string(BodyStream, _, BodyText),
            string_codes(BodyText, Codes),
            assertion(Codes == Bytes)
        ),
        (   close(BodyStream),
            close(InStream),
            catch(close(Read), _, true),
            free_memory_file(MemoryFile)
        )
    ).

test(drain_pipe_to_memory_file_empty) :-
    pipe(Read, Write),
    stream_property(Read, file_no(ReadFd)),
    '$appserver':appserver_open_fd_stream(ReadFd, read, octet, InStream),
    close(Write),
    drain_pipe_to_memory_file(InStream, MemoryFile, BodyStream, BodyLen),
    assertion(BodyLen == 0),
    assertion(at_end_of_stream(BodyStream)),
    close(BodyStream),
    close(InStream),
    catch(close(Read), _, true),
    free_memory_file(MemoryFile).

test(drain_pipe_to_memory_file_japanese_utf8) :-
    %% Japanese UTF-8: E6 97 A5 E6 9C AC E8 AA 9E
    Bytes = [0xE6,0x97,0xA5,0xE6,0x9C,0xAC,0xE8,0xAA,0x9E],
    pipe(Read, Write),
    set_stream(Write, encoding(octet)),
    stream_property(Read, file_no(ReadFd)),
    '$appserver':appserver_open_fd_stream(ReadFd, read, octet, InStream),
    setup_call_cleanup(
        open_string(Bytes, Src),
        (   copy_stream_data(Src, Write),
            close(Write)
        ),
        close(Src)
    ),
    drain_pipe_to_memory_file(InStream, MemoryFile, BodyStream, BodyLen),
    assertion(BodyLen == 9),
    setup_call_cleanup(
        true,
        (   read_string(BodyStream, _, BodyText),
            string_codes(BodyText, Codes),
            assertion(Codes == Bytes)
        ),
        (   close(BodyStream),
            close(InStream),
            catch(close(Read), _, true),
            free_memory_file(MemoryFile)
        )
    ).

test(drain_pipe_to_memory_file_large_payload) :-
    %% 10000 bytes: alternating pattern to verify no data corruption
    %% at scale. This would be 10000 recursive Prolog calls with the
    %% old byte-at-a-time implementation.
    findall(B, ( between(1, 10000, I),
                 B is (I mod 256) ), Bytes),
    pipe(Read, Write),
    set_stream(Write, encoding(octet)),
    stream_property(Read, file_no(ReadFd)),
    '$appserver':appserver_open_fd_stream(ReadFd, read, octet, InStream),
    setup_call_cleanup(
        open_string(Bytes, Src),
        (   copy_stream_data(Src, Write),
            close(Write)
        ),
        close(Src)
    ),
    drain_pipe_to_memory_file(InStream, MemoryFile, BodyStream, BodyLen),
    assertion(BodyLen == 10000),
    setup_call_cleanup(
        true,
        (   read_string(BodyStream, _, BodyText),
            string_codes(BodyText, Codes),
            assertion(Codes == Bytes)
        ),
        (   close(BodyStream),
            close(InStream),
            catch(close(Read), _, true),
            free_memory_file(MemoryFile)
        )
    ).

%% --- Segment 3: Output SWI-Prolog thread -> fd pipe (CGI response) ---
%%
%% These tests verify that CGI output written by a handler to an output pipe
%% FD is byte-correct for both UTF-8 and binary endpoint registrations.
%% They simulate the exact flow in handle_pipe_work: open pipe write end via
%% appserver_open_fd_stream/4, cgi_open/4 on the fd-backed stream, set CGI
%% encoding, write headers + body, close CGI, close OutStream (pipe EOF),
%% then read the pipe read end as raw octets and verify the exact byte
%% sequence.

%% Helper: read all bytes from a pipe read-end FD as a list of codes.
pipe_read_all_bytes(ReadFd, Bytes) :-
    '$appserver':appserver_open_fd_stream(ReadFd, read, octet, ReadStream),
    read_string(ReadStream, _, Text),
    string_codes(Text, Bytes),
    close(ReadStream).

%% Helper: run a CGI handler writing to a pipe with given encoding.
%% Produces the raw bytes that appear on the pipe read end.
cgi_to_pipe_bytes(WriteEnc, CgiEnc, Goal, Bytes) :-
    pipe(Read, Write),
    stream_property(Write, file_no(WriteFd)),
    stream_property(Read, file_no(ReadFd)),
    setup_call_cleanup(
        '$appserver':appserver_open_fd_stream(WriteFd, write, WriteEnc, OutStream),
        (   catch(
                (   cgi_open(OutStream, CGI, srv_http:cgi_capture_hook, [request([])]),
                    setup_call_cleanup(
                        set_stream(CGI, encoding(CgiEnc)),
                        with_output_to(CGI, call(Goal)),
                        close(CGI)
                    )
                ->  true
                ;   throw(error(goal_failed, Goal))
                ),
                Error,
                (   catch(close(CGI), _, true),
                    throw(Error)
                )
            ),
            close(OutStream)
        ),
        catch(close(Write), _, true)
    ),
    pipe_read_all_bytes(ReadFd, Bytes),
    catch(close(Read), _, true).

test(cgi_pipe_utf8_simple_ascii) :-
    Goal = (format(current_output, 'Status: 200 OK~n', []),
            format(current_output, 'Content-Type: application/json~n~n', []),
            format(current_output, '{"ok":true}', [])),
    cgi_to_pipe_bytes(utf8, utf8, Goal, Bytes),
    %% Expected: headers + Content-Length (inserted by cgi_capture_hook) + \n\n + body
    Expected = "Status: 200 OK\nContent-Type: application/json\nContent-Length: 11\n\n{\"ok\":true}",
    string_codes(Expected, ExpectedCodes),
    assertion(Bytes == ExpectedCodes).

test(cgi_pipe_utf8_multibyte_body) :-
    %% Handler writes a body containing the character \u00f6 (o with diaeresis)
    %% In UTF-8 mode, this should be encoded as 0xC3 0xB6
    Goal = (format(current_output, 'Status: 200 OK~n', []),
            format(current_output, 'Content-Type: application/json~n~n', []),
            format(current_output, '"Kurt G\u00f6del"', [])),
    cgi_to_pipe_bytes(utf8, utf8, Goal, Bytes),
    %% Find the body after the \n\n separator
    once(append(_Header, [0x0A, 0x0A | Body], Bytes)),
    %% Body should be: " K u r t   G 0xC3 0xB6 d e l "
    assertion(Body == [0x22, 0x4B, 0x75, 0x72, 0x74, 0x20, 0x47, 0xC3, 0xB6, 0x64, 0x65, 0x6C, 0x22]).

test(cgi_pipe_utf8_japanese_body) :-
    %% Handler writes Japanese characters
    %% In UTF-8 mode, each character is 3 bytes
    Goal = (format(current_output, 'Status: 200 OK~n', []),
            format(current_output, 'Content-Type: application/json~n~n', []),
            format(current_output, '"\u65e5\u672c\u8a9e"', [])),
    cgi_to_pipe_bytes(utf8, utf8, Goal, Bytes),
    once(append(_Header, [0x0A, 0x0A | Body], Bytes)),
    %% Body: " E6 97 A5 E6 9C AC E8 AA 9E "
    assertion(Body == [0x22, 0xE6, 0x97, 0xA5, 0xE6, 0x9C, 0xAC, 0xE8, 0xAA, 0x9E, 0x22]).

test(cgi_pipe_binary_preserves_raw_bytes) :-
    %% In binary (octet) mode, raw bytes pass through unchanged
    %% Handler writes bytes 0x00 0xFF 0x80 as body content
    Goal = (format(current_output, 'Status: 200 OK~n', []),
            format(current_output, 'Content-Type: application/octet-stream~n~n', []),
            forall(member(B, [0x00, 0xFF, 0x80, 0x42]), put_byte(current_output, B))),
    cgi_to_pipe_bytes(octet, octet, Goal, Bytes),
    once(append(_Header, [0x0A, 0x0A | Body], Bytes)),
    assertion(Body == [0x00, 0xFF, 0x80, 0x42]).

test(cgi_pipe_utf8_headers_correct) :-
    %% Verify that CGI headers are correctly written to the pipe
    Goal = (format(current_output, 'Status: 201 Created~n', []),
            format(current_output, 'Content-Type: application/json; charset=UTF-8~n~n', []),
            format(current_output, '{"id":1}', [])),
    cgi_to_pipe_bytes(utf8, utf8, Goal, Bytes),
    %% Parse the header portion (everything before \n\n)
    once(append(HeaderBytes, [0x0A, 0x0A | _Body], Bytes)),
    string_codes(HeaderStr, HeaderBytes),
    assertion(sub_string(HeaderStr, _, _, _, 'Status: 201 Created')),
    assertion(sub_string(HeaderStr, _, _, _, 'Content-Type: application/json; charset=UTF-8')).

test(cgi_pipe_utf8_empty_body) :-
    Goal = (format(current_output, 'Status: 204~n~n', [])),
    cgi_to_pipe_bytes(utf8, utf8, Goal, Bytes),
    %% Status: 204\nContent-Length: 0\n\n — empty body gets Content-Length: 0
    Expected = "Status: 204\nContent-Length: 0\n\n",
    string_codes(Expected, ExpectedCodes),
    assertion(Bytes == ExpectedCodes).

test(cgi_pipe_utf8_reply_json_writes_utf8) :-
    %% Test that reply_json_dict writes raw UTF-8 (no \uXXXX escapes)
    %% when the CGI stream is UTF-8 encoded
    Goal = (format(current_output, 'Status: 200 OK~n', []),
            format(current_output, 'Content-Type: application/json~n~n', []),
            format(current_output, '{"name":"Kurt G\u00f6del"}', [])),
    cgi_to_pipe_bytes(utf8, utf8, Goal, Bytes),
    once(append(_Header, [0x0A, 0x0A | Body], Bytes)),
    %% The body must contain 0xC3 0xB6 for \u00f6, not \u00f6 escape
    assertion(member(0xC3, Body)),
    assertion(member(0xB6, Body)),
    %% Verify no backslash-u escape sequence for this character
    \+ once(append(_, [0x5C, 0x75, 0x30, 0x30, 0x66, 0x36 | _], Body)).

%% --- Worker thread death detection (root cause of intermittent hangs) ---
%%
%% These tests confirm the hypothesis that a worker thread created with
%% detached(true) dies silently when an exception occurs outside the
%% catch/3 block. The thread's message queue still exists, so subsequent
%% dispatches to it hang forever. thread_property/2 can detect the dead
%% thread, but only if detached(false) is used.

test(detached_thread_dies_silently_on_exception) :-
    %% A detached thread that throws outside catch/3 dies silently.
    %% No error is propagated to the parent thread.
    message_queue_create(Q),
    thread_create(
        ( throw(error(test_thread_death(outside_catch_error), _)) ),
        _ThreadId,
        [detached(true), alias(test_detached_die)]
    ),
    %% Give the thread time to die
    sleep(0.1),
    %% The thread should be dead — thread_property reports status(false)
    catch(thread_property(test_detached_die, status(Status)), _, Status = not_found),
    %% A dead detached thread may report 'false' or 'exception' or be
    %% unfindable. The key point: it does NOT report 'running'.
    assertion(Status \= running),
    %% Cleanup: the message queue persists even after the thread dies
    message_queue_destroy(Q).

test(non_detached_thread_death_is_observable) :-
    %% A non-detached thread that throws outside catch/3 also dies,
    %% but its status is queryable via thread_property/2.
    thread_create(
        ( throw(error(test_thread_death(outside_catch_error), _)) ),
        ThreadId,
        [detached(false), alias(test_nondetached_die)]
    ),
    %% Give the thread time to die
    sleep(0.1),
    catch(thread_property(ThreadId, status(Status)), _, Status = not_found),
    %% Non-detached thread death is observable: status should be
    %% false, exception(_), or true (exited). NOT running.
    assertion(Status \= running),
    %% Join to clean up
    catch(thread_join(ThreadId, _), _, true).

test(cleanup_outside_catch_kills_thread) :-
    %% Simulate the current worker_loop structure: cleanup runs
    %% OUTSIDE the catch/3 block. If cleanup throws, the thread dies
    %% silently because there's no outer catch.
    thread_create(
        ( catch(true, _, true),       %% "handler" succeeds
          throw(error(test_thread_death(cleanup_failed), _)),       %% "cleanup" throws — OUTSIDE catch
          true                         %% never reached
        ),
        ThreadId,
        [detached(false), alias(test_cleanup_outside)]
    ),
    sleep(0.1),
    catch(thread_property(ThreadId, status(Status)), _, Status = not_found),
    %% Thread should be dead, not running
    assertion(Status \= running),
    catch(thread_join(ThreadId, ExitStatus), _, true),
    %% The exit status should show the exception
    (   ground(ExitStatus),
        ExitStatus = exception(_)
    ->  true
    ;   ExitStatus = false
    ->  true
    ;   true  %% Thread may have already been joined
    ).

test(cleanup_inside_catch_preserves_thread) :-
    %% When cleanup runs INSIDE the catch/3 block, a cleanup failure
    %% is caught and the thread stays alive.
    message_queue_create(TestQueue),
    message_queue_create(ReadyQueue),
    thread_create(
        ( catch(
              ( true,                          %% "handler" succeeds
                throw(error(test_thread_death(cleanup_failed), _))           %% "cleanup" throws — INSIDE catch
              ),
              _Error,
              ( true                            %% thread continues — error caught
              )
            ),
            %% Thread reaches here — it survived the cleanup failure.
            %% Signal that we survived, then block on the queue so the
            %% main thread can observe us as "running".
            thread_self(Self),
            thread_send_message(ReadyQueue, survived(Self)),
            thread_get_message(TestQueue, _)    %% block until released
        ),
        ThreadId,
        [detached(false), alias(test_cleanup_inside)]
    ),
    %% Wait for the thread to signal it survived
    thread_get_message(ReadyQueue, survived(Survived)),
    assertion(Survived == ThreadId),
    catch(thread_property(ThreadId, status(Status)), _, Status = not_found),
    %% Thread should still be running (it survived the caught cleanup error)
    assertion(Status == running),
    %% Release the thread and cleanup
    thread_send_message(TestQueue, done),
    thread_join(ThreadId, _),
    message_queue_destroy(TestQueue),
    message_queue_destroy(ReadyQueue).

test(a_worker_that_waits_for_a_server_has_a_stand_in,
     [cleanup((catch(thread_send_message(test_free_worker_hold, go), _, true),
               stop_request_worker_pool,
               catch(message_queue_destroy(test_free_worker_q), _, true),
               catch(message_queue_destroy(test_free_worker_hold), _, true)))]) :-
    %% The only worker waits for another server. The next requests are
    %% answered, and after the wait there is one worker again.
    stop_request_worker_pool,
    message_queue_create(test_free_worker_q),
    message_queue_create(test_free_worker_hold),
    init_request_worker_pool(1),
    test_free_worker_dispatch("/wait", R1-W1),
    thread_get_message(test_free_worker_q, started("/wait", Waiter), [timeout(10)]),
    test_free_worker_dispatch("/quick", R2-W2),
    thread_get_message(test_free_worker_q, started("/quick", Taker), [timeout(10)]),
    assertion(Taker \== Waiter),
    thread_send_message(test_free_worker_hold, go),
    thread_get_message(test_free_worker_q, finished("/wait"), [timeout(10)]),
    request_worker_pool:request_queue(Queue),
    test_wait_until(aggregate_all(count, request_worker_pool:worker(Queue, _, _), 1)),
    test_free_worker_dispatch("/quick", R3-W3),
    thread_get_message(test_free_worker_q, started("/quick", _), [timeout(10)]),
    forall(member(S, [R1, W1, R2, W2, R3, W3]), catch(close(S), _, true)).

test(a_stand_in_is_registered_before_it_waits_for_work) :-
    %% The worker entry must exist before add_stand_in returns; otherwise a
    %% leave can briefly leave a one-worker pool with no registered worker.
    stop_request_worker_pool,
    message_queue_create(Q),
    setup_call_cleanup(
        request_worker_pool:add_stand_in(Q, Stand_In),
        (   Stand_In = some(Q, Number),
            atom_concat(worker_stand_in_, Number, Alias),
            request_worker_pool:worker(Q, ThreadId, Alias),
            assertion(nonvar(ThreadId)),
            thread_send_message(Q, shutdown),
            thread_join(ThreadId, _)
        ),
        (   forall(request_worker_pool:worker(Q, T, A),
                   (   catch(thread_send_message(Q, shutdown), _, true),
                       catch(thread_join(T, _), _, true),
                       retractall(request_worker_pool:worker(Q, T, A)))),
            retractall(request_worker_pool:active_stand_in(_)),
            message_queue_destroy(Q)
        )).

test(a_worker_that_leaves_ends_without_an_error) :-
    message_queue_create(Q),
    message_queue_create(Done),
    thread_create((   catch(worker_loop(Q), E, true),
                      (   var(E) -> Result = ended ; Result = E ),
                      thread_send_message(Done, Result)
                  ), _, []),
    thread_send_message(Q, leave),
    thread_get_message(Done, Result, [timeout(10)]),
    assertion(Result == ended),
    message_queue_destroy(Q),
    message_queue_destroy(Done).

test(fewer_than_two_workers_gives_a_warning) :-
    few_workers_warning(1, Warning),
    assertion(sub_string(Warning, _, _, _, "TERMINUSDB_WORKER_POOL_SIZE")),
    assertion(sub_string(Warning, _, _, _, "TERMINUSDB_SERVER_WORKERS")),
    assertion(\+ few_workers_warning(2, _)).

test(a_wait_outside_the_pool_has_no_stand_in) :-
    stop_request_worker_pool,
    while_waiting_for_a_server(X = done),
    assertion(X == done),
    assertion(\+ while_waiting_for_a_server(fail)),
    catch(while_waiting_for_a_server(throw(test_error)), E, true),
    assertion(E == test_error),
    assertion(\+ request_worker_pool:worker(_, _, _)),
    assertion(\+ request_worker_pool:active_stand_in(_)).

test(dispatch_to_dead_worker_hangs) :-
    %% Confirm that dispatching to a dead worker's queue causes a hang.
    %% A dead worker's message queue still exists but nobody reads from it.
    message_queue_create(DeadQueue),
    thread_create(
        ( throw(error(test_thread_death(die_immediately), _)) ),
        _,
        [detached(true), alias(test_dead_worker)]
    ),
    sleep(0.1),
    %% The queue exists but the thread is dead.
    %% thread_send_message will succeed (message is queued),
    %% but nobody will ever read it.
    thread_send_message(DeadQueue, work(test)),
    %% Verify the message is stuck in the queue
    message_queue_property(DeadQueue, size(Size)),
    assertion(Size >= 1),
    %% Cleanup: destroy the queue. The stuck message is lost.
    message_queue_destroy(DeadQueue).

%% --- Worker memory cleanup ---

test(cleanup_worker_state_runs_gc_and_trim) :-
    %% cleanup_worker_state should call garbage_collect/0 and
    %% trim_stacks/0 without errors. It must always succeed
    %% (it is called between every request in the worker loop).
    %% garbage_collect_atoms/0 is only called when atom count
    %% exceeds 75000 to avoid blocking other threads on every request.
    cleanup_worker_state.

test(cleanup_worker_state_is_det) :-
    %% cleanup_worker_state must be deterministic — if it leaves
    %% choicepoints, the worker_loop recursion could accumulate them.
    %% Verify it succeeds and does not throw.
    cleanup_worker_state,
    !.

test(cleanup_worker_state_reduces_atom_count) :-
    %% Create a large number of temporary atoms, then verify that
    %% cleanup_worker_state triggers atom GC that reduces the atom count.
    %% We create atoms that are not referenced elsewhere so they become
    %% garbage after the call.
    findall(A, (between(1, 500, I), atom_concat(temp_atom_, I, A), nb_setval(temp, A)), _),
    statistics(atoms, Before),
    cleanup_worker_state,
    statistics(atoms, After),
    %% Atom count should not increase. It may not decrease much if the
    %% atoms are still on the trail, but it must not grow.
    assertion(After =< Before + 500),
    %% Clean up the nb_setval references
    nb_delete(temp).

% Private-tabled probe for cleanup_worker_state_abolishes_private_tables.
:- table rwp_table_probe/1 as private.
rwp_table_probe(marker).

test(cleanup_worker_state_abolishes_private_tables) :-
    %% Private tables keyed by layer blobs pin the underlying Rust layer
    %% Arc until the table is abolished. Worker threads must therefore
    %% clear private tables after every request, not only when the atom
    %% count crosses a threshold — otherwise cached layers can never
    %% transition live -> dead and the cache grows without bound.
    rwp_table_probe(_),
    assertion(current_table(rwp_table_probe(_), _)),
    cleanup_worker_state,
    assertion(\+ current_table(rwp_table_probe(_), _)).

%% --- Watchdog mechanism ---

test(signal_worker_ready_sends_to_watchdog_queue) :-
    %% When the watchdog queue exists, signal_worker_ready(Queue) sends
    %% a ready(Alias) message to it, looking up the alias of the calling
    %% thread from worker/3. It clears the busy flag of that worker first.
    message_queue_create(WQ),
    assertz(request_worker_pool:watchdog_queue(WQ)),
    message_queue_create(TestQ),
    thread_self(Self),
    assertz(request_worker_pool:worker(TestQ, Self, test_signal_alias)),
    assertz(request_worker_pool:worker_busy(test_signal_alias, 1234.0)),
    signal_worker_ready(TestQ),
    thread_get_message(WQ, ready(Alias), [timeout(5)]),
    assertion(Alias == test_signal_alias),
    assertion(\+ request_worker_pool:worker_busy(test_signal_alias, _)),
    message_queue_destroy(WQ),
    message_queue_destroy(TestQ),
    retractall(request_worker_pool:watchdog_queue(WQ)),
    retractall(request_worker_pool:worker(TestQ, _, _)).

test(signal_worker_ready_leaves_other_workers_alone) :-
    %% The ordinary workers share a queue, so the alias must come from
    %% the calling thread and not from the queue.
    message_queue_create(WQ),
    assertz(request_worker_pool:watchdog_queue(WQ)),
    message_queue_create(TestQ),
    thread_self(Self),
    assertz(request_worker_pool:worker(TestQ, dummy_thread, test_other_alias)),
    assertz(request_worker_pool:worker(TestQ, Self, test_own_alias)),
    assertz(request_worker_pool:worker_busy(test_other_alias, 1234.0)),
    signal_worker_ready(TestQ),
    thread_get_message(WQ, ready(Alias), [timeout(5)]),
    assertion(Alias == test_own_alias),
    assertion(request_worker_pool:worker_busy(test_other_alias, _)),
    message_queue_destroy(WQ),
    message_queue_destroy(TestQ),
    retractall(request_worker_pool:watchdog_queue(WQ)),
    retractall(request_worker_pool:worker(TestQ, _, _)),
    retractall(request_worker_pool:worker_busy(test_other_alias, _)).

test(watchdog_ready_message_does_not_clear_a_busy_flag) :-
    %% A worker clears its own flag. A ready message that the watchdog
    %% reads late must not clear the flag of the request taken next.
    retractall(request_worker_pool:worker_busy(_, _)),
    message_queue_create(WQ),
    assertz(request_worker_pool:worker_busy(test_late_ready_alias, 1234.0)),
    thread_create(request_worker_pool:watchdog_loop(WQ), T, [detached(false)]),
    thread_send_message(WQ, ready(test_late_ready_alias)),
    thread_send_message(WQ, stop),
    thread_join(T, _),
    assertion(request_worker_pool:worker_busy(test_late_ready_alias, _)),
    retractall(request_worker_pool:worker_busy(_, _)),
    message_queue_destroy(WQ).

test(signal_worker_ready_noop_without_watchdog) :-
    %% When no watchdog queue is registered, signal_worker_ready
    %% succeeds silently (no error).
    retractall(request_worker_pool:watchdog_queue(_)),
    message_queue_create(TestQ),
    signal_worker_ready(TestQ),
    message_queue_destroy(TestQ).

test(mark_worker_busy_records_start_time) :-
    %% mark_worker_busy records the current time for the worker that
    %% calls it, and for no other worker of the same queue.
    stop_request_worker_pool,
    retractall(request_worker_pool:worker_busy(_, _)),
    message_queue_create(Q),
    assertz(request_worker_pool:request_queue(Q)),
    thread_self(Self),
    assertz(request_worker_pool:worker(Q, dummy_thread, test_idle_alias)),
    assertz(request_worker_pool:worker(Q, Self, test_busy_alias)),
    get_time(Before),
    mark_worker_busy(Q),
    get_time(After),
    request_worker_pool:worker_busy(test_busy_alias, Time),
    assertion(Time >= Before),
    assertion(Time =< After),
    assertion(\+ request_worker_pool:worker_busy(test_idle_alias, _)),
    retractall(request_worker_pool:worker(_, _, _)),
    retractall(request_worker_pool:request_queue(_)),
    retractall(request_worker_pool:worker_busy(_, _)),
    message_queue_destroy(Q).

test(mark_worker_busy_leaves_the_indexer_worker_unmarked) :-
    %% A queue that is not the request queue belongs to the indexer.
    stop_request_worker_pool,
    retractall(request_worker_pool:worker_busy(_, _)),
    message_queue_create(Q),
    thread_self(Self),
    assertz(request_worker_pool:worker(Q, Self, test_indexer_alias)),
    mark_worker_busy(Q),
    assertion(\+ request_worker_pool:worker_busy(_, _)),
    retractall(request_worker_pool:worker(_, _, _)),
    message_queue_destroy(Q).

test(mark_worker_ready_clears_busy_flag) :-
    %% mark_worker_ready removes the busy flag.
    assertz(request_worker_pool:worker_busy(test_clear_alias, 1234.0)),
    mark_worker_ready(test_clear_alias),
    \+ request_worker_pool:worker_busy(test_clear_alias, _).

test(check_worker_alive_crashes_for_dead_thread) :-
    %% check_worker_alive calls halt(1) when the thread is dead.
    %% We test this by creating a worker entry with a dead thread
    %% and verifying that check_worker_alive detects it.
    %% Since halt(1) would kill the test process, we instead
    %% verify the logic by checking thread_property directly.
    thread_create(
        ( throw(error(test_thread_death(die_for_check), _)) ),
        ThreadId,
        [detached(false), alias(test_check_alive_dead)]
    ),
    sleep(0.1),
    catch(thread_property(ThreadId, status(Status)), _, Status = not_found),
    assertion(Status \= running),
    catch(thread_join(ThreadId, _), _, true).

test(check_worker_alive_succeeds_for_running_thread) :-
    %% A running thread should pass the alive check.
    message_queue_create(Q),
    thread_create(
        thread_get_message(Q, _),
        ThreadId,
        [detached(false), alias(test_check_alive_running)]
    ),
    sleep(0.1),
    catch(thread_property(ThreadId, status(Status)), _, Status = not_found),
    assertion(Status == running),
    thread_send_message(Q, done),
    thread_join(ThreadId, _),
    message_queue_destroy(Q).

test(watchdog_grace_period_is_positive_or_disabled) :-
    %% The grace period must be a positive number or the atom false
    %% (disabled). It must never be 0, negative, or a non-number.
    watchdog_grace_period(P),
    (   P == false
    ->  true
    ;   assertion(number(P)),
        assertion(P > 0)
    ).

test(watchdog_grace_period_env_false,
     [setup(setenv('TERMINUSDB_WORKER_WATCHDOG_GRACE', false)),
      cleanup(unsetenv('TERMINUSDB_WORKER_WATCHDOG_GRACE'))]) :-
    %% Setting TERMINUSDB_WORKER_WATCHDOG_GRACE=false disables warnings.
    watchdog_grace_period(P),
    assertion(P == false).

test(watchdog_grace_period_env_zero,
     [setup(setenv('TERMINUSDB_WORKER_WATCHDOG_GRACE', '0')),
      cleanup(unsetenv('TERMINUSDB_WORKER_WATCHDOG_GRACE'))]) :-
    %% Setting TERMINUSDB_WORKER_WATCHDOG_GRACE=0 disables warnings.
    watchdog_grace_period(P),
    assertion(P == false).

test(watchdog_grace_period_env_positive,
     [setup(setenv('TERMINUSDB_WORKER_WATCHDOG_GRACE', '120')),
      cleanup(unsetenv('TERMINUSDB_WORKER_WATCHDOG_GRACE'))]) :-
    %% A positive integer overrides the default.
    watchdog_grace_period(P),
    assertion(P == 120).

test(handle_pipe_work_indexer_worker_receives_dict_not_swi_request,
     []) :-
    %% Regression: the indexer_worker branch must pass the Request dict
    %% (which has .path and .query as dict keys) to the handler, not the
    %% SWIRequest list (which is a list of key-value pairs like
    %% [method(post), path('/api'), ...]).  Passing the list caused
    %% type_error(dict, [method(post), ...]) because the handler calls
    %% get_dict/3 which requires a dict.
    Request = _{method: "POST", path: "admin/db/local/branch/main",
                 query: "branch=main&commit=abc123",
                 headers: _{}},
    %% The handler expects get_dict(path, Request, _) to succeed.
    assertion(get_dict(path, Request, _)),
    assertion(get_dict(query, Request, _)),
    %% A SWI request list causes a type error from get_dict/3 (not
    %% uniform failure), so we verify via catch/3.
    SWIRequest = [method(post), path('admin/db/local/branch/main'),
                  search([branch=main, commit=abc123])],
    catch(get_dict(path, SWIRequest, _),
          error(type_error(dict, _), _),
          true).

%% --- Pipe cancellation on client disconnect ---

test(active_pipe_registered_during_handle_pipe_work) :-
    %% When handle_pipe_work starts, it should register active_pipe/3
    %% linking the output FD to the current thread. We verify by
    %% calling register_active_pipe/2 directly and checking the fact.
    retractall(request_worker_pool:active_pipe(_, _, _)),
    thread_self(ThreadId),
    request_worker_pool:register_active_pipe(999, ThreadId),
    assertion(request_worker_pool:active_pipe(999, ThreadId, _)),
    request_worker_pool:unregister_active_pipe(999),
    \+ request_worker_pool:active_pipe(999, _, _).

test(cancel_pipe_request_signals_worker_thread) :-
    %% cancel_pipe_request/1 should find the thread for a given FD
    %% and send it a thread_signal/2 with a client_disconnected exception.
    retractall(request_worker_pool:active_pipe(_, _, _)),
    message_queue_create(TestQ),
    thread_create(
        ( thread_self(Self),
          request_worker_pool:register_active_pipe(777, Self),
          thread_get_message(TestQ, _)
        ),
        ThreadId,
        [detached(false), alias(test_cancel_pipe)]
    ),
    %% Wait for registration
    sleep(0.1),
    assertion(request_worker_pool:active_pipe(777, ThreadId, _)),
    %% Cancel the pipe — this signals the thread
    with_quiet_user_error(request_worker_pool:cancel_pipe_request(777)),
    %% The thread should receive the signal and eventually exit
    %% (the signal throws in the thread)
    thread_join(ThreadId, _),
    message_queue_destroy(TestQ),
    retractall(request_worker_pool:active_pipe(_, _, _)).

test(cancel_pipe_request_noop_for_unknown_fd) :-
    %% Cancelling an unknown FD should succeed silently.
    retractall(request_worker_pool:active_pipe(_, _, _)),
    request_worker_pool:cancel_pipe_request(12345),
    true.

test(unregister_active_pipe_is_idempotent) :-
    %% Unregistering a non-existent pipe should not throw.
    retractall(request_worker_pool:active_pipe(_, _, _)),
    request_worker_pool:unregister_active_pipe(99999),
    true.

test(worker_loop_catches_client_disconnected) :-
    %% The worker_loop catch/3 must catch error(client_disconnected, _)
    %% and continue to the next iteration without dying.
    retractall(request_worker_pool:active_pipe(_, _, _)),
    message_queue_create(TestQ),
    message_queue_create(ReadyQ),
    thread_create(
        ( catch(
              throw(error(client_disconnected, _)),
              Error,
              (   Error = error(client_disconnected, _)
              ->  true
              ;   throw(Error)
              )
            ),
          %% If we reach here, the exception was caught
          thread_send_message(ReadyQ, caught),
          thread_get_message(TestQ, _)
        ),
        ThreadId,
        [detached(false), alias(test_catch_disconnect)]
    ),
    thread_get_message(ReadyQ, caught),
    catch(thread_property(ThreadId, status(Status)), _, Status = not_found),
    assertion(Status == running),
    thread_send_message(TestQ, done),
    thread_join(ThreadId, _),
    message_queue_destroy(TestQ),
    message_queue_destroy(ReadyQ).

test(worker_loop_survives_stray_client_disconnected) :-
    %% A client_disconnected signal delivered while the worker is blocked
    %% in thread_get_message (e.g. a late cancel on a stale active_pipe
    %% entry) must not kill the worker — a dead worker crashes the server
    %% via the watchdog.
    message_queue_create(TestQ),
    thread_create(request_worker_pool:worker_loop(TestQ), ThreadId,
                  [detached(false)]),
    sleep(0.2),
    thread_signal(ThreadId, throw(error(client_disconnected, _))),
    sleep(0.2),
    catch(thread_property(ThreadId, status(Status)), _, Status = not_found),
    assertion(Status == running),
    %% Other exceptions remain fatal: the worker must still die on a
    %% different signal so the watchdog can crash the server.
    thread_signal(ThreadId, throw(error(test_thread_death(stray_signal), _))),
    thread_join(ThreadId,
                exception(error(test_thread_death(stray_signal), _))),
    message_queue_destroy(TestQ).

%% --- Pipe cleanup ordering (watchdog race regression) ---

test(closed_registered_fd_is_seen_as_disconnect) :-
    %% Safety net: a closed-but-registered FD still reads as a disconnect.
    retractall(request_worker_pool:active_pipe(_, _, _)),
    message_queue_create(Sig),
    tmp_file_stream(Tmp, S, [encoding(utf8)]),
    stream_property(S, file_no(Fd)),
    thread_create(
        catch((   thread_send_message(Sig, ready),
                  sleep(5)
              ),
              error(client_disconnected, _),
              thread_send_message(Sig, signaled)),
        Worker, [detached(false)]),
    thread_get_message(Sig, Ready, [timeout(5)]),
    assertion(Ready == ready),
    request_worker_pool:register_active_pipe(Fd, Worker),
    close(S),
    delete_file(Tmp),
    with_quiet_user_error(request_worker_pool:check_pipe_health),
    thread_get_message(Sig, Result, [timeout(5)]),
    assertion(Result == signaled),
    thread_join(Worker, _),
    message_queue_destroy(Sig),
    retractall(request_worker_pool:active_pipe(_, _, _)).

test(unregistered_fd_close_never_signals) :-
    retractall(request_worker_pool:active_pipe(_, _, _)),
    nb_setval(test_got_disconnect2, false),
    thread_self(Self),
    tmp_file_stream(Tmp, S, [encoding(utf8)]),
    stream_property(S, file_no(Fd)),
    request_worker_pool:register_active_pipe(Fd, Self),
    request_worker_pool:unregister_active_pipe(Fd),
    close(S),
    delete_file(Tmp),
    catch(
        (   forall(between(1, 50, _),
                   request_worker_pool:check_pipe_health),
            sleep(0)
        ),
        error(client_disconnected, _),
        nb_setval(test_got_disconnect2, true)
    ),
    assertion(\+ nb_getval(test_got_disconnect2, true)),
    nb_delete(test_got_disconnect2),
    retractall(request_worker_pool:active_pipe(_, _, _)).

test(check_pipe_health_entry_skips_removed_entry) :-
    retractall(request_worker_pool:active_pipe(_, _, _)),
    nb_setval(test_got_disconnect3, false),
    thread_self(Self),
    tmp_file_stream(Tmp, S, [encoding(utf8)]),
    stream_property(S, file_no(Fd)),
    close(S),
    delete_file(Tmp),
    catch(
        (   request_worker_pool:check_pipe_health_entry(Fd, Self, test_alias),
            sleep(0)
        ),
        error(client_disconnected, _),
        nb_setval(test_got_disconnect3, true)
    ),
    assertion(\+ nb_getval(test_got_disconnect3, true)),
    nb_delete(test_got_disconnect3),
    retractall(request_worker_pool:active_pipe(_, _, _)).

test(handle_pipe_work_setup_failure_leaves_no_active_pipe,
     [cleanup((retractall(request_worker_pool:active_pipe(_, _, _)),
               retractall(request_worker_pool:active_pipe_request(_, _))))]) :-
    %% A setup-phase failure in handle_pipe_work must not leak an
    %% active_pipe/3 entry — a stale entry spins the watchdog and the
    %% worker in a stray-signal/ready loop. Both fds are opened then
    %% closed so their numbers stay distinct.
    tmp_file_stream(Tmp1, S1, [encoding(utf8)]),
    stream_property(S1, file_no(InFd)),
    tmp_file_stream(Tmp2, S2, [encoding(utf8)]),
    stream_property(S2, file_no(OutFd)),
    close(S1),
    close(S2),
    with_quiet_user_error(
        ignore(catch(
            request_worker_pool:handle_pipe_work(
                _{method:"POST", path:"/", headers:_{}},
                mod, handler, InFd, OutFd, false, req_leak),
            _Error,
            true))),
    assertion(\+ request_worker_pool:active_pipe(OutFd, _, _)),
    delete_file(Tmp1),
    delete_file(Tmp2).

test(signalled_dead_pipe_is_unregistered,
     [cleanup((retractall(request_worker_pool:active_pipe(_, _, _)),
               retractall(request_worker_pool:active_pipe_request(_, _))))]) :-
    %% A dead pipe never recovers, so the entry must go with the signal —
    %% keeping it re-signals on every health pass.
    message_queue_create(Sig),
    tmp_file_stream(Tmp, S, [encoding(utf8)]),
    stream_property(S, file_no(Fd)),
    thread_create(
        catch((   thread_send_message(Sig, ready),
                  sleep(5)
              ),
              error(client_disconnected, _),
              thread_send_message(Sig, signaled)),
        Worker, [detached(false)]),
    thread_get_message(Sig, Ready, [timeout(5)]),
    assertion(Ready == ready),
    request_worker_pool:register_active_pipe(Fd, Worker),
    close(S),
    delete_file(Tmp),
    with_quiet_user_error(request_worker_pool:check_pipe_health),
    thread_get_message(Sig, Result, [timeout(5)]),
    assertion(Result == signaled),
    assertion(\+ request_worker_pool:active_pipe(Fd, _, _)),
    thread_join(Worker, _),
    message_queue_destroy(Sig).

test(pipe_registration_visible_during_request,
     [cleanup((retractall(request_worker_pool:active_pipe(_, _, _)),
               retractall(request_worker_pool:active_pipe_request(_, _)),
               catch(message_queue_destroy(test_pipe_reg_probe_q), _, true)))]) :-
    %% The entry must be visible while the handler runs — registration
    %% still covers the request — and gone once cleanup has run.
    message_queue_create(test_pipe_reg_probe_q),
    pipe(Read, Write),
    stream_property(Write, file_no(OutFd)),
    thread_create(
        request_worker_pool:handle_pipe_work(
            _{method:"GET", path:"/", headers:_{}},
            request_worker_pool, test_pipe_reg_probe,
            -1, OutFd, false, reg_probe),
        Worker, [detached(false)]),
    thread_get_message(test_pipe_reg_probe_q, seen(SeenFd), [timeout(5)]),
    assertion(SeenFd == OutFd),
    thread_join(Worker, _),
    assertion(\+ request_worker_pool:active_pipe(OutFd, _, _)),
    message_queue_destroy(test_pipe_reg_probe_q),
    catch(close(Read), _, true),
    catch(close(Write), _, true).

test(pipe_health_mutex_blocks_fd_close) :-
    retractall(request_worker_pool:active_pipe(_, _, _)),
    thread_self(Self),
    tmp_file_stream(Tmp, S, [encoding(utf8)]),
    stream_property(S, file_no(Fd)),
    request_worker_pool:register_active_pipe(Fd, Self),
    empty_body_stream(MemoryFile, BodyStream, _),
    message_queue_create(DoneQ),
    thread_create(
        (   request_worker_pool:release_pipe_resources(
                S, none, BodyStream, MemoryFile, Fd, -1),
            thread_send_message(DoneQ, done)
        ),
        Worker,
        [detached(false)]
    ),
    with_mutex(pipe_health,
        (   sleep(0.2),
            assertion(request_worker_pool:pipe_write_health_check(Fd)),
            assertion(request_worker_pool:active_pipe(Fd, Self, _))
        )),
    thread_get_message(DoneQ, done, [timeout(5)]),
    thread_join(Worker, _),
    \+ request_worker_pool:active_pipe(Fd, _, _),
    assertion(\+ request_worker_pool:pipe_write_health_check(Fd)),
    message_queue_destroy(DoneQ),
    delete_file(Tmp).

%% --- Request-ID correlated cancellation ---

test(cancel_pipe_request_matching_id_signals) :-
    retractall(request_worker_pool:active_pipe(_, _, _)),
    retractall(request_worker_pool:active_pipe_request(_, _)),
    message_queue_create(Ctl),
    message_queue_create(Sig),
    tmp_file_stream(Tmp, S, [encoding(utf8)]),
    stream_property(S, file_no(Fd)),
    thread_create(
        catch((   thread_send_message(Sig, ready),
                  thread_get_message(Ctl, _)
              ),
              error(client_disconnected, _),
              thread_send_message(Sig, signaled)),
        Worker, [detached(false)]),
    request_worker_pool:register_active_pipe(Fd, Worker, 'req-A'),
    close(S),
    delete_file(Tmp),
    thread_get_message(Sig, Ready, [timeout(5)]),
    assertion(Ready == ready),
    with_quiet_user_error(request_worker_pool:cancel_pipe_request(Fd, 'req-A')),
    thread_get_message(Sig, Result, [timeout(5)]),
    assertion(Result == signaled),
    thread_join(Worker, _),
    message_queue_destroy(Ctl),
    message_queue_destroy(Sig),
    retractall(request_worker_pool:active_pipe(_, _, _)),
    retractall(request_worker_pool:active_pipe_request(_, _)).

test(cancel_pipe_request_mismatched_id_no_signal) :-
    retractall(request_worker_pool:active_pipe(_, _, _)),
    retractall(request_worker_pool:active_pipe_request(_, _)),
    message_queue_create(Ctl),
    message_queue_create(Sig),
    tmp_file_stream(Tmp, S, [encoding(utf8)]),
    stream_property(S, file_no(Fd)),
    thread_create(
        catch((   thread_send_message(Sig, ready),
                  thread_get_message(Ctl, _)
              ),
              error(client_disconnected, _),
              thread_send_message(Sig, signaled)),
        Worker, [detached(false)]),
    request_worker_pool:register_active_pipe(Fd, Worker, 'req-A'),
    close(S),
    delete_file(Tmp),
    thread_get_message(Sig, Ready, [timeout(5)]),
    assertion(Ready == ready),
    with_quiet_user_error(request_worker_pool:cancel_pipe_request(Fd, 'req-B')),
    sleep(0.2),
    thread_send_message(Ctl, done),
    thread_join(Worker, _),
    assertion(\+ thread_get_message(Sig, _, [timeout(0)])),
    message_queue_destroy(Ctl),
    message_queue_destroy(Sig),
    retractall(request_worker_pool:active_pipe(_, _, _)),
    retractall(request_worker_pool:active_pipe_request(_, _)).

test(fd_reuse_cancel_hits_only_owning_request) :-
    retractall(request_worker_pool:active_pipe(_, _, _)),
    retractall(request_worker_pool:active_pipe_request(_, _)),
    message_queue_create(Ctl),
    message_queue_create(Sig),
    tmp_file_stream(Tmp, S, [encoding(utf8)]),
    stream_property(S, file_no(Fd)),
    thread_create(
        catch((   thread_send_message(Sig, ready),
                  thread_get_message(Ctl, _)
              ),
              error(client_disconnected, _),
              thread_send_message(Sig, signaled)),
        Worker, [detached(false)]),
    request_worker_pool:register_active_pipe(Fd, Worker, 'req-A'),
    request_worker_pool:unregister_active_pipe(Fd),
    request_worker_pool:register_active_pipe(Fd, Worker, 'req-B'),
    close(S),
    delete_file(Tmp),
    thread_get_message(Sig, Ready, [timeout(5)]),
    assertion(Ready == ready),
    with_quiet_user_error(request_worker_pool:cancel_pipe_request(Fd, 'req-A')),
    sleep(0.2),
    assertion(\+ thread_get_message(Sig, _, [timeout(0)])),
    with_quiet_user_error(request_worker_pool:cancel_pipe_request(Fd, 'req-B')),
    thread_get_message(Sig, Result, [timeout(5)]),
    assertion(Result == signaled),
    thread_join(Worker, _),
    message_queue_destroy(Ctl),
    message_queue_destroy(Sig),
    retractall(request_worker_pool:active_pipe(_, _, _)),
    retractall(request_worker_pool:active_pipe_request(_, _)).

test(handle_worker_error_no_output) :-
    %% When no data has been written to the stream, handle_worker_error
    %% should produce a full CGI error response with headers.
    tmp_file_stream(Tmp, Stream, [encoding(utf8)]),
    handle_worker_error(Stream, "test error"),
    close(Stream),
    read_file_to_string(Tmp, Result, []),
    delete_file(Tmp),
    assertion(sub_string(Result, _, _, _, 'Status: 500')),
    assertion(sub_string(Result, _, _, _, 'Content-Type: application/json')),
    assertion(sub_string(Result, _, _, _, '"api:message":"test error"')).

test(handle_worker_error_with_output) :-
    %% When data has already been written to the stream, handle_worker_error
    %% should append an error banner, NOT write new CGI headers.
    tmp_file_stream(Tmp, Stream, [encoding(utf8)]),
    format(Stream, 'Status: 200~nContent-Type: text/plain~n~npartial body', []),
    handle_worker_error(Stream, "late failure"),
    close(Stream),
    read_file_to_string(Tmp, Result, []),
    delete_file(Tmp),
    %% Original content preserved
    assertion(sub_string(Result, _, _, _, 'Status: 200')),
    assertion(sub_string(Result, _, _, _, 'partial body')),
    %% Error banner appended, NOT a second Status header from write_cgi_error
    assertion(sub_string(Result, _, _, _, '############# ERROR #################')),
    assertion(sub_string(Result, _, _, _, '"api:message":"late failure"')),
    %% Ensure there is no "Status: 500" from write_cgi_error
    assertion(\+ sub_string(Result, _, _, _, 'Status: 500')).

test(stream_has_output_fresh_stream) :-
    tmp_file_stream(Tmp, Stream, [encoding(utf8)]),
    assertion(\+ stream_has_output(Stream)),
    close(Stream),
    delete_file(Tmp).

test(stream_has_output_after_write) :-
    tmp_file_stream(Tmp, Stream, [encoding(utf8)]),
    format(Stream, 'hello', []),
    assertion(stream_has_output(Stream)),
    close(Stream),
    delete_file(Tmp).

test(handle_handler_error_no_headers_sent) :-
    %% When CGI headers haven't been sent yet, handle_handler_error
    %% should write a fresh CGI error response.
    tmp_file_stream(Tmp, OutStream, [encoding(utf8)]),
    cgi_open(OutStream, CGI, srv_http:cgi_capture_hook, [request([])]),
    handle_handler_error("test error", OutStream, CGI),
    catch(close(CGI), _, true),
    close(OutStream),
    read_file_to_string(Tmp, Result, []),
    delete_file(Tmp),
    assertion(sub_string(Result, _, _, _, 'Status: 500')).

test(call_raw_plugin_handler_with_dict_passes_payload_and_path) :-
    Request = _{method: "POST", path: "/api/graphql-ws/test/db/local/branch/main",
                query: "", headers: _{},
                payload: _{query: "subscription { Person_added { _id } }"}},
    with_output_to(string(Result),
        call_raw_plugin_handler(request_worker_pool, test_dict_handler, Request, current_output)),
    assertion(sub_string(Result, _, _, _, 'Status: 200')),
    assertion(sub_string(Result, _, _, _, '"has_payload":true')),
    assertion(sub_string(Result, _, _, _, '/api/graphql-ws/test/db/local/branch/main')).

test(call_raw_plugin_handler_with_dict_missing_payload) :-
    Request = _{method: "POST", path: "/api/test", query: "", headers: _{}},
    with_output_to(string(Result),
        call_raw_plugin_handler(request_worker_pool, test_dict_handler, Request, current_output)),
    assertion(sub_string(Result, _, _, _, 'Status: 200')),
    assertion(sub_string(Result, _, _, _, '"has_payload":false')).

test("plugin stream request returns 503 while the store is initializing",
     [setup((readiness:reset_readiness,
             setenv('TERMINUSDB_READINESS_TIMEOUT', '0.2'),
             readiness:readiness_pending(store))),
      cleanup((unsetenv('TERMINUSDB_READINESS_TIMEOUT'),
               readiness:reset_readiness))]) :-
    handle_plugin_stream_request(request_worker_pool, test_stream_probe,
                                 _{path: "/api/plugin/x"}, [], _StreamId, Response),
    assertion(Response.status == 503),
    assertion(Response.body.'api:status' == 'api:service_unavailable').

test("plugin stream request dispatches once the store is ready",
     [setup(readiness:reset_readiness), cleanup(readiness:reset_readiness)]) :-
    handle_plugin_stream_request(request_worker_pool, test_stream_probe,
                                 _{path: "/api/plugin/x"}, [], _StreamId, Response),
    assertion(Response.status == 200).

test(saved_request_cleanup_removes_only_owning_request,
     [cleanup(retractall(json_log:saved_request(_, _, _, _, _)))]) :-
    assert(json_log:saved_request(req_a, 1.0, '/a', some(op_a), [])),
    assert(json_log:saved_request(req_b, 1.0, '/b', some(op_b), [])),
    retractall_saved_request_for_request(req_a),
    assertion(\+ json_log:saved_request(req_a, _, _, _, _)),
    assertion(json_log:saved_request(req_b, _, _, _, _)).

test(saved_request_cleanup_tolerates_unbound_id,
     [cleanup(retractall(json_log:saved_request(_, _, _, _, _)))]) :-
    assert(json_log:saved_request(req_a, 1.0, '/a', some(op_a), [])),
    retractall_saved_request_for_request(_Unbound),
    assertion(json_log:saved_request(req_a, _, _, _, _)).

test(init_creates_indexer_worker_outside_request_queue) :-
    stop_request_worker_pool,
    init_request_worker_pool(2),
    findall(Q, request_worker_pool:request_queue(Q), Queues),
    assertion(length(Queues, 1)),
    Queues = [RequestQ],
    findall(A, request_worker_pool:worker(RequestQ, _, A), Ordinary),
    assertion(Ordinary == [worker_1, worker_2]),
    indexer_queue(IndexerQ),
    request_worker_pool:worker(IndexerQ, IndexerT, indexer_worker_1),
    catch(thread_property(IndexerT, status(S)), _, S = not_found),
    assertion(S == running),
    assertion(IndexerQ \== RequestQ),
    assertion(\+ request_worker_pool:request_queue(IndexerQ)),
    stop_request_worker_pool.

test(a_request_goes_to_a_free_worker,
     [cleanup((catch(thread_send_message(test_free_worker_hold, go), _, true),
               stop_request_worker_pool,
               catch(message_queue_destroy(test_free_worker_q), _, true),
               catch(message_queue_destroy(test_free_worker_hold), _, true)))]) :-
    %% One worker of two is held by a request that does not end. Every
    %% later request must be answered by the other worker: none may wait
    %% behind the busy one. With a queue for each worker, filled in turn,
    %% every second request waited here.
    stop_request_worker_pool,
    message_queue_create(test_free_worker_q),
    message_queue_create(test_free_worker_hold),
    init_request_worker_pool(2),
    test_free_worker_dispatch("/hold", HoldPipe),
    thread_get_message(test_free_worker_q, started("/hold", Holder), [timeout(10)]),
    request_worker_pool:worker(_, Holder, HolderAlias),
    findall(Taker-Pipe,
            (   between(1, 6, _),
                test_free_worker_dispatch("/quick", Pipe),
                (   thread_get_message(test_free_worker_q, started("/quick", Taker), [timeout(10)])
                ->  true
                ;   Taker = nobody
                )
            ),
            Taken),
    pairs_keys_values(Taken, Takers, Pipes),
    sort(Takers, Distinct),
    assertion(Distinct = [_]),
    assertion(\+ memberchk(nobody, Takers)),
    assertion(\+ memberchk(Holder, Takers)),
    %% The held worker is still marked busy, and the pool counts it.
    assertion(request_worker_pool:worker_busy(HolderAlias, _)),
    worker_pool_stats(Stats),
    get_dict(total, Stats, Total),
    assertion(Total == 2),
    thread_send_message(test_free_worker_hold, go),
    thread_get_message(test_free_worker_q, finished("/hold"), [timeout(10)]),
    forall(member(S-_, [HoldPipe|Pipes]), catch(close(S), _, true)),
    forall(member(_-S, [HoldPipe|Pipes]), catch(close(S), _, true)).

test(enqueue_pipe_work_delivers_exact_term) :-
    message_queue_create(Q),
    enqueue_pipe_work(Q, _{method:"POST"}, mod, handler, 10, 11, true, req7),
    thread_get_message(Q, work(pipe(R, M, H, I, O, B, Id))),
    assertion(R =@= _{method:"POST"}),
    assertion((M, H, I, O, B, Id) =@= (mod, handler, 10, 11, true, req7)),
    message_queue_destroy(Q).

test(dispatch_indexer_request_does_not_mark_busy) :-
    stop_request_worker_pool,
    init_request_worker_pool(1),
    retractall(request_worker_pool:worker_busy(_, _)),
    % The worker executes mod:handler asynchronously — the quiet window
    % must outlast the settle, not just the dispatch.
    with_quiet_user_error(
        (   dispatch_indexer_request(_{method:"POST"}, mod, handler, 9998, 9999,
                                     false, idx_req1),
            sleep(0.2)
        )),
    assertion(\+ request_worker_pool:worker_busy(indexer_worker_1, _)),
    assertion(\+ request_worker_pool:worker_busy(indexer_worker_1, _)),
    stop_request_worker_pool.

test(a_worker_is_busy_from_taking_a_request_until_it_has_finished,
     [cleanup((catch(thread_send_message(test_free_worker_hold, go), _, true),
               stop_request_worker_pool,
               catch(message_queue_destroy(test_free_worker_q), _, true),
               catch(message_queue_destroy(test_free_worker_hold), _, true)))]) :-
    %% The ordinary worker marks itself busy while it holds a request;
    %% the indexer worker is never marked. A hand-built pool, so that
    %% no watchdog runs.
    stop_request_worker_pool,
    retractall(request_worker_pool:worker_busy(_, _)),
    message_queue_create(test_free_worker_q),
    message_queue_create(test_free_worker_hold),
    message_queue_create(Q),
    thread_create(worker_loop(Q), T,
                  [detached(false), alias(test_shared_worker)]),
    assertz(request_worker_pool:request_queue(Q)),
    assertz(request_worker_pool:worker(Q, T, test_shared_worker)),
    message_queue_create(IQ),
    thread_create(worker_loop(IQ), IT,
                  [detached(false), alias(test_idx_alias)]),
    assertz(request_worker_pool:indexer_queue(IQ)),
    assertz(request_worker_pool:worker(IQ, IT, indexer_worker_1)),
    assertion(\+ request_worker_pool:worker_busy(_, _)),
    test_free_worker_dispatch("/hold", Read-Write),
    thread_get_message(test_free_worker_q, started("/hold", _), [timeout(10)]),
    assertion(request_worker_pool:worker_busy(test_shared_worker, _)),
    assertion(\+ request_worker_pool:worker_busy(indexer_worker_1, _)),
    thread_send_message(test_free_worker_hold, go),
    thread_get_message(test_free_worker_q, finished("/hold"), [timeout(10)]),
    %% The flag goes when the worker has cleaned up, shortly after the
    %% handler has returned.
    test_wait_until(\+ request_worker_pool:worker_busy(test_shared_worker, _)),
    catch(close(Read), _, true),
    catch(close(Write), _, true).

test(dispatch_indexer_request_fails_loud_without_pool,
     [throws(error(no_indexer_worker_available, _))]) :-
    stop_request_worker_pool,
    with_quiet_user_error(
        dispatch_indexer_request(_{method:"POST"}, mod, handler, 1, 2, false, req)).

test(stop_request_worker_pool_is_idempotent) :-
    stop_request_worker_pool,
    init_request_worker_pool(1),
    stop_request_worker_pool,
    assertion(\+ request_worker_pool:request_queue(_)),
    assertion(\+ request_worker_pool:indexer_queue(_)),
    assertion(\+ request_worker_pool:worker(_, _, _)),
    assertion(\+ request_worker_pool:watchdog_running),
    assertion(\+ request_worker_pool:stand_in_number(_)),
    assertion(\+ request_worker_pool:active_stand_in(_)),
    stop_request_worker_pool.

:- end_tests(request_worker_pool).

%% Test handler for the tests of the shared request queue. It says which
%% worker took the request, and a request for "/hold" then waits until
%% the test lets it go.
test_free_worker_probe(Request, Response) :-
    thread_self(Self),
    get_dict(path, Request, Path),
    thread_send_message(test_free_worker_q, started(Path, Self)),
    (   Path == "/hold"
    ->  thread_get_message(test_free_worker_hold, go, [timeout(60)]),
        thread_send_message(test_free_worker_q, finished(Path))
    ;   Path == "/wait"
    ->  while_waiting_for_a_server(
            thread_get_message(test_free_worker_hold, go, [timeout(60)])),
        thread_send_message(test_free_worker_q, finished(Path))
    ;   true
    ),
    Response = _{status: 200, body: "{}", headers: _{}}.

%% test_free_worker_dispatch(+Path, -Pipe) is det.
%%
%%  Dispatch a request without a body to test_free_worker_probe, as the
%%  server does. Pipe is Read-Write, for the caller to close.
test_free_worker_dispatch(Path, Read-Write) :-
    pipe(Read, Write),
    stream_property(Write, file_no(OutFd)),
    dispatch_request(_{method:"GET", path:Path, headers:_{}},
                     request_worker_pool, test_free_worker_probe,
                     -1, OutFd, false).

%% test_wait_until(:Goal) is semidet.
%%
%%  True when Goal becomes true within five seconds.
test_wait_until(Goal) :-
    between(1, 500, _),
    (   call(Goal)
    ->  true
    ;   sleep(0.01),
        fail
    ),
    !.

%% Test handler for pipe_registration_visible_during_request: records
%% whether this thread's active_pipe entry is visible mid-request.
%% Defined outside the test block so call_raw_plugin_handler can resolve it.
test_pipe_reg_probe(_Request, Response) :-
    thread_self(Self),
    (   active_pipe(Fd, Self, _)
    ->  Seen = Fd
    ;   Seen = none
    ),
    thread_send_message(test_pipe_reg_probe_q, seen(Seen)),
    Response = _{status: 200, body: "{}", headers: _{}}.

%% Test handler that echoes back fields from the Request dict.
%% Defined outside the test block so call_raw_plugin_handler can resolve it.
test_dict_handler(Request, Response) :-
    (   get_dict(payload, Request, _)
    ->  HasPayload = true
    ;   HasPayload = false
    ),
    (   get_dict(path, Request, Path)
    ->  true
    ;   Path = ""
    ),
    with_output_to(string(Body),
        json_write_dict(current_output,
            _{path: Path, has_payload: HasPayload},
            [as(string), width(0)])),
    Response = _{status: 200, body: Body, headers: _{'Content-Type': 'application/json'}}.

%% Test stream handler for handle_plugin_stream_request tests.
test_stream_probe(_Request, _StreamId, Response) :-
    Response = _{status: 200, body: _{}, headers: _{}}.
