:- module(indexer_worker, [
              indexer_process_commit_handler/2
          ]).

:- use_module(core(api/api_indexer),
             [indexer_process_commit/4,
              count_indexable_documents/4,
              embedding_type_queries/2,
              schema_store_indices_for_descriptor/2,
              schema_store_clustering_for_descriptor/2]).
:- use_module(core(util)).
:- use_module(core(query), [resolve_absolute_string_descriptor/2,
                            resolve_relative_descriptor/3]).
:- use_module(core(transaction/ref_entity),
             [branch_head_commit/3,
              commit_id_uri/3,
              commit_uri_to_history_commit_ids/3,
              commit_uri_to_parent_uri/3]).
:- use_module(library(apply)).
:- use_module(library(assoc)).
:- use_module(library(uri)).
:- use_module(library(lists)).
:- use_module(library(yall)).
:- use_module(core(util/test_utils),
             [setup_temp_store/1, teardown_temp_store/1,
              create_db_without_schema/2]).

%% indexer_process_commit_handler(+Request, +OutStream) is det.
%
%  Pipe-dispatch handler for processing a single commit.
%  Called from handle_pipe_work when HandlerModule == indexer_worker.
%
%  Request is a SWI HTTP request dict with:
%    - path: the branch path (e.g. "admin/db/local/branch/main")
%    - query: URL query string containing branch=... and commit=...
%
%  Writes CGI headers to OutStream:
%    Status: 200
%    X-Commit-Id: <commit_id>
%    X-Next-Commit: <commit_id> or None
%    X-Commit-Count: <total commits in branch history>
%    X-Has-Embedding-Types: true|false
%
%  Then writes NDJSON body (changed documents with embedding text)
%  by calling api_indexer:indexer_process_commit/4.
%
%  On error, writes Status: 500 and an error marker JSON line.
%
%  Clause 1: mode=next and already at HEAD — write headers and return
%  immediately (no fallthrough to commit processing).
%  Clause 2: all other cases — resolve the commit to process, write
%  headers, and stream NDJSON body.

% Clause 1: mode=next, at HEAD — early exit, no commit to process.
indexer_process_commit_handler(Request, OutStream) :-
    get_dict(path, Request, Path),
    get_dict(query, Request, QueryString),
    parse_query(QueryString, BranchName, CommitId, Mode),
    Mode == "next",
    (   indexer_next_commit_cached(Path, BranchName, CommitId, NextCommitRaw)
    ->  true
    ;   NextCommitRaw = 'None'
    ),
    NextCommitRaw == 'None',
    !,
    commit_count_cached(Path, BranchName, CommitCount),
    store_indices_for_branch(Path, BranchName, StoreIndices),
    store_clustering_for_branch(Path, BranchName, StoreClustering),
    format(OutStream, 'Status: 200\n', []),
    format(OutStream, 'X-Commit-Id: ~w\n', [CommitId]),
    format(OutStream, 'X-Next-Commit: None\n', []),
    format(OutStream, 'X-Commit-Count: ~w\n', [CommitCount]),
    format(OutStream, 'X-Document-Count: 0\n', []),
    format(OutStream, 'X-Store-Indices: ~w\n', [StoreIndices]),
    format(OutStream, 'X-Store-Clustering: ~w\n', [StoreClustering]),
    format(OutStream, '\n', []),
    flush_output(OutStream).

% Clause 2: normal processing — resolve commit, write headers, stream body.
indexer_process_commit_handler(Request, OutStream) :-
    get_dict(path, Request, Path),
    get_dict(query, Request, QueryString),
    parse_query(QueryString, BranchName, CommitId, Mode),
    (   Mode == "next"
    ->  % CommitId is the last indexed commit — find the next one.
        (   indexer_next_commit_cached(Path, BranchName, CommitId, NextCommitRaw)
        ->  NextCommitRaw \== 'None'
        ;   fail
        ),
        CommitToProcess = NextCommitRaw
    ;   Mode == "first"
    ->  % Never indexed — find the first commit in the branch.
        first_commit_cached(Path, BranchName, CommitToProcess)
    ;   % mode=process — process the given commit directly.
        CommitToProcess = CommitId
    ),
    commit_count_cached(Path, BranchName, CommitCount),
    store_indices_for_branch(Path, BranchName, StoreIndices),
    store_clustering_for_branch(Path, BranchName, StoreClustering),
    % Compute document count using fast Rust change detection.
    % This is near-instant so we can include it in the same header block.
    (   catch(count_indexable_documents(Path, BranchName, CommitToProcess, DocCount),
              _, DocCount = 0)
    ->  true
    ;   DocCount = 0
    ),
    % Find the next commit after the one we're processing (for the chain).
    (   indexer_next_commit_cached(Path, BranchName, CommitToProcess, NextCommit)
    ->  true
    ;   NextCommit = 'None'
    ),
    % Find the parent commit (predecessor) for the push URL.
    (   parent_commit_for_branch(Path, BranchName, CommitToProcess, ParentCommit)
    ->  true
    ;   ParentCommit = "none"
    ),
    % Write all CGI headers in a single block so read_cgi_headers parses
    % them correctly (it treats the first \n\n as end-of-headers).
    format(OutStream, 'Status: 200\n', []),
    format(OutStream, 'X-Commit-Id: ~w\n', [CommitToProcess]),
    format(OutStream, 'X-Next-Commit: ~w\n', [NextCommit]),
    format(OutStream, 'X-Commit-Count: ~w\n', [CommitCount]),
    format(OutStream, 'X-Document-Count: ~w\n', [DocCount]),
    format(OutStream, 'X-Parent-Commit: ~w\n', [ParentCommit]),
    format(OutStream, 'X-Store-Indices: ~w\n', [StoreIndices]),
    format(OutStream, 'X-Store-Clustering: ~w\n', [StoreClustering]),
    format(OutStream, '\n', []),
    flush_output(OutStream),
    catch(
        (   indexer_process_commit(Path, BranchName, CommitToProcess, OutStream)
        ->  true
        ;   format(user_error, "[ERROR] indexer_worker: indexer_process_commit FAILED for ~w~n", [CommitToProcess])
        ),
        Error,
        (   with_output_to(atom(Error_Atom),
                write_term(Error, [quoted(false)])),
            format(user_error, "[ERROR] indexer_worker: indexer_process_commit ERROR for ~w: ~w~n", [CommitToProcess, Error_Atom]),
            Error_Json = json{op:"Error", message:Error_Atom},
            json_write_dict(OutStream, Error_Json, []),
            nl(OutStream),
            flush_output(OutStream)
        )
    ).

%% parse_query(+QueryString, -BranchName, -CommitId, -Mode) is det.
%
%  Parses URL query string to extract branch, commit, and mode parameters.
%  Mode is "next", "first", or "process" (default).
parse_query(QueryString, BranchName, CommitId, Mode) :-
    uri_query_components(QueryString, Components),
    (   member(branch=BranchRaw, Components)
    ->  text_to_string(BranchRaw, BranchName)
    ;   BranchName = "main"
    ),
    (   member(commit=CommitRaw, Components)
    ->  text_to_string(CommitRaw, CommitId)
    ;   CommitId = ""
    ),
    (   member(mode=ModeRaw, Components)
    ->  text_to_string(ModeRaw, Mode)
    ;   Mode = "process"
    ).

:- dynamic indexer_branch_history_cache/6.
% indexer_branch_history_touch(Path, Time) — last cache use; drives the idle-TTL sweep.
% indexer_branch_history_last_sweep/1 rate-limits the sweep itself.
:- dynamic indexer_branch_history_touch/2.
:- dynamic indexer_branch_history_last_sweep/1.
:- multifile plugins:post_delete_db_hook/2.

first_commit_cached(Path, BranchName, FirstCommitId) :-
    branch_history_for_indexer(Path, BranchName, _HeadId, FirstCommitId, _Count, _NextMap).

commit_count_cached(Path, BranchName, Count) :-
    branch_history_for_indexer(Path, BranchName, _HeadId, _FirstId, Count, _NextMap).

indexer_next_commit_cached(Path, BranchName, CommitIdRaw, NextCommit) :-
    branch_history_for_indexer(Path, BranchName, HeadId, FirstId, _Count, NextMap),
    text_to_string(CommitIdRaw, CommitId),
    (   CommitId == HeadId
    ->  NextCommit = 'None'
    ;   get_assoc(CommitId, NextMap, NextCommit)
    ->  true
    ;   NextCommit = FirstId
    ).

branch_history_for_indexer(Path, BranchName, HeadId, FirstId, Count, NextMap) :-
    text_to_string(Path, PathKey),
    maybe_sweep_indexer_branch_history_cache,
    resolve_absolute_string_descriptor(PathKey, Descriptor),
    branch_descriptor{branch_name: BranchName} :< Descriptor,
    get_dict(repository_descriptor, Descriptor, Repository_Descriptor),
    branch_head_commit(Repository_Descriptor, BranchName, HeadCommitUri),
    commit_id_uri(Repository_Descriptor, HeadIdAny, HeadCommitUri),
    text_to_string(HeadIdAny, HeadId),
    (   indexer_branch_history_cache(PathKey, CachedHeadId, _CachedHeadUri, FirstId, Count, NextMap),
        CachedHeadId == HeadId
    ->  touch_indexer_branch_history(PathKey)
    ;   (   indexer_branch_history_cache(PathKey, CachedHeadId, CachedHeadUri, OldFirstId, OldCount, OldMap),
            append_branch_history(Repository_Descriptor, HeadCommitUri, CachedHeadUri, CachedHeadId,
                                  OldFirstId, OldCount, OldMap, FirstId, Count, NextMap)
        ->  store_branch_history(PathKey, HeadId, HeadCommitUri, FirstId, Count, NextMap)
        ;   build_branch_history(Repository_Descriptor, HeadCommitUri, FirstId, Count, NextMap),
            store_branch_history(PathKey, HeadId, HeadCommitUri, FirstId, Count, NextMap)
        )
    ).

build_branch_history(Repository_Descriptor, HeadCommitUri, FirstId, Count, NextMap) :-
    commit_uri_to_history_commit_ids(Repository_Descriptor, HeadCommitUri, History),
    maplist([Id, IdString]>>text_to_string(Id, IdString), History, Ids),
    Ids = [FirstId|_],
    length(Ids, Count),
    empty_assoc(Map0),
    history_next_map(Ids, Map0, NextMap).

append_branch_history(Repository_Descriptor, NewHeadUri, OldHeadUri, OldHeadId,
                      OldFirstId, OldCount, OldMap, FirstId, Count, NextMap) :-
    collect_new_commits(Repository_Descriptor, NewHeadUri, OldHeadUri, NewestFirst),
    reverse(NewestFirst, Segment),
    maplist([Id, IdString]>>text_to_string(Id, IdString), Segment, SegmentStrings),
    extend_next_map(OldHeadId, SegmentStrings, OldMap, NextMap),
    length(SegmentStrings, SegmentCount),
    Count is OldCount + SegmentCount,
    FirstId = OldFirstId.

collect_new_commits(_, Uri, Uri, []) :- !.
collect_new_commits(Repository_Descriptor, Uri, OldHeadUri, [Id|Rest]) :-
    commit_id_uri(Repository_Descriptor, Id, Uri),
    commit_uri_to_parent_uri(Repository_Descriptor, Uri, ParentUri),
    collect_new_commits(Repository_Descriptor, ParentUri, OldHeadUri, Rest).

history_next_map([Before, After|Rest], Map0, Map) :-
    put_assoc(Before, Map0, After, Map1),
    history_next_map([After|Rest], Map1, Map).
history_next_map(_, Map, Map).

extend_next_map(_, [], Map, Map).
extend_next_map(Previous, [Commit|Rest], Map0, Map) :-
    put_assoc(Previous, Map0, Commit, Map1),
    extend_next_map(Commit, Rest, Map1, Map).

store_branch_history(Path, HeadId, HeadUri, FirstId, Count, NextMap) :-
    retractall(indexer_branch_history_cache(Path, _, _, _, _, _)),
    asserta(indexer_branch_history_cache(Path, HeadId, HeadUri, FirstId, Count, NextMap)),
    touch_indexer_branch_history(Path).

indexer_branch_history_ttl(Secs) :-
    (   getenv('TERMINUSDB_REGISTRY_TTL', V),
        atom_number(V, N)
    ->  Secs = N
    ;   Secs = 600
    ).

touch_indexer_branch_history(Path) :-
    get_time(Now),
    retractall(indexer_branch_history_touch(Path, _)),
    assertz(indexer_branch_history_touch(Path, Now)).

maybe_sweep_indexer_branch_history_cache :-
    get_time(Now),
    (   indexer_branch_history_last_sweep(Last),
        Now - Last < 60
    ->  true
    ;   retractall(indexer_branch_history_last_sweep(_)),
        assertz(indexer_branch_history_last_sweep(Now)),
        sweep_indexer_branch_history_cache_at(Now)
    ).

sweep_indexer_branch_history_cache :-
    get_time(Now),
    sweep_indexer_branch_history_cache_at(Now).

sweep_indexer_branch_history_cache_at(Now) :-
    indexer_branch_history_ttl(TTL),
    forall(
        (   indexer_branch_history_cache(Path, _, _, _, _, _),
            indexer_branch_history_expired(Path, Now, TTL)
        ),
        expire_indexer_branch_history(Path)
    ),
    forall(
        (   indexer_branch_history_touch(Path, _),
            \+ indexer_branch_history_cache(Path, _, _, _, _, _)
        ),
        retractall(indexer_branch_history_touch(Path, _))
    ).

indexer_branch_history_expired(Path, Now, TTL) :-
    (   indexer_branch_history_touch(Path, Touched)
    ->  Now - Touched > TTL
    ;   true  % untracked entry — treat as stale
    ).

expire_indexer_branch_history(Path) :-
    retractall(indexer_branch_history_cache(Path, _, _, _, _, _)),
    retractall(indexer_branch_history_touch(Path, _)).

plugins:post_delete_db_hook(Organization, DB_Name) :-
    atomic_list_concat([Organization, '/', DB_Name, '/'], '', PrefixAtom),
    text_to_string(PrefixAtom, Prefix),
    findall(Path,
            (   indexer_branch_history_cache(Path, _, _, _, _, _),
                sub_string(Path, 0, _, _, Prefix)),
            Paths),
    forall(member(Path, Paths),
           expire_indexer_branch_history(Path)).

%% commit_count_for_branch(+Path, +BranchName, -Count) is semidet.
%
%  Computes the total number of commits in the branch history
%  (from the oldest commit to HEAD). Used to set the progress total
%  so the index status API can report meaningful progress.
commit_count_for_branch(Path, BranchName, Count) :-
    resolve_absolute_string_descriptor(Path, Descriptor),
    branch_descriptor{branch_name: BranchName} :< Descriptor,
    get_dict(repository_descriptor, Descriptor, Repository_Descriptor),
    branch_head_commit(Repository_Descriptor, BranchName, Head_Commit_Uri),
    commit_uri_to_history_commit_ids(Repository_Descriptor,
                                     Head_Commit_Uri,
                                     History),
    length(History, Count).

%% parent_commit_for_branch(+Path, +BranchName, +CommitId, -ParentCommit) is det.
%
%  Finds the parent (predecessor) of CommitId in the branch history.
%  Returns 'none' if CommitId is the first (oldest) commit in the branch.
parent_commit_for_branch(Path, _BranchName, CommitId, ParentCommit) :-
    resolve_absolute_string_descriptor(Path, Descriptor),
    get_dict(repository_descriptor, Descriptor, Repository_Descriptor),
    (   commit_id_uri(Repository_Descriptor, CommitId, Commit_Uri),
        commit_uri_to_parent_uri(Repository_Descriptor, Commit_Uri, Parent_Uri),
        commit_id_uri(Repository_Descriptor, Parent_Id, Parent_Uri)
    ->  text_to_string(Parent_Id, ParentCommit)
    ;   ParentCommit = "none"
    ).

%% store_indices_for_branch(+Path, +BranchName, -StoreIndices) is det.
%
%  Checks whether the branch's schema has store_indices enabled in
%  @metadata.terminusdb.options. Returns the atom 'true' or 'false' for
%  use in CGI headers. This is a fast option lookup (no xrdf scan).
store_indices_for_branch(Path, BranchName, StoreIndices) :-
    (   catch(store_indices_for_branch_(Path, BranchName),
              _, fail)
    ->  StoreIndices = true
    ;   StoreIndices = false
    ).

store_indices_for_branch_(Path, BranchName) :-
    resolve_absolute_string_descriptor(Path, Descriptor),
    branch_descriptor{branch_name: BranchName} :< Descriptor,
    api_indexer:schema_store_indices_for_descriptor(Descriptor, StoreIndices),
    StoreIndices == true.

%% store_clustering_for_branch(+Path, +BranchName, -StoreClustering) is det.
%
%  Checks whether the branch's schema has store_clustering enabled in
%  @metadata.terminusdb.options. Returns the atom 'true' or 'false'.
store_clustering_for_branch(Path, BranchName, StoreClustering) :-
    (   catch(store_clustering_for_branch_(Path, BranchName),
              _, fail)
    ->  StoreClustering = true
    ;   StoreClustering = false
    ).

store_clustering_for_branch_(Path, BranchName) :-
    resolve_absolute_string_descriptor(Path, Descriptor),
    branch_descriptor{branch_name: BranchName} :< Descriptor,
    api_indexer:schema_store_clustering_for_descriptor(Descriptor, StoreClustering),
    StoreClustering == true.


:- begin_tests(indexer_worker_tests).

test(parse_query_extracts_branch_and_commit) :-
    parse_query("branch=main&commit=abc123", Branch, Commit, Mode),
    assertion(Branch == "main"),
    assertion(Commit == "abc123"),
    assertion(Mode == "process").

test(parse_query_defaults_branch_to_main) :-
    parse_query("commit=abc123", Branch, Commit, Mode),
    assertion(Branch == "main"),
    assertion(Commit == "abc123"),
    assertion(Mode == "process").

test(parse_query_empty_commit) :-
    parse_query("branch=dev", Branch, Commit, Mode),
    assertion(Branch == "dev"),
    assertion(Commit == ""),
    assertion(Mode == "process").

test(parse_query_empty_query_string) :-
    parse_query("", Branch, Commit, Mode),
    assertion(Branch == "main"),
    assertion(Commit == ""),
    assertion(Mode == "process").

test(parse_query_extracts_mode_next) :-
    parse_query("branch=main&commit=abc&mode=next", Branch, Commit, Mode),
    assertion(Branch == "main"),
    assertion(Commit == "abc"),
    assertion(Mode == "next").

test(parse_query_extracts_mode_first) :-
    parse_query("branch=main&commit=&mode=first", Branch, Commit, Mode),
    assertion(Branch == "main"),
    assertion(Commit == ""),
    assertion(Mode == "first").

test("commit_count_for_branch returns 1 for a freshly created database",
     [ setup((setup_temp_store(State),
              create_db_without_schema("admin", "countdb")
             )),
       cleanup(teardown_temp_store(State)),
       true(Count == 1)
     ]) :-
    commit_count_for_branch("admin/countdb/local/branch/main", "main", Count).

test("store_indices_for_branch returns false for a database without store_indices option",
     [ setup((setup_temp_store(State),
              create_db_without_schema("admin", "embeddb")
             )),
       cleanup(teardown_temp_store(State)),
       true(StoreIndices == false)
     ]) :-
    store_indices_for_branch("admin/embeddb/local/branch/main", "main", StoreIndices).

backdate_indexer_branch_history_touch(Path, Seconds) :-
    get_time(Now),
    Past is Now - Seconds,
    retractall(indexer_worker:indexer_branch_history_touch(Path, _)),
    assertz(indexer_worker:indexer_branch_history_touch(Path, Past)).

test(sweep_expires_only_idle_indexer_branch_histories,
     [cleanup((expire_indexer_branch_history("admin/sweepdb/local/branch/stale"),
               expire_indexer_branch_history("admin/sweepdb/local/branch/fresh")))]) :-
    Stale = "admin/sweepdb/local/branch/stale",
    Fresh = "admin/sweepdb/local/branch/fresh",
    empty_assoc(Map),
    store_branch_history(Stale, "stale-head", 'stale-uri', "stale-first", 1, Map),
    store_branch_history(Fresh, "fresh-head", 'fresh-uri', "fresh-first", 1, Map),
    backdate_indexer_branch_history_touch(Stale, 10_000),
    sweep_indexer_branch_history_cache,
    assertion(\+ indexer_worker:indexer_branch_history_cache(Stale, _, _, _, _, _)),
    assertion(\+ indexer_worker:indexer_branch_history_touch(Stale, _)),
    assertion(indexer_worker:indexer_branch_history_cache(Fresh, "fresh-head", _, "fresh-first", 1, _)),
    assertion(indexer_worker:indexer_branch_history_touch(Fresh, _)).

test("commit_count_cached refreshes branch history touch",
     [ setup((setup_temp_store(State),
              create_db_without_schema("admin", "cachetouchdb")
             )),
       cleanup((expire_indexer_branch_history("admin/cachetouchdb/local/branch/main"),
                teardown_temp_store(State))),
       true(Count == 1)
     ]) :-
    Path = "admin/cachetouchdb/local/branch/main",
    commit_count_cached(Path, "main", Count),
    backdate_indexer_branch_history_touch(Path, 10_000),
    commit_count_cached(Path, "main", _),
    indexer_worker:indexer_branch_history_touch(Path, Touched),
    get_time(Now),
    assertion(Now - Touched < 60).

:- end_tests(indexer_worker_tests).
