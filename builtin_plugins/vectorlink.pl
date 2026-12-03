:- module(vectorlink, [
    % Push driver
    io_push_delta/4,
    io_index_branch/3,
    io_index_branch/4,
    io_delete_branch_index/3,
    path_to_domain/2,
    validate_index_path/1,
    % Search fronting
    io_search_forward/7,
    io_suggest_forward/7,
    io_similar_forward/7,
    io_similar_forward_post/8,
    io_duplicates_forward/7,
    io_statistics_forward/6,
    io_statistics_for_domain/3,
    io_resolve_forward/7,
    io_compare_forward/4,
    io_compare_forward/5,
    io_embeddings_forward/8,
    io_delete_domain/2,
    ancestor_window/4,
    maybe_nudge_push/6,
    maybe_nudge_push_async/4,
    % Config
    vectorlink_endpoint/1,
    % Endpoint + tokenizer detection (boot auto-start, /api/info)
    embedding_endpoint_available/0,
    embedding_tokenizer_available/1,
    probe_cached/3,
    auto_configure_indexer/0,
    % Embedded-engine dispatch (also used by search_resolve)
    engine_http_open/3,
    clean_vectorlink_env/0
]).

/** <module> vectorlink plugin — push-based indexing + search fronting

Activates when TERMINUSDB_VECTORLINK_ENDPOINT is set. Provides:
- Push driver: GET /last-indexed → compute delta → POST /push (NDJSON stream)
- Auto-push-on-commit hook (fire-and-forget, never blocks commit)
- Search fronting: /api/search, /api/similar, /api/duplicates,
  /api/resolve, /api/statistics, /api/compare
- Post-delete hook: DELETE /domain on engine when data product is deleted
*/

:- use_module(core(plugin_api)).
% Readiness predicates are called qualified (readiness:...) rather than
% imported: plugin files load at runtime through load_files/2, where
% use_module(server(readiness)) re-resolves the source file against the
% saved image and spuriously warns that predicates are not exported.
% The readiness module itself is always loaded — src/server/main.pl
% imports it before plugins run.
:- use_module(core(api/api_indexer),
             [commit_ops_begin/0, commit_op/8,
              embedding_refresh_purge_types/6]).
:- use_module(core(api/api_access_control), [api_add_role/4]).
:- use_module(core(util)).
:- use_module(library(base64)).
:- use_module(library(json)).
:- use_module(library(http/http_client)).
:- use_module(library(http/http_open)).
:- use_module(library(http/http_header)).
:- use_module(library(http/http_authenticate), [http_authorization_data/2]).
:- use_module(library(http/http_stream)).
:- use_module(library(http/http_dispatch)).
:- use_module(library(http/http_parameters)).
:- use_module(library(http/thread_httpd)).
:- use_module(library(readutil)).
:- use_module(library(apply)).
:- use_module(library(apply_macros)).
:- use_module(library(yall)).
:- use_module(library(lists)).
:- use_module(library(dicts)).
:- use_module(library(url), [www_form_encode/2]).
:- use_module(library(aggregate)).
:- use_module(library(http/http_client), [http_read_data/3]).
:- use_module(library(process)).
:- use_module(library(readutil)).

% ==========================================================================
% Config predicates — plugin-owned, using generic plugin_api env helpers
% ==========================================================================

%% embedded_endpoint(-Endpoint) is det.
%
%  Marker endpoint returned by vectorlink_endpoint/1 when the embedded
%  backend (TERMINUSDB_INDEXER_BACKEND=vectorlink) is active. URLs built
%  on it are intercepted by engine_http_open/3 and dispatched in-process
%  to the embedded vectorlink engine via the $vectorlink FFI module.
embedded_endpoint('embedded://vectorlink').

vectorlink_endpoint(Endpoint) :-
    config:indexer_backend(vectorlink),
    !,
    embedded_endpoint(Endpoint).
vectorlink_endpoint(Endpoint) :-
    plugin_env('TERMINUSDB_VECTORLINK_ENDPOINT', Endpoint).

:- multifile plugins:vectorlink_admin_user/1.
plugins:vectorlink_admin_user(User) :-
    plugin_consume_env_default('TERMINUSDB_SEARCH_ADMIN_USER', admin, User).

:- multifile plugins:vectorlink_admin_secret/1.
plugins:vectorlink_admin_secret(Secret) :-
    plugin_consume_env_default('TERMINUSDB_SEARCH_ADMIN_SECRET', root, Secret).

clean_vectorlink_env :-
    abolish_plugin_env('TERMINUSDB_VECTORLINK_ENDPOINT'),
    abolish_plugin_env_default('TERMINUSDB_SEARCH_ADMIN_USER', admin),
    abolish_plugin_env_default('TERMINUSDB_SEARCH_ADMIN_SECRET', root),
    unsetenv('TERMINUSDB_VECTORLINK_ENDPOINT'),
    unsetenv('TERMINUSDB_SEARCH_ADMIN_USER'),
    unsetenv('TERMINUSDB_SEARCH_ADMIN_SECRET').

% ==========================================================================
% HTTP Basic auth header for vectorlink calls
% ==========================================================================

vectorlink_auth_header(authorization(basic(User, Secret))) :-
    plugins:vectorlink_admin_user(User),
    plugins:vectorlink_admin_secret(Secret).

% ==========================================================================
% Engine transport — http_open/3 or in-process dispatch
% ==========================================================================

%% engine_http_open(+URL, -In, +Options) is det.
%
%  Drop-in replacement for http_open/3 covering the option subset this
%  plugin uses: method/1, post/1, request_header/1, status_code/1,
%  header/2, timeout/1 and authorization/1. URLs on the embedded marker
%  endpoint are dispatched in-process to the embedded vectorlink engine
%  through the $vectorlink FFI module; every other URL is delegated to
%  http_open/3 unchanged.
%
%  The response body streams through a kernel pipe pumped by the Rust
%  runtime — In is a real fd-backed stream with the same semantics as an
%  http_open socket stream, so lazy consumers (e.g. stream_ndjson_from/2)
%  get true backpressure.
%
%  Trust note: the embedded router is built without the engine's auth
%  gate — in-process calls are trusted because callers are already
%  authorized at the TerminusDB API layer. Consequently every dynamic
%  value embedded in an engine URL MUST be passed through
%  plugin_api:encode_query_value/2 — a raw value could smuggle extra
%  query params (e.g. a different domain) past TerminusDB ACL checks.
engine_http_open(URL, In, Options) :-
    embedded_endpoint(Prefix),
    atom_concat(Prefix, Path_Query, URL),
    % Require a path boundary so look-alike prefixes
    % (e.g. embedded://vectorlink2) are not intercepted.
    sub_atom(Path_Query, 0, 1, _, '/'),
    !,
    embedded_http_open(Path_Query, In, Options).
engine_http_open(URL, In, Options) :-
    http_open(URL, In, Options).

%% embedded_http_open(+Path_Query, -In, +Options) is det.
embedded_http_open(Path_Query, In, Options) :-
    embedded_request_parts(Options, Method, Headers, Body),
    embedded_dispatch(Method, Path_Query, Headers, Body, Meta, In),
    embedded_unify_options(Meta, Options).

%% embedded_request_parts(+Options, -Method, -Headers, -Body) is det.
%
%  Extracts method, request headers and body from the http_open option
%  subset. Body is `none` for requests without a payload; Headers is a
%  list of Name=Value pairs. The authorization/1 option is skipped — the
%  embedded router needs no credentials.
embedded_request_parts(Options, Method, Headers, Body) :-
    (   memberchk(post(Data), Options)
    ->  embedded_post_body(Data, Body, Post_Content_Type)
    ;   Body = none,
        Post_Content_Type = none
    ),
    (   memberchk(method(Method), Options)
    ->  true
    ;   Body \== none
    ->  Method = post
    ;   Method = get
    ),
    findall(Name=Value, member(request_header(Name=Value), Options), Pairs),
    (   Post_Content_Type \== none,
        \+ memberchk(request_header('Content-Type'=_), Options)
    ->  Headers = ['Content-Type'=Post_Content_Type | Pairs]
    ;   Headers = Pairs
    ).

embedded_post_body(json(Dict), Body, 'application/json') :-
    !,
    atom_json_dict(Body, Dict, []).
embedded_post_body(string(S), S, 'text/plain') :- !.
embedded_post_body(atom(A), A, 'text/plain') :- !.
embedded_post_body(codes(C), S, 'text/plain') :-
    string_codes(S, C).

%% embedded_await_engine(+Method, +Path_Query) is det.
%
%  Holds the request while the embedded engine is still initializing —
%  the readiness registry marks `vectorlink` pending as soon as the
%  backend is selected, so a request that beats the startup hook waits
%  for the engine instead of racing it. Throws
%  vectorlink_engine_unavailable/2 when initialization failed and
%  vectorlink_engine_init_timeout/2 when the wait deadline expires.
%  When the component was never registered (e.g. unit tests), returns
%  immediately and dispatch fails fast as before.
embedded_await_engine(Method, Path_Query) :-
    readiness:await_readiness(vectorlink, Outcome),
    (   Outcome == ready
    ->  true
    ;   Outcome = failed(_)
    ->  throw(error(vectorlink_engine_unavailable(Method, Path_Query), _))
    ;   throw(error(vectorlink_engine_init_timeout(Method, Path_Query), _))
    ).

%% embedded_dispatch(+Method, +Path_Query, +Headers, +Body, -Meta, -In) is det.
%
%  Calls $vectorlink:vectorlink_request/6, parses the metadata JSON
%  `{"status":N,"headers":{...}}` and wraps the returned read fd as a
%  Prolog stream via $appserver:appserver_open_fd_stream/4 — the same
%  fd-stream mechanism the request worker pool uses for handler output.
%  Throws vectorlink_engine_unavailable/2 when the FFI is missing or the
%  engine cannot serve the request.
embedded_dispatch(Method, Path_Query, Headers, Body, Meta, In) :-
    embedded_await_engine(Method, Path_Query),
    (   current_predicate('$vectorlink':vectorlink_request/6),
        current_predicate('$appserver':appserver_open_fd_stream/4),
        embedded_headers_json(Headers, Headers_Arg),
        embedded_body_arg(Body, Body_Arg),
        '$vectorlink':vectorlink_request(Method, Path_Query, Headers_Arg,
                                         Body_Arg, Meta_Json, Read_Fd)
    ->  (   catch(atom_json_dict(Meta_Json, Meta, [default_tag(json)]),
                  _, fail),
            '$appserver':appserver_open_fd_stream(Read_Fd, read, utf8, In)
        ->  % The stream wraps a dup() of the fd — release the original.
            catch('$appserver':appserver_close_fd(Read_Fd), _, true)
        ;   % Open failed — closing the fd makes the pump see EPIPE.
            catch('$appserver':appserver_close_fd(Read_Fd), _, true),
            throw(error(vectorlink_engine_unavailable(Method, Path_Query), _))
        )
    ;   throw(error(vectorlink_engine_unavailable(Method, Path_Query), _))
    ).

embedded_headers_json([], none) :- !.
embedded_headers_json(Pairs, Json) :-
    dict_create(Dict, json, Pairs),
    atom_json_dict(Json, Dict, []).

embedded_body_arg(none, none) :- !.
embedded_body_arg(Body, Body).

%% embedded_unify_options(+Resp, +Options) is det.
%
%  Unifies the status_code/1 and header/2 output options the caller
%  supplied, mirroring http_open/3 semantics: a header/2 whose name is
%  absent from the response leaves the value unbound.
embedded_unify_options(Resp, Options) :-
    (   memberchk(status_code(Status_Var), Options)
    ->  Status_Var = Resp.status
    ;   true
    ),
    forall(member(header(Name, Value), Options),
           embedded_header_value(Resp.headers, Name, Value)).

%% embedded_header_value(+Headers, +Name, ?Value) is semidet.
%
%  Looks up Name (e.g. terminusdb_data_version) in the response headers
%  dict, whose keys are lowercase and hyphenated. Leaves Value unbound
%  when the header is absent.
embedded_header_value(Headers, Name, Value) :-
    downcase_atom(Name, Lower),
    atomic_list_concat(Parts, '_', Lower),
    atomic_list_concat(Parts, '-', Key),
    (   get_dict(Key, Headers, Value)
    ->  true
    ;   true
    ).

% ==========================================================================
% Embedding queries + api_index_jobs (moved from api_indexer.pl)
% ==========================================================================

embedding_type_queries(Commit_Descriptor, TypeQueries) :-
    open_descriptor(Commit_Descriptor, Transaction),
    database_schema(Transaction, Schema),
    findall(
        Type-Query-Template,
        (   xrdf(Schema, Type, sys:metadata, _),
            schema_metadata_descriptor(Schema, Type, metadata(Metadata)),
            get_dict(embedding, Metadata, Embedding),
            get_dict(query, Embedding, Query),
            (   get_dict(template, Embedding, Template)
            ->  true
            ;   Template = none)),
        TypeQueries
    ).

api_indexable(some(Previous_Commit_Id), Descriptor, Commit_Id, Type, Operation) :-
    commits_changed_id(Descriptor, Previous_Commit_Id, Commit_Id, Id,
                       options{ type: Type }),
    resolve_relative_descriptor(Descriptor,
                                ["commit", Commit_Id],
                                After_Commit_Descriptor),
    resolve_relative_descriptor(Descriptor,
                                ["commit", Previous_Commit_Id],
                                Before_Commit_Descriptor),
    (   ask(After_Commit_Descriptor,
            t(Id, rdf:type, _))
    ->  (   ask(Before_Commit_Descriptor,
                t(Id, rdf:type, _))
        ->  Operation = json{ op: 'Changed',
                              id: Id }
        ;   Operation = json{ op: 'Inserted',
                              id: Id }
        )
    ;   Operation = json{ op: 'Deleted',
                          id: Id }
    ).
api_indexable(none, Descriptor, Commit_Id, Type, Operation) :-
    resolve_relative_descriptor(Descriptor,
                                ["commit", Commit_Id],
                                Commit_Descriptor),
    ask(Commit_Descriptor, t(Id, rdf:type, Type),[compress_prefixes(false)]),
    Operation = json{ op: 'Inserted',
                      id: Id }.

:- meta_predicate api_index_jobs(+, +, +, 1, +, +, +, +).
api_index_jobs(System_DB, Auth, Stream, Prelude, Path, Commit_Id, Maybe_Previous_Commit_Id, _Options) :-
    do_or_die(
        is_super_user(Auth),
        error(indexing_requires_superuser, _)
    ),
    resolve_absolute_string_descriptor(Path, Descriptor),
    resolve_relative_descriptor(Descriptor,
                                ["commit", Commit_Id],
                                Commit_Descriptor),
    embedding_type_queries(Commit_Descriptor, TypeQueries),
    open_descriptor(Commit_Descriptor, Transaction),
    call(Prelude, Stream),
    % Path 1: schema-defined embedding queries (+ schema-change refresh/purge)
    (   Maybe_Previous_Commit_Id = none
    ->  RefreshTypes = [], PurgeTypes = []
    ;   embedding_refresh_purge_types(Transaction, Descriptor,
                                      Commit_Id, TypeQueries,
                                      RefreshTypes, PurgeTypes)
    ),
    (   TypeQueries = [], RefreshTypes = [], PurgeTypes = []
    ->  true
    ;   maplist([Type-Query-_Template, Type-Query]>>true,
                TypeQueries,
                Queries),
        convlist([Type-Query-Template, Type-Template]>>ground(Template),
                 TypeQueries,
                 Templates),
        all_class_frames(Transaction, Frames, [compress_ids(true),expand_abstract(true),simple(true)]),
        '$embedding':embedding_context(System_DB, Transaction, Templates, Queries, Frames, Embedding_Context),
        commit_ops_begin,
        forall(
            commit_op(Transaction, Descriptor, Commit_Id, TypeQueries,
                      Maybe_Previous_Commit_Id, RefreshTypes, PurgeTypes,
                      Type-Operation),
            (   get_dict(op, Operation, Op),
                ignore(get_dict(id, Operation, Id)),
                '$embedding':write_op_for(Stream, System_DB, Transaction, Embedding_Context, Type, Id, Op),
                flush_output(Stream)
            )
        )
    ),
    % Path 2: JSONDocument fallback via plugin embedding_for_type
    forall(
        (   resolve_relative_descriptor(Descriptor,
                                        ["commit", Commit_Id],
                                        Path2_Commit_Descriptor),
            ask(Path2_Commit_Descriptor,
                t(Id, rdf:type, 'http://terminusdb.com/schema/sys#JSONDocument'),
                [compress_prefixes(true)]),
            Operation = json{op:'Inserted', id:Id}
        ),
        (   get_dict(op, Operation, Op),
            get_dict(id, Operation, Id),
            (   member(Op, ['Inserted', 'Changed'])
            ->  get_document(Transaction, Id, Document),
                (   plugins:embedding_for_type(_, _, Document, EmbeddingString),
                    EmbeddingString \= ''
                ->  atom_string(EmbeddingString, EmbStr),
                    with_output_to(string(JsonLine),
                                   json_write(current_output,
                                              json{op:Op, id:Id, string:EmbStr},
                                              [width(0)])),
                    format(Stream, '~s~n', [JsonLine]),
                    flush_output(Stream)
                ;   plugins:embedding_for_type(_, Document, EmbeddingString),
                    EmbeddingString \= ''
                ->  atom_string(EmbeddingString, EmbStr2),
                    with_output_to(string(JsonLine2),
                                   json_write(current_output,
                                              json{op:Op, id:Id, string:EmbStr2},
                                              [width(0)])),
                    format(Stream, '~s~n', [JsonLine2]),
                    flush_output(Stream)
                ;   true
                )
            ;   with_output_to(string(JsonLine3),
                               json_write(current_output,
                                          json{op:Op, id:Id},
                                          [width(0)])),
                format(Stream, '~s~n', [JsonLine3]),
                flush_output(Stream)
            )
        )
    ).

% ==========================================================================
% Push driver (moved from api_indexer.pl)
% ==========================================================================

:- multifile http:post_data_hook/3.

http:post_data_hook(ndjson_push(Producer), Out, _HdrExtra) :-
    plugin_api:stream_ndjson(Out, Producer).

build_last_indexed_url(Endpoint, Domain, Branch, URL) :-
    plugin_api:encode_query_value(Domain, Enc_Domain),
    plugin_api:encode_query_value(Branch, Enc_Branch),
    format(atom(URL), "~w/last-indexed?domain=~w&branch=~w",
           [Endpoint, Enc_Domain, Enc_Branch]).

tdb_http_get(URL, Status, Body) :-
    vectorlink_auth_header(authorization(basic(User, Secret))),
    format(atom(Creds), "~w:~w", [User, Secret]),
    base64(Creds, B64),
    format(atom(AuthHeader), "Basic ~w", [B64]),
    setup_call_cleanup(
        engine_http_open(URL, In,
                  [ request_header('Authorization'=AuthHeader),
                    request_header('Accept'='application/json'),
                    status_code(Status),
                    timeout(30) ]),
        read_string(In, _, Body),
        close(In)).

io_get_last_indexed(Endpoint, Domain, Branch, Result) :-
    build_last_indexed_url(Endpoint, Domain, Branch, URL),
    tdb_http_get(URL, Status, Body_String),
    do_or_die(
        Status =:= 200,
        error(vectorlink_last_indexed_failed(Status, Body_String), _)),
    atom_json_dict(Body_String, Result, [default_tag(json)]).

io_stream_push(Endpoint, Domain, Branch, Target_Commit,
               Parent_Commit_Or_Empty, System_DB, Auth, Path,
               Maybe_Previous_Commit_Id, Commit_Id, Result) :-
    build_push_url(Endpoint, Domain, Branch, Target_Commit,
                   Parent_Commit_Or_Empty, URL),
    % Buffer NDJSON to temp file, then POST via http_open.
    % Use tmp_file_stream instead of with_output_to to avoid current_output
    % redirection issues in detached threads.
    setup_call_cleanup(
        tmp_file_stream(text, NDFile, NDStream),
        (   set_stream(NDStream, encoding(utf8)),
            vectorlink:api_index_jobs(
                System_DB,
                Auth,
                NDStream,
                [_S]>>true,
                Path,
                Commit_Id,
                Maybe_Previous_Commit_Id,
                []),
            close(NDStream),
            read_file_to_string(NDFile, NDJSON_Body, []),
            delete_file(NDFile)
        ),
        (   catch(close(NDStream), _, true),
            catch(delete_file(NDFile), _, true)
        )),
    vectorlink_auth_header(authorization(basic(User, Secret))),
    format(atom(Creds), "~w:~w", [User, Secret]),
    base64(Creds, B64),
    format(atom(AuthHeader), "Basic ~w", [B64]),
    setup_call_cleanup(
        engine_http_open(URL, In,
                  [ method(post),
                    post(string(NDJSON_Body)),
                    request_header('Authorization'=AuthHeader),
                    request_header('Content-Type'='application/x-ndjson'),
                    status_code(Status) ]),
        read_stream_to_final_status(In, Status, Result),
        close(In)).

handle_push_response(200, Task_Id, accepted(Task_Id)) :- !.
handle_push_response(409, _Body, conflict_already_pushed) :- !.
handle_push_response(Status, Body, _) :-
    throw(error(vectorlink_push_failed(Status, Body), _)).

%% Read NDJSON progress lines from a streaming push response.
%% The stream sends {"status":"progress",...} lines and ends with
%% either {"status":"complete",...} or {"status":"error",...}.
%% On 409 (conflict), the body is a plain error string (no stream).
read_stream_to_final_status(In, 409, conflict_already_pushed) :-
    !,
    read_string(In, _, _Body),
    close(In).
read_stream_to_final_status(In, Status, Result) :-
    Status >= 200, Status < 300,
    !,
    read_ndjson_lines(In, Lines),
    (   member(Line, Lines),
        atom_json_dict(Line, Dict, [default_tag(json)]),
        get_dict(status, Dict, complete)
    ->  get_dict(task_id, Dict, TaskId),
        Result = accepted(TaskId)
    ;   member(Line, Lines),
        atom_json_dict(Line, Dict, [default_tag(json)]),
        get_dict(status, Dict, error)
    ->  (   get_dict(error, Dict, ErrMsg)
        ->  true
        ;   ErrMsg = "unknown error"
        ),
        throw(error(vectorlink_push_failed(200, ErrMsg), _))
    ;   throw(error(vectorlink_push_stream_unexpected(Lines), _))
    ).
read_stream_to_final_status(In, Status, _) :-
    read_string(In, _, Body),
    close(In),
    throw(error(vectorlink_push_failed(Status, Body), _)).

%% Read all lines from a stream into a list of atom strings.
read_ndjson_lines(In, Lines) :-
    read_ndjson_lines_(In, [], Lines).

read_ndjson_lines_(In, Acc, Lines) :-
    (   at_end_of_stream(In)
    ->  reverse(Acc, Lines)
    ;   read_line_to_string(In, LineStr),
        (   LineStr = end_of_file
        ->  reverse(Acc, Lines)
        ;   atom_string(LineAtom, LineStr),
            read_ndjson_lines_(In, [LineAtom|Acc], Lines)
        )
    ).

io_await_task_completion(Endpoint, Task_Id) :-
    io_await_task_completion_(Endpoint, Task_Id, 0.1, 60).

io_await_task_completion_(_Endpoint, Task_Id, _Backoff, 0) :-
    !,
    throw(error(vectorlink_task_poll_timeout(Task_Id), _)).
io_await_task_completion_(Endpoint, Task_Id, Backoff, Retries_Left) :-
    io_check_task(Endpoint, Task_Id, Status),
    (   Status = complete
    ->  true
    ;   Status = error(ErrorMsg)
    ->  throw(error(vectorlink_task_failed(Task_Id, ErrorMsg), _))
    ;   Status = pending
    ->  sleep(Backoff),
        Next_Backoff is min(Backoff * 2, 2.0),
        Next_Retries is Retries_Left - 1,
        io_await_task_completion_(Endpoint, Task_Id, Next_Backoff, Next_Retries)
    ;   throw(error(vectorlink_task_unknown_status(Task_Id, Status), _))
    ).

io_check_task(Endpoint, Task_Id, Status) :-
    plugin_api:encode_query_value(Task_Id, Enc_Task_Id),
    format(atom(URL), "~w/check?task_id=~w", [Endpoint, Enc_Task_Id]),
    vectorlink_auth_header(authorization(basic(User, Secret))),
    format(atom(Creds), "~w:~w", [User, Secret]),
    base64(Creds, B64),
    format(atom(AuthHeader), "Basic ~w", [B64]),
    catch(
        (   setup_call_cleanup(
                engine_http_open(URL, In,
                          [request_header('Authorization'=AuthHeader),
                           status_code(Http_Status)]),
                read_string(In, _, Body_String),
                close(In)),
            interpret_check_response(Http_Status, Body_String, Status)
        ),
        Error,
        (   Error = error(existence_error(url, _), _)
        ->  throw(error(vectorlink_check_failed(0, 'connection failed'), _))
        ;   throw(Error)
        )
    ).

interpret_check_response(200, Body_String, Status) :-
    !,
    atom_json_dict(Body_String, Dict, [default_tag(json)]),
    get_dict(status, Dict, Status_Tag_Raw),
    (   atom(Status_Tag_Raw)
    ->  Status_Tag = Status_Tag_Raw
    ;   atom_string(Status_Tag, Status_Tag_Raw)
    ),
    (   Status_Tag == 'Complete'
    ->  Status = complete
    ;   Status_Tag == 'Pending'
    ->  Status = pending
    ;   throw(error(vectorlink_check_unexpected_status(Status_Tag, Body_String), _))
    ).
interpret_check_response(500, Body_String, error(Body_String)) :- !.
interpret_check_response(404, Body_String, error(Body_String)) :- !.
interpret_check_response(Other_Status, Body_String, _) :-
    throw(error(vectorlink_check_failed(Other_Status, Body_String), _)).

io_resolve_409(Endpoint, Domain, Branch, Commit) :-
    io_poll_until_indexed(Endpoint, Domain, Branch, Commit, 0.2, 30).

io_poll_until_indexed(_Endpoint, _Domain, _Branch, _Commit, _Backoff, 0) :-
    !,
    throw(error(vectorlink_409_resolution_timeout, _)).
io_poll_until_indexed(Endpoint, Domain, Branch, Commit, Backoff, Retries) :-
    io_get_last_indexed(Endpoint, Domain, Branch, Result),
    get_dict(commit, Result, Engine_Commit_Raw),
    normalise_commit_value(Engine_Commit_Raw, Engine_Commit),
    (   Engine_Commit \== null,
        Engine_Commit == Commit
    ->  true
    ;   sleep(Backoff),
        Next_Backoff is min(Backoff * 2, 2.0),
        Next_Retries is Retries - 1,
        io_poll_until_indexed(Endpoint, Domain, Branch, Commit,
                              Next_Backoff, Next_Retries)
    ).

io_handle_push_result(_Endpoint, _Domain, _Branch, _Commit, accepted(_Task_Id)) :-
    !.
%% Pipeline already completed by the time we get accepted(Task_Id)
%% in streaming mode. No polling needed.
io_handle_push_result(Endpoint, Domain, Branch, Commit, conflict_already_pushed) :-
    !,
    io_resolve_409(Endpoint, Domain, Branch, Commit).

build_push_url(Endpoint, Domain, Branch, Target_Commit, none, URL) :-
    !,
    plugin_api:encode_query_value(Domain, Enc_Domain),
    plugin_api:encode_query_value(Branch, Enc_Branch),
    plugin_api:encode_query_value(Target_Commit, Enc_Target),
    format(atom(URL),
           "~w/push?domain=~w&branch=~w&target_commit=~w&stream=true",
           [Endpoint, Enc_Domain, Enc_Branch, Enc_Target]).
build_push_url(Endpoint, Domain, Branch, Target_Commit, Parent_Commit, URL) :-
    plugin_api:encode_query_value(Domain, Enc_Domain),
    plugin_api:encode_query_value(Branch, Enc_Branch),
    plugin_api:encode_query_value(Target_Commit, Enc_Target),
    plugin_api:encode_query_value(Parent_Commit, Enc_Parent),
    format(atom(URL),
           "~w/push?domain=~w&branch=~w&target_commit=~w&parent_commit=~w&stream=true",
           [Endpoint, Enc_Domain, Enc_Branch, Enc_Target, Enc_Parent]).

normalise_commit_value(@(null), null) :- !.
normalise_commit_value(null, null) :- !.
normalise_commit_value(Atom, String) :-
    atom(Atom),
    !,
    atom_string(Atom, String).
normalise_commit_value(String, String) :-
    string(String).

io_push_delta_(_Endpoint, _Domain, _Branch_Name, Head_Commit_Id,
               _Head_Commit_Uri, Engine_Commit,
               _Repository_Descriptor, _System_DB, _Auth, _Path) :-
    Engine_Commit \== null,
    Engine_Commit == Head_Commit_Id,
    !.

io_push_delta_(Endpoint, Domain, Branch_Name, Head_Commit_Id,
               _Head_Commit_Uri, null,
               _Repository_Descriptor, System_DB, Auth, Path) :-
    !,
    io_stream_push(Endpoint, Domain, Branch_Name, Head_Commit_Id,
                   none, System_DB, Auth, Path,
                   none, Head_Commit_Id, Result),
    io_handle_push_result(Endpoint, Domain, Branch_Name, Head_Commit_Id, Result).

io_push_delta_(Endpoint, Domain, Branch_Name, Head_Commit_Id,
               Head_Commit_Uri, Engine_Commit,
               Repository_Descriptor, System_DB, Auth, Path) :-
    Engine_Commit \== null,
    % RACE GUARD: re-check /last-indexed before pushing. A concurrent
    % auto-push worker may have already pushed this commit between our
    % first check and now. If the engine is already at HEAD, return success.
    (   io_get_last_indexed(Endpoint, Domain, Branch_Name, Recheck),
        get_dict(commit, Recheck, Recheck_Commit_Raw),
        normalise_commit_value(Recheck_Commit_Raw, Recheck_Commit),
        Recheck_Commit \== null,
        Recheck_Commit == Head_Commit_Id
    ->  true
    ;   commit_uri_to_history_commit_ids(Repository_Descriptor,
                                         Head_Commit_Uri,
                                         History_Oldest_First),
        commits_after(Engine_Commit, History_Oldest_First, Forward_Range),
        do_or_die(
            Forward_Range \== [],
            error(vectorlink_push_no_forward_range(Engine_Commit), _)),
        io_push_commit_chain(Endpoint, Domain, Branch_Name,
                             Engine_Commit, Forward_Range,
                             System_DB, Auth, Path)
    ).

commits_after(Last_Commit, History, Forward_Range) :-
    (   append(_, [Last_Commit | Forward_Range], History)
    ->  true
    ;   throw(error(vectorlink_last_indexed_not_in_history(Last_Commit), _))
    ).

io_push_commit_chain(_Endpoint, _Domain, _Branch, _Parent, [],
                     _System_DB, _Auth, _Path) :- !.
io_push_commit_chain(Endpoint, Domain, Branch, Parent_Commit,
                     [Commit | Rest], System_DB, Auth, Path) :-
    io_stream_push(Endpoint, Domain, Branch, Commit,
                   Parent_Commit, System_DB, Auth, Path,
                   some(Parent_Commit), Commit, Result),
    io_handle_push_result(Endpoint, Domain, Branch, Commit, Result),
    io_push_commit_chain(Endpoint, Domain, Branch, Commit,
                         Rest, System_DB, Auth, Path).

descriptor_graphspec(Descriptor, GraphSpec) :-
    plugin_api:descriptor_to_path(Descriptor, GraphSpec).

path_to_domain(Path, Domain) :-
    pattern_string_split("/", Path, Segments_Unfiltered),
    exclude(=(""), Segments_Unfiltered, Segments),
    do_or_die(
        Segments = [Org, DB | _],
        error(invalid_path_for_domain(Path), _)),
    format(atom(Domain), "~w/~w", [Org, DB]).

%% descriptor_domain(+Descriptor, -Domain) is det.
%
%  Extracts the org/db domain from a descriptor, matching what the
%  Rust indexer pushes to vectorlink (BranchKey::domain()).
descriptor_domain(Descriptor, Domain) :-
    plugin_api:descriptor_to_path(Descriptor, Path),
    path_to_domain(Path, Domain).

validate_index_path(Path) :-
    (   atom(Path)
    ->  atom_string(Path, Path_String)
    ;   Path_String = Path
    ),
    pattern_string_split("/", Path_String, Segments_Unfiltered),
    exclude(=(""), Segments_Unfiltered, Segments),
    length(Segments, N),
    validate_index_segments(N, Segments, Path).

validate_index_segments(2, [_Org, _DB], _Path) :- !.
validate_index_segments(5, [_Org, _DB, _Repo, Seg4, _Name], Path) :-
    !,
    text_to_string(Seg4, Seg4_Str),
    (   Seg4_Str == "branch"
    ->  true
    ;   Seg4_Str == "commit"
    ->  true
    ;   throw(error(invalid_index_path(Path,
                        bad_segment_4(Seg4, expected_branch_or_commit)), _))
    ).
validate_index_segments(N, _Segments, Path) :-
    throw(error(invalid_index_path(Path,
                    wrong_segment_count(N, expected_2_or_5)), _)).

%% branch_path_for_notify(+Path, +Branch_Name, -Branch_Path) is det.
%
%  Normalises a path to the 5-segment branch form (org/db/local/branch/name)
%  used by indexer_notify. If Path is already a 5-segment branch path, it is
%  returned as-is. If Path is a 2-segment org/db path, /local/branch/Branch_Name
%  is appended. Other path forms are rejected via validate_index_path.
%
%  This replaces the old atom_concat(_, '/local/branch/', Path) substring
%  check which could be tricked by a database named "local" and could double
%  paths when called with a full branch path from search handlers.
branch_path_for_notify(Path, Branch_Name, Branch_Path) :-
    validate_index_path(Path),
    (   atom(Path)
    ->  atom_string(Path, Path_String)
    ;   Path_String = Path
    ),
    pattern_string_split("/", Path_String, Segments_Unfiltered),
    exclude(=(""), Segments_Unfiltered, Segments),
    length(Segments, N),
    (   N =:= 5
    ->  nth1(4, Segments, Seg4),
        text_to_string(Seg4, Seg4_Str),
        (   Seg4_Str == "branch"
        ->  Branch_Path = Path
        ;   Seg4_Str == "commit"
        ->  nth1(1, Segments, Org),
            nth1(2, Segments, DB),
            nth1(3, Segments, Repo),
            format(atom(Branch_Path), "~w/~w/~w/branch/~w", [Org, DB, Repo, Branch_Name])
        ;   throw(error(invalid_index_path(Path,
                            bad_segment_4(Seg4, expected_branch_or_commit)), _))
        )
    ;   N =:= 2
    ->  format(atom(Branch_Path), "~w/local/branch/~w", [Path, Branch_Name])
    ).

io_push_delta(_System_DB, _Auth, Path, Branch_Name) :-
    branch_path_for_notify(Path, Branch_Name, Branch_Path),
    do_or_die(
        vectorlink_endpoint(_Endpoint),
        error(vectorlink_endpoint_not_configured(io_push_delta), _)),
    (   plugin_api:indexer_available
    ->  (   api_indexer:schema_store_clustering_for_path(Path, Store_Clustering),
            plugin_api:indexer_notify(Branch_Path, Branch_Name, Store_Clustering, true)
        ->  true
        ;   throw(error(indexer_notify_failed(io_push_delta), _))
        )
    ;   throw(error(indexer_ffi_not_loaded(io_push_delta), _))
    ).

io_index_branch(System_DB, Auth, Path) :-
    io_index_branch(System_DB, Auth, Path, _Target_Commit).

%% io_index_branch(+System_DB, +Auth, +Path, -Target_Commit) is det.
%%
%%  Catch-up trigger: asks the engine to index every commit from its
%%  last-indexed one to HEAD — never blocks, never rebuilds (a rebuild
%%  is io_delete_branch_index/3 + this). Has_Embeddings=true so manual
%%  indexing covers schemas with embedding metadata but no
%%  store_indices. Target_Commit is the branch head at trigger time.
io_index_branch(System_DB, Auth, Path, Target_Commit) :-
    validate_index_path(Path),
    do_or_die(
        vectorlink_endpoint(_Endpoint),
        error(vectorlink_endpoint_not_configured(io_index_branch), _)),
    plugin_api:resolve_descriptor_action_auth(
        '@schema':'Action/reindex_write', System_DB, Auth, Path, Descriptor),
    do_or_die(
        (   branch_descriptor{branch_name: Branch_Name} :< Descriptor
        ->  true
        ;   commit_descriptor{repository_descriptor: Repo_Desc, commit_id: Commit_Id} :< Descriptor
        ->  branch_for_commit(Repo_Desc, Commit_Id, Branch_Name)
        ),
        error(push_requires_branch_descriptor(Path), _)),
    (   branch_head_commit(Descriptor.repository_descriptor, Branch_Name, Head_Uri)
    ->  commit_id_uri(Descriptor.repository_descriptor, Target_Commit, Head_Uri)
    ;   Target_Commit = null
    ),
    vectorlink:branch_path_for_notify(Path, Branch_Name, Branch_Path),
    % Hold the trigger until the engine transport exists — without this a
    % POST landing inside the detached init window would 200 while the
    % notify can only be parked, so the caller gets no signal that indexing
    % has not actually started. No-op when the component is undeclared
    % (remote HTTP backend).
    embedded_await_engine(post, Path),
    (   plugin_api:indexer_available
    ->  (   api_indexer:schema_store_clustering_for_path(Path, Store_Clustering),
            plugin_api:indexer_notify(Branch_Path, Branch_Name, Store_Clustering, true)
        ->  true
        ;   throw(error(indexer_notify_failed(io_index_branch), _))
        )
    ;   throw(error(indexer_ffi_not_loaded(io_index_branch), _))
    ).

%% io_delete_branch_index(+System_DB, +Auth, +Path) is det.
%%
%%  Wipe the branch's domain index — the wipe half of an explicit
%%  rebuild. On a read-only instance enqueues a delete handoff task.
io_delete_branch_index(System_DB, Auth, Path) :-
    plugin_api:resolve_descriptor_action_auth(
        '@schema':'Action/reindex_write', System_DB, Auth, Path, Descriptor),
    do_or_die(
        vectorlink_endpoint(Endpoint),
        error(vectorlink_endpoint_not_configured(io_delete_branch_index), _)),
    descriptor_domain(Descriptor, Domain),
    (   plugin_api:indexer_engine_read_only
    ->  plugin_api:indexer_enqueue_delete(Domain)
    ;   io_delete_domain(Endpoint, Domain)
    ).

%% branch_for_commit(+Repo_Desc, +Commit_Id, -Branch_Name) is semidet.
%
%  Find a branch that contains Commit_Id in its history.
%  Tries each branch in the repository and returns the first whose
%  commit history includes Commit_Id. This handles both the case where
%  the commit is the current branch head and where it is an older commit
%  (e.g. when indexing from the commit explorer view).
branch_for_commit(Repo_Desc, Commit_Id, Branch_Name) :-
    commit_id_uri(Repo_Desc, Commit_Id, Commit_Uri),
    has_branch(Repo_Desc, Branch_Name),
    branch_head_commit(Repo_Desc, Branch_Name, Head_Uri),
    (   Head_Uri == Commit_Uri
    ->  true
    ;   commit_uri_to_history_commit_ids(Repo_Desc, Head_Uri, History_Ids),
        member(Commit_Id, History_Ids)
    ),
    !.

% ==========================================================================
% Auto-push-on-commit hook
% ==========================================================================
% NOTE: The post_commit_hook and validation_is_index_enabled are defined in
% src/core/api/api_indexer.pl. That version calls indexer_notify/3 (Rust FFI)
% directly — no curl subprocess, no detached threads, no stream race.
% The Rust IndexerRegistry handles NDJSON generation, HTTP streaming, and
% 409 resolution internally via reqwest.

% ==========================================================================
% Search fronting (moved from api_search.pl)
% ==========================================================================

assert_search_backend :-
    do_or_die(
        vectorlink_endpoint(_),
        error(search_requires_vectorlink_backend, _)).

search_auth_header(authorization(basic(User, Secret))) :-
    plugins:vectorlink_admin_user(User),
    plugins:vectorlink_admin_secret(Secret).

ancestor_window(Repository_Descriptor, Head_Commit_Uri, Max_Count, Ancestors) :-
    commit_uri_to_history_commit_ids(Repository_Descriptor,
                                     Head_Commit_Uri,
                                     History_Oldest_First),
    reverse(History_Oldest_First, History_Newest_First),
    (   History_Newest_First = [_Head | Rest]
    ->  length_bounded_prefix(Rest, Max_Count, Ancestors)
    ;   Ancestors = []
    ).

length_bounded_prefix(List, Max, Prefix) :-
    length(List, Len),
    (   Len =< Max
    ->  Prefix = List
    ;   length(Prefix, Max),
        append(Prefix, _, List)
    ).

%% search_ref_param(+Search_Ref, -ParamString) is det.
%
%  Builds the query parameter string for either a commit or branch reference.
%  commit(Commit_Id) → "&commit=<id>"
%  branch(Branch_Name) → "&branch=<name>"
search_ref_param(commit(Commit), ParamString) :-
    plugin_api:encode_query_value(Commit, Enc),
    format(atom(ParamString), "&commit=~w", [Enc]).
search_ref_param(branch(Branch), ParamString) :-
    plugin_api:encode_query_value(Branch, Enc),
    format(atom(ParamString), "&branch=~w", [Enc]).

build_search_url(Endpoint, Domain, Search_Ref, Ancestors, URL) :-
    plugin_api:encode_query_value(Domain, Enc_Domain),
    search_ref_param(Search_Ref, Ref_Params),
    ancestor_query_params(Ancestors, Ancestor_Params),
    format(atom(URL), "~w/search?domain=~w~w~w",
           [Endpoint, Enc_Domain, Ref_Params, Ancestor_Params]).

build_similar_url(Endpoint, Domain, Search_Ref, Ancestors, URL) :-
    plugin_api:encode_query_value(Domain, Enc_Domain),
    search_ref_param(Search_Ref, Ref_Params),
    ancestor_query_params(Ancestors, Ancestor_Params),
    format(atom(URL), "~w/similar?domain=~w~w~w",
           [Endpoint, Enc_Domain, Ref_Params, Ancestor_Params]).

build_duplicates_url(Endpoint, Domain, Search_Ref, Ancestors, URL) :-
    plugin_api:encode_query_value(Domain, Enc_Domain),
    search_ref_param(Search_Ref, Ref_Params),
    ancestor_query_params(Ancestors, Ancestor_Params),
    format(atom(URL), "~w/duplicates?domain=~w~w~w",
           [Endpoint, Enc_Domain, Ref_Params, Ancestor_Params]).

build_statistics_url(Endpoint, Domain, Search_Ref, Ancestors, URL) :-
    plugin_api:encode_query_value(Domain, Enc_Domain),
    search_ref_param(Search_Ref, Ref_Params),
    ancestor_query_params(Ancestors, Ancestor_Params),
    format(atom(URL), "~w/statistics?domain=~w~w~w",
           [Endpoint, Enc_Domain, Ref_Params, Ancestor_Params]).

ancestor_query_params([], "") :- !.
ancestor_query_params(Ancestors, ParamString) :-
    maplist(ancestor_param_fragment, Ancestors, Fragments),
    atomic_list_concat(Fragments, ParamString).

ancestor_param_fragment(Ancestor, Fragment) :-
    plugin_api:encode_query_value(Ancestor, Enc),
    format(atom(Fragment), "&ancestor=~w", [Enc]).

io_search_forward(Endpoint, Domain, Search_Ref, Ancestors,
                  Extra_Params, Response_Body, Data_Version_Header) :-
    assert_search_backend,
    search_auth_header(AuthHeader),
    build_search_url(Endpoint, Domain, Search_Ref, Ancestors, Base_URL),
    append_extra_params(Base_URL, Extra_Params, URL),
    io_forward_get(URL, AuthHeader, Response_Body, Data_Version_Header).

io_similar_forward(Endpoint, Domain, Search_Ref, Ancestors,
                   Extra_Params, Response_Body, Data_Version_Header) :-
    assert_search_backend,
    search_auth_header(AuthHeader),
    build_similar_url(Endpoint, Domain, Search_Ref, Ancestors, Base_URL),
    append_extra_params(Base_URL, Extra_Params, URL),
    io_forward_get(URL, AuthHeader, Response_Body, Data_Version_Header).

%% io_similar_forward_post(+Endpoint, +Domain, +Search_Ref, +Ancestors,
%%                          +Extra_Params, +Post_Body, -Response_Body,
%%                          -Data_Version_Header) is det.
%
%  Forwards a similar request as POST with a JSON body to vectorlink.
%  Used for text-based similarity search where the body contains
%  {text: "..."} instead of an id lookup.
io_similar_forward_post(Endpoint, Domain, Search_Ref, Ancestors,
                        Extra_Params, Post_Body, Response_Body,
                        Data_Version_Header) :-
    assert_search_backend,
    search_auth_header(AuthHeader),
    build_similar_url(Endpoint, Domain, Search_Ref, Ancestors, Base_URL),
    append_extra_params(Base_URL, Extra_Params, URL),
    io_forward_post(URL, AuthHeader, Post_Body, Response_Body,
                    Data_Version_Header).

io_duplicates_forward(Endpoint, Domain, Search_Ref, Ancestors,
                      Extra_Params, Response_Body, Data_Version_Header) :-
    assert_search_backend,
    search_auth_header(AuthHeader),
    build_duplicates_url(Endpoint, Domain, Search_Ref, Ancestors, Base_URL),
    append_extra_params(Base_URL, Extra_Params, URL),
    io_forward_get(URL, AuthHeader, Response_Body, Data_Version_Header).

io_statistics_forward(Endpoint, Domain, Search_Ref, Ancestors,
                      Response_Body, Data_Version_Header) :-
    assert_search_backend,
    search_auth_header(AuthHeader),
    build_statistics_url(Endpoint, Domain, Search_Ref, Ancestors, URL),
    io_forward_get(URL, AuthHeader, Response_Body, Data_Version_Header).

%% io_statistics_for_domain(+Endpoint, +Domain, -Stats) is det.
%
%  Queries vectorlink /statistics?domain=... for domain-scoped stats
%  (documents, chunks, indexed_commits, pending_index_fragments).
%  Used by the index status endpoint to enrich the response with
%  engine-side counts. Fails on non-200 or parse error.
io_statistics_for_domain(Endpoint, Domain, Stats) :-
    assert_search_backend,
    plugin_api:encode_query_value(Domain, Enc_Domain),
    format(atom(URL), "~w/statistics?domain=~w", [Endpoint, Enc_Domain]),
    tdb_http_get(URL, Status, Body_String),
    do_or_die(
        Status =:= 200,
        error(vectorlink_statistics_failed(Status, Body_String), _)),
    atom_json_dict(Body_String, Stats, [default_tag(json)]).

build_suggest_url(Endpoint, Domain, Search_Ref, Ancestors, URL) :-
    plugin_api:encode_query_value(Domain, Enc_Domain),
    search_ref_param(Search_Ref, Ref_Params),
    ancestor_query_params(Ancestors, Ancestor_Params),
    format(atom(URL), "~w/suggest?domain=~w~w~w",
           [Endpoint, Enc_Domain, Ref_Params, Ancestor_Params]).

io_suggest_forward(Endpoint, Domain, Search_Ref, Ancestors,
                   Extra_Params, Response_Body, Data_Version_Header) :-
    assert_search_backend,
    search_auth_header(AuthHeader),
    build_suggest_url(Endpoint, Domain, Search_Ref, Ancestors, Base_URL),
    append_extra_params(Base_URL, Extra_Params, URL),
    io_forward_get(URL, AuthHeader, Response_Body, Data_Version_Header).

build_compare_url(Endpoint, Method, URL) :-
    plugin_api:encode_query_value(Method, Enc_Method),
    format(atom(URL), "~w/compare?method=~w", [Endpoint, Enc_Method]).

build_compare_url(Endpoint, Method, Role, URL) :-
    nonvar(Role),
    !,
    plugin_api:encode_query_value(Method, Enc_Method),
    plugin_api:encode_query_value(Role, Enc_Role),
    format(atom(URL), "~w/compare?method=~w&role=~w", [Endpoint, Enc_Method, Enc_Role]).
build_compare_url(Endpoint, Method, _Role, URL) :-
    build_compare_url(Endpoint, Method, URL).

io_compare_forward(Endpoint, Method, Body_Dict, Response_Body) :-
    io_compare_forward(Endpoint, Method, _No_Role, Body_Dict, Response_Body).

io_compare_forward(Endpoint, Method, Role, Body_Dict, Response_Body) :-
    assert_search_backend,
    search_auth_header(AuthHeader),
    build_compare_url(Endpoint, Method, Role, URL),
    setup_call_cleanup(
        engine_http_open(URL, In,
                  [ method(post),
                    post(json(Body_Dict)),
                    status_code(Status),
                    AuthHeader,
                    request_header('Content-Type' = 'application/json'),
                    request_header('Accept' = 'application/json')
                  ]),
        read_string(In, _, Response_Body),
        close(In)),
    handle_compare_response(Status, Response_Body, URL).

handle_compare_response(Status, _Body, _URL) :-
    Status >= 200,
    Status < 300,
    !.
handle_compare_response(Status, Body, URL) :-
    throw(error(vectorlink_forward_failed(Status, Body, URL), _)).

io_forward_get(URL, AuthHeader, Response_Body, Data_Version_Header) :-
    setup_call_cleanup(
        engine_http_open(URL, In,
                  [ status_code(Status),
                    AuthHeader,
                    request_header('Accept' = 'application/json'),
                    header(terminusdb_data_version, DV_Raw)
                  ]),
        read_string(In, _, Response_Body),
        close(In)),
    normalise_data_version_header(DV_Raw, Data_Version_Header),
    handle_forward_response(Status, Response_Body, URL).

%% io_forward_post(+URL, +AuthHeader, +Post_Body, -Response_Body,
%%                  -Data_Version_Header) is det.
%
%  Forwards a POST request with a JSON body to vectorlink.
io_forward_post(URL, AuthHeader, Post_Body, Response_Body, Data_Version_Header) :-
    setup_call_cleanup(
        engine_http_open(URL, In,
                  [ method(post),
                    post(json(Post_Body)),
                    status_code(Status),
                    AuthHeader,
                    request_header('Content-Type' = 'application/json'),
                    request_header('Accept' = 'application/json'),
                    header(terminusdb_data_version, DV_Raw)
                  ]),
        read_string(In, _, Response_Body),
        close(In)),
    normalise_data_version_header(DV_Raw, Data_Version_Header),
    handle_forward_response(Status, Response_Body, URL).

normalise_data_version_header(Raw, none) :-
    (   var(Raw) ; Raw == '' ; Raw == "" ),
    !.
normalise_data_version_header(Raw, Raw).

handle_forward_response(Status, _Body, _URL) :-
    Status >= 200,
    Status < 300,
    !.
handle_forward_response(Status, Body, URL) :-
    throw(error(vectorlink_forward_failed(Status, Body, URL), _)).

append_extra_params(Base_URL, [], Base_URL) :- !.
append_extra_params(Base_URL, Params, Full_URL) :-
    maplist(param_to_fragment, Params, Fragments),
    atomic_list_concat(Fragments, Param_String),
    atom_concat(Base_URL, Param_String, Full_URL).

param_to_fragment(Key=repeated(Values), Fragment) :-
    !,
    maplist(repeated_param_fragment(Key), Values, Frags),
    atomic_list_concat(Frags, Fragment).
param_to_fragment(Key=Value, Fragment) :-
    plugin_api:encode_query_value(Value, Enc_Value),
    format(atom(Fragment), "&~w=~w", [Key, Enc_Value]).

repeated_param_fragment(Key, Value, Fragment) :-
    plugin_api:encode_query_value(Value, Enc_Value),
    format(atom(Fragment), "&~w=~w", [Key, Enc_Value]).

normalize_doc_id(Id, Normalized) :-
    atom(Id),
    !,
    (   sub_atom(Id, 0, 14, _, 'terminusdb:///')
    ->  Normalized = Id
    ;   format(atom(Normalized), 'terminusdb:///data/~w', [Id])
    ).
normalize_doc_id(Id, Normalized) :-
    format(atom(Normalized), 'terminusdb:///data/~w', [Id]).

%% normalize_doc_id(+Id, +Prefixes, -Normalized) is det.
%
%  Expand a (possibly compact) document ID to a full IRI using the
%  database prefixes. When Prefixes is the sentinel `none`, falls back
%  to the legacy normalize_doc_id/1 behavior (terminusdb:///data/Id).

normalize_doc_id(Id, none, Normalized) :-
    !,
    normalize_doc_id(Id, Normalized).
normalize_doc_id(Id, Prefixes, Normalized) :-
    expand_compact_id(Id, Prefixes, Normalized).

%% expand_compact_id(+Id, +Prefixes, -Full) is det.
%
%  Expand a compacted ID to a full IRI.
%    - If Id is already a full terminusdb:/// IRI, return as-is.
%    - If Id uses a prefix:local form known in Prefixes, use prefix_expand/3.
%    - If Id is a bare relative, prepend @base.
%    - Fallback: terminusdb:///data/Id (legacy behavior).

expand_compact_id(Id, _Prefixes, Id) :-
    atomic(Id),
    atom_concat('terminusdb:///', _, Id),
    !.
expand_compact_id(Id, Prefixes, Full) :-
    has_prefix_colon(Id, Prefixes),
    !,
    prefix_expand(Id, Prefixes, Full).
expand_compact_id(Id, Prefixes, Full) :-
    get_dict('@base', Prefixes, Base),
    !,
    atom_concat(Base, Id, Full).
expand_compact_id(Id, _Prefixes, Full) :-
    format(atom(Full), 'terminusdb:///data/~w', [Id]).

%% expand_doc_id(+Prefixes, +Raw, -Full) is det.
%
%  Helper for maplist: expands a compact doc ID to full IRI.
expand_doc_id(Prefixes, Raw, Full) :-
    expand_compact_id(Raw, Prefixes, Full).

%% has_prefix_colon(+Id, +Prefixes) is semidet.
%
%  True when Id is of the form Prefix:Local where Prefix is a key in
%  the Prefixes dict (e.g. '@schema', 'doc', 'a').

has_prefix_colon(Id, Prefixes) :-
    atomic(Id),
    sub_atom(Id, Before, _, _, ':'),
    Before > 0,
    sub_atom(Id, 0, Before, _, Prefix_Name),
    get_dict(Prefix_Name, Prefixes, _).

%% compact_json_value(+Value, +Prefixes, -Compacted) is det.
%
%  Recursively walk a JSON dict/list and compact any string or atom
%  that is a full terminusdb:/// IRI using compress_dict_uri/3.

compact_json_value(Value, Prefixes, Compacted) :-
    is_dict(Value),
    !,
    dict_pairs(Value, Tag, Pairs),
    findall(Compacted_Key-Compacted_Value,
            (   member(Key-Raw_Value, Pairs),
                compact_json_value(Raw_Value, Prefixes, Compacted_Value),
                compact_key(Key, Prefixes, Compacted_Key)
            ),
            Compacted_Pairs),
    dict_pairs(Compacted, Tag, Compacted_Pairs).
compact_json_value(Value, Prefixes, Compacted) :-
    is_list(Value),
    !,
    maplist({Prefixes}/[Raw, Comp]>>compact_json_value(Raw, Prefixes, Comp),
            Value, Compacted).
compact_json_value(Value, Prefixes, Compacted) :-
    atomic(Value),
    atom_concat('terminusdb:///', _, Value),
    !,
    compress_dict_uri(Value, Prefixes, Compacted).
compact_json_value(Value, _Prefixes, Value).

%% compact_key(+Key, +Prefixes, -CompactedKey) is det.
%
%  Compact a dict key if it is a full terminusdb:/// IRI.
%  Keys can be atoms or strings — both are handled.

compact_key(Key, Prefixes, Compacted) :-
    atomic(Key),
    atom_concat('terminusdb:///', _, Key),
    !,
    compress_dict_uri(Key, Prefixes, Compacted).
compact_key(Key, _Prefixes, Key).

%% compact_response_ids(+Response_Body, +Descriptor, -Compacted_Body) is det.
%
%  Parse a JSON response body string, compact all terminusdb:/// IRIs
%  using the database prefixes, and re-serialize to a JSON string.

compact_response_ids(Response_Body, Descriptor, Compacted_Body) :-
    database_prefixes(Descriptor, Prefixes),
    atom_json_dict(Response_Body, Response_Dict, [default_tag(json)]),
    compact_json_value(Response_Dict, Prefixes, Compacted_Dict),
    atom_json_dict(Compacted_Body, Compacted_Dict, [width(0)]).

%% compress_flag(+Search, -Compress) is det.
%
%  Read the compress_ids query parameter, defaulting to true.
%  Uses param_value_search_optional for strict boolean validation.
%  Invalid values throw bad_parameter_type (resulting in HTTP 400).

compress_flag(Search, Compress) :-
    param_value_search_optional(Search, compress_ids, boolean, true, Compress).

%% maybe_prefixes(+Compress, +Descriptor, -Prefixes) is det.
%
%  When Compress is true, fetch database prefixes. Otherwise return
%  the sentinel `none` so that normalize_doc_id/3 uses legacy behavior.

maybe_prefixes(true, Descriptor, Prefixes) :-
    !,
    database_prefixes(Descriptor, Prefixes).
maybe_prefixes(false, _Descriptor, none).

%% maybe_compact_response(+Compress, +Response_Body, +Descriptor,
%%                        -Final_Body) is det.
%
%  When Compress is true, compact IRIs in the response. Otherwise
%  pass the response through unchanged.

maybe_compact_response(true, Response_Body, Descriptor, Final_Body) :-
    !,
    compact_response_ids(Response_Body, Descriptor, Final_Body).
maybe_compact_response(false, Response_Body, _Descriptor, Response_Body).

%% nudge_commit(+Search_Ref, -Nudge_Commit) is det.
%
%  Extracts the commit ID for nudge purposes. For commit descriptors,
%  returns the commit ID. For branch descriptors, returns none (skip
%  sync nudge — branch searches rely on async nudge only).
nudge_commit(commit(Commit_Id), Commit_Id) :- !.
nudge_commit(branch(_), none).

maybe_nudge_push(none, _Commit, _System_DB, _Auth, _Path, _Branch) :- !.
maybe_nudge_push(Data_Version_Header, Commit, _System_DB, _Auth, Path, Branch) :- !,
    format(string(Expected_DV), "commit:~w", [Commit]),
    (   Data_Version_Header == Expected_DV
    ->  true
    ;   (   plugin_api:indexer_available
        ->  (   branch_path_for_notify(Path, Branch, Branch_Path),
                api_indexer:schema_store_clustering_for_path(Path, Store_Clustering),
                catch((plugin_api:indexer_notify(Branch_Path, Branch, Store_Clustering, true) ; true),
                      Nudge_Error,
                      format(user_error,
                             "[WARN] Search stale-version nudge failed for ~w: ~q~n",
                             [Path, Nudge_Error]))
            )
        ;   true
        )
    ).

/**
 * maybe_nudge_push_async(+System_DB, +Auth, +Path, +Branch) is det.
 *
 * Checks /last-indexed before nudging. Only spawns a push thread when the
 * engine commit is null (truly unindexed). If the engine already has a
 * commit (either at HEAD or in-flight from auto-push or a previous nudge),
 * the nudge is skipped — no further push until the current indexing completes.
 */
maybe_nudge_push_async(System_DB, Auth, Path, Branch) :-
    (   catch(
            (   vectorlink_endpoint(Endpoint),
                resolve_absolute_string_descriptor(Path, Descriptor),
                descriptor_domain(Descriptor, Domain),
                io_get_last_indexed(Endpoint, Domain, Branch, Result),
                get_dict(commit, Result, Engine_Commit_Raw),
                normalise_commit_value(Engine_Commit_Raw, Engine_Commit)
            ),
            Check_Error,
            (   format(user_error,
                       "[WARN] Nudge pre-check /last-indexed failed for ~w: ~q~n",
                       [Path, Check_Error]),
                Engine_Commit = unknown
            )
        ),
        (   Engine_Commit == null
        ->  catch(
                thread_create(
                    catch(
                        io_push_delta(System_DB, Auth, Path, Branch),
                        Nudge_Error,
                        format(user_error,
                               "[WARN] Search stale-version nudge failed for ~w: ~q~n",
                               [Path, Nudge_Error])
                    ),
                    _,
                    [detached(true)]
                ),
                Spawn_Error,
                format(user_error,
                       "[WARN] Search nudge thread spawn failed for ~w: ~q~n",
                       [Path, Spawn_Error])
            )
        ;   true
        )
    ).

build_resolve_url(Endpoint, Domain, Search_Ref, URL) :-
    plugin_api:encode_query_value(Domain, Enc_Domain),
    search_ref_param(Search_Ref, Ref_Params),
    format(atom(URL), "~w/candidates?domain=~w~w",
           [Endpoint, Enc_Domain, Ref_Params]).

io_resolve_forward(Endpoint, Domain, Search_Ref, Ancestors,
                   Body_Dict, Response_Body, Data_Version_Header) :-
    assert_search_backend,
    search_auth_header(AuthHeader),
    format(atom(Resolve_URL), "~w/candidates", [Endpoint]),
    (   Search_Ref = commit(Commit)
    ->  put_dict(_{domain: Domain, commit: Commit, ancestors: Ancestors},
                 Body_Dict, Forward_Body)
    ;   Search_Ref = branch(Branch),
        put_dict(_{domain: Domain, branch: Branch, ancestors: Ancestors},
                 Body_Dict, Forward_Body)
    ),
    setup_call_cleanup(
        engine_http_open(Resolve_URL, In,
                  [ method(post),
                    post(json(Forward_Body)),
                    status_code(Status),
                    AuthHeader,
                    request_header('Content-Type' = 'application/json'),
                    request_header('Accept' = 'application/json'),
                    header(terminusdb_data_version, DV_Raw)
                  ]),
        read_string(In, _, Response_Body),
        close(In)),
    normalise_data_version_header(DV_Raw, Data_Version_Header),
    handle_forward_response(Status, Response_Body, Resolve_URL).

build_delete_domain_url(Endpoint, Domain, URL) :-
    plugin_api:encode_query_value(Domain, Enc_Domain),
    format(atom(URL), "~w/domain?domain=~w", [Endpoint, Enc_Domain]).

io_delete_domain(Endpoint, Domain) :-
    assert_search_backend,
    search_auth_header(AuthHeader),
    build_delete_domain_url(Endpoint, Domain, URL),
    setup_call_cleanup(
        engine_http_open(URL, In,
                  [ method(delete),
                    status_code(Status),
                    AuthHeader,
                    request_header('Accept' = 'application/json')
                  ]),
        read_string(In, _, Response_Body),
        close(In)),
    handle_delete_domain_response(Status, Response_Body, URL).

handle_delete_domain_response(Status, _Body, _URL) :-
    Status >= 200,
    Status < 300,
    !.
handle_delete_domain_response(404, _Body, _URL) :- !.
handle_delete_domain_response(Status, Body, URL) :-
    throw(error(vectorlink_delete_domain_failed(Status, Body, URL), _)).

% ==========================================================================
% Post-delete hook
% ==========================================================================

:- multifile plugins:post_server_startup_hook/1.
:- multifile plugins:readiness_component/1.
:- multifile plugins:background_readiness_component/1.

%% readiness_component(-Component) is nondet.
%
%  Declares the embedded engine as a startup-gated component: the server
%  marks `vectorlink` pending before it accepts requests, and
%  embedded_dispatch/6 holds requests until init_embedded_engine/0
%  reports ready (or failed) instead of erroring during boot.
plugins:readiness_component(vectorlink) :-
    config:indexer_backend(vectorlink).

%% background_readiness_component(-Component) is nondet.
%
%  Engine initialization scales with the tenant's vector data, so it must
%  not hold pod readiness: document serving does not need the engine.
%  Search and indexing requests still wait through embedded_await_engine/2,
%  and boot still aborts when init fails.
plugins:background_readiness_component(vectorlink) :-
    config:indexer_backend(vectorlink).

%% post_server_startup_hook(+Port) is det.
%
%  Called after the SWI-Prolog server starts. Wires the vectorlink URL
%  and auth header into the Rust IndexerRegistry via the indexer_set_config
%  FFI predicate. This runs once at boot, after vectorlink_endpoint/1 is
%  configured but before any commits arrive.
%
%  Under the embedded backend the engine runs in-process instead:
%  init_embedded_engine/0 brings it up and installs it as the indexer
%  transport, so no indexer_set_config call happens. It runs on a detached
%  thread so engine startup overlaps the store open — the readiness gate
%  holds callers until the component reports ready. A failed init marks
%  the component failed; the boot sequence rethrows it and aborts.
plugins:post_server_startup_hook(_Port) :-
    config:indexer_backend(vectorlink),
    !,
    thread_create(vectorlink_engine_init, _, [detached(true)]).

vectorlink_engine_init :-
    catch(init_embedded_engine,
          Error,
          (   readiness:readiness_failed(vectorlink, Error),
              throw(Error))),
    readiness:readiness_ready(vectorlink).
plugins:post_server_startup_hook(_Port) :-
    (   vectorlink_endpoint(Endpoint),
        plugin_api:indexer_available
    ->  (   search_auth_header(authorization(basic(User, Secret)))
        ->  format(atom(Creds), "~w:~w", [User, Secret]),
            base64(Creds, B64),
            format(atom(AuthHeader), "Basic ~w", [B64]),
            catch(plugin_api:indexer_set_config(Endpoint, AuthHeader),
                  Error,
                  format(user_error,
                         "[ERROR] indexer_set_config failed: ~q~n",
                         [Error]))
        ;   catch(plugin_api:indexer_set_config(Endpoint, ""),
                  Error,
                  format(user_error,
                         "[ERROR] indexer_set_config failed: ~q~n",
                         [Error]))
        )
    ;   true
    ).

%% init_embedded_engine is det.
%
%  Starts the embedded vectorlink engine: stores its data in
%  <storage>/vectorlink (sibling of db_path), loads the tokenizer asset
%  shipped in builtin_plugins/assets/, and registers it as the indexer
%  transport. No credentials are involved — in-process calls are
%  authorized at the TerminusDB API layer and the embedded router is
%  built without the engine's HTTP auth gate. Throws loud when the
%  $vectorlink FFI is unavailable — the embedded backend cannot run
%  without the Rust dylib.
init_embedded_engine :-
    (   embedded_data_dir(Data_Dir)
    ->  do_or_die(
            current_predicate('$vectorlink':vectorlink_init/2),
            error(vectorlink_ffi_not_loaded(vectorlink_init), _)),
        embedded_tokenizer_path(Tokenizer_Path),
        do_or_die(
            '$vectorlink':vectorlink_init(Data_Dir, Tokenizer_Path),
            error(vectorlink_engine_init_failed(Data_Dir), _))
    ;   format(user_error,
               '[INFO] [vectorlink] embedded engine disabled: neither TERMINUSDB_STORE nor VECTORLINK_DATA_DIR is set — set one to enable the index~n',
               [])).

%% embedded_data_dir(-Path) is det.
%
%% embedded_data_dir(-Path) is semidet.
%
%  Data directory for the embedded engine's Lance store and embed cache.
%  VECTORLINK_DATA_DIR wins when set; then TERMINUSDB_STORE
%  <root>/vectorlink (the storage root informs vectorlink even when a
%  legacy TERMINUSDB_SERVER_DB_PATH points the db elsewhere). With
%  nothing configured the default storage root applies —
%  ~/.terminusdb/vectorlink — so local users get indexing out of the
%  box. Fails only when a legacy TERMINUSDB_SERVER_DB_PATH is set
%  without STORE/VECTORLINK_DATA_DIR: those installs must opt in, or a
%  stray index dir would appear at an unintended location.
embedded_data_dir(Path) :-
    (   getenv('VECTORLINK_DATA_DIR', Env_Path),
        Env_Path \== ''
    ->  Path = Env_Path
    ;   getenv('TERMINUSDB_STORE', Store),
        Store \== ''
    ->  expand_file_name(Store, [Store_Abs]),
        atomic_list_concat([Store_Abs, 'vectorlink'], '/', Path)
    ;   getenv('TERMINUSDB_SERVER_DB_PATH', _)
    ->  fail
    ;   expand_file_name('~/.terminusdb/vectorlink', [Path])).

%% embedded_tokenizer_path(-Path) is det.
%
%  Absolute path of the tokenizer asset the embedded engine loads.
%  VECTORLINK_TOKENIZER_PATH wins when set (it must match the embedding
%  model); otherwise the asset shipped under builtin_plugins/assets/,
%  else '' so the engine falls back to its own config default.
embedded_tokenizer_path(Path) :-
    (   getenv('VECTORLINK_TOKENIZER_PATH', Env_Path),
        Env_Path \== ''
    ->  Path = Env_Path
    ;   config:builtin_plugin_path(Builtin_Path),
        atomic_list_concat([Builtin_Path, 'assets/tokenizer.json.bz2'], '/',
                           Candidate),
        exists_file(Candidate)
    ->  Path = Candidate
    ;   Path = ''
    ).

% ==========================================================================
% Endpoint + tokenizer detection
%
% Boot-time auto-start and /api/info both ask the same questions: is an
% OpenAI-compatible embedding endpoint answering, and is a tokenizer
% loadable? probe_cached/3 rate-limits the answers to one per second so
% repeated info calls never hammer the endpoint.
% ==========================================================================

:- dynamic endpoint_probe_cache/3. % Key, Result, Probe_Time

%% probe_cached(+Key, :Probe, -Result) is det.
%
%  At most one Probe execution per Key per second — boot detection and
%  /api/info share the cache, so inspecting the system stays cheap.
:- meta_predicate probe_cached(+, 0, -).
probe_cached(Key, Probe, Result) :-
    get_time(Now),
    with_mutex(vectorlink_probe_cache,
               (   endpoint_probe_cache(Key, Cached, At),
                   Now - At < 1.0
               ->  Result = Cached
               ;   (   call(Probe)
                   ->  Probe_Result = true
                   ;   Probe_Result = false),
                   retractall(endpoint_probe_cache(Key, _, _)),
                   asserta(endpoint_probe_cache(Key, Probe_Result, Now)),
                   Result = Probe_Result)).

%% embedding_endpoint_url(-URL) is det.
%
%  The OpenAI-compatible endpoint the embedded engine would embed
%  against: VECTORLINK_EMBED_URL when set, else Ollama's default port.
embedding_endpoint_url(URL) :-
    (   getenv('VECTORLINK_EMBED_URL', Env_URL),
        Env_URL \== ''
    ->  URL = Env_URL
    ;   URL = 'http://localhost:11434').

%% embedding_endpoint_available is semidet.
%
%  An OpenAI-compatible server answers on the embedding endpoint
%  (GET /v1/models, 1s timeout). Goes through the probe cache.
embedding_endpoint_available :-
    embedding_endpoint_url(Base),
    format(atom(URL), "~w/v1/models", [Base]),
    probe_cached(embedding_endpoint(URL),
                 catch(http_open(URL, _Stream,
                                 [status_code(200), timeout(1)]),
                       _, fail),
                 true).

%% embedding_tokenizer_available(-Available) is det.
%
%  True when a tokenizer file the embedded engine can load is pin-able:
%  the env-pinned path exists, or the asset shipped with the plugin is
%  present. '' (engine's own fallback default) counts as unavailable —
%  it cannot be verified from here.
embedding_tokenizer_available(Available) :-
    embedded_tokenizer_path(Path),
    (   Path \== '',
        exists_file(Path)
    ->  Available = true
    ;   Available = false).

%% auto_configure_indexer is det.
%
%  Out-of-the-box boot detection: when TERMINUSDB_INDEXER_BACKEND is
%  unset and an OpenAI-compatible endpoint answers, select the embedded
%  vectorlink backend so the engine starts with the server. Boot-only
%  today — a later change can re-run this to pick up an endpoint that
%  appears mid-run, hence the name.
auto_configure_indexer :-
    (   getenv('TERMINUSDB_INDEXER_BACKEND', _)
    ->  true
    ;   (   embedding_endpoint_available
        ->  setenv('TERMINUSDB_INDEXER_BACKEND', vectorlink),
            config:clear_indexer_backend_config
        ;   true)).

:- multifile plugins:post_delete_db_hook/2.

plugins:post_delete_db_hook(Organization, DB_Name) :-
    (   vectorlink_endpoint(Endpoint)
    ->  format(atom(Domain), "~w/~w", [Organization, DB_Name]),
        % Engine init can outlast the default request wait right after
        % boot; a domain delete that times out would orphan the search
        % index, so wait for the engine with a wider window first.
        readiness:readiness_timeout(Base_Timeout),
        Engine_Timeout is max(60, Base_Timeout * 10),
        readiness:await_readiness(vectorlink, Engine_Timeout, 10, Engine_State),
        (   Engine_State == ready
        ->  catch(io_delete_domain(Endpoint, Domain),
                  Delete_Error,
                  format(user_error,
                         "[ERROR] Failed to delete search domain '~w' from engine: ~q~n",
                         [Domain, Delete_Error]))
        ;   format(user_error,
                   "[ERROR] Search engine not ready (~w); search index for '~w' was not deleted~n",
                   [Engine_State, Domain])
        ),
        % Abort any active indexer tasks for this domain (FFI predicate
        % registered by Rust runtime — guard with current_predicate).
        (   plugin_api:indexer_available
        ->  catch(plugin_api:indexer_abort_domain(Domain),
                  Abort_Error,
                  format(user_error,
                         "[ERROR] Failed to abort indexer tasks for '~w': ~q~n",
                         [Domain, Abort_Error]))
        ;   true
        )
    ;   true
    ).

% ==========================================================================
% Commit resolution: use the descriptor's commit or branch name.
%
% If the URL path is /commit/<id> (commit_descriptor), search that commit.
% Otherwise (branch_descriptor), pass the branch name to vectorlink which
% resolves it to the latest indexed commit internally.
% ==========================================================================

%% resolve_search_commit(+Descriptor, -Search_Ref, -Commit_Uri, -Ancestors) is det.
%
%  Returns a search reference: either commit(Commit_Id) for commit
%  descriptors, or branch(Branch_Name) for branch descriptors.
%  Commit_Uri and Ancestors are only meaningful for commit descriptors;
%  for branch descriptors they are '' and [] respectively.
resolve_search_commit(Descriptor, Search_Ref, Commit_Uri, Ancestors) :-
    (   commit_descriptor{commit_id: Commit_Id} :< Descriptor
    ->  get_dict(repository_descriptor, Descriptor, Repository_Descriptor),
        vectorlink:commit_id_uri(Repository_Descriptor, Commit_Id, Commit_Uri),
        vectorlink:ancestor_window(Repository_Descriptor, Commit_Uri, 100, Ancestors),
        Search_Ref = commit(Commit_Id)
    ;   branch_descriptor{branch_name: Branch_Name} :< Descriptor,
        Commit_Uri = '',
        Ancestors = [],
        Search_Ref = branch(Branch_Name)
    ).

%% commit_timestamp(+Repository_Descriptor, +Commit_Id, -Timestamp) is det.
%
%  Looks up the commit timestamp from the repository. Throws
%  search_served_commit_not_found/1 if the commit does not exist in the
%  TerminusDB commit graph — this indicates a data integrity issue where
%  vectorlink served results for a commit TerminusDB does not know about.
commit_timestamp(Repository_Descriptor, Commit_Id, Timestamp) :-
    (   catch(commit_id_to_metadata(Repository_Descriptor, Commit_Id,
                                    _Author, _Message, Timestamp),
              _,
              fail)
    ->  true
    ;   throw(error(search_served_commit_not_found(Commit_Id), _))
    ).

%% reply_search_with_metadata(+Request, +Response_Body, +Data_Version_Header,
%%                             +Repository_Descriptor) is det.
%
%  Extracts the served commit from the data version header, looks up its
%  timestamp, and calls reply_search_response with both.
reply_search_with_metadata(Request, Response_Body, Data_Version_Header,
                           Repository_Descriptor) :-
    vectorlink:extract_commit_from_data_version(Data_Version_Header, Served_Commit),
    (   Served_Commit \== none
    ->  vectorlink:commit_timestamp(Repository_Descriptor, Served_Commit, Timestamp)
    ;   Timestamp = none
    ),
    vectorlink:reply_search_response(Request, Response_Body, Data_Version_Header,
                                     Served_Commit, Timestamp).

% ==========================================================================
% HTTP handlers (moved from routes.pl)
% ==========================================================================

search_handler(get, Path, Request, System_DB, Auth) :-
    search_handler(post, Path, Request, System_DB, Auth).
search_handler(post, Path, Request, System_DB, Auth) :-
    (   memberchk(search(Search), Request)
    ->  true
    ;   Search = []),
    search_request_body(Request, Body),
    plugin_api:api_report_errors(
        search,
        Request,
        (
            plugin_api:resolve_descriptor_action_auth(
                '@schema':'Action/search', System_DB, Auth, Path, Descriptor),
            do_or_die(vectorlink:vectorlink_endpoint(Endpoint),
                      error(vectorlink_endpoint_not_configured(search_handler), _)),
            do_or_die(
                (   branch_descriptor{branch_name: Branch_Name} :< Descriptor
                ->  true
                ;   commit_descriptor{} :< Descriptor,
                    Branch_Name = none
                ),
                error(search_requires_branch_descriptor(Path), _)),
            get_dict(repository_descriptor, Descriptor, Repository_Descriptor),
            vectorlink:descriptor_domain(Descriptor, Domain),
            vectorlink:resolve_search_commit(Descriptor, Search_Ref, _Commit_Uri, Ancestors),
            vectorlink:nudge_commit(Search_Ref, Nudge_Commit),
            vectorlink:compress_flag(Search, Compress),
            vectorlink:maybe_prefixes(Compress, Descriptor, Prefixes),
            vectorlink:search_extra_params(Search, Body, Prefixes, Extra_Params),
            vectorlink:assert_snippets_authorized(System_DB, Auth, Descriptor, Extra_Params),
            catch(
                (   vectorlink:io_search_forward(Endpoint, Domain, Search_Ref, Ancestors,
                                      Extra_Params, Response_Body, Data_Version_Header),
                    vectorlink:maybe_nudge_push(Data_Version_Header, Nudge_Commit,
                                     System_DB, Auth, Path, Branch_Name),
                    vectorlink:maybe_compact_response(Compress, Response_Body,
                                       Descriptor, Final_Body),
                    vectorlink:reply_search_with_metadata(Request, Final_Body,
                                       Data_Version_Header, Repository_Descriptor)
                ),
                error(vectorlink_forward_failed(404, Engine_Body, _Fail_URL), _),
                (   vectorlink:maybe_nudge_push_async(System_DB, Auth, Path, Branch_Name),
                    throw(error(search_not_indexed(Path, Engine_Body), _))
                )
            )
        )
    ).

suggest_handler(get, Path, Request, System_DB, Auth) :-
    (   memberchk(search(Search), Request)
    ->  true
    ;   Search = []),
    plugin_api:api_report_errors(
        suggest,
        Request,
        (
            plugin_api:resolve_descriptor_action_auth(
                '@schema':'Action/search', System_DB, Auth, Path, Descriptor),
            do_or_die(vectorlink:vectorlink_endpoint(Endpoint),
                      error(vectorlink_endpoint_not_configured(suggest_handler), _)),
            do_or_die(
                (   branch_descriptor{branch_name: Branch_Name} :< Descriptor
                ->  true
                ;   commit_descriptor{} :< Descriptor,
                    Branch_Name = none
                ),
                error(search_requires_branch_descriptor(Path), _)),
            get_dict(repository_descriptor, Descriptor, Repository_Descriptor),
            vectorlink:descriptor_domain(Descriptor, Domain),
            vectorlink:resolve_search_commit(Descriptor, Search_Ref, _Commit_Uri, Ancestors),
            vectorlink:compress_flag(Search, Compress),
            vectorlink:maybe_prefixes(Compress, Descriptor, Prefixes),
            vectorlink:search_extra_params(Search, _{}, Prefixes, Extra_Params),
            vectorlink:assert_snippets_authorized(System_DB, Auth, Descriptor, Extra_Params),
            catch(
                (   vectorlink:io_suggest_forward(Endpoint, Domain, Search_Ref, Ancestors,
                                      Extra_Params, Response_Body, Data_Version_Header),
                    vectorlink:maybe_compact_response(Compress, Response_Body,
                                       Descriptor, Final_Body),
                    vectorlink:reply_search_with_metadata(Request, Final_Body,
                                       Data_Version_Header, Repository_Descriptor)
                ),
                error(vectorlink_forward_failed(404, Engine_Body, _Fail_URL), _),
                (   vectorlink:maybe_nudge_push_async(System_DB, Auth, Path, Branch_Name),
                    throw(error(search_not_indexed(Path, Engine_Body), _))
                )
            )
        )
    ).

similar_handler(get, Path, Request, System_DB, Auth) :-
    similar_handler(post, Path, Request, System_DB, Auth).
similar_handler(post, Path, Request, System_DB, Auth) :-
    (   memberchk(search(Search), Request)
    ->  true
    ;   Search = []),
    search_request_body(Request, Body),
    plugin_api:api_report_errors(
        search,
        Request,
        (
            plugin_api:resolve_descriptor_action_auth(
                '@schema':'Action/search', System_DB, Auth, Path, Descriptor),
            do_or_die(vectorlink:vectorlink_endpoint(Endpoint),
                      error(vectorlink_endpoint_not_configured(similar_handler), _)),
            do_or_die(
                (   branch_descriptor{branch_name: Branch_Name} :< Descriptor
                ->  true
                ;   commit_descriptor{} :< Descriptor,
                    Branch_Name = none
                ),
                error(search_requires_branch_descriptor(Path), _)),
            get_dict(repository_descriptor, Descriptor, Repository_Descriptor),
            vectorlink:descriptor_domain(Descriptor, Domain),
            vectorlink:resolve_search_commit(Descriptor, Search_Ref, _Commit_Uri, Ancestors),
            vectorlink:nudge_commit(Search_Ref, Nudge_Commit),
            vectorlink:compress_flag(Search, Compress),
            vectorlink:maybe_prefixes(Compress, Descriptor, Prefixes),
            vectorlink:similar_extra_params(Search, Body, Prefixes, Extra_Params),
            vectorlink:assert_snippets_authorized(System_DB, Auth, Descriptor, Extra_Params),
            (   memberchk(text=Text, Extra_Params),
                vectorlink:search_scalar_present(Text)
            ->  Post_Body = _{text: Text},
                catch(
                    (   vectorlink:io_similar_forward_post(Endpoint, Domain, Search_Ref, Ancestors,
                                           Extra_Params, Post_Body, Response_Body, Data_Version_Header),
                        vectorlink:maybe_nudge_push(Data_Version_Header, Nudge_Commit,
                                         System_DB, Auth, Path, Branch_Name),
                        vectorlink:maybe_compact_response(Compress, Response_Body,
                                           Descriptor, Final_Body),
                        vectorlink:reply_search_with_metadata(Request, Final_Body,
                                           Data_Version_Header, Repository_Descriptor)
                    ),
                    error(vectorlink_forward_failed(404, Engine_Body, _), _),
                    (   vectorlink:maybe_nudge_push_async(System_DB, Auth, Path, Branch_Name),
                        throw(error(search_not_indexed(Path, Engine_Body), _))
                    )
                )
            ;   catch(
                    (   vectorlink:io_similar_forward(Endpoint, Domain, Search_Ref, Ancestors,
                                           Extra_Params, Response_Body, Data_Version_Header),
                        vectorlink:maybe_nudge_push(Data_Version_Header, Nudge_Commit,
                                         System_DB, Auth, Path, Branch_Name),
                        vectorlink:maybe_compact_response(Compress, Response_Body,
                                           Descriptor, Final_Body),
                        vectorlink:reply_search_with_metadata(Request, Final_Body,
                                           Data_Version_Header, Repository_Descriptor)
                    ),
                    error(vectorlink_forward_failed(404, Engine_Body, _Fail_URL), _),
                    (   vectorlink:maybe_nudge_push_async(System_DB, Auth, Path, Branch_Name),
                        throw(error(search_not_indexed(Path, Engine_Body), _))
                    )
                )
            )
        )
    ).

duplicates_handler(get, Path, Request, System_DB, Auth) :-
    (   memberchk(search(Search), Request)
    ->  true
    ;   Search = []),
    search_request_body(Request, Body),
    plugin_api:api_report_errors(
        search,
        Request,
        (
            plugin_api:resolve_descriptor_action_auth(
                '@schema':'Action/search', System_DB, Auth, Path, Descriptor),
            do_or_die(vectorlink:vectorlink_endpoint(Endpoint),
                      error(vectorlink_endpoint_not_configured(duplicates_handler), _)),
            do_or_die(
                (   branch_descriptor{branch_name: Branch_Name} :< Descriptor
                ->  true
                ;   commit_descriptor{} :< Descriptor,
                    Branch_Name = none
                ),
                error(search_requires_branch_descriptor(Path), _)),
            get_dict(repository_descriptor, Descriptor, Repository_Descriptor),
            vectorlink:descriptor_domain(Descriptor, Domain),
            vectorlink:resolve_search_commit(Descriptor, Search_Ref, _Commit_Uri, Ancestors),
            vectorlink:compress_flag(Search, Compress),
            vectorlink:maybe_prefixes(Compress, Descriptor, Prefixes),
            vectorlink:duplicates_extra_params(Search, Body, Prefixes, Extra_Params),
            vectorlink:assert_snippets_authorized(System_DB, Auth, Descriptor, Extra_Params),
            catch(
                (   vectorlink:io_duplicates_forward(Endpoint, Domain, Search_Ref, Ancestors,
                                          Extra_Params, Response_Body, Data_Version_Header),
                    vectorlink:maybe_compact_response(Compress, Response_Body,
                                       Descriptor, Final_Body),
                    vectorlink:reply_search_with_metadata(Request, Final_Body,
                                       Data_Version_Header, Repository_Descriptor)
                ),
                error(vectorlink_forward_failed(404, Engine_Body, _Fail_URL), _),
                (   vectorlink:maybe_nudge_push_async(System_DB, Auth, Path, Branch_Name),
                    throw(error(search_not_indexed(Path, Engine_Body), _))
                )
            )
        )
    ).

resolve_handler(post, Path, Request, System_DB, Auth) :-
    (   memberchk(search(Search), Request)
    ->  true
    ;   Search = []),
    search_request_body(Request, Body),
    plugin_api:api_report_errors(
        search,
        Request,
        (
            plugin_api:resolve_descriptor_action_auth(
                '@schema':'Action/search', System_DB, Auth, Path, Descriptor),
            do_or_die(vectorlink:vectorlink_endpoint(Endpoint),
                      error(vectorlink_endpoint_not_configured(resolve_handler), _)),
            do_or_die(
                (   branch_descriptor{branch_name: Branch_Name} :< Descriptor
                ->  true
                ;   commit_descriptor{} :< Descriptor,
                    Branch_Name = none
                ),
                error(search_requires_branch_descriptor(Path), _)),
            get_dict(repository_descriptor, Descriptor, Repository_Descriptor),
            vectorlink:descriptor_domain(Descriptor, Domain),
            vectorlink:resolve_search_commit(Descriptor, Search_Ref, _Commit_Uri, Ancestors),
            vectorlink:compress_flag(Search, Compress),
            vectorlink:maybe_prefixes(Compress, Descriptor, Prefixes),
            vectorlink:resolve_forward_body(Body, Prefixes, Forward_Body),
            catch(
                (   vectorlink:io_resolve_forward(Endpoint, Domain, Search_Ref, Ancestors,
                                       Forward_Body, Response_Body, Data_Version_Header),
                    vectorlink:maybe_compact_response(Compress, Response_Body,
                                       Descriptor, Final_Body),
                    vectorlink:extract_commit_from_data_version(Data_Version_Header, Served_Commit),
                    (   Served_Commit \== none
                    ->  vectorlink:commit_timestamp(Repository_Descriptor, Served_Commit, Timestamp)
                    ;   Search_Ref = commit(CId)
                    ->  vectorlink:commit_timestamp(Repository_Descriptor, CId, Timestamp)
                    ;   Timestamp = none
                    ),
                    plugin_api:write_cors_headers(Request),
                    (   Data_Version_Header \== none
                    ->  format("TerminusDB-Data-Version: ~w~n", [Data_Version_Header])
                    ;   true
                    ),
                    (   Served_Commit \== none
                    ->  format("TerminusDB-Served-Commit: ~w~n", [Served_Commit])
                    ;   true
                    ),
                    (   Timestamp \== none
                    ->  format("TerminusDB-Served-Timestamp: ~w~n", [Timestamp])
                    ;   true
                    ),
                    format("Content-Type: application/json~n~n"),
                    write(Final_Body)
                ),
                error(vectorlink_forward_failed(404, Engine_Body, _Fail_URL), _),
                (   vectorlink:maybe_nudge_push_async(System_DB, Auth, Path, Branch_Name),
                    throw(error(search_not_indexed(Path, Engine_Body), _))
                )
            )
        )
    ).

resolve_forward_body(Body, Forward_Body) :-
    resolve_forward_body(Body, none, Forward_Body).
resolve_forward_body(Body, Prefixes, Forward_Body) :-
    findall(Key-Value,
            (   resolve_allowed_body_key(Key),
                get_dict(Key, Body, Raw_Value),
                resolve_normalize_value(Key, Raw_Value, Prefixes, Value)
            ),
            Pairs),
    dict_pairs(Forward_Body, _, Pairs).

resolve_normalize_value(Key, Raw_Ids, Prefixes, Ids) :-
    ( Key == set_doc_ids ; Key == target_doc_ids ),
    !,
    maplist({Prefixes}/[Raw, Id]>>normalize_doc_id(Raw, Prefixes, Id),
            Raw_Ids, Ids).
resolve_normalize_value(_Key, Value, _Prefixes, Value).

resolve_allowed_body_key(set_doc_types).
resolve_allowed_body_key(set_doc_ids).
resolve_allowed_body_key(target_doc_types).
resolve_allowed_body_key(target_doc_ids).
resolve_allowed_body_key(threshold).
resolve_allowed_body_key(tau_one_to_one).
resolve_allowed_body_key(tau_one_to_many).
resolve_allowed_body_key(tau_many_to_one).
resolve_allowed_body_key(k).

compare_handler(post, Request, _System_DB, Auth) :-
    do_or_die(
        Auth \== 'terminusdb://system/data/User/anonymous',
        error(authentication_incorrect(anonymous_not_allowed), _)),
    (   memberchk(search(Search), Request)
    ->  true
    ;   Search = []),
    search_request_body(Request, Body),
    plugin_api:api_report_errors(
        search,
        Request,
        (
            do_or_die(vectorlink:vectorlink_endpoint(Endpoint),
                      error(vectorlink_endpoint_not_configured(compare_handler), _)),
            do_or_die(
                (   memberchk(method=Method, Search),
                    Method \== ''
                ),
                error(missing_parameter(method), _)),
            (   memberchk(role=Role, Search)
            ->  true
            ;   Role = _No_Role
            ),
            (   var(Role)
            ->  true
            ;   member(Role, [query, document, clustering, classification])
            ->  true
            ;   throw(error(malformed_parameter(role), _))
            ),
            do_or_die(
                (   get_dict(source, Body, Source),
                    string(Source),
                    Source \== ""
                ),
                error(missing_parameter(source), _)),
            do_or_die(
                (   get_dict(target, Body, Target),
                    string(Target),
                    Target \== ""
                ),
                error(missing_parameter(target), _)),
            Forward_Body = _{source: Source, target: Target},
            vectorlink:io_compare_forward(Endpoint, Method, Role, Forward_Body, Response_Body),
            vectorlink:reply_compare_response(Request, Response_Body)
        )
    ).

% ---- Helper predicates ----

reply_compare_response(Request, Response_Body) :-
    plugin_api:write_cors_headers(Request),
    format("Content-Type: application/json~n~n"),
    write(Response_Body).

search_request_body(Request, Body) :-
    (   memberchk(payload(Body0), Request),
        is_dict(Body0)
    ->  Body = Body0
    ;   Body = _{}
    ).

search_scalar_present(V) :- string(V), !, V \== "".
search_scalar_present(V) :- number(V), !.
search_scalar_present(V) :- atom(V), !, V \== '', V \== null.

%% assert_snippets_authorized(+System_DB, +Auth, +Descriptor,
%%                            +Extra_Params) is det.
%
%  Snippets disclose document contents — a separate disclosure tier
%  from search admission. A request carrying a snippet parameter that
%  asks for content (any value except false/0/empty) requires the
%  search_snippets action on the descriptor's scope.
assert_snippets_authorized(System_DB, Auth, Descriptor, Extra_Params) :-
    (   member(snippet=Value, Extra_Params),
        snippet_value_requests_content(Value)
    ->  plugin_api:check_descriptor_auth(
            System_DB, Descriptor, '@schema':'Action/search_snippets', Auth)
    ;   true).

snippet_value_requests_content(Value) :-
    search_scalar_present(Value),
    Value \== false,
    Value \== 'false',
    Value \== "false",
    Value \== 0.

merged_scalar_param(Key, Body, Search, Value) :-
    (   get_dict(Key, Body, Body_Value),
        search_scalar_present(Body_Value)
    ->  Value = Body_Value
    ;   memberchk(Key=Query_Value, Search),
        Query_Value \== '',
        Value = Query_Value
    ).

merged_repeated_param(Key, Body, Search, Values) :-
    (   get_dict(Key, Body, Body_Values),
        is_list(Body_Values),
        Body_Values \== []
    ->  Values = Body_Values
    ;   findall(V, member(Key=V, Search), Query_Values),
        Query_Values \== [],
        Values = Query_Values
    ).

search_extra_params(Search, Body, Params) :-
    search_extra_params(Search, Body, none, Params).
search_extra_params(Search, Body, Prefixes, Params) :-
    findall(Param,
            search_extra_param(Search, Body, Prefixes, Param),
            Params).

search_extra_param(Search, Body, _Prefixes, q=Q) :-
    merged_scalar_param(q, Body, Search, Q).
search_extra_param(Search, Body, _Prefixes, mode=Mode) :-
    merged_scalar_param(mode, Body, Search, Mode).
search_extra_param(Search, Body, _Prefixes, start=Start) :-
    merged_scalar_param(start, Body, Search, Start).
search_extra_param(Search, Body, _Prefixes, count=Count) :-
    merged_scalar_param(count, Body, Search, Count).
search_extra_param(Search, Body, _Prefixes, snippet=Snippet) :-
    merged_scalar_param(snippet, Body, Search, Snippet).
search_extra_param(Search, Body, _Prefixes, doc_type=repeated(Types)) :-
    merged_repeated_param(doc_type, Body, Search, Types).
search_extra_param(Search, Body, Prefixes, doc_id=repeated(Ids)) :-
    merged_repeated_param(doc_id, Body, Search, Raw_Ids),
    maplist({Prefixes}/[Raw, Id]>>normalize_doc_id(Raw, Prefixes, Id),
            Raw_Ids, Ids).

similar_extra_params(Search, Body, Params) :-
    similar_extra_params(Search, Body, none, Params).
similar_extra_params(Search, Body, Prefixes, Params) :-
    findall(Param,
            similar_extra_param(Search, Body, Prefixes, Param),
            Params).

similar_extra_param(Search, Body, Prefixes, id=Id) :-
    merged_scalar_param(id, Body, Search, Raw_Id),
    normalize_doc_id(Raw_Id, Prefixes, Id).
similar_extra_param(Search, Body, _Prefixes, text=Text) :-
    merged_scalar_param(text, Body, Search, Text).
similar_extra_param(Search, Body, _Prefixes, start=Start) :-
    merged_scalar_param(start, Body, Search, Start).
similar_extra_param(Search, Body, _Prefixes, count=Count) :-
    merged_scalar_param(count, Body, Search, Count).
similar_extra_param(Search, Body, _Prefixes, snippet=Snippet) :-
    merged_scalar_param(snippet, Body, Search, Snippet).
similar_extra_param(Search, Body, _Prefixes, doc_type=repeated(Types)) :-
    merged_repeated_param(doc_type, Body, Search, Types).
similar_extra_param(Search, Body, Prefixes, doc_id=repeated(Ids)) :-
    merged_repeated_param(doc_id, Body, Search, Raw_Ids),
    maplist({Prefixes}/[Raw, Id]>>normalize_doc_id(Raw, Prefixes, Id),
            Raw_Ids, Ids).

duplicates_extra_params(Search, Body, Params) :-
    duplicates_extra_params(Search, Body, none, Params).
duplicates_extra_params(Search, Body, Prefixes, Params) :-
    findall(Param,
            duplicates_extra_param(Search, Body, Prefixes, Param),
            Params).

duplicates_extra_param(Search, Body, _Prefixes, threshold=T) :-
    merged_scalar_param(threshold, Body, Search, T).
duplicates_extra_param(Search, Body, _Prefixes, start=Start) :-
    merged_scalar_param(start, Body, Search, Start).
duplicates_extra_param(Search, Body, _Prefixes, count=Count) :-
    merged_scalar_param(count, Body, Search, Count).
duplicates_extra_param(Search, Body, _Prefixes, snippet=Snippet) :-
    merged_scalar_param(snippet, Body, Search, Snippet).
duplicates_extra_param(Search, Body, _Prefixes, doc_type=repeated(Types)) :-
    merged_repeated_param(doc_type, Body, Search, Types).
duplicates_extra_param(Search, Body, Prefixes, doc_id=repeated(Ids)) :-
    merged_repeated_param(doc_id, Body, Search, Raw_Ids),
    maplist({Prefixes}/[Raw, Id]>>normalize_doc_id(Raw, Prefixes, Id),
            Raw_Ids, Ids).
duplicates_extra_param(Search, Body, _Prefixes, target_doc_type=repeated(Types)) :-
    merged_repeated_param(target_doc_type, Body, Search, Types).
duplicates_extra_param(Search, Body, Prefixes, target_doc_id=repeated(Ids)) :-
    merged_repeated_param(target_doc_id, Body, Search, Raw_Ids),
    maplist({Prefixes}/[Raw, Id]>>normalize_doc_id(Raw, Prefixes, Id),
            Raw_Ids, Ids).

reply_search_response(Request, Response_Body, Data_Version_Header) :-
    reply_search_response(Request, Response_Body, Data_Version_Header, none, none).

%% reply_search_response(+Request, +Response_Body, +Data_Version_Header,
%%                        +Served_Commit, +Served_Timestamp) is det.
%
%  Writes CORS headers, the TerminusDB-Data-Version header (from vectorlink),
%  and optional TerminusDB-Served-Commit / TerminusDB-Served-Timestamp headers
%  when the served commit is known. The served commit may differ from the
%  requested commit when the indexer is catching up (fallback to last-indexed).
reply_search_response(Request, Response_Body, Data_Version_Header, Served_Commit, Served_Timestamp) :-
    plugin_api:write_cors_headers(Request),
    (   Data_Version_Header \== none
    ->  format("TerminusDB-Data-Version: ~w~n", [Data_Version_Header])
    ;   true
    ),
    (   Served_Commit \== none
    ->  format("TerminusDB-Served-Commit: ~w~n", [Served_Commit])
    ;   true
    ),
    (   Served_Timestamp \== none
    ->  format("TerminusDB-Served-Timestamp: ~w~n", [Served_Timestamp])
    ;   true
    ),
    format("Content-Type: application/json~n~n"),
    write(Response_Body).

%% extract_commit_from_data_version(+Data_Version_Header, -Commit) is det.
%
%  Extracts the commit ID from a "commit:<id>" data version header.
%  Returns none if the header is missing or doesn't match the format.
extract_commit_from_data_version(none, none) :- !.
extract_commit_from_data_version("", none) :- !.
extract_commit_from_data_version(Header, Commit) :-
    atom_string(Header, HeaderStr),
    string_concat("commit:", Commit, HeaderStr),
    !.
extract_commit_from_data_version(_, none).

%% reply_embeddings_stream_headers(+Request, +Served_Commit,
%%                               +Store_Clustering, +Total_Count) is det.
%
%  Writes CORS and NDJSON streaming headers to current_output.
%  Used by both io_embeddings_forward_stream and io_embeddings_forward_post_stream
%  before streaming the NDJSON body line-by-line.
reply_embeddings_stream_headers(Request, Served_Commit, Store_Clustering, Total_Count) :-
    plugin_api:write_cors_headers(Request),
    format("Access-Control-Expose-Headers: X-Served-Commit, X-Store-Clustering, X-Total-Count~n"),
    format("Content-Type: application/x-ndjson~n"),
    format("X-Served-Commit: ~w~n", [Served_Commit]),
    format("X-Store-Clustering: ~w~n", [Store_Clustering]),
    format("X-Total-Count: ~w~n~n", [Total_Count]).

% ==========================================================================
% Index status response assembly (used by index_handler GET)
% ==========================================================================

%% assemble_index_status_response(+Indexer_Progress, +Branch_Name,
%%                                 +Last_Commit, +Branch_Head,
%%                                 +Engine_Stats, -Response) is det.
%
%  Constructs the index status API response dict from the Rust FFI
%  progress dict, the last indexed commit from vectorlink, the branch
%  head commit, and the engine statistics. Handles missing keys
%  defensively — Indexer_Progress may be a minimal dict like
%  json{status:not_found} with no branch_processing key.
assemble_index_status_response(Indexer_Progress, Branch_Name,
                               Last_Commit, Branch_Head,
                               Engine_Stats, Response) :-
    get_dict(status, Indexer_Progress, Status_Raw),
    % atom_json_dict/3 parses JSON string values as Prolog strings,
    % not atoms. Normalise to atom for reliable == comparison.
    (   atom(Status_Raw)
    ->  Status_Atom = Status_Raw
    ;   atom_string(Status_Atom, Status_Raw)
    ),
    % If the indexer registry has no task (not_found) or is not loaded
    % (indexer_unavailable) but the engine reports a valid last-indexed
    % commit, the index exists — the task simply completed and was removed
    % from the registry, or the Rust indexer FFI isn't compiled in. Override
    % the status to "completed" so the UI doesn't show "not_found" or
    % "indexer_unavailable" for a healthy, indexed branch.
    (   ( Status_Atom == not_found
      ; Status_Atom == indexer_unavailable
      ),
        Last_Commit \= null
    ->  Status_Value = completed
    ;   Status_Value = Status_Raw
    ),
    % A lagging index must not report completed: when no task is working
    % (not_found, indexer_unavailable, or a finished task kept as
    % completed) and the engine's last-indexed commit is not the branch
    % head, the status is "behind" with both commits exposed so the gap
    % is visible. Indexing and error states own their status — the gap
    % they report is already honest. A null Last_Commit means no index
    % exists (not_found is the honest answer); a null Branch_Head means
    % the head could not be resolved (commit descriptors, empty branch)
    % and no comparison is possible.
    (   memberchk(Status_Value, [completed, not_found, indexer_unavailable]),
        Last_Commit \= null,
        Branch_Head \= null,
        Last_Commit \= Branch_Head
    ->  Status_Final = behind
    ;   Status_Final = Status_Value
    ),
    (   get_dict(error, Indexer_Progress, Error_Value)
    ->  true
    ;   Error_Value = null
    ),
    (   get_dict(branch_processing, Indexer_Progress, BP)
    ->  true
    ;   BP = json{}
    ),
    (   get_dict(commits_processed, BP, Commits_Processed)
    ->  true
    ;   Commits_Processed = 0
    ),
    (   get_dict(total_commits, BP, Total_Commits)
    ->  true
    ;   Total_Commits = 0
    ),
    (   get_dict(current_commit, BP, Current_Commit)
    ->  true
    ;   Current_Commit = null
    ),
    (   get_dict(upcoming_commit, BP, Upcoming_Commit)
    ->  true
    ;   Upcoming_Commit = null
    ),
    (   get_dict(processed_documents, BP, Processed_Docs)
    ->  true
    ;   Processed_Docs = 0
    ),
    (   get_dict(total_documents, BP, Total_Docs)
    ->  true
    ;   Total_Docs = 0
    ),
    (   get_dict(documents_sent, BP, Docs_Sent)
    ->  true
    ;   Docs_Sent = 0
    ),
    (   get_dict(documents, Engine_Stats, Searchable_Docs)
    ->  true
    ;   Searchable_Docs = 0
    ),
    (   get_dict(chunks, Engine_Stats, Segments_Indexed)
    ->  true
    ;   Segments_Indexed = 0
    ),
    (   get_dict(indexed_commits, Engine_Stats, Commits_Received)
    ->  true
    ;   Commits_Received = 0
    ),
    (   get_dict(pending_index_documents, Engine_Stats, Pending_Indexing)
    ->  true
    ;   get_dict(pending_index_fragments, Engine_Stats, Pending_Indexing)
    ->  true
    ;   Pending_Indexing = 0
    ),
    (   get_dict(store_clustering, Engine_Stats, Store_Clustering_Raw)
    ->  (   Store_Clustering_Raw == true
        ->  Store_Clustering = true
        ;   Store_Clustering_Raw == false
        ->  Store_Clustering = false
        ;   Store_Clustering = null
        )
    ;   Store_Clustering = null
    ),
    % Read-only engines hand index work to the write-lock holder via the
    % task queue, so the response carries the local engine mode plus the
    % queue state for this ref (pending/underway; null when no task file).
    (   get_dict(read_only, Indexer_Progress, Read_Only)
    ->  true
    ;   Read_Only = false
    ),
    (   get_dict(handoff, Indexer_Progress, Handoff)
    ->  true
    ;   Handoff = null
    ),
    Engine_Section = json{
        processed_documents:Processed_Docs,
        total_documents:Total_Docs,
        documents_sent:Docs_Sent,
        searchable_documents:Searchable_Docs,
        text_segments_indexed:Segments_Indexed,
        commits_received:Commits_Received,
        pending_indexing:Pending_Indexing,
        store_clustering:Store_Clustering
    },
    Branch_Processing_Section = json{
        commits_processed:Commits_Processed,
        total_commits:Total_Commits,
        current_commit:Current_Commit,
        upcoming_commit:Upcoming_Commit
    },
    Response = json{
        status:Status_Final,
        error:Error_Value,
        read_only:Read_Only,
        handoff:Handoff,
        branch:Branch_Name,
        last_indexed_commit:Last_Commit,
        branch_head_commit:Branch_Head,
        branch_processing:Branch_Processing_Section,
        engine:Engine_Section
    }.

% ==========================================================================
% Index handler — explicit reindex trigger (POST), index deletion (DELETE),
% and indexing progress query (GET).
% ==========================================================================

index_handler(get, Path, Request, System_DB, Auth) :-
    plugin_api:api_report_errors(
        index,
        Request,
        (   plugin_api:resolve_descriptor_action_auth(
                '@schema':'Action/search', System_DB, Auth, Path, Descriptor),
            do_or_die(vectorlink:vectorlink_endpoint(Endpoint),
                      error(vectorlink_endpoint_not_configured(index_handler), _)),
            do_or_die(
                (   branch_descriptor{branch_name: Branch_Name} :< Descriptor
                ->  true
                ;   commit_descriptor{} :< Descriptor,
                    Branch_Name = none
                ),
                error(search_requires_branch_descriptor(Path), _)),
            vectorlink:descriptor_graphspec(Descriptor, Branch_Path),
            vectorlink:descriptor_domain(Descriptor, Domain),
            % 1. Get indexer progress from the Rust IndexerRegistry.
            %    The FFI returns a JSON string (not a Prolog dict) because
            %    swipl-rs's serialize_to_term doesn't respect
            %    skip_serializing_if for Option fields. We parse it here.
            (   plugin_api:indexer_available
            ->  (   plugin_api:indexer_progress(Branch_Path, Branch_Name, Progress_JSON)
                ->  json:atom_json_dict(Progress_JSON, Indexer_Progress, [default_tag(json)])
                ;   Indexer_Progress = json{status:not_found}
                )
            ;   Indexer_Progress = json{status:indexer_unavailable}
            ),
            % 2. Query vectorlink /last-indexed synchronously for the engine's
            %    current indexed commit.
            catch(
                (   vectorlink:io_get_last_indexed(Endpoint, Domain, Branch_Name, Last_Indexed),
                    get_dict(commit, Last_Indexed, Last_Commit_Raw),
                    vectorlink:normalise_commit_value(Last_Commit_Raw, Last_Commit)
                ),
                _,
                Last_Commit = null
            ),
            % 2b. Resolve the branch head so the status can distinguish a
            %     lagging index (behind) from a caught-up one (completed).
            %     Commit descriptors name no branch — head stays null and
            %     assembly skips the comparison.
            (   branch_descriptor{repository_descriptor: Repo_Desc} :< Descriptor,
                branch_head_commit(Repo_Desc, Branch_Name, Head_Uri)
            ->  commit_id_uri(Repo_Desc, Branch_Head, Head_Uri)
            ;   Branch_Head = null
            ),
            % 2c. (not_found → completed and lagging → behind overrides are
            %     handled in assemble_index_status_response, where they're
            %     unit-tested.)

            % 3. Query vectorlink /statistics?domain=... for engine-side counts.
            catch(
                vectorlink:io_statistics_for_domain(Endpoint, Domain, Engine_Stats),
                _,
                Engine_Stats = json{documents:0, chunks:0, indexed_commits:0,
                                    pending_index_fragments:0,
                                    store_clustering:null}
            ),
            % 4. Assemble the response using the extracted predicate.
            vectorlink:assemble_index_status_response(
                Indexer_Progress, Branch_Name, Last_Commit, Branch_Head,
                Engine_Stats, Response0),
            plugin_api:write_cors_headers(Request),
            format("Content-Type: application/json~n~n"),
            json:json_write_dict(current_output, Response0, [width(0)])
        )
    ).

index_handler(put, Path, Request, System_DB, Auth) :-
    index_handler(post, Path, Request, System_DB, Auth).

index_handler(post, Path, Request, System_DB, Auth) :-
    plugin_api:api_report_errors(
        index,
        Request,
        (   plugin_api:resolve_descriptor_action_auth(
                '@schema':'Action/reindex_write', System_DB, Auth, Path, _Descriptor),
            vectorlink:io_index_branch(System_DB, Auth, Path, Target_Commit),
            plugin_api:write_cors_headers(Request),
            format("Content-Type: application/json~n~n"),
            (   plugin_api:indexer_engine_read_only
            ->  % This instance is read-only: the request was
                % written to the shared task queue for the
                % write-lock holder — no local task was spawned.
                json:json_write_dict(current_output, json{'@type':'api:IndexResponse',
                        'api:status':'api:success',
                        'api:target_commit':Target_Commit,
                        'api:message':'Index request handed off to the instance holding the index write lock'}, [width(0)])
            ;   json:json_write_dict(current_output, json{'@type':'api:IndexResponse','api:status':'api:success',
                        'api:target_commit':Target_Commit}, [width(0)])
            )
        )
    ).

index_handler(delete, Path, Request, System_DB, Auth) :-
    plugin_api:api_report_errors(
        index,
        Request,
        (   vectorlink:io_delete_branch_index(System_DB, Auth, Path),
            (   plugin_api:indexer_engine_read_only
            ->  Message = "Index delete handed off to the instance holding the index write lock"
            ;   format(string(Message), "Index for ~w deleted", [Path])
            ),
            plugin_api:write_cors_headers(Request),
            format("Content-Type: application/json~n~n"),
            json:json_write_dict(current_output, json{'@type':'api:IndexResponse','api:status':'api:success',
                        'api:message':Message}, [width(0)])
        )
    ).

% ==========================================================================
% Embeddings retrieval proxy
% ==========================================================================

%% build_embeddings_url(+Endpoint, +Domain, +Commit, +Doc_Ids, +Doc_Types, +Ancestors, -URL) is det.
%
%  Constructs the vectorlink /embeddings URL with query parameters.
%  Doc_Ids and Doc_Types are sent as comma-separated single params
%  (doc_ids=A,B&doc_types=X,Y) matching vectorlink's EmbeddingsParams struct.
build_embeddings_url(Endpoint, Domain, Search_Ref, Doc_Ids, Doc_Types, Ancestors, URL) :-
    plugin_api:encode_query_value(Domain, Enc_Domain),
    search_ref_param(Search_Ref, Ref_Params),
    (   Doc_Ids = []
    ->  Doc_Id_Params = ''
    ;   maplist([Id, Enc]>>(plugin_api:encode_query_value(Id, Enc)), Doc_Ids, Enc_Ids),
        atomic_list_concat(Enc_Ids, ',', Doc_Ids_Joined),
        format(atom(Doc_Id_Params), "&doc_ids=~w", [Doc_Ids_Joined])
    ),
    (   Doc_Types = []
    ->  Doc_Type_Params = ''
    ;   maplist([Type, Enc]>>(plugin_api:encode_query_value(Type, Enc)), Doc_Types, Enc_Types),
        atomic_list_concat(Enc_Types, ',', Doc_Types_Joined),
        format(atom(Doc_Type_Params), "&doc_types=~w", [Doc_Types_Joined])
    ),
    ancestor_query_params(Ancestors, Ancestor_Params),
    format(atom(URL), "~w/embeddings?domain=~w~w~w~w~w",
           [Endpoint, Enc_Domain, Ref_Params, Doc_Id_Params, Doc_Type_Params, Ancestor_Params]).

%% io_embeddings_forward(+Endpoint, +Domain, +Search_Ref, +Doc_Ids, +Doc_Types, +Ancestors,
%%                       +Extra_Params, -Response_Body) is det.
%
%  Forwards a GET /embeddings request to the vectorlink engine.
io_embeddings_forward(Endpoint, Domain, Search_Ref, Doc_Ids, Doc_Types, Ancestors,
                     Extra_Params, Response_Body) :-
    assert_search_backend,
    search_auth_header(AuthHeader),
    build_embeddings_url(Endpoint, Domain, Search_Ref, Doc_Ids, Doc_Types, Ancestors, Base_URL),
    append_extra_params(Base_URL, Extra_Params, URL),
    setup_call_cleanup(
        engine_http_open(URL, In,
                  [ status_code(Status),
                    AuthHeader,
                    request_header('Accept' = 'application/json'),
                    header(terminusdb_data_version, _DV_Raw)
                  ]),
        read_string(In, _, Response_Body),
        close(In)),
    handle_forward_response(Status, Response_Body, URL).

%% io_embeddings_forward_stream(+Endpoint, +Domain, +Search_Ref, +Doc_Ids, +Doc_Types,
%%                              +Ancestors, +Extra_Params, +Request, +Prefixes,
%%                              -Served_Commit, -Store_Clustering, -Total_Count) is det.
%
%  Forwards a GET /embeddings request to vectorlink with Accept: application/x-ndjson.
%  Writes CGI headers to current_output, then streams the NDJSON response body
%  line-by-line from vectorlink to current_output (the CGI pipe stream).
%  If Prefixes is not 'none', compacts doc_id fields in each NDJSON line.
%  This achieves true end-to-end streaming without buffering the full response.
io_embeddings_forward_stream(Endpoint, Domain, Search_Ref, Doc_Ids, Doc_Types, Ancestors,
                            Extra_Params, Request, Prefixes,
                            Served_Commit, Store_Clustering, Total_Count) :-
    assert_search_backend,
    search_auth_header(AuthHeader),
    build_embeddings_url(Endpoint, Domain, Search_Ref, Doc_Ids, Doc_Types, Ancestors, Base_URL),
    append_extra_params(Base_URL, Extra_Params, URL),
    setup_call_cleanup(
        engine_http_open(URL, In,
                  [ status_code(Status),
                    AuthHeader,
                    request_header('Accept' = 'application/x-ndjson'),
                    header(x_served_commit, Served_Commit_Raw),
                    header(x_store_clustering, Store_Clustering_Raw),
                    header(x_total_count, Total_Count_Raw)
                  ]),
        (   handle_forward_response(Status, "", URL),
            (   var(Served_Commit_Raw) -> Served_Commit = "" ; Served_Commit = Served_Commit_Raw ),
            (   var(Store_Clustering_Raw) -> Store_Clustering = "false" ; Store_Clustering = Store_Clustering_Raw ),
            (   var(Total_Count_Raw) -> Total_Count = "0" ; Total_Count = Total_Count_Raw ),
            reply_embeddings_stream_headers(Request, Served_Commit, Store_Clustering, Total_Count),
            stream_ndjson_from(In, Prefixes)
        ),
        close(In)).

%% io_embeddings_forward_post_stream(+Endpoint, +Domain, +Search_Ref, +Doc_Ids,
%%   +Doc_Types, +Ancestors, +Request, +Prefixes,
%%   -Served_Commit, -Store_Clustering, -Total_Count) is det.
%
%  POSTs a JSON body to vectorlink /embeddings with stream=true,
%  then streams the NDJSON response back with per-line doc_id compaction.
io_embeddings_forward_post_stream(Endpoint, Domain, Search_Ref, Doc_Ids, Doc_Types, Ancestors,
                                  Request, Prefixes,
                                  Served_Commit, Store_Clustering, Total_Count) :-
    assert_search_backend,
    search_auth_header(AuthHeader),
    format(atom(URL), "~w/embeddings", [Endpoint]),
    (   Search_Ref = commit(Commit)
    ->  JSON_Body = _{domain: Domain, commit: Commit,
                       doc_ids: Doc_Ids, doc_types: Doc_Types,
                       ancestors: Ancestors, stream: true}
    ;   Search_Ref = branch(Branch),
        JSON_Body = _{domain: Domain, branch: Branch,
                       doc_ids: Doc_Ids, doc_types: Doc_Types,
                       ancestors: Ancestors, stream: true}
    ),
    setup_call_cleanup(
        engine_http_open(URL, In,
                  [ method(post),
                    status_code(Status),
                    AuthHeader,
                    request_header('Content-Type' = 'application/json'),
                    request_header('Accept' = 'application/x-ndjson'),
                    post(json(JSON_Body)),
                    header(x_served_commit, Served_Commit_Raw),
                    header(x_store_clustering, Store_Clustering_Raw),
                    header(x_total_count, Total_Count_Raw)
                  ]),
        (   handle_forward_response(Status, "", URL),
            (   var(Served_Commit_Raw) -> Served_Commit = "" ; Served_Commit = Served_Commit_Raw ),
            (   var(Store_Clustering_Raw) -> Store_Clustering = "false" ; Store_Clustering = Store_Clustering_Raw ),
            (   var(Total_Count_Raw) -> Total_Count = "0" ; Total_Count = Total_Count_Raw ),
            reply_embeddings_stream_headers(Request, Served_Commit, Store_Clustering, Total_Count),
            stream_ndjson_from(In, Prefixes)
        ),
        close(In)).

%% compact_ndjson_line(+Line, +Prefixes, -CompactedLine) is det.
%%
%%  Compacts the doc_id field in a single NDJSON line using Prefixes.
%%  Uses a targeted string replacement on the doc_id field only,
%%  avoiding full JSON parse/serialize which is too slow for large
%%  embedding arrays (768 floats per line, 2000+ lines).
%%  The doc_id is always the first key in the NDJSON output from
%%  vectorlink, so we can safely target "doc_id":"<iri>" at the
%%  start of the line without risking corruption of embedding data.
%%  Handles escaped quotes (\"") in the IRI by skipping them when
%%  searching for the closing quote.
compact_ndjson_line(Line, Prefixes, Compacted) :-
    (   string(Line)
    ->  Line_Str = Line
    ;   atom_string(Line, Line_Str)
    ),
    (   sub_string(Line_Str, Before, _, _, '"doc_id":"')
    ->  Prefix_Len = 10,
        Start is Before + Prefix_Len,
        string_length(Line_Str, Total_Len),
        After_Len is Total_Len - Start,
        sub_string(Line_Str, Start, After_Len, _, Rest),
        (   find_closing_quote(Rest, 0, QPos)
        ->  sub_string(Rest, 0, QPos, _, Full_IRI),
            compress_dict_uri(Full_IRI, Prefixes, Compacted_Id),
            sub_string(Line_Str, 0, Start, _, Head),
            After_IRI_Pos is QPos + 1,
            sub_string(Rest, After_IRI_Pos, _, 0, Tail),
            string_concat(Head, Compacted_Id, T1),
            string_concat(T1, '"', T2),
            string_concat(T2, Tail, Compacted)
        ;   Compacted = Line_Str
        )
    ;   Compacted = Line_Str
    ).

%% find_closing_quote(+String, +StartPos, -QuotePos) is semidet.
%%
%%  Finds the position of the first unescaped " in String starting
%%  from StartPos. Skips \" (escaped quote) sequences. An escaped
%%  quote is a " preceded by an odd number of backslashes.
find_closing_quote(String, Pos, QuotePos) :-
    string_length(String, Len),
    Pos < Len,
    sub_string(String, Pos, 1, _, Char),
    (   Char == "\""
    ->  (   Pos > 0
        ->  Before_Pos is Pos - 1,
            count_trailing_backslashes(String, Before_Pos, 0, Count),
            (   Count mod 2 =:= 0
            ->  QuotePos = Pos
            ;   Next_Pos is Pos + 1,
                find_closing_quote(String, Next_Pos, QuotePos)
            )
        ;   QuotePos = Pos
        )
    ;   Next_Pos is Pos + 1,
        find_closing_quote(String, Next_Pos, QuotePos)
    ).

%% count_trailing_backslashes(+String, +Pos, +Acc, -Count) is det.
%%
%%  Counts consecutive backslashes ending at Pos, accumulating in Acc.
count_trailing_backslashes(String, Pos, Acc, Count) :-
    (   Pos >= 0,
        sub_string(String, Pos, 1, _, BS),
        BS == "\\"
    ->  Next_Pos is Pos - 1,
        Next_Acc is Acc + 1,
        count_trailing_backslashes(String, Next_Pos, Next_Acc, Count)
    ;   Count = Acc
    ).

%% stream_ndjson_from(+In) is det.
%%
%%  Reads NDJSON lines from input stream In and writes each line
%%  to current_output, flushing after each line for incremental streaming.
stream_ndjson_from(In) :-
    stream_ndjson_from(In, none).

%% stream_ndjson_from(+In, +Prefixes) is det.
%%
%%  Reads NDJSON lines from input stream In and writes each line
%%  to current_output, flushing after each line for incremental streaming.
%%  If Prefixes is not 'none', compacts the doc_id field in each line.
stream_ndjson_from(In, Prefixes) :-
    read_line_to_string(In, Line),
    (   Line == end_of_file
    ->  true
    ;   (   Prefixes == none
        ->  format("~s~n", [Line]),
            flush_output,
            stream_ndjson_from(In, Prefixes)
        ;   catch(compact_ndjson_line(Line, Prefixes, Compacted),
                Error,
                (   format(user_error, "[ERROR] compact_ndjson_line failed: ~q~n", [Error]),
                    format("{\"error\":\"compaction_failed\"}~n"),
                    flush_output,
                    !,
                    fail
                )),
            format("~s~n", [Compacted]),
            flush_output,
            stream_ndjson_from(In, Prefixes)
        )
    ).

%% embeddings_handler(+Method, +Path, +Request, +System_DB, +Auth)
%
%  HTTP handler for GET/POST /api/plugin/search-embeddings/<path>.
%  GET: proxies to vectorlink GET /embeddings with query params.
%  POST: reads JSON body with doc_ids/doc_types, expands compact IDs,
%        forwards to vectorlink POST /embeddings with stream=true,
%        streams NDJSON back with per-line doc_id compaction.
embeddings_handler(get, Path, Request, System_DB, Auth) :-
    (   memberchk(search(Search), Request)
    ->  true
    ;   Search = []),
    (   memberchk(accept(Accept), Request),
        member(media(application/'x-ndjson', _, _, _), Accept)
    ->  Streaming = true
    ;   Streaming = false
    ),
    plugin_api:api_report_errors(
        search,
        Request,
        (
            plugin_api:resolve_descriptor_action_auth(
                '@schema':'Action/search', System_DB, Auth, Path, Descriptor),
            do_or_die(vectorlink:vectorlink_endpoint(Endpoint),
                      error(vectorlink_endpoint_not_configured(embeddings_handler), _)),
            do_or_die(
                (   branch_descriptor{branch_name: Branch_Name} :< Descriptor
                ->  true
                ;   commit_descriptor{} :< Descriptor,
                    Branch_Name = none
                ),
                error(search_requires_branch_descriptor(Path), _)),
            get_dict(repository_descriptor, Descriptor, Repository_Descriptor),
            vectorlink:descriptor_domain(Descriptor, Domain),
            vectorlink:resolve_search_commit(Descriptor, Search_Ref, _Commit_Uri, Ancestors),
            vectorlink:compress_flag(Search, Compress),
            vectorlink:maybe_prefixes(Compress, Descriptor, Prefixes),
            vectorlink:embeddings_extra_params(Search, Prefixes, Doc_Ids, Doc_Types, Extra_Params),
            catch(
                (   Streaming == true
                ->  vectorlink:io_embeddings_forward_stream(Endpoint, Domain,
                                      Search_Ref, Doc_Ids, Doc_Types, Ancestors,
                                      Extra_Params, Request, Prefixes,
                                      _Served_Commit, _Store_Clustering, _Total_Count)
                ;   vectorlink:io_embeddings_forward(Endpoint, Domain,
                                      Search_Ref, Doc_Ids, Doc_Types, Ancestors,
                                      Extra_Params, Response_Body),
                    vectorlink:maybe_compact_response(Compress, Response_Body,
                                       Descriptor, Final_Body),
                    vectorlink:reply_search_with_metadata(Request, Final_Body,
                                       none, Repository_Descriptor)
                ),
                error(vectorlink_forward_failed(404, Engine_Body, _Fail_URL), _),
                (   vectorlink:maybe_nudge_push_async(System_DB, Auth, Path, Branch_Name),
                    throw(error(search_not_indexed(Path, Engine_Body), _))
                )
            )
        )
    ).

embeddings_handler(post, Path, Request, System_DB, Auth) :-
    (   memberchk(search(Search), Request)
    ->  true
    ;   Search = []),
    plugin_api:api_report_errors(
        search,
        Request,
        (
            plugin_api:resolve_descriptor_action_auth(
                '@schema':'Action/search', System_DB, Auth, Path, Descriptor),
            do_or_die(vectorlink:vectorlink_endpoint(Endpoint),
                      error(vectorlink_endpoint_not_configured(embeddings_handler), _)),
            do_or_die(
                (   branch_descriptor{branch_name: Branch_Name} :< Descriptor
                ->  true
                ;   commit_descriptor{} :< Descriptor,
                    Branch_Name = none
                ),
                error(search_requires_branch_descriptor(Path), _)),
            get_dict(repository_descriptor, Descriptor, _Repository_Descriptor),
            vectorlink:descriptor_domain(Descriptor, Domain),
            vectorlink:resolve_search_commit(Descriptor, Search_Ref, _Commit_Uri, Ancestors),
            vectorlink:compress_flag(Search, Compress),
            vectorlink:maybe_prefixes(Compress, Descriptor, Prefixes),
            %% Read JSON body from request (plugin API populates payload for JSON POST)
            (   memberchk(payload(Body), Request),
                is_dict(Body)
            ->  true
            ;   Body = _{}
            ),
            %% Extract and expand doc_ids from body
            (   get_dict(doc_ids, Body, Raw_Doc_Ids)
            ->  maplist(vectorlink:expand_doc_id(Prefixes), Raw_Doc_Ids, Doc_Ids)
            ;   Doc_Ids = []
            ),
            %% Extract doc_types from body
            (   get_dict(doc_types, Body, Raw_Doc_Types)
            ->  Doc_Types = Raw_Doc_Types
            ;   Doc_Types = []
            ),
            catch(
                vectorlink:io_embeddings_forward_post_stream(Endpoint, Domain,
                                      Search_Ref, Doc_Ids, Doc_Types, Ancestors,
                                      Request, Prefixes,
                                      _Served_Commit, _Store_Clustering, _Total_Count),
                error(vectorlink_forward_failed(404, Engine_Body, _Fail_URL), _),
                (   vectorlink:maybe_nudge_push_async(System_DB, Auth, Path, Branch_Name),
                    throw(error(search_not_indexed(Path, Engine_Body), _))
                )
            )
        )
    ).

%% embeddings_extra_params(+Search, +Prefixes, -Doc_Ids, -Doc_Types, -Extra_Params) is det.
%
%  Extracts doc_id and doc_type (repeated) from query params and normalizes them.
%  Reuses search_extra_params/4 with an empty body (GET-only endpoint)
%  then splits the result into Doc_Ids, Doc_Types, and Extra_Params (count etc.).
embeddings_extra_params(Search, Prefixes, Doc_Ids, Doc_Types, Extra) :-
    search_extra_params(Search, _{}, Prefixes, Params),
    (   select(doc_id=repeated(Doc_Ids), Params, Rest1)
    ->  true
    ;   Doc_Ids = [],
        Rest1 = Params
    ),
    (   select(doc_type=repeated(Doc_Types), Rest1, Rest2)
    ->  true
    ;   Doc_Types = [],
        Rest2 = Rest1
    ),
    findall(Param, embeddings_extra_param(Rest2, Param), Extra).

embeddings_extra_param(Params, count=Count) :-
    memberchk(count=Count, Params).

% ==========================================================================
% Route registration
% ==========================================================================

:- plugin_api:register_route(api(index/Path),
    plugin_api:cors_handler(Method, vectorlink:index_handler(Path)),
    [method(Method), prefix, time_limit(infinite),
     methods([options,get,post,put,delete])]).

:- plugin_api:register_route(api(search/Path),
    plugin_api:cors_handler(Method, vectorlink:search_handler(Path)),
    [method(Method), prefix, time_limit(infinite), methods([options,get,post])]).

:- plugin_api:register_route(api(suggest/Path),
    plugin_api:cors_handler(Method, vectorlink:suggest_handler(Path)),
    [method(Method), prefix, time_limit(infinite), methods([options,get])]).

:- plugin_api:register_route(api(similar/Path),
    plugin_api:cors_handler(Method, vectorlink:similar_handler(Path)),
    [method(Method), prefix, time_limit(infinite), methods([options,get,post])]).

:- plugin_api:register_route(api(duplicates/Path),
    plugin_api:cors_handler(Method, vectorlink:duplicates_handler(Path)),
    [method(Method), prefix, time_limit(infinite), methods([options,get])]).

% /api/resolve route moved to search_resolve.pl plugin.

:- plugin_api:register_route(api(compare),
    plugin_api:cors_handler(Method, vectorlink:compare_handler),
    [method(Method), time_limit(infinite), methods([options,post])]).

:- plugin_api:register_route(api(plugin/'search-embeddings'/Path),
    plugin_api:cors_handler(Method, vectorlink:embeddings_handler(Path)),
    [method(Method), prefix, time_limit(infinite), tdb_stream, methods([options,get,post])]).

% ==========================================================================
% Stub HTTP server for unit tests
% ==========================================================================

:- dynamic stub_received/2.
:- dynamic stub_last_indexed_response/1.
:- dynamic stub_push_call_count/1.
:- dynamic stub_check_response/2.
:- dynamic stub_push_response_override/1.

push_stub_port(19876).

start_push_stub(Port) :-
    push_stub_port(Port),
    retractall(stub_received(_, _)),
    retractall(stub_last_indexed_response(_)),
    retractall(stub_push_call_count(_)),
    retractall(stub_check_response(_, _)),
    retractall(stub_push_response_override(_)),
    assertz(stub_push_call_count(0)),
    % The stub server starts once per process and is reused across tests:
    % see stop_push_stub/1 for why it is never stopped.
    (   catch(http_workers(Port, _), _, fail)
    ->  true
    ;   http_handler('/last-indexed', push_stub_last_indexed, []),
        http_handler('/push', push_stub_push, [methods([post])]),
        http_handler('/check', push_stub_check, []),
        http_handler('/domain', push_stub_domain_delete, [methods([delete])]),
        http_handler('/resolve', push_stub_resolve, [methods([post])]),
        http_handler('/candidates', push_stub_candidates, [methods([post])]),
        http_handler('/embeddings', push_stub_embeddings, [methods([get])]),
        http_server(http_dispatch, [port(Port), workers(1)])
    ).

stop_push_stub(_Port) :-
    % http_stop_server/2 can hang the SWI-Prolog 10.0.x accept thread when
    % the stop signal races connection handling; the stub is reused across
    % tests and process exit reclaims it, so it is never stopped here.
    retractall(stub_received(_, _)),
    retractall(stub_last_indexed_response(_)),
    retractall(stub_push_call_count(_)),
    retractall(stub_check_response(_, _)),
    retractall(stub_push_response_override(_)).

push_stub_last_indexed(Request) :-
    (   memberchk(search(Search), Request)
    ->  true
    ;   Search = []
    ),
    assertz(stub_received(last_indexed, Search)),
    (   memberchk(authorization(AuthText), Request),
        http_authorization_data(AuthText, basic(User, Secret))
    ->  assertz(stub_received(last_indexed_auth, basic(User, Secret)))
    ;   true
    ),
    (   stub_last_indexed_response(ResponseJson)
    ->  true
    ;   ResponseJson = '{"branch":"main","commit":null,"version":0}'
    ),
    format("Content-Type: application/json~n~n"),
    write(ResponseJson).

push_stub_push(Request) :-
    (   memberchk(search(Search), Request)
    ->  true
    ;   Search = []
    ),
    retract(stub_push_call_count(N)),
    N1 is N + 1,
    assertz(stub_push_call_count(N1)),
    assertz(stub_received(push_params(N1), Search)),
    assertz(stub_received(push_params, Search)),
    (   memberchk(authorization(AuthText), Request),
        http_authorization_data(AuthText, basic(User, Secret))
    ->  assertz(stub_received(push_auth, basic(User, Secret)))
    ;   true
    ),
    (   http_read_data(Request, Body, [to(string)])
    ->  assertz(stub_received(push_body(N1), Body))
    ;   true
    ),
    (   memberchk(transfer_encoding(chunked), Request)
    ->  assertz(stub_received(push_chunked, true))
    ;   true
    ),
    format(atom(Task_Id), "task-stub-~w", [N1]),
    format(atom(CheckJson), '{"status":"Complete","task_id":"~w"}', [Task_Id]),
    assertz(stub_check_response(Task_Id, CheckJson)),
    (   stub_push_response_override(status(Override_Code))
    ->  format("Status: ~w~n", [Override_Code]),
        format("Content-Type: text/plain~n~n"),
        format("Conflict")
    ;   format("Content-Type: text/plain~n~n"),
        write(Task_Id)
    ).

push_stub_check(Request) :-
    (   memberchk(search(Search), Request)
    ->  true
    ;   Search = []
    ),
    (   memberchk(task_id=Task_Id_Raw, Search)
    ->  (   atom(Task_Id_Raw)
        ->  atom_string(Task_Id_Raw, Task_Id_Str),
            atom_string(Task_Id, Task_Id_Str)
        ;   Task_Id = Task_Id_Raw
        )
    ;   Task_Id = unknown
    ),
    atom_string(Task_Id, Task_Id_Key),
    (   stub_check_response(Task_Id_Key, ResponseJson)
    ->  format("Content-Type: application/json~n~n"),
        write(ResponseJson)
    ;   format("Status: 404~n"),
        format("Content-Type: text/plain~n~n"),
        format("Task not found: ~w", [Task_Id])
    ).

push_stub_domain_delete(Request) :-
    (   memberchk(search(Search), Request)
    ->  true
    ;   Search = []
    ),
    assertz(stub_received(domain_delete, Search)),
    format("Status: 204~n"),
    format("Content-Type: text/plain~n~n").

push_stub_resolve(Request) :-
    (   http_read_data(Request, Body, [to(string)])
    ->  assertz(stub_received(resolve_body, Body))
    ;   true
    ),
    assertz(stub_received(resolve_called, true)),
    format("Content-Type: application/json~n~n"),
    write('{"matches":[]}').

push_stub_candidates(Request) :-
    (   http_read_data(Request, Body, [to(string)])
    ->  assertz(stub_received(candidates_body, Body))
    ;   true
    ),
    assertz(stub_received(candidates_called, true)),
    format("Content-Type: application/json~n~n"),
    write('{"set_to_target":{"doc/set_a":[{"id":"doc/target_a","distance":0.1}]},"target_to_set":{"doc/target_a":[{"id":"doc/set_a","distance":0.1}]},"stats":{"set_points":1,"target_points":1,"set_to_target_edges":1,"target_to_set_edges":1,"elapsed_ms":5}}').

push_stub_embeddings(Request) :-
    (   memberchk(search(Search), Request)
    ->  true
    ;   Search = []
    ),
    assertz(stub_received(embeddings_called, Search)),
    (   memberchk(accept(Accept), Request),
        member(media(application/'x-ndjson', _, _, _), Accept)
    ->  format("Content-Type: application/x-ndjson~n"),
        format("X-Served-Commit: stub-commit~n"),
        format("X-Store-Clustering: false~n"),
        format("X-Total-Count: 0~n~n"),
        write('{"@id":"doc1","@type":"Article","title":"Test Article 1"}'), nl,
        write('{"@id":"doc2","@type":"Article","title":"Test Article 2"}'), nl
    ;   format("Content-Type: application/json~n~n"),
        write('{"doc_embeddings":{},"clustering_embeddings":{},"store_clustering":false,"served_commit":"stub-commit"}')
    ).

% ==========================================================================
% clean_vectorlink_test_env — test helper to clear plugin config tables + env vars
% ==========================================================================

clean_vectorlink_test_env :-
    abolish_plugin_env('TERMINUSDB_VECTORLINK_ENDPOINT'),
    abolish_table_subgoals(plugin_api_config:plugin_consume_env_default('TERMINUSDB_SEARCH_ADMIN_USER', admin, _)),
    abolish_table_subgoals(plugin_api_config:plugin_consume_env_default('TERMINUSDB_SEARCH_ADMIN_SECRET', root, _)),
    (   current_predicate(config:clear_indexer_backend_config/0)
    ->  config:clear_indexer_backend_config
    ;   true
    ),
    readiness:reset_readiness,
    unsetenv('TERMINUSDB_INDEXER_BACKEND'),
    unsetenv('TERMINUSDB_SEMANTIC_INDEXER_ENDPOINT'),
    unsetenv('TERMINUSDB_VECTORLINK_ENDPOINT'),
    unsetenv('TERMINUSDB_SEARCH_ADMIN_USER'),
    unsetenv('TERMINUSDB_SEARCH_ADMIN_SECRET').

% ==========================================================================
% silence_user_error(:Goal) is det.
%
%  Run Goal with the Prolog user_error stream temporarily rebound to a
%  null stream, then restore the original user_error. Use only in unit
%  tests where the json_log output is not the object under test.
silence_user_error(Goal) :-
    stream_property(OldErr, alias(user_error)),
    setup_call_cleanup(
        (   open_null_stream(Null),
            set_stream(Null, alias(user_error))
        ),
        once(Goal),
        (   flush_output(Null),
            close(Null),
            set_stream(OldErr, alias(user_error))
        )
    ).

% ==========================================================================
% Indexer backend selector tests (moved from api_init.pl)
%
% These tests verify config-layer behaviour: indexer_backend/1,
% check_indexer_backend_config/0 (both in config(terminus_config)),
% and the plugin-owned vectorlink_endpoint/1, vectorlink_admin_user/1,
% vectorlink_admin_secret/1.
%
% They cannot live in terminus_config.pl because config is loaded before
% set_test_options(load(always)) during bootstrap, so plunit blocks there
% are discarded.
% ==========================================================================

:- begin_tests(vectorlink_endpoint_detection).

:- dynamic probe_calls/1.

counting_probe :-
    (   retract(probe_calls(N))
    ->  true
    ;   N = 0),
    succ(N, N1),
    asserta(probe_calls(N1)).

clear_probe_state :-
    retractall(probe_calls(_)),
    retractall(vectorlink:endpoint_probe_cache(_, _, _)).

test("probe_cached runs the probe at most once per second",
     [cleanup(clear_probe_state)]) :-
    clear_probe_state,
    probe_cached(ttl_key, counting_probe, true),
    probe_cached(ttl_key, counting_probe, true),
    probe_cached(ttl_key, counting_probe, true),
    once(probe_calls(1)).

test("probe_cache expires after one second",
     [cleanup(clear_probe_state)]) :-
    clear_probe_state,
    probe_cached(ttl_key, counting_probe, true),
    % backdate the cache entry past the one-second window
    retract(vectorlink:endpoint_probe_cache(ttl_key, _, _)),
    asserta(vectorlink:endpoint_probe_cache(ttl_key, true, 0)),
    probe_cached(ttl_key, counting_probe, true),
    once(probe_calls(2)).

test("probe_cached caches a failing probe as false",
     [cleanup(clear_probe_state)]) :-
    clear_probe_state,
    probe_cached(ttl_key, fail, false),
    probe_cached(ttl_key, fail, false),
    \+ probe_calls(_).

test("embedding_endpoint_available is true against a live openai-compatible endpoint",
     [setup((clear_probe_state,
             setenv('VECTORLINK_EMBED_URL', 'http://localhost:19876'),
             http_handler('/v1/models', stub_models, []),
             catch(start_push_stub(19876), _, true))),
      cleanup((clear_probe_state,
               catch(stop_push_stub(19876), _, true),
               unsetenv('VECTORLINK_EMBED_URL')))]) :-
    embedding_endpoint_available.

stub_models(_Request) :-
    format("Content-Type: application/json~n~n"),
    write('{"object":"list","data":[]}').

test("embedding_tokenizer_available reflects the shipped asset",
     [cleanup(unsetenv('VECTORLINK_TOKENIZER_PATH'))]) :-
    (   getenv('VECTORLINK_TOKENIZER_PATH', _)
    ->  unsetenv('VECTORLINK_TOKENIZER_PATH')
    ;   true),
    embedding_tokenizer_available(true).

test("auto_configure selects vectorlink when the endpoint answers",
     [setup((clear_probe_state,
             unsetenv('TERMINUSDB_INDEXER_BACKEND'),
             setenv('VECTORLINK_EMBED_URL', 'http://localhost:19876'),
             http_handler('/v1/models', stub_models, []),
             catch(start_push_stub(19876), _, true))),
      cleanup((clean_vectorlink_test_env,
               clear_probe_state,
               catch(stop_push_stub(19876), _, true),
               unsetenv('VECTORLINK_EMBED_URL'))),
      true(Backend == vectorlink)]) :-
    auto_configure_indexer,
    config:indexer_backend(Backend).

test("auto_configure leaves the backend alone without an endpoint",
     [setup((clear_probe_state,
             unsetenv('TERMINUSDB_INDEXER_BACKEND'),
             % port 9 (discard) — nothing answers there
             setenv('VECTORLINK_EMBED_URL', 'http://localhost:9'))),
      cleanup((clean_vectorlink_test_env,
               clear_probe_state,
               unsetenv('VECTORLINK_EMBED_URL'))),
      true(Backend == none)]) :-
    auto_configure_indexer,
    config:indexer_backend(Backend).

test("auto_configure respects an explicitly chosen backend",
     [setup((clear_probe_state,
             setenv('TERMINUSDB_INDEXER_BACKEND', 'http_vectorlink'),
             setenv('VECTORLINK_EMBED_URL', 'http://localhost:9'))),
      cleanup((clean_vectorlink_test_env,
               clear_probe_state,
               unsetenv('VECTORLINK_EMBED_URL'))),
      true(Backend == http_vectorlink)]) :-
    auto_configure_indexer,
    config:indexer_backend(Backend).

:- end_tests(vectorlink_endpoint_detection).

:- begin_tests(vectorlink_indexer_backend_selector).

test("default backend is none when unset",
     [ setup(clean_vectorlink_test_env),
       cleanup(clean_vectorlink_test_env),
       true(Backend == none)
     ]) :-
    config:indexer_backend(Backend).

test("none with no endpoints set passes the startup check",
     [ setup(clean_vectorlink_test_env),
       cleanup(clean_vectorlink_test_env)
     ]) :-
    config:check_indexer_backend_config.

test("explicit none with no endpoints passes the startup check",
     [ setup((clean_vectorlink_test_env,
              setenv('TERMINUSDB_INDEXER_BACKEND', none))),
       cleanup(clean_vectorlink_test_env)
     ]) :-
    config:check_indexer_backend_config.

test("unknown backend value fails loud",
     [ setup((clean_vectorlink_test_env,
              setenv('TERMINUSDB_INDEXER_BACKEND', wibble))),
       cleanup(clean_vectorlink_test_env),
       throws(error(bad_env_var_value('TERMINUSDB_INDEXER_BACKEND', wibble), _))
     ]) :-
    config:indexer_backend(_).

test("unknown backend value refuses startup",
     [ setup((clean_vectorlink_test_env,
              setenv('TERMINUSDB_INDEXER_BACKEND', nonsense))),
       cleanup(clean_vectorlink_test_env),
       throws(error(bad_env_var_value('TERMINUSDB_INDEXER_BACKEND', nonsense), _))
     ]) :-
    config:check_indexer_backend_config.

test("http_legacy_vectorlink with its endpoint resolves and passes the check",
     [ setup((clean_vectorlink_test_env,
              setenv('TERMINUSDB_INDEXER_BACKEND', http_legacy_vectorlink),
              setenv('TERMINUSDB_SEMANTIC_INDEXER_ENDPOINT', 'http://legacy-vectorlink:8080'))),
       cleanup(clean_vectorlink_test_env),
       true(Backend == http_legacy_vectorlink)
     ]) :-
    config:check_indexer_backend_config,
    config:indexer_backend(Backend).

test("http_vectorlink with its endpoint resolves and passes the check",
     [ setup((clean_vectorlink_test_env,
              setenv('TERMINUSDB_INDEXER_BACKEND', http_vectorlink),
              setenv('TERMINUSDB_VECTORLINK_ENDPOINT', 'http://vectorlink:8080'))),
       cleanup(clean_vectorlink_test_env),
       true(Endpoint == 'http://vectorlink:8080')
     ]) :-
    config:check_indexer_backend_config,
    vectorlink_endpoint(Endpoint).

test("http_legacy_vectorlink without its endpoint refuses startup",
     [ setup((clean_vectorlink_test_env,
              setenv('TERMINUSDB_INDEXER_BACKEND', http_legacy_vectorlink))),
       cleanup(clean_vectorlink_test_env),
       throws(error(indexer_backend_incomplete(http_legacy_vectorlink, _), _))
     ]) :-
    config:check_indexer_backend_config.

test("http_vectorlink without its endpoint refuses startup",
     [ setup((clean_vectorlink_test_env,
              setenv('TERMINUSDB_INDEXER_BACKEND', http_vectorlink))),
       cleanup(clean_vectorlink_test_env),
       throws(error(indexer_backend_incomplete(http_vectorlink, _), _))
     ]) :-
    config:check_indexer_backend_config.

test("none with legacy endpoint set is ambiguous and refuses startup",
     [ setup((clean_vectorlink_test_env,
              setenv('TERMINUSDB_SEMANTIC_INDEXER_ENDPOINT', 'http://legacy-vectorlink:8080'))),
       cleanup(clean_vectorlink_test_env),
       throws(error(indexer_backend_ambiguous(none, _), _))
     ]) :-
    config:check_indexer_backend_config.

test("none with vectorlink endpoint set is ambiguous and refuses startup",
     [ setup((clean_vectorlink_test_env,
              setenv('TERMINUSDB_VECTORLINK_ENDPOINT', 'http://vectorlink:8080'))),
       cleanup(clean_vectorlink_test_env),
       throws(error(indexer_backend_ambiguous(none, _), _))
     ]) :-
    config:check_indexer_backend_config.

test("http_legacy_vectorlink with both endpoints set is ambiguous and refuses startup",
     [ setup((clean_vectorlink_test_env,
              setenv('TERMINUSDB_INDEXER_BACKEND', http_legacy_vectorlink),
              setenv('TERMINUSDB_SEMANTIC_INDEXER_ENDPOINT', 'http://legacy-vectorlink:8080'),
              setenv('TERMINUSDB_VECTORLINK_ENDPOINT', 'http://vectorlink:8080'))),
       cleanup(clean_vectorlink_test_env),
       throws(error(indexer_backend_ambiguous(http_legacy_vectorlink, _), _))
     ]) :-
    config:check_indexer_backend_config.

test("http_vectorlink with both endpoints set is ambiguous and refuses startup",
     [ setup((clean_vectorlink_test_env,
              setenv('TERMINUSDB_INDEXER_BACKEND', http_vectorlink),
              setenv('TERMINUSDB_SEMANTIC_INDEXER_ENDPOINT', 'http://legacy-vectorlink:8080'),
              setenv('TERMINUSDB_VECTORLINK_ENDPOINT', 'http://vectorlink:8080'))),
       cleanup(clean_vectorlink_test_env),
       throws(error(indexer_backend_ambiguous(http_vectorlink, _), _))
     ]) :-
    config:check_indexer_backend_config.

test("admin user defaults to admin",
     [ setup((clean_vectorlink_test_env,
              unsetenv('TERMINUSDB_SEARCH_ADMIN_USER'))),
       cleanup((clean_vectorlink_test_env,
                config:clear_indexer_backend_config)),
       true(User == admin)
     ]) :-
    plugins:vectorlink_admin_user(User).

test("admin secret defaults to root",
     [ setup((clean_vectorlink_test_env,
              unsetenv('TERMINUSDB_SEARCH_ADMIN_SECRET'))),
       cleanup((clean_vectorlink_test_env,
                config:clear_indexer_backend_config)),
       true(Secret == root)
     ]) :-
    plugins:vectorlink_admin_secret(Secret).

test("vectorlink embedded backend resolves and passes the startup check",
     [ setup((clean_vectorlink_test_env,
              setenv('TERMINUSDB_INDEXER_BACKEND', vectorlink))),
       cleanup(clean_vectorlink_test_env),
       true(Backend == vectorlink)
     ]) :-
    config:check_indexer_backend_config,
    config:indexer_backend(Backend).

test("vectorlink backend with vectorlink endpoint set is ambiguous and refuses startup",
     [ setup((clean_vectorlink_test_env,
              setenv('TERMINUSDB_INDEXER_BACKEND', vectorlink),
              setenv('TERMINUSDB_VECTORLINK_ENDPOINT', 'http://vectorlink:8080'))),
       cleanup(clean_vectorlink_test_env),
       throws(error(indexer_backend_ambiguous(vectorlink, _), _))
     ]) :-
    config:check_indexer_backend_config.

test("vectorlink backend with legacy endpoint set is ambiguous and refuses startup",
     [ setup((clean_vectorlink_test_env,
              setenv('TERMINUSDB_INDEXER_BACKEND', vectorlink),
              setenv('TERMINUSDB_SEMANTIC_INDEXER_ENDPOINT', 'http://legacy-vectorlink:8080'))),
       cleanup(clean_vectorlink_test_env),
       throws(error(indexer_backend_ambiguous(vectorlink, _), _))
     ]) :-
    config:check_indexer_backend_config.

test("vectorlink_endpoint returns the embedded marker under the embedded backend",
     [ setup((clean_vectorlink_test_env,
              setenv('TERMINUSDB_INDEXER_BACKEND', vectorlink))),
       cleanup(clean_vectorlink_test_env),
       true(Endpoint == 'embedded://vectorlink')
     ]) :-
    vectorlink_endpoint(Endpoint).

:- end_tests(vectorlink_indexer_backend_selector).

% ==========================================================================
% Embedded-dispatch unit tests
% ==========================================================================

:- begin_tests(vectorlink_embedded_dispatch).

test("embedded_request_parts defaults to GET without a body",
     [ true((Method, Headers, Body) == (get, [], none))
     ]) :-
    vectorlink:embedded_request_parts(
        [status_code(_), authorization(basic(admin, root))],
        Method, Headers, Body).

test("embedded_request_parts infers POST from a body",
     [ true((Method == post,
             Body == '{"q":"x"}',
             memberchk('Accept'='application/x-ndjson', Headers),
             memberchk('Content-Type'='application/json', Headers)))
     ]) :-
    vectorlink:embedded_request_parts(
        [post(json(_{q:"x"})),
         authorization(basic(admin, root)),
         request_header('Accept'='application/x-ndjson'),
         request_header('Content-Type'='application/json'),
         status_code(_)],
        Method, Headers, Body).

test("embedded_request_parts overrides the post content type via request_header",
     [ true((memberchk('Content-Type'='application/x-ndjson', Headers),
             \+ memberchk('Content-Type'='application/json', Headers)))
     ]) :-
    vectorlink:embedded_request_parts(
        [method(post), post(string('{"a":1}\n')),
         request_header('Content-Type'='application/x-ndjson')],
        _Method, Headers, _Body).

test("engine_http_open dispatches marker URLs to the embedded engine",
     [ setup((clean_vectorlink_test_env,
              setenv('TERMINUSDB_INDEXER_BACKEND', vectorlink))),
       cleanup(clean_vectorlink_test_env),
       throws(error(vectorlink_engine_unavailable(get, '/search?domain=admin%2Fdb'), _))
     ]) :-
    silence_user_error(
        vectorlink:engine_http_open(
            'embedded://vectorlink/search?domain=admin%2Fdb', _In,
            [status_code(_)])).

test("embedded dispatch waits for a pending engine, then proceeds",
     [ setup((clean_vectorlink_test_env,
              setenv('TERMINUSDB_INDEXER_BACKEND', vectorlink),
              readiness:readiness_pending(vectorlink))),
       cleanup(clean_vectorlink_test_env)
     ]) :-
    thread_create((sleep(0.2), readiness:readiness_ready(vectorlink)),
                  _, [detached(true)]),
    get_time(Start),
    silence_user_error(
        catch(vectorlink:engine_http_open(
                  'embedded://vectorlink/search?domain=admin%2Fdb', _In,
                  [status_code(_)]),
              Error, true)),
    get_time(End),
    assertion(End - Start >= 0.2),
    assertion(Error = error(vectorlink_engine_unavailable(get, '/search?domain=admin%2Fdb'), _)).

test("embedded dispatch fails fast when engine init has failed",
     [ setup((clean_vectorlink_test_env,
              setenv('TERMINUSDB_INDEXER_BACKEND', vectorlink),
              readiness:readiness_failed(vectorlink, init_broken))),
       cleanup(clean_vectorlink_test_env)
     ]) :-
    get_time(Start),
    silence_user_error(
        catch(vectorlink:engine_http_open(
                  'embedded://vectorlink/search?domain=admin%2Fdb', _In,
                  [status_code(_)]),
              Error, true)),
    get_time(End),
    assertion(End - Start < 1),
    assertion(Error = error(vectorlink_engine_unavailable(get, '/search?domain=admin%2Fdb'), _)).

test("embedded dispatch reports init timeout when the wait expires",
     [ setup((clean_vectorlink_test_env,
              setenv('TERMINUSDB_INDEXER_BACKEND', vectorlink),
              setenv('TERMINUSDB_READINESS_TIMEOUT', '0.3'),
              readiness:readiness_pending(vectorlink))),
       cleanup((unsetenv('TERMINUSDB_READINESS_TIMEOUT'),
                clean_vectorlink_test_env))
     ]) :-
    silence_user_error(
        catch(vectorlink:engine_http_open(
                  'embedded://vectorlink/search?domain=admin%2Fdb', _In,
                  [status_code(_)]),
              Error, true)),
    assertion(Error = error(vectorlink_engine_init_timeout(get, '/search?domain=admin%2Fdb'), _)).

test("post-server hook resolves the component on a detached thread",
     [ setup((clean_vectorlink_test_env,
              setenv('TERMINUSDB_INDEXER_BACKEND', vectorlink),
              readiness:readiness_pending(vectorlink))),
       % The hook installs the embedded engine as the indexer transport;
       % clear it so later tests' commits don't enqueue index tasks.
       cleanup((clean_vectorlink_test_env,
                catch(plugin_api:indexer_set_config("", ""), _, true)))
     ]) :-
    plugins:post_server_startup_hook(0),
    % Init runs detached; the component must reach a terminal state —
    % ready or failed — and never leave gated callers waiting forever.
    readiness:await_readiness(vectorlink, Outcome),
    assertion(memberchk(Outcome, [ready, failed(_)])).

test("embedded_header_value maps underscore names to hyphenated keys",
     [ true(Value == "abc123")
     ]) :-
    vectorlink:embedded_header_value(
        json{'terminusdb-data-version':"abc123"},
        terminusdb_data_version, Value).

test("embedded_header_value leaves the value unbound when the header is absent",
     [ true(var(Value))
     ]) :-
    vectorlink:embedded_header_value(
        json{'content-type':"application/json"},
        x_served_commit, Value).

:- end_tests(vectorlink_embedded_dispatch).

% ==========================================================================
% Push driver unit tests
% ==========================================================================

:- begin_tests(vectorlink_push_driver).

test("path_to_domain extracts org/db from short path",
     [true(Domain == 'admin/testdb')]) :-
    vectorlink:path_to_domain("admin/testdb", Domain).

test("path_to_domain extracts org/db from full branch path",
     [true(Domain == 'myorg/mydb')]) :-
    vectorlink:path_to_domain("myorg/mydb/local/branch/main", Domain).

test("path_to_domain extracts org/db from commit path",
     [true(Domain == 'org/db')]) :-
    vectorlink:path_to_domain("org/db/local/commit/abc123", Domain).

test("path_to_domain fails on single-segment path",
     [throws(error(invalid_path_for_domain(_), _))]) :-
    vectorlink:path_to_domain("onlyone", _).

test("path_to_domain fails on empty path",
     [throws(error(invalid_path_for_domain(_), _))]) :-
    vectorlink:path_to_domain("", _).

test("descriptor_graphspec produces full graphspec for main branch",
     [ setup(setup_temp_store(State)),
       cleanup(teardown_temp_store(State)),
       true(GraphSpec == 'admin/testdb/local/branch/main')
     ]) :-
    create_db_without_schema("admin", "testdb"),
    resolve_absolute_string_descriptor("admin/testdb", Descriptor),
    vectorlink:descriptor_graphspec(Descriptor, GraphSpec).

test("descriptor_graphspec produces full graphspec for feature branch",
     [ setup(setup_temp_store(State)),
       cleanup(teardown_temp_store(State)),
       true(GraphSpec == 'admin/testdb/local/branch/feature-x')
     ]) :-
    create_db_without_schema("admin", "testdb"),
    open_descriptor(system_descriptor{}, System_DB),
    super_user_authority(Auth),
    branch_create(System_DB, Auth,
                  "admin/testdb/local/branch/feature-x",
                  branch("admin/testdb"), _),
    resolve_absolute_string_descriptor("admin/testdb/local/branch/feature-x", FeatureDesc),
    vectorlink:descriptor_graphspec(FeatureDesc, GraphSpec).

test("descriptor_graphspec graphspec branch agrees with descriptor branch_name",
     [ setup(setup_temp_store(State)),
       cleanup(teardown_temp_store(State))
     ]) :-
    create_db_without_schema("admin", "testdb2"),
    resolve_absolute_string_descriptor("admin/testdb2", Descriptor),
    branch_descriptor{branch_name: Branch} :< Descriptor,
    vectorlink:descriptor_graphspec(Descriptor, GraphSpec),
    atom_string(GraphSpec, GS_String),
    format(atom(Expected_Suffix), "/branch/~w", [Branch]),
    sub_atom(GS_String, _, _, _, Expected_Suffix).

test("build_push_url with parent_commit includes parent_commit param",
     [true(URL == 'http://engine:8080/push?domain=admin%2fdb&branch=main&target_commit=head1&parent_commit=prev1&stream=true')]) :-
    vectorlink:build_push_url("http://engine:8080", "admin/db", "main",
                               "head1", "prev1", URL).

test("build_push_url with none parent omits parent_commit param",
     [true(URL == 'http://engine:8080/push?domain=admin%2fdb&branch=main&target_commit=head1&stream=true')]) :-
    vectorlink:build_push_url("http://engine:8080", "admin/db", "main",
                               "head1", none, URL).

test("handle_push_response 200 returns accepted(Task_Id)",
     [true(Result == accepted("task-abc"))]) :-
    vectorlink:handle_push_response(200, "task-abc", Result).

test("handle_push_response 409 returns conflict_already_pushed",
     [true(Result == conflict_already_pushed)]) :-
    vectorlink:handle_push_response(409, "Conflict", Result).

test("handle_push_response 401 throws loud failure",
     [throws(error(vectorlink_push_failed(401, "Unauthorized"), _))]) :-
    vectorlink:handle_push_response(401, "Unauthorized", _).

test("handle_push_response 500 throws loud failure",
     [throws(error(vectorlink_push_failed(500, "Internal error"), _))]) :-
    vectorlink:handle_push_response(500, "Internal error", _).

test("io_push_delta refuses when endpoint is not configured",
     [ setup(clean_vectorlink_test_env),
       cleanup(clean_vectorlink_test_env),
       throws(error(vectorlink_endpoint_not_configured(io_push_delta), _))
     ]) :-
    io_push_delta(_, _, "admin/testdb", "main").

test("io_index_branch refuses when endpoint is not configured",
     [ setup(clean_vectorlink_test_env),
       cleanup(clean_vectorlink_test_env),
       throws(error(vectorlink_endpoint_not_configured(io_index_branch), _))
     ]) :-
    io_index_branch(_, _, "admin/testdb").

test("io_push_delta delegates to indexer_notify (push architecture)",
     [ setup((setup_temp_store(State),
              create_db_without_schema("admin", "testdb2"),
              clean_vectorlink_test_env,
              resolve_absolute_string_descriptor("admin/testdb2", Desc),
              get_dict(repository_descriptor, Desc, Repo_Desc),
              branch_head_commit(Repo_Desc, "main", Head_Uri),
              commit_id_uri(Repo_Desc, Head_Commit_Id, Head_Uri),
              text_to_string(Head_Commit_Id, Head_Str),
              format(atom(Last_Indexed_Json),
                     '{"branch":"main","commit":"~w","version":0}',
                     [Head_Str]),
              start_push_stub(Port),
              assertz(stub_last_indexed_response(Last_Indexed_Json)),
              format(atom(Endpoint_URL), "http://127.0.0.1:~w", [Port]),
              setenv('TERMINUSDB_VECTORLINK_ENDPOINT', Endpoint_URL),
              plugin_api:indexer_set_config(Endpoint_URL, "")
             )),
       % Clearing the indexer config cancels queued tasks — do it before
       % the stub dies so nothing is left firing at a dead endpoint.
       cleanup((catch(plugin_api:indexer_set_config("", ""), _, true),
                stop_push_stub(Port),
                clean_vectorlink_test_env,
                teardown_temp_store(State)))
     ]) :-
    super_user_authority(Auth),
    open_descriptor(system_descriptor{}, System_DB),
    silence_user_error(io_push_delta(System_DB, Auth, "admin/testdb2", "main")).

test("commits_after returns suffix after the given commit",
     [true(Forward == ["c2", "c3", "c4"])]) :-
    vectorlink:commits_after("c1", ["c0", "c1", "c2", "c3", "c4"], Forward).

test("commits_after returns empty list when commit is last",
     [true(Forward == [])]) :-
    vectorlink:commits_after("c4", ["c0", "c1", "c2", "c3", "c4"], Forward).

test("commits_after throws when commit is not in history",
     [throws(error(vectorlink_last_indexed_not_in_history("missing"), _))]) :-
    vectorlink:commits_after("missing", ["c0", "c1", "c2"], _).

test("commits_after returns single-element suffix for second-to-last",
     [true(Forward == ["c2"])]) :-
    vectorlink:commits_after("c1", ["c0", "c1", "c2"], Forward).

test("normalise_commit_value handles JSON null (@(null))",
     [true(Result == null)]) :-
    vectorlink:normalise_commit_value(@(null), Result).

test("normalise_commit_value handles plain null atom",
     [true(Result == null)]) :-
    vectorlink:normalise_commit_value(null, Result).

test("normalise_commit_value coerces atom to string",
     [true(Result == "abc123")]) :-
    vectorlink:normalise_commit_value(abc123, Result).

test("normalise_commit_value passes through strings",
     [true(Result == "def456")]) :-
    vectorlink:normalise_commit_value("def456", Result).

test("build_push_url encodes slash in domain path",
     [true(URL == 'http://engine:8080/push?domain=org%2fdb%2flocal%2fbranch%2fmain&branch=main&target_commit=c1&stream=true')]) :-
    vectorlink:build_push_url("http://engine:8080", "org/db/local/branch/main",
                               "main", "c1", none, URL).

test("build_push_url encodes ampersand and equals in branch name",
     [true(sub_atom(URL, _, _, _, 'branch=a%26b%3dc'))]) :-
    vectorlink:build_push_url("http://engine:8080", "d", "a&b=c",
                               "c1", none, URL).

test("build_last_indexed_url encodes slash in domain",
     [true(URL == 'http://engine:8080/last-indexed?domain=admin%2fdb&branch=main')]) :-
    vectorlink:build_last_indexed_url("http://engine:8080", "admin/db", "main", URL).

test("build_last_indexed_url encodes special chars in branch",
     [true(sub_atom(URL, _, _, _, 'branch=feat%2fx'))]) :-
    vectorlink:build_last_indexed_url("http://engine:8080", "d", "feat/x", URL).

test("interpret_check_response handles string 'Complete' from atom_json_dict",
     [true(Status == complete)]) :-
    vectorlink:interpret_check_response(200, '{"status":"Complete"}', Status).

test("interpret_check_response handles string 'Pending' from atom_json_dict",
     [true(Status == pending)]) :-
    vectorlink:interpret_check_response(200, '{"status":"Pending"}', Status).

test("interpret_check_response 500 returns error term",
     [true(Status == error("server crashed"))]) :-
    vectorlink:interpret_check_response(500, "server crashed", Status).

test("validate_index_path accepts 2-segment path (org/db)") :-
    vectorlink:validate_index_path("admin/testdb").

test("validate_index_path accepts 5-segment branch path") :-
    vectorlink:validate_index_path("admin/testdb/local/branch/main").

test("validate_index_path accepts 5-segment commit path") :-
    vectorlink:validate_index_path("admin/testdb/local/commit/abc123").

test("validate_index_path accepts atom input") :-
    vectorlink:validate_index_path('org/db').

test("validate_index_path accepts 5-segment with unusual branch name") :-
    vectorlink:validate_index_path("org/db/local/branch/feat-x").

test("validate_index_path rejects 1-segment path",
     [throws(error(invalid_index_path(_, wrong_segment_count(1, expected_2_or_5)), _))]) :-
    vectorlink:validate_index_path("onlyone").

test("validate_index_path rejects 3-segment path",
     [throws(error(invalid_index_path(_, wrong_segment_count(3, expected_2_or_5)), _))]) :-
    vectorlink:validate_index_path("admin/testdb/local").

test("validate_index_path rejects 4-segment path",
     [throws(error(invalid_index_path(_, wrong_segment_count(4, expected_2_or_5)), _))]) :-
    vectorlink:validate_index_path("admin/testdb/local/branch").

test("validate_index_path rejects 6-segment path",
     [throws(error(invalid_index_path(_, wrong_segment_count(6, expected_2_or_5)), _))]) :-
    vectorlink:validate_index_path("admin/db/local/branch/main/extra").

test("validate_index_path rejects 5-segment with bad segment-4 (not branch/commit)",
     [throws(error(invalid_index_path(_, bad_segment_4(_, expected_branch_or_commit)), _))]) :-
    vectorlink:validate_index_path("admin/db/local/tag/v1.0").

test("validate_index_path rejects _meta path (3-segment system form)",
     [throws(error(invalid_index_path(_, wrong_segment_count(3, expected_2_or_5)), _))]) :-
    vectorlink:validate_index_path("admin/db/_meta").

test("validate_index_path rejects empty string",
     [throws(error(invalid_index_path(_, wrong_segment_count(0, expected_2_or_5)), _))]) :-
    vectorlink:validate_index_path("").

test("branch_path_for_notify expands 2-segment path to 5-segment branch path",
     [true(Branch_Path == 'admin/testdb/local/branch/main')]) :-
    vectorlink:branch_path_for_notify("admin/testdb", "main", Branch_Path).

test("branch_path_for_notify passes 5-segment branch path through as-is",
     [true(Branch_Path == "admin/testdb/local/branch/main")]) :-
    vectorlink:branch_path_for_notify("admin/testdb/local/branch/main", "main", Branch_Path).

test("branch_path_for_notify does not double a 5-segment branch path",
     [true(Branch_Path == "admin/product_assortment/local/branch/main")]) :-
    vectorlink:branch_path_for_notify("admin/product_assortment/local/branch/main", "main", Branch_Path).

test("branch_path_for_notify handles atom input",
     [true(Branch_Path == 'admin/testdb/local/branch/main')]) :-
    vectorlink:branch_path_for_notify('admin/testdb', 'main', Branch_Path).

test("branch_path_for_notify handles DB named local (2-segment)",
     [true(Branch_Path == 'admin/local/local/branch/main')]) :-
    vectorlink:branch_path_for_notify("admin/local", "main", Branch_Path).

test("branch_path_for_notify rejects 10-segment doubled path",
     [throws(error(invalid_index_path(_, wrong_segment_count(10, expected_2_or_5)), _))]) :-
    vectorlink:branch_path_for_notify("admin/db/local/branch/main/local/branch/main/local/branch", "main", _).

test("branch_path_for_notify rejects 3-segment path",
     [throws(error(invalid_index_path(_, wrong_segment_count(3, expected_2_or_5)), _))]) :-
    vectorlink:branch_path_for_notify("admin/testdb/local", "main", _).

test("io_index_branch rejects 3-segment path before any I/O",
     [ setup((clean_vectorlink_test_env,
              setenv('TERMINUSDB_VECTORLINK_ENDPOINT', 'http://127.0.0.1:9999'))),
       cleanup(clean_vectorlink_test_env),
       throws(error(invalid_index_path("admin/testdb/local",
                        wrong_segment_count(3, expected_2_or_5)), _))
     ]) :-
    io_index_branch(_, _, "admin/testdb/local").

test("io_index_branch rejects 4-segment path before any I/O",
     [ setup((clean_vectorlink_test_env,
              setenv('TERMINUSDB_VECTORLINK_ENDPOINT', 'http://127.0.0.1:9999'))),
       cleanup(clean_vectorlink_test_env),
       throws(error(invalid_index_path("admin/testdb/local/branch",
                        wrong_segment_count(4, expected_2_or_5)), _))
     ]) :-
    io_index_branch(_, _, "admin/testdb/local/branch").

test("io_index_branch rejects _meta path before any I/O",
     [ setup((clean_vectorlink_test_env,
              setenv('TERMINUSDB_VECTORLINK_ENDPOINT', 'http://127.0.0.1:9999'))),
       cleanup(clean_vectorlink_test_env),
       throws(error(invalid_index_path("admin/db/_meta",
                        wrong_segment_count(3, expected_2_or_5)), _))
     ]) :-
    io_index_branch(_, _, "admin/db/_meta").

test("io_index_branch rejects 5-segment with bad segment-4 before any I/O",
     [ setup((clean_vectorlink_test_env,
              setenv('TERMINUSDB_VECTORLINK_ENDPOINT', 'http://127.0.0.1:9999'))),
       cleanup(clean_vectorlink_test_env),
       throws(error(invalid_index_path("admin/db/local/tag/v1",
                        bad_segment_4(_, expected_branch_or_commit)), _))
     ]) :-
    io_index_branch(_, _, "admin/db/local/tag/v1").

test("io_push_delta rejects 3-segment path before any I/O",
     [ setup((clean_vectorlink_test_env,
              setenv('TERMINUSDB_VECTORLINK_ENDPOINT', 'http://127.0.0.1:9999'))),
       cleanup(clean_vectorlink_test_env),
       throws(error(invalid_index_path("admin/testdb/local",
                        wrong_segment_count(3, expected_2_or_5)), _))
     ]) :-
    io_push_delta(_, _, "admin/testdb/local", "main").

test("io_push_delta rejects _meta path before any I/O",
     [ setup((clean_vectorlink_test_env,
              setenv('TERMINUSDB_VECTORLINK_ENDPOINT', 'http://127.0.0.1:9999'))),
       cleanup(clean_vectorlink_test_env),
       throws(error(invalid_index_path("admin/db/_meta",
                        wrong_segment_count(3, expected_2_or_5)), _))
     ]) :-
    io_push_delta(_, _, "admin/db/_meta", "main").

:- end_tests(vectorlink_push_driver).

% ==========================================================================
% Auto-push-on-commit hook tests
% ==========================================================================

:- begin_tests(vectorlink_auto_push_hook).

test("validation_is_index_enabled succeeds for schema with embedding metadata",
     [ setup((setup_temp_store(State),
              create_db_with_test_schema("admin", "hookdb"))),
       cleanup(teardown_temp_store(State))
     ]) :-
    open_descriptor(system_descriptor{}, System),
    super_user_authority(Auth),
    open_string('
[
  {
    "@type": "@context",
    "@base": "http://example.com/data/world/",
    "@schema": "http://example.com/schema/worldOntology#"
  },
  {
    "@type": "Class",
    "@id": "Animal",
    "@key": { "@type": "Lexical", "@fields": ["name"] },
    "name": "xsd:string",
    "@metadata": {
      "embedding": {
        "query": "query($id: ID){ Animal(id : $id) { name } }"
      }
    }
  }
]
', Stream),
    Options = [author("test"), full_replace(true), graph_type(schema), message("test schema")],
    api_insert_documents(System, Auth, "admin/hookdb", Stream, no_data_version, _, _, _, Options),
    resolve_absolute_string_descriptor("admin/hookdb", Descriptor),
    open_descriptor(Descriptor, Transaction),
    get_dict(schema_objects, Transaction, Schema_Objects),
    Validation = validation_object{
        descriptor: Descriptor,
        schema_objects: Schema_Objects,
        instance_objects: [],
        inference_objects: []
    },
    api_indexer:validation_is_index_enabled(Validation).

test("validation_is_index_enabled fails for schema without embedding metadata",
     [ setup((setup_temp_store(State),
              create_db_without_schema("admin", "hookdb2"))),
       cleanup(teardown_temp_store(State)),
       fail
     ]) :-
    resolve_absolute_string_descriptor("admin/hookdb2", Descriptor),
    open_descriptor(Descriptor, Transaction),
    get_dict(schema_objects, Transaction, Schema_Objects),
    Validation = validation_object{
        descriptor: Descriptor,
        schema_objects: Schema_Objects,
        instance_objects: [],
        inference_objects: []
    },
    api_indexer:validation_is_index_enabled(Validation).

test("post_commit_hook is no-op when vectorlink endpoint is not set",
     [ setup(clean_vectorlink_test_env),
       cleanup(clean_vectorlink_test_env)
     ]) :-
    \+ vectorlink:vectorlink_endpoint(_).

test("post_commit_hook spawns worker for indexed branch",
     [ setup((setup_temp_store(State),
              create_db_with_test_schema("admin", "hookdb3"),
              clean_vectorlink_test_env,
              start_push_stub(Port),
              format(atom(Endpoint_URL), "http://127.0.0.1:~w", [Port]),
              setenv('TERMINUSDB_VECTORLINK_ENDPOINT', Endpoint_URL),
              setenv('TERMINUSDB_SEARCH_ADMIN_SECRET', root)
             )),
       cleanup((stop_push_stub(Port),
                clean_vectorlink_test_env,
                teardown_temp_store(State)))
     ]) :-
    open_descriptor(system_descriptor{}, System),
    super_user_authority(Auth),
    open_string('
[
  {
    "@type": "@context",
    "@base": "http://example.com/data/world/",
    "@schema": "http://example.com/schema/worldOntology#"
  },
  {
    "@type": "Class",
    "@id": "Animal",
    "@key": { "@type": "Lexical", "@fields": ["name"] },
    "name": "xsd:string",
    "@metadata": {
      "embedding": {
        "query": "query($id: ID){ Animal(id : $id) { name } }"
      }
    }
  }
]
', Stream),
    Options = [author("test"), full_replace(true), graph_type(schema), message("test schema")],
    api_insert_documents(System, Auth, "admin/hookdb3", Stream, no_data_version, _, _, _, Options),
    open_string('{"@type": "Animal", "name": "dog"}', Doc_Stream),
    Doc_Options = [author("test"), message("add dog")],
    api_insert_documents(System, Auth, "admin/hookdb3", Doc_Stream, no_data_version, _, _, _, Doc_Options),
    sleep(1.0),
    true.

test("post_commit_hook returns quickly even if engine is slow",
     [ setup((setup_temp_store(State),
              create_db_with_test_schema("admin", "hookdb4"),
              clean_vectorlink_test_env,
              setenv('TERMINUSDB_VECTORLINK_ENDPOINT', 'http://127.0.0.1:1'),
              setenv('TERMINUSDB_SEARCH_ADMIN_SECRET', root)
             )),
       cleanup((clean_vectorlink_test_env,
                teardown_temp_store(State)))
     ]) :-
    open_descriptor(system_descriptor{}, System),
    super_user_authority(Auth),
    open_string('
[
  {
    "@type": "@context",
    "@base": "http://example.com/data/world/",
    "@schema": "http://example.com/schema/worldOntology#"
  },
  {
    "@type": "Class",
    "@id": "Animal",
    "@key": { "@type": "Lexical", "@fields": ["name"] },
    "name": "xsd:string",
    "@metadata": {
      "embedding": {
        "query": "query($id: ID){ Animal(id : $id) { name } }"
      }
    }
  }
]
', Stream),
    Options = [author("test"), full_replace(true), graph_type(schema), message("test schema")],
    api_insert_documents(System, Auth, "admin/hookdb4", Stream, no_data_version, _, _, _, Options),
    get_time(T0),
    open_string('{"@type": "Animal", "name": "cat"}', Doc_Stream),
    Doc_Options = [author("test"), message("add cat")],
    api_insert_documents(System, Auth, "admin/hookdb4", Doc_Stream, no_data_version, _, _, _, Doc_Options),
    get_time(T1),
    Elapsed is T1 - T0,
    Elapsed < 5.0.

:- end_tests(vectorlink_auto_push_hook).

% ==========================================================================
% Search fronting + authz parity tests
% ==========================================================================

:- begin_tests(vectorlink_search_fronting).

test("build_search_url constructs correct URL with ancestors",
     [true(URL == 'http://engine:8080/search?domain=admin%2fdb&commit=abc123&ancestor=prev1&ancestor=prev2')]) :-
    vectorlink:build_search_url("http://engine:8080", "admin/db", commit("abc123"),
                                ["prev1", "prev2"], URL).

test("build_search_url with no ancestors omits ancestor params",
     [true(URL == 'http://engine:8080/search?domain=admin%2fdb&commit=abc123')]) :-
    vectorlink:build_search_url("http://engine:8080", "admin/db", commit("abc123"),
                                [], URL).

test("build_suggest_url constructs correct URL with ancestors",
     [true(URL == 'http://engine:8080/suggest?domain=admin%2fdb&commit=abc123&ancestor=prev1&ancestor=prev2')]) :-
    vectorlink:build_suggest_url("http://engine:8080", "admin/db", commit("abc123"),
                                 ["prev1", "prev2"], URL).

test("build_suggest_url with no ancestors omits ancestor params",
     [true(URL == 'http://engine:8080/suggest?domain=admin%2fdb&commit=abc123')]) :-
    vectorlink:build_suggest_url("http://engine:8080", "admin/db", commit("abc123"),
                                 [], URL).

test("build_similar_url constructs correct URL",
     [true(URL == 'http://engine:8080/similar?domain=org%2fmydb&commit=def456&ancestor=anc1')]) :-
    vectorlink:build_similar_url("http://engine:8080", "org/mydb", commit("def456"),
                                 ["anc1"], URL).

test("build_duplicates_url constructs correct URL without ancestors",
     [true(URL == 'http://engine:8080/duplicates?domain=admin%2fdb&commit=c99')]) :-
    vectorlink:build_duplicates_url("http://engine:8080", "admin/db", commit("c99"), [], URL).

test("build_statistics_url constructs scoped URL with domain and commit",
     [true(URL == 'http://engine:8080/statistics?domain=admin%2fmydb&commit=abc123')]) :-
    vectorlink:build_statistics_url("http://engine:8080", "admin/mydb", commit("abc123"),
                                    [], URL).

test("build_statistics_url includes ancestor params",
     [true(sub_atom(URL, _, _, _, '&ancestor=anc1'))]) :-
    vectorlink:build_statistics_url("http://engine:8080", "admin/db", commit("c1"),
                                    ["anc1"], URL).

test("build_search_url encodes slashes in domain",
     [true(sub_atom(URL, _, _, _, 'domain=org%2fdb%2flocal%2fbranch%2fmain'))]) :-
    vectorlink:build_search_url("http://e:80", "org/db/local/branch/main",
                                commit("c1"), [], URL).

test("build_search_url with branch ref constructs branch param",
     [true(URL == 'http://engine:8080/search?domain=admin%2fdb&branch=main')]) :-
    vectorlink:build_search_url("http://engine:8080", "admin/db", branch("main"),
                                [], URL).

test("build_duplicates_url with branch ref constructs branch param",
     [true(URL == 'http://engine:8080/duplicates?domain=admin%2fdb&branch=main')]) :-
    vectorlink:build_duplicates_url("http://engine:8080", "admin/db", branch("main"), [], URL).

test("ancestor_window returns ancestors nearest first excluding HEAD",
     [ setup(setup_temp_store(State)),
       cleanup(teardown_temp_store(State))
     ]) :-
    create_db_without_schema("admin", "ancdb"),
    resolve_absolute_string_descriptor("admin/ancdb", Descriptor),
    create_context(Descriptor, commit_info{author:"t", message:"c1"}, Ctx1),
    with_transaction(Ctx1, ask(Ctx1, insert(a, b, c)), _),
    create_context(Descriptor, commit_info{author:"t", message:"c2"}, Ctx2),
    with_transaction(Ctx2, ask(Ctx2, insert(d, e, f)), _),
    create_context(Descriptor, commit_info{author:"t", message:"c3"}, Ctx3),
    with_transaction(Ctx3, ask(Ctx3, insert(g, h, i)), _),
    Repository_Descriptor = Descriptor.repository_descriptor,
    branch_head_commit(Repository_Descriptor, "main", Head_Uri),
    commit_id_uri(Repository_Descriptor, Head_Commit_Id, Head_Uri),
    ancestor_window(Repository_Descriptor, Head_Uri, 10, Ancestors),
    \+ memberchk(Head_Commit_Id, Ancestors),
    length(Ancestors, 2).

test("ancestor_window respects max count",
     [ setup(setup_temp_store(State)),
       cleanup(teardown_temp_store(State))
     ]) :-
    create_db_without_schema("admin", "ancdb2"),
    resolve_absolute_string_descriptor("admin/ancdb2", Descriptor),
    create_context(Descriptor, commit_info{author:"t", message:"c1"}, Ctx1),
    with_transaction(Ctx1, ask(Ctx1, insert(a, b, c)), _),
    create_context(Descriptor, commit_info{author:"t", message:"c2"}, Ctx2),
    with_transaction(Ctx2, ask(Ctx2, insert(d, e, f)), _),
    create_context(Descriptor, commit_info{author:"t", message:"c3"}, Ctx3),
    with_transaction(Ctx3, ask(Ctx3, insert(g, h, i)), _),
    Repository_Descriptor = Descriptor.repository_descriptor,
    branch_head_commit(Repository_Descriptor, "main", Head_Uri),
    ancestor_window(Repository_Descriptor, Head_Uri, 1, Ancestors),
    length(Ancestors, 1).

test("io_search_forward refuses when endpoint is not configured",
     [ setup(clean_vectorlink_test_env),
       cleanup(clean_vectorlink_test_env),
       throws(error(search_requires_vectorlink_backend, _))
     ]) :-
    io_search_forward("http://x:80", "d", commit("c"), [], [], _, _).

test("io_similar_forward refuses when endpoint is not configured",
     [ setup(clean_vectorlink_test_env),
       cleanup(clean_vectorlink_test_env),
       throws(error(search_requires_vectorlink_backend, _))
     ]) :-
    io_similar_forward("http://x:80", "d", commit("c"), [], [], _, _).

test("io_duplicates_forward refuses when endpoint is not configured",
     [ setup(clean_vectorlink_test_env),
       cleanup(clean_vectorlink_test_env),
       throws(error(search_requires_vectorlink_backend, _))
     ]) :-
    io_duplicates_forward("http://x:80", "d", commit("c"), [], [], _, _).

test("io_statistics_forward refuses when endpoint is not configured",
     [ setup(clean_vectorlink_test_env),
       cleanup(clean_vectorlink_test_env),
       throws(error(search_requires_vectorlink_backend, _))
     ]) :-
    io_statistics_forward("http://x:80", "admin/db", commit("c0"), [], _, _).

test("io_statistics_for_domain refuses when endpoint is not configured",
     [ setup(clean_vectorlink_test_env),
       cleanup(clean_vectorlink_test_env),
       throws(error(search_requires_vectorlink_backend, _))
     ]) :-
    io_statistics_for_domain("http://x:80", "admin/db", _).

test("authz parity: denied caller cannot search (resolve_descriptor_auth throws)",
     [ setup((setup_temp_store(State),
              create_db_without_schema("admin", "secretdb"),
              add_user("UnprivUser", some('pass123'), _URI)
             )),
       cleanup(teardown_temp_store(State)),
       throws(error(access_not_authorised(_, _, _), _))
     ]) :-
    open_descriptor(system_descriptor{}, System_DB),
    user_key_user_id(System_DB, 'UnprivUser', 'pass123', Auth),
    resolve_descriptor_action_auth('@schema':'Action/search', System_DB, Auth, "admin/secretdb", _Descriptor).

test("authz parity: authorised caller passes resolve_descriptor_auth",
     [ setup((setup_temp_store(State),
              create_db_without_schema("admin", "opendb")
             )),
       cleanup(teardown_temp_store(State))
     ]) :-
    open_descriptor(system_descriptor{}, System_DB),
    super_user_authority(Auth),
    resolve_descriptor_action_auth('@schema':'Action/search', System_DB, Auth, "admin/opendb", _Descriptor).

test("authz parity: denied caller search never reaches engine stub",
     [ setup((setup_temp_store(State),
              create_db_without_schema("admin", "guardeddb"),
              add_user("DeniedUser", some('pass456'), _URI),
              clean_vectorlink_test_env,
              start_push_stub(Port),
              format(atom(Endpoint_URL), "http://127.0.0.1:~w", [Port]),
              setenv('TERMINUSDB_VECTORLINK_ENDPOINT', Endpoint_URL)
             )),
       cleanup((stop_push_stub(Port),
                clean_vectorlink_test_env,
                teardown_temp_store(State)))
     ]) :-
    once(( open_descriptor(system_descriptor{}, System_DB),
           user_key_user_id(System_DB, 'DeniedUser', 'pass456', Auth),
           catch(
               (   resolve_descriptor_action_auth('@schema':'Action/search', System_DB, Auth,
                                           "admin/guardeddb", _Desc),
                   vectorlink:vectorlink_endpoint(Endpoint),
                   io_search_forward(Endpoint, "admin/guardeddb", commit("fake_commit"),
                                     [], [], _Response, _DV)
               ),
               error(access_not_authorised(_, _, _), _),
               true
           ),
           \+ stub_received(_, _) )).

test("authz parity: denied caller cannot get statistics (resolve_descriptor_auth throws)",
     [ setup((setup_temp_store(State),
              create_db_without_schema("admin", "statsdb"),
              add_user("StatsBlockedUser", some('pass789'), _URI)
             )),
       cleanup(teardown_temp_store(State)),
       throws(error(access_not_authorised(_, _, _), _))
     ]) :-
    open_descriptor(system_descriptor{}, System_DB),
    user_key_user_id(System_DB, 'StatsBlockedUser', 'pass789', Auth),
    resolve_descriptor_action_auth('@schema':'Action/search', System_DB, Auth, "admin/statsdb", _Descriptor).

test("authz parity: denied caller statistics never reaches engine stub",
     [ setup((setup_temp_store(State),
              create_db_without_schema("admin", "guardedstatsdb"),
              add_user("StatsDeniedUser", some('pass012'), _URI),
              clean_vectorlink_test_env,
              start_push_stub(Port),
              format(atom(Endpoint_URL), "http://127.0.0.1:~w", [Port]),
              setenv('TERMINUSDB_VECTORLINK_ENDPOINT', Endpoint_URL)
             )),
       cleanup((stop_push_stub(Port),
                clean_vectorlink_test_env,
                teardown_temp_store(State)))
     ]) :-
    once(( open_descriptor(system_descriptor{}, System_DB),
           user_key_user_id(System_DB, 'StatsDeniedUser', 'pass012', Auth),
           catch(
               (   resolve_descriptor_action_auth('@schema':'Action/search', System_DB, Auth,
                                           "admin/guardedstatsdb", _Desc),
                   vectorlink:vectorlink_endpoint(Endpoint),
                   io_statistics_forward(Endpoint, "admin/guardedstatsdb", commit("fake_commit"),
                                         [], _Response, _DV)
               ),
               error(access_not_authorised(_, _, _), _),
               true
           ),
           \+ stub_received(_, _) )).

test("maybe_nudge_push does nothing when data version matches",
     [ setup((setup_temp_store(State),
              create_db_without_schema("admin", "nudgedb"),
              clean_vectorlink_test_env,
              setenv('TERMINUSDB_VECTORLINK_ENDPOINT', 'http://127.0.0.1:9999')
             )),
       cleanup((clean_vectorlink_test_env,
                teardown_temp_store(State)))
     ]) :-
    vectorlink:maybe_nudge_push("commit:abc123", "abc123",
                                _, _, "admin/nudgedb", "main").

test("maybe_nudge_push with none header does nothing",
     [ setup(setup_temp_store(State)),
       cleanup(teardown_temp_store(State))
     ]) :-
    vectorlink:maybe_nudge_push(none, "abc123", _, _, "admin/db", "main").

test("authz parity: denied caller cannot resolve (resolve_descriptor_auth throws)",
     [ setup((setup_temp_store(State),
              create_db_without_schema("admin", "resolvedb"),
              add_user("ResolveDeniedUser", some('pass321'), _URI)
             )),
       cleanup(teardown_temp_store(State)),
       throws(error(access_not_authorised(_, _, _), _))
     ]) :-
    open_descriptor(system_descriptor{}, System_DB),
    user_key_user_id(System_DB, 'ResolveDeniedUser', 'pass321', Auth),
    resolve_descriptor_action_auth('@schema':'Action/search', System_DB, Auth, "admin/resolvedb", _Descriptor).

test("authz parity: authorised caller passes resolve for resolve endpoint",
     [ setup((setup_temp_store(State),
              create_db_without_schema("admin", "resolveopendb")
             )),
       cleanup(teardown_temp_store(State))
     ]) :-
    open_descriptor(system_descriptor{}, System_DB),
    super_user_authority(Auth),
    resolve_descriptor_action_auth('@schema':'Action/search', System_DB, Auth, "admin/resolveopendb", _Descriptor).

test("authz parity: denied caller resolve never reaches engine stub",
     [ setup((setup_temp_store(State),
              create_db_without_schema("admin", "guardedresolvedb"),
              add_user("ResolveBlockedUser", some('pass654'), _URI),
              clean_vectorlink_test_env,
              start_push_stub(Port),
              format(atom(Endpoint_URL), "http://127.0.0.1:~w", [Port]),
              setenv('TERMINUSDB_VECTORLINK_ENDPOINT', Endpoint_URL)
             )),
       cleanup((stop_push_stub(Port),
                clean_vectorlink_test_env,
                teardown_temp_store(State)))
     ]) :-
    once(( open_descriptor(system_descriptor{}, System_DB),
           user_key_user_id(System_DB, 'ResolveBlockedUser', 'pass654', Auth),
           catch(
               (   resolve_descriptor_action_auth('@schema':'Action/search', System_DB, Auth,
                                           "admin/guardedresolvedb", _Desc),
                   vectorlink:vectorlink_endpoint(Endpoint),
                   io_resolve_forward(Endpoint, "admin/guardedresolvedb", commit("fake_commit"),
                                      [], _{}, _Response, _DV)
               ),
               error(access_not_authorised(_, _, _), _),
               true
           ),
           \+ stub_received(_, _) )).

test("commit_timestamp throws search_served_commit_not_found for non-existent commit",
     [ setup(setup_temp_store(State)),
       cleanup(teardown_temp_store(State)),
       throws(error(search_served_commit_not_found(_), _))
     ]) :-
    create_db_without_schema("admin", "timestampdb"),
    resolve_absolute_string_descriptor("admin/timestampdb", Descriptor),
    get_dict(repository_descriptor, Descriptor, Repo_Desc),
    vectorlink:commit_timestamp(Repo_Desc, "nonexistent_commit_id", _Timestamp).

%% add_searcher_role is det.
%
%  Insert a Role/searcher document granting only the search action —
%  a caller who may search but not read.
add_searcher_role :-
    super_user_authority(Auth),
    api_access_control:api_add_role(
        _, Auth,
        json{'@id': "Role/searcher",
             name: "searcher",
             action: ["search"]},
        _).

test("authz parity: search-only caller passes search gate but not document read",
     [ setup((setup_temp_store(State),
              create_db_without_schema("admin", "searchonlydb"),
              add_searcher_role)),
       cleanup(teardown_temp_store(State))
     ]) :-
    open_descriptor(system_descriptor{}, System_DB),
    Auth = jwt_scopes([scope_db("admin", "searchonlydb", searcher)]),
    % search gate passes — search != read
    resolve_descriptor_action_auth('@schema':'Action/search', System_DB, Auth,
                                   "admin/searchonlydb", _Descriptor),
    % but direct document read is denied
    catch(resolve_descriptor_auth(read, System_DB, Auth,
                                  "admin/searchonlydb", instance, _),
          error(access_not_authorised(_, _, _), _),
          true).

:- end_tests(vectorlink_search_fronting).

% ==========================================================================
% Resolve URL construction tests
% ==========================================================================

:- begin_tests(vectorlink_resolve_url_construction).

test("build_resolve_url constructs correct URL",
     [true(URL == 'http://engine:8080/candidates?domain=admin%2fdb&commit=abc123')]) :-
    vectorlink:build_resolve_url("http://engine:8080", "admin/db", commit("abc123"), URL).

test("build_resolve_url encodes slashes in domain",
     [true(sub_atom(URL, _, _, _, 'domain=org%2fdb%2flocal%2fbranch%2fmain'))]) :-
    vectorlink:build_resolve_url("http://e:80", "org/db/local/branch/main", commit("c1"), URL).

test("io_resolve_forward refuses when endpoint is not configured",
     [ setup(clean_vectorlink_test_env),
       cleanup(clean_vectorlink_test_env),
       throws(error(search_requires_vectorlink_backend, _))
     ]) :-
    io_resolve_forward("http://x:80", "d", commit("c"), [], _{}, _, _).

:- end_tests(vectorlink_resolve_url_construction).

% ==========================================================================
% DELETE /domain trigger tests
% ==========================================================================

:- begin_tests(vectorlink_delete_domain_trigger).

test("build_delete_domain_url constructs correct URL",
     [true(URL == 'http://engine:8080/domain?domain=admin%2fmydb')]) :-
    vectorlink:build_delete_domain_url("http://engine:8080", "admin/mydb", URL).

test("io_delete_domain refuses when endpoint is not configured",
     [ setup(clean_vectorlink_test_env),
       cleanup(clean_vectorlink_test_env),
       throws(error(search_requires_vectorlink_backend, _))
     ]) :-
    vectorlink:io_delete_domain("http://x:80", "admin/mydb").

test("delete_db triggers post_delete_db_hook (stub receives DELETE)",
     [ setup((setup_temp_store(State),
              clean_vectorlink_test_env,
              start_push_stub(Port),
              format(atom(Endpoint_URL), "http://127.0.0.1:~w", [Port]),
              setenv('TERMINUSDB_VECTORLINK_ENDPOINT', Endpoint_URL),
              setenv('TERMINUSDB_SEARCH_ADMIN_USER', admin),
              setenv('TERMINUSDB_SEARCH_ADMIN_SECRET', root)
             )),
       cleanup((stop_push_stub(Port),
                clean_vectorlink_test_env,
                teardown_temp_store(State)))
     ]) :-
    create_db_without_schema("admin", "deleteme"),
    open_descriptor(system_descriptor{}, System_DB),
    super_user_authority(Auth),
    delete_db(System_DB, Auth, "admin", "deleteme", false),
    \+ database_exists("admin", "deleteme"),
    stub_received(domain_delete, _).

test("post_delete_db_hook is silent no-op when vectorlink endpoint is not set",
     [ setup((setup_temp_store(State),
              clean_vectorlink_test_env
             )),
       cleanup((clean_vectorlink_test_env,
                teardown_temp_store(State)))
     ]) :-
    ignore(plugins:post_delete_db_hook("admin", "nonexistent")).

:- end_tests(vectorlink_delete_domain_trigger).

% ==========================================================================
% Search fronting params tests (body/query parameter merge)
% ==========================================================================

:- begin_tests(vectorlink_fronting_params).

test("search q: body value overrides query value",
     [true(Params == [q="from-body"])]) :-
    vectorlink:search_extra_params([q='from-query'], _{q: "from-body"}, Params).

test("search q: query used when body absent (GET path, empty body)",
     [true(Params == [q='from-query'])]) :-
    vectorlink:search_extra_params([q='from-query'], _{}, Params).

test("search q: empty body value falls back to query",
     [true(Params == [q='from-query'])]) :-
    vectorlink:search_extra_params([q='from-query'], _{q: ""}, Params).

test("search scalar absent in both body and query is omitted",
     [true(Params == [])]) :-
    vectorlink:search_extra_params([], _{}, Params).

test("search doc_type: body list overrides query repeated values",
     [true(Params == [doc_type=repeated(["A", "B"])])]) :-
    vectorlink:search_extra_params([doc_type='X', doc_type='Y'],
                        _{doc_type: ["A", "B"]}, Params).

test("search doc_type: query repeated used when body absent",
     [true(Params == [doc_type=repeated(['X', 'Y'])])]) :-
    vectorlink:search_extra_params([doc_type='X', doc_type='Y'], _{}, Params).

test("search never forwards domain/commit/ancestor from body",
     [true(Params == [q="hi"])]) :-
    vectorlink:search_extra_params([],
                        _{q: "hi", domain: "evil/db", commit: "deadbeef",
                          ancestors: ["x"]},
                        Params).

test("search never forwards domain/commit from query",
     [true(Params == [q='hi'])]) :-
    vectorlink:search_extra_params([q='hi', domain='evil/db', commit='deadbeef'],
                        _{}, Params).

test("search ignores unknown body fields (allowlist only)",
     [true(Params == [q="hi"])]) :-
    vectorlink:search_extra_params([], _{q: "hi", wibble: "nope", '$inject': 1}, Params).

test("similar id: body value overrides query value and normalizes doc id",
     [true(Params == [id='terminusdb:///data/body-id'])]) :-
    vectorlink:similar_extra_params([id='query-id'], _{id: "body-id"}, Params).

test("duplicates threshold: body value overrides query value",
     [true(Params == [threshold=0.25])]) :-
    vectorlink:duplicates_extra_params([threshold='0.9'], _{threshold: 0.25}, Params).

test("duplicates target_doc_type: body list overrides query repeated",
     [true(Params == [target_doc_type=repeated(["Buy"])])]) :-
    vectorlink:duplicates_extra_params([target_doc_type='Abt'],
                            _{target_doc_type: ["Buy"]}, Params).

:- end_tests(vectorlink_fronting_params).

% ==========================================================================
% Index status API response assembly tests
% ==========================================================================

:- begin_tests(vectorlink_index_status_response).

test("not_found response has status not_found and empty branch_processing",
     [true((Status == not_found, BP == json{commits_processed:0, total_commits:0,
                                            current_commit:null, upcoming_commit:null}))]) :-
    Indexer_Progress = json{status:not_found},
    Engine_Stats = json{documents:0, chunks:0, indexed_commits:0,
                        pending_index_fragments:0},
    vectorlink:assemble_index_status_response(
        Indexer_Progress, "main", null, null, Engine_Stats, Response),
    get_dict(status, Response, Status),
    get_dict(branch_processing, Response, BP).

test("indexing response includes document progress in engine section",
     [true((Processed == 42, Total == 100, Sent == 80, Status == indexing))]) :-
    Indexer_Progress = json{
        status:indexing,
        branch_processing:json{
            commits_processed:1,
            total_commits:3,
            current_commit:"abc123",
            upcoming_commit:null,
            processed_documents:42,
            total_documents:100,
            documents_sent:80
        }
    },
    Engine_Stats = json{documents:50, chunks:120, indexed_commits:1,
                        pending_index_fragments:0},
    vectorlink:assemble_index_status_response(
        Indexer_Progress, "main", "abc123", "abc123", Engine_Stats, Response),
    get_dict(status, Response, Status),
    get_dict(engine, Response, Engine),
    get_dict(processed_documents, Engine, Processed),
    get_dict(total_documents, Engine, Total),
    get_dict(documents_sent, Engine, Sent).

test("indexing response does not include document counters in branch_processing",
     [true(\+ get_dict(processed_documents, BP, _))]) :-
    Indexer_Progress = json{
        status:indexing,
        branch_processing:json{
            commits_processed:1,
            total_commits:3,
            current_commit:"abc123",
            processed_documents:42,
            total_documents:100
        }
    },
    Engine_Stats = json{documents:50, chunks:120, indexed_commits:1,
                        pending_index_fragments:0},
    vectorlink:assemble_index_status_response(
        Indexer_Progress, "main", "abc123", "abc123", Engine_Stats, Response),
    get_dict(branch_processing, Response, BP).

test("completed response has status completed and engine shows totals",
     [true((Status == completed, Commits_Processed == 3, Total_Commits == 3, Sent == 150))]) :-
    Indexer_Progress = json{
        status:completed,
        branch_processing:json{
            commits_processed:3,
            total_commits:3,
            processed_documents:150,
            total_documents:150,
            documents_sent:150
        }
    },
    Engine_Stats = json{documents:150, chunks:300, indexed_commits:3,
                        pending_index_fragments:0},
    vectorlink:assemble_index_status_response(
        Indexer_Progress, "main", "head123", "head123", Engine_Stats, Response),
    get_dict(status, Response, Status),
    get_dict(branch_processing, Response, BP),
    get_dict(commits_processed, BP, Commits_Processed),
    get_dict(total_commits, BP, Total_Commits),
    get_dict(engine, Response, Engine),
    get_dict(documents_sent, Engine, Sent).

test("error response includes error message",
     [true((Status == error, Error == "something went wrong"))]) :-
    Indexer_Progress = json{
        status:error,
        error:"something went wrong",
        branch_processing:json{
            commits_processed:0,
            total_commits:1,
            processed_documents:0,
            total_documents:0
        }
    },
    Engine_Stats = json{documents:0, chunks:0, indexed_commits:0,
                        pending_index_fragments:0},
    vectorlink:assemble_index_status_response(
        Indexer_Progress, "main", null, null, Engine_Stats, Response),
    get_dict(status, Response, Status),
    get_dict(error, Response, Error).

test("read_only response surfaces handoff pending state",
     [true((Status == not_found, RO == true, HO == "pending"))]) :-
    Indexer_Progress = json{status:not_found, read_only:true, handoff:"pending"},
    Engine_Stats = json{documents:0, chunks:0, indexed_commits:0,
                        pending_index_fragments:0},
    vectorlink:assemble_index_status_response(
        Indexer_Progress, "main", null, null, Engine_Stats, Response),
    get_dict(status, Response, Status),
    get_dict(read_only, Response, RO),
    get_dict(handoff, Response, HO).

test("read_only response surfaces handoff underway state",
     [true((RO == true, HO == "underway"))]) :-
    Indexer_Progress = json{status:not_found, read_only:true, handoff:"underway"},
    Engine_Stats = json{documents:0, chunks:0, indexed_commits:0,
                        pending_index_fragments:0},
    vectorlink:assemble_index_status_response(
        Indexer_Progress, "main", null, null, Engine_Stats, Response),
    get_dict(read_only, Response, RO),
    get_dict(handoff, Response, HO).

test("writable engine response defaults read_only false and handoff null",
     [true((RO == false, HO == null))]) :-
    Indexer_Progress = json{status:completed},
    Engine_Stats = json{documents:5, chunks:10, indexed_commits:1,
                        pending_index_fragments:0},
    vectorlink:assemble_index_status_response(
        Indexer_Progress, "main", "c1", "c1", Engine_Stats, Response),
    get_dict(read_only, Response, RO),
    get_dict(handoff, Response, HO).

test("read_only with indexed data still reports completed from last commit",
     [true((Status == completed, RO == true))]) :-
    % A read-only instance can still read last-indexed from the shared
    % data dir — a valid commit overrides not_found as on any engine.
    Indexer_Progress = json{status:not_found, read_only:true, handoff:null},
    Engine_Stats = json{documents:5, chunks:10, indexed_commits:1,
                        pending_index_fragments:0},
    vectorlink:assemble_index_status_response(
        Indexer_Progress, "main", "abc123", "abc123", Engine_Stats, Response),
    get_dict(status, Response, Status),
    get_dict(read_only, Response, RO).

test("engine section includes searchable_documents and text_segments_indexed from engine stats",
     [true((Searchable == 75, Segments == 200, Sent == 60))]) :-
    Indexer_Progress = json{status:indexing,
        branch_processing:json{commits_processed:1, total_commits:2,
            processed_documents:30, total_documents:75, documents_sent:60}},
    Engine_Stats = json{documents:75, chunks:200, indexed_commits:1,
                        pending_index_fragments:2},
    vectorlink:assemble_index_status_response(
        Indexer_Progress, "main", "c1", "c1", Engine_Stats, Response),
    get_dict(engine, Response, Engine),
    get_dict(searchable_documents, Engine, Searchable),
    get_dict(text_segments_indexed, Engine, Segments),
    get_dict(documents_sent, Engine, Sent).

:- end_tests(vectorlink_index_status_response).

% ==========================================================================
% IRI compaction / expansion tests
% ==========================================================================

% Shared prefixes mimicking a database context for admin/abt_buy_e2e
abt_buy_prefixes(Prefixes) :-
    Prefixes = _{'@base': "terminusdb:///data/admin/abt_buy_e2e/",
                 '@schema': "terminusdb:///schema#"}.

:- begin_tests(vectorlink_id_compaction).

test("compress_dict_uri with @base strips to bare relative IRI",
     [true(Compact == 'Abt/1101')]) :-
    abt_buy_prefixes(Prefixes),
    compress_dict_uri('terminusdb:///data/admin/abt_buy_e2e/Abt/1101',
                      Prefixes, Compact).

test("compress_dict_uri with custom prefix creates prefix:local form",
     [true(Compact == '@schema:Foo')]) :-
    abt_buy_prefixes(Prefixes),
    compress_dict_uri('terminusdb:///schema#Foo', Prefixes, Compact).

test("compress_dict_uri leaves non-terminusdb URI unchanged",
     [true(Compact == 'http://example.org/foo')]) :-
    abt_buy_prefixes(Prefixes),
    compress_dict_uri('http://example.org/foo', Prefixes, Compact).

test("expand_compact_id expands bare relative via @base",
     [true(Full == 'terminusdb:///data/admin/abt_buy_e2e/Abt/1101')]) :-
    abt_buy_prefixes(Prefixes),
    expand_compact_id('Abt/1101', Prefixes, Full).

test("expand_compact_id expands prefix:local form via prefix_expand",
     [true(Full == 'terminusdb:///schema#Foo')]) :-
    abt_buy_prefixes(Prefixes),
    expand_compact_id('@schema:Foo', Prefixes, Full).

test("expand_compact_id returns full IRI unchanged when already expanded",
     [true(Full == 'terminusdb:///data/admin/abt_buy_e2e/Abt/1101')]) :-
    abt_buy_prefixes(Prefixes),
    expand_compact_id('terminusdb:///data/admin/abt_buy_e2e/Abt/1101',
                      Prefixes, Full).

test("expand_compact_id falls back to terminusdb:///data/ when no @base and no prefix",
     [true(Full == 'terminusdb:///data/bare_id')]) :-
    expand_compact_id('bare_id', _{}, Full).

test("expand_compact_id handles string input the same as atom",
     [true(Full == 'terminusdb:///data/admin/abt_buy_e2e/Abt/1101')]) :-
    abt_buy_prefixes(Prefixes),
    expand_compact_id("Abt/1101", Prefixes, Full).

test("round-trip: compact then expand yields the original data IRI",
     [true(Full == Original)]) :-
    abt_buy_prefixes(Prefixes),
    Original = 'terminusdb:///data/admin/abt_buy_e2e/Abt/1101',
    compress_dict_uri(Original, Prefixes, Compact),
    expand_compact_id(Compact, Prefixes, Full).

test("round-trip: compact then expand yields the original schema IRI",
     [true(Full == Original)]) :-
    abt_buy_prefixes(Prefixes),
    Original = 'terminusdb:///schema#Foo',
    compress_dict_uri(Original, Prefixes, Compact),
    expand_compact_id(Compact, Prefixes, Full).

test("normalize_doc_id/3 with none sentinel uses old normalize behavior",
     [true(Normalized == 'terminusdb:///data/body-id')]) :-
    normalize_doc_id("body-id", none, Normalized).

test("normalize_doc_id/3 with none passes through full IRI unchanged",
     [true(Normalized == 'terminusdb:///data/admin/abt_buy_e2e/Abt/1101')]) :-
    normalize_doc_id('terminusdb:///data/admin/abt_buy_e2e/Abt/1101',
                      none, Normalized).

test("normalize_doc_id/3 with prefixes expands compact ID",
     [true(Normalized == 'terminusdb:///data/admin/abt_buy_e2e/Abt/1101')]) :-
    abt_buy_prefixes(Prefixes),
    normalize_doc_id('Abt/1101', Prefixes, Normalized).

test("compact_json_value compacts id field in a search response array",
     [true(Compacted == json{results:[json{id:'Abt/1101', score:0.9},
                                        json{id:'Abt/1102', score:0.8}]})]) :-
    abt_buy_prefixes(Prefixes),
    Response = json{results:[json{id:'terminusdb:///data/admin/abt_buy_e2e/Abt/1101',
                                  score:0.9},
                             json{id:'terminusdb:///data/admin/abt_buy_e2e/Abt/1102',
                                  score:0.8}]},
    compact_json_value(Response, Prefixes, Compacted).

test("compact_json_value compacts set_id and target_id in a resolve response",
     [true((Set_Id == 'Abt/1101', Target_Id == 'Buy/2001'))]) :-
    abt_buy_prefixes(Prefixes),
    Response = json{matches:[json{set_id:
                                  'terminusdb:///data/admin/abt_buy_e2e/Abt/1101',
                                  target_id:
                                  'terminusdb:///data/admin/abt_buy_e2e/Buy/2001',
                                  threshold:0.95}]},
    compact_json_value(Response, Prefixes, Compacted),
    get_dict(matches, Compacted, Matches),
    [First_Match|_] = Matches,
    get_dict(set_id, First_Match, Set_Id),
    get_dict(target_id, First_Match, Target_Id).

test("compact_json_value leaves non-IRI strings unchanged",
     [true(Compacted == json{name:"Abt/1101", label:"some label"})]) :-
    abt_buy_prefixes(Prefixes),
    Response = json{name:"Abt/1101", label:"some label"},
    compact_json_value(Response, Prefixes, Compacted).

test("compact_json_value handles deeply nested structures",
     [true(Inner_Id == 'Abt/1101')]) :-
    abt_buy_prefixes(Prefixes),
    Response = json{outer:json{inner:json{id:
                  'terminusdb:///data/admin/abt_buy_e2e/Abt/1101'}}},
    compact_json_value(Response, Prefixes, Compacted),
    get_dict(outer, Compacted, Outer),
    get_dict(inner, Outer, Inner),
    get_dict(id, Inner, Inner_Id).

test("compact_json_value handles a bare list of IRIs",
     [true(Compacted == ['Abt/1101', 'Abt/1102'])]) :-
    abt_buy_prefixes(Prefixes),
    Response = ['terminusdb:///data/admin/abt_buy_e2e/Abt/1101',
                'terminusdb:///data/admin/abt_buy_e2e/Abt/1102'],
    compact_json_value(Response, Prefixes, Compacted).

test("compact_json_value compacts dict keys that are full IRIs (doc_embeddings)",
     [true((Key_Abt == 'Abt/1101', Key_Buy == 'Buy/2001'))]) :-
    abt_buy_prefixes(Prefixes),
    Response = json{doc_embeddings:json{
                  'terminusdb:///data/admin/abt_buy_e2e/Abt/1101':[0.1,0.2],
                  'terminusdb:///data/admin/abt_buy_e2e/Buy/2001':[0.3,0.4]}},
    compact_json_value(Response, Prefixes, Compacted),
    get_dict(doc_embeddings, Compacted, Emb),
    dict_pairs(Emb, _, Pairs),
    once(member(Key_Abt-[0.1,0.2], Pairs)),
    once(member(Key_Buy-[0.3,0.4], Pairs)).

test("compact_key leaves non-IRI keys unchanged",
     [true(Key == name)]) :-
    abt_buy_prefixes(Prefixes),
    compact_key(name, Prefixes, Key).

:- end_tests(vectorlink_id_compaction).

% ==========================================================================
% Compress query parameter tests
% ==========================================================================

:- begin_tests(vectorlink_compress_param).

test("search_extra_params/4 with none uses old normalize for doc_id",
     [true(Params == [doc_id=repeated(['terminusdb:///data/doc1'])])]) :-
    vectorlink:search_extra_params([doc_id='doc1'], _{}, none, Params).

test("search_extra_params/4 with prefixes expands compact doc_id",
     [true(Params == [doc_id=repeated(['terminusdb:///data/admin/abt_buy_e2e/Abt/1101'])])]) :-
    Prefixes = _{'@base': "terminusdb:///data/admin/abt_buy_e2e/",
                 '@schema': "terminusdb:///schema#"},
    vectorlink:search_extra_params([doc_id='Abt/1101'], _{}, Prefixes, Params).

test("similar_extra_params/4 with none preserves old normalize behavior",
     [true(Params == [id='terminusdb:///data/body-id'])]) :-
    vectorlink:similar_extra_params([id='query-id'], _{id: "body-id"},
                                    none, Params).

test("similar_extra_params/4 with prefixes expands compact id",
     [true(Params == [id='terminusdb:///data/admin/abt_buy_e2e/Abt/1101'])]) :-
    Prefixes = _{'@base': "terminusdb:///data/admin/abt_buy_e2e/",
                 '@schema': "terminusdb:///schema#"},
    vectorlink:similar_extra_params([id='Abt/1101'], _{}, Prefixes, Params).

test("duplicates_extra_params/4 with none preserves old normalize behavior",
     [true(Params == [doc_id=repeated(['terminusdb:///data/doc1'])])]) :-
    vectorlink:duplicates_extra_params([doc_id='doc1'], _{}, none, Params).

test("duplicates_extra_params/4 with prefixes expands compact target_doc_id",
     [true(Params == [target_doc_id=repeated(['terminusdb:///data/admin/abt_buy_e2e/Buy/2001'])])]) :-
    Prefixes = _{'@base': "terminusdb:///data/admin/abt_buy_e2e/",
                 '@schema': "terminusdb:///schema#"},
    vectorlink:duplicates_extra_params([target_doc_id='Buy/2001'], _{},
                                       Prefixes, Params).

test("compress_flag defaults to true when parameter absent",
     [true(Compress == true)]) :-
    compress_flag([], Compress).

test("compress_flag reads false from query parameter",
     [true(Compress == false)]) :-
    compress_flag([compress_ids='false'], Compress).

test("compress_flag reads true from query parameter",
     [true(Compress == true)]) :-
    compress_flag([compress_ids='true'], Compress).

test("compress_flag rejects invalid value with bad_parameter_type",
     [error(bad_parameter_type(compress_ids, boolean, 'notabool'))]) :-
    compress_flag([compress_ids='notabool'], _Compress).

:- end_tests(vectorlink_compress_param).

% ==========================================================================
% Embeddings proxy tests
% ==========================================================================

:- begin_tests(vectorlink_embeddings_proxy).

test("build_embeddings_url constructs correct URL with no doc_ids",
     [true(URL == 'http://engine:8080/embeddings?domain=admin%2fdb&commit=abc123')]) :-
    vectorlink:build_embeddings_url("http://engine:8080", "admin/db", commit("abc123"), [], [], [], URL).

test("build_embeddings_url constructs correct URL with doc_ids as comma-separated",
     [true(sub_atom(URL, _, _, _, 'doc_ids=doc%2f1,doc%2f2'))]) :-
    vectorlink:build_embeddings_url("http://engine:8080", "admin/db", commit("abc123"),
                                    ["doc/1", "doc/2"], [], [], URL).

test("build_embeddings_url includes ancestor params",
     [true(sub_atom(URL, _, _, _, '&ancestor=anc1'))]) :-
    vectorlink:build_embeddings_url("http://engine:8080", "admin/db", commit("abc123"),
                                    [], [], ["anc1"], URL).

test("io_embeddings_forward refuses when endpoint is not configured",
     [ setup(clean_vectorlink_test_env),
       cleanup(clean_vectorlink_test_env),
       throws(error(search_requires_vectorlink_backend, _))
     ]) :-
    io_embeddings_forward("http://x:80", "admin/db", commit("abc123"), [], [], [], [], _).

test("embeddings_extra_params extracts and normalizes doc_ids from query",
     [true(Doc_Ids == ['terminusdb:///data/doc1'])]) :-
    vectorlink:embeddings_extra_params([doc_id='doc1'], none, Doc_Ids, _, _).

test("embeddings_extra_params with no doc_ids returns empty list",
     [true(Doc_Ids == [])]) :-
    vectorlink:embeddings_extra_params([], none, Doc_Ids, _, _).

test("embeddings_extra_params extracts doc_types from query",
     [true(Doc_Types == ['Product', 'Customer'])]) :-
    vectorlink:embeddings_extra_params([doc_type='Product', doc_type='Customer'],
                            none, _, Doc_Types, _).

test("embeddings_extra_params extracts both doc_ids and doc_types",
     [true((Doc_Ids == ['terminusdb:///data/doc1'],
            Doc_Types == ['Product']))]) :-
    vectorlink:embeddings_extra_params([doc_id='doc1', doc_type='Product'],
                            none, Doc_Ids, Doc_Types, _).

test("embeddings_extra_params with no params returns empty for both",
     [true((Doc_Ids == [], Doc_Types == []))]) :-
    vectorlink:embeddings_extra_params([], none, Doc_Ids, Doc_Types, _).

test("build_embeddings_url constructs correct URL with doc_types as comma-separated",
     [true(sub_atom(URL, _, _, _, 'doc_types=Product,Customer'))]) :-
    vectorlink:build_embeddings_url("http://engine:8080", "admin/db", commit("abc123"),
                                    [], ["Product", "Customer"], [], URL).

test("build_embeddings_url constructs correct URL with both doc_ids and doc_types",
     [true((sub_atom(URL, _, _, _, 'doc_ids=doc%2f1'),
            sub_atom(URL, _, _, _, 'doc_types=Product')))]) :-
    vectorlink:build_embeddings_url("http://engine:8080", "admin/db", commit("abc123"),
                                    ["doc/1"], ["Product"], [], URL).

test("stream_ndjson_from reads lines and writes to current_output",
     [true(Output == "line1\nline2\nline3\n")]) :-
    open_string("line1\nline2\nline3\n", In),
    with_output_to(string(Output), stream_ndjson_from(In)),
    close(In).

test("stream_ndjson_from handles empty input",
     [true(Output == "")]) :-
    open_string("", In),
    with_output_to(string(Output), stream_ndjson_from(In)),
    close(In).

test("compact_ndjson_line compacts doc_id field in an NDJSON line",
     [true(Doc_Id == "Abt/1101")]) :-
    abt_buy_prefixes(Prefixes),
    Line = '{"doc_id":"terminusdb:///data/admin/abt_buy_e2e/Abt/1101","embedding":[0.1,0.2]}',
    compact_ndjson_line(Line, Prefixes, Compacted),
    atom_json_dict(Compacted, Dict, []),
    get_dict(doc_id, Dict, Doc_Id).

test("compact_ndjson_line leaves non-IRI doc_id unchanged",
     [true(Doc_Id == "Abt/1101")]) :-
    abt_buy_prefixes(Prefixes),
    Line = '{"doc_id":"Abt/1101","embedding":[0.1,0.2]}',
    compact_ndjson_line(Line, Prefixes, Compacted),
    atom_json_dict(Compacted, Dict, []),
    get_dict(doc_id, Dict, Doc_Id).

test("compact_ndjson_line preserves embedding array",
     [true(Embedding == [0.1,0.2,0.3])]) :-
    abt_buy_prefixes(Prefixes),
    Line = '{"doc_id":"terminusdb:///data/admin/abt_buy_e2e/Abt/1101","embedding":[0.1,0.2,0.3]}',
    compact_ndjson_line(Line, Prefixes, Compacted),
    atom_json_dict(Compacted, Dict, []),
    get_dict(embedding, Dict, Embedding).

test("compact_ndjson_line preserves clustering_embedding field",
     [true(Clustering == [1.0,2.0])]) :-
    abt_buy_prefixes(Prefixes),
    Line = '{"doc_id":"terminusdb:///data/admin/abt_buy_e2e/Abt/1101","embedding":[0.1,0.2],"clustering_embedding":[1.0,2.0]}',
    compact_ndjson_line(Line, Prefixes, Compacted),
    atom_json_dict(Compacted, Dict, []),
    get_dict(clustering_embedding, Dict, Clustering).

test("stream_ndjson_from with prefixes compacts doc_id in each line",
     [true((sub_atom(Output, _, _, _, '"doc_id":"Abt/1101"'),
            \+ sub_atom(Output, _, _, _, 'terminusdb:///data')))]) :-
    abt_buy_prefixes(Prefixes),
    NDJSON = '{"doc_id":"terminusdb:///data/admin/abt_buy_e2e/Abt/1101","embedding":[0.1]}\n{"doc_id":"terminusdb:///data/admin/abt_buy_e2e/Abt/1102","embedding":[0.2]}\n',
    open_string(NDJSON, In),
    with_output_to(string(Output), stream_ndjson_from(In, Prefixes)),
    close(In).

test("stream_ndjson_from without prefixes passes lines through unchanged",
     [true(sub_atom(Output, _, _, _, 'terminusdb:///data'))]) :-
    NDJSON = '{"doc_id":"terminusdb:///data/admin/abt_buy_e2e/Abt/1101","embedding":[0.1]}\n',
    open_string(NDJSON, In),
    with_output_to(string(Output), stream_ndjson_from(In)),
    close(In).

test("compact_ndjson_line does not corrupt embedding text containing the IRI",
     [true(atom_string(Text, 'terminusdb:///data/admin/abt_buy_e2e/Abt/1101'))]) :-
    abt_buy_prefixes(Prefixes),
    Line = '{"doc_id":"terminusdb:///data/admin/abt_buy_e2e/Abt/1101","embedding":[0.1],"text":"terminusdb:///data/admin/abt_buy_e2e/Abt/1101"}',
    compact_ndjson_line(Line, Prefixes, Compacted),
    atom_json_dict(Compacted, Dict, []),
    get_dict(text, Dict, Text).

test("compact_ndjson_line produces single-line JSON output",
     [true((\+ sub_atom(Compacted, _, _, _, '\n')))]) :-
    abt_buy_prefixes(Prefixes),
    numlist(1, 100, Nums),
    maplist([N, S] >> (format(atom(S), "~w", [N])), Nums, NumStrs),
    atomic_list_concat(NumStrs, ",", EmbStr),
    format(string(Line), '{"doc_id":"terminusdb:///data/admin/abt_buy_e2e/Abt/1101","embedding":[~w]}', [EmbStr]),
    compact_ndjson_line(Line, Prefixes, Compacted).

test("compact_ndjson_line serializes rational numbers correctly",
     [true(sub_atom(Compacted, _, _, _, '0.33333333333333333333'))]) :-
    abt_buy_prefixes(Prefixes),
    Line = '{"doc_id":"terminusdb:///data/admin/abt_buy_e2e/Abt/1101","embedding":[0.33333333333333333333]}',
    compact_ndjson_line(Line, Prefixes, Compacted).

test("compact_ndjson_line handles escaped quote in doc_id IRI",
     [true(sub_string(Compacted, _, _, _, "Abt/110\\\"1"))]) :-
    abt_buy_prefixes(Prefixes),
    Line = "{\"doc_id\":\"terminusdb:///data/admin/abt_buy_e2e/Abt/110\\\"1\",\"embedding\":[0.1]}",
    compact_ndjson_line(Line, Prefixes, Compacted).

test("compact_ndjson_line handles escaped backslash before closing quote",
     [true(sub_string(Compacted, _, _, _, "Abt/1101"))]) :-
    abt_buy_prefixes(Prefixes),
    Line = "{\"doc_id\":\"terminusdb:///data/admin/abt_buy_e2e/Abt/1101\\\\\",\"embedding\":[0.1]}",
    compact_ndjson_line(Line, Prefixes, Compacted),
    atom_json_dict(Compacted, Dict, []),
    get_dict(doc_id, Dict, Doc_Id),
    atom_string(Doc_Id, Doc_Id_Str),
    once(sub_string(Doc_Id_Str, _, _, _, "Abt/1101")).

test("find_closing_quote finds first unescaped quote",
     [true(QPos == 5)]) :-
    find_closing_quote("hello\"world", 0, QPos).

test("find_closing_quote skips escaped quote",
     [true(QPos == 12)]) :-
    find_closing_quote("hello\\\"world\"", 0, QPos).

test("find_closing_quote handles escaped backslash before quote",
     [true(QPos == 7)]) :-
    find_closing_quote("hello\\\\\"world", 0, QPos).

test("find_closing_quote handles quote at position 0",
     [true(QPos == 0)]) :-
    find_closing_quote("\"rest", 0, QPos).

test("find_closing_quote fails on string with no quote",
     [fail]) :-
    find_closing_quote("no quote here", 0, _).

:- end_tests(vectorlink_embeddings_proxy).

% ==========================================================================
% store_clustering in index status response tests
% ==========================================================================

:- begin_tests(vectorlink_store_clustering_status).

test("index status response includes store_clustering true from engine stats",
     [true(Store_Clustering == true)]) :-
    Indexer_Progress = json{status:completed},
    Engine_Stats = json{documents:10, chunks:20, indexed_commits:1,
                        pending_index_fragments:0, store_clustering:true},
    vectorlink:assemble_index_status_response(
        Indexer_Progress, "main", "c1", "c1", Engine_Stats, Response),
    get_dict(engine, Response, Engine),
    get_dict(store_clustering, Engine, Store_Clustering).

test("index status response includes store_clustering false from engine stats",
     [true(Store_Clustering == false)]) :-
    Indexer_Progress = json{status:completed},
    Engine_Stats = json{documents:10, chunks:20, indexed_commits:1,
                        pending_index_fragments:0, store_clustering:false},
    vectorlink:assemble_index_status_response(
        Indexer_Progress, "main", "c1", "c1", Engine_Stats, Response),
    get_dict(engine, Response, Engine),
    get_dict(store_clustering, Engine, Store_Clustering).

test("index status response defaults store_clustering to null when absent",
     [true(Store_Clustering == null)]) :-
    Indexer_Progress = json{status:completed},
    Engine_Stats = json{documents:10, chunks:20, indexed_commits:1,
                        pending_index_fragments:0},
    vectorlink:assemble_index_status_response(
        Indexer_Progress, "main", "c1", "c1", Engine_Stats, Response),
    get_dict(engine, Response, Engine),
    get_dict(store_clustering, Engine, Store_Clustering).

:- end_tests(vectorlink_store_clustering_status).

% ==========================================================================
% not_found → completed override tests
% ==========================================================================

:- begin_tests(vectorlink_not_found_override).

test("not_found with valid last_indexed commit should be overridden to completed",
     [true(Status == completed)]) :-
    Indexer_Progress = json{status:not_found},
    Engine_Stats = json{documents:10, chunks:20, indexed_commits:1,
                        pending_index_fragments:0},
    vectorlink:assemble_index_status_response(
        Indexer_Progress, "main", "abc123", "abc123", Engine_Stats, Response),
    get_dict(status, Response, Status).

test("not_found with null last_indexed commit stays not_found",
     [true(Status == not_found)]) :-
    Indexer_Progress = json{status:not_found},
    Engine_Stats = json{documents:0, chunks:0, indexed_commits:0,
                        pending_index_fragments:0},
    vectorlink:assemble_index_status_response(
        Indexer_Progress, "main", null, null, Engine_Stats, Response),
    get_dict(status, Response, Status).

test("indexer_unavailable with valid last_indexed commit becomes completed",
     [true(Status == completed)]) :-
    Indexer_Progress = json{status:indexer_unavailable},
    Engine_Stats = json{documents:10, chunks:20, indexed_commits:1,
                        pending_index_fragments:0},
    vectorlink:assemble_index_status_response(
        Indexer_Progress, "main", "abc123", "abc123", Engine_Stats, Response),
    get_dict(status, Response, Status).

test("indexer_unavailable with null last_indexed commit stays indexer_unavailable",
     [true(Status == indexer_unavailable)]) :-
    Indexer_Progress = json{status:indexer_unavailable},
    Engine_Stats = json{documents:0, chunks:0, indexed_commits:0,
                        pending_index_fragments:0},
    vectorlink:assemble_index_status_response(
        Indexer_Progress, "main", null, null, Engine_Stats, Response),
    get_dict(status, Response, Status).

:- end_tests(vectorlink_not_found_override).

:- begin_tests(vectorlink_behind_status).

test("completed becomes behind when the branch head moved past last indexed",
     [true(Status == behind)]) :-
    Indexer_Progress = json{status:completed},
    Engine_Stats = json{documents:100, chunks:200, indexed_commits:1,
                        pending_index_fragments:0},
    vectorlink:assemble_index_status_response(
        Indexer_Progress, "main", "c1", "c2", Engine_Stats, Response),
    get_dict(status, Response, Status).

test("completed stays completed when last indexed is the branch head",
     [true(Status == completed)]) :-
    Indexer_Progress = json{status:completed},
    Engine_Stats = json{documents:100, chunks:200, indexed_commits:1,
                        pending_index_fragments:0},
    vectorlink:assemble_index_status_response(
        Indexer_Progress, "main", "c1", "c1", Engine_Stats, Response),
    get_dict(status, Response, Status).

test("not_found becomes behind when a delivered task was lost mid-push",
     [true(Status == behind)]) :-
    % The dead man's switch abort scenario: the in-memory registry dropped
    % the task (not_found) while the engine's last-indexed commit lags the
    % branch head — reporting completed here is the lie this suite guards.
    Indexer_Progress = json{status:not_found},
    Engine_Stats = json{documents:500, chunks:1000, indexed_commits:1,
                        pending_index_fragments:0},
    vectorlink:assemble_index_status_response(
        Indexer_Progress, "main", "c1", "c2", Engine_Stats, Response),
    get_dict(status, Response, Status).

test("behind response carries both commits for the caller to compare",
     [true((Status == behind, Last == "c1", Head == "c2"))]) :-
    Indexer_Progress = json{status:not_found},
    Engine_Stats = json{documents:500, chunks:1000, indexed_commits:1,
                        pending_index_fragments:0},
    vectorlink:assemble_index_status_response(
        Indexer_Progress, "main", "c1", "c2", Engine_Stats, Response),
    get_dict(status, Response, Status),
    get_dict(last_indexed_commit, Response, Last),
    get_dict(branch_head_commit, Response, Head).

test("indexing is not overridden by a moved head",
     [true(Status == indexing)]) :-
    % A task in flight owns the status — the gap it is closing is not a
    % lie and behind would double-report it.
    Indexer_Progress = json{status:indexing,
        branch_processing:json{commits_processed:1, total_commits:2,
            current_commit:"c2", processed_documents:10, total_documents:100}},
    Engine_Stats = json{documents:500, chunks:1000, indexed_commits:1,
                        pending_index_fragments:0},
    vectorlink:assemble_index_status_response(
        Indexer_Progress, "main", "c1", "c2", Engine_Stats, Response),
    get_dict(status, Response, Status).

test("error is preserved over behind",
     [true(Status == error)]) :-
    Indexer_Progress = json{status:error, error:"embed failed"},
    Engine_Stats = json{documents:500, chunks:1000, indexed_commits:1,
                        pending_index_fragments:0},
    vectorlink:assemble_index_status_response(
        Indexer_Progress, "main", "c1", "c2", Engine_Stats, Response),
    get_dict(status, Response, Status).

test("null branch head keeps the completed override — behind needs a head to compare",
     [true(Status == completed)]) :-
    Indexer_Progress = json{status:not_found},
    Engine_Stats = json{documents:500, chunks:1000, indexed_commits:1,
                        pending_index_fragments:0},
    vectorlink:assemble_index_status_response(
        Indexer_Progress, "main", "c1", null, Engine_Stats, Response),
    get_dict(status, Response, Status).

test("never-indexed stays not_found even with a branch head",
     [true(Status == not_found)]) :-
    % No last-indexed commit: the index does not exist, so not_found is
    % more honest than behind.
    Indexer_Progress = json{status:not_found},
    Engine_Stats = json{documents:0, chunks:0, indexed_commits:0,
                        pending_index_fragments:0},
    vectorlink:assemble_index_status_response(
        Indexer_Progress, "main", null, "c2", Engine_Stats, Response),
    get_dict(status, Response, Status).

:- end_tests(vectorlink_behind_status).

:- begin_tests(vectorlink_embedded_paths).

% The engine is opt-in for legacy installs: TERMINUSDB_SERVER_DB_PATH
% alone (no STORE/VECTORLINK_DATA_DIR) disables it — a stray index dir
% must never appear next to a store the operator never named.
test(embedded_data_dir_fails_on_legacy_db_path_only,
     [cleanup((unsetenv('VECTORLINK_DATA_DIR'), unsetenv('TERMINUSDB_STORE'),
               unsetenv('TERMINUSDB_SERVER_DB_PATH')))]) :-
    unsetenv('VECTORLINK_DATA_DIR'),
    unsetenv('TERMINUSDB_STORE'),
    setenv('TERMINUSDB_SERVER_DB_PATH', '/tmp/legacy-db'),
    \+ embedded_data_dir(_).

% Local default users get indexing out of the box: nothing configured →
% ~/.terminusdb/vectorlink, sibling of the default ~/.terminusdb/db.
test(embedded_data_dir_defaults_to_home_store,
     [cleanup((unsetenv('VECTORLINK_DATA_DIR'), unsetenv('TERMINUSDB_STORE'),
               unsetenv('TERMINUSDB_SERVER_DB_PATH')))]) :-
    unsetenv('VECTORLINK_DATA_DIR'),
    unsetenv('TERMINUSDB_STORE'),
    unsetenv('TERMINUSDB_SERVER_DB_PATH'),
    expand_file_name('~/.terminusdb/vectorlink', [Default_VL]),
    embedded_data_dir(Default_VL).

test(embedded_data_dir_env_wins,
     [cleanup(unsetenv('VECTORLINK_DATA_DIR'))]) :-
    setenv('VECTORLINK_DATA_DIR', '/tmp/vl-explicit'),
    embedded_data_dir('/tmp/vl-explicit').

:- end_tests(vectorlink_embedded_paths).

:- begin_tests(vectorlink_store_informs_vl).

test(embedded_data_dir_store_env_wins,
     [cleanup((unsetenv('VECTORLINK_DATA_DIR'), unsetenv('TERMINUSDB_STORE')))]) :-
    unsetenv('VECTORLINK_DATA_DIR'),
    setenv('TERMINUSDB_STORE', '/tmp/store-root'),
    embedded_data_dir('/tmp/store-root/vectorlink').

:- end_tests(vectorlink_store_informs_vl).
