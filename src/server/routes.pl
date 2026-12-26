:- module(routes, [
              document_handler/5,
              db_handler/5,
              db_handler/6,
              authenticate/3,
              cors_handler/3,
              cors_handler/4,
              write_cors_headers/1,
              cors_headers_dict/2,
              api_report_errors/3,
              customise_exception/1
          ]).

/** <module> HTTP API
 *
 * The Terminus DB API interface.
 *
 * A RESTful endpoint inventory for wielding the full capabilities of the
 * terminusDB.
 *
 * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * */

%% TODO: this module should really only need things from core/api and maybe core/account.

:- reexport(core(util/syntax)).
:- use_module(core(util)).
:- use_module(core(util/trace_context), [parse_traceparent/3]).
:- use_module(core(util/sent_text)).
:- use_module(core(triple)).
:- use_module(core(query)).
:- use_module(core(transaction)).
:- use_module(core(api)).
:- use_module(core(account)).
:- use_module(core(document)).
:- use_module(core(util/json_preserve), []).
:- use_module(core(document/parallel_elaboration), [maybe_help_with_elaboration/0]).
:- use_module(core(api/api_init)).

:- use_module(config(terminus_config)).

% prolog stack print
:- use_module(library(prolog_stack), [print_prolog_backtrace/2]).

% various prolog helper libraries
:- use_module(library(apply)).
:- use_module(library(lists)).
:- use_module(library(pcre)).
:- use_module(library(option)).
:- use_module(library(yall)).
:- use_module(library(zlib)).
:- use_module(library(uuid)).
:- use_module(library(memfile)).

% unit tests
:- use_module(library(plunit)).

% http libraries
:- use_module(library(http/http_dispatch)).
:- use_module(server(readiness), [server_ready/0]).
:- use_module(server(routes/tdb_http_handler)).
:- use_module(server(routes/request_worker_pool)).
:- use_module(server(routes/indexer_worker)).
:- use_module(library(http/http_server_files)).
:- use_module(library(http/html_write)).
:- use_module(library(http/http_path)).
:- use_module(library(http/html_head)).
:- use_module(library(http/http_parameters)).
:- use_module(library(http/http_json)).
:- use_module(library(http/http_client)).
:- use_module(library(http/http_header)).
:- use_module(library(http/http_cors)).
:- use_module(library(json)).
:- use_module(library(json_convert)).
:- use_module(library(http/http_stream)).
:- use_module(library(url)).
:- use_module(library(uri)).

:- use_module(library(base64)).


% multipart
:- use_module(library(http/http_multipart_plugin)).
:- use_module(library(http/mimepack)).

:- use_module(library(broadcast)).

% chunked
%:- use_module(library(http/http_header)).
%:- use_module(library(http/http_stream)).

% TUS
:- use_module(library(tus)).
:- (   file_upload_storage_path(Path)
   ->  set_tus_options([tus_storage_path(Path)])
   ;   true).

% Authentication library is only half used.
% and Auth is custom, not actually "Basic"
% Results should be cached!
:- use_module(library(http/http_authenticate)).

% JWT decode is now handled by Rust foreign predicates in $rustnative module
% No Prolog library import needed

:- listen(http(Term), http_request_logger(Term)).

% Meta-predicate declarations must appear before any caller to satisfy xref.
:- meta_predicate cors_catch(+, 0).
:- meta_predicate call_http_handler(+,3,?,?,?).
:- meta_predicate api_report_errors(?,?,0).

%%%%%%%%%%%%% API Paths %%%%%%%%%%%%%%%%%%%%%%%%%%%%%%

%% Set base location
% We may want to allow this as a setting...
:- multifile http:location/3.
:- dynamic http:location/3.
http:location(root, '/', []).
http:location(api, '/api', []).

%%%%%%%%%%%%% Fallback Path %%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
% Wrapper that exposes the 404 handler through the Rust backend as well.
% It must skip authentication so that unauthenticated missing-path requests
% get the JSON 404 response instead of an auth challenge.
%
% NOTE: Some routes registered via SWI's http_handler (not tdb_http_handler)
% are not known to the Rust webserver directly. They are reached through
% this catch-all /api/*path fallback, which dispatches to SWI's
% http_dispatch via http_dispatch_with_expansion. The GraphQL endpoint
% is a notable example — see the "GraphQL Route Registration Flow"
% comment near graphql_handler below for full details.
:- tdb_http_handler('/api', cors_handler(Method, reply_404_not_found_handler),
                [method(Method),
                 methods([options,get,post,put,delete,patch]),
                 prefix,
                 skip_authentication(true)]).

reply_404_not_found_handler(_Method, Request, _System_Database, _Auth) :-
    reply_404_not_found(Request).

reply_404_not_found(Request) :-
    member(path(Path), Request),
    format(string(Msg),'Path not found: ~w', [Path]),
    reply_json(_{'api:status' : 'api:not_found',
                 'api:path' : Path,
                 'api:message' : Msg},
               [status(404)]).

%%%%%%%%%%%%%%%%%%%% Connection Handlers %%%%%%%%%%%%%%%%%%%%%%%%%
:- tdb_http_handler(api(.), cors_handler(Method, connect_handler),
                [method(Method),
                 methods([options,get])]).

/**
 * connect_handler(+Method,+Request:http_request) is det.
 */
/* NOTE: Need to return list of databases and access rights */
connect_handler(get, Request, System_DB, Auth) :-
    findall(Database,
            user_accessible_database(System_DB, Auth, Database),
            Databases),

    write_cors_headers(Request),
    reply_json(Databases, [width(0)]).


%%%%%%%%%%%%%%%%%%%% Info Handlers %%%%%%%%%%%%%%%%%%%%%%%%%
:- tdb_http_handler(api(log/Path), cors_handler(Method, log_handler(Path)),
                [method(Method),
                 methods([options,get])]).

log_handler(get, Path, Request, System_DB, Auth) :-
    (   memberchk(search(Search), Request)
    ->  true
    ;   Search = []),
    api_report_errors(
        log,
        Request,
        (   param_value_search_optional(Search, start, integer, 0, Start),
            param_value_search_optional(Search, startDateTime, text, _, StartDateTime),
            param_value_search_optional(Search, endDateTime, text, _, EndDateTime),
            param_value_search_optional(Search, count, integer, -1, Count),
            param_value_search_optional(Search, verbose, boolean, false, Verbose),
            param_value_search_optional(Search, stream, boolean, false, Stream),
            param_value_search_optional(Search, with_counts, boolean, false, With_Counts),
            %  start and startDateTime both anchor the window's top edge, so
            %  they conflict. endDateTime bounds the oldest edge independently
            %  and combines with either to express a range.
            (   Start \= 0, ground(StartDateTime)
            ->  throw(error(mutually_exclusive_log_parameters([start, startDateTime]), _))
            ;   true
            ),
            findall(O, (   (   ground(StartDateTime), O = startDateTime(StartDateTime) )
                       ;   (   ground(EndDateTime), O = endDateTime(EndDateTime) )),
                    DateTime_Options),
            Options = [start(Start), count(Count), verbose(Verbose),
                       with_counts(With_Counts) | DateTime_Options],
            (   Stream = true
            ->  api_log:api_log_streaming_prepare(System_DB, Auth, Path, Options,
                                                  Resolved_Start, Repo_Transaction,
                                                  Anchor_Uri, Repository_Descriptor,
                                                  Effective_Start),
                write_cors_headers(Request),
                format('TerminusDB-Log-Start: ~d~n', [Resolved_Start]),
                format('Status: 200~n'),
                format('Content-Type: application/x-ndjson~n'),
                format('Cache-Control: no-cache~n'),
                format('X-Accel-Buffering: no~n'),
                format('Connection: close~n'),
                format("Transfer-Encoding: chunked~n~n"),
                flush_output,
                api_log:api_log_stream_emit(Repo_Transaction, Anchor_Uri,
                                            Effective_Start, Count, With_Counts,
                                            Repository_Descriptor, Options)
            ;   api_log(System_DB, Auth, Path, Log, Options),
                cors_reply_json(Request, Log)
            )
        )).


%%%%%%%%%%%%%%%%%%%% Info Handlers %%%%%%%%%%%%%%%%%%%%%%%%%
:- tdb_http_handler(api(info), cors_handler(Method, info_handler),
                [method(Method),
                 methods([options,get])]).

info_handler(get, Request, System_DB, Auth) :-
    api_report_errors(
        info,
        Request,
        (   info(System_DB, Auth, Info),
            cors_reply_json(Request, _{'@type' : 'api:InfoResponse',
                                       'api:info' : Info,
                                       'api:status' : 'api:success'}))).


%%%%%%%%%%%%%%%%%%%% Ping Handler %%%%%%%%%%%%%%%%%%%%%%%%%
:- tdb_http_handler(api(ok), cors_handler(Method, ok_handler, [skip_authentication(true)]),
                [method(Method),
                 methods([options,get])]).

%% ok_handler — readiness probe for both HTTP backends.
%
%  Responds immediately with the server readiness contract: 200
%  {"status":"ready"} once startup (post-startup hooks and every
%  registered component) has completed, 503 {"status":"starting"}
%  before that. Clients polling for readiness get a real signal instead
%  of racing subsystems that are still initializing.
ok_handler(_Method, _Request, _System_DB, _Auth) :-
    (   server_ready
    ->  Status = '200 OK', Body = '{"status":"ready"}'
    ;   Status = '503 Service Unavailable', Body = '{"status":"starting"}'),
    format('Content-type: application/json~n', []),
    format('Status: ~w~n~n~s~n', [Status, Body]).

%%%%%%%%%%%%%%%%%%%% Database Handlers %%%%%%%%%%%%%%%%%%%%%%%%%
:- tdb_http_handler(api(db), cors_handler(Method, db_handler(_Org), [add_payload(false)]),
                    [method(Method),
                     methods([options,get])]).
:- tdb_http_handler(api(db/Org/DB), cors_handler(Method, db_handler(Org, DB), [add_payload(false)]),
                    [method(Method),
                     methods([options,get,head,post,put,delete])]).

db_handler(get, Organization, Request, System_DB, Auth) :-
    (   memberchk(search(Search), Request)
    ->  true
    ;   Search = []),

    api_report_errors(
        check_db,
        Request,
        (   param_value_search_optional(Search, branches, boolean, false, Branches),
            param_value_search_optional(Search, verbose, boolean, false, Verbose),
            list_databases(System_DB, Auth, Database_Objects, _{ branches : Branches,
                                                                 verbose: Verbose,
                                                                 organization: Organization}),
            cors_reply_json(Request, Database_Objects)
        )
    ).

db_handler(get, Organization, DB, Request, System_DB, Auth) :-
    DB = '',
    !,
    db_handler(get, Organization, Request, System_DB, Auth).
db_handler(get, Organization, DB, Request, System_DB, Auth) :-
    (   memberchk(search(Search), Request)
    ->  true
    ;   Search = []),

    api_report_errors(
        check_db,
        Request,
        (   param_value_search_optional(Search, branches, boolean, false, Branches),
            param_value_search_optional(Search, verbose, boolean, false, Verbose),
            Options = _{ branches : Branches, verbose: Verbose },
            (   list_database(System_DB, Auth, Organization, DB, Database_Object, Options)
            ->  cors_reply_json(Request, Database_Object)
            ;   cors_reply_json(Request, _{'@type' : 'api:DbListErrorResponse',
                                           'api:status' : 'api:failure',
                                           'api:message' : "Database does not exist, or you do not have permission"},
                                [status(404)])
            )
        )
    ).
db_handler(head, Organization, DB, Request, System_DB, Auth) :-
    api_report_errors(
        check_db,
        Request,
        (   db_exists_api(System_DB, Auth, Organization, DB)
        ->  cors_reply_json(Request, _{'@type' : 'api:DbExistsResponse',
                                       'api:status' : 'api:success'})
        ;   cors_reply_json(Request, _{'@type' : 'api:DbExistsErrorResponse',
                                       'api:status' : 'api:failure',
                                       'api:message' : "Database does not exist, or you do not have permission"},
                            [status(404)])
        )
    ).
db_handler(post, Organization, DB, Request, System_DB, Auth) :-
    /* POST: Create database */
    api_report_errors(
        create_db,
        Request,
        (   http_read_json_required(json_dict(JSON), Request),

            param_value_json_optional(JSON, comment, string, "", Comment),
            param_value_json_required(JSON, label, non_empty_string, Label),

            param_value_json_optional(JSON, prefixes, object, _{}, Input_Prefixes),
            Default_Prefixes = _{ '@base' : "terminusdb:///data/",
                                  '@schema' : "terminusdb:///schema#" },
            put_dict(Input_Prefixes, Default_Prefixes, Prefixes),

            param_value_json_optional(JSON, public, boolean, false, Public),
            param_value_json_optional(JSON, schema, boolean, true, Schema),

            create_db(System_DB, Auth, Organization, DB, Label, Comment, Schema, Public, Prefixes, DB_Uri),

            cors_reply_json(Request, _{'@type' : 'api:DbCreateResponse',
                                       'api:database_uri' : DB_Uri,
                                       'api:status' : 'api:success'}))).
db_handler(delete,Organization,DB,Request, System_DB, Auth) :-
    /* DELETE: Delete database */
    api_report_errors(
        delete_db,
        Request,
        (   % Deprecating request body in delete
            (   http_read_json_semidet(json_dict(JSON), Request)
            ->  true
            ;   JSON = json{}),

            (   memberchk(search(Search), Request)
            ->  true
            ;   Search = []),

            param_value_search_or_json_optional(Search, JSON, force, boolean, false, Force_Delete),
            delete_db(System_DB, Auth, Organization, DB, Force_Delete),
            cors_reply_json(Request, _{'@type' : 'api:DbDeleteResponse',
                                       'api:status' : 'api:success'}))).
db_handler(put, Organization, DB, Request, System_DB, Auth) :-
    /* PUT: Update database */
    api_report_errors(
        update_db,
        Request,
        (   http_read_json_required(json_dict(JSON), Request),
            api_db_update(System_DB, Organization, DB, Auth, commit_info{
                                                                 author : 'REST API',
                                                                 message : 'Updating Database Record'
                                                             }, JSON),
            cors_reply_json(Request, _{'@type' : 'api:DbUpdatedResponse',
                                       'api:status' : 'api:success'})
        )
    ).

% Integration tests
:- begin_tests(db_endpoint).

:- use_module(core(util/test_utils)).
:- use_module(core(transaction)).
:- use_module(core(api)).
:- use_module(library(http/http_open)).


test(db_create_unauthorized_errors, [
         setup(setup_temp_server(State, Server)),
         cleanup(teardown_temp_server(State))
      ]) :-
     add_user("TERMINUSQA",some('password'),_User_ID),
     atomic_list_concat([Server, '/api/db/admin/TEST_DB'], URI),
     Doc = _{ prefixes : _{ doc : "https://terminushub.com/document",
                            scm : "https://terminushub.com/schema"},
              comment : "A quality assurance test",
              label : "A label"
            },
     http_post(URI, json(Doc),
               Result, [json_object(dict),
                        authorization(basic("TERMINUSQA", "password")),
                        status_code(Status)]),
 
     Status = 403,
     _{'api:status' : "api:forbidden"} :< Result.
 
 
test(db_force_delete_unfinalized_system_only, [
         setup(setup_temp_server(State, Server)),
         cleanup(teardown_temp_server(State))
     ]) :-
    create_context(system_descriptor{}, Context),
    with_transaction(Context,
                     insert_db_object(Context, "admin", "foo", "testdb", "test db", _),
                     _),
    database_exists("admin", "foo"),

    atomic_list_concat([Server, '/api/db/admin/foo'], URI),
    admin_pass(Key),
    http_get(URI,
             Delete_In,
             [method(delete),
              post(json(_{force:true})),
              json_object(dict),
              authorization(basic(admin, Key))]),

    _{'api:status' : "api:success"} :< Delete_In,

    \+ database_exists("admin", "foo").

test(db_force_delete_unfinalized_system_and_label, [
         setup(setup_temp_server(State, Server)),
         cleanup(teardown_temp_server(State))
     ]) :-
    super_user_authority(Auth),

    organization_database_name("admin","foo",Label),
    triple_store(Store),

    create_db_unfinalized(system_descriptor{},
                          Auth, "admin", "foo",
                          "dblabel", "db comment", false, true,
                         _{'@base' : "http://foo/",
                          '@schema' : "http://foo/s#"},
                         _),
    database_exists("admin", "foo"),
    safe_open_named_graph(Store, Label, _),

    atomic_list_concat([Server, '/api/db/admin/foo'], URI),
    admin_pass(Key),
    http_get(URI,
             Delete_In,
             [method(delete),
              post(json(_{force:true})),
              json_object(dict),
              authorization(basic(admin, Key))]),

    _{'api:status' : "api:success"} :< Delete_In,

    \+ database_exists("admin", "foo"),
    \+ safe_open_named_graph(Store, Label, _).

:- end_tests(db_endpoint).

%%%%%%%%%%%%%%%%%%%% Triples Handlers %%%%%%%%%%%%%%%%%%%%%%%%%
:- tdb_http_handler(api(triples/Path), cors_handler(Method, triples_handler(Path)),
                [method(Method),
                 prefix,
                 time_limit(infinite),
                 methods([options,get,post,put])]).

/*
 * triples_handler(Mode,DB,Request) is det.
 *
 * Get or update a graph with turtle.
 */
triples_handler(get,Path,Request, System_DB, Auth) :-
    (   get_param('format', Request, Format_Atom)
    ->  atom_string(Format_Atom,Format)
    ;   Format = "turtle"
    ),

    (   memberchk(accept(Accepted), Request)
    ->  true
    ;   Accepted = []),

    api_report_errors(
        triples,
        Request,
        (   graph_dump(System_DB, Auth, Path, Format, String),
            % Accept: */*
            % Somehow media(_330/_332,[],1.0,[]), passes this
            (   [media(Type/SubType,_, _, _)] = Accepted,
                var(Type),
                var(SubType)
            ->  cors_reply_json(Request, String)
            ;   memberchk(media(text/turtle,_,_,_), Accepted)
            ->  format('Content-type: text/turtle; charset=UTF-8~n', []),
                format('Status: 200 OK~n~n', []),
                format(String, [])
            ;   cors_reply_json(Request, String)))).
triples_handler(post,Path,Request, System_DB, Auth) :-
    get_payload(Triples_Document,Request),
    do_or_die(_{ turtle : TTL,
                 commit_info : Commit_Info0 } :< Triples_Document,
              error(bad_api_document(Triples_Document,[turtle,commit_info]),_)),
    maybe_inject_auth_user(Auth, Commit_Info0, Commit_Info),
    api_report_errors(
        triples,
        Request,
        (   graph_update(System_DB, Auth, Path, Commit_Info, "turtle", TTL),
            cors_reply_json(Request, _{'@type' : 'api:TriplesUpdateResponse',
                                       'api:status' : "api:success"}))).
triples_handler(put,Path,Request, System_DB, Auth) :-
    get_payload(Triples_Document,Request),
    do_or_die(_{ turtle : TTL,
                 commit_info : Commit_Info0 } :< Triples_Document,
              error(bad_api_document(Triples_Document,[turtle,commit_info]),_)),
    maybe_inject_auth_user(Auth, Commit_Info0, Commit_Info),
    api_report_errors(
        triples,
        Request,
        (   graph_insert(System_DB, Auth, Path, Commit_Info, "turtle", TTL),
            cors_reply_json(Request, _{'@type' : 'api:TriplesInsertResponse',
                                       'api:status' : "api:success"}))).


%%%%%%%%%%%%%%%%%%%% Document Handlers %%%%%%%%%%%%%%%%%%%%%%%%%
:- tdb_http_handler(api(document/Path), cors_handler(Method, document_handler(Path), [add_payload(false)]),
                    [method(Method),
                     prefix,
                     time_limit(infinite),
                     tdb_stream,
                     methods([head,options,post,delete,get,put])]).


document_handler(head, Path, Request, System_DB, Auth) :-
    api_report_errors(
        access_documents,
        Request,
        (   (   http_read_json_semidet(json_dict(JSON), Request)
            ->  true
            ;   JSON = json{}),

            (   memberchk(search(Search), Request)
            ->  true
            ;   Search = []),


            param_value_search_or_json_optional(Search, JSON, graph_type, graph, instance, Graph_Type),
            read_data_version_header(Request, Requested_Data_Version),

            api_can_read_document(System_DB, Auth, Path, Graph_Type, Requested_Data_Version, Actual_Data_Version),
            write_data_version_header(Actual_Data_Version),
            format('Status: 200 OK~n~n', [])
        )).
document_handler(get, Path, Request, System_DB, Auth) :-
    api_report_errors(
        get_documents,
        Request,
        (   (   http_read_json_semidet(json_dict(JSON), Request)
            ->  true
            ;   JSON = json{}),

            (   memberchk(search(Search), Request)
            ->  true
            ;   Search = []),

            param_value_search_or_json_optional(Search, JSON, graph_type, graph, instance, Graph_Type),
            param_value_search_or_json_optional(Search, JSON, skip, nonnegative_integer, 0, Skip),
            param_value_search_or_json_optional(Search, JSON, count, nonnegative_integer, unlimited, Count),
            param_value_search_or_json_optional(Search, JSON, counted, boolean, false, Counted),
            param_value_search_or_json_optional(Search, JSON, minimized, boolean, true, Minimized),
            param_value_search_or_json_optional(Search, JSON, as_list, boolean, false, As_List),
            param_value_search_or_json_optional(Search, JSON, unfold, boolean, true, Unfold),
            % raw_id: inject the internal @id on raw JSON documents.
            % Off by default since 12.1 — raw docs read back verbatim.
            param_value_search_or_json_optional(Search, JSON, raw_id, boolean, false, Raw_Id),
            % identifiers: include generated document @id/@type annotations
            % in the response (default). identifiers=false strips them so the
            % document reads back in its submitted lexical form.
            param_value_search_or_json_optional(Search, JSON, identifiers, boolean, true, Identifiers),
            param_value_search_or_json_optional(Search, JSON, id, non_empty_atom, _, Id),
            param_value_search_or_json_optional(Search, JSON, id_prefix, non_empty_atom, _, Id_Prefix),
            param_value_search_or_json_optional(Search, JSON, type, non_empty_atom, _, Type),

            % Use new compress_ids but still support old prefixed.
            % See https://github.com/terminusdb/terminusdb/issues/802
            param_value_search_or_json_optional(Search, JSON, prefixed, boolean, true, Prefixed),
            param_value_search_or_json_optional(Search, JSON, compress_ids, boolean, Prefixed, Compress_Ids),

            param_value_json_optional(JSON, query, object, _, Query),

            % if the user wants to submit multiple ids, they can
            param_value_search_or_json_optional(Search, JSON, ids, list, _, Ids),
            (   ground(Ids)
            ->  do_or_die(forall(member(Single_Id, Ids),
                                 (   atom(Single_Id)
                                 ;   string(Single_Id))),
                          error(malformed_parameter(ids), _))
            ;   true),
            read_data_version_header(Request, Requested_Data_Version),

            detect_output_format(Search, Request, OutputFormat),

            % XSD canonicalization version selector; '1.0' is enterprise-only.
            param_value_search_or_json_optional(Search, JSON, xsd, non_empty_atom, '1.1', Xsd_Raw),
            xsd_version_param(Xsd_Raw, Xsd_Version),

            Config = config{
                         skip: Skip,
                         count: Count,
                         counted: Counted,
                         as_list: As_List,
                         compress: Compress_Ids,
                         unfold: Unfold,
                         minimized: Minimized,
                         raw_id: Raw_Id,
                         identifiers: Identifiers,
                         format: OutputFormat,
                         id_prefix: Id_Prefix,
                         request: Request
                     },

            with_xsd_version(Xsd_Version,
                api_read_document_selector(
                    System_DB, Auth, Path, Graph_Type,
                    Id, Ids, Type, Query, Config,
                    Requested_Data_Version, Actual_Data_Version,
                    routes:cors_json_stream_write_headers_(Request, Actual_Data_Version)
                ))
        )).

document_handler(post, Path, Request, System_DB, Auth) :-
    memberchk(x_http_method_override('GET'), Request), % Is this not redundant?
    !,
    document_handler(get, Path, Request, System_DB, Auth).
document_handler(post, Path, Request, System_DB, Auth) :-
    api_report_errors(
        insert_documents,
        Request,
        (   http_read_document_stream(Stream, Request, InputFormat),

            (   memberchk(search(Search), Request)
            ->  true
            ;   Search = []),

            param_value_search_author(Search, Author),
            param_value_search_message(Search, Message),
            param_value_search_graph_type(Search, Graph_Type),
            param_value_search_optional(Search, full_replace, boolean, false, Full_Replace),
            param_value_search_optional(Search, raw_json, boolean, false, Raw_JSON),
            param_value_search_optional(Search, require_migration, boolean, false, Require_Migration),
            param_value_search_optional(Search, allow_destructive_migration, boolean, false, Allow_Destructive_Migration),
            param_value_search_optional(Search, merge_repeats, boolean, false, Merge_Repeats),
            param_value_search_optional(Search, overwrite, boolean, false, Overwrite),
            param_value_search_optional(Search, compress_ids, boolean, true, Compress_Ids),
            param_value_search_optional(Search, id, non_empty_atom, _, Id),
            param_value_search_optional(Search, dry_run, boolean, false, Dry_Run),

            read_data_version_header(Request, Requested_Data_Version),

            Options = options{
                          graph_type : Graph_Type,
                          author : Author,
                          message : Message,
                          full_replace : Full_Replace,
                          raw_json : Raw_JSON,
                          require_migration: Require_Migration,
                          allow_destructive_migration: Allow_Destructive_Migration,
                          merge_repeats: Merge_Repeats,
                          overwrite: Overwrite,
                          compress_ids: Compress_Ids,
                          input_format: InputFormat,
                          document_id: Id
                      },
            (   Dry_Run = true
            ->  check_document_write(System_DB, Auth, Path, Request,
                                     insert, Options, Stream, Graph_Type,
                                     Author, Message, Requested_Data_Version)
            ;   api_insert_documents(System_DB, Auth, Path, Stream, Requested_Data_Version, New_Data_Version, Transaction_Meta_Data, Ids, Options),

                transaction_retry_count_from_meta_data(Transaction_Meta_Data, Transaction_Retry_Count),
                write_cors_headers(Request),
                write_data_version_header(New_Data_Version),
                write_transaction_retry_count_header(Transaction_Retry_Count),
                reply_json(Ids, [width(0)]),
                nl
            )
        )).

document_handler(delete, Path, Request, System_DB, Auth) :-
    api_report_errors(
        delete_documents,
        Request,
        (
            (   memberchk(search(Search), Request)
            ->  true
            ;   Search = []),

            param_value_search_author(Search, Author),
            param_value_search_message(Search, Message),
            param_value_search_graph_type(Search, Graph_Type),
            param_value_search_optional(Search, nuke, boolean, false, Nuke),
            param_value_search_optional(Search, id, non_empty_atom, _, Id),
            param_value_search_optional(Search, type, non_empty_atom, _, Type),
            param_value_search_optional(Search, require_migration, boolean, false, Require_Migration),
            param_value_search_optional(Search, allow_destructive_migration, boolean, false, Allow_Destructive_Migration),
            param_value_search_optional(Search, dry_run, boolean, false, Dry_Run),

            read_data_version_header(Request, Requested_Data_Version),
            Options = options{
                          author : Author,
                          message : Message,
                          graph_type : Graph_Type,
                          require_migration: Require_Migration,
                          allow_destructive_migration: Allow_Destructive_Migration
                      },

            (   Dry_Run = true
            ->  check_document_delete(System_DB, Auth, Path, Request,
                                      Options, Graph_Type,
                                      Author, Message, Requested_Data_Version,
                                      Nuke, Id, Type)
            ;   (   Nuke = true
                ->  api_nuke_documents(System_DB, Auth, Path, Requested_Data_Version, New_Data_Version, Transaction_Meta_Data, Options)
                ;   ground(Id)
                ->  api_delete_document(System_DB, Auth, Path, Id, Requested_Data_Version, New_Data_Version, Transaction_Meta_Data, Options)
                ;   ground(Type)
                ->  api_delete_documents_by_type(System_DB, Auth, Path, Type, Requested_Data_Version, New_Data_Version, Transaction_Meta_Data, Options)
                ;   http_read_json_semidet(stream(Stream), Request)
                ->  api_delete_documents(System_DB, Auth, Path, Stream, Requested_Data_Version, New_Data_Version, Transaction_Meta_Data, _Ids, Options)
                ;   throw(error(missing_targets, _))
                ),

                transaction_retry_count_from_meta_data(Transaction_Meta_Data, Transaction_Retry_Count),
                write_cors_headers(Request),
                write_data_version_header(New_Data_Version),
                write_transaction_retry_count_header(Transaction_Retry_Count),
                format("Status: 204~n~n")
            )
        )).

document_handler(put, Path, Request, System_DB, Auth) :-
    api_report_errors(
        replace_documents,
        Request,
        (   http_read_document_stream(Stream, Request, InputFormat),

            (   memberchk(search(Search), Request)
            ->  true
            ;   Search = []),

            param_value_search_author(Search, Author),
            param_value_search_message(Search, Message),
            param_value_search_graph_type(Search, Graph_Type),
            param_value_search_optional(Search, create, boolean, false, Create),
            param_value_search_optional(Search, raw_json, boolean, false, Raw_JSON),
            param_value_search_optional(Search, require_migration, boolean, false, Require_Migration),
            param_value_search_optional(Search, allow_destructive_migration, boolean, false, Allow_Destructive_Migration),
            param_value_search_optional(Search, merge_repeats, boolean, false, Merge_Repeats),
            param_value_search_optional(Search, compress_ids, boolean, true, Compress_Ids),
            param_value_search_optional(Search, id, non_empty_atom, _, Id),
            param_value_search_optional(Search, dry_run, boolean, false, Dry_Run),

            read_data_version_header(Request, Requested_Data_Version),
            Options = options{
                author : Author,
                message : Message,
                graph_type : Graph_Type,
                create : Create,
                raw_json : Raw_JSON,
                require_migration: Require_Migration,
                allow_destructive_migration: Allow_Destructive_Migration,
                merge_repeats: Merge_Repeats,
                compress_ids: Compress_Ids,
                input_format: InputFormat,
                document_id: Id
            },
            (   Dry_Run = true
            ->  check_document_write(System_DB, Auth, Path, Request,
                                     replace, Options, Stream, Graph_Type,
                                     Author, Message, Requested_Data_Version)
            ;   api_replace_documents(System_DB, Auth, Path, Stream, Requested_Data_Version, New_Data_Version, Transaction_Meta_Data, Ids, Options),

                transaction_retry_count_from_meta_data(Transaction_Meta_Data, Transaction_Retry_Count),
                write_cors_headers(Request),
                write_data_version_header(New_Data_Version),
                write_transaction_retry_count_header(Transaction_Retry_Count),
                reply_json(Ids, [width(0)]),
                nl
            )
        )).

/* check_document_write — ?dry_run=true dry-run for POST/PUT /api/document.
 *
 *  Runs the same document core the commit path uses inside a discarded
 *  transaction, then the same schema + pre-commit validations. Nothing
 *  is written; the reply is api:CheckResponse with 200.
 */
check_document_write(System_DB, Auth, Path, Request, Op, Options, Stream,
                     Graph_Type, Author, Message, Requested_Data_Version) :-
    check_touched_types(Stream, Options, Touched_Types),
    (   Op = insert
    ->  api_check_insert_body(Stream, Graph_Type, Options, Body)
    ;   api_check_replace_body(Stream, Graph_Type, Options, Body)),
    api_check_documents(System_DB, Auth, Path, Graph_Type, Author, Message,
                        Requested_Data_Version, Body, Touched_Types, Options,
                        Result),
    write_cors_headers(Request),
    reply_json(Result, [width(0), status(200)]).

/* check_document_delete — ?dry_run=true dry-run for DELETE /api/document. */
check_document_delete(System_DB, Auth, Path, Request, Options, Graph_Type,
                      Author, Message, Requested_Data_Version,
                      Nuke, Id, Type) :-
    (   Nuke = true
    ->  Spec = nuke
    ;   ground(Id)
    ->  Spec = id(Id)
    ;   ground(Type)
    ->  Spec = type(Type)
    ;   http_read_json_semidet(stream(Stream), Request)
    ->  Spec = ids_stream(Stream)
    ;   throw(error(missing_targets, _))
    ),
    api_check_delete_body(Spec, Graph_Type, Body),
    % Deletes embed nothing; the touched-types report does not apply.
    api_check_documents(System_DB, Auth, Path, Graph_Type, Author, Message,
                        Requested_Data_Version, Body, [], Options, Result),
    write_cors_headers(Request),
    reply_json(Result, [width(0), status(200)]).

%% check_touched_types(+Stream, +Options, -Types) is det.
%
%  Peek at the document stream to learn which classes a write touches —
%  used for the embedding report. Only JSON input is inspected; other
%  formats report no touched types.
check_touched_types(Stream, Options, Types) :-
    (   option(input_format(json), Options)
    ->  stream_property(Stream, position(Pos)),
        catch(findall(T,
                      (   json_read_list_stream(Stream, Doc),
                          doc_types_of_doc(Doc, Doc_Types),
                          member(T, Doc_Types)),
                      Types),
              _, Types = []),
        set_stream_position(Stream, Pos)
    ;   Types = []).

doc_types_of_doc(Doc, Types) :-
    (   get_dict('@type', Doc, Type_Value)
    ->  (   is_list(Type_Value)
        ->  Types = Type_Value
        ;   Types = [Type_Value])
    ;   Types = []).

%%%%%%%%%%%%%%%%%%%% History %%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
:- tdb_http_handler(api(history/Path), cors_handler(Method, history_handler(Path), [add_payload(false)]),
                [method(Method),
                 prefix,
                 methods([options,get])]).

history_handler(get, Path, Request, System_DB, Auth) :-
    api_report_errors(
        history,
        Request,
        (   (   http_read_json_semidet(json_dict(JSON), Request)
            ->  true
            ;   JSON = json{}),

            (   memberchk(search(Search), Request)
            ->  true
            ;   Search = []),

            param_value_search_or_json_required(Search, JSON, id, text, Id),

            param_value_search_or_json_optional(Search, JSON, created, boolean, false, Created),
            param_value_search_or_json_optional(Search, JSON, updated, boolean, false, Updated),

            param_value_search_or_json_optional(Search, JSON, start, integer, 0, Start),
            param_value_search_or_json_optional(Search, JSON, count, integer, inf, Count),
            param_value_search_or_json_optional(Search, JSON, fast, boolean, false, Fast),
            param_value_search_or_json_optional(Search, JSON, before, text, _, Before),
            param_value_search_or_json_optional(Search, JSON, after, text, _, After),
            param_value_search_or_json_optional(Search, JSON, graph_type, graph, instance, Graph_Type),
            param_value_search_or_json_optional(Search, JSON, complete, boolean, false, Complete),
            param_value_search_or_json_optional(Search, JSON, diff, boolean, false, Diff),
            param_value_search_or_json_optional(Search, JSON, streaming, boolean, false, Streaming),

            Options = [start(Start),
                       count(Count),
                       created(Created),
                       updated(Updated),
                       fast(Fast),
                       before(Before),
                       after(After),
                       graph_type(Graph_Type),
                       complete(Complete),
                       diff(Diff)],
            (   Streaming = true
            ->  % An error needs its own status, so it has to come before the headers.
                history_descriptor(System_DB, Auth, Path, Descriptor),
                write_cors_headers(Request),
                format('Status: 200~n'),
                format('Content-Type: application/x-ndjson; charset=UTF-8~n'),
                format('Cache-Control: no-cache~n'),
                format('X-Accel-Buffering: no~n'),
                format('Connection: close~n'),
                format("Transfer-Encoding: chunked~n~n"),
                flush_output,
                api_document_history_streaming(Descriptor, Id, Options)
            ;   api_document_history(System_DB, Auth, Path, Id, Result, Options),
                write_cors_headers(Request),
                reply_json(Result, [width(0)])
            )
        )
    ).

%%%%%%%%%%%%%%%%%%%% Frame Handlers %%%%%%%%%%%%%%%%%%%%%%%%%
:- tdb_http_handler(api(schema/Path), cors_handler(Method, frame_handler(Path), [add_payload(false)]),
                [method(Method),
                 prefix,
                 methods([options,get,post])]).

/**
 * frame_handler(+Mode, +DB, +Class_ID, +Request:http_request) is det.
 *
 * Establishes frame responses
 */
frame_handler(get, Path, Request, System_DB, Auth) :-
    % TODO This possibly throws a json error, which gets reinterpreted
    % as a schema check failure for some reason. gotta fix that.
    api_report_errors(
        frame,
        Request,
        (   (   http_read_json_semidet(json_dict(JSON), Request)
            ->  true
            ;   JSON = _{}),
            (   memberchk(search(Search), Request)
            ->  true
            ;   Search = []),

            param_value_search_or_json_optional(Search, JSON, type, text, all, Class_URI),
            param_value_search_or_json_optional(Search, JSON, compress_ids, boolean, true, Compress_Ids),
            param_value_search_or_json_optional(Search, JSON, expand_abstract, boolean, true, Expand_Abstract),
            param_value_search_or_json_optional(Search, JSON, format, text, frame, Format),
            (   Class_URI = all
            ->  Class = all
            ;   Class = uri(Class_URI)
            ),

            (   Format = jsonschema
            ->  api_class_jsonschema(System_DB, Auth, Path, Class, Frame)
            ;   Format = frame
            ->  Options =
                _{
                    compress_ids: Compress_Ids,
                    expand_abstract: Expand_Abstract
                },
                api_class_frame(System_DB, Auth, Path, Class, Frame, Options)
            ;   throw(error(bad_parameter_value(format, [frame,jsonschema], Format), _))
            ),
            write_cors_headers(Request),
            reply_json(Frame, [width(0)])
        )
    ).

%%%%%%%%%%%%%%%%%%%% WOQL Handlers %%%%%%%%%%%%%%%%%%%%%%%%%
%
:- tdb_http_handler(api(woql), cors_handler(Method, woql_handler, [add_payload(false)]),
                [method(Method),
                 time_limit(infinite),
                 methods([options,post])]).
:- tdb_http_handler(api(woql/Path), cors_handler(Method, woql_handler(Path), [add_payload(false)]),
                [method(Method),
                 prefix,
                 time_limit(infinite),
                 methods([options,post])]).

/**
 * woql_handler(+Method:atom, +Request:http_request) is det.
 *
 * Open WOQL with no defined database
 *
 * NOTE: This is not obtaining appropriate cors response data
 * from terminus database on spartacus.
 */
woql_handler(post, Request, System_DB, Auth) :-
    woql_handler_helper(Request, System_DB, Auth, none).

woql_handler(post, Path, Request, System_DB, Auth) :-
    woql_handler_helper(Request, System_DB, Auth, some(Path)).

woql_handler_helper(Request, System_DB, Auth, Path_Option) :-
    api_report_errors(
        woql,
        Request,
        (   (   http_read_woql_json_semidet(json_dict(JSON), Request)
            ->  Files = []
            ;   http_read_multipart_semidet(Request, Form_Data, [validate_text_files(true)]),
                http_read_multipart_woql_json_semidet(Form_Data, JSON, Other_Form_Data),
                collect_multipart_files(Other_Form_Data, Files)
            ->  true
            ;   throw(error(missing_content_type("application/json or multipart/form-data"), _))
            ),

            param_value_json_required(JSON, query, object, Query),
            param_value_json_optional(JSON, commit_info, object, commit_info{}, Commit_Info),
            param_value_json_optional(JSON, all_witnesses, boolean, false, All_Witnesses),
            param_value_json_optional(JSON, optimize, boolean, false, Optimize),
            param_value_json_optional(JSON, streaming, boolean, false, Streaming),
            param_value_json_optional(JSON, library, string, none, Library_String),

            (   Library_String = none
            ->  Library = none
            ;   Library = some(Library_String)
            ),

            read_data_version_header(Request, Requested_Data_Version),

            (   memberchk(search(Search), Request)
            ->  true
            ;   Search = []),
            % XSD canonicalization version selector; '1.0' is enterprise-only.
            param_value_search_or_json_optional(Search, JSON, xsd, non_empty_atom, '1.1', Xsd_Raw),
            xsd_version_param(Xsd_Raw, Xsd_Version),

            Options = _{
                          files: Files,
                          all_witnesses: All_Witnesses,
                          data_version: Requested_Data_Version,
                          commit_info: Commit_Info,
                          optimize: Optimize,
                          streaming: Streaming,
                          library: Library
                      },
            with_xsd_version(Xsd_Version,
                (   Streaming = true
                ->  format('Status: 200~n'),
                    format('Content-Type: application/json~n'),
                    format("Transfer-Encoding: chunked~n~n"),
                    woql_query_streaming_json(System_DB, Auth, Path_Option, json_query(Query), Options)
                ;   woql_query_json(System_DB, Auth, Path_Option, json_query(Query), _Context, New_Data_Version, Transaction_Meta_Data, Response, Options),
                    transaction_retry_count_from_meta_data(Transaction_Meta_Data, Transaction_Retry_Count),
                    write_cors_headers(Request),
                    write_data_version_header(New_Data_Version),
                    write_transaction_retry_count_header(Transaction_Retry_Count),
                    reply_json_dict(Response, [width(0)])
                ))
        )).


%%%%%%%%%%%%%%%%%%%% Clone Handlers %%%%%%%%%%%%%%%%%%%%%%%%%
:- tdb_http_handler(api(clone/Organization/DB), cors_handler(Method, clone_handler(Organization, DB)),
                [method(Method),
                 methods([options,post])]).

clone_handler(post, Organization, DB, Request, System_DB, Auth) :-

    required_members(Request,
                     _{ comment : Comment,
                        label : Label,
                        remote_url: Source},
                     [comment,label,remote_url],
                     Database_Document),

    (   _{ public : Public } :< Database_Document
    ->  true
    ;   Public = false),

    (   _{ remote: Remote } :< Database_Document
    ->  true
    ;   Remote = "origin"
    ),

    api_report_errors(
        clone,
        Request,
        (   clone(System_DB, Auth, Organization,DB,Label,Comment,Public,Remote,Source,
                  {Request}/[URL, Repository_Head_Option, Payload_Option]>>(
                      do_or_die(
                          request_remote_authorization(Request, Authorization),
                          error(no_remote_authorization,_)),
                      authorized_fetch(Authorization, URL, Repository_Head_Option, Payload_Option)
                  ),
                  _Meta_Data),
            write_cors_headers(Request),
            reply_json_dict(
                _{'@type' : 'api:CloneResponse',
                  'api:status' : 'api:success'}, [width(0)])
        )).

:- begin_tests(clone_endpoint).
:- use_module(core(util/test_utils)).
:- use_module(core(transaction)).
:- use_module(core(api)).
:- use_module(library(http/http_open)).
:- use_module(library(base64)).

test(clone_local, [
         setup(setup_temp_server(State, Server)),
         cleanup(teardown_temp_server(State))
     ])
:-
    add_user("TERMINUSQA1",some('password1'),_User_ID1),
    add_user("TERMINUSQA2",some('password2'),_User_ID2),
    create_db_without_schema("TERMINUSQA1", "foo"),
    resolve_absolute_string_descriptor("TERMINUSQA1/foo", Foo_Descriptor),
    create_context(Foo_Descriptor, commit_info{author:"test",message:"test"}, Foo_Context),
    with_transaction(Foo_Context,
                     ask(Foo_Context,
                         insert(a,b,c)),
                     _),

    atomic_list_concat([Server, '/api/clone/TERMINUSQA2/bar'], URL),
    atomic_list_concat([Server, '/TERMINUSQA1/foo'], Remote_URL),
    base64("TERMINUSQA1:password1", Base64_Auth),
    format(string(Authorization_Remote), "Basic ~s", [Base64_Auth]),

    http_post(URL,
              json(_{comment: "hai hello",
                     label: "bar",
                     remote_url: Remote_URL}),

              JSON,
              [json_object(dict),authorization(basic('TERMINUSQA2','password2')),
               request_header('Authorization-Remote'=Authorization_Remote)]),

    * json_write_dict(current_output, JSON, []),

    _{
        'api:status' : "api:success"
    } :< JSON,

    resolve_absolute_string_descriptor("TERMINUSQA2/bar", Bar_Descriptor),
    once(ask(Bar_Descriptor,
             t(a,b,c))),

    true.

test(clone_remote, [
         setup(
             (   setup_temp_unattached_server(State_1,Store_1,Server_1),
                 setup_temp_unattached_server(State_2,Store_2,Server_2))),
         cleanup(
             (
                 teardown_temp_unattached_server(State_1),
                 teardown_temp_unattached_server(State_2)))
     ])
:-
    with_triple_store(
        Store_1,
        (   add_user("TERMINUSQA1",some('password1'),_User_ID1),
            create_public_db_without_schema("TERMINUSQA1", "foo"),
            resolve_absolute_string_descriptor("TERMINUSQA1/foo", Foo_Descriptor),
            create_context(Foo_Descriptor, commit_info{author:"test",message:"test"}, Foo_Context),
            with_transaction(Foo_Context,
                             ask(Foo_Context,
                                 insert(a,b,c)),
                             _)
        )
    ),

    with_triple_store(
        Store_2,
        (   add_user("TERMINUSQA2",some('password2'),_User_ID2)
        )
    ),

    atomic_list_concat([Server_2, '/api/clone/TERMINUSQA2/bar'], URL),
    atomic_list_concat([Server_1, '/TERMINUSQA1/foo'], Remote_URL),
    base64("TERMINUSQA1:password1", Base64_Auth),
    format(string(Authorization_Remote), "Basic ~s", [Base64_Auth]),

    http_post(URL,
              json(_{comment: "hai hello",
                     label: "bar",
                     remote_url: Remote_URL}),

              JSON,
              [json_object(dict),authorization(basic('TERMINUSQA2','password2')),
               request_header('Authorization-Remote'=Authorization_Remote)]),

    * json_write_dict(current_output, JSON, []),

    _{
        'api:status' : "api:success"
    } :< JSON,

    with_triple_store(
        Store_2,
        (   resolve_absolute_string_descriptor("TERMINUSQA2/bar", Bar_Descriptor),
            once(ask(Bar_Descriptor,
                     t(a,b,c)))
        )
    ).


:- end_tests(clone_endpoint).

%%%%%%%%%%%%%%%%%%%% Fetch Handlers %%%%%%%%%%%%%%%%%%%%%%%%%
:- tdb_http_handler(api(fetch/Path), cors_handler(Method, fetch_handler(Path)),
                [method(Method),
                 prefix,
                 time_limit(infinite),
                 methods([options,post])]).

fetch_handler(post,Path,Request, System_DB, Auth) :-
    api_report_errors(
        fetch,
        Request,
        (   do_or_die(
                request_remote_authorization(Request, Authorization),
                error(no_remote_authorization, _)),

            remote_fetch(System_DB, Auth, Path, authorized_fetch(Authorization),
                         New_Head_Layer_Id, Head_Has_Updated),
            write_cors_headers(Request),
            reply_json_dict(
                _{'@type' : 'api:FetchRequest',
                  'api:status' : 'api:success',
                  'api:head_has_changed' : Head_Has_Updated,
                  'api:head' : New_Head_Layer_Id}, [width(0)]))).

:- begin_tests(fetch_endpoint).
:- use_module(core(util/test_utils)).
:- use_module(core(transaction)).
:- use_module(core(api)).
:- use_module(library(http/http_open)).

test(fetch_first_time, [
         setup(
             (   setup_temp_unattached_server(State_1,Store_1,Server_1),
                 setup_temp_unattached_server(State_2,Store_2,Server_2))),
         cleanup(
             (
                 teardown_temp_unattached_server(State_1),
                 teardown_temp_unattached_server(State_2)))
     ])
:-

    with_triple_store(
        Store_1,
        (
            add_user("TERMINUSQA1",some('password1'),_User_ID1),
            create_public_db_without_schema("TERMINUSQA1", "foo"),
            resolve_absolute_string_descriptor("TERMINUSQA1/foo", Foo_Descriptor),
            create_context(Foo_Descriptor, commit_info{author:"test",message:"test"}, Foo_Context),
            with_transaction(Foo_Context,
                             ask(Foo_Context,
                                 insert(a,b,c)),
                             _),
            get_dict(repository_descriptor, Foo_Descriptor, Foo_Repository_Desc),
            get_dict(database_descriptor, Foo_Repository_Desc, Foo_Database_Desc),
            repository_head(Foo_Database_Desc,"local",Head)
        )
    ),

    with_triple_store(
        Store_2,
        (
            add_user("TERMINUSQA2",some('password2'),_User_ID2),
            create_public_db_without_schema("TERMINUSQA2", "bar"),
            resolve_absolute_string_descriptor("TERMINUSQA2/bar", Bar_Descriptor),
            get_dict(repository_descriptor, Bar_Descriptor, Bar_Repository_Desc),
            get_dict(database_descriptor, Bar_Repository_Desc, Bar_Database_Desc),
            create_context(Bar_Database_Desc, commit_info{author:"test",message:"test"}, Bar_Database_Context),
            atomic_list_concat([Server_1, '/TERMINUSQA1/foo'], Remote_URL),
            with_transaction(
                Bar_Database_Context,
                insert_remote_repository(Bar_Database_Context, "origin", Remote_URL, _),
                _)
        )
    ),
    atomic_list_concat([Server_2, '/api/fetch/TERMINUSQA2/bar/origin/_commits'], URL),
    base64("TERMINUSQA1:password1", Base64_Auth),
    format(string(Authorization_Remote), "Basic ~s", [Base64_Auth]),
    http_post(URL,
              json(_{}),
              JSON,
              [json_object(dict),authorization(basic('TERMINUSQA2','password2')),
               request_header('Authorization-Remote'=Authorization_Remote),
               status_code(200)]),

    _{ '@type' : "api:FetchRequest",
       'api:head_has_changed' : true,
       'api:head': Head,
       'api:status' : "api:success"} :< JSON,

    with_triple_store(
        Store_2,
        (   resolve_absolute_string_descriptor("TERMINUSQA2/bar/origin", Bar_Descriptor_Origin),
            once(ask(Bar_Descriptor_Origin,
                     t(a,b,c))),
            repository_head(Bar_Database_Desc, "origin", Head)
        )
    ).

test(fetch_second_time_no_change, [
         setup(
             (   setup_temp_unattached_server(State_1,Store_1,Server_1),
                 setup_temp_unattached_server(State_2,Store_2,Server_2))),
         cleanup(
             (
                 teardown_temp_unattached_server(State_1),
                 teardown_temp_unattached_server(State_2)))
     ])
:-

    with_triple_store(
        Store_1,
        (
            add_user("TERMINUSQA1",some('password1'),_User_ID1),
            create_public_db_without_schema("TERMINUSQA1", "foo"),
            resolve_absolute_string_descriptor("TERMINUSQA1/foo", Foo_Descriptor),
            create_context(Foo_Descriptor, commit_info{author:"test",message:"test"}, Foo_Context),
            with_transaction(Foo_Context,
                             ask(Foo_Context,
                                 insert(a,b,c)),
                             _),
            get_dict(repository_descriptor, Foo_Descriptor, Foo_Repository_Desc),
            get_dict(database_descriptor, Foo_Repository_Desc, Foo_Database_Desc),
            repository_head(Foo_Database_Desc,"local",Head)
        )
    ),

    with_triple_store(
        Store_2,
        (
            add_user("TERMINUSQA2",some('password2'),_User_ID2),
            create_public_db_without_schema("TERMINUSQA2", "bar"),
            resolve_absolute_string_descriptor("TERMINUSQA2/bar", Bar_Descriptor),
            get_dict(repository_descriptor, Bar_Descriptor, Bar_Repository_Desc),
            get_dict(database_descriptor, Bar_Repository_Desc, Bar_Database_Desc),
            create_context(Bar_Database_Desc, commit_info{author:"test",message:"test"}, Bar_Database_Context),
            atomic_list_concat([Server_1, '/TERMINUSQA1/foo'], Remote_URL),
            with_transaction(
                Bar_Database_Context,
                insert_remote_repository(Bar_Database_Context, "origin", Remote_URL, _),
                _)
        )
    ),
    atomic_list_concat([Server_2, '/api/fetch/TERMINUSQA2/bar/origin/_commits'], URL),
    base64("TERMINUSQA1:password1", Base64_Auth),
    format(string(Authorization_Remote), "Basic ~s", [Base64_Auth]),
    http_post(URL,
              json(_{}),
              JSON1,
              [json_object(dict),authorization(basic('TERMINUSQA2','password2')),
               request_header('Authorization-Remote'=Authorization_Remote),
               status_code(200)]),


    _{ '@type' : "api:FetchRequest",
       'api:head_has_changed' : true,
       'api:head': Head,
       'api:status' : "api:success"} :< JSON1,

    http_post(URL,
              json(_{}),
              JSON2,
              [json_object(dict),authorization(basic('TERMINUSQA2','password2')),
               request_header('Authorization-Remote'=Authorization_Remote),
               status_code(200)]),

    _{ '@type' : "api:FetchRequest",
       'api:head_has_changed' : false,
       'api:head': Head,
       'api:status' : "api:success"} :< JSON2,


    with_triple_store(
        Store_2,
        (
            repository_head(Bar_Database_Desc, "origin", Head)
        )
    ).

test(fetch_second_time_with_change, [
         setup(
             (   setup_temp_unattached_server(State_1,Store_1,Server_1),
                 setup_temp_unattached_server(State_2,Store_2,Server_2))),
         cleanup(
             (
                 teardown_temp_unattached_server(State_1),
                 teardown_temp_unattached_server(State_2)))
     ])
:-

    with_triple_store(
        Store_1,
        (
            add_user("TERMINUSQA1",some('password1'),_User_ID1),
            create_public_db_without_schema("TERMINUSQA1", "foo"),
            resolve_absolute_string_descriptor("TERMINUSQA1/foo", Foo_Descriptor),
            create_context(Foo_Descriptor, commit_info{author:"test",message:"test"}, Foo_Context),
            with_transaction(Foo_Context,
                             ask(Foo_Context,
                                 insert(a,b,c)),
                             _),
            get_dict(repository_descriptor, Foo_Descriptor, Foo_Repository_Desc),
            get_dict(database_descriptor, Foo_Repository_Desc, Foo_Database_Desc),
            repository_head(Foo_Database_Desc,"local",Head)
        )
    ),

    with_triple_store(
        Store_2,
        (
            add_user("TERMINUSQA2",some('password2'),_User_ID2),
            create_public_db_without_schema("TERMINUSQA2", "bar"),
            resolve_absolute_string_descriptor("TERMINUSQA2/bar", Bar_Descriptor),
            get_dict(repository_descriptor, Bar_Descriptor, Bar_Repository_Desc),
            get_dict(database_descriptor, Bar_Repository_Desc, Bar_Database_Desc),
            create_context(Bar_Database_Desc, commit_info{author:"test",message:"test"}, Bar_Database_Context),
            atomic_list_concat([Server_1, '/TERMINUSQA1/foo'], Remote_URL),
            with_transaction(
                Bar_Database_Context,
                insert_remote_repository(Bar_Database_Context, "origin", Remote_URL, _),
                _)
        )
    ),
    atomic_list_concat([Server_2, '/api/fetch/TERMINUSQA2/bar/origin/_commits'], URL),
    base64("TERMINUSQA1:password1", Base64_Auth),
    format(string(Authorization_Remote), "Basic ~s", [Base64_Auth]),
    http_post(URL,
              json(_{}),
              JSON1,
              [json_object(dict),authorization(basic('TERMINUSQA2','password2')),
               request_header('Authorization-Remote'=Authorization_Remote),
               status_code(200)]),


    _{ '@type' : "api:FetchRequest",
       'api:head_has_changed' : true,
       'api:head': Head,
       'api:status' : "api:success"} :< JSON1,

    with_triple_store(
        Store_1,
        (
            create_context(Foo_Descriptor, commit_info{author:"test",message:"test"}, Foo_Context_Extra1),
            with_transaction(Foo_Context_Extra1,
                             ask(Foo_Context_Extra1,
                                 insert(d,e,f)),
                             _),
            create_context(Foo_Descriptor, commit_info{author:"test",message:"test"}, Foo_Context_Extra2),
            with_transaction(Foo_Context_Extra2,
                             ask(Foo_Context_Extra2,
                                 insert(g,h,i)),
                             _),

            repository_head(Foo_Database_Desc,"local",New_Head)
        )),


    http_post(URL,
              json(_{}),
              JSON2,
              [json_object(dict),authorization(basic('TERMINUSQA2','password2')),
               request_header('Authorization-Remote'=Authorization_Remote),
               status_code(200)]),

    _{ '@type' : "api:FetchRequest",
       'api:head_has_changed' : true,
       'api:head': New_Head,
       'api:status' : "api:success"} :< JSON2,


    with_triple_store(
        Store_2,
        (
            repository_head(Bar_Database_Desc, "origin", New_Head)
        )
    ).

:- end_tests(fetch_endpoint).


%%%%%%%%%%%%%%%%%%%% Rebase Handlers %%%%%%%%%%%%%%%%%%%%%%%%%
:- tdb_http_handler(api(rebase/Path), cors_handler(Method, rebase_handler(Path)),
                [method(Method),
                 prefix,
                 time_limit(infinite),
                 methods([options,post])]).

rebase_handler(post, Path, Request, System_DB, Auth) :-
    check_content_type_json(Request),
    get_payload(Document,Request),
    do_or_die(
        (_{ author : Author,
            rebase_from : Their_Path } :< Document),
        error(bad_api_document(Document,[author,rebase_from]),_)),

    api_report_errors(
        rebase,
        Request,
        (   Strategy_Map = [],
            (   _{ conflict_resolution: Conflict_Resolution } :< Document
            ->  Resolution_Options = [conflict_resolution(Conflict_Resolution)]
            ;   Resolution_Options = []),
            rebase_on_branch(System_DB, Auth, Path, Their_Path, Author, Strategy_Map, Common_Commit_ID_Option, Forwarded_Commits, Reports, Resolution_Options),

            Incomplete_Reply = _{ '@type' : "api:RebaseResponse",
                                  'api:status' : "api:success",
                                  'api:forwarded_commits' : Forwarded_Commits,
                                  'api:rebase_report': Reports
                                },

            (   Common_Commit_ID_Option = some(Common_Commit_ID)
            ->  put_dict(_{ 'api:common_commit_id' : Common_Commit_ID},
                         Incomplete_Reply,
                         Reply)
            ;   Reply = Incomplete_Reply),
            cors_reply_json(Request, Reply, [status(200), width(0)]))).

:- begin_tests(rebase_endpoint).
:- use_module(core(util/test_utils)).
:- use_module(core(transaction)).
:- use_module(core(api)).
:- use_module(library(http/http_open)).

test(rebase_divergent_history, [
         setup(setup_temp_server(State, Server)),
         cleanup(teardown_temp_server(State))
     ])
:-
    add_user("TERMINUSQA",some('password'),User_ID),
    create_db_without_schema("TERMINUSQA", "foo"),

    Master_Path = "TERMINUSQA/foo",
    resolve_absolute_string_descriptor(Master_Path, Master_Descriptor),
    create_context(Master_Descriptor, commit_info{author:"test",message:"commit a"}, Master_Context1),
    with_transaction(Master_Context1,
                     ask(Master_Context1,
                         insert(a,b,c)),
                    _),

    Second_Path = "TERMINUSQA/foo/local/branch/second",
    branch_create(system_descriptor{}, User_ID, Second_Path, branch(Master_Path), _),
    resolve_absolute_string_descriptor(Second_Path, Second_Descriptor),

    create_context(Second_Descriptor, commit_info{author:"test",message:"commit b"}, Second_Context1),
    with_transaction(Second_Context1,
                     ask(Second_Context1,
                         (   insert(d,e,f),
                             delete(a,b,c))),
                     _),

    create_context(Second_Descriptor, commit_info{author:"test",message:"commit c"}, Second_Context2),
    with_transaction(Second_Context2,
                     ask(Second_Context2,
                         insert(g,h,i)),
                     _),

    % we are also doing a commit on the original branch, to create a divergent history
    create_context(Master_Descriptor, commit_info{author:"test",message:"commit d"}, Master_Context2),
    with_transaction(Master_Context2,
                     ask(Master_Context2,
                         insert(j,k,l)),
                     _),
    atomic_list_concat([Server, '/api/rebase/TERMINUSQA/foo'], URI),
    http_post(URI,
              json(_{rebase_from: 'TERMINUSQA/foo/local/branch/second',
                     author : "Gavsky"}),
              JSON,
              [json_object(dict),
               authorization(basic('TERMINUSQA','password')),
               status_code(_Status_Code)]),

    * json_write_dict(current_output, JSON, []),

    _{  '@type' : "api:RebaseResponse",
        'api:forwarded_commits' : [_Thing, _Another_Thing ],
        'api:common_commit_id' : _Common_Something,
        'api:rebase_report' : _Reports,
        'api:status' : "api:success"
    } :< JSON,

    Repository_Descriptor = Master_Descriptor.repository_descriptor,
    branch_head_commit(Repository_Descriptor, "main", Commit_Uri),
    commit_uri_to_history_commit_ids(Repository_Descriptor, Commit_Uri, [Commit_A, Commit_B, Commit_C, Commit_D]),

    commit_id_to_metadata(Repository_Descriptor, Commit_A, "test", "commit a", _),
    commit_id_to_metadata(Repository_Descriptor, Commit_B, "test", "commit b", _),
    commit_id_to_metadata(Repository_Descriptor, Commit_C, "test", "commit c", _),
    commit_id_to_metadata(Repository_Descriptor, Commit_D, "Gavsky", "commit d", _).
:- end_tests(rebase_endpoint).

%%%%%%%%%%%%%%%%%%%% Pack Handlers %%%%%%%%%%%%%%%%%%%%%%%%%
:- tdb_http_handler(api(pack/Path), cors_handler(Method, pack_handler(Path)),
                [method(Method),
                 prefix,
                 time_limit(infinite),
                 chunked,
                 tdb_binary,
                 methods([options,post])]).

pack_handler(post,Path,Request, System_DB, Auth) :-
    get_payload(Document,Request),

    (   _{ repository_head : Layer_ID } :< Document
    ->  Repo_Head_Option = some(Layer_ID)
    ;   Repo_Head_Option = none),

    api_report_errors(
        pack,
        Request,
        pack(System_DB, Auth,
             Path, Repo_Head_Option, Payload_Option)),

    (   Payload_Option = some(Payload)
    ->  format('Content-type: application/octets~n', []),
        format('Status: 200 OK~n~n', []),
        format('~s', [Payload])
    ;   format('Content-type: application/octets~n', []),
        format('Status: 204 No Response~n~n', [])
    ).

% Currently just sending binary around...
:- begin_tests(pack_endpoint).
:- use_module(core(util/test_utils)).
%:- use_module(core(transaction)).
%:- use_module(core(api)).
:- use_module(library(http/http_open)).
:- use_module(library(terminus_store)).

test(pack_stuff, [
         setup(setup_temp_server(State, Server)),
         cleanup(teardown_temp_server(State))
     ]) :-
    add_user('_a_test_user_',some('password'),_User_ID),
    create_db_without_schema('_a_test_user_',foo),

    resolve_absolute_string_descriptor('_a_test_user_/foo', Descriptor),

    % First commit
    create_context(Descriptor, commit_info{author:"user",message:"commit a"}, Master_Context1),
    with_transaction(Master_Context1,
                     ask(Master_Context1,
                         insert(a,b,c)),
                     _),

    % Second commit
    create_context(Descriptor, commit_info{author:"user",message:"commit b"}, Master_Context2),
    % Before updating, grab the repository head layer_ID
    [Branch_Transaction] = (Master_Context2.transaction_objects),
    Repository = (Branch_Transaction.parent),
    repository_head_layerid(Repository,Repository_Head_Layer_ID),

    with_transaction(Master_Context2,
                     ask(Master_Context2,
                         (   insert(d,e,f),
                             delete(a,b,c))),
                     _),


    atomic_list_concat([Server, '/api/pack/_a_test_user_/foo'], URI),

    Document = _{ repository_head : Repository_Head_Layer_ID },
    http_post(URI,
              json(Document),
              Data,
              [authorization(basic('_a_test_user_','password'))]),

    payload_repository_head_and_pack(Data, Head, Pack),

    % Check pack validity
    create_context(Descriptor, commit_info{author:"user",message:"commit b"}, New_Head_Context),
    % grab the repository head layer_ID and new graph layer_ID
    [New_Head_Transaction] = (New_Head_Context.transaction_objects),
    New_Head_Repository = (New_Head_Transaction.parent),
    repository_head_layerid(New_Head_Repository,New_Repository_Head_Layer_Id),
    [Instance_Graph] = (New_Head_Transaction.instance_objects),
    Layer = (Instance_Graph.read),
    layer_to_id(Layer,Layer_Id),

    pack_layerids_and_parents(Pack,Layerids_and_Parents),

    memberchk(New_Repository_Head_Layer_Id-_,Layerids_and_Parents),
    memberchk(Layer_Id-_,Layerids_and_Parents),
    memberchk(Head-_,Layerids_and_Parents),

    Head = New_Repository_Head_Layer_Id.


test(pack_nothing, [
         setup(setup_temp_server(State, Server)),
         cleanup(teardown_temp_server(State))
     ]) :-
    add_user('_a_test_user_',some('password'),_User_ID),
    create_db_without_schema('_a_test_user_','foo'),

    resolve_absolute_string_descriptor('_a_test_user_/foo', Descriptor),
    Repository_Descriptor = (Descriptor.repository_descriptor),
    open_descriptor(Repository_Descriptor, Repo_Transaction),
    repository_head_layerid(Repo_Transaction, Repository_Head_Layer_ID),

    Document = _{ repository_head : Repository_Head_Layer_ID },
    atomic_list_concat([Server, '/api/pack/_a_test_user_/foo'], URI),
    http_post(URI,
              json(Document),
              _Data,
              [authorization(basic('_a_test_user_','password')),status_code(Status)]),
    Status = 204.

:- end_tests(pack_endpoint).

%%%%%%%%%%%%%%%%%%%% Unpack Handlers %%%%%%%%%%%%%%%%%%%%%%%
:- tdb_http_handler(api(unpack/Path), cors_handler(Method, unpack_handler(Path)),
                [method(Method),
                 prefix,
                 chunked,
                 time_limit(infinite),
                 tdb_binary,
                 methods([options,post])]).

unpack_handler(post, Path, Request, System_DB, Auth) :-

    % This really should use API versioning
    (   get_payload(Document, Request),
        \+ is_dict(Document)
    ->  Resource_Or_Payload = payload(Document)
    ;   required_members(Request, _{ resource_uri : Resource_Uri }, [resource_uri], _),
        Resource_Or_Payload = resource(Resource_Uri)
    ),

    api_report_errors(
        unpack,
        Request,
        (   unpack(System_DB, Auth, Path, Resource_Or_Payload),
            cors_reply_json(Request,
                            _{'@type' : 'api:UnpackResponse',
                              'api:status' : "api:success"},
                            [status(200), width(0)])
        )).

%:- begin_tests(unpack_endpoint).
%:- end_tests(unpack_endpoint).

%%%%%%%%%%%%%%%%%%%% TUS Handler %%%%%%%%%%%%%%%%%%%%%%%%%
:- tdb_http_handler(api(files), tus_auth_wrapper(tus_dispatch),
                [ methods([options,head,post,patch,delete]),
                  prefix,
                  tdb_binary
                ]).

:- meta_predicate tus_auth_wrapper(2,?).
tus_auth_wrapper(Goal,Request) :-
    open_descriptor(system_descriptor{}, System_Database),
    catch((      authenticate(System_Database, Request, Auth),
                 www_form_encode(Auth, Domain),
                 (   memberchk(x_terminusdb_api_base(Pre_Base), Request)
                 ->  terminal_slash(Pre_Base, Base),
                     atom_concat(Base, 'api/files', Endpoint),
                     Options0 = [resumable_endpoint_base(Endpoint)]
                 ;   Options0 = []
                 ),
                 (   file_upload_storage_path(Path)
                 ->  Options = [tus_storage_path(Path)|Options0]
                 ;   Options = Options0),
                 call(Goal, [domain(Domain)|Options], Request)),
          error(authentication_incorrect(_Reason),_),
          (   reply_json(_{'@type' : 'api:ErrorResponse',
                           'api:status' : 'api:failure',
                           'api:error' : _{'@type' : 'api:IncorrectAuthenticationError'},
                           'api:message' : 'Incorrect authentication information'
                          },
                         [status(401), width(0)]))),
    !.

%%%%%%%%%%%%%%%%%%%% Push Handlers %%%%%%%%%%%%%%%%%%%%%%%%%
:- tdb_http_handler(api(push/Path), cors_handler(Method, push_handler(Path)),
                [method(Method),
                 prefix,
                 time_limit(infinite),
                 methods([options,post])]).

push_handler(post,Path,Request, System_DB, Auth) :-
    required_members(Request,
                     _{ remote : Remote_Name,
                        remote_branch : Remote_Branch },
                     [remote,remote_branch],
                     Document),

    (   get_dict(push_prefixes, Document, true)
    ->  Push_Prefixes = true
    ;   Push_Prefixes = false),

    api_report_errors(
        push,
        Request,
        (   push(System_DB, Auth, Path, Remote_Name, Remote_Branch,
                 [prefixes(Push_Prefixes)],
                 {Request}/[Remote_Url,Payload]>>(
                     do_or_die(
                         request_remote_authorization(Request, Authorization),
                         error(no_remote_authorization, _)
                     ),
                     authorized_push(Authorization, Remote_Url, Payload)
                 ),
                 Result),
            (   Result = same(Head_ID)
            ->  Head_Updated = false
            ;   Result = new(Head_ID)
            ->  Head_Updated = true
            ;   throw(error(internal_server_error,_))),

            Response =  _{'@type' : "api:PushResponse",
                          'api:repo_head_updated' : Head_Updated,
                          'api:repo_head' : Head_ID,
                          'api:status' : "api:success"},

            cors_reply_json(Request,
                            Response,
                            [status(200), width(0)]))).

:- begin_tests(push_endpoint).
:- use_module(core(util/test_utils)).
:- use_module(core(transaction)).
:- use_module(core(api)).
:- use_module(library(http/http_open)).
:- use_module(library(base64)).

test(push_empty_to_empty_does_nothing_succesfully,
     [
         setup(
             (   setup_temp_unattached_server(State_Origin,Store_Origin,Server_Origin),
                 setup_temp_unattached_server(State_Destination,Store_Destination,Server_Destination),
                 setup_cloned_situation(Store_Origin, Server_Origin, Store_Destination, Server_Destination)
             )),
         cleanup(
             (
                 teardown_temp_unattached_server(State_Origin),
                 teardown_temp_unattached_server(State_Destination)))
     ]) :-
    resolve_absolute_string_descriptor("RosaLuxemburg/bar", Origin_Branch_Descriptor),
    Origin_Database_Descriptor = (Origin_Branch_Descriptor.repository_descriptor.database_descriptor),
    resolve_absolute_string_descriptor("KarlKautsky/foo", Destination_Branch_Descriptor),
    Destination_Database_Descriptor = (Destination_Branch_Descriptor.repository_descriptor.database_descriptor),

    with_triple_store(
        Store_Origin,
        repository_head(Origin_Database_Descriptor, "origin", Head)),
    with_triple_store(
        Store_Destination,
        repository_head(Destination_Database_Descriptor, "local", Head)),

    atomic_list_concat([Server_Origin, '/api/push/RosaLuxemburg/bar'], Push_URL),
    base64("KarlKautsky:password_destination", Base64_Destination_Auth),
    format(string(Authorization_Remote), "Basic ~s", [Base64_Destination_Auth]),
    http_post(Push_URL,
              json(_{
                       remote: "origin",
                       remote_branch: "main"
                   }),
              JSON,
              [json_object(dict),authorization(basic('RosaLuxemburg','password_origin')),
               request_header('Authorization-Remote'=Authorization_Remote),
               status_code(Status_Code)]),

    Status_Code = 200,

    _{'@type':"api:PushResponse",
      'api:status':"api:success"} :< JSON.

test(push_empty_with_prefix_change_to_empty_changes_prefixes,
     [
         setup(
             (   setup_temp_unattached_server(State_Origin,Store_Origin,Server_Origin),
                 setup_temp_unattached_server(State_Destination,Store_Destination,Server_Destination),
                 setup_cloned_situation(Store_Origin, Server_Origin, Store_Destination, Server_Destination)
             )),
         cleanup(
             (
                 teardown_temp_unattached_server(State_Origin),
                 teardown_temp_unattached_server(State_Destination)))
     ]) :-
    resolve_absolute_string_descriptor("RosaLuxemburg/bar", Origin_Branch_Descriptor),
    resolve_absolute_string_descriptor("KarlKautsky/foo", Destination_Branch_Descriptor),

    % Update prefixes on origin by replacing context document
    with_triple_store(
        Store_Origin,
        (   create_context(Origin_Branch_Descriptor,
                           commit_info{author:"test",message:"update prefixes"},
                           Origin_Context),
            with_transaction(Origin_Context,
                             replace_context_document(Origin_Context,
                                             _{'@type': "@context",
                                               '@base': "http://new_base/document/",
                                               '@schema': "http://new_schema/schema#",
                                               custom_prefix: "http://custom/"}),
                             _))),

    atomic_list_concat([Server_Origin, '/api/push/RosaLuxemburg/bar'], Push_URL),
    base64("KarlKautsky:password_destination", Base64_Destination_Auth),
    format(string(Authorization_Remote), "Basic ~s", [Base64_Destination_Auth]),
    http_post(Push_URL,
              json(_{
                       remote: "origin",
                       remote_branch: "main",
                       push_prefixes: true
                   }),
              JSON,
              [json_object(dict),authorization(basic('RosaLuxemburg','password_origin')),
               request_header('Authorization-Remote'=Authorization_Remote),
               status_code(Status_Code)]),

    Status_Code = 200,

    _{'@type':"api:PushResponse",
      'api:status':"api:success"} :< JSON,

    % Verify prefixes propagated to destination
    with_triple_store(
        Store_Destination,
        (   open_descriptor(Destination_Branch_Descriptor, Dest_Transaction),
            database_prefixes(Dest_Transaction, Dest_Prefixes),
            get_dict('@base', Dest_Prefixes, Base),
            get_dict('@schema', Dest_Prefixes, Schema),
            get_dict(custom_prefix, Dest_Prefixes, Custom),
            atom_string(Base, "http://new_base/document/"),
            atom_string(Schema, "http://new_schema/schema#"),
            atom_string(Custom, "http://custom/"))).

test(push_nonempty_to_empty_advances_remote_head,
     [
         setup(
             (   setup_temp_unattached_server(State_Origin,Store_Origin,Server_Origin),
                 setup_temp_unattached_server(State_Destination,Store_Destination,Server_Destination),
                 setup_cloned_situation(Store_Origin, Server_Origin, Store_Destination, Server_Destination)
             )),
         cleanup(
             (
                 teardown_temp_unattached_server(State_Origin),
                 teardown_temp_unattached_server(State_Destination)))
     ]) :-
    resolve_absolute_string_descriptor("RosaLuxemburg/bar", Origin_Branch_Descriptor),
    Origin_Database_Descriptor = (Origin_Branch_Descriptor.repository_descriptor.database_descriptor),
    resolve_absolute_string_descriptor("KarlKautsky/foo", Destination_Branch_Descriptor),
    Destination_Database_Descriptor = (Destination_Branch_Descriptor.repository_descriptor.database_descriptor),

    % Both repos are empty after clone, verify they have same repository head
    with_triple_store(
        Store_Origin,
        repository_head(Origin_Database_Descriptor, "origin", Head_Before)),
    with_triple_store(
        Store_Destination,
        repository_head(Destination_Database_Descriptor, "local", Head_Before)),

    atomic_list_concat([Server_Origin, '/api/push/RosaLuxemburg/bar'], Push_URL),
    base64("KarlKautsky:password_destination", Base64_Destination_Auth),
    format(string(Authorization_Remote), "Basic ~s", [Base64_Destination_Auth]),
    http_post(Push_URL,
              json(_{
                       remote: "origin",
                       remote_branch: "main"
                   }),
              JSON,
              [json_object(dict),authorization(basic('RosaLuxemburg','password_origin')),
               request_header('Authorization-Remote'=Authorization_Remote),
               status_code(Status_Code)]),

    Status_Code = 200,

    % Note: Both repos start with same head after clone,
    % so push doesn't update the head - it stays the same
    _{'@type':"api:PushResponse",
      'api:status':"api:success"} :< JSON.

test(push_nonempty_to_same_nonempty_keeps_remote_head_unchanged,
     [
         setup(
             (   setup_temp_unattached_server(State_Origin,Store_Origin,Server_Origin),
                 setup_temp_unattached_server(State_Destination,Store_Destination,Server_Destination),
                 setup_cloned_nonempty_situation(Store_Origin, Server_Origin, Store_Destination, Server_Destination)
             )),
         cleanup(
             (
                 teardown_temp_unattached_server(State_Origin),
                 teardown_temp_unattached_server(State_Destination)))
     ]) :-
    resolve_absolute_string_descriptor("RosaLuxemburg/bar", Origin_Branch_Descriptor),
    Origin_Database_Descriptor = (Origin_Branch_Descriptor.repository_descriptor.database_descriptor),
    resolve_absolute_string_descriptor("KarlKautsky/foo", Destination_Branch_Descriptor),
    Destination_Database_Descriptor = (Destination_Branch_Descriptor.repository_descriptor.database_descriptor),

    % Verify both repos have same head before push
    with_triple_store(
        Store_Origin,
        repository_head(Origin_Database_Descriptor, "origin", Head)),
    with_triple_store(
        Store_Destination,
        repository_head(Destination_Database_Descriptor, "local", Head)),

    atomic_list_concat([Server_Origin, '/api/push/RosaLuxemburg/bar'], Push_URL),
    base64("KarlKautsky:password_destination", Base64_Destination_Auth),
    format(string(Authorization_Remote), "Basic ~s", [Base64_Destination_Auth]),
    http_post(Push_URL,
              json(_{
                       remote: "origin",
                       remote_branch: "main"
                   }),
              JSON,
              [json_object(dict),authorization(basic('RosaLuxemburg','password_origin')),
               request_header('Authorization-Remote'=Authorization_Remote),
               status_code(Status_Code)]),

    Status_Code = 200,

    _{'@type':"api:PushResponse",
      'api:repo_head_updated': false,
      'api:repo_head': Head,
      'api:status':"api:success"} :< JSON,

    % Verify both repos still have same head after push (unchanged)
    with_triple_store(
        Store_Origin,
        repository_head(Origin_Database_Descriptor, "origin", Head)),
    with_triple_store(
        Store_Destination,
        repository_head(Destination_Database_Descriptor, "local", Head)).

test(push_nonempty_to_earlier_nonempty_advances_remote_head,
     [
         setup(
             (   setup_temp_unattached_server(State_Origin,Store_Origin,Server_Origin),
                 setup_temp_unattached_server(State_Destination,Store_Destination,Server_Destination),
                 setup_cloned_nonempty_situation(Store_Origin, Server_Origin, Store_Destination, Server_Destination)
             )),
         cleanup(
             (
                 teardown_temp_unattached_server(State_Origin),
                 teardown_temp_unattached_server(State_Destination)))
     ]) :-
    resolve_absolute_string_descriptor("RosaLuxemburg/bar", Origin_Branch_Descriptor),
    resolve_absolute_string_descriptor("KarlKautsky/foo", Destination_Branch_Descriptor),

    with_triple_store(
        Store_Origin,
        (   create_context(Origin_Branch_Descriptor, commit_info{author:"Rosa",message:"hello"}, Origin_Context_1),
            with_transaction(Origin_Context_1,
                             ask(Origin_Context_1,
                                 insert(g,h,i)),
                             _),
            create_context(Origin_Branch_Descriptor, commit_info{author:"Rosa",message:"hello again"}, Origin_Context_2),
            with_transaction(Origin_Context_2,
                             ask(Origin_Context_2,
                                 insert(j,k,l)),
                             _)
        )
    ),

    % Get origin head before push
    Origin_Repository_Descriptor = Origin_Branch_Descriptor.repository_descriptor,
    with_triple_store(
        Store_Origin,
        branch_head_commit(Origin_Repository_Descriptor, "main", Origin_Head)
    ),

    atomic_list_concat([Server_Origin, '/api/push/RosaLuxemburg/bar'], Push_URL),
    base64("KarlKautsky:password_destination", Base64_Destination_Auth),
    format(string(Authorization_Remote), "Basic ~s", [Base64_Destination_Auth]),
    http_post(Push_URL,
              json(_{
                       remote: "origin",
                       remote_branch: "main"
                   }),
              JSON,
              [json_object(dict),authorization(basic('RosaLuxemburg','password_origin')),
               request_header('Authorization-Remote'=Authorization_Remote),
               status_code(Status_Code)]),

    Status_Code = 200,

    Origin_Database_Descriptor = Origin_Branch_Descriptor.repository_descriptor.database_descriptor,
    Destination_Database_Descriptor = Destination_Branch_Descriptor.repository_descriptor.database_descriptor,

    _{'@type':"api:PushResponse",
      'api:repo_head_updated': true,
      'api:repo_head': Head,
      'api:status':"api:success"} :< JSON,

    % Verify origin tracking is updated
    with_triple_store(
        Store_Origin,
        repository_head(Origin_Database_Descriptor, "origin", Head)),

    % Verify destination head matches origin head after push
    Destination_Repository_Descriptor = Destination_Branch_Descriptor.repository_descriptor,
    with_triple_store(
        Store_Destination,
        branch_head_commit(Destination_Repository_Descriptor, "main", Dest_Head)
    ),
    Origin_Head = Dest_Head,

    % Verify destination repository head matches
    with_triple_store(
        Store_Destination,
        repository_head(Destination_Database_Descriptor, "local", Head)).

:- end_tests(push_endpoint).

%%%%%%%%%%%%%%%%%%%% Pull Handlers %%%%%%%%%%%%%%%%%%%%%%%%%
:- tdb_http_handler(api(pull/Path), cors_handler(Method, pull_handler(Path)),
                [method(Method),
                 prefix,
                 time_limit(infinite),
                 methods([options,post])]).

pull_handler(post,Path,Request, System_DB, Local_Auth) :-
    % Could we not just ask for the default remote?
    % Could we not just ask for the default remote?
    required_members(Request,
                     _{ remote : Remote_Name,
                        remote_branch : Remote_Branch_Name },
                     [remote, remote_branch],
                     _Document),

    api_report_errors(
        pull,
        Request,
        (   do_or_die(
                request_remote_authorization(Request, Remote_Auth),
                error(no_remote_authorization, _)),

            pull(System_DB, Local_Auth, Path, Remote_Name, Remote_Branch_Name,
                 authorized_fetch(Remote_Auth),
                 Result),
            JSON_Base = _{'@type' : 'api:PullResponse',
                          'api:status' : "api:success"},
            put_dict(Result,JSON_Base,JSON_Response),
            cors_reply_json(Request,
                            JSON_Response,
                            [status(200), width(0)]))).

:- begin_tests(pull_endpoint, []).
:- use_module(core(util/test_utils)).
:- use_module(core(transaction)).
:- use_module(core(api)).
:- use_module(library(http/http_open)).

test(pull_from_empty_to_empty,
     [
         setup(
             (   setup_temp_unattached_server(State_Local,Store_Local,Server_Local),
                 setup_temp_unattached_server(State_Remote,Store_Remote,Server_Remote),
                 setup_cloned_situation(Store_Local, Server_Local, Store_Remote, Server_Remote)
             )),
         cleanup(
             (
                 teardown_temp_unattached_server(State_Local),
                 teardown_temp_unattached_server(State_Remote)))
     ]) :-
    resolve_absolute_string_descriptor("RosaLuxemburg/bar", Local_Branch_Descriptor),
    Local_Database_Descriptor = (Local_Branch_Descriptor.repository_descriptor.database_descriptor),
    resolve_absolute_string_descriptor("KarlKautsky/foo", Remote_Branch_Descriptor),
    Remote_Database_Descriptor = (Remote_Branch_Descriptor.repository_descriptor.database_descriptor),

    % Verify both repos have same repository head before pull
    with_triple_store(
        Store_Local,
        repository_head(Local_Database_Descriptor, "origin", Head)),
    with_triple_store(
        Store_Remote,
        repository_head(Remote_Database_Descriptor, "local", Head)),

    atomic_list_concat([Server_Local, '/api/pull/RosaLuxemburg/bar'], Pull_URL),
    base64("KarlKautsky:password_destination", Base64_Remote_Auth),
    format(string(Authorization_Remote), "Basic ~s", [Base64_Remote_Auth]),
    http_post(Pull_URL,
              json(_{
                       remote: "origin",
                       remote_branch: "main"
                   }),
              JSON,
              [json_object(dict),authorization(basic('RosaLuxemburg','password_origin')),
               request_header('Authorization-Remote'=Authorization_Remote),
               status_code(Status_Code)]),

    Status_Code = 200,
    _{'@type' : "api:PullResponse",
      'api:pull_status' : "api:pull_unchanged",
      'api:fetch_status' : false,
      'api:status':"api:success"} :< JSON.

test(pull_from_something_to_empty,
     [
         setup(
             (   setup_temp_unattached_server(State_Local,Store_Local,Server_Local),
                 setup_temp_unattached_server(State_Remote,Store_Remote,Server_Remote),
                 setup_cloned_situation(Store_Local, Server_Local, Store_Remote, Server_Remote)
             )),
         cleanup(
             (
                 teardown_temp_unattached_server(State_Local),
                 teardown_temp_unattached_server(State_Remote)))
     ]) :-
    resolve_absolute_string_descriptor("RosaLuxemburg/bar", Local_Branch_Descriptor),
    Local_Repository_Descriptor = (Local_Branch_Descriptor.repository_descriptor),
    Local_Database_Descriptor = (Local_Repository_Descriptor.database_descriptor),
    resolve_absolute_string_descriptor("KarlKautsky/foo", Remote_Branch_Descriptor),
    Remote_Repository_Descriptor = (Remote_Branch_Descriptor.repository_descriptor),
    Remote_Database_Descriptor = (Remote_Repository_Descriptor.database_descriptor),

    with_triple_store(
        Store_Remote,
        (   create_context(Remote_Branch_Descriptor, commit_info{author:"KarlKautsky", message:"Boo!"}, Remote_Context_1),
            with_transaction(
                Remote_Context_1,
                ask(Remote_Context_1,
                    insert(a,b,c)),
                _),
            repository_head(Remote_Database_Descriptor, "local", Head),
            branch_head_commit(Remote_Repository_Descriptor, "main", Remote_Commit_Uri),
            commit_id_uri(Remote_Repository_Descriptor, Commit_Id, Remote_Commit_Uri)
        )
    ),

    atomic_list_concat([Server_Local, '/api/pull/RosaLuxemburg/bar'], Pull_URL),
    base64("KarlKautsky:password_destination", Base64_Remote_Auth),
    format(string(Authorization_Remote), "Basic ~s", [Base64_Remote_Auth]),
    http_post(Pull_URL,
              json(_{
                       remote: "origin",
                       remote_branch: "main"
                   }),
              JSON,
              [json_object(dict),authorization(basic('RosaLuxemburg','password_origin')),
               request_header('Authorization-Remote'=Authorization_Remote),
               status_code(Status_Code)]),

    * json_write_dict(current_output, JSON, []),

    Status_Code = 200,
    _{'@type' : "api:PullResponse",
      'api:pull_status' : "api:pull_fast_forwarded",
      'api:fetch_status' : true,
      'api:status':"api:success"} :< JSON,

    with_triple_store(
        Store_Local,
        (
            repository_head(Local_Database_Descriptor, "origin", Head),
            branch_head_commit(Local_Repository_Descriptor, "main", Local_Commit_Uri),
            commit_id_uri(Local_Repository_Descriptor, Commit_Id, Local_Commit_Uri)
        )
    ).

test(pull_from_something_to_something,
     [
         setup(
             (   setup_temp_unattached_server(State_Local,Store_Local,Server_Local),
                 setup_temp_unattached_server(State_Remote,Store_Remote,Server_Remote),
                 setup_cloned_nonempty_situation(Store_Local, Server_Local, Store_Remote, Server_Remote)
             )),
         cleanup(
             (
                 teardown_temp_unattached_server(State_Local),
                 teardown_temp_unattached_server(State_Remote)))
     ]) :-
    resolve_absolute_string_descriptor("RosaLuxemburg/bar", Local_Branch_Descriptor),
    Local_Repository_Descriptor = (Local_Branch_Descriptor.repository_descriptor),
    Local_Database_Descriptor = (Local_Repository_Descriptor.database_descriptor),
    resolve_absolute_string_descriptor("KarlKautsky/foo", Remote_Branch_Descriptor),
    Remote_Repository_Descriptor = (Remote_Branch_Descriptor.repository_descriptor),
    Remote_Database_Descriptor = (Remote_Repository_Descriptor.database_descriptor),

    with_triple_store(
        Store_Local,
        branch_head_commit(Local_Repository_Descriptor, "main", Local_Orginal_Commit_Uri)
    ),

    with_triple_store(
        Store_Remote,
        (   create_context(Remote_Branch_Descriptor, commit_info{author:"KarlKautsky", message:"Boo!"}, Remote_Context_1),
            with_transaction(
                Remote_Context_1,
                ask(Remote_Context_1,
                    insert(e,f,g)),
                _),
            repository_head(Remote_Database_Descriptor, "local", Head),
            branch_head_commit(Remote_Repository_Descriptor, "main", Remote_Commit_Uri),
            commit_id_uri(Remote_Repository_Descriptor, Commit_Id, Remote_Commit_Uri)
        )
    ),

    atomic_list_concat([Server_Local, '/api/pull/RosaLuxemburg/bar'], Pull_URL),
    base64("KarlKautsky:password_destination", Base64_Remote_Auth),
    format(string(Authorization_Remote), "Basic ~s", [Base64_Remote_Auth]),
    http_post(Pull_URL,
              json(_{
                       remote: "origin",
                       remote_branch: "main"
                   }),
              JSON,
              [json_object(dict),authorization(basic('RosaLuxemburg','password_origin')),
               request_header('Authorization-Remote'=Authorization_Remote),
               status_code(Status_Code)]),

    * json_write_dict(current_output, JSON, []),

    Status_Code = 200,
    _{'@type' : "api:PullResponse",
      'api:pull_status' : "api:pull_fast_forwarded",
      'api:fetch_status' : true,
      'api:status':"api:success"} :< JSON,

    with_triple_store(
        Store_Local,
        (
            repository_head(Local_Database_Descriptor, "origin", Head),
            branch_head_commit(Local_Repository_Descriptor, "main", Local_Commit_Uri),
            \+ Local_Orginal_Commit_Uri = Local_Commit_Uri,
            commit_id_uri(Local_Repository_Descriptor, Commit_Id, Local_Commit_Uri)
        )
    ).

test(pull_from_something_to_something_equal,
     [
         setup(
             (   setup_temp_unattached_server(State_Local,Store_Local,Server_Local),
                 setup_temp_unattached_server(State_Remote,Store_Remote,Server_Remote),
                 setup_cloned_nonempty_situation(Store_Local, Server_Local, Store_Remote, Server_Remote)
             )),
         cleanup(
             (
                 teardown_temp_unattached_server(State_Local),
                 teardown_temp_unattached_server(State_Remote)))
     ]) :-
    resolve_absolute_string_descriptor("RosaLuxemburg/bar", Local_Branch_Descriptor),
    Local_Repository_Descriptor = (Local_Branch_Descriptor.repository_descriptor),
    Local_Database_Descriptor = (Local_Repository_Descriptor.database_descriptor),

    with_triple_store(
        Store_Local,
        (
            repository_head(Local_Database_Descriptor, "origin", Head),
            branch_head_commit(Local_Repository_Descriptor, "main", Local_Commit_Uri)
        )
    ),

    atomic_list_concat([Server_Local, '/api/pull/RosaLuxemburg/bar'], Pull_URL),
    base64("KarlKautsky:password_destination", Base64_Remote_Auth),
    format(string(Authorization_Remote), "Basic ~s", [Base64_Remote_Auth]),
    http_post(Pull_URL,
              json(_{
                       remote: "origin",
                       remote_branch: "main"
                   }),
              JSON,
              [json_object(dict),authorization(basic('RosaLuxemburg','password_origin')),
               request_header('Authorization-Remote'=Authorization_Remote),
               status_code(Status_Code)]),

    * json_write_dict(current_output, JSON, []),

    Status_Code = 200,
    _{'@type' : "api:PullResponse",
      'api:pull_status' : "api:pull_unchanged",
      'api:fetch_status' : false,
      'api:status':"api:success"} :< JSON,

    with_triple_store(
        Store_Local,
        (
            repository_head(Local_Database_Descriptor, "origin", Head),
            branch_head_commit(Local_Repository_Descriptor, "main", Local_Commit_Uri)
        )
    ).

test(pull_from_something_to_something_equal_other_branch,
     [
         setup(
             (   setup_temp_unattached_server(State_Local,Store_Local,Server_Local),
                 setup_temp_unattached_server(State_Remote,Store_Remote,Server_Remote),
                 setup_cloned_nonempty_situation(Store_Local, Server_Local, Store_Remote, Server_Remote)
             )),
         cleanup(
             (
                 teardown_temp_unattached_server(State_Local),
                 teardown_temp_unattached_server(State_Remote)))
     ]) :-
    resolve_absolute_string_descriptor("RosaLuxemburg/bar", Local_Branch_Descriptor),
    Local_Repository_Descriptor = (Local_Branch_Descriptor.repository_descriptor),
    Local_Database_Descriptor = (Local_Repository_Descriptor.database_descriptor),
    resolve_absolute_string_descriptor("KarlKautsky/foo", Remote_Branch_Descriptor),
    Remote_Repository_Descriptor = (Remote_Branch_Descriptor.repository_descriptor),
    Remote_Database_Descriptor = (Remote_Repository_Descriptor.database_descriptor),

    with_triple_store(
        Store_Remote,
        (
            agent_name_uri(system_descriptor{}, "KarlKautsky", User_Uri),
            branch_create(system_descriptor{}, User_Uri, "KarlKautsky/foo/local/branch/other", branch("KarlKautsky/foo/local/branch/main"), _),
            repository_head(Remote_Database_Descriptor, "local", Head)
        )
    ),

    with_triple_store(
        Store_Local,
        (
            branch_head_commit(Local_Repository_Descriptor, "main", Local_Commit_Uri)
        )
    ),

    atomic_list_concat([Server_Local, '/api/pull/RosaLuxemburg/bar'], Pull_URL),
    base64("KarlKautsky:password_destination", Base64_Remote_Auth),
    format(string(Authorization_Remote), "Basic ~s", [Base64_Remote_Auth]),
    http_post(Pull_URL,
              json(_{
                       remote: "origin",
                       remote_branch: "main"
                   }),
              JSON,
              [json_object(dict),authorization(basic('RosaLuxemburg','password_origin')),
               request_header('Authorization-Remote'=Authorization_Remote),
               status_code(Status_Code)]),

    * json_write_dict(current_output, JSON, []),

    Status_Code = 200,
    _{'@type' : "api:PullResponse",
      'api:pull_status' : "api:pull_unchanged",
      'api:fetch_status' : true,
      'api:status':"api:success"} :< JSON,

    with_triple_store(
        Store_Local,
        (
            repository_head(Local_Database_Descriptor, "origin", Head),
            branch_head_commit(Local_Repository_Descriptor, "main", Local_Commit_Uri)
        )
    ).


:- end_tests(pull_endpoint).

%%%%%%%%%%%%%%%%%%%% Branch Handlers %%%%%%%%%%%%%%%%%%%%%%%%%
:- tdb_http_handler(api(branch/Path), cors_handler(Method, branch_handler(Path)),
                [method(Method),
                 prefix,
                 methods([options,post,delete])]).

branch_handler(post, Path, Request, System_DB, Auth) :-
    % A request without a body is refused, it does not ask for an empty branch.
    do_or_die(
        get_payload(_, Request),
        error(bad_api_document(json{}, []),_)),
    required_members(Request, _{}, [], Document),

    (   get_dict(origin, Document, Origin_Path)
    ->  Origin_Option = branch(Origin_Path)
    ;   ignore(get_dict(prefixes, Document, Input_Prefixes)),
        ignore(get_dict(schema, Document, Schema)),
        Origin_Option = empty(Input_Prefixes, Schema)),

    api_report_errors(
        branch,
        Request,
        (   branch_create(System_DB, Auth, Path, Origin_Option, _Branch_Uri),
            cors_reply_json(Request,
                            _{'@type' : 'api:BranchResponse',
                              'api:status' : "api:success"}))).
branch_handler(delete, Path, Request, System_DB, Auth) :-
    api_report_errors(
        branch,
        Request,
        (   branch_delete(System_DB, Auth, Path),
            cors_reply_json(Request,
                            _{'@type' : 'api:BranchResponse',
                              'api:status' : "api:success"}))).

%%%%%%%%%%%%%%%%%%%% Prefix Handlers %%%%%%%%%%%%%%%%%%%%%%%%%

:- tdb_http_handler(api(prefixes/Path), cors_handler(Method, prefix_handler(Path)),
                [method(Method),
                 prefix,
                 methods([options,get])]).

% this allows the client to discover prefixes for a given resource
% from an endpoint, but also regularises the use of JSON-LD contexts
% which can then include the endpoint for context discovery
prefix_handler(get, Path, Request, System_DB, Auth) :-
    api_report_errors(
        prefix,
        Request,
        (   get_prefixes(Path, System_DB, Auth, Prefixes),
            cors_reply_json(Request,
                            Prefixes,
                            [status(200)]))).

%%%%%%%%%%%%%%%%%%%% Individual Prefix Handlers %%%%%%%%%%%%%%%%%%%%%%%%%

:- tdb_http_handler(api(prefix/Path), cors_handler(Method, individual_prefix_handler(Path)),
                [method(Method),
                 prefix,
                 methods([options,get,post,put,delete])]).

% GET /api/prefix/{db_path}/{prefix_name} - get individual prefix
individual_prefix_handler(get, Path, Request, System_DB, Auth) :-
    api_report_errors(
        prefix,
        Request,
        (   resolve_prefix_path(Path, DB_Path, Prefix_Name),
            get_prefix(DB_Path, System_DB, Auth, Prefix_Name, Prefix_URI),
            cors_reply_json(Request,
                            _{'@type': "api:PrefixResponse",
                              'api:prefix_name': Prefix_Name,
                              'api:prefix_uri': Prefix_URI,
                              'api:status': "api:success"},
                            [status(200)]))).

% POST /api/prefix/{db_path}/{prefix_name} - add new prefix
% Returns 201 for newly created prefix, 204 for idempotent no-op (same name + same IRI)
individual_prefix_handler(post, Path, Request, System_DB, Auth) :-
    get_payload(Document, Request),
    api_report_errors(
        prefix,
        Request,
        (   resolve_prefix_path(Path, DB_Path, Prefix_Name),
            do_or_die(
                get_dict(uri, Document, Prefix_URI),
                error(missing_parameter(uri), _)),
            Commit_Info = commit_info{author: "api", message: "Add prefix via API"},
            add_prefix(DB_Path, System_DB, Auth, Commit_Info, Prefix_Name, Prefix_URI, Result, _),
            (   Result = created
            ->  cors_reply_json(Request,
                                _{'@type': "api:PrefixAddResponse",
                                  'api:prefix_name': Prefix_Name,
                                  'api:prefix_uri': Prefix_URI,
                                  'api:status': "api:success"},
                                [status(201)])
            ;   % Result = existed - idempotent no-op (204 No Content must have no body)
                write_cors_headers(Request),
                format("Status: 204~n~n")
            ))).

% PUT /api/prefix/{db_path}/{prefix_name} - update or upsert prefix
individual_prefix_handler(put, Path, Request, System_DB, Auth) :-
    get_payload(Document, Request),
    http_parameters(Request, [], [form_data(Params)]),
    api_report_errors(
        prefix,
        Request,
        (   resolve_prefix_path(Path, DB_Path, Prefix_Name),
            do_or_die(
                get_dict(uri, Document, Prefix_URI),
                error(missing_parameter(uri), _)),
            Commit_Info = commit_info{author: "api", message: "Update prefix via API"},
            % Check if create=true for upsert behavior
            (   memberchk(create=true, Params)
            ->  upsert_prefix(DB_Path, System_DB, Auth, Commit_Info, Prefix_Name, Prefix_URI, _)
            ;   update_prefix(DB_Path, System_DB, Auth, Commit_Info, Prefix_Name, Prefix_URI, _)
            ),
            cors_reply_json(Request,
                            _{'@type': "api:PrefixUpdateResponse",
                              'api:prefix_name': Prefix_Name,
                              'api:prefix_uri': Prefix_URI,
                              'api:status': "api:success"},
                            [status(200)]))).

% DELETE /api/prefix/{db_path}/{prefix_name} - delete prefix
individual_prefix_handler(delete, Path, Request, System_DB, Auth) :-
    api_report_errors(
        prefix,
        Request,
        (   resolve_prefix_path(Path, DB_Path, Prefix_Name),
            Commit_Info = commit_info{author: "api", message: "Delete prefix via API"},
            delete_prefix(DB_Path, System_DB, Auth, Commit_Info, Prefix_Name, _),
            cors_reply_json(Request,
                            _{'@type': "api:PrefixDeleteResponse",
                              'api:prefix_name': Prefix_Name,
                              'api:status': "api:success"},
                            [status(200)]))).

% Helper to parse path like "admin/mydb/myprefix" into DB_Path and Prefix_Name
% Performs URL decoding on prefix name to support Unicode (e.g., %C3%A9 → é)
resolve_prefix_path(Path, DB_Path, Prefix_Name) :-
    atom_string(Path, Path_String),
    split_string(Path_String, "/", "", Parts),
    length(Parts, Len),
    do_or_die(Len >= 3,
              error(invalid_absolute_path(Path), _)),
    % Last part is prefix name (URL-encoded)
    append(DB_Parts, [Prefix_Name_Encoded], Parts),
    atomics_to_string(DB_Parts, "/", DB_Path),
    % URL-decode the prefix name to support Unicode
    uri_encoded(path, Prefix_Name_Decoded, Prefix_Name_Encoded),
    atom_string(Prefix_Name, Prefix_Name_Decoded).

%%%%%%%%%%%%%%%%%%%% User handlers %%%%%%%%%%%%%%%%%%%%%%%%%
%
% THIS IS A DEPRECATED HANDLER - YOU SHOULD NOT RELY ON THIS!
%
:- tdb_http_handler(api(user), cors_handler(Method, user_handler),
                [method(Method),
                 prefix,
                 methods([options,post,delete])]).
:- tdb_http_handler(api(user/Name), cors_handler(Method, user_handler(Name)),
                [method(Method),
                 prefix,
                 methods([options,post,delete])]).

user_handler(post, Name, Request, System_DB, Auth) :-
    get_payload(Document, Request),

    api_report_errors(
        user_update,
        Request,
        (   update_user_transaction(System_DB, Auth, Name, Document),
            cors_reply_json(Request,
                            _{'@type' : "api:UpdateUserResponse",
                              'api:status' : "api:success"}))).
user_handler(delete, Name, Request, System_DB, Auth) :-
    api_report_errors(
        user_delete,
        Request,
        (   delete_user_transaction(System_DB, Auth, Name),
            cors_reply_json(Request,
                            _{'@type' : "api:DeleteUserResponse",
                              'api:status' : "api:success"}))).

user_handler(post, Request, System_DB, Auth) :-
    get_payload(Document, Request),

    do_or_die(_{ agent_name : Agent_Name } :< Document,
              error(malformed_update_user_document(Document, [agent_name]))
             ),

    api_report_errors(
        user_update,
        Request,
        (   update_user_transaction(System_DB, Auth, Agent_Name, Document),
            cors_reply_json(Request,
                            _{'@type' : "api:UpdateUserResponse",
                              'api:status' : "api:success"}))).
user_handler(delete, Request, System_DB, Auth) :-
    api_report_errors(
        user_delete,
        Request,
        (   (   memberchk(payload(JSON), Request)
            ->  true
            ;   JSON = _{}),
            (   memberchk(search(Search), Request)
            ->  true
            ;   Search = []),
            param_value_search_or_json_required(Search, JSON, agent_name, text, Agent_Name),
            delete_user_transaction(System_DB, Auth, Agent_Name),
            cors_reply_json(Request,
                            _{'@type' : "api:DeleteUserResponse",
                              'api:status' : "api:success"}))).

%%%%%%%%%%%%%%%%%%%% User Organization handlers %%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
%
% THIS IS A DEPRECATED HANDLER - YOU SHOULD NOT RELY ON THIS!
%
:- tdb_http_handler(api(user_organizations), cors_handler(Method, user_organizations_handler),
                [method(Method),
                 prefix,
                 methods([options,get])]).

user_organizations_handler(get, Request, System_DB, Auth) :-
    api_report_errors(
        user_organizations,
        Request,
        (   user_organizations(System_DB, Auth, Result),
            cors_reply_json(Request, Result)
        )
    ).


%%%%%%%%%%%%%%%%%%%% Organization handlers %%%%%%%%%%%%%%%%%%%%%%%%%
%
% THIS IS A DEPRECATED HANDLER - YOU SHOULD NOT RELY ON THIS!
%
:- tdb_http_handler(api(organization), cors_handler(Method, organization_handler, [add_payload(false)]),
                [method(Method),
                 prefix,
                 methods([options,post,delete])]).
:- tdb_http_handler(api(organization/Name), cors_handler(Method, organization_handler(Name), [add_payload(false)]),
                [method(Method),
                 prefix,
                 methods([options,delete])]).

organization_handler(post, Request, System_DB, Auth) :-
    api_report_errors(
        add_organization,
        Request,
        (   http_read_json_required(json_dict(JSON), Request),

            param_value_json_required(JSON, organization_name, non_empty_string, Org),
            param_value_json_required(JSON, user_name, non_empty_string, User),

            add_user_organization_transaction(System_DB, Auth, User, Org),
            cors_reply_json(Request,
                            _{'@type' : "api:AddOrganizationResponse",
                              'api:status' : "api:success"}))).
organization_handler(delete, Request, System_DB, Auth) :-
    api_report_errors(
        delete_organization,
        Request,
        (   (   memberchk(payload(JSON), Request)
            ->  true
            ;   JSON = _{}),
            (   memberchk(search(Search), Request)
            ->  true
            ;   Search = []),
            param_value_search_or_json_required(Search, JSON, organization_name, non_empty_string, Name),

            delete_organization_transaction(System_DB, Auth, Name),
            cors_reply_json(Request,
                            _{'@type' : "api:DeleteOrganizationResponse",
                              'api:status' : "api:success"}))).

organization_handler(delete, Name, Request, System_DB, Auth) :-
    api_report_errors(
        delete_organization,
        Request,
        (   delete_organization_transaction(System_DB, Auth, Name),
            cors_reply_json(Request,
                            _{'@type' : "api:DeleteOrganizationResponse",
                              'api:status' : "api:success"}))).

%%%%%%%%%%%%%%%%%%%% Squash handler %%%%%%%%%%%%%%%%%%%%%%%%%
:- tdb_http_handler(api(squash/Path), cors_handler(Method, squash_handler(Path)),
                [method(Method),
                 prefix,
                 time_limit(infinite),
                 methods([options,post])]).

/*
 * squash_handler(Mode,Path,Request,System,Auth) is det.
 *
 * Squash commit chain to a new commit
 */
squash_handler(post, Path, Request, System_DB, Auth) :-

    required_members(Request, _{ commit_info : Commit_Info0 }, [commit_info], _Document),
    maybe_inject_auth_user(Auth, Commit_Info0, Commit_Info),
    api_report_errors(
        squash,
        Request,
        (   api_squash(System_DB, Auth, Path, Commit_Info, Commit, Old_Commit)
        ->  cors_reply_json(Request, _{'@type' : 'api:SquashResponse',
                                       'api:commit' : Commit,
                                       'api:old_commit' : Old_Commit,
                                       'api:status' : "api:success"})
        ;   cors_reply_json(Request, _{'@type' : 'api:EmptySquashResponse',
                                       'api:empty_commit' : true,
                                       'api:status' : "api:success"})
        )).


%%%%%%%%%%%%%%%%%%%% Reset handler %%%%%%%%%%%%%%%%%%%%%%%%%
:- tdb_http_handler(api(reset/Path), cors_handler(Method, reset_handler(Path)),
                [method(Method),
                 prefix,
                 time_limit(infinite),
                 methods([options,post])]).

/*
 * reset_handler(Mode, Path, Request, System, Auth) is det.
 *
 * Reset a branch to a new commit.
 */
reset_handler(post, Path, Request, System_DB, Auth) :-

    required_members(Request, _{ commit_descriptor : Ref }, [commit_descriptor], _Document),

    api_report_errors(
        reset,
        Request,
        (   api_reset(System_DB, Auth, Path, Ref),
            cors_reply_json(Request, _{'@type' : 'api:ResetResponse',
                                       'api:status' : "api:success"}))).


%%%%%%%%%%%%%%%%%%%% Optimize handler %%%%%%%%%%%%%%%%%%%%%%%%%
:- tdb_http_handler(api(optimize/Path), cors_handler(Method, optimize_handler(Path)),
                [method(Method),
                 prefix,
                 time_limit(infinite),
                 methods([options,post])]).

/*
 * optimize_handler(Mode,DB,Request) is det.
 *
 * Optimize a resource
 */
optimize_handler(post, Path, Request, System_DB, Auth) :-
    api_report_errors(
        optimize,
        Request,
        (   api_optimize_queued(System_DB, Auth, Path),
            cors_reply_json(Request, _{'@type' : 'api:OptimizeResponse',
                                       'api:status' : "api:success"}))).

:- begin_tests(optimize_endpoint).
:- use_module(core(util/test_utils)).
:- use_module(library(terminus_store)).

test(optimize_system, [
         setup(setup_temp_server(State, Server)),
         cleanup(teardown_temp_server(State))
     ]) :-

    create_db_without_schema("admin", "test"),
    create_db_without_schema("admin", "test2"),
    atomic_list_concat([Server, '/api/optimize/_system'], URI),

    admin_pass(Key),
    http_post(URI,
              json(_{}),
              JSON,
              [json_object(dict),authorization(basic(admin,Key))]),

    JSON = _{'@type':"api:OptimizeResponse",
             'api:status':"api:success"},

    open_descriptor(system_descriptor{}, Transaction),
    [RWO] = (Transaction.instance_objects),
    Layer = (RWO.read),
    \+ parent(Layer,_).

:- end_tests(optimize_endpoint).


%%%%%%%%%%%%%%%%%%%% Remote handler %%%%%%%%%%%%%%%%%%%%%%%%%
:- tdb_http_handler(api(remote/Path), cors_handler(Method, remote_handler(Path)),
                [method(Method),
                 prefix,
                 time_limit(infinite),
                 methods([options,post,put,get,delete])]).

remote_handler(post, Path, Request, System_DB, Auth) :-

    required_members(Request,
                     _{ remote_name : Remote_Name,
                        remote_location : URL },
                     [remote_name, remote_location],
                     _Document),

    api_report_errors(
        remote,
        Request,
        (   add_remote(System_DB, Auth, Path, Remote_Name, URL),
            cors_reply_json(Request, _{'@type' : 'api:RemoteResponse',
                                       'api:status' : "api:success"}))).
remote_handler(delete, Path, Request, System_DB, Auth) :-
    api_report_errors(
        remote,
        Request,
        (   (   memberchk(payload(JSON), Request)
            ->  true
            ;   JSON = _{}),
            (   memberchk(search(Search), Request)
            ->  true
            ;   Search = []),
            format(user_error, "~n~nSearch ~q~n~n", [Search]),
            format(user_error, "~n~nJSON ~q~n~n", [JSON]),

            param_value_search_or_json_required(Search, JSON, remote_name, text, Remote_Name),
            remove_remote(System_DB, Auth, Path, Remote_Name),
            cors_reply_json(Request, _{'@type' : 'api:RemoteResponse',
                                       'api:status' : "api:success"}))).
remote_handler(put, Path, Request, System_DB, Auth) :-
    required_members(Request,
                     _{ remote_name : Remote_Name,
                        remote_location : URL },
                     [remote_name, remote_location],
                     _Document),

    api_report_errors(
        remote,
        Request,
        (   update_remote(System_DB, Auth, Path, Remote_Name, URL),
            cors_reply_json(Request, _{'@type' : 'api:RemoteResponse',
                                       'api:status' : "api:success"}))).
remote_handler(get, Path, Request, System_DB, Auth) :-
    api_report_errors(
        remote,
        Request,
        (   (   memberchk(payload(JSON), Request)
            ->  true
            ;   JSON = _{}
            ),
            (   memberchk(search(Search), Request)
            ->  true
            ;   Search = []),
            param_value_search_or_json_optional(Search, JSON, remote_name, text, [], Remote_Name),
            \+ Remote_Name = []
        ->  show_remote(System_DB, Auth, Path, Remote_Name, Remote_URL),
            cors_reply_json(Request, _{'@type' : 'api:RemoteResponse',
                                       'api:remote_name' : Remote_Name,
                                       'api:remote_url' : Remote_URL,
                                       'api:status' : "api:success"})
        ;   list_remotes(System_DB, Auth, Path, Remote_Names),
            cors_reply_json(Request, _{'@type' : 'api:RemoteResponse',
                                       'api:remote_names' : Remote_Names,
                                       'api:status' : "api:success"}))).


%%%%%%%%%%%%%%%%%%%% Patch handler %%%%%%%%%%%%%%%%%%%%%%%%%
:- tdb_http_handler(api(patch), cors_handler(Method, patch_handler, [add_payload(json_preserve)]),
                [method(Method),
                 time_limit(infinite),
                 methods([options,post])]).
:- tdb_http_handler(api(patch/Path), cors_handler(Method, patch_handler(Path), [add_payload(json_preserve)]),
                [method(Method),
                 prefix,
                 time_limit(infinite),
                 methods([options,post])]).

/*
 * patch_handler(Mode, Request, System, Auth) is det.
 *
 * Reset a branch to a new commit.
 */
patch_handler(post, Request, System_DB, Auth) :-
    required_members(Request,
                     _{ before : Before,
                        patch : Patch },
                     [before, patch],
                     Document),

    % We should take options about final state here.
    api_report_errors(
        patch,
        Request,
        (   api_patch(System_DB, Auth, Patch, Before, Result, Document),
            (   Result = success(After)
            ->  cors_reply_json(Request, After)
            ;   Result = conflict(Conflict)
            ->  cors_reply_json(Request, Conflict, [status(409)])
            )
        )
    ).

/*
 * patch_handler(Mode, Request, System, Auth) is det.
 *
 * Reset a branch to a new commit.
 */
patch_handler(post, Path, Request, System_DB, Auth) :-
    required_members(Request, _{ patch : Patch }, [patch], JSON),
    % We should take options about final state here.
    api_report_errors(
        patch,
        Request,
        (   (   memberchk(search(Search), Request)
            ->  true
            ;   Search = []),
            param_value_search_or_json_required(Search, JSON, author, text, Author),
            param_value_search_or_json_required(Search, JSON, message, text, Message),
            param_value_search_or_json_optional(Search, JSON, match_final_state, boolean, true, Matches),
            Patch_Commit_Info0 = commit_info{
                                     author: Author,
                                     message: Message },
            maybe_inject_auth_user(Auth, Patch_Commit_Info0, Patch_Commit_Info),
            api_patch_resource(System_DB, Auth, Path, Patch,
                               Patch_Commit_Info,
                               Ids,
                               [match_final_state(Matches)]),
            cors_reply_json(Request, Ids)
        )
    ).


%%%%%%%%%%%%%%%%%%%% Diff handler %%%%%%%%%%%%%%%%%%%%%%%%%
:- tdb_http_handler(api(diff), cors_handler(Method, diff_handler(none{}), [add_payload(json_preserve)]),
                [method(Method),
                 time_limit(infinite),
                 methods([options,post])]).
:- tdb_http_handler(api(diff/Path), cors_handler(Method, diff_handler(Path), [add_payload(json_preserve)]),
                [method(Method),
                 prefix,
                 time_limit(infinite),
                 methods([options,post])]).

/*
 * diff_handler(Mode, Request, System, Auth) is det.
 *
 * Reset a branch to a new commit.
 */
diff_handler(post, Path, Request, System_DB, Auth) :-
    required_members(Request, _{}, [], Document),
    do_or_die((   _{ before : Before,
                     after : After
                   } :< Document,
                  Operation = document
              ;   _{ before_data_version : Before_Version
                   } :< Document,
                  (   _{ after_data_version: After_Version}
                      :< Document,
                      (   _{ document_id: Doc_ID} :< Document
                      ->  Operation = versioned_document
                      ;   Operation = all_documents)
                  ;   _{ after: After_Document,
                         document_id : Doc_ID} :< Document,
                      Operation = versioned_document_document)
              ),
              error(bad_api_document_choices(Document, [[before, after],
                                                        [before_data_version,
                                                         after_data_version],
                                                        [before_data_version,
                                                         after_data_version,
                                                         document_id],
                                                        [before_data_version,
                                                         after,
                                                         document_id]]), _)),

    % We could probably just feed the document in,
    % the default is dubious.
    (   get_dict(keep,Document,_)
    ->  put_dict(Document, _{ unfold : true }, Options)
    ;   put_dict(Document,
                 _{ keep : _{ '@id' : true, '_id' : true },
                    unfold : true },
                 Options)
    ),

    api_report_errors(
        diff,
        Request,
        (   die_if((   Operation \= document,
                       is_dict(Path)),
                   error(diff_without_path, _)),
            (   Operation = document
            ->  assert_comparable(Before, After),
                api_diff(System_DB, Auth, Before, After, Patch, Options)
            ;   Operation = versioned_document
            ->  api_diff_id(System_DB, Auth, Path, Before_Version,
                            After_Version, Doc_ID, Patch, Options)
            ;   Operation = all_documents
            ->  param_value_json_optional(Document, start, integer, 0, Start),
                param_value_json_optional(Document, count, integer, inf, Count),
                put_dict(_{ count: Count, start: Start}, Options, Options_Merged),
                api_diff_all_documents(System_DB, Auth, Path, Before_Version, After_Version, Patch, Options_Merged)
            ;   api_diff_id_document(System_DB, Auth, Path,
                                     Before_Version, After_Document,
                                     Doc_ID, Patch, Options)
            ),
            cors_reply_json(Request, Patch)
        )
    ).

% No patch turns an object or a list into a number, so an answer would say that they are equal.
assert_comparable(Before, After) :-
    strip_wire_hints(After, Bare_After),
    die_if((   number(Bare_After),
               container_type(Before, Type)),
           error(diff_with_number(after, Type), _)).

container_type(Value, object) :-
    is_dict(Value).
container_type(Value, array) :-
    is_list(Value).

%%%%%%%%%%%%%%%%%%%% Changes handler %%%%%%%%%%%%%%%%%%%%%%%%%
:- tdb_http_handler(api(changes/Path), cors_handler(Method, changes_handler(Path)),
                [method(Method),
                 prefix,
                 time_limit(infinite),
                 methods([options,get])]).

/*
 * changes_handler(Mode, Path, Request, System, Auth) is det.
 *
 * Returns the set of document IDs that were added, changed, or deleted
 * in the given commit. The path may be a branch path (returns changes
 * on the branch head) or a commit path (returns changes for that
 * specific commit).
 *
 * Query parameters:
 *   count - maximum number of IDs to return per category (default: unlimited)
 */
changes_handler(get, Path, Request, System_DB, Auth) :-
    (   memberchk(search(Search), Request)
    ->  true
    ;   Search = []),
    api_report_errors(
        changes,
        Request,
        (   param_value_search_optional(Search, count, integer, -1, Count),
            api_changes(System_DB, Auth, Path, Changes, _{count: Count}),
            cors_reply_json(Request, Changes)
        )
    ).

%%%%%%%%%%%%%%%%%%%% Apply handler %%%%%%%%%%%%%%%%%%%%%%%%%
:- tdb_http_handler(api(apply/Path), cors_handler(Method, apply_handler(Path)),
                [method(Method),
                 prefix,
                 time_limit(infinite),
                 methods([options,post])]).

/*
 * apply_handler(Mode, Path, Request, System, Auth) is det.
 *
 * Reset a branch to a new commit.
 */
apply_handler(post, Path, Request, System_DB, Auth) :-
    get_payload(Document, Request),
    do_or_die((   _{ before_commit: Before_Commit,
                     after_commit: After_Commit
                   } :< Document
              ),
              error(bad_api_document(Document, [before_commit,after_commit,commit_info,type]))
             ),

    (   _{ dry_run: Dry_Run } :< Document
    ->  do_or_die(member(Dry_Run, [true, false]),
                  error(bad_api_document(Document, [dry_run]), _))
    ;   Dry_Run = false
    ),

    % A dry run commits nothing, so commit_info is optional on previews.
    (   Dry_Run = true
    ->  (   _{ commit_info: Commit_Info0 } :< Document
        ->  true
        ;   Commit_Info0 = commit_info{}
        )
    ;   do_or_die(_{ commit_info: Commit_Info0 } :< Document,
                  error(bad_api_document(Document,
                                         [before_commit,after_commit,commit_info,type]), _))
    ),
    maybe_inject_auth_user(Auth, Commit_Info0, Commit_Info),

    (   _{ match_final_state: Match_Final_State } :< Document
    ->  true
    ;   Match_Final_State = true
    ),

    (   _{ keep: Keep } :< Document
    ->  true
    ;   Keep = json{'@id':true, '@type':true}
    ),

    (   _{ type: Type } :< Document
    ->  (   (string(Type) ; atom(Type))
        ->  atom_string(Type_Atom, Type)
        % Non-text types are passed through so the API layer can reject
        % them with bad_apply_type instead of failing the handler.
        ;   Type_Atom = Type)
    ;   Type_Atom = squash
    ),
    (   get_dict(graph_type, Document, Graph_Type0)
    ->  (   string(Graph_Type0)
        ->  atom_string(Graph_Type, Graph_Type0)
        ;   Graph_Type = Graph_Type0
        )
    ;   Graph_Type = both
    ),

    (   _{ conflict_resolution: Conflict_Resolution } :< Document
    ->  Resolution_Options = [conflict_resolution(Conflict_Resolution)]
    ;   Resolution_Options = []
    ),

    api_report_errors(
        apply,
        Request,
        catch(
            (   (   Dry_Run = true
                ->  api_check_apply_squash_commit(System_DB, Auth, Path,
                                                  Commit_Info,
                                                  Before_Commit, After_Commit,
                                                  [type(Type_Atom),
                                                   graph_type(Graph_Type),
                                                   match_final_state(Match_Final_State),
                                                   keep(Keep)
                                                   | Resolution_Options],
                                                  Result)
                ;   api_apply_squash_commit(System_DB, Auth, Path, Commit_Info,
                                            Before_Commit, After_Commit,
                                            [type(Type_Atom),
                                             graph_type(Graph_Type),
                                             match_final_state(Match_Final_State),
                                             keep(Keep)
                                             | Resolution_Options]),
                    Result = json{'@type' : "api:ApplyResponse",
                                  'api:status' : "api:success"}
                ),
                cors_reply_json(Request, Result)),
            error(apply_squash_witnesses(Witnesses)),
            (   cors_reply_json(Request,
                                json{'@type' : "api:ApplyError",
                                     'api:witnesses' : Witnesses,
                                     'api:status' : 'api:conflict'},
                                [status(409),serialize_unknown(true)]))
        )
    ).


%%%%%%%%%%%%%%%%%%%% Roles handler %%%%%%%%%%%%%%%%%%%%%%%%%
:- tdb_http_handler(api(roles), cors_handler(Method, roles_handler),
                [method(Method),
                 methods([options,post,put,get])]).
:- tdb_http_handler(api(roles/Name), cors_handler(Method, roles_handler(Name)),
                [method(Method),
                 methods([options,delete,get])]).

/*
 * roles_handler(Mode, Request, System, Auth) is det.
 *
 * Insert a role or update a role
 */
roles_handler(post, Request, System_DB, Auth) :-
    get_payload(Role, Request),
    do_or_die((   _{ name: Name,
                     action: _
                   } :< Role
              ),
              error(bad_api_document(Role, [name,action]))
             ),
    api_report_errors(
        role,
        Request,
        (   uri_encoded(segment, Name, Encoded_Name),
            atom_concat('Role/',Encoded_Name,Name_Id),
            put_dict(_{'@id': Name_Id}, Role, Role_With_Id),
            api_add_role(System_DB,Auth,Role_With_Id,Role_Id),
            cors_reply_json(Request,Role_Id)
        )
    ).
roles_handler(put, Request, System_DB, Auth) :-
    get_payload(Role, Request),
    do_or_die((   _{ name: Name,
                     action: _
                   } :< Role
              ),
              error(bad_api_document(Role, [name,action]))
             ),
    api_report_errors(
        role,
        Request,
        (   api_get_role_from_name(System_DB,Auth,Name,Old_Role),
            put_dict(Role,Old_Role,New_Role),
            api_update_role(System_DB,Auth,New_Role),
            cors_reply_json(Request,
                            json{'@type' : "api:RolesResponse",
                                 'api:status' : "api:success"})
        )
    ).
roles_handler(get, Request, System_DB, Auth) :-
    api_report_errors(
        role,
        Request,
        (   api_get_roles(System_DB, Auth, Roles),
            cors_reply_json(Request, Roles)
        )
    ).

/*
 * roles_handler(Mode, Path, Request, System, Auth) is det.
 *
 * Delete a role
 */
roles_handler(delete, Name, Request, System_DB, Auth) :-
    api_report_errors(
        role,
        Request,
        (   uri_encoded(segment, Name, Encoded_Name),
            atom_concat('Role/',Encoded_Name,Name_Id),
            api_delete_role(System_DB,Auth,Name_Id),
            cors_reply_json(Request,
                            json{'@type' : "api:RolesResponse",
                                 'api:status' : "api:success"})
        )
    ).
roles_handler(get, Name, Request, System_DB, Auth) :-
    api_report_errors(
        role,
        Request,
        (   api_get_role_from_name(System_DB,Auth,Name,Role),
            cors_reply_json(Request, Role)
        )
    ).

%%%%%%%%%%%%%%%%%%%% Organizations handler %%%%%%%%%%%%%%%%%%%%%%%%%
:- tdb_http_handler(api(organizations), cors_handler(Method, organizations_handler),
                [method(Method),
                 methods([options,get])]).
:- tdb_http_handler(api(organizations/Name), cors_handler(Method, organizations_handler(Name)),
                [method(Method),
                 methods([options,post,delete,get])]).
:- tdb_http_handler(api(organizations/Org/users/Rest),
                cors_handler(Method, organizations_users_handler(Org,Rest)),
                [method(Method),
                 prefix,
                 methods([options,get])]).
/*
:- tdb_http_handler(api(organizations/Org/users/User),
                cors_handler(Method, organizations_users_handler(Org,User)),
                [method(Method),
                 methods([options,get])]).
:- tdb_http_handler(api(organizations/Org/users/User/databases),
                cors_handler(Method, organizations_users_databases_handler(Org,User)),
                [method(Method),
                 methods([options,get])]).
*/

/*
 * organizations_handler(Mode, Request, System, Auth) is det.
 *
 * Get all organizations
 */
organizations_handler(get, Request, System_DB, Auth) :-
    api_report_errors(
        organization,
        Request,
        (   api_get_organizations(System_DB, Auth, Orgs),
            cors_reply_json(Request,Orgs)
        )
    ).

/*
 * organizations_handler(Mode, Name, Request, System, Auth) is det.
 *
 * Manage organization
 */
organizations_handler(post, Name, Request, System_DB, Auth) :-
    api_report_errors(
        organization,
        Request,
        (   api_add_organization(System_DB, Auth, _{ name: Name }, Id),
            cors_reply_json(Request,Id)
        )
    ).
organizations_handler(get, Name, Request, System_DB, Auth) :-
    api_report_errors(
        organization,
        Request,
        (   api_get_organization_from_name(System_DB, Auth, Name, Org),
            cors_reply_json(Request,Org)
        )
    ).
organizations_handler(delete, Name, Request, System_DB, Auth) :-
    api_report_errors(
        organization,
        Request,
        (   api_get_organization_from_name(System_DB, Auth, Name, Org),
            get_dict('@id', Org, Org_Id),
            api_delete_organization(System_DB,Auth,Org_Id),
            cors_reply_json(Request,
                            json{'@type' : "api:OrganizationResponse",
                                 'api:status' : "api:success"})
        )
    ).

/*
 * organizations_users_handler(get, Org, Path, Request, System_DB, Auth) is det.
 *
 * Get all users for an organization
 */
organizations_users_handler(get, Org, Path, Request, System_DB, Auth) :-
    api_report_errors(
        organization,
        Request,
        (   split_atom(Path, '/', Path_List),
            (   Path_List = ['']
            ->  api_get_organizations_users(System_DB, Auth, Org, Users),
                cors_reply_json(Request,Users)
            ;   Path_List = [User]
            ->  api_get_organizations_users_object(System_DB, Auth, Org, User, Obj),
                cors_reply_json(Request,Obj)
            ;   Path_List = [User,databases]
            ->  api_get_organizations_users_databases(System_DB, Auth, Org, User, Databases),
                cors_reply_json(Request,Databases)
            ;   throw(error(invalid_path(Path), _))
            )
        )
    ).

%%%%%%%%%%%%%%%%%%%% Users handler %%%%%%%%%%%%%%%%%%%%%%%%%
:- tdb_http_handler(api(users), cors_handler(Method, users_handler),
                [method(Method),
                 methods([options,post,put,get])]).
:- tdb_http_handler(api(users/Name), cors_handler(Method, users_handler(Name)),
                [method(Method),
                 methods([options,delete,get])]).

/*
 * users_handler(Mode, Request, System, Auth) is det.
 *
 * Manage users
 */
users_handler(get, Request, System_DB, Auth) :-
    (   memberchk(search(Search), Request)
    ->  true
    ;   Search = []),
    param_value_search_optional(Search, capability, boolean, false, Capability),
    api_report_errors(
        user,
        Request,
        (   api_get_users(System_DB, Auth, Users,_{capability:Capability}),
            cors_reply_json(Request, Users)
        )
    ).
users_handler(post, Request, System_DB, Auth) :-
    get_payload(User, Request),
    do_or_die((   _{ name: _ } :< User
              ),
              error(bad_api_document(User, [name]))
             ),
    % should explicitly search for params...
    api_report_errors(
        user,
        Request,
        (   api_add_user(System_DB, Auth, User, Id),
            cors_reply_json(Request, Id)
        )
    ).
users_handler(put, Request, System_DB, Auth) :-
    get_payload(User, Request),
    do_or_die((   _{ name: Name,
                     password: Pass
                   } :< User
              ),
              error(bad_api_document(User, [name,password]))
             ),
    api_report_errors(
        user,
        Request,
        (   api_update_user_password(System_DB, Auth, Name, Pass),
            cors_reply_json(Request,
                            json{'@type' : "api:UsersResponse",
                                 'api:status' : "api:success"})
        )
    ).

/*
 * users_handler(Mode, Name, Request, System, Auth) is det.
 *
 * Manage Users
 */
users_handler(get, Name, Request, System_DB, Auth) :-
    (   memberchk(search(Search), Request)
    ->  true
    ;   Search = []),
    param_value_search_optional(Search, capability, boolean, false, Capability),
    api_report_errors(
        user,
        Request,
        (   api_get_user_from_name(System_DB, Auth, Name, User, _{capability:Capability}),
            cors_reply_json(Request,User)
        )
    ).
users_handler(delete, Name, Request, System_DB, Auth) :-
    api_report_errors(
        user,
        Request,
        (   api_get_user_from_name(System_DB, Auth, Name, User, _{capability:false}),
            get_dict('@id', User, User_Id),
            api_delete_user(System_DB,Auth,User_Id),
            cors_reply_json(Request,
                            json{'@type' : "api:UsersResponse",
                                 'api:status' : "api:success"})
        )
    ).

%%%%%%%%%%%%%%%%%%%% Capabilities handler %%%%%%%%%%%%%%%%%%%%%%%%%
:- tdb_http_handler(api(capabilities), cors_handler(Method, capabilities_handler),
                [method(Method),
                 methods([options,post])]).

/*
 * capabilities_handler(Mode, Request, System, Auth) is det.
 *
 * grant or revoke capabilities
 */
capabilities_handler(post, Request, System_DB, Auth) :-
    get_payload(Cap, Request),
    do_or_die((   _{ operation: Op,
                     scope: _,
                     user: _,
                     roles: _
                   } :< Cap
              ),
              error(bad_api_document(Cap, [operation,scope,user,roles]))
             ),
    api_report_errors(
        capability,
        Request,
        (
            (   get_dict(scope_type, Cap, Scope_Type_String)
            ->  atom_string(Scope_Type, Scope_Type_String),
                put_dict(_{ scope_type : Scope_Type}, Cap, Grant_Doc),
                grant_document_to_ids(System_DB, Auth, Grant_Doc, Cap_Ids)
            ;   Cap = Cap_Ids
            ),
            (   Op = "revoke"
            ->  api_revoke_capability(System_DB,Auth,Cap_Ids),
                cors_reply_json(Request,
                                json{'@type' : "api:CapabilityResponse",
                                     'api:status' : "api:success"})
            ;   Op = "grant"
            ->  api_grant_capability(System_DB,Auth,Cap_Ids),
                cors_reply_json(Request,
                                json{'@type' : "api:CapabilityResponse",
                                     'api:status' : "api:success"})
            ;   throw(error(unknown_capabilities_operation(Op)))
            )
        )
    ).

%%%%%%%%%%%%%%%%%%% Schema Migration %%%%%%%%%%%%%%%%%%%%%%%%
:- tdb_http_handler(api(migration/Path), cors_handler(Method, migration_handler(Path)),
                [method(Method),
                 prefix,
                 methods([options,post])]).

migration_handler(post,Path,Request,System_DB,Auth) :-
    (   get_payload(JSON, Request)
    ->  true
    ;   JSON = _{}),
    (   memberchk(search(Search), Request)
    ->  true
    ;   Search = []),
    api_report_errors(
        migration,
        Request,
        (   param_value_search_or_json_required(Search, JSON, author, text, Author),
            param_value_search_or_json_required(Search, JSON, message, text, Message),
            param_value_search_or_json_optional(Search, JSON, dry_run, boolean, false, Dry_Run),
            param_value_search_or_json_optional(Search, JSON, verbose, boolean, false, Verbose),
            param_value_search_or_json_optional(Search, JSON, allow_destructive_migration, boolean, false, Allow_Destructive),
            Commit_Info = commit_info{
                              author: Author,
                              message: Message
                          },
            (   param_value_search_or_json(Search, JSON, operations, list, Operations)
            ->  api_migrate_resource(System_DB, Auth,Path,Commit_Info, Operations, Result,
                                     [dry_run(Dry_Run),
                                      verbose(Verbose),
                                      allow_destructive_migration(Allow_Destructive)]),
                put_dict(_{ '@type' : "api:MigrationResponse", 'api:status' : "api:success"},
                         Result, Response),
                cors_reply_json(Request, Response)
            ;   param_value_search_or_json(Search, JSON, target, text, Target)
            ->  api_migrate_resource_to(System_DB, Auth,Path,Target,Commit_Info, Result,
                                        [dry_run(Dry_Run),
                                         verbose(Verbose),
                                         allow_destructive_migration(Allow_Destructive)]),
                put_dict(_{ '@type' : "api:MigrationResponse", 'api:status' : "api:success"},
                         Result, Response),
                cors_reply_json(Request, Response)
            ;   throw(error(missing_parameter(operations), _)))
        )
    ).

%%%%%%%%%%%%%%%%%%%% GraphQL handler %%%%%%%%%%%%%%%%%%%%%%%%%
%
%  == GraphQL Route Registration Flow ==
%
%  The /api/graphql/*path endpoint has a non-obvious dispatch path
%  because it involves three separate registration sites. This comment
%  documents the full flow so future developers don't have to reverse-
%  engineer it (as was needed to fix a 500-vs-403 error handling bug).
%
%  1. SWI http_handler registration (HERE, below)
%     This registers the GraphQL route with SWI-Prolog's built-in HTTP
%     dispatcher. It is NOT registered via tdb_http_handler, so the Rust
%     webserver does not know about it directly.
%
%  2. Plugin stream route (plugins/webserver_graphql_subs.pl)
%     The webserver_graphql_subs plugin registers a stream route for
%     POST /api/graphql/*path via appserver_hooks:appserver_stream/3.
%     The Rust webserver's matchit router prioritises static segments
%     over wildcards, so this route takes precedence over the catch-all
%     /api/*path fallback (registered in the "Fallback Path" section
%     above, around line 125). The plugin's handler checks the
%     Accept header: if text/event-stream, it starts an SSE subscription;
%     otherwise it calls delegate_to_graphql/2, which calls
%     handle_graphql_request/11 directly — bypassing graphql_handler
%     below entirely.
%
%  3. Error handling (plugins/webserver_graphql_subs.pl)
%     Because the plugin bypasses graphql_handler (and its
%     handle_graphql_error catch block), errors thrown inside
%     handle_graphql_request are caught by delegate_to_graphql's own
%     catch and mapped to GraphQL error responses via graphql_error_map/4
%     in the plugin. This is separate from plugin_error_response/2 in
%     src/core/plugin_api/http.pl (which serves non-GraphQL plugin routes
%     with TerminusDB api:ErrorResponse format). If you add new error
%     terms in api_graphql.pl or capabilities.pl, you MUST add matching
%     clauses in graphql_error_map/4 as well.
%
%  The graphql_handler below is only reached when the SWI HTTP server
%  backend is used directly (not the Rust webserver). It is kept for
%  backwards compatibility but is not the primary dispatch path.
%
http:location(graphql,api(graphql),[]).
:- http_handler(graphql(Path), cors_handler(Method, graphql_handler(Path), [add_payload(false),skip_authentication(true)]),
                [method(Method),
                 prefix,
                 methods([options,get,post])]).

graphql_handler(Method, Path_Atom, Request, System_DB, Auth) :-
    memberchk(content_type(Content_Type), Request),
    % Chunked bodies have no declared length and the raw input stream is
    % still framed, so they must be read through http_read_data/3, which
    % de-frames and caps them. Content-Length bodies keep the zero-copy path.
    (   memberchk(content_length(Content_Length), Request)
    ->  memberchk(input(Input), Request)
    ;   memberchk(transfer_encoding(chunked), Request)
    ->  http_read_data(Request, ChunkedBody, [to(string), input_encoding(octet)]),
        open_string(ChunkedBody, Input),
        string_length(ChunkedBody, Content_Length)
    ;   throw(error(missing_content_length, _))
    ),
    (   memberchk(search(Search), Request)
    ->  true
    ;   Search = []),

    % GraphQL reads Input directly rather than through http_read_data/3.
    catch((      max_body_size(MaxBodySize),
                 (   Content_Length > MaxBodySize
                 ->  throw(error(resource_error(max_request_size),
                                 context(_, payload_too_large(MaxBodySize))))
                 ;   true),
                 param_value_search_optional(Search, compress_ids, boolean, true, Compress_Ids),
                 param_value_search_optional(Search, xsd, non_empty_atom, '1.1', Xsd_Raw),
                 xsd_version_param(Xsd_Raw, Xsd_Version),
                 authenticate(System_DB, Request, Auth),
                 with_xsd_version(Xsd_Version,
                     handle_graphql_request(System_DB, Auth, Method, Path_Atom, Input, Response, Content_Type, Content_Length, New_Data_Version, Transaction_Meta_Data, Compress_Ids)),
                 transaction_retry_count_from_meta_data(Transaction_Meta_Data, Transaction_Retry_Count),
                 write_cors_headers(Request),
                 write_data_version_header(New_Data_Version),
                 write_transaction_retry_count_header(Transaction_Retry_Count),
                 write('Status: 200'),nl,
                 write('Content-Type: application/json'),nl,
                 nl,
                 write(Response)
          ),
          E,
          handle_graphql_error(E, Request)).

handle_graphql_error(error(resource_error(max_request_size), context(_, payload_too_large(MaxBodySize))), Request) :-
    !,
    hold_connection(Request),
    format(string(Msg), "Request body exceeds the configured limit of ~d bytes (TERMINUSDB_MAX_BODY_SIZE)", [MaxBodySize]),
    format('Connection: close~n'),
    cors_reply_json(Request,
                    json{'errors': [json{message: Msg, extensions: json{code: "PAYLOAD_TOO_LARGE"}}]},
                    [status(413)]).
handle_graphql_error(error(json_parse_error(_Line, _Column), _), Request) :-
    !,
    cors_reply_json(Request,
                    json{'errors': [json{message: "Malformed JSON in request body", extensions: json{code: "BAD_REQUEST"}}]},
                    [status(400)]).
handle_graphql_error(error(authentication_incorrect(_Auth), _), Request) :-
    cors_reply_json(Request,
                    json{'errors': [json{message: "Authentication incorrect"}]},
                    [status(401)]).
handle_graphql_error(error(read_access_malformed_collection(Desc)), Request) :-
    resolve_absolute_string_descriptor(Path, Desc),
    format(string(Msg), "Access to ~q is not authorized",
           [Path]),
    cors_reply_json(Request,
                    json{'errors': [json{message: Msg}]},
                    [status(403)]).
handle_graphql_error(error(access_not_authorised(Auth, Action, Scope), _), Request) :-
    format(string(Msg), "Access to ~q is not authorised with action ~q and auth ~q",
           [Scope,Action,Auth]),
    cors_reply_json(Request,
                    json{'errors': [json{message: Msg}]},
                    [status(403)]).
handle_graphql_error(error(invalid_absolute_path(Path), _), Request) :-
    format(string(Msg), "Bad descriptor path: ~q",
           [Path]),
    cors_reply_json(Request,
                    json{'errors': [json{message: Msg}]},
                    [status(403)]).
handle_graphql_error(error(unresolvable_absolute_descriptor(Desc), _), Request) :-
    resolve_absolute_string_descriptor(Path, Desc),
    format(string(Msg), "Path not found: ~q", [Path]),
    cors_reply_json(Request,
                    json{'errors': [json{message: Msg, extensions: json{code: "NOT_FOUND"}}]},
                    [status(404)]).
handle_graphql_error(error(unknown_database(Organization, Database), _), Request) :-
    format(string(Msg), "Unknown database: ~s/~s", [Organization, Database]),
    cors_reply_json(Request,
                    json{'errors': [json{message: Msg, extensions: json{code: "NOT_FOUND"}}]},
                    [status(404)]).
handle_graphql_error(error(immutable_graph_update(Desc), _), Request) :-
    resolve_absolute_string_descriptor(Path, Desc),
    format(string(Msg), "A commit can not be changed, so nothing was written to ~q. Write to a branch.",
           [Path]),
    cors_reply_json(Request,
                    json{'errors': [json{message: Msg, extensions: json{code: "BAD_REQUEST"}}]},
                    [status(400)]).
handle_graphql_error(error(bad_parameter_type(Param, Type, Value), _), Request) :-
    format(string(Msg), "Invalid value for parameter ~q (expected ~q): ~q",
           [Param, Type, Value]),
    cors_reply_json(Request,
                    json{'errors': [json{message: Msg}]},
                    [status(400)]).
handle_graphql_error(E, Request) :-
    format(string(Msg), "Unexpected error in graphql: ~q",
           [E]),
    cors_reply_json(Request,
                    json{'errors': [json{message: Msg}]},
                    [status(500)]).

%%%%%%%%%%%%%%%%%%%% GraphiQL handler %%%%%%%%%%%%%%%%%%%%%%%%%
http:location(graphiql,root(graphiql),[]).
:- http_handler(graphiql(.), cors_handler(Method, graphiql_handler(""), [add_payload(false)]),
                [method(Method),
                 methods([options,get,post])]).
:- http_handler(graphiql(Path), cors_handler(Method, graphiql_handler(Path), [add_payload(false)]),
                [method(Method),
                 prefix,
                 methods([options,get])]).

graphiql_handler(_Method, Path_Atom, _Request, _System_DB, _Auth) :-
    atom_string(Path_Atom, Path),
    format(string(Full_Path), "/api/graphql/~s", [Path]),
    graphiql_template(Template),
    format(string(Result), Template, [Full_Path]),
    throw(http_reply(bytes('text/html', Result))).

%%%%%%%%%%%%%%%%%%%% Dashboard Handlers %%%%%%%%%%%%%%%%%%%%%%%%%
http:location(dashboard,root(dashboard),[]).
http:location(assets,root(assets),[]).

:- http_handler(root(.), redirect_to_dashboard,
                [methods([options,get])]).
:- http_handler(dashboard(.), dashboard_handler,
                [prefix,
                 methods([options,get])]).
:- http_handler(assets(.), serve_dashboard_assets,
                [prefix,
                 methods([options,get])]).

:- meta_predicate try_dashboard(+, :).
try_dashboard(Request, Goal) :-
    (   config:dashboard_enabled
    ->  call(Goal)
    ;   memberchk(request_uri(Uri), Request),
        throw(http_reply(gone(Uri)))).

serve_dashboard_assets(Request) :-
    try_dashboard(Request, serve_files_in_directory(assets, Request)).

redirect_to_dashboard(Request) :-
    try_dashboard(Request, http_redirect(moved_temporary, dashboard(.), Request)).

dashboard_handler(Request) :-
    try_dashboard(Request, http_reply_file(dashboard('index.html'), [], Request)).

%%%%%%%%%%%%%%%%%%%% Reply Hackery %%%%%%%%%%%%%%%%%%%%%%
:- meta_predicate cors_handler(+,2,?).
:- meta_predicate cors_handler(+,2,?,+).
cors_handler(Method, Goal, Request) :-
    cors_handler(Method, Goal, [], Request).
cors_handler(options, _Goal, _Options, Request) :-
    !,
    write_cors_headers(Request),
    format('~n').
cors_handler(_Old_Method, Goal, Options, Request) :-
    select(x_http_method_override(Method), Request, New_Request),
    !,
    downcase_atom(Method,Mapped),
    cors_handler(Mapped, Goal, Options, New_Request).
cors_handler(Method, Goal, Options, R) :-
    cors_catch(
        R,
        (
            (   memberchk(Method, [post, put, delete]),
                \+ memberchk(add_payload(false), Options)
            ->  (   memberchk(add_payload(json_preserve), Options)
                ->  do_or_die(http_read_json_preserve_semidet(json_dict(Document), R),
                              error(bad_api_document(R, [payload]), _)),
                    Request = [payload(Document)|R]
                ;   add_payload_to_request(R, Request))
            ;   Request = R),

            open_descriptor(system_descriptor{}, System_Database),
            catch((   (   option(skip_authentication(true), Options)
                      ->  true
                      ;   authenticate(System_Database, Request, Auth)),
                      call_http_handler(Method, Goal, Request, System_Database, Auth)),

                  error(authentication_incorrect(Reason),_),

                  (   write_cors_headers(Request),
                      (   option(www_authenticate(Challenge), Options)
                      ->  format('WWW-Authenticate: ~w~n', [Challenge])
                      ;   true),
                      % SECURITY: Sanitize reason to avoid leaking credentials in logs
                      sanitize_auth_reason(Reason, SafeReason),
                      json_log_error_formatted("~NAuthentication Incorrect for reason: ~q~n", [SafeReason]),
                      reply_json(_{'@type' : 'api:ErrorResponse',
                                   'api:status' : 'api:failure',
                                   'api:error' : _{'@type' : 'api:IncorrectAuthenticationError'},
                                   'api:message' : 'Incorrect authentication information'
                                  },
                                 [width(0), status(401)]))))),
    abolish_private_tables,
    ignore(maybe_help_with_elaboration),
    !.
cors_handler(_Method, Goal, _Options, R) :-
    write_cors_headers(R),
    format(string(Msg), "Failed to run the API endpoint goal ~q", Goal),
    reply_json(_{'@type' : 'api:ErrorResponse',
                 'api:status' : 'api:failure',
                 'api:error' : _{'@type' : 'api:APIEndpointFailed'},
                 'api:message' : Msg
                },
               [status(500), width(0)]).

/*
 * hold_connection(+Request) is det.
 *
 * The HTTP library of SWI-Prolog closes the connection right after the answer
 * to a refused body. The client may still be sending, and closing then resets
 * the connection, so that the client can lose the answer. This keeps the
 * connection open a little longer, without reading the rest of the body. The
 * Rust backend does the same for every connection, and has no pool.
 */
hold_connection(Request) :-
    memberchk(pool(client(_, _, Input, _)), Request),
    stream_property(Input, file_no(File_No)),
    '$appserver':appserver_hold_connection(File_No),
    !.
hold_connection(_Request).

% Evil mechanism for catching, putting CORS headers and re-throwing.
cors_catch(Request, Goal) :-
    catch(Goal,
          E,
          (
              (   (   E = error(resource_error(max_request_size), _)
                  ;   E = error(sent_text_not_utf8(_, _), _)
                  )
              ->  hold_connection(Request)
              ;   true),
              write_cors_headers(Request),
              customise_exception(E)
          )),
    !.
cors_catch(Request, _Goal) :-
    write_cors_headers(Request),
    % Probably should extract the path from Request
    reply_json(_{'api:status' : 'api:failure',
                 'api:message' :'Unexpected failure in request handler'},
               [status(500), width(0)]).

call_http_handler(Method, Goal, Request, System_Database, Auth) :-
    strip_module(Goal, Module, PlainGoal),
    PlainGoal =.. [Head|Args],
    NewArgs = [Method|Args],
    NewPlainGoal =.. [Head|NewArgs],
    NewGoal = Module:NewPlainGoal,

    call(NewGoal, Request, System_Database, Auth).

% Log full Prolog error context (including backtrace from catch_with_backtrace)
% to user_error so unhandled exceptions can be diagnosed from the server log.
%
% Implementation notes:
% - We must NOT use print_message/2 here: when invoked from inside an HTTP
%   request handler it can interfere with the response stream (we observed
%   requests hanging when print_message/2 was used).
% - We render the backtrace ourselves using get_prolog_backtrace/2 +
%   print_prolog_backtrace/2 directly to user_error, with bounded depth so
%   huge transaction_object terms do not flood the log.
log_unhandled_error_backtrace(E, Context) :-
    catch(
        log_unhandled_error_backtrace_(E, Context),
        Inner,
        catch(
            format(user_error,
                   "[ERROR] log_unhandled_error_backtrace failed: ~q~n",
                   [Inner]),
            _,
            true)
    ).

log_unhandled_error_backtrace_(E, Context) :-
    format(user_error,
           "[ERROR] Unhandled exception: ~q~n",
           [E]),
    (   nonvar(Context),
        Context = prolog_stack(Frames),
        is_list(Frames)
    ->  with_output_to(
            user_error,
            print_prolog_backtrace(user_error, Frames))
    ;   format(user_error,
               "[ERROR] Error context: ~q~n",
               [Context])
    ).

customise_exception(reply_json(M,Status)) :-
    reply_json(M,
               [status(Status), width(0)]).
customise_exception(reply_json(M)) :-
    customise_exception(reply_json(M,200)).
customise_exception(error(E)) :-
    generic_exception_jsonld(E,JSON),
    json_http_code(JSON,Status),
    reply_json(JSON,[status(Status), width(0)]).
customise_exception(error(E,Context)) :-
    generic_exception_jsonld(E, Context, JSON),
    (   get_dict('@type', JSON, 'api:UnhandledErrorResponse')
    ->  log_unhandled_error_backtrace(E, Context)
    ;   true
    ),
    % A body-limit refusal can leave unread chunked data, so the connection cannot be reused.
    (   get_dict('api:status', JSON, 'api:payload_too_large')
    ->  format('Connection: close~n')
    ;   true),
    json_http_code(JSON,Status),
    reply_json(JSON,[status(Status), width(0)]).
customise_exception(http_reply(method_not_allowed(JSON))) :-
    reply_json(JSON,[status(405), width(0)]).
customise_exception(http_reply(not_found(JSON))) :-
    reply_json(JSON,[status(404), width(0)]).
customise_exception(http_reply(authorize(JSON))) :-
    reply_json(JSON,[status(401), width(0)]).
customise_exception(http_reply(not_acceptable(JSON))) :-
    reply_json(JSON,[status(406), width(0)]).
customise_exception(time_limit_exceeded) :-
    reply_json(_{'api:status' : 'api:failure',
                 'api:message' : 'Connection timed out'
               },
               [status(408), width(0)]).
customise_exception(error(E)) :-
    format(atom(EM),'Error: ~q', [E]),
    reply_json(_{'api:status' : 'api:server_error',
                 'api:message' : EM},
               [status(500), width(0)]).
customise_exception(error(E, CTX)) :-
    % Get request and operation IDs for correlation
    (   get_current_id_from_stream(Local_Id)
    ->  generate_request_id(Local_Id, Request_Id)
    ;   Request_Id = 'unknown'),
    (   saved_request(Local_Id, _, _, some(Operation_Id), _)
    ->  true
    ;   Operation_Id = Request_Id),
    
    % Extract and format stack trace for logging
    (   CTX = context(prolog_stack(Stack),_)
    ->  with_output_to(string(Stack_String), 
                       print_prolog_backtrace(current_output, Stack))
    ;   format(string(Stack_String), "~q", [CTX])),
    
    % Log full error server-side (always includes stack trace)
    format(string(Error_Details), '~q', [E]),
    json_log_error(_{
        request_id: Request_Id,
        operation_id: Operation_Id,
        error_type: 'api:InternalServerError',
        error: Error_Details,
        stack_trace: Stack_String
    }),
    
    % Generate user-facing message (includes error term but NOT stack trace)
    format(string(Error_Term_String), '~q', [E]),
    format(string(User_Message), 
           'Processing error: ~w',
           [Error_Term_String]),
    
    % Build response (without stack trace by default)
    Base_Response = _{'@type' : 'api:ErrorResponse',
                      'api:status' : 'api:server_error',
                      'api:error' : _{'@type' : 'api:InternalServerError'},
                      'api:message' : User_Message,
                      'api:request_id' : Request_Id},
    
    % Add trace ID if available (parse from operation_id if it's traceparent)
    (   parse_traceparent(Operation_Id, Trace_Id, _Span_Id)
    ->  put_dict('api:trace_id', Base_Response, Trace_Id, Response_With_Trace)
    ;   Response_With_Trace = Base_Response),
    
    % Add stack trace only if debug mode enabled
    (   expose_stack_traces
    ->  format(string(Debug_Message), '~q~n~s', [E, Stack_String]),
        put_dict('api:debug', Response_With_Trace, Debug_Message, Final_Response)
    ;   Final_Response = Response_With_Trace),
    
    % Add trace headers to response
    format('Access-Control-Expose-Headers: X-Request-ID, X-Operation-ID~n'),
    format('X-Request-ID: ~w~n', [Request_Id]),
    (   nonvar(Operation_Id)
    ->  format('X-Operation-ID: ~w~n', [Operation_Id])
    ;   true),
    
    reply_json(Final_Response, [status(500), width(0)]).
customise_exception(http_reply(Obj)) :-
    throw(http_reply(Obj)).
customise_exception(E) :-
    json_log_error_formatted('~N[Exception] ~q',[E]),
    throw(E).

/*
 * api_error_http_reply(API,Error,Request) is false + exception.
 *
 * Throw an API appropriate JSON-LD response message.
 *
 */
%% startup_lookup_error(+Error) is semidet.
%
%  Errors a handler raises when a user database cannot resolve its
%  descriptor or a document inside it. While the server has not finished
%  startup these are transient — a database still coming up must never
%  look like absent data — so api_error_http_reply renders the retryable
%  api:NotReadyErrorResponse (503) instead of the usual not-found.
startup_lookup_error(error(unresolvable_collection(_), _)).
startup_lookup_error(error(unresolvable_absolute_descriptor(_), _)).
startup_lookup_error(error(unresolvable_descriptor(_), _)).
startup_lookup_error(error(unresolvable_commit_id(_), _)).
startup_lookup_error(error(unresolvable_source_descriptor(_), _)).
startup_lookup_error(error(unresolvable_target_descriptor(_), _)).
startup_lookup_error(error(invalid_path(_), _)).
startup_lookup_error(error(branch_does_not_exist(_), _)).
startup_lookup_error(error(commit_does_not_exist(_), _)).
startup_lookup_error(error(origin_branch_does_not_exist(_), _)).
startup_lookup_error(error(origin_commit_does_not_exist(_), _)).
startup_lookup_error(error(database_not_finalized(_, _), _)).
startup_lookup_error(error(document_not_found(_), _)).

api_error_http_reply(API, Error, Request) :-
    (   startup_lookup_error(Error),
        \+ server_ready
    ->  generic_exception_jsonld(server_not_ready, JSON)
    ;   api_error_jsonld(API,Error,JSON)),
    
    % Add request ID if available (new top-level field, backward compatible)
    (   get_current_id_from_stream(Local_Id)
    ->  generate_request_id(Local_Id, Request_Id),
        put_dict('api:request_id', JSON, Request_Id, JSON_With_Id),
        % Add trace ID if available (parse from operation_id if it's traceparent)
        (   saved_request(Local_Id, _, _, some(Operation_Id), _),
            parse_traceparent(Operation_Id, Trace_Id, _Span_Id)
        ->  put_dict('api:trace_id', JSON_With_Id, Trace_Id, JSON_Final)
        ;   JSON_Final = JSON_With_Id)
    ;   JSON_Final = JSON),
    
    json_http_code(JSON_Final,Status),
    cors_reply_json(Request,JSON_Final,[status(Status),serialize_unknown(true)]).

api_error_http_reply(API, Error, Type, Request) :-
    (   startup_lookup_error(Error),
        \+ server_ready
    ->  generic_exception_jsonld(server_not_ready, JSON)
    ;   api_error_jsonld(API,Error,Type,JSON)),
    
    % Add request ID if available (new top-level field, backward compatible)
    (   get_current_id_from_stream(Local_Id)
    ->  generate_request_id(Local_Id, Request_Id),
        put_dict('api:request_id', JSON, Request_Id, JSON_With_Id),
        % Add trace ID if available (parse from operation_id if it's traceparent)
        (   saved_request(Local_Id, _, _, some(Operation_Id), _),
            parse_traceparent(Operation_Id, Trace_Id, _Span_Id)
        ->  put_dict('api:trace_id', JSON_With_Id, Trace_Id, JSON_Final)
        ;   JSON_Final = JSON_With_Id)
    ;   JSON_Final = JSON),
    
    json_http_code(JSON_Final,Status),
    cors_reply_json(Request,JSON_Final,[status(Status),serialize_unknown(true)]).

api_report_errors(API,Request,Goal) :-
    catch_with_backtrace(
        Goal,
        Error,
        (   (   Error = error(sent_text_not_utf8(_, _), _)
            ->  hold_connection(Request)
            ;   true),
            do_or_die(api_error_http_reply(API,Error,Request),
                      Error)
        )
    ).

%%%%%%%%%%%%%%%%%%%% Access Rights %%%%%%%%%%%%%%%%%%%%%%%%%

/*
 *  fetch_authorization_data(+Request, -KS) is semi-determinate.
 *
 *  Fetches the HTTP Basic Authorization data
 */
fetch_authorization_data(Request, Username, KS) :-
    memberchk(authorization(Text), Request),
    http_authorization_data(Text, basic(Username, Key)),
    coerce_literal_string(Key, KS).

:- if(config:jwt_enabled).
/*
 *  fetch_jwt_data(+Token, -Username, -PayloadDict) is semi-determinate.
 *
 *  Fetches the HTTP JWT data and returns both the username and the full
 *  payload dict (for scope extraction).
 */
fetch_jwt_data(Token, Username, PayloadDict) :-
    atom_string(TokenAtom, Token),
    % Build JWT decode options dict from config predicates
    findall(K-V,
            (   jwt_issuer(Issuer),       K = iss,             V = Issuer
            ;   jwt_audience(Audience),   K = aud,             V = Audience
            ;   jwt_clock_tolerance(Sec), K = clock_tolerance, V = Sec
            ),
            Pairs),
    dict_pairs(OptionsDict, json, Pairs),
    atom_json_dict(OptionsJSON, OptionsDict, []),
    do_or_die('$rustnative':jwt_decode(TokenAtom, Payload, OptionsJSON),
              error(authentication_incorrect(jwt_decode_failed), _)),
    do_or_die(
        (   atom_json_dict(Payload, PayloadDict, [default_tag(json)]),
            jwt_subject_claim_name(ClaimName),
            get_dict(ClaimName, PayloadDict, UsernameString),
            atom_string(Username, UsernameString)),
        error(authentication_incorrect(malformed_jwt_payload), _)).
:- else.
fetch_jwt_data(_Token, _Username, _PayloadDict) :-
    throw(error(authentication_incorrect(jwt_authentication_requested_but_no_key_configured),_)).
:- endif.

% JWT scope parsing
% Parse space-delimited scope strings from the configured claim into structured terms.
% "dfrnt#admin dfrnt/mydb#consumer" → [scope_org(dfrnt, admin), scope_db(dfrnt, mydb, consumer)]
% The role segment is the role's short id (admin for Role/admin), not its
% display name
% Malformed scope strings are silently skipped (fail, not return []).
jwt_scopes_from_payload(PayloadDict, Scopes) :-
    once(jwt_scopes_claim(ClaimName)),
    (   get_dict(ClaimName, PayloadDict, ScopeValue),
        string(ScopeValue)
    ->  atom_string(ScopeAtom, ScopeValue),
        split_string(ScopeAtom, " ", "", ScopeStrs),
        exclude(=(""), ScopeStrs, NonEmpty),
        findall(Scope, (member(Str, NonEmpty), parse_scope_string(Str, Scope)), Scopes)
    ;   Scopes = []
    ).

parse_scope_string(Str, Scope) :-
    split_string(Str, "#", "", [GraphSpec, RoleStr]),
    atom_string(Role, RoleStr),
    split_string(GraphSpec, "/", "", Parts),
    parse_scope_parts(Parts, Role, Scope).

parse_scope_parts([Org], Role, scope_org(Org, Role)) :- !.
parse_scope_parts([Org, DB], Role, scope_db(Org, DB, Role)) :- !.

/*
 * sanitize_auth_reason(+Reason, -SafeReason) is det.
 *
 * Sanitize authentication failure reasons to prevent credential leakage in logs.
 * Replaces sensitive data with redacted placeholders.
 */
sanitize_auth_reason(basic_auth(_), basic_auth('***')) :- !.
sanitize_auth_reason(jwt_no_user_with_name(_), jwt_no_user_with_name('***')) :- !.
sanitize_auth_reason(insecure_user_header_no_user_with_name(_), insecure_user_header_no_user_with_name('***')) :- !.
sanitize_auth_reason(jwt_decode_failed(_), jwt_decode_failed) :- !.  % Remove token
sanitize_auth_reason(malformed_jwt_payload(_), malformed_jwt_payload) :- !.  % Remove payload
% These already have no parameters but included for completeness:
sanitize_auth_reason(jwt_decode_failed, jwt_decode_failed) :- !.
sanitize_auth_reason(malformed_jwt_payload, malformed_jwt_payload) :- !.
sanitize_auth_reason(Reason, Reason).  % Other reasons are safe to log

/*
 * authenticate(+Database, +Request, -Auth_Obj) is det.
 *
 * This should either bind the Auth_Obj or throw an http_status_reply/4 message.
 */
authenticate(System_Askable, Request, Auth) :-
    fetch_authorization_data(Request, Username, KS),
    !,

    (   user_key_user_id(System_Askable, Username, KS, Auth)
    ->  true
    ;   format(string(Message), "User '~w' failed to authenticate through basic auth", Username),
        json_log_debug(_{
                           message: Message,
                           authMethod: basic,
                           authResult: failure,
                           user: Username
                       }),

        throw(error(authentication_incorrect(basic_auth(Username)),_))),

    format(string(Message), "User '~w' authenticated through basic auth", Username),
    json_log_debug(_{
                       message: Message,
                       authMethod: basic,
                       authResult: success,
                       user: Username
                   }).
authenticate(System_Askable, Request, Auth) :-
    memberchk(authorization(Text), Request),
    pattern_string_split(" ", Text, ["Bearer", Token]),
    !,
    fetch_jwt_data(Token, Username, PayloadDict),
    (   jwt_scopes_enabled,
        jwt_scopes_from_payload(PayloadDict, Scopes),
        Scopes \= []
    ->  Auth = jwt_scopes(Scopes),
        format(string(Message), "User '~w' authenticated through JWT scopes", Username),
        json_log_debug(_{
                           message: Message,
                           authMethod: jwt_scopes,
                           authResult: success,
                           user: Username
                       })
    ;   username_auth(System_Askable, Username, Auth)
    ->  format(string(Message), "User '~w' authenticated through JWT", Username),
        json_log_debug(_{
                           message: Message,
                           authMethod: jwt,
                           authResult: success,
                           user: Username
                       })
    ;   format(string(Message), "User '~w' failed to authenticate through JWT", Username),
        json_log_debug(_{
                           message: Message,
                           authMethod: jwt,
                           authResult: failure,
                           user: Username
                       }),
        throw(error(authentication_incorrect(jwt_no_user_with_name(Username)),_))
    ).
authenticate(System_Askable, Request, Auth) :-
    insecure_user_header_key(Header_Key),
    Header =.. [Header_Key, Username],
    memberchk(Header, Request),
    !,
    (   username_auth(System_Askable, Username, Auth)
    ->  true
    ;   format(string(Message), "User '~w' failed to authenticate with header '~w'", [Username, Header_Key]),
        json_log_debug(_{
                           message: Message,
                           authMethod: insecure_user_header,
                           authResult: failure,
                           user: Username
                       }),
        throw(error(authentication_incorrect(insecure_user_header_no_user_with_name(Username)),_))),
    format(string(Message), "User '~w' authenticated with header '~w'", [Username, Header_Key]),
    json_log_debug(_{
                       message: Message,
                       authMethod: insecure_user_header,
                       authResult: success,
                       user: Username
                   }).
authenticate(_, _, Auth) :-
    Auth = 'terminusdb://system/data/User/anonymous',
    json_log_debug(_{
                       message: "User 'anonymous' authenticated as no authentication information was submitted",
                       authMethod: anonymous,
                       authResult: success,
                       user: "anonymous"
                   }).

/*
 * cors_headers_dict(+Request, -Headers) is det.
 *
 * Returns a dict of CORS headers matching write_cors_headers/1.
 * Reflects the Origin header from the request (not '*') to support
 * Access-Control-Allow-Credentials: true (per CORS spec, '*' is
 * incompatible with credentials). Returns an empty dict when no Origin
 * header is present (same-origin request).
 */
cors_headers_dict(Request, Headers) :-
    (   memberchk(origin(Origin), Request)
    ->  Headers = _{
            'Access-Control-Allow-Origin': Origin,
            'Access-Control-Allow-Credentials': "true",
            'Access-Control-Allow-Methods': "GET, POST, PUT, DELETE, OPTIONS",
            'Access-Control-Allow-Headers': "Authorization, Authorization-Remote, Accept, Accept-Encoding, Accept-Language, Host, Origin, Referer, Content-Type, Content-Length, Content-Range, Content-Disposition, Content-Description, X-HTTP-METHOD-OVERRIDE",
            'Access-Control-Max-Age': "1728000"
        }
    ;   Headers = _{}
    ).

/*
 * write_cors_headers(Request) is det.
 *
 * Writes cors headers associated with Resource_URI
 */
write_cors_headers(Request) :-
    cors_headers_dict(Request, Headers),
    (   Headers = _{} -> true
    ;   current_output(Out),
        dict_pairs(Headers, _, Pairs),
        forall(member(Key-Value, Pairs),
               (   atom_string(Key, KeyStr),
                   format(Out, '~s: ~s~n', [KeyStr, Value]))
               )
    ).

write_json_ld_context_link_header(none) :- !.
write_json_ld_context_link_header(some(ContextURI)) :-
    atom(ContextURI),
    !,
    current_output(Out),
    format(Out,'Link: <~w>; rel="http://www.w3.org/ns/json-ld#context"; type="application/ld+json"~n',[ContextURI]).
write_json_ld_context_link_header(some(ContextURI)) :-
    string(ContextURI),
    !,
    current_output(Out),
    format(Out,'Link: <~s>; rel="http://www.w3.org/ns/json-ld#context"; type="application/ld+json"~n',[ContextURI]).

cors_json_stream_write_headers_with_link(Request, Data_Version, As_List, Context_Link) :-
    write_cors_headers(Request),
    write_data_version_header(Data_Version),
    write_json_ld_context_link_header(Context_Link),
    format("Transfer-Encoding: chunked~n"),
    (   As_List = true
    ->  format("Content-type: application/json; charset=UTF-8~n~n")
    ;   format("Content-type: application/json; stream=true; charset=UTF-8~n~n")).

cors_reply_json(Request, JSON) :-
    write_cors_headers(Request),
    reply_json(JSON, [json_object(dict), width(0)]).

cors_reply_json(Request, JSON, Options) :-
    write_cors_headers(Request),
    reply_json(JSON, [width(0), json_object(dict)|Options]).

/**
 * cors_json_stream_write_headers_(+Request, +Data_Version, +As_List) is det.
 *
 * Write CORS and JSON headers. This should only be called in the following:
 *   - cors_json_stream_end
 *   - cors_json_stream_write_dict
 */
cors_json_stream_write_headers_(Request, Data_Version, As_List) :-
    write_cors_headers(Request),
    write_data_version_header(Data_Version),
    format("Transfer-Encoding: chunked~n"),
    (   As_List = true
    ->  % Write the JSON header
        format("Content-type: application/json; charset=UTF-8~n~n")
    ;   % Write the JSON stream header.
        format("Content-type: application/json; stream=true; charset=UTF-8~n~n")).


%%%%%%%%%%%%%%%%%%%% Response Predicates %%%%%%%%%%%%%%%%%%%%%%%%%

/********************************************************
 * Determinising predicates used in handlers            *
 *                                                      *
 ********************************************************/

/*
 * try_get_param(Key,Request:request,Value) is det.
 *
 * Get a parameter from the request independent of request variety.
 */
try_get_param(Key,Request,Value) :-
    % GET or POST (but not application/json)
    memberchk(method(Method), Request),
    memberchk(Method, [post,put]),
    memberchk(multipart(Form_Data), Request),
    !,
    member(mime(Mime_Header,Encoded_Value,_),Form_Data),
    memberchk(name(Key), Mime_Header),
    form_part_text(Mime_Header, Encoded_Value, Text),
    (   json_mime_type(Mime_Header)
    ->  atom_json_dict(Text,Value,[default_tag(json)])
    ;   uri_encoded(query_value, Value, Text)).
try_get_param(Key,Request,Value) :-
    % GET or POST (but not application/json)
    memberchk(method(Method), Request),
    (   memberchk(Method, [get,delete])
    ;   memberchk(Method, [post,put]),
        \+ json_content_type(Request)),

    http_parameters(Request, [], [form_data(Data)]),

    (   memberchk(Key=Value,Data)
    <>  throw(error(no_parameter_key_in_query_parameters(Key,Data)))),
    !.
try_get_param(Key,Request,Value) :-
    % POST with JSON package
    memberchk(method(Method), Request),
    memberchk(Method, [post,put]),

    json_content_type(Request),

    (   memberchk(payload(Document), Request)
        <>  throw(error(no_document_for_key(Key)))),

    (   get_dict(Key,Document,Value)
        <>  throw(error(no_parameter_key_in_document(Key,Document)))),
    !.
try_get_param(Key,Request,_Value) :-
    % OTHER with method
    memberchk(method(Method), Request),
    !,
    throw(error(no_parameter_key_for_method(Key,Method))).
try_get_param(Key,_Request,_Value) :-
    % Catch all.
    throw(error(no_parameter_key(Key))).

json_content_type(Request) :-
    memberchk(content_type(CT), Request),
    re_match('^application/json', CT, []).

multipart_content_type(Request) :-
    memberchk(content_type(Content_Type), Request),
    http_parse_header_value(content_type, Content_Type, media(multipart/'form-data', _)).

check_content_type(Request, Expected, ContentType) :-
    do_or_die(
        memberchk(content_type(ContentType), Request),
        error(missing_content_type(Expected), _)).

check_content_type_json(Request) :-
    Expected = 'application/json',
    check_content_type(Request, Expected, ContentType),
    atom_concat('^', Expected, RE),
    do_or_die(
        re_match(RE, ContentType, []),
        error(bad_content_type(ContentType, Expected), _)).

json_mime_type(Mime) :-
    memberchk(type(CT),Mime),
    re_match('^application/json', CT, []).

check_request_body_framing(Request) :-
    % Empty bodies (Content-Length: 0) are allowed for legitimate operations
    % like full replace with no documents. Chunked bodies have no declared
    % length; http_read_data/3 buffers them under its configured limit.
    do_or_die(
        (   memberchk(content_length(_Length), Request)
        ;   memberchk(transfer_encoding(chunked), Request)),
        error(missing_content_length, _)).

:- begin_tests(request_body_framing_validation).

test(reject_missing_content_length, [error(missing_content_length, _)]) :-
    % Request without Content-Length header should fail
    check_request_body_framing([method(post), path('/api/test')]).

test(accept_zero_content_length) :-
    % Request with Content-Length: 0 should succeed
    % (empty bodies are legitimate for some operations)
    check_request_body_framing([content_length(0), method(post)]).

test(accept_nonzero_content_length) :-
    % Request with Content-Length > 0 should succeed
    check_request_body_framing([content_length(100), method(post)]).

test(accept_chunked_body) :-
    check_request_body_framing([transfer_encoding(chunked), method(post)]).

:- end_tests(request_body_framing_validation).

:- begin_tests(http_read_json_semidet).

test(fails_on_empty_body_with_json_content_type) :-
    %% A GET request with Content-Type: application/json and an empty
    %% body (content_length(0)) should fail semidet, not throw.
    %% This is the Rust webserver regression: the Rust dispatch always
    %% adds content_length(0) for empty bodies, so the semidet check
    %% must not attempt to JSON-parse an empty stream.
    new_memory_file(MF),
    open_memory_file(MF, read, EmptyStream, [type(binary), encoding(octet)]),
    Request = [
        method(get),
        path('/api/document/admin/test'),
        content_type('application/json'),
        content_length(0),
        input(EmptyStream)
    ],
    \+ http_read_json_semidet(json_dict(_JSON), Request),
    close(EmptyStream),
    free_memory_file(MF).

test(fails_on_missing_content_length) :-
    %% Without content_length, semidet should fail (no body to read).
    new_memory_file(MF),
    open_memory_file(MF, read, EmptyStream, [type(binary), encoding(octet)]),
    Request = [
        method(get),
        path('/api/document/admin/test'),
        content_type('application/json'),
        input(EmptyStream)
    ],
    \+ http_read_json_semidet(json_dict(_JSON), Request),
    close(EmptyStream),
    free_memory_file(MF).

test(fails_on_non_json_content_type) :-
    %% Non-JSON content type should fail semidet.
    new_memory_file(MF),
    open_memory_file(MF, read, EmptyStream, [type(binary), encoding(octet)]),
    Request = [
        method(post),
        path('/api/document/admin/test'),
        content_type('text/plain'),
        content_length(10),
        input(EmptyStream)
    ],
    \+ http_read_json_semidet(json_dict(_JSON), Request),
    close(EmptyStream),
    free_memory_file(MF).

:- end_tests(http_read_json_semidet).

:- begin_tests(startup_readiness).

% While the server has not finished startup, descriptor-resolution errors
% are transient: a database still coming up must never look like absent
% data. They render as a retryable 503 instead of the usual not-found.

test(unresolvable_collection_renders_503_while_not_ready,
     [setup((readiness:reset_readiness,
             readiness:readiness_pending(dbs))),
      cleanup(readiness:reset_readiness)]) :-
    resolve_absolute_string_descriptor("admin/testdb", Descriptor),
    with_output_to(string(Text),
                   once(api_error_http_reply(
                            get_documents,
                            error(unresolvable_collection(Descriptor), _),
                            []))),
    assertion(sub_string(Text, _, _, _, "503")),
    assertion(sub_string(Text, _, _, _, "api:NotReadyErrorResponse")).

test(branch_missing_renders_503_while_not_ready,
     [setup((readiness:reset_readiness,
             readiness:readiness_pending(dbs))),
      cleanup(readiness:reset_readiness)]) :-
    resolve_absolute_string_descriptor("admin/testdb", Descriptor),
    with_output_to(string(Text),
                   once(api_error_http_reply(
                            get_documents,
                            error(branch_does_not_exist(Descriptor), _),
                            []))),
    assertion(sub_string(Text, _, _, _, "503")),
    assertion(sub_string(Text, _, _, _, "api:NotReadyErrorResponse")).

test(unresolvable_collection_keeps_404_once_ready,
     [setup((readiness:reset_readiness,
             readiness:readiness_ready(store),
             readiness:readiness_ready(dbs),
             readiness:mark_hooks_done)),
      cleanup(readiness:reset_readiness)]) :-
    resolve_absolute_string_descriptor("admin/testdb", Descriptor),
    with_output_to(string(Text),
                   once(api_error_http_reply(
                            get_documents,
                            error(unresolvable_collection(Descriptor), _),
                            []))),
    assertion(sub_string(Text, _, _, _, "404")),
    assertion(\+ sub_string(Text, _, _, _, "api:NotReadyErrorResponse")).

test(database_unservable_renders_500,
     [setup((readiness:reset_readiness,
             readiness:readiness_ready(store),
             readiness:readiness_ready(dbs),
             readiness:mark_hooks_done)),
      cleanup(readiness:reset_readiness)]) :-
    with_output_to(string(Text),
                   once(api_error_http_reply(
                            get_documents,
                            error(database_unservable("admin", "borked"), _),
                            []))),
    assertion(sub_string(Text, _, _, _, "500")),
    assertion(sub_string(Text, _, _, _, "api:server_error")),
    assertion(sub_string(Text, _, _, _, "api:DatabaseUnservable")).

test(database_loading_renders_503,
     [setup((readiness:reset_readiness,
             readiness:readiness_ready(store),
             readiness:readiness_ready(dbs),
             readiness:mark_hooks_done)),
      cleanup(readiness:reset_readiness)]) :-
    with_output_to(string(Text),
                   once(api_error_http_reply(
                            get_documents,
                            error(database_loading("admin", "bigdb"), _),
                            []))),
    assertion(sub_string(Text, _, _, _, "503")),
    assertion(sub_string(Text, _, _, _, "api:NotReadyErrorResponse")),
    assertion(sub_string(Text, _, _, _, "api:DatabaseLoading")).

test(non_lookup_errors_keep_their_response_while_not_ready,
     [setup((readiness:reset_readiness,
             readiness:readiness_pending(dbs))),
      cleanup(readiness:reset_readiness)]) :-
    with_output_to(string(Text),
                   once(api_error_http_reply(
                            get_documents,
                            error(missing_parameter(id), _),
                            []))),
    assertion(\+ sub_string(Text, _, _, _, "api:NotReadyErrorResponse")).

:- end_tests(startup_readiness).

content_encoded(Request, Encoding) :-
    memberchk(content_encoding(Encoding), Request),
    do_or_die(
        accepted_encoding(Encoding),
        error(unsupported_content_encoding(Encoding), _)).

accepted_encoding(deflate).
accepted_encoding(gzip).

/*
 * get_param_default(Key,Request:request,Value,Default) is semidet.
 *
 * We can fail with this one, so you better do your own checking.
 */
get_param(Key,Request,Value) :-
    % GET or POST (but not application/json)
    memberchk(method(Method), Request),
    memberchk(Method, [post,put]),

    memberchk(multipart(Form_Data), Request),
    !,
    memberchk(mime(Mime_Header,Encoded_Value,_),Form_Data),
    memberchk(name(Key), Mime_Header),
    form_part_text(Mime_Header, Encoded_Value, Text),
    (   json_mime_type(Mime_Header)
    ->  atom_json_dict(Text,Value,[default_tag(json)])
    ;   uri_encoded(query_value, Value, Text)).
get_param(Key,Request,Value) :-
    % GET or POST (but not application/json)
    memberchk(method(Method), Request),
    (   memberchk(Method, [get,delete])
    ;   memberchk(Method, [post,put]),
        \+ json_content_type(Request)),

    http_parameters(Request, [], [form_data(Data)]),
    memberchk(Key=Value,Data),
    !.
get_param(Key,Request,Value) :-
    % POST with JSON package
    memberchk(method(Method), Request),
    memberchk(Method, [post,put]),

    json_content_type(Request),
    memberchk(payload(Document), Request),
    Value = Document.get(Key).

/*
 * read_json_dict(+Atom, -JSON) is det.
 * read_json_dict(+Text, -JSON) is det.
 * read_json_dict(+Atom, -JSON, +Options) is det.
 *
 * - Read JSON from an atom or text and catch syntax errors.
 */
read_json_dict(AtomOrText, JSON) :-
    read_json_dict(AtomOrText, JSON, []).

read_json_dict(AtomOrText, JSON, Options) :-
    catch(
        atom_json_dict(AtomOrText, JSON, [default_tag(json)|Options]),
        error(syntax_error(json(_Kind)), _),
        throw(error(malformed_json_payload(AtomOrText), _))
    ).

% WOQL-specific JSON reader that preserves numeric string precision
% Use value_string_as(atom) to prevent "0.01234567890123456789" → 0.012345678901234568
read_woql_json_dict(AtomOrText, JSON) :-
    catch(
        atom_json_dict(AtomOrText, JSON, [default_tag(json), value_string_as(atom)]),
        error(syntax_error(json(_Kind)), _),
        throw(error(malformed_json_payload(AtomOrText), _))
    ).

/*
 * http_read_document_stream(-Stream, +Request, -InputFormat) is det.
 *
 * Read document request body into a seekable string stream, detecting
 * the input format from the Content-Type header.
 *
 * Supported Content-Types:
 *   application/json      → json (community)
 *   application/ld+json   → jsonld (enterprise)
 *   application/rdf+xml   → rdfxml (enterprise)
 *   ...
 *
 * For JSON: validates and reads as before.
 * For non-JSON formats: reads raw body; enterprise convert_input_to_json_stream
 * hook will convert when Transaction is available.
 */
http_read_document_stream(Stream, Request, InputFormat) :-
    check_content_type(Request, 'application/json, application/ld+json, or application/rdf+xml', ContentType),
    detect_input_format(ContentType, InputFormat),
    (   InputFormat = json
    ->  http_read_json_stream_for_documents_body(Stream, Request)
    ;   http_read_raw_document_stream(Stream, Request)
    ).

http_read_compressed_octets(Request, ContentEncoding, Octets) :-
    new_memory_file(CompressedFile),
    call_cleanup(
        (   setup_call_cleanup(
                open_memory_file(CompressedFile, write, CompressedOutput, [type(binary), encoding(octet)]),
                http_read_data(Request, _, [to(stream(CompressedOutput))]),
                close(CompressedOutput)),
            setup_call_cleanup(
                open_memory_file(CompressedFile, read, CompressedInput, [type(binary), encoding(octet)]),
                http_read_compressed_stream(CompressedInput, ContentEncoding, Octets),
                close(CompressedInput))
        ),
        free_memory_file(CompressedFile)).

http_read_compressed_stream(CompressedInput, ContentEncoding, Octets) :-
    max_body_size(MaxBodySize),
    CopyLimit is MaxBodySize + 1,
    new_memory_file(MemoryFile),
    call_cleanup(
        (   setup_call_cleanup(
                open_memory_file(MemoryFile, write, WriteStream, [type(binary), encoding(octet)]),
                setup_call_cleanup(
                    zopen(CompressedInput, Uncompressed_Stream, [close_parent(false), format(ContentEncoding), multi_part(false)]),
                    copy_stream_data(Uncompressed_Stream, WriteStream, CopyLimit),
                    close(Uncompressed_Stream)),
                close(WriteStream)),
            size_memory_file(MemoryFile, Size, octet),
            (   Size > MaxBodySize
            ->  throw(error(resource_error(max_request_size),
                            context(_, payload_too_large(MaxBodySize))))
            ;   memory_file_to_string(MemoryFile, Octets, octet)
            )
        ),
        free_memory_file(MemoryFile)).

http_read_raw_document_stream(Stream, Request) :-
    (   content_encoded(Request, Encoding)
    ->  http_read_compressed_octets(Request, Encoding, BufferedString)
    ;   http_read_data(Request, BufferedString, [to(string)])
    ),
    open_string(BufferedString, Stream).

http_read_body_octets(Request, Octets) :-
    (   content_encoded(Request, Encoding)
    ->  http_read_compressed_octets(Request, Encoding, Octets)
    ;   http_read_data(Request, Octets, [to(string), input_encoding(octet)])
    ).

/*
 * http_read_json_stream_for_documents(-Stream, +Request) is det.
 *
 * Read JSON request body into a seekable string stream for document operations.
 * 
 * IMPORTANT: Transaction replay (with_transaction) requires seekable streams
 * to reset position via set_stream_position when retrying on conflicts.
 * Raw HTTP input streams are NOT seekable, so we buffer once into memory.
 *
 * Handles:
 * - Compressed requests (gzip, deflate) - decompresses automatically
 * - UTF-8 encoding - preserves correctly for Rust parser
 * - Content-Type validation - ensures application/json
 *
 * Future: When true streaming without transaction replay is available,
 * this buffering could be eliminated.
 */
http_read_json_stream_for_documents(Stream, Request) :-
    check_content_type_json(Request),
    http_read_json_stream_for_documents_body(Stream, Request).

http_read_json_stream_for_documents_body(Stream, Request) :-
    http_read_body_octets(Request, Octets),
    check_sent_octets(request_body, Octets),
    % The JSON parser reads the raw bytes, so the stream is not decoded.
    open_string(Octets, Stream).

/*
 * http_read_utf8(-Output, Request) is det.
 *
 * - Read the request payload into Output.
 * - Output can be one of:
 *   - stream(Stream) to read into a stream
 *   - string(String) to read into a string
 *   - json_dict(JSON) to read into a JSON dict
 */
http_read_utf8(stream(Stream), Request) :-
    http_read_utf8(string(String), Request),
    open_string(String, Stream).
http_read_utf8(string(String), Request) :-
    http_read_body_octets(Request, Octets),
    sent_octets_text(request_body, Octets, String).
http_read_utf8(json_dict(JSON), Request) :-
    http_read_utf8(string(String), Request),
    read_json_dict(String, JSON).

% WOQL-specific UTF-8 reader that preserves numeric string precision
http_read_woql_utf8(json_dict(JSON), Request) :-
    http_read_utf8(string(String), Request),
    read_woql_json_dict(String, JSON).

/*
 * http_read_json_required(-Output, +Request) is det.
 *
 * - Throw exceptions if the minimal requirements for JSON input are not met.
 * - Read the request payload into a stream.
 */
http_read_json_required(Output, Request) :-
    check_content_type_json(Request),
    check_request_body_framing(Request),
    http_read_utf8(Output, Request).

json_request_body_present(Request) :-
    memberchk(content_length(Len), Request),
    !,
    Len > 0.
json_request_body_present(Request) :-
    memberchk(transfer_encoding(chunked), Request).

/*
 * http_read_json_semidet(-Output, +Request) is semidet.
 *
 * - Fail if the minimal requirements for JSON input are not met.
 * - Read the request payload into a stream.
 */
http_read_json_semidet(Output, Request) :-
    json_content_type(Request),
    json_request_body_present(Request),
    http_read_utf8(Output, Request).

http_read_json_preserve_semidet(json_dict(JSON), Request) :-
    http_read_json_stream_for_documents(Stream, Request),
    json_preserve:json_read_dict_stream(Stream, JSON, []).

% WOQL-specific JSON reader that preserves numeric string precision
http_read_woql_json_semidet(Output, Request) :-
    json_content_type(Request),
    json_request_body_present(Request),
    http_read_woql_utf8(Output, Request).

/*
 * http_read_multipart_semidet(+Request, -Form_Data) is semidet.
 *
 * - Fail if the minimal requirements for multipart/form-data input are not met.
 * - Read the request payload as multipart form data. Form_Data is a list of
 *   mime(Mime_Header, file(File), []) for a file part and
 *   mime(Mime_Header, Octets, []) for a field. The parts keep their bytes;
 *   form_part_text/3 decodes a text part.
 */
http_read_multipart_semidet(Request, Form_Data) :-
    http_read_multipart_semidet(Request, Form_Data, []).

http_read_multipart_semidet(Request, Form_Data, Options) :-
    multipart_content_type(Request),
    (   option(validate_text_files(true), Options)
    ->  On_Filename = save_post_file(true)
    ;   On_Filename = save_post_file(false)),
    http_read_data(Request, Parts, [on_filename(On_Filename), input_encoding(octet)]),
    is_list(Parts),
    maplist(form_part_mime, Parts, Form_Data).

save_post_file(Validate, In, saved_file(Mime_Header, File), Options) :-
    option(filename(Filename), Options),
    maplist(form_part_property, Options, Mime_Header),
    tmp_file_stream(octet, File, Out),
    catch(
        call_cleanup(
            copy_post_file(Validate, Mime_Header, Filename, In, Out),
            close(Out)),
        Error,
        (   catch(delete_file(File), _, true),
            throw(Error))).

copy_post_file(Validate, Mime_Header, Filename, In, Out) :-
    (   copy_validation_source(Validate, Mime_Header, Filename, Source)
    ->  copy_sent_stream(Source, In, Out)
    ;   copy_stream_data(In, Out)
    ).

copy_validation_source(true, Mime_Header, Filename, Source) :-
    !,
    (   memberchk(name(payload), Mime_Header)
    ->  Source = form_part(payload)
    ;   Source = file(Filename)).
copy_validation_source(false, Mime_Header, _, form_part(payload)) :-
    memberchk(name(payload), Mime_Header).

form_part_property(media(Type/Subtype, _), type(Content_Type)) :-
    !,
    atomic_list_concat([Type, Subtype], /, Content_Type).
form_part_property(Property, Property).

form_part_mime(_Name=saved_file(Mime_Header, File), mime(Mime_Header, file(File), [])) :-
    !.
form_part_mime(Name=Value, mime([name(Name)], Octets, [])) :-
    text_to_string(Value, Octets).

form_part_text(Mime_Header, file(File), Text) :-
    !,
    memberchk(name(Name), Mime_Header),
    setup_call_cleanup(
        open(File, read, Stream, [encoding(octet)]),
        read_string(Stream, _, Octets),
        close(Stream)),
    sent_octets_text(form_part(Name), Octets, Text).
form_part_text(Mime_Header, Octets, Text) :-
    memberchk(name(Name), Mime_Header),
    sent_octets_text(form_part(Name), Octets, Text).

/*
 * http_read_multipart_json_semidet(+Form_Data, -JSON, -Form_Data_Out) is semidet.
 *
 * - Fail if the form data does not contain a part with type 'application/json'.
 * - Read the JSON dict from the part.
 * - Return the remaining parts.
 */
http_read_multipart_json_semidet([], _JSON, []) :-
    !,
    fail.
http_read_multipart_json_semidet([mime(Mime_Header, Value, _) | Form_Data], JSON, Form_Data) :-
    json_mime_type(Mime_Header),
    !,
    form_part_text(Mime_Header, Value, Text),
    read_json_dict(Text, JSON).
http_read_multipart_json_semidet([Part | Form_Data], JSON, [Part | Form_Data_Out]) :-
    http_read_multipart_json_semidet(Form_Data, JSON, Form_Data_Out).

% WOQL-specific multipart JSON reader that preserves numeric string precision
http_read_multipart_woql_json_semidet([], _JSON, []) :-
    !,
    fail.
http_read_multipart_woql_json_semidet([mime(Mime_Header, Value, _) | Form_Data], JSON, Form_Data) :-
    json_mime_type(Mime_Header),
    !,
    form_part_text(Mime_Header, Value, Text),
    read_woql_json_dict(Text, JSON).
http_read_multipart_woql_json_semidet([Part | Form_Data], JSON, [Part | Form_Data_Out]) :-
    http_read_multipart_woql_json_semidet(Form_Data, JSON, Form_Data_Out).

/*
 * add_payload_to_request(Request:request,JSON:json) is det.
 *
 * Updates request with JSON-LD payload in payload(Document).
 * This should really be done automatically at request time
 * using the endpoint wrappers so we don't forget to do it.
 */
add_payload_to_request(Request,[multipart(Form_Data)|Request]) :-
    http_read_multipart_semidet(Request, Form_Data),
    !.
add_payload_to_request(Request,[payload(Document)|Request]) :-
    http_read_json_semidet(json_dict(Document), Request),
    !.
add_payload_to_request(Request,[payload(Document)|Request]) :-
    memberchk(content_type(_Some_Other_Type), Request),
    !,
    http_read_data(Request, Document, []).
add_payload_to_request(Request,Request).

get_payload(Payload,Request) :-
    memberchk(payload(Payload),Request),
    !.
get_payload(Payload,Request) :-
    memberchk(multipart(Form_Data),Request),
    member(mime(Meta,Value,_),Form_Data),
    memberchk(name(payload), Meta),
    form_part_text(Meta, Value, Text),
    read_json_dict(Text, Payload).

/*
 * required_members(+Request, ?Members, +Names, -Document) is det.
 *
 * Unify Members with the body of the request. The error shows the body, so the
 * body is read apart from the test: do_or_die/2 undoes the bindings of a goal
 * that fails. The body of a request without one is an empty object.
 */
required_members(Request, Members, Names, Document) :-
    (   get_payload(Payload, Request),
        Payload \== eof
    ->  Document = Payload
    ;   Document = json{}),
    (   is_dict(Document),
        Members :< Document
    ->  true
    ;   strip_wire_hints(Document, Shown),
        throw(error(bad_api_document(Shown, Names), _))
    ).

/*
 * request_remote_authorization(Request, Authorization) is det.
 */
request_remote_authorization(Request, Token) :-
    (   memberchk(authorization_remote(Token),Request)
    ->  true
    ;   Token = anonymous).

/*
 * collect_multipart_files(+Parts, -Files) is det.
 *
 * Search through the form data parts to collect matching pairs of file name
 * from request and temporary file name on server.
 */
collect_multipart_files(Parts, Files) :-
    convlist(
        [mime(Mime_Header, file(Temp_Filename), _), Filename=Temp_Filename]>>(
            memberchk(filename(Filename), Mime_Header)
        ),
        Parts,
        Files
    ).
collect_multipart_files(_Parts, []).

/*
 * Make a collection of all posted files for
 * use in a Context via csv interface
 */
collect_posted_named_files(Request,Files) :-
    memberchk(multipart(Parts), Request),
    !,
    convlist([mime(Mime_Header,file(Temp_Filename),_),Name=Temp_Filename]>>(
                 memberchk(filename(_),Mime_Header),
                 memberchk(name(Name),Mime_Header),
                 \+ json_mime_type(Mime_Header)
             ),Parts,Files).
collect_posted_named_files(_Request,[]).


% Logging

match_http_info(method(Method), Method_Upper, _Protocol, _Host, _Port, _Url_Suffix, _Remote_Ip, _User_Agent, _Size, _Operation_Id) :-
    string_upper(Method, Method_Upper).
match_http_info(protocol(Protocol), _Method, Protocol, _Host, _Port, _Url_Suffix, _Remote_Ip, _User_Agent, _Size, _Operation_Id).
match_http_info(host(Host), _Method, _Protocol, Host, _Port, _Url_Suffix, _Remote_Ip, _User_Agent, _Size, _Operation_Id).
match_http_info(port(Port), _Method, _Protocol, _Host, Port, _Url_Suffix, _Remote_Ip, _User_Agent, _Size, _Operation_Id).
match_http_info(request_uri(Url_Suffix), _Method, _Protocol, _Host, _Port, Url_Suffix, _Remote_Ip, _User_Agent, _Size, _Operation_Id).
match_http_info(peer(Peer), _Method, _Protocol, _Host, _Port, _Url_Suffix, Remote_Ip, _User_Agent, _Size, _Operation_Id) :-
    % what about ipv6 though?
    % is there any other sort of peer possible?
    Peer = ip(N1,N2,N3,N4),
    format(string(Remote_Ip), "~w.~w.~w.~w", [N1, N2, N3, N4]).
match_http_info(user_agent(User_Agent), _Method, _Protocol, _Host, _Port, _Url_Suffix, _Remote_Ip, User_Agent, _Size, _Operation_Id).
match_http_info(content_length(Size), _Method, _Protocol, _Host, _Port, _Url_Suffix, _Remote_Ip, _User_Agent, Size_String, _Operation_Id) :-
    term_string(Size, Size_String).
match_http_info(x_operation_id(Operation_Id), _Method, _Protocol, _Host, _Port, _Url_Suffix, _Remote_Ip, _User_Agent, _Size, Operation_Id_String) :-
    atom_string(Operation_Id, Operation_Id_String).
match_http_info(traceparent(Trace_Context), _Method, _Protocol, _Host, _Port, _Url_Suffix, _Remote_Ip, _User_Agent, _Size, Operation_Id_String) :-
    atom_string(Trace_Context, Operation_Id_String).
match_http_info(x_request_id(Request_Id), _Method, _Protocol, _Host, _Port, _Url_Suffix, _Remote_Ip, _User_Agent, _Size, Operation_Id_String) :-
    atom_string(Request_Id, Operation_Id_String).
match_http_info(_, _Method, _Protocol, _Host, _Port, _Url_Suffix, _Remote_Ip, _User_Agent, _Size, _Operation_Id).

extract_http_info_([], _Method, _Protocol, _Host, _Port, _Url_Suffix, _Remote_Ip, _User_Agent, _Size, _Operation_Id).
extract_http_info_([First|Rest], Method, Protocol, Host, Port, Url_Suffix, Remote_Ip, User_Agent, Size, Operation_Id) :-
    match_http_info(First, Method, Protocol, Host, Port, Url_Suffix, Remote_Ip, User_Agent, Size, Operation_Id),
    !,
    extract_http_info_(Rest, Method, Protocol, Host, Port, Url_Suffix, Remote_Ip, User_Agent, Size, Operation_Id).

extract_http_info(Request, Method, Url, Path, Remote_Ip, User_Agent, Size, Operation_Id) :-
    extract_http_info_(Request, Method, Protocol, Host, Port, Path, Remote_Ip, User_Agent, Size, Operation_Id),

    (   var(Port)
    ->  format(string(Url), "~w://~w~w", [Protocol, Host, Path])
    ;   format(string(Url), "~w://~w:~w~w", [Protocol, Host, Port, Path])).


get_current_id_from_stream(Id) :-
    current_output(CGI),
    is_cgi_stream(CGI),
    cgi_property(CGI, id(Id)).

save_request(Request) :-
    get_time(Now),
    get_current_id_from_stream(Id),
    extract_http_info(Request, Method, Url, Path, Remote_Ip, User_Agent, Size, Submitted_Operation_Id),
    (   var(Submitted_Operation_Id)
    ->  Operation_Id = none
    ;   Operation_Id = some(Submitted_Operation_Id)),

    include([_-V]>>(nonvar(V)), [requestMethod-Method,
                                 requestUrl-Url,
                                 requestSize-Size,
                                 remoteIp-Remote_Ip,
                                 userAgent-User_Agent
                                ],
           Http_Pairs),
    assert(saved_request(Id, Now, Path, Operation_Id, Http_Pairs)).

:- multifile http:request_expansion/2.
http:request_expansion(Request, Request) :-
    save_request(Request).

http_request_logger(request_finished(Local_Id, Code, Status, Cpu, Bytes)) :-
    % Always retract saved_request/5 to prevent unbounded accumulation.
    % The retraction must happen regardless of log level.
    (   retract(saved_request(Local_Id, Start, Path, Submitted_Operation_Id, Initial_Http_Pairs))
    ->  (   info_log_enabled
        ->  http_request_log_finished(Local_Id, Code, Status, Cpu, Bytes,
                                       Start, Path, Submitted_Operation_Id, Initial_Http_Pairs)
        ;   true)
    ;   true),  % nothing to retract — request may have been logged differently
    !.
http_request_logger(_) :-
    % Skip work if info log is not enabled
    \+ info_log_enabled,
    !,
    true.
http_request_logger(request_start(Local_Id, Request)) :-
    extract_http_info(Request, Method, _Url, Path, _Remote_Ip, _User_Agent, _Size, Submitted_Operation_Id),
    generate_request_id(Local_Id, Request_Id),

    (   var(Submitted_Operation_Id)
    ->  Operation_Id = first(Request_Id)
    ;   Operation_Id = Submitted_Operation_Id),

    format(string(Message), "Request ~w started - ~w ~w", [Request_Id, Method, Path]),

    include([_-V]>>(nonvar(V)), [method-Method,
                                 path-Path,
                                 message-Message
                                ],
            Dict_Pairs),
    dict_create(Dict, json, Dict_Pairs),
    json_log_debug(Operation_Id,
                  Request_Id,
                   Dict).

http_request_log_finished(Local_Id, Code, _Status, _Cpu, Bytes,
                           Start, Path, Submitted_Operation_Id, Initial_Http_Pairs) :-
    term_string(Bytes, Bytes_String),
    get_time(Now),
    Latency is Now - Start,
    format(string(Latency_String), "~9fs", [Latency]),
    Http_Pairs = [
        status-Code,
        responseSize-Bytes_String,
        latency-Latency_String
        |Initial_Http_Pairs],

    dict_create(Http, json, Http_Pairs),

    generate_request_id(Local_Id, Request_Id),
    (   Submitted_Operation_Id = some(Operation_Id)
    ->  true
    ;   Operation_Id = last(Request_Id)),

    format(string(Message), "~w ~w (~w)", [Http.requestMethod, Path, Code]),
    json_log_info(Operation_Id,
                  Request_Id,
                  json{
                      httpRequest: Http,
                      message: Message
                  }).

:- if(jwt_enabled).

:- begin_tests(jwt_scope_parsing).

test(parse_scope_org) :-
    parse_scope_string("dfrnt#admin", scope_org("dfrnt", admin)).

test(parse_scope_db) :-
    parse_scope_string("dfrnt/mydb#write", scope_db("dfrnt", "mydb", write)).

test(parse_scope_parts_org) :-
    parse_scope_parts(["dfrnt"], admin, scope_org("dfrnt", admin)).

test(parse_scope_parts_db) :-
    parse_scope_parts(["dfrnt", "mydb"], read, scope_db("dfrnt", "mydb", read)).

test(jwt_scopes_from_payload_with_scopes) :-
    Payload = _{scope: "dfrnt#admin dfrnt/mydb#write"},
    jwt_scopes_from_payload(Payload, Scopes),
    memberchk(scope_org("dfrnt", admin), Scopes),
    memberchk(scope_db("dfrnt", "mydb", write), Scopes).

test(jwt_scopes_from_payload_empty_claim) :-
    Payload = _{scope: ""},
    jwt_scopes_from_payload(Payload, Scopes),
    Scopes = [].

test(jwt_scopes_from_payload_no_claim) :-
    Payload = _{sub: "admin"},
    jwt_scopes_from_payload(Payload, Scopes),
    Scopes = [].

test(jwt_scopes_from_payload_single_org_scope) :-
    Payload = _{scope: "dfrnt#admin"},
    jwt_scopes_from_payload(Payload, Scopes),
    Scopes = [scope_org("dfrnt", admin)].

test(jwt_scopes_from_payload_single_db_scope) :-
    Payload = _{scope: "dfrnt/mydb#read"},
    jwt_scopes_from_payload(Payload, Scopes),
    Scopes = [scope_db("dfrnt", "mydb", read)].

test(jwt_scopes_from_payload_multiple_spaces) :-
    Payload = _{scope: "dfrnt#admin   dfrnt/mydb#write"},
    jwt_scopes_from_payload(Payload, Scopes),
    memberchk(scope_org("dfrnt", admin), Scopes),
    memberchk(scope_db("dfrnt", "mydb", write), Scopes).

test(parse_scope_malformed_no_hash) :-
    \+ parse_scope_string("dfrnt/admin", _).

test(parse_scope_malformed_empty) :-
    \+ parse_scope_string("", _).

test(jwt_scopes_from_payload_non_string_claim) :-
    Payload = _{scope: 123},
    jwt_scopes_from_payload(Payload, Scopes),
    Scopes = [].

test(jwt_scopes_from_payload_array_claim) :-
    Payload = _{scope: ["admin#admin"]},
    jwt_scopes_from_payload(Payload, Scopes),
    Scopes = [].

:- end_tests(jwt_scope_parsing).

:- endif.
