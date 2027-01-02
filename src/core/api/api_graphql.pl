:- module(api_graphql, [
              handle_graphql_request/11,
              resolve_graphql_dbs/6,
              get_or_create_graphql_context/2,
              graphql_decimal_render_hook/3
          ]).

% Extension hook for downstream editions to post-process the rendered
% GraphQL response; no clauses in community so it passes through.
:- multifile graphql_decimal_render_hook/3.

:- use_module(core(util)).
:- use_module(core(transaction)).
:- use_module(core(document)).
:- use_module(core(account)).
:- use_module(core(transaction)).
:- use_module(core(query)).
:- use_module(library(pcre), [re_replace/4]).

descriptor_db_uri(System_DB, Desc, Database_Uri) :-
    (   branch_descriptor{} :< Desc
    ->  get_dict(repository_descriptor, Desc, Repo),
        get_dict(database_descriptor, Repo, DB)
    ;   repository_descriptor{} :< Desc
    ->  get_dict(database_descriptor, Desc, DB)
    ;   Desc = DB
    ),
    get_dict(database_name, DB, Database_Name),
    get_dict(organization_name, DB, Organization_Name),
    organization_database_name_uri(System_DB, Organization_Name, Database_Name, Database_Uri).

maybe_show_database(System_DB, Auth, Desc, Action, DB, Maybe_DB) :-
    descriptor_db_uri(System_DB, Desc, Scope_Iri),
    (   auth_action_scope(System_DB, Auth, Action, Scope_Iri)
    ->  Maybe_DB = DB
    ;   Maybe_DB = none
    ).

% Post-process GraphQL JSON response to convert decimal strings to JSON numbers
% This ensures xsd:decimal values are returned as JSON numbers per JSON_SERIALIZATION_RULES.md
post_process_graphql_decimals(ResponseIn, ResponseOut) :-
    % Convert decimal field strings to unquoted numbers
    % Pattern: "fieldname":"0.123..." → "fieldname":0.123...
    % This applies to all decimal fields (bigfloat, decimalValue, etc.)
    re_replace('"(bigfloat|decimalValue|price|taxRate|quantity|value20digits|value15digits|calculation)":"([0-9.eE+-]+)"'/g, '"\\1":\\2', ResponseIn, Temp),
    % Continue with any other decimal-like fields
    re_replace('"([a-zA-Z_][a-zA-Z0-9_]*)":"([0-9]+\\.[0-9]+)"'/g, '"\\1":\\2', Temp, ResponseOut).

%% resolve_graphql_dbs(+System_DB, +Auth, +Desc, +Transaction,
%%                     -Commit_DB, -Meta_DB) is det.
%%
%% Dispatches on descriptor type to wire up Commit_DB and Meta_DB
%% for access control. Shared between the HTTP GraphQL handler and
%% the SSE subscription handler.
resolve_graphql_dbs(System_DB, Auth, Desc, Transaction, Commit_DB, Meta_DB) :-
    (   branch_descriptor{} :< Desc
    ->  maybe_show_database(System_DB, Auth, Desc,
                            '@schema':'Action/commit_read_access',
                            (Transaction.parent),
                            Commit_DB),
        maybe_show_database(System_DB, Auth, Desc,
                            '@schema':'Action/meta_read_access',
                            (Transaction.parent.parent),
                            Meta_DB)
    ;   repository_descriptor{} :< Desc
    ->  maybe_show_database(System_DB, Auth, Desc,
                            '@schema':'Action/commit_read_access',
                            Transaction,
                            Commit_DB),
        maybe_show_database(System_DB, Auth, Desc,
                            '@schema':'Action/meta_read_access',
                            (Transaction.parent),
                            Meta_DB)
    ;   database_descriptor{} :< Desc
    ->  Commit_DB = none,
        maybe_show_database(System_DB, Auth, Desc,
                            '@schema':'Action/meta_read_access',
                            Transaction,
                            Meta_DB)
    ;   system_descriptor{} :< Desc
    ->  Commit_DB = none,
        Meta_DB = none
    ;   Commit_DB = none,
        Meta_DB = none
    ).

%% get_or_create_graphql_context(+Transaction, -Graphql_Context) is det.
%%
%% Returns a cached GraphQL context if available, otherwise builds one
%% from class frames. Shared between the HTTP GraphQL handler and the
%% SSE subscription handler.
get_or_create_graphql_context(Transaction, Graphql_Context) :-
    (   '$graphql':get_cached_graphql_context(Transaction, Graphql_Context)
    ->  true
    ;   all_class_frames(Transaction, Frames,
            [compress_ids(true), expand_abstract(true), simple(true)]),
        '$graphql':get_graphql_context(Transaction, Frames, Graphql_Context)
    ).

%% handle_graphql_request(+System_DB, +Auth, +Method, +Path_Atom,
%%                        +Input_Stream, -Response, -Content_Type,
%%                        -Content_Length, -New_Data_Version,
%%                        -Transaction_Meta_Data, +Compress_Ids) is det.
%
%  Handles a GraphQL request. Compress_Ids is a boolean atom (true/false)
%  extracted from the compress_ids query parameter by the route handler.
%  When true (default), document IDs in responses are compact (prefixed).
%  When false, full IRIs are returned. This affects _id field resolution
%  and mutation result IDs (_insertDocuments, _replaceDocuments, _deleteDocuments).
handle_graphql_request(System_DB, Auth, Method, Path_Atom, Input_Stream, Response, _Content_Type, Content_Length, New_Data_Version, Transaction_Meta_Data, Compress_Ids) :-
    atom_string(Path_Atom, Path),
    (   Path == ""
    ->  throw(error(no_graphql_path_given, _))
    ;   (   resolve_absolute_string_descriptor(Path, Desc)
        ->  (   catch(open_descriptor(Desc, Transaction),
                      Error,
                      (   memberchk(Error, [error(branch_does_not_exist(_), _),
                                            error(commit_does_not_exist(_), _)])
                      ->  fail
                      ;   throw(Error)))
            ->  true
            ;   check_descriptor_auth(System_DB, Desc, '@schema':'Action/instance_read_access', Auth),
                throw(error(unresolvable_absolute_descriptor(Desc), _))
            )
        ;   throw(error(invalid_absolute_path(Path), _))
        ),
        resolve_graphql_dbs(System_DB, Auth, Desc, Transaction, Commit_DB, Meta_DB),
        assert_read_access(System_DB, Auth, Desc, type_filter{types:[instance,schema]}),
        get_or_create_graphql_context(Transaction, Graphql_Context),

        %% Read the body to determine operation type and for execution.
        %% The body is a JSON object with a "query" field.
        read_body_string(Input_Stream, Content_Length, BodyString),
        (   catch('$graphql':get_operation_type_from_body(Graphql_Context, BodyString, OperationType), _, fail)
        ->  (   OperationType == mutation
            ->  assert_write_access(System_DB, Auth, Desc, filter{type: instance})
            ;   true
            )
        ;   assert_write_access(System_DB, Auth, Desc, filter{type: instance})
        ),

        %% Re-open the body as a stream for handle_request to consume.
        string_length(BodyString, BodyLength),
        setup_call_cleanup(
            open_string(BodyString, BodyIn),
            (   Commit_Info0 = commit_info{author: Author, message: Message},
                maybe_inject_auth_user(Auth, Commit_Info0, Commit_Info),
                create_context(Transaction, Commit_Info, C),
                catch(
                    with_transaction(C,
                                     (   '$graphql':handle_request(Method, Graphql_Context, System_DB, Meta_DB, Commit_DB, Transaction, Auth, BodyLength, BodyIn, ResponseRaw, Is_Error, Author, Message, Compress_Ids),
                                         die_if(Is_Error = true,
                                                response(ResponseRaw)),
                                         (   var(Author)
                                         ->  user_name_uri(System_DB, Author, Auth)
                                         ;   true),
                                         (   var(Message)
                                         ->  Message = "Mutation through GraphQL"
                                         ;   true)
                                     ),

                                     Meta_Data),
                    response(ResponseRaw),
                    json_log_info_formatted("intercepted a failing graphql, not committing", [])),
                % A failed operation throws response/1 before
                % with_transaction commits, leaving Meta_Data unbound —
                % don't ask data_version of an aborted transaction.
                (   nonvar(Meta_Data)
                ->  Transaction_Meta_Data = Meta_Data,
                    meta_data_version(Transaction, Meta_Data,
                                      New_Data_Version)
                ;   Transaction_Meta_Data = none,
                    New_Data_Version = no_data_version),
                % Post-process: convert decimal strings to JSON numbers
                post_process_graphql_decimals(ResponseRaw, Response0),
                (   graphql_decimal_render_hook(Response0, Transaction, Response)
                ->  true
                ;   Response = Response0)
            ),
            close(BodyIn)
        )
    ).

%% read_body_string(+Stream, +Length, -String) is det.
%%
%% Reads exactly Length bytes from Stream into a string.
read_body_string(Stream, Length, String) :-
    read_string(Stream, Length, String).

