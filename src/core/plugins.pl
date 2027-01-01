:- module(plugins, [
              pre_commit_hook/2,
              post_commit_hook/2,
              post_delete_db_hook/2,
              post_fast_forward_hook/2,
              enrich_commit_info/3,
              fast_document_history/6,
              fast_document_history_entries/5,
              pre_server_startup_hook/1,
              post_server_startup_hook/1,
              readiness_component/1,
              background_readiness_component/1,
              enrich_history/5,
              enrich_history/6,
              load_plugins/0,
              load_foreign_plugins/2,
              shared_object_extension/1,
              embedding_for_type/4,
              embedding_for_type/3
          ]).
:- use_module(library(lists)).
:- use_module(library(filesex)).
:- use_module(library(shlib)).
:- use_module(library(assoc)).
:- use_module(library(terminus_store)).
:- use_module(config(terminus_config)).

:- use_module(core(transaction)).
:- use_module(core(triple)).
:- use_module(core(document/schema), [
      schema_is_shared/2,
      schema_is_subdocument/2
  ]).
:- use_module(core(document/instance), [
      instance_of/3
  ]).
:- use_module(core(document/json), [
      delete_document/2
  ]).
:- use_module(core(util)).

:- multifile pre_commit_hook/2.
:- multifile post_commit_hook/2.
:- multifile post_delete_db_hook/2.
:- multifile post_fast_forward_hook/2.
:- dynamic post_fast_forward_hook/2.
:- multifile enrich_commit_info/3.
:- multifile fast_document_history/6.
:- multifile fast_document_history_entries/5.
:- multifile enrich_history/5.
:- multifile enrich_history/6.
:- multifile pre_server_startup_hook/1.
:- multifile post_server_startup_hook/1.
:- multifile readiness_component/1.
:- multifile background_readiness_component/1.
:- dynamic background_readiness_component/1.
:- multifile embedding_for_type/4.
:- multifile embedding_for_type/3.
:- multifile vectorlink_admin_user/1.
:- multifile vectorlink_admin_secret/1.

%% plugin_dirs(-Dirs) is det.
%
%  Ordered list of plugin directories to load: the built-in plugin
%  directory first (always shipped — search stack, webserver plugins,
%  auto-optimize), then the user plugin directory (TERMINUSDB_PLUGINS_PATH
%  or <storage>/plugins). Directories that do not exist are skipped.
plugin_dirs(Dirs) :-
    findall(Path,
            (   plugin_dir_candidate(Path),
                exists_directory(Path)),
            Dirs).

plugin_dir_candidate(Path) :-
    builtin_plugin_path(Path).
plugin_dir_candidate(Path) :-
    plugin_path(Path).

% Declared dynamic so the predicate exists even in builds that embed
% nothing: without any clauses an undeclared predicate does not exist,
% and even the guard call below would throw instead of failing.
:- dynamic user:embedded_plugin_file/1.

% When the plugins are embedded in the saved state they are
% authoritative: load them from the resource archive and never from the
% on-disk built-in directory, so the binary behaves identically wherever
% it runs. User plugins may still load from disk afterwards. Development
% builds do not embed plugins, so they fall through to disk loading.
load_plugins :-
    user:embedded_plugin_file(_),
    !,
    retractall(user:file_search_path(plugins, _)),
    assertz(user:file_search_path(plugins, 'res://plugins')),
    (   plugin_path(User_Dir),
        exists_directory(User_Dir)
    ->  assertz(user:file_search_path(plugins, User_Dir)),
        Load_User = true
    ;   Load_User = false
    ),
    findall(File, user:embedded_plugin_file(File), Embedded_Files),
    sort(Embedded_Files, Sorted_Files),
    forall(member(File, Sorted_Files),
           (   atomic_list_concat(['res://plugins', File], '/', Path),
               load_plugin_file(Path)
           )),
    (   Load_User = true
    ->  load_plugins_from_dir(User_Dir)
    ;   true
    ).
load_plugins :-
    plugin_dirs(Dirs),
    Dirs \= [],
    !,
    % Update the plugins file search path at runtime so that plugins
    % can import each other via use_module(plugins(other_plugin), [...]).
    % The load_paths.pl directive runs at compile time when
    % TERMINUSDB_PLUGINS_PATH/TERMINUSDB_BUILTIN_PLUGINS_PATH may not be
    % set, so it points to directories that may not exist. This corrects
    % it to the actual plugin directories, built-in first.
    retractall(user:file_search_path(plugins, _)),
    forall(member(Dir, Dirs),
           assertz(user:file_search_path(plugins, Dir))),
    forall(member(Dir, Dirs),
           load_plugins_from_dir(Dir)).
load_plugins.

%% load_plugins_from_dir(+Path) is det.
%
%  Loads all .pl plugin files and all foreign shared objects from Path.
load_plugins_from_dir(Path) :-
    directory_files(Path, Files),
    findall(Full_Path,
            (   member(File, Files),
                file_name_extension(_, '.pl', File),
                directory_file_path(Path, File, Full_Path)
            ),
            Plugin_Files0),
    sort(Plugin_Files0, Plugin_Files),
    forall(member(Full_Path, Plugin_Files),
           load_plugin_file(Full_Path)),
    load_foreign_plugins(Path, Files).

%% load_plugin_file(+Full_Path) is det.
%
%  Loads a single plugin file with proper error handling.
%  If the plugin fails to load, prints a helpful error message and
%  continues instead of killing the server.
load_plugin_file(Full_Path) :-
    setup_call_cleanup(
        (   current_prolog_flag(verbose, OldVerbose),
            set_prolog_flag(verbose, silent)
        ),
        catch(load_files(Full_Path, [if(not_loaded), must_be_module(false)]),
              Error,
              print_plugin_error(Full_Path, Error)),
        set_prolog_flag(verbose, OldVerbose)
    ),
    !.
load_plugin_file(Full_Path) :-
    format(user_error,
           "~n[ERROR] Plugin ~w failed to load (directive failed without exception).~n",
           [Full_Path]),
    format(user_error,
           "       Check the file for syntax errors or failed directives.~n~n", []).

%% print_plugin_error(+Path, +Error) is det.
%
%  Print a user-friendly error message for a failed plugin load.
print_plugin_error(Full_Path, unwind(halt(Code))) :-
    !,
    format(user_error,
           "~n[ERROR] Plugin ~w failed to load with exit code ~w.~n",
           [Full_Path, Code]),
    format(user_error,
           "       This usually means a syntax error, missing module import,~n", []),
    format(user_error,
           "       a failed directive, or singleton variables in a clause head~n", []),
    format(user_error,
           "       (prefix unused head variables with _ to fix).~n", []),
    format(user_error,
           "       The server will continue without this plugin.~n~n", []).
print_plugin_error(Full_Path, error(existence_error(source_sink, Module), _)) :-
    !,
    format(user_error,
           "~n[ERROR] Plugin ~w failed to load: module ~w not found.~n",
           [Full_Path, Module]),
    format(user_error,
           "       The plugin imports a module that does not exist in this build.~n", []),
    format(user_error,
           "       The server will continue without this plugin.~n~n", []).
print_plugin_error(Full_Path, error(permission_error(load, http_handler, Path_Spec), _)) :-
    !,
    format(user_error,
           "~n[ERROR] Plugin ~w failed to load: duplicate HTTP route ~w.~n",
           [Full_Path, Path_Spec]),
    format(user_error,
           "       Another plugin or the core server already registers this route.~n", []),
    format(user_error,
           "       The server will continue without this plugin.~n~n", []).
print_plugin_error(Full_Path, Error) :-
    format(user_error,
           "~n[ERROR] Plugin ~w failed to load:~n", [Full_Path]),
    format(user_error,
           "       ~q~n", [Error]),
    format(user_error,
           "       The server will continue without this plugin.~n~n", []).

load_foreign_plugins(Path, Files) :-
    forall((member(File, Files),
            shared_object_extension(File)),
           (   directory_file_path(Path, File, Full_Path),
               catch(load_foreign_library(Full_Path),
                     Error,
                     format(user_error,
                            "[ERROR] Failed to load foreign plugin ~w: ~q~n",
                            [Full_Path, Error])))).

shared_object_extension(File) :-
    (   file_name_extension(_, dylib, File)
    ;   file_name_extension(_, so, File)),
    !.

%%% ====================================================================
%%% @shared cascade delete hook
%%%
%%% Fires before commit. For each removed triple whose object is a
%%% @shared target, checks whether the target has zero remaining
%%% references (from ANY source, ANY predicate). If so, cascade-deletes
%%% it. Recurses: the cascade-deleted document may orphan further
%%% @shared targets.
%%%
%%% The hook mutates validation objects in-place (via nb_set_dict) when
%%% cascade deletes are needed. nb_set_dict modifications are
%%% non-backtrackable and persist even when the hook fails (which is
%%% the success case — no witness means success).
%%%
%%% Termination guarantee:
%%%   - cascade_shared_deletes uses a Visited set to avoid re-deleting
%%%     the same document within one iteration
%%%   - is_shared_target_live uses a Visited set to detect circular
%%%     references during liveness checks
%%%   - Between iterations, the layer is mutated so deleted documents
%%%     no longer appear in xrdf queries — has_shared_orphans will not
%%%     rediscover them
%%% ====================================================================

%% pre_commit_hook(+Validations, -Witness)
%
%  Entry point for @shared cascade delete.
%  On success (cascade completed), performs mutations and FAILS (no witness).
%  On error, succeeds with a witness.
%
%  Optimised: checks two lightweight conditions before calling Rust cascade:
%  1. Schema has @shared types (constant-time schema check)
%  2. Transaction has at least one deleted instance triple (O(1) — stops at first)
%  This replaces the expensive full find_orphaned_shared_target scan while still
%  avoiding the cascade on pure INSERT operations.
pre_commit_hook(Validations, Witness) :-
    member(Validation, Validations),
    has_reference_counted_schema_types(Validation),
    has_any_instance_deletions(Validation),
    !,
    perform_shared_cascade(Validation, Result),
    Result = error(Witness).

%% has_reference_counted_schema_types(+Validation)
%
%  True if the schema contains any reference-counted types. Lightweight
%  check — only examines schema structure, NOT instance data or deleted
%  triples.
has_reference_counted_schema_types(Validation) :-
    database_schema(Validation, Schema),
    schema_is_reference_counted(Schema, _).

%% schema_is_reference_counted(+Schema, ?Class)
%
%  True if instances of Class are reaped by this cascade when their last
%  reference disappears: @shared documents, and ValueHash subdocuments,
%  whose identity ignores the parent that holds them.
schema_is_reference_counted(Schema, Class) :-
    schema_is_shared(Schema, Class).
schema_is_reference_counted(Schema, Class) :-
    xrdf(Schema, Class, sys:key, Key),
    xrdf(Schema, Key, rdf:type, sys:'ValueHash'),
    schema_is_subdocument(Schema, Class).

%% has_any_instance_deletions(+Validation)
%
%  True if the instance graph has at least one deleted triple.
%  O(1) — stops at the first match. This guards against firing the
%  cascade on pure INSERT transactions.
has_any_instance_deletions(Validation) :-
    database_instance(Validation, Instance),
    xrdf_deleted(Instance, _, _, _),
    !.

%% perform_shared_cascade(+Validation, -Result)
%
%  Performs the cascade delete loop using Rust fast path.
%  The Rust predicate '$doc':cascade_shared/3 collects candidates internally
%  from the layer's triple removals (negative delta) — objects of deleted
%  triples that are instances of @shared types — and checks liveness only
%  for those candidates. Iterates until no more orphans are found (Count = 0).
perform_shared_cascade(Validation, Result) :-
    % Convert validation to transaction (gets a fresh builder)
    validation_objects_to_transaction_objects([Validation], [Transaction]),
    % Get document context from the transaction (reflects current committed layer)
    '$doc':get_document_context(Transaction, true, false, Context),
    % Ensure the transaction has an instance builder
    ensure_transaction_has_builder(instance, Transaction),
    % Call Rust fast path: collects candidates from layer removals and deletes orphans
    (   catch(
            '$doc':cascade_shared(Context, Transaction, Count),
            Error,
            (   json_log_warning_formatted(
                    'Rust cascade_shared failed: ~q', [Error]),
                fail
            )
        )
    ->  (   Count > 0
        ->  % Commit the transaction builder to get new layers
            transaction_objects_to_validation_objects([Transaction], [New_Validation]),
            % Update the original validation object's instance layer in place
            update_validation_instance_layer(Validation, New_Validation),
            % Iterate: deleting @shared docs may orphan further @shared targets
            perform_shared_cascade(Validation, Result)
        ;   % Count = 0: no orphans found, cascade complete
            Result = ok
        )
    ;   % Rust call failed — fall back to Prolog cascade
        perform_shared_cascade_prolog(Validation, Result)
    ).

%% perform_shared_cascade_prolog(+Validation, -Result)
%
%  Fallback: pure Prolog cascade (used if Rust predicate is unavailable).
%  Uses find_orphaned_shared_target which scans xrdf_deleted for candidates
%  that are @shared instances, then checks liveness for each.
perform_shared_cascade_prolog(Validation, Result) :-
    validation_objects_to_transaction_objects([Validation], [Transaction]),
    empty_assoc(Empty_Visited),
    cascade_shared_deletes(Transaction, Validation, Empty_Visited, Cascade_Result),
    (   Cascade_Result = done
    ->  transaction_objects_to_validation_objects([Transaction], [New_Validation]),
        update_validation_instance_layer(Validation, New_Validation),
        %% Check if more orphans remain
        (   empty_assoc(Empty2),
            find_orphaned_shared_target(Validation, Empty2, _)
        ->  perform_shared_cascade_prolog(Validation, Result)
        ;   Result = ok
        )
    ;   Result = error(Cascade_Result)
    ).

%% cascade_shared_deletes(+Transaction, +Validation, +Visited, -Result)
%
%  Find all orphaned @shared targets in this iteration and delete them.
%  Uses the Validation for reading (schema lookups, liveness checks)
%  and Transaction for writing (delete_document).
%  Visited is an assoc map for O(log n) membership checks.
%  Result is 'done' on success, or a witness dict on error.
cascade_shared_deletes(Transaction, Validation, Visited, Result) :-
    (   find_orphaned_shared_target(Validation, Visited, Target)
    ->  (   catch(
                delete_document(Transaction, Target),
                Error,
                (   json_log_warning_formatted(
                        'Shared cascade delete failed for ~q: ~q', [Target, Error]),
                    fail
                )
            )
        ->  put_assoc(Target, Visited, true, New_Visited),
            cascade_shared_deletes(Transaction, Validation, New_Visited, Result)
        ;   Result = witness{
                '@type': shared_cascade_delete_failed,
                target: Target
            }
        )
    ;   Result = done
    ).

%% find_orphaned_shared_target(+Validation, +Visited, -Target)
%
%  Find a @shared target that has lost references and is no longer
%  reachable from any non-@shared document.
%  Deterministic — returns the first match.
%  Visited is an assoc map for O(log n) membership checks.
find_orphaned_shared_target(Validation, Visited, Target) :-
    database_instance(Validation, Instance),
    database_schema(Validation, Schema),
    % Enumerate removed triples whose object is an atom (node IRI)
    xrdf_deleted(Instance, _S, _P, Target),
    atom(Target),
    % Exclude already-visited (already deleted) targets
    \+ get_assoc(Target, Visited, _),
    % Check the target still has a type triple (not already deleted)
    xrdf(Instance, Target, rdf:type, Target_Class),
    % Check the target is a reference-counted class instance
    schema_is_reference_counted(Schema, Target_Class),
    % Liveness check: target is NOT reachable from any non-@shared document
    empty_assoc(Empty_Live_Visited),
    \+ is_shared_target_live(Validation, Target, Empty_Live_Visited),
    !.

%% is_shared_target_live(+Validation, +Target, +Visited)
%
%  True if Target (a @shared instance) is reachable from at least one
%  non-@shared document. Handles circular references via Visited assoc.
%  A @shared target is live if:
%    - Any non-@shared document directly references it, OR
%    - A @shared document that is itself live references it.
is_shared_target_live(Validation, Target, Visited) :-
    database_instance(Validation, Instance),
    database_schema(Validation, Schema),
    % Find a triple pointing to Target
    xrdf(Instance, Source, _P, Target),
    % Source must not be Target itself and not already visited
    Source \= Target,
    \+ get_assoc(Source, Visited, _),
    % Check: is Source a reference-counted instance?
    (   xrdf(Instance, Source, rdf:type, Source_Class),
        schema_is_reference_counted(Schema, Source_Class)
    ->  % Source is @shared — recurse: is Source itself reachable from non-@shared?
        put_assoc(Target, Visited, true, New_Visited),
        is_shared_target_live(Validation, Source, New_Visited)
    ;   % Source is NOT @shared (or has no type = was deleted) — Target is live!
        true
    ).

%% update_validation_instance_layer(+OldValidation, +NewValidation)
%
%  Mutably updates the instance layer in the old validation object
%  with the new committed layer from the new validation object.
update_validation_instance_layer(OldValidation, NewValidation) :-
    OldValidation.instance_objects = [Old_Instance_Obj|_],
    NewValidation.instance_objects = [New_Instance_Obj|_],
    New_Layer = New_Instance_Obj.read,
    nb_set_dict(read, Old_Instance_Obj, New_Layer),
    nb_set_dict(changed, Old_Instance_Obj, true).

%% embedding_for_type(+GraphSpec, +Type_IRI, +Document, -Markdown) is semidet.
%
%  Multifile hook for plugins to provide a default embedding string
%  for documents of a given type when no embedding query+template
%  is defined in the schema metadata.
%
%  GraphSpec is the data product path (e.g. "admin/testdb").
%  Type_IRI is the fully expanded type IRI.
%  Document is the JSON dict of the document.
%  Markdown is the output string to embed.
%
%  The /4 arity tries the graphspec-specific clause first.
%  The /3 arity is the fallback that ignores the graphspec.
embedding_for_type(_, _, _, _) :- fail.

%% embedding_for_type(+Type_IRI, +Document, -Markdown) is semidet.
%
%  Fallback hook without graphspec. Tried after all /4 clauses fail.
embedding_for_type(_, _, _) :- fail.

%% vectorlink_admin_user(-User) is semidet.
%
%  Multifile hook provided by the vectorlink plugin.
%  Returns the admin user for HTTP Basic auth to the search backend.
vectorlink_admin_user(_) :- fail.

%% vectorlink_admin_secret(-Secret) is semidet.
%
%  Multifile hook provided by the vectorlink plugin.
%  Returns the admin secret for HTTP Basic auth to the search backend.
vectorlink_admin_secret(_) :- fail.

%% post_fast_forward_hook(+Branch_Descriptor, +Applied_Commit_Ids)
%
%  Multifile hook fired after commits are applied to a branch outside
%  the regular transaction commit path — clone and pull apply their
%  commits via fast_forward_branch/3, which post_commit_hook never sees.
%  Declared dynamic so tests can assert recorder clauses.
post_fast_forward_hook(_, _) :- fail.

%% readiness_component(-Component) is nondet.
%
%  Multifile hook: a plugin declares a component name that participates
%  in startup readiness. The server marks every declared component
%  pending before it starts accepting requests; the plugin then reports
%  readiness via readiness:readiness_ready/1 or
%  readiness:readiness_failed/2 when its initialization finishes.
readiness_component(_) :- fail.

%% background_readiness_component(-Component) is nondet.
%
%  Multifile hook: like readiness_component/1, but the component does not
%  hold server readiness — probes report ready while it initializes.
%  Requests that need it still wait through readiness:await_readiness/2,
%  and boot still fails on its init error. The component must still be
%  declared through readiness_component/1 to be registered at all.
background_readiness_component(_) :- fail.

:- begin_tests(foreign_plugin_loader, [concurrent(false)]).

test(shared_object_extension_dylib) :-
    shared_object_extension('libhello_plugin.dylib').

test(shared_object_extension_so) :-
    shared_object_extension('libhello_plugin.so').

test(shared_object_extension_rejects_pl, [fail]) :-
    shared_object_extension('webserver_hello.pl').

test(shared_object_extension_rejects_txt, [fail]) :-
    shared_object_extension('readme.txt').

test(load_foreign_plugins_empty_dir) :-
    tmp_file(temp, TmpDir),
    make_directory(TmpDir),
    call_cleanup(
        load_foreign_plugins(TmpDir, []),
        delete_directory(TmpDir)).

test(load_foreign_plugins_no_so_files) :-
    tmp_file(temp, TmpDir),
    make_directory(TmpDir),
    call_cleanup(
        load_foreign_plugins(TmpDir, ['webserver_hello.pl', 'readme.txt']),
        delete_directory(TmpDir)).

:- end_tests(foreign_plugin_loader).

:- begin_tests(builtin_plugin_path, [concurrent(false)]).

test(plugin_dirs_only_existing_dirs) :-
    plugin_dirs(Dirs),
    forall(member(D, Dirs), exists_directory(D)).

test(plugin_dirs_builtin_precedes_user) :-
    once((   builtin_plugin_path(Builtin),
             plugin_path(User),
             exists_directory(Builtin),
             exists_directory(User)
         ->  plugin_dirs(Dirs),
             nth0(Bi, Dirs, Builtin),
             nth0(Ui, Dirs, User),
             assertion(Bi < Ui)
         ;   true
         )).

test(builtin_plugin_path_env_override) :-
    tmp_file(temp, TmpDir),
    make_directory(TmpDir),
    setup_call_cleanup(
        setenv('TERMINUSDB_BUILTIN_PLUGINS_PATH', TmpDir),
        (   abolish_table_subgoals(config:builtin_plugin_path(_)),
            builtin_plugin_path(Path)),
        unsetenv('TERMINUSDB_BUILTIN_PLUGINS_PATH')),
    abolish_table_subgoals(config:builtin_plugin_path(_)),
    absolute_file_name(TmpDir, Expected),
    assertion(Path =@= Expected).

:- end_tests(builtin_plugin_path).
