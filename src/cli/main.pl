:- module(cli, [cli_toplevel/0, run/1]).

/** <module> HTTP server module
 *
 * This module implements the database server. It is primarily composed
 * of a number of RESTful APIs which exchange information in JSON format
 * over HTTP. This is intended as a mechanism for interprocess
 * communication via *API* and not as a fully fledged high performance
 * server.
 *
 **/

:- use_module(core(query/json_woql),[initialise_woql_contexts/0]).
:- use_module(core(api)).
:- use_module(core(api/api_init), [update_system_graphs/0]).
:- use_module(core(triple)).
:- use_module(server(main), [terminus_server/2, print_warnings_and_halt_errors/0]).
:- use_module(library(json)).
:- use_module(core(query)).
:- use_module(core(transaction), [open_descriptor/2, organization_database_name_uri/4]).
:- use_module(core(document), [get_document/3]).
:- use_module(library(optparse)).
:- use_module(core(util),
              [do_or_die/2, token_authorization/2,
               basic_authorization/3, intersperse/3,
               negative_to_infinity/2,
               with_memory_file/1,
               alternate/2,
               with_memory_file_stream/3]).
% load_plugins/0 is only needed by `serve`; store-touching commands skip it
% so per-invocation startup stays cheap (hook entry points degrade cleanly —
% invoked via findall/forall, with shipping defaults in core modules).
:- use_module(core(plugins), [load_plugins/0]).
:- use_module(cli(banner), [print_banner/0, print_banner/2]).
% The mcp entry point lives in the builtin plugin (loaded by load_plugins).
% Declaring it multifile here keeps qsave's undefined-predicate check from
% flagging the qualified call, without pulling the plugin into the state.
:- multifile mcp:run_stdio/1.
% Likewise the indexer boot detection — picks the embedded vectorlink
% backend when an OpenAI-compatible endpoint answers at startup.
:- multifile vectorlink:auto_configure_indexer/0.
:- use_module(library(prolog_stack), [print_prolog_backtrace/2]).
:- use_module(library(apply)).
:- use_module(library(lists)).
:- use_module(library(readutil)).
:- use_module(library(yall)).
:- use_module(library(pcre)).
:- use_module(library(url)).
:- use_module(library(option)).
:- use_module(library(plunit), [run_tests/0, run_tests/1]).
:- use_module(library(settings)).
:- use_module(library(terminus_store), [terminus_store_version/1]).

:- use_module(config(terminus_config), [terminusdb_version/1, check_all_env_vars/0,
                                       log_format/1, set_memory_mode/0]).

% Meta-predicate declaration must appear before any caller to satisfy xref.
:- meta_predicate api_report_errors(?,0).

% Commands that never open the store: skipping update_system_graphs keeps
% them cheap and safe on locked or corrupt stores.
store_free_invocation(Argv) :-
    (   Argv = []
    ;   Argv = [Cmd|_],
        member(Cmd, ['--version', help])
    ;   member(Help_Flag, ['-h', '--help']),
        member(Help_Flag, Argv)
    ).

%% normalize_argv(+Argv0, -Argv) is det.
%
%  Shortcuts expanded before any dispatch or store logic inspects the
%  arguments: -v is --version, and bare init is store init, so a new
%  user can type the obvious thing.
normalize_argv(['-v'|Rest], ['--version'|Rest]) :- !.
normalize_argv([init|Rest], [store,init|Rest]) :- !.
normalize_argv(Argv, Argv).

cli_toplevel :-
    current_prolog_flag(argv, Argv0),
    normalize_argv(Argv0, Argv),
    % One-shot commands exit right after running — SWI's background
    % atom-GC daemon buys nothing and can still be collecting at halt,
    % producing "threads wouldn't die: [gc]" on stderr. Serve and mcp
    % are long-lived and keep the daemon.
    (   Argv = [Cmd|_],
        memberchk(Cmd, [serve, mcp])
    ->  print_warnings_and_halt_errors
    ;   catch(set_prolog_flag(gc_thread, false), _, true)),
    initialise_log_settings,
    % serve's --port/--store envs must land before update_system_graphs
    % opens (and tables) db_path.
    apply_serve_env_defaults(Argv),
    initialise_signals(Argv),
    (   store_free_invocation(Argv)
    ->  true
    ;   catch_with_backtrace(
            update_system_graphs,
            Store_Upgrade_Error,
            (   (   Store_Upgrade_Error = error(configuration_error(Message), _)
                ->  format(user_error, '~N[ERROR] ~s~n', [Message])
                ;   format(user_error, '~N[ERROR] Store upgrade failed:~n', []),
                    report_unexpected_error(Store_Upgrade_Error)
                ),
                halt(1)))
    ),
    % Better error handling here...
    (   catch_with_backtrace(
            (   set_prolog_flag(verbose, true),
                run(Argv),
                set_prolog_flag(verbose, false)
            ),
            Exception,
            (   Exception = unwind(halt(Code))
            ->  halt(Code)
            ;   Exception = error(io_error(write,user_output),_)
            ->  halt(0)
            ;   Exception = error(rust_io_error('WriteZero',_),_)
            ->  halt(0)
            ;   Exception = error(signal(int, _), _)
            ->  halt(130)
            ;   Exception = error(Error,context(prolog_stack(Stack),_)),
                print_prolog_backtrace(user_error, Stack)
            ->  format(user_error, "~NError: ~q~n~n", [Error]),
                halt(1)
            ;   format(user_error, "~NError: ~q~n~n", [Exception]),
                halt(1)
            ))
    ->  halt(0)
    ;   halt(1)
    ).

% commands
opt_spec(help,'terminusdb help',
         'Display help regarding terminusdb.',
         [[opt(markdown),
           type(boolean),
           shortflags([m]),
           longflags([markdown]),
           default(false),
           help('generate help as markdown')]]).
opt_spec(test,'terminusdb test OPTIONS',
         'Run internal TerminusDB tests.',
         [[opt(help),
           type(boolean),
           shortflags([h]),
           longflags([help]),
           default(false),
           help('print help for `test` command')],
          [opt(test),
           type(term),
           shortflags([t]),
           longflags([test]),
           default([]),
           help('Run a specific test')]]).
opt_spec(serve,'terminusdb serve OPTIONS',
         'Run the TerminusDB server.',
         [[opt(help),
           type(boolean),
           shortflags([h]),
           longflags([help]),
           default(false),
           help('Print help for `serve` command')],
          [opt(interactive),
           type(boolean),
           shortflags([i]),
           longflags([interactive]),
           default(false),
           help('Run server in interactive mode')],
          [opt(memory),
           type(atom),
           shortflags([m]),
           longflags([memory]),
           meta(password),
           default('_'),
           help('Run server in-memory, without a persistent store. Takes a password as an optional argument. The in-memory store will be initialized with an admin account with the given password. If absent, the admin account will have \'root\' as a password.')],
          [opt(port),
           type(integer),
           shortflags([p]),
           longflags([port]),
           meta('PORT'),
           help('Port to listen on. Overrides TERMINUSDB_SERVER_PORT (default 6363).')],
          [opt(store),
           type(atom),
           shortflags([s]),
           longflags([store]),
           meta('DIR'),
           help('Storage root directory. Overrides TERMINUSDB_STORE and TERMINUSDB_SERVER_DB_PATH (default ~~/.terminusdb). The db lives at <root>/db, vectorlink at <root>/vectorlink.')]]).
opt_spec(mcp,'terminusdb mcp OPTIONS',
         'Run an MCP (Model Context Protocol) server on stdin/stdout against the local store. No port is opened. Connect a client such as Claude Code with `claude mcp add terminusdb -- terminusdb mcp`. Configuration is via environment variables: TERMINUSDB_STORE (storage root — the db lives at <root>/db, vectorlink at <root>/vectorlink; default ~/.terminusdb) or the legacy TERMINUSDB_SERVER_DB_PATH (db dir directly), TERMINUSDB_INDEXER_BACKEND (semantic indexer — the embedded vectorlink backend is selected automatically at startup when an OpenAI-compatible endpoint such as Ollama answers on localhost:11434, VECTORLINK_EMBED_URL to point elsewhere; set vectorlink|http_vectorlink|none explicitly to override), TERMINUSDB_MEMORY_PASSWORD (run in-memory without a persistent store, with the value as admin password — empty means \'root\').',
         [[opt(help),
           type(boolean),
           shortflags([h]),
           longflags([help]),
           default(false),
           help('Print help for `mcp` command')]]).
opt_spec(list,'terminusdb list OPTIONS',
         'List available databases. [DEPRECATED]',
         [[opt(help),
           type(boolean),
           shortflags([h]),
           longflags([help]),
           default(false),
           help('print help for the `list` command')],
          [opt(branches),
           type(boolean),
           shortflags([b]),
           longflags([branches]),
           default(true),
           help('also describe the available branches')],
          [opt(json),
           type(boolean),
           shortflags([j]),
           longflags([json]),
           default(false),
           help('Return a JSON as the result of the `list` command')]]).
opt_spec(optimize,'terminusdb optimize DB_SPEC OPTIONS',
         'Optimize a database (including _system and _meta).',
         [[opt(help),
           type(boolean),
           shortflags([h]),
           longflags([help]),
           default(false),
           help('print help for the `optimize` command')]]).
opt_spec(query,'terminusdb query DB_SPEC QUERY OPTIONS',
         'Query a database.',
         [[opt(help),
           type(boolean),
           shortflags([h]),
           longflags([help]),
           default(false),
           help('print help for the `query` command')],
          [opt(message),
           type(atom),
           longflags([message]),
           shortflags([m]),
           default('cli query'),
           help('message to associate with the commit')],
          [opt(author),
           type(atom),
           longflags([author]),
           shortflags([a]),
           default('admin'),
           help('author to place on the commit')],
          [opt(optimize),
           type(boolean),
           shortflags([o]),
           longflags([optimize]),
           default(true),
           help('allow query reordering')],
          [opt(library),
           type(atom),
           shortflags([l]),
           longflags([library]),
           default('_'),
           help('Add a WOQL library to use for defined predicates.')],
          [opt(json),
           type(boolean),
           longflags([json]),
           shortflags([j]),
           default(false),
           help('return results as a json object')]
         ]).
opt_spec(push,'terminusdb push DB_SPEC',
         'Push a branch.',
         [[opt(help),
           type(boolean),
           shortflags([h]),
           longflags([help]),
           default(false),
           help('print help for the `push` command')],
          [opt(branch),
           type(atom),
           shortflags([b]),
           longflags([branch]),
           default(main),
           help('set the origin branch for push')],
          [opt(remote_branch),
           type(atom),
           shortflags([e]),
           longflags(['remote-branch']),
           default('_'),
           help('set the branch on the remote for push')],
          [opt(remote),
           type(atom),
           shortflags([r]),
           longflags([remote]),
           default(origin),
           help('the name of the remote to use')],
          [opt(prefixes),
           type(boolean),
           shortflags([x]),
           longflags([prefixes]),
           default(false),
           help('send prefixes for database')],
          [opt(token),
           type(atom),
           shortflags([t]),
           longflags([token]),
           default('_'),
           help('machine access token')],
          [opt(user),
           type(atom),
           shortflags([u]),
           longflags([user]),
           default('_'),
           help('the user on the remote (anonymous if omitted)')],
          [opt(password),
           type(atom),
           shortflags([p]),
           longflags([password]),
           default('_'),
           help('the password on the remote')]]).
opt_spec(clone,'terminusdb clone URI <DB_SPEC>',
         'Clone a database (into DB_SPEC).',
         [[opt(help),
           type(boolean),
           shortflags([h]),
           longflags([help]),
           default(false),
           help('print help for the `clone` command')],
          [opt(token),
           type(atom),
           shortflags([t]),
           longflags([token]),
           default('_'),
           help('machine access token')],
          [opt(user),
           type(atom),
           shortflags([u]),
           longflags([user]),
           default('_'),
           help('the user on the remote (anonymous if omitted)')],
          [opt(password),
           type(atom),
           shortflags([p]),
           longflags([password]),
           default('_'),
           help('the password on the remote')],
          [opt(organization),
           type(term),
           longflags([organization]),
           shortflags([o]),
           default(admin),
           help('organizational owner of the cloned database')],
          [opt(label),
           type(atom),
           longflags([label]),
           shortflags([l]),
           default('_'),
           help('label to use for this database')],
          [opt(remote),
           type(string),
           longflags([remote]),
           shortflags([r]),
           default("origin"),
           help('remote to use for this database')],
          [opt(comment),
           type(atom),
           longflags([comment]),
           shortflags([c]),
           default(''),
           help('long description of the cloned database')],
          [opt(public),
           type(boolean),
           longflags([public]),
           shortflags([b]),
           default(false),
           help('whether the cloned database is to be public')]]).
opt_spec(pull,'terminusdb pull BRANCH_SPEC',
         'Pull a branch from a database.',
         [[opt(help),
           type(boolean),
           shortflags([h]),
           longflags([help]),
           default(false),
           help('print help for the `pull` command')],
          [opt(remote_branch),
           type(atom),
           shortflags([e]),
           longflags(['remote-branch']),
           default('_'),
           help('set the branch on the remote for pull')],
          [opt(remote),
           type(atom),
           shortflags([r]),
           longflags([remote]),
           default(origin),
           help('the name of the remote to use')],
          [opt(token),
           type(atom),
           shortflags([t]),
           longflags([token]),
           default('_'),
           help('machine access token')],
          [opt(user),
           type(atom),
           shortflags([u]),
           longflags([user]),
           default('_'),
           help('the user on the remote (anonymous if omitted)')],
          [opt(password),
           type(atom),
           shortflags([p]),
           longflags([password]),
           default('_'),
           help('the password on the remote')]]).
opt_spec(fetch,'terminusdb fetch DB_SPEC',
         'fetch data from a remote.',
         [[opt(help),
           type(boolean),
           shortflags([h]),
           longflags([help]),
           default(false),
           help('print help for the `fetch` command')],
          [opt(remote),
           type(atom),
           shortflags([r]),
           longflags([remote]),
           default(origin),
           help('the name of the remote to use')],
          [opt(token),
           type(atom),
           shortflags([t]),
           longflags([token]),
           default('_'),
           help('machine access token')],
          [opt(user),
           type(atom),
           shortflags([u]),
           longflags([user]),
           default('_'),
           help('the user on the remote (anonymous if omitted)')],
          [opt(password),
           type(atom),
           shortflags([p]),
           longflags([password]),
           default('_'),
           help('the password on the remote')]]).
opt_spec(rebase,'terminusdb rebase TO_DATABASE_SPEC FROM_DATABASE_SPEC OPTIONS',
         'Rebase a database with commits from FROM_DATABASE_SPEC into TO_DATABASE_SPEC.',
         [[opt(help),
           type(boolean),
           longflags([help]),
           shortflags([h]),
           default(false),
           help('print help for the `rebase` command')],
          [opt(author),
           type(atom),
           longflags([author]),
           shortflags([a]),
           default(admin),
           help('The author of the rebase')],
          [opt(conflict_resolution),
           type(atom),
           longflags(['conflict-resolution', conflict_resolution]),
           default(error),
           help('Conflict resolution: error, ours, theirs, or merge')]
         ]).
opt_spec(squash,'terminusdb squash DATABASE_SPEC OPTIONS',
         'Squash a commit.',
         [[opt(help),
           type(boolean),
           longflags([help]),
           shortflags([h]),
           default(false),
           help('print help for the `squash` command')],
          [opt(json),
           type(boolean),
           longflags([json]),
           shortflags([j]),
           default(false),
           help('output result status as JSON')],
          [opt(message),
           type(atom),
           longflags([message]),
           shortflags([m]),
           default('cli: squash'),
           help('message to associate with the commit')],
          [opt(author),
           type(atom),
           longflags([author]),
           shortflags([a]),
           default(admin),
           help('author to place on the commit')]
         ]).
opt_spec(rollup,'terminusdb rollup DATABASE_SPEC OPTIONS',
         'Creates an optimisation layer for queries on the given commit.',
         [[opt(help),
           type(boolean),
           longflags([help]),
           shortflags([h]),
           default(false),
           help('print help for the `rollup` command')]
         ]).
opt_spec(bundle,'terminusdb bundle DATABASE_SPEC OPTIONS',
         'Create a pack for a given DATABASE_SPEC that can then be reconsistuted with `terminusdb unbundle`.',
         [[opt(help),
           type(boolean),
           longflags([help]),
           shortflags([h]),
           default(false),
           help('print help for the `bundle` command')],
          [opt(output),
           type(atom),
           longflags([output]),
           shortflags([o]),
           default('_'),
           help('file name to use for pack output file (defaults to descriptor based name).')]
         ]).
opt_spec(unbundle,'terminusdb unbundle DATABASE_SPEC FILE OPTIONS',
         'Unbundle a bundle file.',
         [[opt(help),
           type(boolean),
           longflags([help]),
           shortflags([h]),
           default(false),
           help('print help for the `unbundle` command')]
         ]).
opt_spec(diff,'terminusdb diff [Path] OPTIONS',
         'Create a diff between two JSONs, a JSON and a commit (path required),
or two commits (path required).',
         [[opt(help),
           type(boolean),
           longflags([help]),
           shortflags([h]),
           default(false),
           help('print help for the `diff` command')],
          [opt(before),
           type(atom),
           longflags([before]),
           shortflags([b]),
           default('_'),
           help('JSON document which is the *before*')],
          [opt(after),
           type(atom),
           longflags([after]),
           shortflags([a]),
           default('_'),
           help('JSON document which is the *after*')],
          [opt(keep),
           type(atom),
           longflags([keep]),
           shortflags([k]),
           default('{"@id" : true, "_id" : true}'),
           help('Skeleton of the document to retain as context')],
          [opt(copy_value),
           type(boolean),
           longflags(['copy-value',copy_value]),
           shortflags([c]),
           default(false),
           help('Maintain explit copies of diffs in lists')],
          [opt(unfold),
           type(boolean),
           longflags([unfold]),
           shortflags([u]),
           default(true),
           help('Expand subdocuments inline when comparing documents from commits')],
          [opt(docid),
           type(atom),
           longflags([docid]),
           shortflags([d]),
           default('_'),
           help('document id to use for comparisons')],
          [opt(before_commit),
           type(atom),
           longflags([before_commit,'before-commit']),
           shortflags([p]),
           default('_'),
           help('Commit or branch of the *before* document(s)')],
          [opt(after_commit),
           type(atom),
           longflags([after_commit,'after-commit']),
           shortflags([s]),
           default('_'),
           help('Commit or branch of the *after* document(s)')],
          [opt(start),
           type(integer),
           longflags([start]),
           shortflags([n]),
           default(0),
           help('How many diff results to skip before returning (ignored if not comparing resources)')],
          [opt(count),
           type(integer),
           longflags([count]),
           shortflags([l]),
           default(-1),
           help('Number of results to return (ignored if not comparing resources)')]
         ]).
opt_spec(apply,'terminusdb apply [Path] OPTIONS',
         'Apply a diff to path which is obtained from the differences between two commits',
         [[opt(help),
           type(boolean),
           longflags([help]),
           shortflags([h]),
           default(false),
           help('print help for the `apply` command')],
          [opt(message),
           type(atom),
           longflags([message]),
           shortflags([m]),
           default('cli: apply'),
           help('message to associate with the commit')],
          [opt(author),
           type(atom),
           longflags([author]),
           shortflags([a]),
           default(admin),
           help('author to place on the commit')],
          [opt(keep),
           type(atom),
           longflags([keep]),
           shortflags([k]),
           default('{"@id" : true, "_id" : true}'),
           help('Skeleton of the document to retain as context')],
          [opt(type),
           type(atom),
           longflags([type]),
           shortflags([t]),
           default(squash),
           help('Variety of commit to create on apply (currently only squash)')],
          [opt(graph_type),
           type(atom),
           longflags(['graph-type',graph_type]),
           default(both),
           help('Merge both graphs, schema only, or instance only')],
          [opt(match_final_state),
           type(boolean),
           longflags(['match-final-state',match_final_state]),
           shortflags([f]),
           default(true),
           help('Allow conflicting patch to apply if patch would yield the same final state')],
          [opt(before_commit),
           type(atom),
           longflags([before_commit,'before-commit']),
           shortflags([p]),
           help('Commit of the *before* document(s)')],
          [opt(after_commit),
           type(atom),
           longflags([after_commit,'after-commit']),
           shortflags([s]),
           help('Commit of the *after* document(s)')]
         ]).
opt_spec(log,'terminusdb log DB_SPEC',
         'Get the log for a branch given by DB_SPEC.',
         [[opt(help),
           type(boolean),
           longflags([help]),
           shortflags([h]),
           default(false),
           help('print help for the `log` command')],
          [opt(json),
           type(boolean),
           longflags([json]),
           shortflags([j]),
           default(false),
           help('return log as JSON')],
          [opt(start),
           type(integer),
           longflags([start]),
           shortflags([s]),
           default(0),
           help('How far back in commit log to start giving results')],
          [opt(count),
           type(integer),
           longflags([count]),
           shortflags([c]),
           default(-1),
           help('Number of results to return')],
          [opt(verbose),
           type(boolean),
           longflags([verbose]),
           shortflags([v]),
           default(false),
           help('Give back additional information on commits')],
          [opt(diff),
           type(boolean),
           longflags([diff]),
           shortflags([d]),
           default(false),
           help('include the document diff of each commit')]
         ]).
opt_spec(history,'terminusdb history DB_SPEC',
         'Get the history for a given document by id in DB_SPEC.',
         [[opt(help),
           type(boolean),
           longflags([help]),
           shortflags([h]),
           default(false),
           help('print help for the `history` command')],
          [opt(id),
           type(atom),
           longflags([id]),
           shortflags([i]),
           default(false),
           help('The id of the document to provide history for')],
          [opt(json),
           type(boolean),
           longflags([json]),
           shortflags([j]),
           default(false),
           help('return history as JSON')],
          [opt(start),
           type(integer),
           longflags([start]),
           shortflags([s]),
           default(0),
           help('How far back in commit history to start giving results')],
          [opt(created),
           type(boolean),
           longflags([created]),
           shortflags([k]),
           default(false),
           help('return time of creation (does not report all history)')],
          [opt(updated),
           type(boolean),
           longflags([updated]),
           shortflags([u]),
           default(false),
           help('return time of last update (does not report all history)')],
          [opt(count),
           type(integer),
           longflags([count]),
           shortflags([c]),
           default(-1),
           help('Number of results to return')],
          [opt(verbose),
           type(boolean),
           longflags([verbose]),
           shortflags([v]),
           default(false),
           help('give back schema update information')],
          [opt(diff),
           type(boolean),
           longflags([diff]),
           shortflags([d]),
           default(false),
           help('include the document diff of each history entry')]
         ]).
opt_spec('enrich-history','terminusdb enrich-history DB_SPEC',
         'Enrich legacy commits with document change tracking metadata. Required before using fast=true on the history endpoint.',
         [[opt(help),
           type(boolean),
           longflags([help]),
           shortflags([h]),
           default(false),
           help('print help for the `enrich-history` command')],
          [opt(force),
           type(boolean),
           longflags([force]),
           shortflags([f]),
           default(false),
           help('force re-enrichment of all commits, even those already enriched')],
          [opt(diagnose),
           type(boolean),
           longflags([diagnose]),
           shortflags([d]),
           default(false),
           help('diagnose enrichment: print what each commit would produce without writing')]
         ]).
opt_spec(reset,'terminusdb reset BRANCH_SPEC COMMIT_OR_COMMIT_SPEC',
         'Reset the branch at BRANCH_SPEC to the COMMIT_OR_COMMIT_SPEC',
         [[opt(help),
           type(boolean),
           longflags([help]),
           shortflags([h]),
           default(false),
           help('print help for the `reset` command')]
         ]).
opt_spec(migration,'terminusdb migration BRANCH_SPEC',
         'Reset the branch at BRANCH_SPEC to the COMMIT_OR_COMMIT_SPEC',
         [[opt(help),
           type(boolean),
           longflags([help]),
           shortflags([h]),
           default(false),
           help('print help for the `migration` command')],
          [opt(author),
           type(atom),
           longflags([author]),
           shortflags([a]),
           default(admin),
           help('author to place on the commit')],
          [opt(message),
           type(atom),
           longflags([message]),
           shortflags([m]),
           default('cli: migration'),
           help('message to associate with the commit')],
          [opt(operations),
           type(atom),
           longflags([operations]),
           shortflags([o]),
           default('_'),
           help('operations to perform on the schema')],
          [opt(target),
           type(atom),
           longflags([target]),
           shortflags([t]),
           default('_'),
           help('resource with a schema as migration target')],
          [opt(verbose),
           type(boolean),
           longflags([verbose]),
           shortflags([v]),
           default(false),
           help('give back schema update information')],
          [opt(dry_run),
           type(boolean),
           longflags([dry_run]),
           shortflags([d]),
           default(false),
           help('provide information about what would occur if the operations were performed')]
         ]).
opt_spec(concat,'terminusdb concat DB_SPEC',
         'Concatenate any number of space-separated COMMIT_SPEC or BRANCH_SPEC (provided they are base layers only) passed on standard-input into a commit on DB_SPEC',
         [[opt(help),
           type(boolean),
           longflags([help]),
           shortflags([h]),
           default(false),
           help('print help for the `concat` command')],
          [opt(author),
           type(atom),
           longflags([author]),
           shortflags([a]),
           default(admin),
           help('author to place on the commit')],
          [opt(message),
           type(atom),
           longflags([message]),
           shortflags([m]),
           default('cli: concat'),
           help('message to associate with the commit')],
          [opt(json),
           type(boolean),
           shortflags([j]),
           longflags([json]),
           default(false),
           help('Return a JSON readable commit identifier')]
         ]).

% subcommands
opt_spec(branch,create,'terminusdb branch create BRANCH_SPEC OPTIONS',
         'Create a branch.',
         [[opt(help),
           type(boolean),
           longflags([help]),
           shortflags([h]),
           default(false),
           help('print help for the `branch create` sub command')],
          [opt(origin),
           type(atom),
           shortflags([o]),
           longflags([origin]),
           default(main),
           help('the origin branch to use (false for none)')]]).
opt_spec(branch,delete,'terminusdb branch delete BRANCH_SPEC OPTIONS',
         'Delete a branch.',
         [[opt(help),
           type(boolean),
           longflags([help]),
           shortflags([h]),
           default(false),
           help('print help for the `branch delete` sub command')]]).
opt_spec(db,list,'terminusdb list DB_SPEC [.. DB_SPECN] OPTIONS',
         'List available databases.',
         [[opt(help),
           type(boolean),
           shortflags([h]),
           longflags([help]),
           default(false),
           help('print help for the `list` command')],
          [opt(branches),
           type(boolean),
           shortflags([b]),
           longflags([branches]),
           default(false),
           help('also describe the available branches')],
          [opt(verbose),
           type(boolean),
           shortflags([v]),
           longflags([verbose]),
           default(false),
           help('return lots of metadata')],
          [opt(json),
           type(boolean),
           shortflags([j]),
           longflags([json]),
           default(false),
           help('Return a JSON as the result of the `list` command')]]).
opt_spec(db,create,'terminusdb db create DATABASE_SPEC OPTIONS',
         'Create a database.',
         [[opt(help),
           type(boolean),
           longflags([help]),
           shortflags([h]),
           default(false),
           help('print help for the `db create` sub command')],
          [opt(organization),
           type(term),
           longflags([organization]),
           shortflags([o]),
           default(admin),
           help('organizational owner of the database')],
          [opt(label),
           type(atom),
           longflags([label]),
           shortflags([l]),
           default('_'),
           help('label to use for this database')],
          [opt(comment),
           type(atom),
           longflags([comment]),
           shortflags([c]),
           default('_'),
           help('long description of this database')],
          [opt(public),
           type(boolean),
           longflags([public]),
           shortflags([p]),
           default(false),
           help('whether this database is to be public')],
          [opt(schema),
           type(boolean),
           longflags([schema]),
           shortflags([k]),
           default(true),
           help('whether to use a schema')],
          [opt(data_prefix),
           type(atom),
           longflags([data_prefix,'data-prefix']),
           shortflags([d]),
           default('terminusdb:///data/'),
           help('uri prefix to use for data')],
          [opt(schema_prefix),
           type(atom),
           longflags([schema_prefix,'schema-prefix']),
           shortflags([s]),
           default('terminusdb:///schema#'),
           help('uri prefix to use for schema')],
          [opt(prefixes),
           type(atom),
           longflags(['prefixes']),
           shortflags([x]),
           default('{}'),
           help('additional defined prefixes in JSON')]]).
opt_spec(db,delete,'terminusdb db delete DATABASE_SPEC OPTIONS',
         'Delete a database.',
         [[opt(help),
           type(boolean),
           longflags([help]),
           shortflags([h]),
           default(false),
           help('print help for the `db delete` sub command')],
          [opt(organization),
           type(term),
           longflags([organization]),
           shortflags([o]),
           default(admin),
           help('organizational owner of the database')],
          [opt(force),
           type(boolean),
           longflags([force]),
           shortflags([f]),
           default(false),
           help('force the deletion of the database (unsafe)')]]).
opt_spec(db,update,'terminusdb db update DATABASE_SPEC OPTIONS',
         'Update a database setting the OPTIONS in an existing database.',
         [[opt(help),
           type(boolean),
           longflags([help]),
           shortflags([h]),
           default(false),
           help('print help for the `db update` sub command')],
          [opt(label),
           type(atom),
           longflags([label]),
           shortflags([l]),
           default('_'),
           help('label to use for this database')],
          [opt(comment),
           type(atom),
           longflags([comment]),
           shortflags([c]),
           default('_'),
           help('long description of this database')],
          [opt(public),
           type(boolean),
           longflags([public]),
           shortflags([p]),
           default('_'),
           help('whether this database is to be public')],
          [opt(schema),
           type(boolean),
           longflags([schema]),
           shortflags([k]),
           default('_'),
           help('whether to use a schema')],
          [opt(prefixes),
           type(atom),
           longflags(['prefixes']),
           shortflags([x]),
           default('_'),
           help('Explicitly defined prefix set (in JSON)')]]).
opt_spec(doc,insert,'terminusdb doc insert DATABASE_SPEC OPTIONS',
         'Insert documents.',
         [[opt(help),
           type(boolean),
           longflags([help]),
           shortflags([h]),
           default(false),
           help('print help for the `doc insert` sub command')],
          [opt(message),
           type(atom),
           longflags([message]),
           shortflags([m]),
           default('cli: document insert'),
           help('message to associate with the commit')],
          [opt(author),
           type(atom),
           longflags([author]),
           shortflags([a]),
           default(admin),
           help('author to place on the commit')],
          [opt(graph_type),
           type(atom),
           longflags([graph_type,'graph-type']),
           shortflags([g]),
           default(instance),
           help('graph type (instance or schema)')],
          [opt(require_migration),
           type(boolean),
           longflags(['require-migration']),
           shortflags([r]),
           default(false),
           help('require an inferred migration (assuming this is a schema change)')],
          [opt(allow_destructive_migration),
           type(boolean),
           longflags(['allow-destructive-migration']),
           shortflags([x]),
           default(false),
           help('allow inferred migration to be destructive (assuming this is a schema change)')],
          [opt(data),
           type(atom),
           longflags([data]),
           shortflags([d]),
           default('_'),
           help('document data')],
          [opt(raw_json),
           type(boolean),
           longflags([raw_json,'raw-json']),
           shortflags([j]),
           default(false),
           help('inserts as raw json')],
          [opt(merge_repeats),
           type(boolean),
           longflags([merge_repeats,'merge-repeats']),
           shortflags([s]),
           default(false),
           help('merge repeated documents into a single document record')],
          [opt(full_replace),
           type(boolean),
           longflags([full_replace,'full-replace']),
           shortflags([f]),
           default(false),
           help('delete all previous documents and substitute these')],
          [opt(compress_ids),
           type(boolean),
           longflags([compress_ids,'compress-ids']),
           shortflags([z]),
           default(false),
           help('return compressed / minimized ids using default prefixes')]]).
opt_spec(doc,delete,'terminusdb doc delete DATABASE_SPEC OPTIONS',
         'Delete documents.',
         [[opt(help),
           type(boolean),
           longflags([help]),
           shortflags([h]),
           default(false),
           help('print help for the `doc delete` sub command')],
          [opt(message),
           type(atom),
           longflags([message]),
           shortflags([m]),
           default('cli: document delete'),
           help('message to associate with the commit')],
          [opt(author),
           type(atom),
           longflags([author]),
           shortflags([a]),
           default(admin),
           help('author to place on the commit')],
          [opt(graph_type),
           type(atom),
           longflags([graph_type,'graph-type']),
           shortflags([g]),
           default(instance),
           help('graph type (instance or schema)')],
          [opt(require_migration),
           type(boolean),
           longflags(['require-migration']),
           shortflags([r]),
           default(false),
           help('require an inferred migration (assuming this is a schema change)')],
          [opt(allow_destructive_migration),
           type(boolean),
           longflags(['allow-destructive-migration']),
           shortflags([x]),
           default(false),
           help('allow inferred migration to be destructive (assuming this is a schema change)')],
          [opt(id),
           type(atom),
           longflags([id]),
           shortflags([i]),
           default('_'),
           help('document id to delete')],
          [opt(type),
           type(atom),
           longflags([type]),
           shortflags([t]),
           default('_'),
           help('document type to delete')],
          [opt(data),
           type(atom),
           longflags([data]),
           shortflags([d]),
           default('_'),
           help('document data')],
          [opt(nuke),
           type(boolean),
           longflags([nuke]),
           shortflags([n]),
           default(false),
           help('nuke all documents')]]).
opt_spec(doc,replace,'terminusdb doc replace DATABASE_SPEC OPTIONS',
         'Replace documents.',
         [[opt(help),
           type(boolean),
           longflags([help]),
           shortflags([h]),
           default(false),
           help('print help for the `doc replace` sub command')],
          [opt(message),
           type(atom),
           longflags([message]),
           shortflags([m]),
           default('cli: document replace'),
           help('message to associate with the commit')],
          [opt(author),
           type(atom),
           longflags([author]),
           shortflags([a]),
           default(admin),
           help('author to place on the commit')],
          [opt(graph_type),
           type(atom),
           longflags([graph_type,'graph-type']),
           shortflags([g]),
           default(instance),
           help('graph type (instance or schema)')],
          [opt(require_migration),
           type(boolean),
           longflags(['require-migration']),
           shortflags([r]),
           default(false),
           help('require an inferred migration (assuming this is a schema change)')],
          [opt(allow_destructive_migration),
           type(boolean),
           longflags(['allow-destructive-migration']),
           shortflags([x]),
           default(false),
           help('allow inferred migration to be destructive (assuming this is a schema change)')],
          [opt(data),
           type(atom),
           longflags([data]),
           shortflags([d]),
           default('_'),
           help('document data')],
          [opt(raw_json),
           type(boolean),
           longflags([raw_json,'raw-json']),
           shortflags([j]),
           default(false),
           help('replace as raw json')],
          [opt(merge_repeats),
           type(boolean),
           longflags([merge_repeats,'merge-repeats']),
           shortflags([s]),
           default(false),
           help('merge repeated documents into a single document record')],
          [opt(create),
           type(boolean),
           longflags([create]),
           shortflags([c]),
           default(false),
           help('create document if it does not exist')],
          [opt(compress_ids),
           type(boolean),
           longflags([compress_ids,'compress-ids']),
           shortflags([z]),
           default(false),
           help('return compressed / minimized ids using default prefixes')]]).
opt_spec(doc,get,'terminusdb doc get DATABASE_SPEC OPTIONS',
         'Query documents.',
         [[opt(help),
           type(boolean),
           longflags([help]),
           shortflags([h]),
           default(false),
           help('print help for the `doc get` sub command')],
          [opt(graph_type),
           type(atom),
           longflags([graph_type, 'graph-type']),
           shortflags([g]),
           default(instance),
           help('graph type (instance or schema)')],
          [opt(skip),
           type(atom),
           longflags([skip]),
           shortflags([s]),
           default('0'),
           help('number of documents to skip')],
          [opt(count),
           type(atom),
           longflags([count]),
           shortflags([c]),
           default(unlimited),
           help('number of documents to return')],
          [opt(minimized),
           type(boolean),
           longflags([minimized]),
           shortflags([m]),
           default(true),
           help('return minimized prefixes')],
          [opt(as_list),
           type(boolean),
           longflags([as_list, 'as-list']),
           shortflags([l]),
           default(false),
           help('return results as a JSON list (as opposed to JSON-lines)')],
          [opt(unfold),
           type(boolean),
           longflags([unfold]),
           shortflags([u]),
           default(true),
           help('include subdocuments, or only subdocument ids')],
          [opt(id),
           type(atom),
           longflags([id]),
           shortflags([i]),
           default('_'),
           help('id of document to retrieve')],
          [opt(ids),
           % todo something something comma separated values
           type(term),
           longflags([ids]),
           default('_'),
           help('list of document ids to retrieve')],
          [opt(type),
           type(atom),
           longflags([type]),
           shortflags([t]),
           default('_'),
           help('type of document to retrieve')],
          [opt(compress_ids),
           type(boolean),
           longflags([compress_ids, 'compress-ids']),
           shortflags([z]),
           default(true),
           help('return compressed / minimized ids using default prefixes')],
          [opt(query),
           type(atom),
           longflags([query]),
           shortflags([q]),
           default('_'),
           help('document query search template')]]).
opt_spec(role,create,'terminusdb role create ROLE_NAME ACTION_1 .. ACTION_N OPTIONS',
         'Create a new role with the listed actions. Actions may be any of:
 "create_database", "delete_database", "class_frame",
 "clone", "fetch", "push",
 "branch", "rebase", "instance_read_access", "instance_write_access",
 "schema_read_access", "schema_write_access", "meta_read_access",
 "meta_write_access", "commit_read_access", "commit_write_access",
 "manage_capabilities",
 "search", "search_snippets", "reindex_write",
 "woql_main_exec", "woql_logic_exec", "woql_logic_read",
 "woql_logic_write", "woql_other_exec", "woql_search",
 "woql_instance_read", "woql_instance_write",
 "woql_schema_read", "woql_schema_write"',
         [[opt(help),
           type(boolean),
           longflags([help]),
           shortflags([h]),
           default(false),
           help('print help for the `role create` sub command')]]).
opt_spec(role,delete,'terminusdb role create ROLE_ID_OR_ROLE_NAME',
         'Delete a role from the system database',
         [[opt(help),
           type(boolean),
           longflags([help]),
           shortflags([h]),
           default(false),
           help('print help for the `role delete` sub command')],
          [opt(id),
           type(boolean),
           longflags([id]),
           shortflags([i]),
           default(false),
           help('Interpret argument as a role Id rather than a name.')]]).
opt_spec(role,update,'terminusdb role update ROLE_ID_OR_ROLE_NAME ACTIONS OPTIONS',
         'Update a role from the system database',
         [[opt(help),
           type(boolean),
           longflags([help]),
           shortflags([h]),
           default(false),
           help('print help for the `role update` sub command')],
          [opt(id),
           type(boolean),
           longflags([id]),
           shortflags([i]),
           default(false),
           help('Interpret argument as a role Id rather than a name.')]]).
opt_spec(role,get,'terminusdb role get <ROLE_ID_OR_ROLE_NAME>',
         'Get a role description from name or id, or all roles if unspecified.',
         [[opt(help),
           type(boolean),
           longflags([help]),
           shortflags([h]),
           default(false),
           help('print help for the `role get` sub command')],
          [opt(id),
           type(boolean),
           longflags([id]),
           shortflags([i]),
           default(false),
           help('Interpret argument as a role id rather than a name.')],
          [opt(json),
           type(boolean),
           longflags([json]),
           shortflags([j]),
           default(false),
           help('Return answer as a JSON document')]]).
opt_spec(organization,create,'terminusdb organization create ORGANIZATION_NAME',
         'Create an organization with a given name.',
         [[opt(help),
           type(boolean),
           longflags([help]),
           shortflags([h]),
           default(false),
           help('print help for the `organization create` sub command')]]).
opt_spec(organization,delete,'terminusdb organization delete ORGANIZATION_NAME_OR_ID',
         'Create an organization with a given name or id.',
         [[opt(help),
           type(boolean),
           longflags([help]),
           shortflags([h]),
           default(false),
           help('print help for the `organization delete` sub command')],
          [opt(id),
           type(boolean),
           longflags([id]),
           shortflags([i]),
           default(false),
           help('Interpret argument as an organization id rather than a name.')]]).
opt_spec(organization,get,'terminusdb organization get <ORGANIZATION_NAME_OR_ID>',
         'Get an organization from its name or id, or list all if unspecified.',
         [[opt(help),
           type(boolean),
           longflags([help]),
           shortflags([h]),
           default(false),
           help('print help for the `organization get` sub command')],
          [opt(id),
           type(boolean),
           longflags([id]),
           shortflags([i]),
           default(false),
           help('Interpret argument as an organization id rather than a name.')],
          [opt(json),
           type(boolean),
           longflags([json]),
           shortflags([j]),
           default(false),
           help('Return answer as a JSON document')]]).
opt_spec(user,create,'terminusdb user create USER',
         'Create a user with a given name USER',
         [[opt(help),
           type(boolean),
           longflags([help]),
           shortflags([h]),
           default(false),
           help('print help for the `user create` sub command')],
          [opt(password),
           type(atom),
           longflags([password]),
           shortflags([p]),
           default('_'),
           help('Specify the password to use for the user')]]).
opt_spec(user,delete,'terminusdb organization delete USER',
         'Delete a user with a given name or ID.',
         [[opt(help),
           type(boolean),
           longflags([help]),
           shortflags([h]),
           default(false),
           help('print help for the `user delete` sub command')],
          [opt(id),
           type(boolean),
           longflags([id]),
           shortflags([i]),
           default(false),
           help('Interpret argument as an organization id rather than a name.')]]).
opt_spec(user,get,'terminusdb user get <USER_NAME_OR_ID>',
         'Get a user from its name or id, or list all if unspecified.',
         [[opt(help),
           type(boolean),
           longflags([help]),
           shortflags([h]),
           default(false),
           help('print help for the `organization get` sub command')],
          [opt(id),
           type(boolean),
           longflags([id]),
           shortflags([i]),
           default(false),
           help('Interpret argument as an organization id rather than a name.')],
          [opt(capability),
           type(boolean),
           longflags([capability]),
           shortflags([c]),
           default(false),
           help('Report on all capabilities of this user.')],
          [opt(json),
           type(boolean),
           longflags([json]),
           shortflags([j]),
           default(false),
           help('Return answer as a JSON document')]]).
opt_spec(user,password,'terminusdb user password USER',
         'Change password for user USER',
         [[opt(help),
           type(boolean),
           longflags([help]),
           shortflags([h]),
           default(false),
           help('print help for the `user create` sub command')],
          [opt(password),
           type(atom),
           longflags([password]),
           shortflags([p]),
           default('_'),
           help('Specify the password to use for the user')]]).
opt_spec(capability,grant,'terminusdb capability grant USER SCOPE ROLE1 <...ROLEN>',
         'Grant ROLE1 ... ROLEN over SCOPE to USER',
         [[opt(help),
           type(boolean),
           longflags([help]),
           shortflags([h]),
           default(false),
           help('print help for the `store init` sub command')],
          [opt(scope_type),
           type(atom),
           longflags([scope_type, 'scope-type']),
           shortflags([s]),
           default(database),
           help('Should the scope be interpreted as a `database` (default) or an `organization`. If `ids` is specified then the parameters are assumed to be ids rather than names.')]]).
opt_spec(capability,revoke,'terminusdb capability revoke USER SCOPE ROLE1 <...ROLEN>',
         'Revoke ROLE1 ... ROLEN over SCOPE from USER',
         [[opt(help),
           type(boolean),
           longflags([help]),
           shortflags([h]),
           default(false),
           help('print help for the `store init` sub command')],
          [opt(scope_type),
           type(atom),
           longflags([scope_type, 'scope-type']),
           shortflags([s]),
           default(database),
           help('Should the scope be interpreted as a `database` (default) or an `organization`. If `ids` is specified then the parameters are assumed to be ids rather than names.')]]).
opt_spec(store,init,'terminusdb store init OPTIONS',
         'Initialize a store for TerminusDB.',
         [[opt(help),
           type(boolean),
           longflags([help]),
           shortflags([h]),
           default(false),
           help('print help for the `store init` sub command')],
          [opt(key),
           type(atom),
           longflags([key]),
           shortflags([k]),
           default(root),
           help('key to use for admin login')],
          [opt(force),
           type(boolean),
           longflags([force]),
           shortflags([f]),
           default(false),
           help('force the creation of a new store even when one already exists')],
          [opt(store),
           type(atom),
           shortflags([s]),
           longflags([store]),
           meta('DIR'),
           help('Storage root directory. Overrides TERMINUSDB_STORE and TERMINUSDB_SERVER_DB_PATH (default ~~/.terminusdb). The db lives at <root>/db, vectorlink at <root>/vectorlink.')]]).
opt_spec(triples,dump,'terminusdb triples dump GRAPH_SPEC',
         'Dump an RDF string.',
         [[opt(help),
           type(boolean),
           longflags([help]),
           shortflags([h]),
           default(false),
           help('print help for the `triples dump` sub command')],
          [opt(format),
           type(atom),
           longflags([format]),
           shortflags([f]),
           default(turtle),
           help('format of RDF (can be one of: [turtle])')]]).
opt_spec(triples,update,'terminusdb triples update GRAPH_SPEC FILE',
         'Update from an RDF file (replaces current content).',
         [[opt(help),
           type(boolean),
           longflags([help]),
           shortflags([h]),
           default(false),
           help('print help for the `triples update` sub command')],
          [opt(message),
           type(atom),
           longflags([message]),
           shortflags([m]),
           default('cli: triples update'),
           help('message to associate with the commit')],
          [opt(author),
           type(atom),
           longflags([author]),
           shortflags([a]),
           default(admin),
           help('author to place on the commit')],
          [opt(format),
           type(atom),
           longflags([format]),
           shortflags([f]),
           default(turtle),
           help('format of RDF (can be one of: [turtle])')]]).
opt_spec(triples,load,'terminusdb triples load GRAPH_SPEC FILE',
         'Load triples from RDF file (Appending new).',
         [[opt(help),
           type(boolean),
           longflags([help]),
           shortflags([h]),
           default(false),
           help('print help for the `triples load` sub command')],
          [opt(message),
           type(atom),
           longflags([message]),
           shortflags([m]),
           default('cli: triples load'),
           help('message to associate with the commit')],
          [opt(author),
           type(atom),
           longflags([author]),
           shortflags([a]),
           default(admin),
           help('author to place on the commit')],
          [opt(format),
           type(atom),
           longflags([format]),
           shortflags([f]),
           default(turtle),
           help('format of RDF (can be one of: [turtle])')]]).
opt_spec(remote,add,'terminusdb remote add DATABASE_SPEC REMOTE_NAME REMOTE_LOCATION OPTIONS',
         'Add a remote.',
         [[opt(help),
           type(boolean),
           longflags([help]),
           shortflags([h]),
           default(false),
           help('print help for the `remote add` sub command')]]).
opt_spec(remote,remove,'terminusdb remote remove DATABASE_SPEC REMOTE_NAME OPTIONS',
         'Remove a remote.',
         [[opt(help),
           type(boolean),
           longflags([help]),
           shortflags([h]),
           default(false),
           help('print help for the `remote remove` sub command')]]).
opt_spec(remote,'set-url','terminusdb remote set-url DATABASE_SPEC REMOTE_NAME REMOTE_LOCATION OPTIONS',
         'Set the URL of a remote.',
         [[opt(help),
           type(boolean),
           longflags([help]),
           shortflags([h]),
           default(false),
           help('print help for the `remote set-url` sub command')]]).
opt_spec(remote,'get-url','terminusdb remote get-url DATABASE_SPEC REMOTE_NAME OPTIONS',
         'Get the URL of a remote.',
         [[opt(help),
           type(boolean),
           longflags([help]),
           shortflags([h]),
           default(false),
           help('print help for the `remote get-url` sub command')],
          [opt(remote),
           type(string),
           shortflags([r]),
           longflags([remote]),
           default("origin"),
           help('the name of the remote to use')]]).
opt_spec(remote,list,'terminusdb remote list DATABASE_SPEC OPTIONS',
         'List remotes.',
         [[opt(help),
           type(boolean),
           longflags([help]),
           shortflags([h]),
           default(false),
           help('print help for the `remote list` sub command')]]).

opt_spec_dont_expand(help).
opt_spec_dont_expand(serve).

opt_spec_expanded(Command, Help, Description, Spec) :-
    opt_spec(Command, Help, Description, Intermediate_Spec),
    (   opt_spec_dont_expand(Command)
    ->  Spec = Intermediate_Spec
    ;   Spec = [[opt(impersonate),
                 type(atom),
                 longflags([impersonate]),
                 default(admin),
                 help('impersonate a particular user')]
                | Intermediate_Spec]).

opt_spec_expanded(Command, Subcommand, Help, Description, Spec) :-
    opt_spec(Command, Subcommand, Help, Description, Intermediate_Spec),
    (   opt_spec_dont_expand(Command)
    ->  Spec = Intermediate_Spec
    ;   Spec = [[opt(impersonate),
                 type(atom),
                 longflags([impersonate]),
                 default(admin),
                 help('impersonate a particular user')]
                | Intermediate_Spec]).

get_user_or_halt(User, Auth) :-
    open_descriptor(system_descriptor{}, System_DB),
    (   get_user_from_name(System_DB, User, Doc, _{})
    ->  Auth = (Doc.'@id')
    ;   format(user_error, "Error: Impersonation user ~s does not exist.~n", [User]),
        status_cli_code('api:forbidden',Status),
        halt(Status)).

opt_authority(Opt, Auth) :-
    option(impersonate(User), Opt),
    (   User = admin
    ->  super_user_authority(Auth)
    ;   get_user_or_halt(User, Auth)).

command(Command) :-
    opt_spec_expanded(Command,_,_,_).
command(Command) :-
    opt_spec_expanded(Command,_,_,_,_).

command_subcommand(Command,Subcommand) :-
    opt_spec_expanded(Command,Subcommand,_,_,_).

assert_system_db_is_accessible :-
    catch_with_backtrace(
        (   open_descriptor(system_descriptor{}, _)
        ->  true
        ;   format(user_error,"Unable to find system database.~nTry one of:~n 1. Initialising the database with the command 'terminusdb store init'~n 2. Setting the variable TERMINUSDB_SERVER_DB_PATH to the correct location of the store~n 3. Launching the executable from a directory which already has a store.~n", []),
            halt(1)),
        Error,
        (   (   api_error_jsonld(toplevel, Error, JSON)
            ->  get_dict('api:message', JSON, Message),
                format(user_error, "Unable to open system database: ~s~n", [Message])
            ;   throw(Error)),
            halt(1))).

run(Argv) :-
    % Check env vars to report errors as soon as possible.
    check_all_env_vars,
    (   Argv = [Cmd|_],
        member(Cmd, ['--version', help, store, test])
    % Skip db check for in-memory mode - the store will be created on the fly
    ;   member(MemFlag, ['--memory', '-m']),
        member(MemFlag, Argv)
    % mcp self-provisions its store (default ~/.terminusdb) on first run
    ;   Argv = [mcp|_]
    ;   assert_system_db_is_accessible),
    run_(Argv).

run_([Command|Rest]) :-
    catch(
        (
            opt_spec_expanded(Command,_,_,Spec),
            opt_parse(Spec,Rest,Opts,Positional)
        ),
        Error,
        (   report_parse_error(Error,[Command]),
            Opts = [help(true)]
        )
    ),
    (   option(help(true), Opts)
    ->  terminusdb_help(Command,Opts)
    ;   run_command(Command,Positional,Opts)).
run_([Command,Subcommand|Rest]) :-
    catch(
        (
            opt_spec_expanded(Command,Subcommand,_,_,Spec),
            opt_parse(Spec,Rest,Opts,Positional)
        ),
        Error,
        (   report_parse_error(Error,[Command,Subcommand]),
            Opts = [help(true)]
        )
    ),
    (   option(help(true), Opts)
    ->  terminusdb_help(Command,Subcommand,Opts)
    ;   run_command(Command,Subcommand,Positional,Opts)).
run_([Command|_Rest]) :-
    setof(Subcommand, command_subcommand(Command,Subcommand), Subcommands),
    format(current_output, "terminusdb ~s [subcommand]~n~twhere subcommand is one of: ~q~n", [Command, Subcommands]),
    format(current_output, "type: terminusdb ~s [subcommand] --help for more details~n", [Command]).
run_(['--version'|_]) :-
    print_banner(version, Shown),
    (   Shown = true
    ->  true
    ;   terminusdb_version(TerminusDB_Version),
        current_prolog_flag(terminusdb_git_hash, Git_Hash),
        terminus_store_version(TerminusDB_Store_Version),
        format(user_output, "TerminusDB v~s (~s)~n", [TerminusDB_Version, Git_Hash]),
        format(user_output, "terminusdb-store v~s~n", [TerminusDB_Store_Version])).
run_(_) :-
    setof(Command, command(Command), Commands),
    format(current_output, "terminusdb [command]~n~twhere command is one of: ~w~n", [Commands]),
    format(current_output, "type: terminusdb [command] --help for more details~n", []).

% TERMINUSDB_INDEXER_BACKEND stays unset when the user hasn't chosen
% — auto_configure_indexer probes for a live endpoint after plugins
% load and selects the embedded backend when one answers.

%% apply_serve_env_defaults(+Argv) is det.
%
%  Parse serve's --port/--store from raw Argv and export them as
%  TERMINUSDB_* environment variables. cli_toplevel calls this before
%  update_system_graphs: db_path/1 is tabled, so the env must be set
%  before the first store open or serve silently uses the default
%  store. Parse errors are ignored here — run_/1 reports them properly.
apply_serve_env_defaults([serve|Rest]) :-
    !,
    opt_spec_expanded(serve, _, _, Spec),
    (   catch(opt_parse(Spec, Rest, Opts, _Positional), _, fail)
    ->  serve_env_options(Opts)
    ;   true).
apply_serve_env_defaults([store,init|Rest]) :-
    !,
    opt_spec_expanded(store, init, _, _, Spec),
    (   catch(opt_parse(Spec, Rest, Opts, _Positional), _, fail)
    ->  serve_env_options(Opts)
    ;   true).
apply_serve_env_defaults(_Argv).

%% serve_env_options(+Opts) is det.
%
%  Export --port/--store as their TERMINUSDB_* environment variables so
%  the server and plugin machinery pick them up through the usual config
%  path. Optparse emits each declared option even when its flag is
%  absent, leaving the value an unbound variable — guard with ground/1
%  exactly like memory(_) is handled in terminus_server/2. Must run
%  before the first db_path/1 resolution (it is tabled): cli_toplevel
%  calls apply_serve_env_defaults/1 ahead of update_system_graphs, and
%  run_command(serve) repeats it for direct invocations.
serve_env_options(Opts) :-
    (   option(port(Port), Opts),
        ground(Port)
    ->  setenv('TERMINUSDB_SERVER_PORT', Port)
    ;   true),
    (   option(store(Store), Opts),
        ground(Store)
    ->  absolute_file_name(Store, AbsStore),
        setenv('TERMINUSDB_STORE', AbsStore)
    ;   true).

% Commands
run_command(help,_Positional,Opts) :-
    terminusdb_help(Opts).
run_command(test,_Positional,Opts) :-
    (   (   option(test([]),Opts)
        ->  run_tests
        ;   option(test(Test), Opts),
            run_tests(Test))
    ->  halt(0)
    ;   halt(1)).
run_command(serve,_Positional,Opts) :-
    (   api_report_errors(
            server,
            (   serve_env_options(Opts),
                load_plugins,
                vectorlink:auto_configure_indexer,
                option(interactive(true), Opts)
            ->  terminus_server([serve|Opts], false),
                prolog
            ;   terminus_server([serve|Opts], true))
        )
    % A silent failure (e.g. a bind error before the FFI raised it as an
    % exception) must not fall through to the catch-all run_command clause
    % that prints help and exits 0 — surface it as an error.
    ->  true
    ;   throw(error(server_failed_to_start, _))).
run_command(mcp,_Positional,Opts) :-
    api_report_errors(
        mcp,
        (   % In-memory store — same init as serve's --memory flag, via
            % TERMINUSDB_MEMORY_PASSWORD.
            (   getenv('TERMINUSDB_MEMORY_PASSWORD', Memory_Password)
            ->  memory_triple_store(Store),
                global_triple_store(Store),
                (   Memory_Password = ''
                ->  Password = root
                ;   Password = Memory_Password),
                initialize_database_with_store(Password, Store),
                set_memory_mode
            ;   % First run on a persistent store: initialize it in place.
                catch(open_descriptor(system_descriptor{}, _), _, fail)
            ->  true
            ;   config:db_path(DB_Path),
                initialize_database(root, false),
                format(user_error, 'Initialized new store at ~w~n', [DB_Path])),
            load_plugins,
            vectorlink:auto_configure_indexer,
            opt_authority(Opts, Auth),
            mcp:run_stdio(Auth))
    ).
run_command(list,Databases,Opts) :-
    opt_authority(Opts, Auth),
    format(user_error, "Warning: This command (`terminusdb list`) is deprecated.~nWarning: Use ('terminusdb db list') instead.~n", []),
    option(branches(Branches), Opts),
    open_descriptor(system_descriptor{}, System_DB),
    (   Databases = []
    ->  list_databases(System_DB, Auth, Database_Objects, _{ branches : Branches })
    ;   list_existing_databases(System_DB, Databases, Database_Objects, _{ branches : Branches })
    ),
    (   option(json(true), Opts)
    ->  json_write_dict(current_output, Database_Objects)
    ;   pretty_print_databases(Database_Objects)
    ).
run_command(optimize,Databases,Opts) :-
    opt_authority(Opts, Auth),
    api_report_errors(
        optimize,
        forall(member(Path, Databases),
               (   api_optimize(system_descriptor{}, Auth, Path),
                   format(current_output, "~N~s optimized~n", [Path])
               ))).
run_command(query,[Path,Query],Opts) :-
    opt_authority(Opts, Auth),
    create_context(system_descriptor{}, System_DB),

    option(author(Author), Opts),
    option(message(Message), Opts),
    option(optimize(Optimize), Opts),
    option(library(Library_Path), Opts),
    (   var(Library_Path)
    ->  Library = none
    ;   Library = some(Library_Path)
    ),

    Commit_Info = commit_info{author : Author, message : Message},

    api_report_errors(
        woql,
        (   Options = _{ commit_info: Commit_Info,
                         files: [],
                         optimize: Optimize,
                         data_version: no_data_version,
                         library: Library,
                         all_witnesses: false },
            woql_query_json(System_DB, Auth, some(Path), atom_query(Query), Context, _New_Data_Version, _, Response, Options),
            (   option(json(true), Opts)
            ->  json_write_dict(current_output, Response, [])
            ;   get_dict(prefixes, Context, Context_Prefixes),
                default_prefixes(Defaults),
                put_dict(Defaults, Context_Prefixes, Final_Prefixes),
                pretty_print_query_response(Response,Final_Prefixes,String),
                format(current_output,'~s',[String])
            )
        )).
run_command(push,[Path],Opts) :-
    opt_authority(Opts, Auth),
    create_context(system_descriptor{}, System_DB),

    option(remote(Remote_Name_Atom), Opts),
    atom_string(Remote_Name_Atom,Remote_Name),

    option(branch(Branch), Opts),
    option(remote_branch(Remote_Branch), Opts),
    (   var(Remote_Branch)
    ->  Branch = Remote_Branch
    ;   true),

    format(current_output, "Pushing to remote '~s'~n", [Remote_Name]),
    api_report_errors(
        push,
        push(System_DB, Auth, Path, Remote_Name, Remote_Branch, Opts,
             {Opts}/[Remote_Url, Payload]>>(
                 create_authorization(Opts,Authorization),
                 authorized_push(Authorization,Remote_Url,Payload)
             ), Result)),
    (   Result = same(Commit_Id)
    ->  format(current_output, "Remote already up to date (head is ~s)~n", [Commit_Id])
    ;   Result = new(Commit_Id)
    ->  format(current_output, "Remote updated (head is ~s)~n", [Commit_Id])
    ;   throw(error(unexpected_result(push, Result), _))
    ).
run_command(clone,[Source|DB_Path_List],Opts) :-
    opt_authority(Opts, Auth),
    create_context(system_descriptor{}, System_DB),

    (   DB_Path_List = [],
        re_matchsub('^.*/([^/]*)$', Source, Match, [])
    % Get the DB name from the URI and organization from switches
    ->  DB = (Match.1),
        option(organization(Organization),Opts)
    ;   DB_Path_List = [DB_Path],
        re_matchsub('([^/]*)/([^/]*)', DB_Path, Match, [])
    % Get the DB and organization name from the argument
    ->  Organization = (Match.1),
        DB = (Match.2)
    % Get the DB from argument and organization from switches
    ;   DB_Path_List = [DB_Path],
        DB = DB_Path,
        option(organization(Organization),Opts)
    ),

    option(label(Label), Opts),
    (   var(Label)
    ->  Label = DB
    ;   true),
    option(comment(Comment), Opts),
    option(public(Public), Opts),
    option(remote(Remote), Opts),

    format(current_output, "Cloning the remote 'origin'~n", []),
    api_report_errors(
        clone,
        clone(System_DB, Auth, Organization, DB, Label, Comment, Public,
              Remote, Source,
              {Opts}/[URL, Repository_Head_Option, Payload_Option]>>(
                  create_authorization(Opts,Authorization),
                  authorized_fetch(Authorization, URL, Repository_Head_Option, Payload_Option)
              ), _Meta_Data)),
    format(current_output, "Database created: ~s/~s~n", [Organization, DB]).
run_command(pull,[Path],Opts) :-
    opt_authority(Opts, Auth),
    create_context(system_descriptor{}, System_DB),
    option(remote(Remote_Name_Atom), Opts),
    atom_string(Remote_Name_Atom,Remote_Name),
    option(remote_branch(Remote_Branch), Opts),

    create_authorization(Opts,Authorization),

    format(current_output, "Pulling from remote '~s'~n", [Remote_Name]),
    api_report_errors(
        pull,
        pull(System_DB, Auth, Path, Remote_Name, Remote_Branch,
             authorized_fetch(Authorization), Result)),
    do_or_die(
        status{ 'api:pull_status': Pull_Status,
                'api:fetch_status': Fetch_Status } :< Result,
        error(unexpected_result(pull, Result), _)),
    (   Fetch_Status = true
    ->  format(current_output, "Remote commits fetched~n", [])
    ;   Fetch_Status = false
    ->  format(current_output, "Remote up to date~n", [])
    ;   format(current_output, "Remote fetch status: ~w~n", [Fetch_Status])
    ),
    (   Pull_Status = "api:pull_unchanged"
    ->  format(current_output, "Local branch up to date~n", [])
    ;   Pull_Status = "api:pull_fast_forwarded"
    ->  format(current_output, "Local branch updated (fast-forward)~n", [])
    ;   Pull_Status = "api:pull_ahead"
    ->  format(current_output, "Local branch up to date (unpushed commits)~n", [])
    ;   format(current_output, "Local branch status: ~w~n", [Pull_Status])
    ).
run_command(fetch,[Path],Opts) :-
    opt_authority(Opts, Auth),
    create_context(system_descriptor{}, System_DB),

    api_report_errors(
        fetch,
        do_or_die(
            (   resolve_absolute_string_descriptor(Path,Descriptor),
                _{ branch_name : _} :< Descriptor
            ),
            error(invalid_absolute_path(Path),_))
    ),

    option(remote(Remote_Name_Atom), Opts),
    atom_string(Remote_Name_Atom, Remote_Name),
    % FIXME NOTE: This is very awkward and brittle.
    atomic_list_concat([Path,'/',Remote_Name,'/_commits'], Remote_Path),

    create_authorization(Opts,Authorization),

    api_report_errors(
        fetch,
        remote_fetch(System_DB, Auth, Remote_Path, authorized_fetch(Authorization),
                     New_Head_Layer_Id, Head_Has_Updated)
    ),
    format(current_output, "~N~s fetch: ~q with updated repository head = ~q~n",
           [Path, New_Head_Layer_Id, Head_Has_Updated]).
run_command(rebase,[Path,From_Path],Opts) :-
    opt_authority(Opts, Auth),
    create_context(system_descriptor{}, System_DB),
    option(author(Author),Opts),
    option(conflict_resolution(Conflict_Resolution), Opts),
    api_report_errors(
        rebase,
        (   Strategy_Map = [],
            rebase_on_branch(System_DB, Auth, Path, From_Path, Author, Strategy_Map, Common_Commit_ID_Option, Forwarded_Commits, Reports,
                             [conflict_resolution(Conflict_Resolution)]))),
    format(current_output, "~nRebased from: ~q to ~q~n", [From_Path, Path]),
    format(current_output, "Forwarded_Commits: ~q~n", [Forwarded_Commits]),
    (   Common_Commit_ID_Option = some(Common_Commit_ID)
    ->  format(current_output, "From common commit: ~q~n", [Common_Commit_ID])
    ;   true),
    format(current_output, "Reports: ", []),
    json_write(current_output,Reports),
    format(current_output, "~n", []).
run_command(squash,[Path],Opts) :-
    opt_authority(Opts, Auth),
    create_context(system_descriptor{}, System_DB),
    option(author(Author),Opts),
    option(message(Message),Opts),
    api_report_errors(
        squash,
        (   (   api_squash(System_DB, Auth, Path, commit_info{ author: Author,
                                                           message: Message},
                           Commit, Old_Commit)
            ->  (   option(json(true), Opts)
                ->  json_write(current_output,_{'@type' : 'api:SquashResponse',
                                                'api:commit' : Commit,
                                                'api:old_commit' : Old_Commit,
                                                'api:status' : "api:success"})
                ;   format(current_output, "~nSquashed: ~q to ~q~n", [Old_Commit, Commit]))
            ;   (   option(json(true), Opts)
                ->  json_write(current_output,_{'@type' : 'api:EmptySquashResponse',
                                                'api:empty_commit' : true,
                                                'api:status' : "api:success"})
                ;   format(current_output, "~nSquash is empty~n", [])
                )
            )
        )
    ).
run_command(rollup,[Path],Opts) :-
    opt_authority(Opts, Auth),
    create_context(system_descriptor{}, System_DB),

    api_report_errors(
        rollup,
        api_rollup(System_DB, Auth, Path, [], _Status_List)),

    format(current_output, "~nRollup performed~n", []).
run_command(bundle,[Path], Opts) :-
    opt_authority(Opts, Auth),
    create_context(system_descriptor{}, System_DB),

    option(output(Filename), Opts),
    (   var(Filename)
    ->  www_form_encode(Path,Base),
        atomic_list_concat([Base,".bundle"],Filename)
    ;   true),

    api_report_errors(
        bundle,
        bundle(System_DB, Auth, Path, Payload, [])),

    (   var(Payload)
    ->  format(current_output, "Bundle unexpectedly failed~n", [])
    ;   format(current_output, "Writing to '~s'~n", [Filename]),
        open(Filename, write, Stream),
        format(Stream, "~s", [Payload]),
        format(current_output, "Bundle successful~n", [])
    ).
run_command(unbundle,[Path, Filename], Opts) :-
    opt_authority(Opts, Auth),
    create_context(system_descriptor{}, System_DB),

    api_report_errors(
        unbundle,
        (   format(current_output, "Reading from file~n", []),
            read_file_to_string(Filename, Payload, []),
            format(current_output, "Unbundling '~s'~n", [Filename]),
            unbundle(System_DB, Auth, Path, Payload),
            format(current_output, "Unbundle successful~n", [])
        )
    ).
run_command(diff, Args, Opts) :-
    opt_authority(Opts, Auth),
    create_context(system_descriptor{}, System_DB),

    option(before(Before_Atom), Opts),
    option(after(After_Atom), Opts),
    option(keep(Keep_Atom), Opts),
    option(docid(DocId), Opts),
    option(before_commit(Before_Commit), Opts),
    option(after_commit(After_Commit), Opts),
    option(copy_value(Copy_Value), Opts),
    option(unfold(Unfold), Opts, true),

    api_report_errors(
        diff,
        (   \+ var(Before_Atom), \+ var(After_Atom)
        ->  atom_json_dict(Before_Atom, Before, [default_tag(json)]),
            atom_json_dict(After_Atom, After, [default_tag(json)]),
            atom_json_dict(Keep_Atom, Keep, [default_tag(json)]),
            Options = [keep(Keep),copy_value(Copy_Value)],
            api_diff(System_DB, Auth, Before, After, Patch, Options)
        ;   \+ var(DocId), \+ var(Before_Commit), \+ var(After_Commit),
            [Path] = Args
        ->  atom_json_dict(Keep_Atom, Keep, [default_tag(json)]),
            Options = [keep(Keep),copy_value(Copy_Value),unfold(Unfold)],
            api_diff_id(System_DB, Auth, Path, Before_Commit,
                        After_Commit, DocId, Patch, Options)
        ;   \+ var(After_Commit), \+ var(Before_Commit),
            [Path] = Args
        ->  atom_json_dict(Keep_Atom, Keep, [default_tag(json)]),
            option(start(Start), Opts),
            option(count(Count_With_Neg), Opts),
            negative_to_infinity(Count_With_Neg,Count),
            Options = [keep(Keep),
                       copy_value(Copy_Value),
                       unfold(Unfold),
                       start(Start),
                       count(Count)],
            api_diff_all_documents(System_DB, Auth, Path,
                                   Before_Commit, After_Commit,
                                   Patch, Options)
        ;   \+ var(DocId), \+ var(After_Atom), \+ var(Before_Commit),
            [Path] = Args
        ->  atom_json_dict(After_Atom, After, [default_tag(json)]),
            atom_json_dict(Keep_Atom, Keep, [default_tag(json)]),
            Options = [keep(Keep),copy_value(Copy_Value),unfold(Unfold)],
            api_diff_id_document(System_DB, Auth, Path,
                                 Before_Commit, After,
                                 DocId, Patch, Options)
        )
    ),
    json_write_dict(user_output, Patch, [width(0)]),
    nl.
run_command(apply,[Path], Opts) :-
    opt_authority(Opts, Auth),
    create_context(system_descriptor{}, System_DB),

    option(before_commit(Before_Commit), Opts),
    option(after_commit(After_Commit), Opts),
    option(author(Author), Opts),
    option(message(Message), Opts),
    option(keep(Keep_Atom), Opts),
    option(type(Type_Atom), Opts),
    option(graph_type(Graph_Type), Opts),
    option(match_final_state(Match_Final_State), Opts),

    api_report_errors(
        apply,
        catch(
            (   atom_json_dict(Keep_Atom, Keep, [default_tag(json)]),
                api_apply_squash_commit(System_DB, Auth, Path, commit_info{
                                                                   author: Author,
                                                                   message: Message},
                                        Before_Commit, After_Commit,
                                        [type(Type_Atom),
                                         graph_type(Graph_Type),
                                         keep(Keep),
                                         match_final_state(Match_Final_State)]),
                format(current_output,"Successfully applied\n",[])
            ),
            error(apply_squash_witnesses(Witnesses)),
            json_write(current_output,Witnesses)
        )
    ).
run_command(log,[Path], Opts) :-
    opt_authority(Opts, Auth),
    create_context(system_descriptor{}, System_DB),
    api_report_errors(
        log,
        (   api_log(System_DB, Auth, Path, Log, Opts),
            (   option(json(true), Opts)
            ->  json_write_dict(current_output, Log, [])
            ;   format_log(current_output,Log,Opts)
            )
        )
    ).
run_command(history,[Path], Opts) :-
    opt_authority(Opts, Auth),
    create_context(system_descriptor{}, System_DB),
    option(id(Id), Opts),
    option(count(Count), Opts),
    (   Count = -1
    ->  New_Count = inf
    ;   New_Count = Count),
    merge_options([count(New_Count)], Opts, New_Opts),
    api_report_errors(
        log,
        (   api_document_history(System_DB, Auth, Path, Id, History, New_Opts),
            (   option(json(true), Opts)
            ->  json_write_dict(current_output, History, [])
            ;   format_log(current_output,History, Opts)
            )
        )
    ).
run_command('enrich-history',[Path], Opts) :-
    opt_authority(Opts, Auth),
    create_context(system_descriptor{}, System_DB),
    memberchk(force(Force), Opts),
    memberchk(diagnose(Diagnose), Opts),
    api_report_errors(
        'enrich-history',
        (   do_or_die(
                enrich_history(System_DB, Auth, Path, Enriched, Skipped,
                               [force(Force), diagnose(Diagnose)]),
                error(enrich_history_not_available_in_this_version, _)),
            Total is Enriched + Skipped,
            format(current_output, "~nEnrichment complete for ~s~n", [Path]),
            format(current_output, "Total: ~d, Enriched: ~d, Skipped: ~d~n",
                   [Total, Enriched, Skipped])
        )
    ).
run_command(reset,[Path,Ref], Opts) :-
    opt_authority(Opts, Auth),
    create_context(system_descriptor{}, System_DB),
    api_report_errors(
        reset,
        (   api_reset(System_DB, Auth, Path, Ref),
            format(current_output, "Succesfully reset ~s to ~s~n", [Path,Ref])
        )
    ).
run_command(migration,[Path], Opts) :-
    opt_authority(Opts, Auth),
    create_context(system_descriptor{}, System_DB),
    option(message(Message), Opts),
    option(author(Author), Opts),
    option(operations(OpString), Opts),
    option(target(Target), Opts),
    option(verbose(Verbose), Opts),
    option(dry_run(Dry_Run), Opts),
    Commit_Info = commit_info{ author: Author, message: Message},
    api_report_errors(
        migration,
        (   ground(OpString)
        ->  atom_json_dict(OpString, Operations, [default_tag(json)]),
            api_migrate_resource(System_DB, Auth, Path, Commit_Info, Operations, Result,
                                 [dry_run(Dry_Run),
                                  verbose(Verbose)
                                 ]),
            json_write_dict(current_output, Result),
            nl
        ;   ground(Target)
        ->  api_migrate_resource_to(System_DB, Auth, Path, Target, Commit_Info, Result,
                                   [dry_run(Dry_Run),
                                    verbose(Verbose)
                                   ]),
            json_write_dict(current_output, Result),
            nl
        ;   throw(error(missing_parameter(operations), _)))
    ).
run_command(concat,[Target], Opts) :-
    opt_authority(Opts, Auth),
    create_context(system_descriptor{}, System_DB),
    api_report_errors(
        concat,
        (   read_string(current_input, _, Source_String),
            re_split('\\s+', Source_String, Splits),
            alternate(Splits,Sources_Candidates),
            reverse(Sources_Candidates, [First|Sources_Tail]),
            (   First = ""
            ->  Sources = Sources_Tail
            ;   Sources = [First|Sources_Tail]
            ),
            api_concat(System_DB, Auth, Sources, Target, Commit_Id, Opts),
            (   option(json(true), Opts)
            ->  json_write(current_output, Commit_Id)
            ;   format(current_output, '~nSuccessfully concatenated layers into commit_id: ~q~n', [Commit_Id])
            )
        )
    ).
run_command(Command,_Args, Opts) :-
    terminusdb_help(Command,Opts).

% Subcommands
run_command(branch,create,[Path],Opts) :-
    opt_authority(Opts, Auth),
    create_context(system_descriptor{}, System_DB),

    option(origin(Origin_Base), Opts),
    (   Origin_Base = false
    ->  Origin_Option = empty(_,_)
    ;   Origin_Option = branch(Origin_Base)),

    api_report_errors(
        branch,
        branch_create(System_DB, Auth, Path, Origin_Option, _Branch_Uri)),
    format(current_output, "~N~s branch created~n", [Path]).
run_command(branch,delete,[Path],Opts) :-
    opt_authority(Opts, Auth),
    create_context(system_descriptor{}, System_DB),
    api_report_errors(
        branch,
        branch_delete(System_DB, Auth, Path)),
    format(current_output, "~N~s branch deleted~n", [Path]).
run_command(db,list,Databases,Opts) :-
    opt_authority(Opts, Auth),
    option(branches(Branches), Opts),
    option(verbose(Verbose), Opts),
    api_report_errors(
        check_db,
        (   create_context(system_descriptor{}, System_DB),
            (   Databases = []
            ->  list_databases(System_DB, Auth, Database_Objects,
                               _{ branches : Branches, verbose: Verbose })
            ;   maplist({System_DB}/[Database, Database-Uri]>>(
                            do_or_die(re_matchsub('([^/]+)/([^/]+)', Database, Sub),
                                      error(invalid_absolute_path(Database),_)),
                            get_dict(1, Sub, Org),
                            get_dict(2, Sub, Db),
                            do_or_die(organization_database_name_uri(System_DB, Org, Db, Uri),
                                      error(invalid_database_name(Database),_))
                        ),
                        Databases,
                        Mapped),
                list_existing_databases(System_DB, Mapped, Database_Objects,
                                        _{ branches : Branches, verbose: Verbose })
            ),
            (   option(json(true), Opts)
            ->  json_write_dict(current_output, Database_Objects)
            ;   pretty_print_databases(Database_Objects)
            )
        )
    ).
run_command(db,create,[DB_Path],Opts) :-
    opt_authority(Opts, Auth),
    create_context(system_descriptor{}, System_DB),

    (   re_matchsub('([^/]*)/([^/]*)', DB_Path, Match, [])
    ->  Organization = (Match.1),
        DB = (Match.2)
    ;   DB = DB_Path,
        option(organization(Organization),Opts)
    ),
    option(label(Label), Opts),
    (   var(Label)
    ->  Label = DB
    ;   true
    ),
    option(comment(Comment), Opts),
    (   var(Comment)
    ->  Comment = Label
    ;   true
    ),
    option(public(Public), Opts),
    option(schema(Schema), Opts),
    option(data_prefix(Data_Prefix), Opts),
    option(schema_prefix(Schema_Prefix), Opts),
    option(prefixes(Prefixes_Atom), Opts),

    atom_json_dict(Prefixes_Atom, Prefixes, [default_tag(json)]),
    put_dict(Prefixes, _{'@base' : Data_Prefix, '@schema' : Schema_Prefix}, Merged),
    api_report_errors(
        create_db,
        create_db(System_DB, Auth, Organization, DB, Label, Comment, Schema, Public, Merged)),
    format(current_output, "Database created: ~s/~s~n", [Organization, DB]).
run_command(db,delete,[DB_Path],Opts) :-
    opt_authority(Opts, Auth),
    create_context(system_descriptor{}, System_DB),

    (   re_matchsub('([^/]*)/([^/]*)', DB_Path, Match, [])
    ->  Organization = (Match.1),
        DB = (Match.2)
    ;   DB = DB_Path,
        option(organization(Organization), Opts)
    ),
    option(force(Force_Delete), Opts),
    api_report_errors(
        delete_db,
        delete_db(System_DB, Auth, Organization, DB, Force_Delete)),
    format(current_output, "Database deleted: ~s/~s~n", [Organization, DB]).
run_command(db,update,[DB_Path],Opts) :-
    opt_authority(Opts, Auth),
    create_context(system_descriptor{}, System_DB),

    (   re_matchsub('([^/]*)/([^/]*)', DB_Path, Match, [])
    ->  Organization = (Match.1),
        DB = (Match.2)
    ;   DB = DB_Path,
        option(organization(Organization), Opts)
    ),
    dict_options(Dict, Opts),
    findall(
        Key-Val,
        (   get_dict(Key,Dict,Pre),
            ground(Pre),
            (   Key = 'prefixes'
            ->  atom_json_dict(Pre,Val, [default_tag(json)])
            ;   Val = Pre)
        ),
        Pairs),
    dict_pairs(Options, _, Pairs),
    Commit_Info = commit_info{
                      author : 'CLI: db update',
                      message : 'DB Update'
                  },
    api_report_errors(
        update_db,
        api_db_update(System_DB, Organization, DB, Auth, Commit_Info, Options)
    ),
    format(current_output, "Database updated: ~s/~s~n", [Organization, DB]).
run_command(doc,insert,[Path], Opts) :-
    opt_authority(Opts, Auth),
    create_context(system_descriptor{}, System_DB),
    option(data(Data), Opts),

    api_report_errors(
        insert_documents,
        (   var(Data)
        ->  with_memory_file(cli:doc_insert_memory_file(System_DB, Auth, Path, Ids, Opts))
        ;   open_string(Data, Stream),
            doc_insert_stream(System_DB, Auth, Path, Ids, Opts, Stream)
        )
    ),
    format(current_output, "Documents inserted:~n", []),
    format_doc_id_list(Ids).
run_command(doc,delete, [Path], Opts) :-
    opt_authority(Opts, Auth),
    create_context(system_descriptor{}, System_DB),
    option(id(Id), Opts),
    option(type(Type), Opts),
    option(nuke(Nuke), Opts),
    option(data(Data), Opts),

    api_report_errors(
        delete_documents,
        (   Nuke = true
        ->  api_nuke_documents(System_DB, Auth, Path, no_data_version, _, _, Opts),
            format("Documents nuked~n", [])
        ;   (   ground(Id)
            ->  api_delete_document(System_DB, Auth, Path, Id, no_data_version, _, _, Opts),
                Ids = [Id]
            ;   ground(Type)
            ->  api_delete_documents_by_type(System_DB, Auth, Path, Type, no_data_version, _, _, Opts),
                format(atom(Msg), 'All documents of type ~q', [Type]),
                Ids = [Msg] % silly
            ;   (   var(Data)
                ->  with_memory_file(doc_delete_memory_file(System_DB, Auth, Path, Ids, Opts))
                ;   open_string(Data, Stream),
                    api_delete_documents(System_DB, Auth, Path, Stream, no_data_version, _, _, Ids, Opts)
                )
            ),
            format(current_output, "Documents deleted:~n", []),
            format_doc_id_list(Ids)
        )
    ).
run_command(doc,replace, [Path], Opts) :-
    opt_authority(Opts, Auth),
    create_context(system_descriptor{}, System_DB),
    option(data(Data), Opts),

    api_report_errors(
        replace_documents,
        (   (   var(Data)
            ->  with_memory_file(doc_replace_memory_file(System_DB, Auth, Path, Ids, Opts))
            ;   open_string(Data, Stream),
                api_replace_documents(System_DB, Auth, Path, Stream, no_data_version, _, _, Ids, Opts)
            ),
            format(current_output, "Documents replaced:~n", []),
            format_doc_id_list(Ids)
        )
    ).
run_command(doc,get, [Path], Opts) :-
    opt_authority(Opts, Auth),
    create_context(system_descriptor{}, System_DB),
    option(graph_type(Graph_Type), Opts),
    option(skip(S), Opts),
    option(count(N), Opts),
    option(minimized(Minimized), Opts),
    option(as_list(As_List), Opts),
    option(unfold(Unfold), Opts),
    option(id(Id), Opts),
    option(ids(Ids_Param), Opts),
    option(type(Type), Opts),
    option(compress_ids(Compress_Ids), Opts),
    option(query(Query_Atom), Opts),

    (   ground(Id)
    ->  Ids = [Id]
    ;   Ids = Ids_Param),

    (   var(Query_Atom)
    ->  Query = Query_Atom
    ;   atom_json_dict(Query_Atom, Query, [default_tag(json)])
    ),

    (   N = unlimited
    ->  Count = unlimited
    ;   atom_number(N,Count)
    ),
    atom_number(S,Skip),

    Config = config{
                 skip: Skip,
                 count: Count,
                 as_list: As_List,
                 compress: Compress_Ids,
                 unfold: Unfold,
                 minimized: Minimized
             },

    api_report_errors(
        get_documents,
        api_read_document_selector(
            System_DB, Auth, Path, Graph_Type,
            Id, Ids, Type, Query, Config,
            no_data_version, _Actual_Data_Version,
            [_L]>>true)
    ).
run_command(role,create,[Name|Actions], Opts) :-
    opt_authority(Opts, Auth),
    create_context(system_descriptor{}, System_DB),
    atom_concat('Role/',Name,Name_Id),
    Role =
    _{  '@id' : Name_Id,
        name : Name,
        action : Actions
    },
    api_report_errors(
        role,
        api_add_role(System_DB,Auth,Role,Id)
    ),
    format(current_output, "Role added: ~s~n", [Id]).
run_command(role,delete,[Role_Id_or_Name], Opts) :-
    opt_authority(Opts, Auth),
    create_context(system_descriptor{}, System_DB),
    (   option(id(false), Opts)
    ->  api_report_errors(
            role,
            api_get_role_from_name(System_DB,Auth,Role_Id_or_Name,Role)
        ),
        get_dict('@id', Role, Role_Id)
    ;   Role_Id = Role_Id_or_Name
    ),
    api_report_errors(
        role,
        api_delete_role(System_DB,Auth,Role_Id)
    ),
    format(current_output, "Role deleted~n", []).
run_command(role,get,NameOrIdList,Opts) :-
    opt_authority(Opts, Auth),
    create_context(system_descriptor{}, System_DB),
    (   option(id(false),Opts),
        [Name] = NameOrIdList
    ->  api_report_errors(
            role,
            api_get_role_from_name(System_DB,Auth,Name,Role)
        ),
        Roles = [Role]
    ;   [Id] = NameOrIdList
    ->  api_report_errors(
            role,
            api_get_role_from_id(System_DB, Auth, Id, Role)
        ),
        Roles = [Role]
    ;   api_report_errors(
            role,
            api_get_roles(System_DB,Auth,Roles)
        )
    ),
    (   option(json(true),Opts)
    ->  json_write_dict(current_output,Roles,[])
    ;   forall(member(Role,Roles),
               (   get_dict(name,Role,Role_Name),
                   get_dict('@id',Role,Role_Id),
                   (   get_dict(action,Role,Role_Actions)
                   ->  format(current_output, "'~s' has id: '~s'~n  and actions: ~q~n~n",
                              [Role_Name,Role_Id,Role_Actions])
                   ;   true
                   )
               ))
    ).
run_command(role,update,[Role_Id_or_Name|Actions], Opts) :-
    opt_authority(Opts, Auth),
    create_context(system_descriptor{}, System_DB),
    api_report_errors(
        role,
        (   option(id(false), Opts)
        ->  api_get_role_from_name(System_DB,Auth,Role_Id_or_Name,Role)
        ;   get_document(System_DB,Role_Id_or_Name,Role)
        )
    ),

    put_dict(action,Role,Actions,New_Role),
    api_report_errors(
        role,
        api_update_role(System_DB,Auth,New_Role)
    ),
    get_dict('@id',Role,Role_Id),
    format(current_output, "Role id: '~s'~n updated with actions: ~q~n", [Role_Id,Actions]).
run_command(organization,create,[Name], Opts) :-

    opt_authority(Opts, Auth),
    create_context(system_descriptor{}, System_DB),

    Organization =
    _{  name : Name
    },
    api_report_errors(
        organization,
        api_add_organization(System_DB,Auth,Organization,Id)
    ),
    format(current_output, "Organization added: ~s~n", [Id]).
run_command(organization,delete,[Name_or_Id], Opts) :-
    opt_authority(Opts, Auth),
    create_context(system_descriptor{}, System_DB),
    (   option(id(true),Opts)
    ->  Organization_Id = Name_or_Id
    ;   api_report_errors(
            organization,
            api_get_organization_from_name(System_DB, Auth, Name_or_Id, Organization)
        ),
        get_dict('@id', Organization, Organization_Id)
    ),

    api_report_errors(
        organization,
        api_delete_organization(System_DB,Auth,Organization_Id)
    ),
    format(current_output, "Organization deleted~n", []).
run_command(organization,get, NameList, Opts) :-
    opt_authority(Opts, Auth),
    create_context(system_descriptor{}, System_DB),
    (   option(id(false),Opts),
        [Name] = NameList
    ->  api_report_errors(
            organization,
            api_get_organization_from_name(System_DB,Auth,Name,Organization)
        ),
        Organizations = [Organization]
    ;   [Id] = NameList
    ->  api_report_errors(
            organization,
            api_get_organization_from_id(System_DB, Auth, Id, Organization)
        ),
        Organizations = [Organization]
    ;   api_report_errors(
            organization,
            api_get_organizations(System_DB,Auth,Organizations)
        )
    ),
    (   option(json(true),Opts)
    ->  json_write_dict(current_output,Organizations,[])
    ;   forall(member(Organization,Organizations),
               (   get_dict(name,Organization,Organization_Name),
                   get_dict('@id',Organization,Organization_Id),
                   format(current_output, "'~s' has id: '~s'~n",
                          [Organization_Name,Organization_Id])
               ))
    ).
run_command(user,create,[Name], Opts) :-
    opt_authority(Opts, Auth),
    create_context(system_descriptor{}, System_DB),

    option(password(Password), Opts),
    (   var(Password)
    ->  prompt(_,'Password: '),
        read_string(user_input, ['\n'], [], _, Password)
    ;   true),

    User =
    _{  name : Name,
        password : Password
     },

    api_report_errors(
        user,
        api_add_user(System_DB,Auth,User,Id)
    ),
    format(current_output, "~nUser '~s' added with id ~s~n", [Name,Id]).
run_command(user,delete,[Name_or_Id], Opts) :-
    opt_authority(Opts, Auth),
    create_context(system_descriptor{}, System_DB),
    (   option(id(true),Opts)
    ->  User_Id = Name_or_Id
    ;   api_report_errors(
            user,
            api_get_user_from_name(System_DB, Auth, Name_or_Id, User,_{capability:false})
        ),
        get_dict('@id', User, User_Id)
    ),

    api_report_errors(
        user,
        api_delete_user(System_DB,Auth,User_Id)
    ),
    format(current_output, "User deleted~n", []).
run_command(user,get, NameList, Opts) :-
    opt_authority(Opts, Auth),
    create_context(system_descriptor{}, System_DB),
    option(capability(Capability), Opts),
    User_Opts = options{capability:Capability},
    (   option(id(false),Opts),
        [Name] = NameList
    ->  api_report_errors(
            user,
            api_get_user_from_name(System_DB,Auth,Name,User_Obj,User_Opts)
        ),
        Users = [User_Obj]
    ;   [Id] = NameList
    ->  api_report_errors(
            user,
            api_get_user_from_id(System_DB, Auth, Id, User_Obj,User_Opts)
        ),
        Users = [User_Obj]
    ;   api_report_errors(
            user,
            api_get_users(System_DB,Auth,Users,User_Opts)
        )
    ),

    (   option(json(true),Opts)
    ->  json_write_dict(current_output,Users,[width(0)]),
        nl
    ;   forall(member(User,Users),
               (   get_dict(name,User,User_Name),
                   get_dict('@id',User,User_Id),
                   format(current_output, "'~s' has id: '~s'~n",
                          [User_Name,User_Id]),
                   (   get_dict(capability, User, Capabilities)
                   ->  forall(
                           (   member(Cap, Capabilities),
                               is_dict(Cap)
                           ),
                           (   get_dict(scope, Cap, Resource),
                               get_dict(name, Resource, Resource_Name),
                               get_dict('@id', Resource, Resource_Id),
                               (   get_dict(role, Cap, Roles)
                               ->  true
                               ;   Roles = []),
                               maplist([Role,Role_Name]>>(get_dict(name,Role,Role_Name)),
                                       Roles, Role_Names),
                               format(current_output, '~` t~4|and has roles: ~q~n', [Role_Names]),
                               format(current_output, "~` t~8|presiding over: '~s' ('~s')~n", [Resource_Name,Resource_Id])
                           )
                       )
                   ;   true
                   )
               ))
    ).
run_command(user,password, [User], Opts) :-
    opt_authority(Opts, Auth),
    create_context(system_descriptor{}, System_DB),

    option(password(Password), Opts),
    (   var(Password)
    ->  prompt(_,'Password: '),
        read_string(user_input, ['\n'], [], _, Password)
    ;   true),
    api_report_errors(
        user,
        api_update_user_password(System_DB, Auth, User, Password)
    ),
    format(current_output, '~nPassword updated for ~s~n', [User]).
run_command(capability,grant,[User,Scope|Roles],Opts) :-
    opt_authority(Opts, Auth),
    create_context(system_descriptor{}, SystemDB),
    option(scope_type(Type),Opts),
    api_report_errors(
        capability,
        (   (   Type = ids
            ->  Grant_Doc = _{ scope: Scope, user: User, roles: Roles}
            ;   grant_document_to_ids(SystemDB, Auth, _{ scope: Scope,
                                                         user: User,
                                                         roles: Roles,
                                                         scope_type: Type }, Grant_Doc)
            ),
            api_grant_capability(SystemDB,Auth, Grant_Doc)
        )
    ),
    format(current_output, "Granted ~q to '~s' over '~s'~n", [Roles,User,Scope]).
run_command(capability,revoke,[User,Scope|Roles],Opts) :-
    opt_authority(Opts, Auth),
    create_context(system_descriptor{}, SystemDB),
    option(scope_type(Type),Opts),
    (   Roles = []
    ->  format(user_error, 'Warning: No Roles specified~n',[])
    ;   true),
    api_report_errors(
        capability,
        (   (   Type = ids
            ->  Grant_Doc = _{ scope: Scope, user: User, roles: Roles}
            ;   grant_document_to_ids(SystemDB, Auth, _{ scope: Scope,
                                                         user: User,
                                                         roles: Roles,
                                                         scope_type: Type }, Grant_Doc)
            ),
            api_revoke_capability(SystemDB, Auth, Grant_Doc)
        )
    ),
    format(current_output, 'Capability successfully revoked~n', []).
run_command(store,init, _, Opts) :-
    serve_env_options(Opts),
    (   option(key(Key), Opts)
    ->  true
    ;   format(current_output, "You must supply an administrator key to initialize the database!~n",[]),
        fail),
    option(force(Force), Opts),
    api_report_errors(
        store_init,
        initialize_database(Key,Force)),
    print_banner,
    (   log_format(json)
    ->  format('{"message": "Successfully initialised database.", "severity": "INFO"}~n', [])
    ;   format('Successfully initialised database.~n')).
run_command(remote,add,[Path,Remote_Name,URL],Opts) :-
    opt_authority(Opts, Auth),
    create_context(system_descriptor{}, System_DB),
    api_report_errors(
        remote,
        add_remote(System_DB, Auth, Path, Remote_Name, URL)),
    format(current_output,'Successfully added remote ~s with url ~s~n',[Remote_Name,URL]).
run_command(remote,remove,[Path,Remote_Name],Opts) :-
    opt_authority(Opts, Auth),
    create_context(system_descriptor{}, System_DB),
    api_report_errors(
        remote,
        remove_remote(System_DB, Auth, Path, Remote_Name)),
    format(current_output,'Successfully removed remote ~s~n',[Remote_Name]).
run_command(remote,'set-url',[Path,Remote_Name,URL],Opts) :-
    opt_authority(Opts, Auth),
    create_context(system_descriptor{}, System_DB),
    api_report_errors(
        remote,
        update_remote(System_DB, Auth, Path, Remote_Name, URL)),
    format(current_output,'Successfully set remote url to ~s~n',[URL]).
run_command(remote,'get-url',[Path|Remote_Name_List],Opts) :-
    opt_authority(Opts, Auth),
    create_context(system_descriptor{}, System_DB),

    (   Remote_Name_List = []
    ->  option(remote(Remote_Name), Opts)
    ;   Remote_Name_List = [Remote_Name]),

    api_report_errors(
        remote,
        show_remote(System_DB, Auth, Path, Remote_Name, URL)),
    format(current_output,'Remote ~s associated with url ~s~n',[Remote_Name,URL]).
run_command(remote,list,[Path],Opts) :-
    opt_authority(Opts, Auth),
    create_context(system_descriptor{}, System_DB),
    api_report_errors(
        remote,
        list_remotes(System_DB, Auth, Path, Remote_Names)),
    format(current_output,'Remotes: ~q~n',[Remote_Names]).
run_command(triples,dump,[Path],Opts) :-
    opt_authority(Opts, Auth),
    create_context(system_descriptor{}, System_DB),
    option(format(Format_Atom), Opts),
    atom_string(Format_Atom,Format),
    api_report_errors(
        triples,
        graph_dump(System_DB, Auth, Path, Format, String)),
    format(current_output,'~s',[String]).
run_command(triples,update,[Path,File],Opts) :-
    opt_authority(Opts, Auth),
    create_context(system_descriptor{}, System_DB),
    option(message(Message), Opts),
    option(author(Author), Opts),
    option(format(Format_Atom), Opts),
    atom_string(Format_Atom,Format),
    open(File,read,Stream),
    read_string(Stream, _, TTL),
    close(Stream),
    api_report_errors(
        triples,
        graph_update(System_DB, Auth, Path, _{ message : Message,
                                               author : Author},
                     Format,TTL)),
    format(current_output,'~nSuccessfully updated triples from ~q~n',[File]).
run_command(triples,load,[Path,File],Opts) :-
    opt_authority(Opts, Auth),
    create_context(system_descriptor{}, System_DB),
    option(message(Message), Opts),
    option(author(Author), Opts),
    option(format(Format_Atom), Opts),
    atom_string(Format_Atom,Format),
    api_report_errors(
        triples,
        (    open(File,read,Stream),
             read_string(Stream, _, TTL),
             close(Stream),
             graph_insert(System_DB, Auth, Path, _{ message : Message,
                                                    author : Author},
                          Format,TTL))),
    format(current_output,'~nSuccessfully inserted triples from ~q~n',[File]).
run_command(Command,Subcommand,_Args,_Opts) :-
    format_help(Command,Subcommand).

doc_replace_memory_file(System_DB, Auth, Path, Ids, Opts, Mem_File) :-
    % Copy stdin to a memory file.
    with_memory_file_stream(Mem_File, write, copy_stream_data(user_input)),
    % Read the memory file to insert documents.
    with_memory_file_stream(Mem_File, read, doc_replace_stream(System_DB, Auth, Path, Ids, Opts)).

doc_replace_stream(System_DB, Auth, Path, Ids, Opts, Stream) :-
    api_replace_documents(System_DB, Auth, Path, Stream, no_data_version, _, _, Ids, Opts).

doc_delete_memory_file(System_DB, Auth, Path, Ids, Opts, Mem_File) :-
    % Copy stdin to a memory file.
    with_memory_file_stream(Mem_File, write, copy_stream_data(user_input)),
    % Read the memory file to insert documents.
    with_memory_file_stream(Mem_File, read, doc_delete_stream(System_DB, Auth, Path, Ids, Opts)).

doc_delete_stream(System_DB, Auth, Path, Ids, Opts, Stream) :-
    api_delete_documents(System_DB, Auth, Path, Stream, no_data_version, _, _, Ids, Opts).

doc_insert_memory_file(System_DB, Auth, Path, Ids, Options, Mem_File) :-
    % Copy stdin to a memory file.
    with_memory_file_stream(Mem_File, write, copy_stream_data(user_input)),
    % Read the memory file to insert documents.
    with_memory_file_stream(Mem_File, read, doc_insert_stream(System_DB, Auth, Path, Ids, Options)).

doc_insert_stream(System_DB, Auth, Path, Ids, Options, Stream) :-
    api_insert_documents(
        System_DB, Auth, Path, Stream,
        no_data_version, _New_Data_Version, _, Ids, Options).

create_authorization(Opts,Authorization) :-
    option(token(Token), Opts),
    (   var(Token)
    ->  option(user(User), Opts),
        option(password(Password), Opts),
        (   var(User),
            var(Password)
        ->  Authorization = anonymous
        ;   (   var(User)
            ->  prompt(_,'Username: '),
                read_string(user_input, ['\n'], [], _, User)
            ;   true),
            (   var(Password)
            ->  prompt(_,'Password: '),
                read_string(user_input, ['\n'], [], _, Password)
            ;   true),
            basic_authorization(User,Password,Authorization)
        )
    ;   token_authorization(Token,Authorization)
    ).

report_parse_error(error(existence_error(procedure, optparse:existence_error/2), _), _) =>
    format(user_error, '~NERROR: Unknown command line option~n', []).
report_parse_error(error(existence_error(commandline_option, Opt), _), Command) =>
    intersperse(' ', Command, Command_List),
    atomic_list_concat(Command_List, Command_Atom),
    format(user_error, '~NERROR: The command line option "~s" does not exist for the command "~s"~n',
           [Opt,Command_Atom]).
report_parse_error(error(domain_error(flag_value, Opt),_), Command) =>
    intersperse(' ', Command, Command_List),
    atomic_list_concat(Command_List, Command_Atom),
    format(user_error, '~NERROR: The command line option "~s" does not exist for the command "~s"~n',
           [Opt,Command_Atom]).
report_parse_error(error(syntax_error('disallowed: <shortflag>=<value>'),_), Command) =>
    intersperse(' ', Command, Command_List),
    atomic_list_concat(Command_List, Command_Atom),
    format(user_error, '~NERROR: The command line does not accept -<shortflag>=<value> syntax in the command "~s"~n',
           [Command_Atom]).
report_parse_error(error(type_error(flag_value,_),_), _) =>
    true.

api_report_errors(API,Goal) :-
    catch_with_backtrace(
        Goal,
        Error,
        (   Error = error(signal(_, _), _)
        ->  throw(Error)
        ;   do_or_die(api_error_cli(API,Error),
                      Error)
        )
    ).

api_error_cli(API, Error) :-
    (   api_error_jsonld(API,Error,JSON)
    ;   Error=error(Inner_Error,_), generic_exception_jsonld(Inner_Error, JSON)),
    json_cli_code(JSON,Status),
    (   get_dict('api:message', JSON, Msg)
    ->  true
    ;   atom_json_term(Msg, JSON, [width(0)])
    ),
    format(user_error,"Error: ~s~n",[Msg]),
    json_write_dict(user_error,JSON, [serialize_unknown(true)]),
    (   get_dict('api:error', JSON, Api_Error),
        get_dict('@type', Api_Error, 'api:InternalServerError')
    ->  report_unexpected_error(Error)
    ;   true),
    halt(Status).

%% report_unexpected_error(+Error) is det.
%
%  Print full diagnostics for an exception no typed API error mapping
%  claimed. The JSON response stays sanitized for scripts; stderr gets
%  the standard print_message rendering (which names the formal error
%  and the failing goal) followed by the captured Prolog stack, so
%  operators can diagnose startup and store-upgrade failures.
report_unexpected_error(Error) :-
    (   Error = error(Formal, context(_, Context_Msg))
    ->  print_message(error, error(Formal, context(_, Context_Msg)))
    ;   print_message(error, Error)),
    (   Error = error(_, context(prolog_stack(Stack), _)),
        nonvar(Stack)
    ->  nl(user_error),
        print_prolog_backtrace(user_error, Stack)
    ;   true).

initialise_signals(Argv) :-
    (   current_prolog_flag(unix, true)
    ->  on_signal(hup, _, shutdown_signal),
        on_signal(term, _, shutdown_signal),
        % Serve and mcp unwind gracefully: the thrown signal propagates
        % through the server loop, which shuts down cleanly. One-shot
        % commands instead halt directly in the handler — halt cannot be
        % intercepted by any catch, so Ctrl+C exits 130 no matter which
        % catch or retry site the signal lands in. Exception propagation
        % cannot provide this: catches in the call stack — the option-parser
        % error handler, transaction retry — swallow signals or repackage
        % them as generic errors.
        (   Argv = [Cmd|_],
            memberchk(Cmd, [serve, mcp])
        ->  on_signal(int, _, throw)
        ;   on_signal(int, _, interrupt_exit)
        )
    ;   true).

interrupt_exit(_) :-
    halt(130).

shutdown_signal(_Signal) :-
    thread_send_message(main, stop).

initialise_log_settings :-
    get_time(Time),
    asserta(http_log:log_stream(user_error, Time)).

:- multifile prolog:message//1.

prolog:message(error(cannot_start_server(Port, Msg), _)) -->
    [
    'Server cannot start: ~w'-[Msg],
    nl,
    'Port ~w is unavailable — stop the conflicting process or use --port.'-[Port],
    nl
    ].
prolog:message(server_missing_config(BasePath)) -->
    [
    'CRITICAL ERROR: Server can\'t be started because the configuration is missing',
    nl,
    nl,
    'Run: `terminusdb store init` first'-[BasePath],
    nl
    ].

%% Generate help
terminusdb_help(Opts) :-
    forall(
        opt_spec_expanded(Command,_,_,_),
        terminusdb_help(Command,Opts)
    ),
    forall(
        command_subcommand(Command,Subcommand),
        terminusdb_help(Command,Subcommand,Opts)
    ).

terminusdb_help(Command,Opts) :-
    (   option(markdown(true),Opts)
    ->  format_help_markdown(Command)
    ;   format_help(Command)
    ).

terminusdb_help(Command,Subcommand,Opts) :-
    (   option(markdown(true),Opts)
    ->  format_help_markdown(Command,Subcommand)
    ;   format_help(Command,Subcommand)
    ).

format_help(Command) :-
    opt_spec_expanded(Command,Command_String,Help_String,Spec),
    opt_help(Spec,Help),
    format(current_output,"~n~s~n~n",[Command_String]),
    format(current_output,"~s~n~n",[Help_String]),
    format(current_output,Help,[]).

format_help(Command,Subcommand) :-
    opt_spec_expanded(Command,Subcommand,Command_String,Help_String,Spec),
    opt_help(Spec,Help),
    format(current_output,"~n~s~n~n",[Command_String]),
    format(current_output,"~s~n~n",[Help_String]),
    format(current_output,Help,[]).

format_help_markdown(Command) :-
    format(current_output,'### ~s~n~n',[Command]),
    opt_spec_expanded(Command,Command_String,Help_String,OptSpec),
    embellish_flags(OptSpec,OptSpec0),
    format(current_output,'`~s`~n~n',[Command_String]),
    format(current_output,'~s~n~n',[Help_String]),
    forall(
        member(Option,OptSpec0),
        format_help_markdown_opt(Option)
    ).

format_help_markdown(Command,Subcommand) :-
    format(current_output,'### ~s ~s~n~n',[Command,Subcommand]),
    opt_spec_expanded(Command,Subcommand,Command_String,Help_String,OptSpec),
    embellish_flags(OptSpec,OptSpec0),
    format(current_output,'`~s`~n~n',[Command_String]),
    format(current_output,'~s~n~n',[Help_String]),
    forall(
        member(Option,OptSpec0),
        format_help_markdown_opt(Option)
    ).

opt_short_embellish_flag(Spec0, Spec1) :-
    (   optparse:embellish_flag(short, Spec0, Spec1)
    ->  true
    ;   Spec1 = Spec0).

embellish_flags(OptsSpec0,OptsSpec2) :-
    maplist(opt_short_embellish_flag, OptsSpec0, OptsSpec1),
    maplist(optparse:embellish_flag(long), OptsSpec1, OptsSpec2).

format_help_markdown_opt(Opt) :-
    ignore((memberchk(shortflags(SFlags0),Opt),
            atomic_list_concat(['`',SFlags0,'`'],SFlags))),
    memberchk(longflags(LFlags0),Opt),
    format(user_error, '~q~n', [SFlags]),

    maplist([LFlag_In,LFlag_Out]>>
            atomic_list_concat(['`',LFlag_In,'`'],LFlag_Out),
            LFlags0,LFlags1
           ),
    intersperse(', ',LFlags1,LFlags2),
    atomic_list_concat(LFlags2, LFlags),

    memberchk(help(Help), Opt),

    format(current_output, '  * ', []),
    (   var(SFlags)
    ->  true
    ;   format(current_output, '~s, ', [SFlags])),
    format(current_output, '~s=[value]:~n', [LFlags]),
    format(current_output, '  ~s~n~n', [Help]).

format_doc_id_list(Ids) :-
    is_list(Ids),
    length(Ids, Id_Count),
    (   Id_Count > 0
    ->  Column_Width is floor(log10(Id_Count)) + 2,
        forall(
            nth1(Count, Ids, Id),
            format(current_output, "~|~t~d~*+: ~w~n", [Count, Column_Width, Id])
        )
    ;   true
    ).

:- begin_tests(cli_error_reporting).

:- use_module(library(memfile)).

deliberately_failing_goal :-
    throw(error(instantiation_error, _)).

captured_user_error_text(Goal, Text) :-
    stream_property(OldErr, alias(user_error)),
    new_memory_file(MemFile),
    open_memory_file(MemFile, write, ErrStream),
    setup_call_cleanup(
        set_stream(ErrStream, alias(user_error)),
        Goal,
        (   close(ErrStream),
            set_stream(OldErr, alias(user_error)))),
    open_memory_file(MemFile, read, ReadStream),
    read_string(ReadStream, _, Text),
    close(ReadStream),
    free_memory_file(MemFile).

test(report_unexpected_error_shows_message_and_stack, []) :-
    catch_with_backtrace(
        deliberately_failing_goal,
        Error,
        captured_user_error_text(
            report_unexpected_error(Error),
            Text)),
    % The real exception must reach stderr, not only the sanitized JSON.
    assertion(sub_string(Text, _, _, _, "instantiated")),
    % And a Prolog stack that names the failing predicate.
    assertion(sub_string(Text, _, _, _, "deliberately_failing_goal")).

test(report_unexpected_error_without_stack, []) :-
    captured_user_error_text(
        report_unexpected_error(error(instantiation_error, _)),
        Text),
    assertion(sub_string(Text, _, _, _, "instantiated")).

:- end_tests(cli_error_reporting).

:- begin_tests(serve_options).

unset_serve_env :-
    unsetenv('TERMINUSDB_SERVER_PORT'),
    unsetenv('TERMINUSDB_STORE'),
    unsetenv('TERMINUSDB_SERVER_DB_PATH').

% Options left unbound by optparse (flag absent, no default) must not
% be pushed into the environment — a var would crash setenv/2 and
% absolute_file_name/2 with instantiation_error.
test(serve_env_options_skips_unbound_opts,
     [setup(unset_serve_env), cleanup(unset_serve_env)]) :-
    serve_env_options([help(false), interactive(false),
                       memory(_), port(_), store(_)]),
    \+ getenv('TERMINUSDB_SERVER_PORT', _),
    \+ getenv('TERMINUSDB_STORE', _).

% --store exports TERMINUSDB_STORE (the storage root: <root>/db,
% <root>/vectorlink) — TERMINUSDB_STORE is the official variable;
% TERMINUSDB_SERVER_DB_PATH stays valid as legacy input only.
test(serve_env_options_sets_bound_opts,
     [setup(unset_serve_env), cleanup(unset_serve_env)]) :-
    serve_env_options([port(6464), store('/tmp/x')]),
    getenv('TERMINUSDB_SERVER_PORT', '6464'),
    getenv('TERMINUSDB_STORE', '/tmp/x').

% db_path/1 is tabled: --port/--store must be exported before the first
% store open in cli_toplevel, or serve silently uses the default store.
test(apply_serve_env_defaults_sets_store_env,
     [setup(unset_serve_env), cleanup(unset_serve_env)]) :-
    apply_serve_env_defaults([serve, '--port', '6477', '--store', '/tmp/x']),
    getenv('TERMINUSDB_SERVER_PORT', '6477'),
    getenv('TERMINUSDB_STORE', '/tmp/x').

test(apply_serve_env_defaults_ignores_other_commands,
     [setup(unset_serve_env), cleanup(unset_serve_env)]) :-
    apply_serve_env_defaults([db, list]),
    \+ getenv('TERMINUSDB_SERVER_PORT', _),
    \+ getenv('TERMINUSDB_STORE', _).

test(apply_serve_env_defaults_no_flags,
     [setup(unset_serve_env), cleanup(unset_serve_env)]) :-
    apply_serve_env_defaults([serve]),
    \+ getenv('TERMINUSDB_SERVER_PORT', _),
    \+ getenv('TERMINUSDB_STORE', _).

test(apply_serve_env_defaults_store_flag_beats_legacy_env,
     [setup(unset_serve_env), cleanup(unset_serve_env)]) :-
    setenv('TERMINUSDB_SERVER_DB_PATH', '/tmp/keep'),
    apply_serve_env_defaults([serve, '--store', '/tmp/x']),
    getenv('TERMINUSDB_STORE', '/tmp/x').

:- end_tests(serve_options).
