#!/usr/bin/env swipl

/*
 *
 */

:- [load_paths].
:- reexport(core(util/syntax)).
:- use_foreign_library(foreign(librust)).
:- use_module(config(terminus_config)).

% Keep embedded test-server startup notices out of unit-test output.
user:message_hook(httpd_started_server(_, _), informational, _).

:- if(is_enterprise).
:- use_module(enterprise(init_enterprise)).
:- endif.

:- use_module(library(main)).
:- use_module(library(settings)).
:- use_module(library(filesex)).
:- initialization(main).

initialise_signals :-
    (   current_prolog_flag(unix, true)
    ->  on_signal(hup, _, shutdown_signal),
        on_signal(term, _, shutdown_signal),
        on_signal(int, _, shutdown_signal)
    ;   true).

:- initialise_signals.


initialise_log_settings :-
    get_time(Time),
    asserta(http_log:log_stream(user_error, Time)).

:-multifile prolog:message//1.

prolog:message(server_missing_config(BasePath)) -->
    [
    'CRITICAL ERROR: Server can\'t be started because the configuration is missing',
    nl,
    nl,
    'Run: ~s/utils/db_init first'-[BasePath],
    nl
    ].


:- use_module(server(routes)).
:- use_module(server(main)).

% Plugins
%:- use_module(plugins(registry)).

:- use_module(core(query/json_woql),[initialise_woql_contexts/0]).
:- use_module(core(api), [initialize_flags/0, bootstrap_files/0]).
:- use_module(core(plugins)).

:- use_module(config(terminus_config)).

:- use_module(library(plunit)).
:- use_module(core(util/plunit_json_reporter)).

:- set_test_options([run(manual),concurrent(true)]).

:- use_module(cli(main)).
:- use_module(library(debug)).

% Load all plugins from the repo plugins/ directory so that plugin tests and
% hooks are available in the test runner without having to list every plugin
% module explicitly. terminus_home is src/, so the repo root is the parent of
% terminus_home. The repo root is used as the addon path and plugin path
% unless the caller already set those variables.
:- (   user:file_search_path(terminus_home, Terminus_Home),
       file_directory_name(Terminus_Home, Repo_Root)
   ->  (   getenv('TERMINUSDB_ADDON_PATH', _)
       ->  true
       ;   setenv('TERMINUSDB_ADDON_PATH', Repo_Root)
       ),
       (   getenv('TERMINUSDB_PLUGINS_PATH', _)
       ->  true
       ;   directory_file_path(Repo_Root, plugins, Plugins_Dir),
           setenv('TERMINUSDB_PLUGINS_PATH', Plugins_Dir)
       ),
       (   getenv('TERMINUSDB_BUILTIN_PLUGINS_PATH', _)
       ->  true
       ;   directory_file_path(Repo_Root, builtin_plugins, Builtin_Plugins_Dir),
           setenv('TERMINUSDB_BUILTIN_PLUGINS_PATH', Builtin_Plugins_Dir)
       ),
       load_plugins
   ;   format(user_error, "Warning: could not locate plugins directory for test runner~n", [])
   ).

shutdown_signal(_Signal) :-
    thread_send_message(main, stop).

main(_Argv) :-
    initialize_flags,
    initialise_log_settings,
    bootstrap_config_files,
    bootstrap_files,
    debug(terminus(main), 'initialise_woql_contexts completed', []),
    debug(terminus(main), 'initialise_log_settings completed', []),

    load_plugins.
