#!/usr/bin/env swipl

/*
 *
 */

:- [load_paths].
:- reexport(core(util/syntax)).
:- use_foreign_library(foreign(librust)).

:- use_module(config(terminus_config)).
:- if(is_enterprise).
:- use_module(enterprise(init_enterprise)).
:- endif.

:- use_module(core(util)).
:- use_module(library(plunit)).
:- use_module(core(util/plunit_json_reporter)).

:- set_test_options([run(manual), load(always), concurrent(true)]).

:- use_module(server(routes)).
:- use_module(core(plugin_api)).
:- use_module(core(plugin_raw_api)).
:- use_module(server(main)).
:- use_module(cli(main)).
:- use_module(core(query)).
:- use_module(core(api)).
:- use_module(config(terminus_config)).

:- use_module(library(qsave)).

% Load shared message hooks for error handling
:- [bootstrap_hooks].

% Embed the built-in plugins in the saved state so deployments without
% the files on disk (the single-file binary) load the same plugins as a
% checkout. Resource clauses themselves are not saved; qsave_program
% enumerates them while building the state. The plugin file list is
% asserted as facts, which are saved, because resource archives do not
% support directory listing.
user:resource(plugins, 'builtin_plugins').

% The plugins are consulted at runtime rather than compiled into the
% state, so their library dependencies are invisible to qsave's
% dependency analysis. Preload the libraries the built-in plugins import
% — mostly the SWI HTTP stack, which has no consumer outside the
% plugins since Rust serves HTTP — or a bare binary without the SWI installation on disk
% fails to load them. When a plugin gains a library dependency, add it
% here; the single-binary smoke test fails loudly when one is missing.
:- use_module(library(http/http_server)).
:- use_module(library(http/http_client)).
:- use_module(library(http/http_open)).
:- use_module(library(http/http_header)).
:- use_module(library(http/http_stream)).
:- use_module(library(http/http_dispatch)).
:- use_module(library(http/http_parameters)).
:- use_module(library(http/http_json)).
:- use_module(library(http/json)).
:- use_module(library(http/http_authenticate)).
:- use_module(library(http/thread_httpd)).
:- use_module(library(url)).
:- use_module(library(utf8)).
:- use_module(library(base64)).
:- use_module(library(date)).
:- use_module(library(debug)).
:- use_module(library(process)).
:- use_module(library(random)).
:- use_module(library(readutil)).
:- use_module(library(pcre)).
:- use_module(library(lists), [member/2]).
:- use_module(library(ordsets)).
:- use_module(library(pairs)).
:- use_module(library(aggregate)).
:- use_module(library(uri)).

main :-
    initialize_flags,
    bootstrap_files,
    bootstrap_config_files,
    directory_files(builtin_plugins, Plugin_Files),
    forall((member(Plugin_File, Plugin_Files),
            file_name_extension(_, pl, Plugin_File)),
           assertz(user:embedded_plugin_file(Plugin_File))),
    % no_save: librust loads from a known on-disk path instead of being
    % extracted from the state on every launch (~2s saved per invocation on
    % Linux, plus AMFI kills on macOS for the unsigned extracted copy).
    % file_search_path(foreign) carries a candidate for every install
    % location this Makefile produces (see load_paths:add_rust_path/0).
    % Single-file release builds set TERMINUSDB_EMBED_FOREIGN=true so the
    % shared objects travel inside the binary; qsave extracts them to a
    % temporary file when they load. Docker and snap ship the libraries
    % on disk and keep the faster no_save startup.
    (   getenv('TERMINUSDB_EMBED_FOREIGN', 'true')
    ->  Foreign = save
    ;   Foreign = no_save
    ),
    qsave_program(terminusdb, [
                      foreign(Foreign),
                      undefined(error),
                      toplevel(cli_toplevel),
                      autoload(true),  % Include all autoloaded modules for snap compatibility
                      stand_alone(true)
                  ]).
