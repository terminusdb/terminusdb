:- module(graph_load, [graph_update/6,graph_insert/6]).
:- use_module(core(util)).
:- use_module(core(query)).
:- use_module(core(transaction)).
:- use_module(core(account)).
:- use_module(core(triple/turtle_utils)).
:- use_module(graph_dump, [known_graph_type/1]).

:- use_module(library(lists), [member/2]).

graph_write_context(System_DB, Auth, Path, Commit_Info, Context) :-
    do_or_die(
        resolve_absolute_string_descriptor_and_graph(Path, Descriptor, Graph),
        error(invalid_graph_descriptor(Path), _)),

    (   catch(open_descriptor(Descriptor, Transaction),
              error(commit_does_not_exist(_), _),
              fail)
    ->  true
    ;   check_descriptor_auth(System_DB, Descriptor, '@schema':'Action/instance_write_access', Auth),
        throw(error(unknown_graph(Path), _))),

    askable_settings_context(
        Transaction,
        _{  commit_info : Commit_Info,
            system: System_DB,
            authorization : Auth,
            write_graph : Graph
        }, Context),

    (   known_graph_type(Graph)
    ->  assert_write_access(Context)
    ;   check_descriptor_auth(System_DB, Descriptor, '@schema':'Action/instance_write_access', Auth),
        throw(error(unknown_graph_type(Path, Graph.type), _))),

    % The commit asks for these too, but there is no commit when nothing changes.
    forall(member(Name, [author, message]),
           do_or_die(get_dict(Name, Commit_Info, _),
                     error(missing_parameter(Name), _))).

graph_update(System_DB, Auth, Path, Commit_Info, Format, String) :-
    graph_write_context(System_DB, Auth, Path, Commit_Info, Context),

    % We can extend formats here..
    (   Format = "turtle"
    ->  update_turtle_graph(Context,String)
    ;   throw(error(unknown_format(Format), _))).


graph_insert(System_DB, Auth, Path, Commit_Info, Format, String) :-
    graph_write_context(System_DB, Auth, Path, Commit_Info, Context),

    % We can extend formats here..
    (   Format = "turtle"
    ->  insert_turtle_graph(Context,String)
    ;   throw(error(unknown_format(Format), _))).
