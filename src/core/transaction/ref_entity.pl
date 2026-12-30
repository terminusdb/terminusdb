:- module(ref_entity, [
              has_branch/2,
              branch_name_uri/3,
              branch_head_commit/3,
              has_commit/2,
              commit_type/3,
              commit_id_uri/3,
              commit_id_to_metadata/5,
              commit_uri_to_metadata/5,
              commit_uri_to_user/3,
              maybe_inject_auth_user/3,
              commit_id_to_parent_uri/3,
              commit_uri_to_parent_uri/3,
              descriptor_commit_id_uri/4,
              layer_uri_for_commit/4,
              insert_branch_object/3,
              insert_branch_object/4,
              descriptor_spec_string/2,
              delete_branch_object/2,
              insert_base_commit_object/5,
              insert_base_commit_object/6,
              insert_base_commit_object/7,
              insert_child_commit_object/6,
              insert_child_commit_object/7,
              insert_child_commit_object/8,
              insert_commit_object_on_branch/6,
              insert_commit_object_on_branch/7,
              insert_commit_object_on_branch/8,
              insert_initial_commit_object_on_branch/6,
              insert_initial_commit_object_on_branch/7,
              unlink_commit_object_from_branch/2,
              link_commit_object_to_branch/3,
              reset_branch_head/3,
              copy_commits/3,
              apply_commit_on_branch/7,
              apply_commit_on_branch/8,
              apply_commit_on_commit/7,
              apply_commit_on_commit/8,
              commit_uri_is_valid/2,
              commit_uri_is_initial/2,
              commit_is_valid/2,
              commit_is_initial/2,
              invalidate_commit/2,
              most_recent_common_ancestor/7,
              commit_uri_to_history_commit_ids/3,
              commit_uri_to_history_commit_uris/3,
              commit_uri_to_history_commit_uris/4,
              commit_uris_on_branch/4,
              schema_change_for_commit/3,
              apply_layer_change/6
          ]).
:- use_module(library(terminus_store)).
:- use_module(library(lists)).
:- use_module(library(assoc)).
:- use_module(library(yall)).
:- use_module(library(apply)).
:- use_module(library(plunit)).
:- use_module(library(option)).
:- use_module(library(json), [atom_json_dict/3]).

:- use_module(core(util)).
:- use_module(core(query)).
:- use_module(core(triple)).
:- use_module(core(document)).

:- use_module(layer_entity).
:- use_module(descriptor).
:- use_module(validate).

%% json_atoms_to_strings(+In, -Out)
%
%  Recursively convert atom values in JSON dicts/lists to Prolog strings.
%  json_read_dict returns JSON string values as atoms, but json_type_rdf_type/2
%  (used by sys:JSON serialisation) expects Prolog strings.  The atoms true,
%  false and null are preserved as-is since they represent JSON primitives.
json_atoms_to_strings(Dict, StringDict) :-
    is_dict(Dict),
    !,
    dict_pairs(Dict, Tag, Pairs),
    maplist([K-V, K-SV]>>(json_atoms_to_strings(V, SV)), Pairs, SPairs),
    dict_pairs(StringDict, Tag, SPairs).
json_atoms_to_strings(List, StringList) :-
    is_list(List),
    !,
    maplist(json_atoms_to_strings, List, StringList).
json_atoms_to_strings(Atom, String) :-
    atom(Atom),
    \+ memberchk(Atom, [true, false, null]),
    !,
    atom_string(Atom, String).
json_atoms_to_strings(X, X).

has_branch(Askable, Branch_Name) :-
    ground(Branch_Name),
    !,
    once(ask(Askable,
             (
                 t(Branch_Uri, name, Branch_Name^^xsd:string),
                 t(Branch_Uri, rdf:type, '@schema':'Branch')
             ))).
has_branch(Askable, Branch_Name) :-
    ask(Askable,
        (
            t(Branch_Uri, rdf:type, '@schema':'Branch'),
            t(Branch_Uri, name, Branch_Name^^xsd:string))).

branch_name_uri(Askable, Branch_Name, Branch_Uri) :-
    once(ask(Askable,
             (   t(Branch_Uri, rdf:type, '@schema':'Branch'),
                 t(Branch_Uri, name, Branch_Name^^xsd:string)))).

branch_head_commit(Askable, Branch_Name, Commit_Uri) :-
    branch_name_uri(Askable, Branch_Name, Branch_Uri),
    once(ask(Askable,
             t(Branch_Uri, head, Commit_Uri))).

has_commit(Askable, Commit_Id) :-
    ground(Commit_Id),
    !,
    commit_id_uri(Askable, Commit_Id, _).
has_commit(Askable, Commit_Id) :-
    ask(Askable,
        t(_, identifier, Commit_Id^^xsd:string)).

commit_type(Askable, Commit_Uri, Commit_Type) :-
    once(ask(Askable, t(Commit_Uri, rdf:type, Commit_Type))).

descriptor_commit_id_uri(Askable, Descriptor, Commit_Id, Commit_Uri) :-
    commit_descriptor{ commit_id : Commit_Id} :< Descriptor,
    !,
    commit_id_uri(Askable, Commit_Id, Commit_Uri).
descriptor_commit_id_uri(Askable, Descriptor, Commit_Id, Commit_Uri) :-
    branch_head_commit(Askable, Descriptor.branch_name, Commit_Uri),
    commit_id_uri(Askable, Commit_Id, Commit_Uri).

commit_id_uri(Askable, Commit_Id, Commit_Uri) :-
    once(ask(Askable,
             t(Commit_Uri, identifier, Commit_Id^^xsd:string))).

%  Callers carry commit ids as atoms while the store holds strings.
commit_id_string(Commit_Id, String) :-
    (   atom(Commit_Id)
    ->  atom_string(Commit_Id, String)
    ;   String = Commit_Id).

commit_uri_to_metadata(Askable, Commit_Uri, Author, Message, Timestamp) :-
    once(ask(Askable,
             (   t(Commit_Uri, author, Author^^xsd:string),
                 t(Commit_Uri, message, Message^^xsd:string),
                 t(Commit_Uri, timestamp, Timestamp^^xsd:decimal)))).

commit_id_to_metadata(Askable, Commit_Id, Author, Message, Timestamp) :-
    commit_id_uri(Askable, Commit_Id, Commit_Uri),
    commit_uri_to_metadata(Askable, Commit_Uri, Author, Message, Timestamp).

commit_uri_to_user(Askable, Commit_Uri, User) :-
    ask(Askable,
        t(Commit_Uri, user, User^^xsd:anyURI)),
    !.

maybe_inject_auth_user(Auth, Commit_Info0, Commit_Info) :-
    % Merge provenance is engine-stamped by merge operations; a request
    % dict may not carry it.
    (   del_dict(merge_source, Commit_Info0, _, Commit_Info1)
    ->  true
    ;   Commit_Info1 = Commit_Info0),
    (   nonvar(Auth)
    ->  atom_string(Auth, User_String),
        put_dict(user, Commit_Info1, User_String, Commit_Info)
    ;   Commit_Info = Commit_Info1
    ).

commit_uri_to_timestamp(Askable, Commit_Uri, Timestamp) :-
    once(ask(Askable,
             t(Commit_Uri, timestamp, Timestamp^^xsd:decimal))).

commit_uri_to_parent_uri(Askable, Commit_Uri, Parent_Commit_Uri) :-
    once(ask(Askable,
             t(Commit_Uri, parent, Parent_Commit_Uri))).

commit_id_to_parent_uri(Askable, Commit_Id, Parent_Commit_Uri) :-
    commit_id_uri(Askable, Commit_Id, Commit_Uri),
    commit_uri_to_parent_uri(Askable, Commit_Uri, Parent_Commit_Uri).

layer_uri_for_commit(Askable, Commit_Uri, Type, Layer_Uri) :-
    member(Type, [instance, schema]),
    ask(Askable,
        t(Commit_Uri, Type, Layer_Uri)).

insert_branch_object(Context, Branch_Name, Branch_Uri) :-
    insert_branch_object(Context, Branch_Name, none, Branch_Uri).

insert_branch_object(Context, Branch_Name, Created_From, Branch_Uri) :-
    Branch_Document = _{ '@type' : 'Branch',
                         'name' : Branch_Name },
    (   Created_From = none
    ->  insert_document(Context, Branch_Document, Branch_Uri)
    ;   insert_document(Context,
                        Branch_Document.put(created_from, Created_From),
                        Branch_Uri)).

/**
 * descriptor_spec_string(+Descriptor, -Spec) is det.
 *
 * The absolute path spec naming a branch or commit descriptor — the
 * form a client would use to address it (org/db/repo/branch/name or
 * org/db/repo/commit/id). Recorded as branch creation provenance.
 */
descriptor_spec_string(Descriptor, Spec) :-
    Repository_Descriptor = (Descriptor.repository_descriptor),
    Database_Descriptor = (Repository_Descriptor.database_descriptor),
    atomic_list_concat([Database_Descriptor.organization_name,
                        Database_Descriptor.database_name,
                        Repository_Descriptor.repository_name],
                       '/', Prefix),
    (   branch_descriptor{branch_name: Name} :< Descriptor
    ->  atomic_list_concat([Prefix, "branch", Name], '/', Spec)
    ;   commit_descriptor{commit_id: Id} :< Descriptor
    ->  atomic_list_concat([Prefix, "commit", Id], '/', Spec)).

delete_branch_object(Context, Branch_Uri) :-
    delete_document(Context, Branch_Uri).

%% now_timestamp_rational(-Timestamp) is det.
%
%  Current time as an exact nanosecond-resolution decimal epoch. The Rust
%  $clock:now_nanos/1 predicate returns a strictly-increasing monotonic
%  nanosecond count for the life of the process, so commits can never share
%  a timestamp or go backwards on a clock adjustment. The xsd:decimal stored
%  on commit documents stays clean and exactly comparable.
now_timestamp_rational(Timestamp) :-
    '$clock':now_nanos(Nanos),
    Timestamp is Nanos rdiv 1000000000.

insert_base_commit_object(Context, Commit_Id, Schema_Layer, Instance_Layer, Commit_Uri) :-
    insert_base_commit_object(Context, Schema_Layer, Instance_Layer, Context.commit_info, Commit_Id, Commit_Uri).
insert_base_commit_object(Context, Schema_Layer, Instance_Layer, Commit_Info, Commit_Id, Commit_Uri) :-
    now_timestamp_rational(Now),
    insert_base_commit_object(Context, Schema_Layer, Instance_Layer, Commit_Info, Now, Commit_Id, Commit_Uri).
insert_base_commit_object(Context, Schema_Layer, Instance_Layer, Commit_Info, Timestamp, Commit_Id, Commit_Uri) :-
    (   var(Commit_Id)
    ->  random_string(Commit_Id)
    ;   true),

    do_or_die(
        get_dict(author, Commit_Info, Author),
        error(missing_parameter(author), _)),
    do_or_die(
        get_dict(message, Commit_Info, Message),
        error(missing_parameter(message), _)),

    (   get_dict(commit_type, Commit_Info, Commit_Type)
    ->  true
    ;   Commit_Type = 'ValidCommit'),

    Commit_Document0 =
    _{ '@type' : Commit_Type,
       'identifier' : Commit_Id,
       'author' : Author,
       'message' : Message,
       'timestamp' : Timestamp,
       'schema': Schema_Layer
     },
    (   ground(Instance_Layer)
    ->  put_dict(instance, Commit_Document0, Instance_Layer, Commit_Document1)
    ;   Commit_Document1 = Commit_Document0),

    (   get_dict(migration, Commit_Info, Migration)
    ->  put_dict(migration, Commit_Document1, Migration, Commit_Document2)
    ;   Commit_Document2 = Commit_Document1),

    (   get_dict(user, Commit_Info, User)
    ->  put_dict(user, Commit_Document2, User, Commit_Document3)
    ;   Commit_Document3 = Commit_Document2),

    (   get_dict(metadata, Commit_Info, Metadata0)
    ->  json_atoms_to_strings(Metadata0, Metadata),
        put_dict(metadata, Commit_Document3, Metadata, Commit_Document4)
    ;   Commit_Document4 = Commit_Document3),

    (   get_dict(merge_source, Commit_Info, Merge_Source)
    ->  put_dict(merge_source, Commit_Document4, Merge_Source, Commit_Document5)
    ;   Commit_Document5 = Commit_Document4),

    foldl({Commit_Info}/[Key, DocIn, DocOut]>>(
              (   get_dict(Key, Commit_Info, Val),
                  Val \= []
              ->  put_dict(Key, DocIn, Val, DocOut)
              ;   DocOut = DocIn)),
          [instance_added, instance_updated, instance_removed,
           schema_added, schema_updated, schema_removed],
          Commit_Document5, Commit_Document),

    insert_document(
        Context,
        Commit_Document,
        Commit_Uri).

insert_child_commit_object(Context, Parent_Commit_Uri, Schema_Layer, Instance_Layer, Commit_Id, Commit_Uri) :-
    insert_child_commit_object(Context, Parent_Commit_Uri, Schema_Layer, Instance_Layer, Context.commit_info, Commit_Id, Commit_Uri).

insert_child_commit_object(Context, Parent_Commit_Uri, Schema_Layer, Instance_Layer, Commit_Info, Commit_Id, Commit_Uri) :-
    now_timestamp_rational(Now),
    insert_child_commit_object(Context, Parent_Commit_Uri, Schema_Layer, Instance_Layer, Commit_Info, Now, Commit_Id, Commit_Uri).

insert_child_commit_object(Context, Parent_Commit_Uri, Schema_Layer, Instance_Layer, Commit_Info, Timestamp, Commit_Id, Commit_Uri) :-
    insert_base_commit_object(Context, Schema_Layer, Instance_Layer, Commit_Info, Timestamp, Commit_Id, Commit_Uri),
    once(ask(Context,
             insert(Commit_Uri, parent, Parent_Commit_Uri))).

insert_commit_object_on_branch(Context, Schema_Layer, Instance_Layer, Branch_Name, Commit_Id, Commit_Uri) :-
    insert_commit_object_on_branch(Context, Schema_Layer, Instance_Layer, Context.commit_info, Branch_Name, Commit_Id, Commit_Uri).

insert_commit_object_on_branch(Context, Schema_Layer, Instance_Layer, Commit_Info, Branch_Name, Commit_Id, Commit_Uri) :-
    now_timestamp_rational(Now),
    insert_commit_object_on_branch(Context, Schema_Layer, Instance_Layer, Commit_Info, Now, Branch_Name, Commit_Id, Commit_Uri).
insert_commit_object_on_branch(Context, Schema_Layer, Instance_Layer, Commit_Info, Timestamp, Branch_Name, Commit_Id, Commit_Uri) :-
    branch_name_uri(Context, Branch_Name, Branch_Uri),

    (   branch_head_commit(Context, Branch_Name, Old_Commit_Uri)
    % if branch already points at something, delete that reference
    ->  once(ask(Context,
                 delete(Branch_Uri, head, Old_Commit_Uri))),
        insert_child_commit_object(Context, Old_Commit_Uri, Schema_Layer, Instance_Layer, Commit_Info, Timestamp, Commit_Id, Commit_Uri)
    % if branch does not yet point at something, insert a base commit pointing at no parent
    ;   insert_base_commit_object(Context, Schema_Layer, Instance_Layer, Commit_Info, Timestamp, Commit_Id, Commit_Uri)),

    % in both cases, we need to insert the new reference to the commit
    link_commit_object_to_branch(Context, Branch_Uri, Commit_Uri).

insert_initial_commit_object_on_branch(Context, Schema_Layer, Instance_Layer, Commit_Info, Branch_Uri, Commit_Uri) :-
    now_timestamp_rational(Now),
    insert_initial_commit_object_on_branch(Context, Schema_Layer, Instance_Layer, Commit_Info, Now, Branch_Uri, Commit_Uri).
insert_initial_commit_object_on_branch(Context, Schema_Layer, Instance_Layer, Commit_Info, Timestamp, Branch_Uri, Commit_Uri) :-
    Initial_Commit_Info = (Commit_Info.put(commit_type, 'InitialCommit')),
    insert_base_commit_object(Context, Schema_Layer, Instance_Layer, Initial_Commit_Info, Timestamp, _, Commit_Uri),
    link_commit_object_to_branch(Context, Branch_Uri, Commit_Uri).

unlink_commit_object_from_branch(Context, Branch_Uri) :-
    once(ask(Context,
             (   t(Branch_Uri, head, Commit_Uri),
                 delete(Branch_Uri, head, Commit_Uri)))).

link_commit_object_to_branch(Context, Branch_Uri, Commit_Uri) :-
    once(ask(Context,
             insert(Branch_Uri, head, Commit_Uri))).


reset_branch_head(Context, Branch_Uri, Commit_Uri) :-
    ignore(unlink_commit_object_from_branch(Context,Branch_Uri)),
    link_commit_object_to_branch(Context,Branch_Uri, Commit_Uri).

graph_idgen(Context, Commit_Id, Graph_Type, Graph_Uri) :-
    once(
        ask(Context,
            idgen('@base':'Graph',
                  [Commit_Id^^xsd:string,
                   Graph_Type^^xsd:string],
                  Graph_Uri))).

copy_commit(Origin_Context, Destination_Context, Commit_Id) :-
    commit_id_uri(Origin_Context,
                  Commit_Id,
                  Commit_Uri),

    get_document(Origin_Context, Commit_Uri, Commit),
    insert_document(Destination_Context, Commit, _),

    ignore(get_dict(instance, Commit, Commit_Instance_Layer_Uri)),
    get_dict(schema, Commit, Commit_Schema_Layer_Uri),
    (   var(Commit_Instance_Layer_Uri)
    ->  true
    ;   get_document(Origin_Context, Commit_Instance_Layer_Uri, Commit_Instance_Layer),
        insert_document(Destination_Context, Commit_Instance_Layer, _)),

    get_document(Origin_Context, Commit_Schema_Layer_Uri, Commit_Schema_Layer),
    insert_document(Destination_Context, Commit_Schema_Layer, _).

copy_commits(Origin_Context, Destination_Context, Commit_Id) :-
    (   has_commit(Destination_Context, Commit_Id)
    ->  true
    ;   copy_commit(Origin_Context, Destination_Context, Commit_Id),
        (   commit_id_to_parent_uri(Origin_Context, Commit_Id, Parent_Uri)
        ->  commit_id_uri(Origin_Context, Parent_Id, Parent_Uri),
            copy_commits(Origin_Context, Destination_Context, Parent_Id)
        ;   true)).

% copy_commits(Origin_Context, Destination_Context, Commit_Id) :-
%     context_default_prefixes(Origin_Context, Origin_Context_Stripped),
%     context_default_prefixes(Destination_Context, Destination_Context_Stripped),
%     copy_commits_(Origin_Context_Stripped, Destination_Context_Stripped, Commit_Id).

:- begin_tests(branch_objects).
:- use_module(core(util/test_utils)).
:- use_module(database).

test(branch_insert,
     [setup((setup_temp_store(State),
             ensure_label(testlabel))),
      cleanup(teardown_temp_store(State))
     ]
    ) :-
    ref_schema_context_from_label_descriptor("testlabel", Descriptor, Context),

    with_transaction(Context,
                     (   insert_branch_object(Context, "foo", _),
                         insert_branch_object(Context, "bar", _),
                         insert_branch_object(Context, "baz", _)),
                     _),

    findall(Branch_Name,
            has_branch(Descriptor, Branch_Name),
            Branches),

    Branches = ["bar",
                "baz",
                "foo"].

:- end_tests(branch_objects).


:-begin_tests(commit_objects).
:- use_module(core(util/test_utils)).
:- use_module(database).

test(base_commit_insert,
     [setup((setup_temp_store(State),
             ensure_label(testlabel))),
      cleanup(teardown_temp_store(State))
     ]
    ) :-

    ref_schema_context_from_label_descriptor("testlabel", Descriptor, Context),

    with_transaction(
        Context,
        (
            insert_layer_object(Context,
                                "a3a29522ec767aa1a1cf321122f833726c102749",
                                Schema_Layer_Uri),
            insert_base_commit_object(Context,
                                      Schema_Layer_Uri,
                                      _,
                                      commit_info{author:"author",
                                                  message:"message"},
                                      1234.567,
                                           Commit_Id,
                                           _Commit_Uri)
        ),
        _),

    commit_id_to_metadata(Descriptor, Commit_Id, Author, Message, Timestamp),

    Author = "author",
    Message = "message",
    Timestamp =:= 1234.567.

test(child_commit_insert,
     [setup((setup_temp_store(State),
             ensure_label(testlabel))),
      cleanup(teardown_temp_store(State))
     ]
    ) :-

    ref_schema_context_from_label_descriptor("testlabel", Descriptor, Context),

    with_transaction(Context,
                     (
                         insert_layer_object(Context,
                                             "a3a29522ec767aa1a1cf321122f833726c102749",
                                             Schema_Layer_Uri),
                         insert_base_commit_object(Context,
                                                   Schema_Layer_Uri,
                                                   _,
                                                   commit_info{author:"author",
                                                               message:"message"},
                                                   1234.567,
                                                   _Parent_Commit_Id,
                                                   Parent_Commit_Uri),

                         insert_child_commit_object(Context,
                                                    Parent_Commit_Uri,
                                                    Schema_Layer_Uri,
                                                    _,
                                                    commit_info{author:"author2",
                                                                message:"message2"},
                                                    2345.678,
                                                    Commit_Id,
                                                    _Commit_Uri)
                     ),
                     _),

    commit_id_to_metadata(Descriptor, Commit_Id, Author, Message, Timestamp),

    Author = "author2",
    Message = "message2",
    Timestamp =:= 2345.678,

    commit_id_to_parent_uri(Descriptor, Commit_Id, Parent_Commit_Uri).

test(commit_on_branch_insert,
     [setup((setup_temp_store(State),
             ensure_label(testlabel))),
      cleanup(teardown_temp_store(State))
     ]
    ) :-

    % first set up the branch
    ref_schema_context_from_label_descriptor("testlabel", Descriptor, Context1),
    with_transaction(Context1,
                     insert_branch_object(Context1, "foo", _),
                     _),

    % then add a commit
    ref_schema_context_from_label_descriptor("testlabel", Descriptor, Context2),
    with_transaction(
        Context2,
        (
            insert_layer_object(Context2,
                                "a3a29522ec767aa1a1cf321122f833726c102749",
                                Schema_Layer_Uri),
            insert_commit_object_on_branch(Context2,
                                           Schema_Layer_Uri,
                                           _,
                                           "foo",
                                           Commit_Id,
                                           Commit_Uri)
        ),
        _),

    % ensure our commit can be found
    commit_id_uri(Descriptor, Commit_Id, Commit_Uri),

    % ensure it doesn't have a parent
    (   commit_id_to_parent_uri(Descriptor, Commit_Id, _)
    ->  throw(error('found parent where none was expected'))
    ;   true),

    % now make a second commit
    ref_schema_context_from_label_descriptor("testlabel", Descriptor2, Context3),

    with_transaction(
        Context3,
        (
            insert_layer_object(Context3,
                                "f3dfc8d0d103b0be9428938174326e6256ad1beb",
                                Schema_Layer2_Uri),
            insert_commit_object_on_branch(Context3,
                                           Schema_Layer2_Uri,
                                           _,
                                           "foo",
                                           Commit2_Id,
                                           Commit2_Uri)
        ),
        _),

    % ensure our commit can be found
    commit_id_uri(Descriptor2, Commit2_Id, Commit2_Uri),

    % ensure it does have a parent
    commit_id_to_parent_uri(Descriptor2, Commit2_Id, _).

test(base_commit_insert_records_merge_source,
     [setup((setup_temp_store(State),
             ensure_label(testlabel))),
      cleanup(teardown_temp_store(State))
     ]
    ) :-

    ref_schema_context_from_label_descriptor("testlabel", Descriptor, Context),

    with_transaction(
        Context,
        (
            insert_layer_object(Context,
                                "a3a29522ec767aa1a1cf321122f833726c102749",
                                Schema_Layer_Uri),
            insert_base_commit_object(Context,
                                      Schema_Layer_Uri,
                                      _,
                                      commit_info{author:"author",
                                                  message:"message",
                                                  merge_source:
                                                  _{operation: apply,
                                                    commits:
                                                    ["http://example.com/commit/one",
                                                     "http://example.com/commit/two"]}},
                                      1234.567,
                                      _Commit_Id,
                                      Commit_Uri)
        ),
        _),

    create_context(Descriptor, Read_Context),
    get_document(Read_Context, Commit_Uri, Commit_Doc),
    get_dict(merge_source, Commit_Doc, Merge_Source),
    get_dict(operation, Merge_Source, apply),
    get_dict(commits, Merge_Source, ["http://example.com/commit/one",
                                     "http://example.com/commit/two"]).

test(maybe_inject_auth_user_strips_request_merge_source, []) :-
    Commit_Info0 = commit_info{author:"author",
                               message:"message",
                               merge_source: _{operation: apply,
                                               commits: ["http://example.com/x"]}},
    maybe_inject_auth_user('User/test', Commit_Info0, Commit_Info),
    \+ get_dict(merge_source, Commit_Info, _),
    get_dict(user, Commit_Info, "User/test"),

    maybe_inject_auth_user(_, commit_info{author:"a",message:"m"}, Info2),
    \+ get_dict(merge_source, Info2, _).

:- end_tests(commit_objects).

:- begin_tests(commit_timestamp).

test(commit_timestamps_are_strictly_increasing) :-
    findall(T, (between(1, 50, _), now_timestamp_rational(T)), Stamps),
    sort(Stamps, Sorted),
    assertion(Stamps == Sorted),
    assertion(length(Sorted, 50)).

test(commit_timestamp_is_positive_rational) :-
    now_timestamp_rational(T),
    assertion(rational(T)),
    assertion(T > 0).

:- end_tests(commit_timestamp).

:- begin_tests(commit_layer_objects).
:- use_module(core(util/test_utils)).
:- use_module(database).
test(insert_commit_object_with_layer,
     [setup((setup_temp_store(State),
             ensure_label(testlabel))),
      cleanup(teardown_temp_store(State))
     ]
    ) :-

    ref_schema_context_from_label_descriptor("testlabel",Descriptor, Context),

    with_transaction(Context,
                     (
                         insert_layer_object(Context,
                                             "f3dfc8d0d103b0be9428938174326e6256ad1beb",
                                             Instance_Layer_Uri),
                         insert_layer_object(Context,
                                             "a3a29522ec767aa1a1cf321122f833726c102749",
                                             Schema_Layer_Uri),
                         insert_base_commit_object(Context,
                                                   Schema_Layer_Uri,
                                                   Instance_Layer_Uri,
                                                   commit_info{author:"author",
                                                               message:"message"},
                                                   1234.567,
                                                   _Commit_Id,
                                                   Commit_Uri)
                     ),
                     _),

    findall(Type-Layer_Id,
            (   layer_uri_for_commit(Descriptor, Commit_Uri, Type, Layer_Uri),
                layer_id_uri(Descriptor, Layer_Id, Layer_Uri)),
            Graphs),

    Expected = [instance-"f3dfc8d0d103b0be9428938174326e6256ad1beb",
                schema-"a3a29522ec767aa1a1cf321122f833726c102749"
               ],
    union(Graphs, Expected, Union),
    intersection(Graphs, Expected, Intersection),
    subtract(Union, Intersection, []).

:- end_tests(commit_layer_objects).

:- begin_tests(copy_commits).
:- use_module(core(util/test_utils)).
:- use_module(core(triple)).
:- use_module(database).
:- use_module(library(ordsets)).

test(copy_base_commit,
     [setup((setup_temp_store(State),
             ensure_label(testlabel1),
             ensure_label(testlabel2))),
      cleanup(teardown_temp_store(State))
     ]) :-
    % set up a chain

    ref_schema_context_from_label_descriptor("testlabel1", _, Context1_1),
    Layer1_Id = "f3dfc8d0d103b0be9428938174326e6256ad1beb",
    Layer2_Id = "461ccac7287ac5712cf98445b385ee44bf64e474",
    with_transaction(Context1_1,
                     (
                         insert_layer_object(Context1_1,
                                             Layer1_Id,
                                             Layer1_Uri),
                         insert_layer_object(Context1_1,
                                             Layer2_Id,
                                             Layer2_Uri),
                         insert_base_commit_object(Context1_1, Layer2_Uri, Layer1_Uri, commit_info{author: "author", message: "message"}, 'commit_id', Commit_Uri)
                     ),
                     _),


    ref_schema_context_from_label_descriptor("testlabel1", _, Context1_2),
    ref_schema_context_from_label_descriptor("testlabel2", _, Context2),

    with_transaction(Context2,
                     copy_commits(Context1_2, Context2, "commit_id"),
                     _),

    ref_schema_context_from_label_descriptor("testlabel2", _, Context2_1),
    commit_id_uri(Context2_1, "commit_id", Commit_Uri),

    findall(Type-Layer_Uri-Layer_Id,
            (   layer_uri_for_commit(Context2_1, Commit_Uri, Type, Layer_Uri),
                layer_id_uri(Context2_1, Layer_Id, Layer_Uri)
            ),
            Graphs),

    Expected = [
        instance-Layer1_Uri-Layer1_Id,
        schema-Layer2_Uri-Layer2_Id
    ],

    list_to_ord_set(Graphs, Graph_Set),
    list_to_ord_set(Expected, Expected_Set),

    ord_seteq(Graph_Set, Expected_Set).

test(copy_child_commit_with_no_shared_ancestors,
     [setup((setup_temp_store(State),
             ensure_label(testlabel1),
             ensure_label(testlabel2))),
      cleanup(teardown_temp_store(State))
     ]) :-
    % set up a chain

    ref_schema_context_from_label_descriptor("testlabel1", _, Context1_1),
    Layer1_Id = "f3dfc8d0d103b0be9428938174326e6256ad1beb",
    Layer2_Id = "461ccac7287ac5712cf98445b385ee44bf64e474",
    Layer3_Id = "a3a29522ec767aa1a1cf321122f833726c102749",
    with_transaction(Context1_1,
                     (
                         % first commit
                         insert_layer_object(Context1_1,
                                             Layer1_Id,
                                             Layer1_Uri),
                         insert_base_commit_object(Context1_1, Layer1_Uri, _, commit_info{author: "author", message: "commit 1"}, 'commit1_id', Commit1_Uri),

                         % second commit
                         insert_layer_object(Context1_1,
                                             Layer2_Id,
                                             Layer2_Uri),
                         insert_child_commit_object(Context1_1, Commit1_Uri, Layer2_Uri, _, commit_info{author: "author", message: "commmit 2"}, 'commit2_id', Commit2_Uri),

                         % third commit
                         insert_layer_object(Context1_1,
                                             Layer3_Id,
                                             Layer3_Uri),
                         insert_child_commit_object(Context1_1, Commit2_Uri, Layer3_Uri, _, commit_info{author: "author", message: "commit 3"}, 'commit3_id', Commit3_Uri)
                     ),
                     _),


    ref_schema_context_from_label_descriptor("testlabel1", _, Context1_2),
    ref_schema_context_from_label_descriptor("testlabel2", _, Context2),

    with_transaction(Context2,
                     copy_commits(Context1_2, Context2, "commit3_id"),
                     _),

    ref_schema_context_from_label_descriptor("testlabel2", _, Context2_1),
    findall(Commit_Id-Commit_Uri,
            (   member(Commit_Uri, [Commit1_Uri, Commit2_Uri, Commit3_Uri]),
                commit_id_uri(Context2_1, Commit_Id, Commit_Uri)),
            Commits_Unsorted),

    sort(Commits_Unsorted, Commits),
    Expected = ["commit1_id"-Commit1_Uri,
                "commit2_id"-Commit2_Uri,
                "commit3_id"-Commit3_Uri],
    Expected = Commits.

test(copy_child_commit_with_some_shared_ancestors,
     [setup((setup_temp_store(State),
             ensure_label(testlabel1),
             ensure_label(testlabel2))),
      cleanup(teardown_temp_store(State))
     ]) :-
    % set up a chain
    ref_schema_context_from_label_descriptor("testlabel1", _, Context1_1),
    Layer1_Id = "f3dfc8d0d103b0be9428938174326e6256ad1beb",
    Layer2_Id = "461ccac7287ac5712cf98445b385ee44bf64e474",
    Layer3_Id = "a3a29522ec767aa1a1cf321122f833726c102749",
    with_transaction(Context1_1,
                     (
                         % first commit
                         insert_layer_object(Context1_1,
                                             Layer1_Id,
                                             Layer1_Uri),
                         insert_base_commit_object(Context1_1, Layer1_Uri, _, commit_info{author: "author", message: "commit 1"}, 'commit1_id', Commit1_Uri),

                         % second commit
                         insert_layer_object(Context1_1,
                                             Layer2_Id,
                                             Layer2_Uri),
                         insert_child_commit_object(Context1_1, Commit1_Uri, Layer2_Uri, _, commit_info{author: "author", message: "commmit 2"}, 'commit2_id', Commit2_Uri),

                         % third commit
                         insert_layer_object(Context1_1,
                                             Layer3_Id,
                                             Layer3_Uri),
                         insert_child_commit_object(Context1_1, Commit2_Uri, Layer3_Uri, _, commit_info{author: "author", message: "commit 3"}, 'commit3_id', Commit3_Uri)
                     ),
                     _),


    ref_schema_context_from_label_descriptor("testlabel1", _, Context1_2),
    ref_schema_context_from_label_descriptor("testlabel2", _, Context2_1),

    with_transaction(Context2_1,
                     copy_commits(Context1_2, Context2_1, "commit2_id"),
                     _),

    ref_schema_context_from_label_descriptor("testlabel2", _, Context2_2),

    with_transaction(Context2_2,
                     copy_commits(Context1_2, Context2_2, "commit3_id"),
                     _),

    ref_schema_context_from_label_descriptor("testlabel2", _, Context2_3),
    findall(Commit_Id-Commit_Uri,
            (   member(Commit_Uri, [Commit1_Uri, Commit2_Uri, Commit3_Uri]),
                commit_id_uri(Context2_3, Commit_Id, Commit_Uri)),
            Commits_Unsorted),

    sort(Commits_Unsorted, Commits),

    Expected = ["commit1_id"-Commit1_Uri,
                "commit2_id"-Commit2_Uri,
                "commit3_id"-Commit3_Uri],
    Expected = Commits.

test(copy_child_commit_that_already_exists,
     [setup((setup_temp_store(State),
             ensure_label(testlabel1),
             ensure_label(testlabel2))),
      cleanup(teardown_temp_store(State))
     ]) :-

    % set up a chain
    ref_schema_context_from_label_descriptor("testlabel1", _, Context1_1),
    Layer1_Id = "f3dfc8d0d103b0be9428938174326e6256ad1beb",
    Layer2_Id = "461ccac7287ac5712cf98445b385ee44bf64e474",
    Layer3_Id = "a3a29522ec767aa1a1cf321122f833726c102749",
    with_transaction(Context1_1,
                     (
                         % first commit
                         insert_layer_object(Context1_1,
                                             Layer1_Id,
                                             Layer1_Uri),
                         insert_base_commit_object(Context1_1, Layer1_Uri, _, commit_info{author: "author", message: "commit 1"}, 'commit1_id', Commit1_Uri),

                         % second commit
                         insert_layer_object(Context1_1,
                                             Layer2_Id,
                                             Layer2_Uri),
                         insert_child_commit_object(Context1_1, Commit1_Uri, Layer2_Uri, _, commit_info{author: "author", message: "commmit 2"}, 'commit2_id', Commit2_Uri),

                         % third commit
                         insert_layer_object(Context1_1,
                                             Layer3_Id,
                                             Layer3_Uri),
                         insert_child_commit_object(Context1_1, Commit2_Uri, Layer3_Uri, _, commit_info{author: "author", message: "commit 3"}, 'commit3_id', Commit3_Uri)
                     ),
                     _),


    ref_schema_context_from_label_descriptor("testlabel1", _, Context1_2),
    ref_schema_context_from_label_descriptor("testlabel2", _, Context2_1),

    with_transaction(Context2_1,
                     copy_commits(Context1_2, Context2_1, "commit3_id"),
                     _),

    ref_schema_context_from_label_descriptor("testlabel2", _, Context2_2),

    with_transaction(Context2_2,
                     copy_commits(Context1_2, Context2_2, "commit3_id"),
                     _),

    ref_schema_context_from_label_descriptor("testlabel2", _, Context2_3),
    findall(Commit_Id-Commit_Uri,
            (   member(Commit_Uri, [Commit1_Uri, Commit2_Uri, Commit3_Uri]),
                commit_id_uri(Context2_3, Commit_Id, Commit_Uri)),
            Commits_Unsorted),
    sort(Commits_Unsorted, Commits),

    Expected = ["commit1_id"-Commit1_Uri,
                "commit2_id"-Commit2_Uri,
                "commit3_id"-Commit3_Uri],
    Expected = Commits.


:- end_tests(copy_commits).

apply_commit_on_branch(Us_Repo_Context, Them_Repo_Askable, Us_Branch_Name, Them_Commit_Uri, Author, New_Commit_Id, New_Commit_Uri) :-
    now_timestamp_rational(Now),
    apply_commit_on_branch(Us_Repo_Context, Them_Repo_Askable, Us_Branch_Name, Them_Commit_Uri, Author, Now, New_Commit_Id, New_Commit_Uri).

apply_commit_on_branch(Us_Repo_Context, Them_Repo_Askable, Us_Branch_Name, Them_Commit_Uri, Author, Timestamp, New_Commit_Id, New_Commit_Uri) :-
    % look up current head
    (   branch_head_commit(Us_Repo_Context, Us_Branch_Name, Us_Commit_Uri)
    ->  true
    ;   throw(error(not_implemented))),

    branch_name_uri(Us_Repo_Context, Us_Branch_Name, Us_Branch_Uri),

    apply_commit_on_commit(Us_Repo_Context, Them_Repo_Askable, Us_Commit_Uri, Them_Commit_Uri, Author, Timestamp, New_Commit_Id, New_Commit_Uri),
    unlink_commit_object_from_branch(Us_Repo_Context, Us_Branch_Uri),
    link_commit_object_to_branch(Us_Repo_Context, Us_Branch_Uri, New_Commit_Uri),

    % Note, this doesn't yet commit the commit graph.
    % We may actually have written an invalid commit here.

    true.

apply_commit_on_commit(Us_Repo_Context, Them_Repo_Askable, Us_Commit_Uri, Them_Commit_Uri, Author, New_Commit_Id, New_Commit_Uri) :-
    now_timestamp_rational(Now),
    apply_commit_on_commit(Us_Repo_Context, Them_Repo_Askable, Us_Commit_Uri, Them_Commit_Uri, Author, Now, New_Commit_Id, New_Commit_Uri).

apply_commit_on_commit(Us_Repo_Context, Them_Repo_Askable, Us_Commit_Uri, Them_Commit_Uri, Author, Timestamp, New_Commit_Id, New_Commit_Uri) :-
    % create new commit info
    commit_id_uri(Them_Repo_Askable, Them_Commit_Id, Them_Commit_Uri),
    commit_id_to_metadata(Them_Repo_Askable, Them_Commit_Id, _Them_Author, Message, _Them_Timestamp),
    Commit_Info = commit_info{author: Author, message: Message,
                              merge_source: _{operation: rebase,
                                              commits: [Them_Commit_Uri]}},

    % A commit that touched only the schema graph has no instance
    % layer to apply — carry ours forward unchanged instead of
    % leaving the new commit without an instance link.
    (   apply_layer_change(Us_Repo_Context,Them_Repo_Askable,Us_Commit_Uri,Them_Commit_Uri,instance, Instance_Layer_Uri)
    ->  true
    ;   layer_uri_for_commit(Us_Repo_Context, Us_Commit_Uri, instance, Instance_Layer_Uri)
    ->  true
    ;   true
    ),

    apply_layer_change(Us_Repo_Context,Them_Repo_Askable,Us_Commit_Uri,Them_Commit_Uri,schema, Schema_Layer_Uri),

    % create new commit
    insert_child_commit_object(
        Us_Repo_Context,
        Us_Commit_Uri,
        Schema_Layer_Uri,
        Instance_Layer_Uri,
        Commit_Info,
        Timestamp,
        New_Commit_Id,
        New_Commit_Uri).

% A commit that leaves a graph alone has the layer of its parent for it. That
% layer holds an earlier change, which is not a part of this commit.
apply_layer_change(Us_Repo_Context,Them_Repo_Askable,Us_Commit_Uri,Them_Commit_Uri,Type, Us_Layer_Uri) :-
    layer_uri_for_commit(Them_Repo_Askable, Them_Commit_Uri, Type, Them_Layer_Uri),
    commit_uri_to_parent_uri(Them_Repo_Askable, Them_Commit_Uri, Them_Parent_Uri),
    layer_uri_for_commit(Them_Repo_Askable, Them_Parent_Uri, Type, Them_Layer_Uri),
    layer_uri_for_commit(Us_Repo_Context, Us_Commit_Uri, Type, Us_Layer_Uri),
    !.
apply_layer_change(Us_Repo_Context,Them_Repo_Askable,Us_Commit_Uri,Them_Commit_Uri,Type, New_Layer_Uri) :-

    layer_uri_for_commit(Them_Repo_Askable, Them_Commit_Uri, Type, Them_Layer_Uri),
    layer_id_uri(Them_Repo_Askable, Them_Layer_Id, Them_Layer_Uri),

    triple_store(Store),
    store_id_layer(Store, Them_Layer_Id, Them_Layer),

    (   layer_uri_for_commit(Us_Repo_Context, Us_Commit_Uri, Type, Us_Layer_Uri)
    ->  layer_id_uri(Us_Repo_Context, Us_Layer_Id, Us_Layer_Uri),
        store_id_layer(Store, Us_Layer_Id, Us_Layer),
        open_write(Us_Layer,Builder)
    ;   open_write(Store,Builder)
    ),

    % commit new layer to store..
    nb_apply_delta(Builder,Them_Layer),
    nb_commit(Builder,New_Layer),
    store_id_layer(Store, New_Layer_Id, New_Layer),

    insert_layer_object(Us_Repo_Context, New_Layer_Id, New_Layer_Uri).

:- begin_tests(commit_application).
:- use_module(core(util/test_utils)).
:- use_module(core(query)).
:- use_module(core(api)).
:- use_module(database).
test(apply_single_addition,
     [setup((setup_temp_store(State),
             create_db_without_schema("admin", "testdb1"),
             create_db_without_schema("admin", "testdb2")
            )),
      cleanup(teardown_temp_store(State))
     ]) :-
    % create single commit on both databases with the same single main graph
    % rebase one commit on the other
    % query to ensure all triples are now reachable

    resolve_absolute_string_descriptor("admin/testdb1", Descriptor1),
    resolve_absolute_string_descriptor("admin/testdb2", Descriptor2),

    create_context(Descriptor1, commit_info{author: "me", message: "commit a"}, Context1),
    with_transaction(Context1,
                     ask(Context1, insert(a,b,c)),
                     _),
    create_context(Descriptor2, commit_info{author: "me", message: "commit b"}, Context2),
    with_transaction(Context2,
                     ask(Context2, insert(d,e,f)),
                     _),

    create_context(Descriptor1.repository_descriptor, Context3),
    create_context(Descriptor2.repository_descriptor, Context4),

    branch_head_commit(Context4, "main", Commit_B_Uri),

    with_transaction(Context3,
                     apply_commit_on_branch(Context3, Context4, "main", Commit_B_Uri,
                                            "rebaser",
                                            12345,
                                            _New_Commit_Id,
                                            New_Commit_B_Uri),
                     _),

    Repo_Descriptor = (Descriptor1.repository_descriptor),

    create_context(Repo_Descriptor, Context5),

    commit_uri_to_parent_uri(Context5, New_Commit_B_Uri, Commit_A_Uri),
    commit_uri_to_metadata(Context5, Commit_A_Uri, _, "commit a", _),
    commit_uri_to_metadata(Context5, New_Commit_B_Uri, _, "commit b", _),

    once(ask(Descriptor1,
             (   t(a,b,c),
                 t(d,e,f),
                 addition(d,e,f)))).

test(apply_single_removal,
     [setup((setup_temp_store(State),
             create_db_without_schema("admin", "testdb1"),
             create_db_without_schema("admin", "testdb2")
            )),
      cleanup(teardown_temp_store(State))
     ]) :-
    % create single commit on both databases with the same single main graph
    % rebase one commit on the other
    % query to ensure all triples are now reachable

    resolve_absolute_string_descriptor("admin/testdb1", Descriptor1),
    resolve_absolute_string_descriptor("admin/testdb2", Descriptor2),

    create_context(Descriptor1, commit_info{author: "me", message: "commit a"}, Context1),
    with_transaction(Context1,
                     ask(Context1,
                         (   insert(a,b,c),
                             insert(d,e,f))),
                     _),
    create_context(Descriptor2, commit_info{author: "me", message: "commit b"}, Context2_1),
    with_transaction(Context2_1,
                     ask(Context2_1, insert(d,e,f)),
                     _),
    create_context(Descriptor2, commit_info{author: "me", message: "commit b"}, Context2_2),
    with_transaction(Context2_2,
                     ask(Context2_2, delete(d,e,f)),
                     _),

    create_context(Descriptor1.repository_descriptor, Context3),
    create_context(Descriptor2.repository_descriptor, Context4),

    branch_head_commit(Context4, "main", Commit_B_Uri),

    with_transaction(Context3,
                     apply_commit_on_branch(Context3, Context4, "main", Commit_B_Uri,
                                            "rebaser",
                                            12345,
                                            _New_Commit_Id,
                                            _New_Commit_Uri),
                     _),

    once(ask(Descriptor1,
             (   t(a,b,c),
                 removal(d,e,f)))).

test(apply_existing_addition,
     [setup((setup_temp_store(State),
             create_db_without_schema("admin", "testdb1"),
             create_db_without_schema("admin", "testdb2")
            )),
      cleanup(teardown_temp_store(State))
     ]) :-
    % create single commit on both databases with the same single main graph
    % rebase one commit on the other
    % query to ensure all triples are now reachable

    resolve_absolute_string_descriptor("admin/testdb1", Descriptor1),
    resolve_absolute_string_descriptor("admin/testdb2", Descriptor2),

    create_context(Descriptor1, commit_info{author: "me", message: "commit a"}, Context1),
    with_transaction(Context1,
                     ask(Context1, insert(a,b,c)),
                     _),
    create_context(Descriptor2, commit_info{author: "me", message: "commit b"}, Context2),
    with_transaction(Context2,
                     ask(Context2, insert(a,b,c)),
                     _),

    create_context(Descriptor1.repository_descriptor, Context3),
    create_context(Descriptor2.repository_descriptor, Context4),

    branch_head_commit(Context4, "main", Commit_B_Uri),

    with_transaction(Context3,
                     apply_commit_on_branch(Context3, Context4, "main", Commit_B_Uri,
                                            "rebaser",
                                            12345,
                                            _New_Commit_Id,
                                            _New_Commit_Uri),
                     _),

    once(ask(Descriptor1,
             (   t(a,b,c)))).
            %not(addition(a,b,c)))). % since we're reusing the previous layer, rather than creating a new (empty) one, we're actually still seeing an addition. Is that a problem?

test(apply_nonexisting_removal,
     [setup((setup_temp_store(State),
             create_db_without_schema("admin", "testdb1"),
             create_db_without_schema("admin", "testdb2")
            )),
      cleanup(teardown_temp_store(State))
     ]) :-
    % create single commit on both databases with the same single main graph
    % rebase one commit on the other
    % query to ensure all triples are now reachable

    resolve_absolute_string_descriptor("admin/testdb1", Descriptor1),
    resolve_absolute_string_descriptor("admin/testdb2", Descriptor2),

    create_context(Descriptor1, commit_info{author: "me", message: "commit a"}, Context1),
    with_transaction(Context1,
                     ask(Context1,
                         (   insert(a,b,c))),
                     _),
    create_context(Descriptor2, commit_info{author: "me", message: "commit b"}, Context2_1),
    with_transaction(Context2_1,
                     ask(Context2_1, insert(d,e,f)),
                     _),
    create_context(Descriptor2, commit_info{author: "me", message: "commit b"}, Context2_2),
    with_transaction(Context2_2,
                     ask(Context2_2, delete(d,e,f)),
                     _),

    create_context(Descriptor1.repository_descriptor, Context3),
    create_context(Descriptor2.repository_descriptor, Context4),

    branch_head_commit(Context4, "main", Commit_B_Uri),

    with_transaction(Context3,
                     apply_commit_on_branch(Context3, Context4, "main", Commit_B_Uri,
                                            "rebaser",
                                            12345,
                                            _New_Commit_Id,
                                            _New_Commit_Uri),
                     _),

    once(ask(Descriptor1,
             (   t(a,b,c),
                 not(removal(d,e,f))))).

test(apply_schema_only_commit_keeps_instance,
     [setup((setup_temp_store(State),
             create_db_without_schema("admin", "testdb1"),
             create_db_without_schema("admin", "testdb2")
            )),
      cleanup(teardown_temp_store(State))
     ]) :-
    % Them-commit touched only the schema graph and has no instance
    % layer (e.g. a schema write on a db whose instance graph is
    % unborn). Applying it must carry our instance layer forward —
    % not leave the new commit without an instance link.
    resolve_absolute_string_descriptor("admin/testdb1", Descriptor1),
    resolve_absolute_string_descriptor("admin/testdb2", Descriptor2),

    create_context(Descriptor1, commit_info{author: "me", message: "commit a"}, Context1),
    with_transaction(Context1,
                     ask(Context1, insert(a,b,c)),
                     _),

    create_context(Descriptor2, commit_info{author: "me", message: "schema commit"}, Context2),
    with_transaction(Context2,
                     insert_schema_document(Context2,
                                            _{ '@id' : "X",
                                               '@type' : "Class" }),
                     _),

    create_context(Descriptor1.repository_descriptor, Context3),
    create_context(Descriptor2.repository_descriptor, Context4),

    branch_head_commit(Context4, "main", Schema_Commit_Uri),

    with_transaction(Context3,
                     apply_commit_on_branch(Context3, Context4, "main", Schema_Commit_Uri,
                                            "rebaser",
                                            12345,
                                            _New_Commit_Id,
                                            New_Commit_Uri),
                     _),

    once(layer_uri_for_commit(Descriptor1.repository_descriptor, New_Commit_Uri, instance, _)),
    once(ask(Descriptor1, t(a,b,c))).

:- end_tests(commit_application).

most_recent_common_ancestor(Repo1_Context, Repo2_Context, Commit1_Id, Commit2_Id, Common_Commit_Id_Option, Commit1_Path, Commit2_Path) :-
    commit_is_initial(Repo1_Context, Commit1_Id),
    commit_is_initial(Repo2_Context, Commit2_Id),
    !,
    Common_Commit_Id_Option = none,
    % Commit1_Id is an initial commit.
    Commit1_Path = [],
    % Commit2_Id is an initial commit.
    Commit2_Path = [].
most_recent_common_ancestor(Repo1_Context, Repo2_Context, Commit1_Id, Commit2_Id, Common_Commit_Id_Option, Commit1_Path, Commit2_Path) :-
    commit_is_initial(Repo1_Context, Commit1_Id),
    !,
    Common_Commit_Id_Option = none,
    % Commit1_Id is an initial commit.
    Commit1_Path = [],
    % Commit2_Id is not an initial commit.
    commit_id_uri(Repo2_Context, Commit2_Id, Commit2_Uri),
    commit_uri_to_history_commit_ids(Repo2_Context, Commit2_Uri, Commit2_Path).
most_recent_common_ancestor(Repo1_Context, Repo2_Context, Commit1_Id, Commit2_Id, Common_Commit_Id_Option, Commit1_Path, Commit2_Path) :-
    commit_is_initial(Repo2_Context, Commit2_Id),
    !,
    Common_Commit_Id_Option = none,
    % Commit1_Id is not an initial commit.
    commit_id_uri(Repo1_Context, Commit1_Id, Commit1_Uri),
    commit_uri_to_history_commit_ids(Repo1_Context, Commit1_Uri, Commit1_Path),
    % Commit2_Id is an initial commit.
    Commit2_Path = [].
most_recent_common_ancestor(Repo1_Context, Repo2_Context, Commit1_Id, Commit2_Id, Common_Commit_Id_Option, Commit1_Path, Commit2_Path) :-
    % Commit1_Id and Commit2_Id are not initial commits.
    commit_id_uri(Repo1_Context, Commit1_Id, Commit1_Uri),
    commit_id_uri(Repo2_Context, Commit2_Id, Commit2_Uri),
    commit_uri_to_timestamp(Repo1_Context, Commit1_Uri, Timestamp1),
    commit_uri_to_timestamp(Repo2_Context, Commit2_Uri, Timestamp2),
    commit_id_string(Commit1_Id, Commit1_Id_String),
    commit_id_string(Commit2_Id, Commit2_Id_String),
    empty_assoc(Seen1),
    empty_assoc(Seen2),
    zip_commit_chains(Repo1_Context, Commit1_Uri, Commit1_Id_String, Timestamp1, Seen1,
                      Repo2_Context, Commit2_Uri, Commit2_Id_String, Timestamp2, Seen2,
                      Common_Commit_Id),
    Common_Commit_Id_Option = some(Common_Commit_Id),
    commit_path_to_ancestor(Repo1_Context, Commit1_Uri, Common_Commit_Id, [],
                          Commit1_Path),
    commit_path_to_ancestor(Repo2_Context, Commit2_Uri, Common_Commit_Id, [],
                          Commit2_Path).

%% zip_descend(+Context, +Commit_Uri, -Parent_Uri, -Parent_Id, -Parent_Ts)
zip_descend(Context, Commit_Uri, Parent_Uri, Parent_Id, Parent_Ts) :-
    once(ask(Context,
             (   t(Commit_Uri, parent, Parent_Uri),
                 t(Parent_Uri, identifier, Parent_Id^^xsd:string),
                 t(Parent_Uri, timestamp, Parent_Ts^^xsd:decimal)))).

%% zip_commit_chains(+R1, +U1, +Id1, +T1, +Seen1,
%%                   +R2, +U2, +Id2, +T2, +Seen2,
%%                   -Common_Id)
%
%  Two-pointer walk toward genesis, descending the side with the newer
%  candidate. Timestamps only choose which side moves: a candidate that
%  equals the other candidate or that the other side has already visited is
%  the most recent common ancestor, so a timestamp tie or an unordered pair
%  can overshoot a side but cannot skip the ancestor. A side that cannot
%  descend — its candidate has no parent — yields to the other side.
zip_commit_chains(_R1, _U1, Id1, _T1, Seen1,
                  _R2, _U2, Id2, _T2, Seen2,
                  Common_Id) :-
    (   Id1 = Id2
    ->  Common_Id = Id1
    ;   get_assoc(Id1, Seen2, _)
    ->  Common_Id = Id1
    ;   get_assoc(Id2, Seen1, _)
    ->  Common_Id = Id2
    ),
    !.
zip_commit_chains(R1, U1, Id1, T1, Seen1,
                  R2, U2, Id2, T2, Seen2,
                  Common_Id) :-
    (   T1 >= T2,
        zip_descend(R1, U1, PU1, PId1, PT1)
    ->  put_assoc(Id1, Seen1, true, Seen1_N),
        zip_commit_chains(R1, PU1, PId1, PT1, Seen1_N,
                          R2, U2, Id2, T2, Seen2,
                          Common_Id)
    ;   zip_descend(R2, U2, PU2, PId2, PT2),
        put_assoc(Id2, Seen2, true, Seen2_N),
        zip_commit_chains(R1, U1, Id1, T1, Seen1,
                          R2, PU2, PId2, PT2, Seen2_N,
                          Common_Id)
    ).

%% commit_path_to_ancestor(+Context, +Uri, +Ancestor_Id, +Acc, -Path)
%
%  Commit identifiers strictly above Ancestor_Id on Uri's parent chain,
%  oldest first: each visited commit is prepended before descending.
commit_path_to_ancestor(Context, Uri, Ancestor_Id, Acc, Path) :-
    commit_id_uri(Context, Id, Uri),
    (   Id = Ancestor_Id
    ->  Path = Acc
    ;   commit_uri_to_parent_uri(Context, Uri, Parent_Uri),
        commit_path_to_ancestor(Context, Parent_Uri, Ancestor_Id, [Id|Acc],
                                Path)
    ).

:- begin_tests(common_ancestor).
:- use_module(core(util/test_utils)).
:- use_module(core(query)).
:- use_module(core(api)).
:- use_module(database).
test(common_ancestor_after_branch_and_some_commits,
     [setup((setup_temp_store(State),
             create_db_without_schema("admin", "testdb")
            )),
      cleanup(teardown_temp_store(State))
     ]) :-

    Origin_Path = "admin/testdb",
    resolve_absolute_string_descriptor(Origin_Path, Descriptor),
    create_context(Descriptor, commit_info{author:"test",message: "commit a"}, Commit_A_Context),
    with_transaction(Commit_A_Context,
                     ask(Commit_A_Context,
                         insert(a,b,c)),
                     _),
    create_context(Descriptor, commit_info{author:"test",message: "commit b"}, Commit_B_Context),
    with_transaction(Commit_B_Context,
                     ask(Commit_B_Context,
                         insert(d,e,f)),
                     _),

    super_user_authority(Auth),
    Destination_Path = "admin/testdb/local/branch/second",
    branch_create(system_descriptor{}, Auth, Destination_Path, branch(Origin_Path), _),

    create_context(Descriptor, commit_info{author:"test",message: "commit c"}, Commit_C_Context),
    with_transaction(Commit_C_Context,
                     ask(Commit_C_Context,
                         insert(g,h,i)),
                     _),
    create_context(Descriptor, commit_info{author:"test",message: "commit d"}, Commit_D_Context),
    with_transaction(Commit_D_Context,
                     ask(Commit_D_Context,
                         insert(k,l,m)),
                     _),

    resolve_absolute_string_descriptor("admin/testdb/local/branch/second", Second_Descriptor),
    create_context(Second_Descriptor, commit_info{author:"test",message: "commit e"}, Commit_E_Context),
    with_transaction(Commit_E_Context,
                     ask(Commit_E_Context,
                         insert(n,o,p)),
                     _),
    create_context(Second_Descriptor, commit_info{author:"test",message: "commit f"}, Commit_F_Context),
    with_transaction(Commit_F_Context,
                     ask(Commit_F_Context,
                         insert(q,r,s)),
                     _),

    Repo_Descriptor = Descriptor.repository_descriptor,
    create_context(Repo_Descriptor, Repo_Context),

    branch_head_commit(Repo_Context, "main", Head1_Commit_Uri),
    commit_id_uri(Repo_Context, Head1_Commit_Id, Head1_Commit_Uri),
    branch_head_commit(Repo_Context, "second", Head2_Commit_Uri),
    commit_id_uri(Repo_Context, Head2_Commit_Id, Head2_Commit_Uri),

    most_recent_common_ancestor(Repo_Context, Repo_Context, Head1_Commit_Id, Head2_Commit_Id, Common_Commit_Id_Option, Branch1_Path, Branch2_Path),
    Common_Commit_Id_Option = some(Common_Commit_Id),
    Repo_Descriptor = Descriptor.repository_descriptor,
    commit_id_to_metadata(Repo_Descriptor, Common_Commit_Id, _, "commit b", _),

    Branch1_Path = [CommitC_Id, CommitD_Id],
    Branch2_Path = [CommitE_Id, CommitF_Id],
    commit_id_to_metadata(Repo_Descriptor, CommitC_Id, _, "commit c", _),
    commit_id_to_metadata(Repo_Descriptor, CommitD_Id, _, "commit d", _),
    commit_id_to_metadata(Repo_Descriptor, CommitE_Id, _, "commit e", _),
    commit_id_to_metadata(Repo_Descriptor, CommitF_Id, _, "commit f", _).

test(common_ancestor_asymmetric_depth,
     [setup((setup_temp_store(State),
             create_db_without_schema("admin", "testdb")
            )),
      cleanup(teardown_temp_store(State))
     ]) :-
    % main: a -> b -> c -> d -> e   (three commits past the fork)
    % second forked at b: f         (one commit)
    Origin_Path = "admin/testdb",
    resolve_absolute_string_descriptor(Origin_Path, Descriptor),
    forall(member(Message-Triple,
                  ["commit a"-insert(a,b,c), "commit b"-insert(d,e,f)]),
           (   create_context(Descriptor,
                              commit_info{author:"test",message:Message},
                              Ctx),
               with_transaction(Ctx, ask(Ctx, Triple), _))),

    super_user_authority(Auth),
    Destination_Path = "admin/testdb/local/branch/second",
    branch_create(system_descriptor{}, Auth, Destination_Path,
                  branch(Origin_Path), _),

    forall(member(Message-Triple,
                  ["commit c"-insert(g,h,i), "commit d"-insert(k,l,m),
                   "commit e"-insert(u,v,w)]),
           (   create_context(Descriptor,
                              commit_info{author:"test",message:Message},
                              Ctx),
               with_transaction(Ctx, ask(Ctx, Triple), _))),

    resolve_absolute_string_descriptor(Destination_Path, Second_Descriptor),
    create_context(Second_Descriptor,
                   commit_info{author:"test",message:"commit f"},
                   Commit_F_Context),
    with_transaction(Commit_F_Context,
                     ask(Commit_F_Context, insert(n,o,p)), _),

    Repo_Descriptor = Descriptor.repository_descriptor,
    create_context(Repo_Descriptor, Repo_Context),

    branch_head_commit(Repo_Context, "main", Head1_Commit_Uri),
    commit_id_uri(Repo_Context, Head1_Commit_Id, Head1_Commit_Uri),
    branch_head_commit(Repo_Context, "second", Head2_Commit_Uri),
    commit_id_uri(Repo_Context, Head2_Commit_Id, Head2_Commit_Uri),

    most_recent_common_ancestor(Repo_Context, Repo_Context,
                                Head1_Commit_Id, Head2_Commit_Id,
                                Common_Commit_Id_Option,
                                Branch1_Path, Branch2_Path),
    Common_Commit_Id_Option = some(Common_Commit_Id),
    commit_id_to_metadata(Repo_Descriptor, Common_Commit_Id, _,
                          "commit b", _),

    % Paths run oldest-to-newest away from the base on both sides.
    Branch1_Path = [CommitC_Id, CommitD_Id, CommitE_Id],
    Branch2_Path = [CommitF_Id],
    commit_id_to_metadata(Repo_Descriptor, CommitC_Id, _, "commit c", _),
    commit_id_to_metadata(Repo_Descriptor, CommitD_Id, _, "commit d", _),
    commit_id_to_metadata(Repo_Descriptor, CommitE_Id, _, "commit e", _),
    commit_id_to_metadata(Repo_Descriptor, CommitF_Id, _, "commit f", _).

:- end_tests(common_ancestor).

commit_uri_is_valid(Context, Commit_Uri) :-
    once(ask(Context,
             t(Commit_Uri, rdf:type, '@schema':'ValidCommit'))).

commit_is_valid(Context, Commit_Id) :-
    commit_id_uri(Context, Commit_Id, Commit_Uri),
    commit_uri_is_valid(Context, Commit_Uri).

commit_uri_is_initial(Context, Commit_Uri) :-
    once(ask(Context,
             t(Commit_Uri, rdf:type, '@schema':'InitialCommit'))).

commit_is_initial(Context, Commit_Id) :-
    commit_id_uri(Context, Commit_Id, Commit_Uri),
    commit_uri_is_initial(Context, Commit_Uri).

invalidate_commit(Context, Commit_Id) :-
    (   commit_is_valid(Context, Commit_Id)
    ->  commit_id_uri(Context, Commit_Id, Commit_Uri),
        once(ask(Context,
                 (   delete(Commit_Uri, rdf:type, '@schema':'ValidCommit'),
                     insert(Commit_Uri, rdf:type, '@schema':'InvalidCommit'))))
    ;   true).

commit_uri_to_history_commit_uris_(_, _, _, 0, []).
commit_uri_to_history_commit_uris_(Context, Commit_Uri, Start, Count, History_Commit_Uris) :-
    (   commit_uri_to_parent_uri(Context, Commit_Uri, Parent_Uri)
    ->  Next_Start is Start - 1,
        (   Start =< 0
        ->  Next_Count is Count - 1
        ;   Next_Count is Count
        ),
        commit_uri_to_history_commit_uris_(Context, Parent_Uri, Next_Start, Next_Count,
                                           Next_History_Commit_Uris),
        (   Start =< 0
        ->  History_Commit_Uris = [Commit_Uri|Next_History_Commit_Uris]
        ;   History_Commit_Uris = Next_History_Commit_Uris)
    ;   Start =< 0
    ->  History_Commit_Uris = [Commit_Uri]
    ;   History_Commit_Uris = []).

commit_uri_to_history_commit_uris(Context, Commit_Uri, History_Commit_Uris) :-
    commit_uri_to_history_commit_uris(Context, Commit_Uri, History_Commit_Uris, []).

commit_uri_to_history_commit_uris(Context, Commit_Uri, History_Commit_Uris, Options) :-
    option(start(Start), Options, 0),
    option(count(Count), Options, -1),
    commit_uri_to_history_commit_uris_(Context, Commit_Uri, Start, Count, Reversed_History_Commit_Uris),
    reverse(Reversed_History_Commit_Uris, History_Commit_Uris).

commit_uris_on_branch(_, _, [], []) :- !.
commit_uris_on_branch(Askable, Branch_Name, Candidate_Uris, Scoped_Uris) :-
    sort(Candidate_Uris, Unique_Candidate_Uris),
    (   branch_head_commit(Askable, Branch_Name, Head_Uri)
    ->  length(Unique_Candidate_Uris, Remaining),
        empty_assoc(Candidate_Set_0),
        foldl([Commit_Uri, Set_In, Set_Out]>>put_assoc(Commit_Uri, Set_In, true, Set_Out),
              Unique_Candidate_Uris, Candidate_Set_0, Candidate_Set),
        commit_uris_on_branch_walk(Askable, Head_Uri, Candidate_Set, Remaining, [], Found),
        sort(Found, Scoped_Uris)
    ;   Scoped_Uris = []).

commit_uris_on_branch_walk(_, _, _, 0, Found, Found) :- !.
commit_uris_on_branch_walk(Askable, Commit_Uri, Candidate_Set, Remaining0, Found0, Found) :-
    (   get_assoc(Commit_Uri, Candidate_Set, _)
    ->  Remaining1 is Remaining0 - 1,
        Found1 = [Commit_Uri|Found0]
    ;   Remaining1 = Remaining0,
        Found1 = Found0
    ),
    (   Remaining1 =:= 0
    ->  Found = Found1
    ;   commit_uri_to_parent_uri(Askable, Commit_Uri, Parent_Uri)
    ->  commit_uris_on_branch_walk(Askable, Parent_Uri, Candidate_Set, Remaining1, Found1, Found)
    ;   Found = Found1
    ).

commit_uri_to_history_commit_ids_(Context, Commit_Uri, [Commit_Id|History_Commit_Ids]) :-
    commit_id_uri(Context, Commit_Id, Commit_Uri),
    (   commit_uri_to_parent_uri(Context, Commit_Uri, Parent_Uri)
    ->  commit_uri_to_history_commit_ids_(Context, Parent_Uri, History_Commit_Ids)
    ;   History_Commit_Ids = []).

commit_uri_to_history_commit_ids(Context, Commit_Uri, History_Commit_Ids) :-
    commit_uri_to_history_commit_ids_(Context, Commit_Uri, Reversed_History_Commit_Ids),
    reverse(Reversed_History_Commit_Ids, History_Commit_Ids).

schema_change_for_commit(Context, Commit_Id, Change) :-
    commit_id_uri(Context, Commit_Id, Commit_Uri),
    (   ask(Context,
            t(Commit_Uri, migration, Migration_String^^xsd:string))
    ->  atom_json_dict(Migration_String, Migration, [default_tag(json)]),
        Change = migration(Migration)
    ;   layer_uri_for_commit(Context, Commit_Uri, schema, Schema_Uri),
        commit_uri_to_parent_uri(Context, Commit_Uri, Parent_Uri),
        layer_uri_for_commit(Context, Parent_Uri, schema, Schema_Uri)
    ->  Change = no_change
    ;   Change = no_migration).

:- begin_tests(commit_history).
:- use_module(core(util/test_utils)).
:- use_module(core(query)).
:- use_module(core(api)).
:- use_module(database).
test(commit_history_ids,
     [setup((setup_temp_store(State),
             create_db_without_schema("admin", "testdb")
            )),
      cleanup(teardown_temp_store(State))
     ]) :-
    resolve_absolute_string_descriptor("admin/testdb", Descriptor),
    create_context(Descriptor, commit_info{author:"test",message: "commit a"}, Commit_A_Context),
    with_transaction(Commit_A_Context,
                     ask(Commit_A_Context,
                         insert(a,b,c)),
                     _),
    create_context(Descriptor, commit_info{author:"test",message: "commit b"}, Commit_B_Context),
    with_transaction(Commit_B_Context,
                     ask(Commit_B_Context,
                         insert(d,e,f)),
                     _),

    Repository_Descriptor = Descriptor.repository_descriptor,

    branch_head_commit(Repository_Descriptor,
                       "main",
                       Commit_Uri),
    commit_uri_to_history_commit_ids(Repository_Descriptor, Commit_Uri, [Commit_A_Id, Commit_B_Id]),

    commit_id_to_metadata(Repository_Descriptor, Commit_A_Id, _, "commit a", _),
    commit_id_to_metadata(Repository_Descriptor, Commit_B_Id, _, "commit b", _),

    true.
test(commit_history_uris,
     [setup((setup_temp_store(State),
             create_db_without_schema("admin", "testdb")
            )),
      cleanup(teardown_temp_store(State))
     ]) :-
    resolve_absolute_string_descriptor("admin/testdb", Descriptor),
    create_context(Descriptor, commit_info{author:"test",message: "commit a"}, Commit_A_Context),
    with_transaction(Commit_A_Context,
                     ask(Commit_A_Context,
                         insert(a,b,c)),
                     _),

    create_context(Descriptor, commit_info{author:"test",message: "commit b"}, Commit_B_Context),
    with_transaction(Commit_B_Context,
                     ask(Commit_B_Context,
                         insert(d,e,f)),
                     _),

    Repository_Descriptor = Descriptor.repository_descriptor,

    branch_head_commit(Repository_Descriptor,
                       "main",
                       Commit_Uri),

    commit_uri_to_history_commit_uris(Repository_Descriptor, Commit_Uri, [Commit_A_Uri, Commit_B_Uri]),

    commit_uri_to_metadata(Repository_Descriptor, Commit_A_Uri, _, "commit a", _),
    commit_uri_to_metadata(Repository_Descriptor, Commit_B_Uri, _, "commit b", _),

    true.

test(commit_uris_on_branch_filters_other_branches,
     [setup((setup_temp_store(State),
             create_db_without_schema("admin", "testdb")
            )),
      cleanup(teardown_temp_store(State))
     ]) :-
    resolve_absolute_string_descriptor("admin/testdb", Descriptor),
    create_context(Descriptor, commit_info{author:"test",message: "commit a"}, Commit_A_Context),
    with_transaction(Commit_A_Context,
                     ask(Commit_A_Context,
                         insert(a,b,c)),
                     _),

    super_user_authority(Auth),
    branch_create(system_descriptor{}, Auth,
                  "admin/testdb/local/branch/second",
                  branch("admin/testdb"), _),
    resolve_absolute_string_descriptor("admin/testdb/local/branch/second", Second_Descriptor),
    create_context(Second_Descriptor, commit_info{author:"test",message: "commit b"}, Commit_B_Context),
    with_transaction(Commit_B_Context,
                     ask(Commit_B_Context,
                         insert(d,e,f)),
                     _),

    create_context(Descriptor, commit_info{author:"test",message: "commit c"}, Commit_C_Context),
    with_transaction(Commit_C_Context,
                     ask(Commit_C_Context,
                         insert(g,h,i)),
                     _),

    Repository_Descriptor = Descriptor.repository_descriptor,
    branch_head_commit(Repository_Descriptor, "main", Commit_C_Uri),
    branch_head_commit(Repository_Descriptor, "second", Commit_B_Uri),
    commit_uri_to_parent_uri(Repository_Descriptor, Commit_C_Uri, Commit_A_Uri),

    Candidates = [Commit_A_Uri, Commit_B_Uri, Commit_C_Uri],
    commit_uris_on_branch(Repository_Descriptor, "main", Candidates, Main_Scoped),
    commit_uris_on_branch(Repository_Descriptor, "second", Candidates, Second_Scoped),
    sort([Commit_A_Uri, Commit_C_Uri], Main_Expected),
    sort([Commit_A_Uri, Commit_B_Uri], Second_Expected),
    Main_Scoped = Main_Expected,
    Second_Scoped = Second_Expected.

:- end_tests(commit_history).
