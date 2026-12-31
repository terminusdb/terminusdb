:- module('document/instance', [
              refute_instance/2,
              refute_instance_schema/3,
              refute_migration/3,
              refute_existing_object_keys/3,
              refute_referential_integrity/2,
              is_instance/3,
              is_instance_class/3,
              instance_of/3,
              schema_layer/2
          ]).

/*
 * Introconversion between JSON-LD and a schema language.
 *
 */

% performance
:- use_module(library(apply)).
:- use_module(library(yall)).
:- use_module(library(apply_macros)).

:- use_module(core(util)).
:- use_module(core(util/xsd_parser)).
:- use_module(core(triple)).
:- use_module(core(query)).
:- use_module(library(terminus_store)).
:- use_module(core(transaction)).
:- use_module(json_rdf).

:- use_module(schema).

:- use_module(library(json)).
:- use_module(library(aggregate)).
:- use_module(library(assoc)).
:- use_module(library(lists)).
:- use_module(library(dicts)).
:- use_module(library(pairs)).
:- use_module(library(solution_sequences)).
:- use_module(library(uri), [uri_components/2]).

is_rdf_list_(_Instance, Type) :-
    global_prefix_expand(rdf:nil, Type),
    !.
is_rdf_list_(Instance, Type) :-
    xrdf(Instance, Type, rdf:first, _Car),
    xrdf(Instance, Type, rdf:rest, Cdr),
    is_rdf_list_(Instance, Cdr).

is_rdf_list(Validation_Object, Type) :-
    database_instance(Validation_Object, Instance),
    is_rdf_list_(Instance, Type).

is_instance(_Validation_Object, Literal, T) :-
    nonvar(Literal),
    Literal = _^^S,
    basetype_subsumption_of(S,T),
    !.
is_instance(_Validation_Object, Literal, T) :-
    nonvar(Literal),
    Literal = _@_,
    global_prefix_expand(rdf:langString,S),
    basetype_subsumption_of(S,T),
    !.
is_instance(_, Literal, _) :-
    nonvar(Literal),
    (   Literal = _^^_
    ;   Literal = _@_),
    !,
    fail.
% NOTE: Need a clause here for enumerated types!
is_instance(Validation_Object, X, C) :-
    ground(C),
    is_enum(Validation_Object, C),
    !,
    % This would be faster with set or even array!
    % probably also faster to use the database!
    database_schema(Validation_Object, Schema),
    xrdf(Schema, C, sys:value, Cons),
    graph_member_list(Schema, X, Cons).
is_instance(Validation_Object, X, C) :-
    is_instance_class(Validation_Object, X, C).

is_instance_class(Validation_Object, X, C) :-
    nonvar(X),
    ground(C),
    !,
    database_instance(Validation_Object, Instance),
    is_simple_class(Validation_Object, C),
    class_subsumed(Validation_Object, Class, C),
    xrdf(Instance, X, rdf:type, Class).
is_instance_class(Validation_Object, X, C) :-
    database_instance(Validation_Object, Instance),
    xrdf(Instance, X, rdf:type, Class),
    is_simple_class(Validation_Object, Class),
    class_subsumed(Validation_Object, Class,C).


instance_of(Validation_Object, X, C) :-
    database_instance(Validation_Object, Instance),
    xrdf(Instance, X,rdf:type,C).

foreign_instance_of(Validation_Object, X, C) :-
    database_instance(Validation_Object, Instance),
    xrdf(Instance, X,sys:foreign_type,C).

array_object(Validation_Object, S,I,O) :-
    database_instance(Validation_Object, Instance),
    xrdf(Instance, S,rdf:type,sys:'Array_Object'),
    % cardinality one
    findall(t(S,index,I),
            xrdf(Instance, S,sys:index,I),
            [t(S,index,I)]),
    % cardinality one
    findall(t(S,object,O),
            xrdf(Instance, S,sys:object,O),
            [t(S,object,O)]).

member_list(Validation_Object, O, L) :-
    database_instance(Validation_Object, Instance),
    graph_member_list(Instance, O, L).

member_array(Validation_Object, O, A) :-
    database_instance(Validation_Object, Instance),
    graph_member_array(Instance, O, A).

card_count(Validation_Object,S_Id,P_Id,N) :-
    % choose as existential anything free
    instance_layer(Validation_Object, Layer),
    (   integer(S_Id),
        integer(P_Id)
    ->  sp_card(Layer,S_Id,P_Id,N)
    % If no triples, or either P or S is missing from the dictionary then it is empty.
    ;   N = 0
    ).

test_cardinality_not_one(Validation_Object, Class, S, P, Witness) :-
    \+ card_count(Validation_Object, S,P,1),
    instance_layer(Validation_Object, Layer),
    terminus_store:subject_id(Layer, Subject_String, S),
    (   atom(P)
    ->  P = Predicate
    ;   terminus_store:predicate_id(Layer, Predicate_String, P),
        atom_string(Predicate, Predicate_String)
    ),
    atom_string(Subject, Subject_String),
    Witness = witness{ '@type': instance_not_cardinality_one,
                       instance: Subject,
                       class: Class,
                       predicate: Predicate
                     }.

refute_cardinality_(unit,Validation_Object,S,P,Witness) :-
    global_prefix_expand(sys:'Unit', Sys_Unit),
    test_cardinality_not_one(Validation_Object, Sys_Unit, S, P, Witness).

refute_cardinality_(class(C),Validation_Object,S,P,Witness) :-
    test_cardinality_not_one(Validation_Object, C, S, P, Witness).
refute_cardinality_(base_class(C),Validation_Object,S,P,Witness) :-
    test_cardinality_not_one(Validation_Object, C, S, P, Witness).
refute_cardinality_(enum(C,_),Validation_Object, S,P,Witness) :-
    test_cardinality_not_one(Validation_Object, C, S, P, Witness).
refute_cardinality_(tagged_union(C,_),Validation_Object,S,P,Witness) :-
    test_cardinality_not_one(Validation_Object, C, S, P, Witness).
refute_cardinality_(not_tagged_union(C,_),Validation_Object,S,P,Witness) :-
    \+ card_count(Validation_Object,S,P,0),
    instance_layer(Validation_Object, Layer),
    terminus_store:subject_id(Layer, Subject_String, S),
    atom_string(Subject, Subject_String),
    (   atom(P)
    ->  P = Predicate
    ;   terminus_store:predicate_id(Layer, Predicate_String, P),
        atom_string(Predicate, Predicate_String)
    ),
    Witness = witness{ '@type': forbidden_oneof_property_present,
                       instance: Subject,
                       class: C,
                       predicate: Predicate
                     }.
refute_cardinality_(set(_C),_Validation_Object,_S,_P,_Witness) :-
    % no bad cardinality possible for unconstrained set
    fail.
refute_cardinality_(set(C,N,M),Validation_Object,S,P,Witness) :-
    refute_bounded_cardinality(C,N,M,Validation_Object,S,P,Witness).
refute_cardinality_(array(_C,_D),_Validation_Object,_S,_P,_Witness) :-
    % a property whose value is an array
    % No bad cardinality possible - absence means empty array
    % But we should check the cardinality of elements!
    fail.
refute_cardinality_(array,Validation_Object,S,P,Witness) :-
    % a property inside an array element
    \+ card_count(Validation_Object,S,P,1),
    instance_layer(Validation_Object, Layer),
    terminus_store:subject_id(Layer, Subject_String, S),
    atom_string(Subject, Subject_String),
    (   atom(P)
    ->  P = Predicate
    ;   terminus_store:predicate_id(Layer, Predicate_String, P),
        atom_string(Predicate, Predicate_String)
    ),
    Witness = witness{ '@type': array_predicate_not_cardinality_one,
                       instance: Subject,
                       predicate: Predicate
                     }.
refute_cardinality_(list(C),Validation_Object,S,P,Witness) :-
    % a property whose value is a list
    \+ card_count(Validation_Object,S,P,1),
    refute_list_cardinality_witness(C, Validation_Object, S, P, Witness).

refute_cardinality_(list,Validation_Object,S,P,Witness) :-
    % a property inside a list cell
    \+ card_count(Validation_Object,S,P,1),
    instance_layer(Validation_Object, Layer),
    terminus_store:subject_id(Layer, Subject_String, S),
    atom_string(Subject, Subject_String),
    (   atom(P)
    ->  P = Predicate
    ;   terminus_store:predicate_id(Layer, Predicate_String, P),
        atom_string(Predicate, Predicate_String)
    ),
    Witness = witness{ '@type': list_predicate_not_cardinality_one,
                       instance: Subject,
                       predicate: Predicate
                     }.
refute_cardinality_(optional(C),Validation_Object,S,P,Witness) :-
    card_count(Validation_Object,S,P,N),
    (   \+ memberchk(N, [0,1])
    ->  instance_layer(Validation_Object, Layer),
        terminus_store:subject_id(Layer, Subject_String, S),
        atom_string(Subject, Subject_String),
        (   atom(P)
        ->  P = Predicate
        ;   terminus_store:predicate_id(Layer, Predicate_String, P),
            atom_string(Predicate, Predicate_String)
        ),
        range_term_list(Validation_Object,Subject,Predicate,L),
        Witness = witness{ '@type': instance_has_wrong_cardinality,
                           class: C,
                           instance: Subject,
                           predicate: Predicate,
                           cardinality: N,
                           object_list: L
                         }
    ).
refute_cardinality_(cardinality(C,N,M),Validation_Object,S,P,Witness) :-
    refute_bounded_cardinality(C,N,M,Validation_Object,S,P,Witness).

refute_optional_list_cardinality(C,Validation_Object,S,P,Witness) :-
    card_count(Validation_Object,S,P,N),
    \+ memberchk(N, [0,1]),
    refute_list_cardinality_witness(C, Validation_Object, S, P, Witness).

refute_list_cardinality_witness(C, Validation_Object, S, P, Witness) :-
    instance_layer(Validation_Object, Layer),
    terminus_store:subject_id(Layer, Subject_String, S),
    atom_string(Subject, Subject_String),
    (   atom(P)
    ->  P = Predicate
    ;   terminus_store:predicate_id(Layer, Predicate_String, P),
        atom_string(Predicate, Predicate_String)
    ),
    Witness = witness{ '@type': instance_not_cardinality_one,
                       instance: Subject,
                       class: C,
                       predicate: Predicate
                     }.

refute_bounded_cardinality(C,N,M,Validation_Object,S,P,Witness) :-
    card_count(Validation_Object,S,P,Count),
    \+ (   N =< Count,
           Count =< M
       ),
    instance_layer(Validation_Object, Layer),
    terminus_store:subject_id(Layer, Subject, S),
    (   atom(P)
    ->  P = Predicate
    ;   terminus_store:predicate_id(Layer, Predicate_String, P),
        atom_string(Predicate, Predicate_String)
    ),
    range_term_list(Validation_Object,Subject,Predicate,L),
    Witness = witness{ '@type': instance_has_wrong_cardinality,
                       class: C,
                       instance: Subject,
                       object_list: L,
                       predicate: Predicate,
                       cardinality: Count
                     }.

internal_simple_json(X^^_, X) :-
    (   string(X)
    ;   atom(X)
    ;   number(X)
    ),
    !.
internal_simple_json(X, X) :-
    atom(X),
    !.
internal_simple_json(D^^T, X) :-
    typecast(D^^T, 'http://www.w3.org/2001/XMLSchema#string', X).

range_term_list(Validation_Object, S, P, L) :-
    database_instance(Validation_Object, Instance),
    findall(J,
            (   xrdf(Instance, S,P,O),
                internal_simple_json(O, J)
            ),
            L).

refute_cardinality(Validation_Object,S_Id,P_Id,C,Witness) :-
    database_schema(Validation_Object, Schema),
    refute_cardinality(Schema,Validation_Object,S_Id,P_Id,C,Witness).

refute_cardinality(_Schema,Validation_Object,S_Id,P_Id,C,Witness) :-
    is_array_type(C),
    !,
    refute_cardinality_(array, Validation_Object, S_Id, P_Id, Witness).
refute_cardinality(_Schema,Validation_Object,S_Id,P_Id,C,Witness) :-
    is_list_type(C),
    !,
    refute_cardinality_(list, Validation_Object, S_Id, P_Id, Witness).
refute_cardinality(Schema,Validation_Object,S_Id,P_Id,C,Witness) :-
    (   schema_oneof_descriptor(Schema, C, tagged_union(TU,TC))
    ;   schema_subclass_of(Schema, C, Super),
        schema_oneof_descriptor(Schema, Super, tagged_union(TU,TC))
    ),
    instance_layer(Validation_Object, Layer),
    (   integer(P_Id)
    ->  terminus_store:predicate_id(Layer, Predicate, P_Id)
    ;   Predicate = P_Id
    ),
    schema_class_predicate_type(Schema,C,Predicate,_),
    atom_string(P,Predicate),
    dict_keys(TC,Keys),
    member(P,Keys),
    !,
    (   refute_cardinality_(tagged_union(TU,TC),Validation_Object,S_Id,P_Id,Witness)
    ;   member(Q,Keys),
        % If it isn't in the dictionary, it isn't in the object and we're done...
        terminus_store:predicate_id(Layer, Q, Q_Id),
        P_Id \= Q_Id,
        refute_cardinality_(not_tagged_union(TU,TC),Validation_Object,S_Id,Q_Id,Witness)
    ).
refute_cardinality(Schema,Validation_Object,S_Id,P_Id,C,Witness) :-
    instance_layer(Validation_Object, Layer),
    (   integer(P_Id)
    ->  terminus_store:predicate_id(Layer, Predicate, P_Id)
    ;   Predicate = P_Id
    ),
    schema_class_predicate_conjunctive_type(Schema, C, Predicate, Desc),
    (   Desc = list(Element),
        \+ schema_property_is_mandatory(Schema, C, Predicate, true)
    ->  refute_optional_list_cardinality(Element,Validation_Object,S_Id,P_Id,Witness)
    ;   refute_cardinality_(Desc,Validation_Object,S_Id,P_Id,Witness)).

refute_cardinality_new(Schema,Validation_Object,S_Id,C,Witness) :-
    instance_layer(Validation_Object, Layer),
    schema_class_predicate_conjunctive_type(Schema, C, Predicate, _),
    (   terminus_store:predicate_id(Layer, Predicate, P_Id)
    ->  \+ terminus_store:id_triple_addition(Layer, S_Id, P_Id, _) % unchecking
    ;   P_Id = Predicate % doesn't exist in the dictionary
    ),
    refute_cardinality(Schema, Validation_Object, S_Id, P_Id, C, Witness).
refute_cardinality_new(Schema,Validation_Object,S_Id,C,Witness) :-
    instance_layer(Validation_Object, Layer),
    (   schema_oneof_descriptor(Schema, C, tagged_union(_TU,TC))
    ;   schema_subclass_of(Schema, C, Super),
        schema_oneof_descriptor(Schema, Super, tagged_union(_TU,TC))
    ),
    dict_keys(TC,Keys),
    (   member(Predicate,Keys),
        terminus_store:predicate_id(Layer, Predicate, P_Id),
        terminus_store:id_triple_addition(Layer, S_Id, P_Id, _)
    % We only need one right answer
    ->  fail
    ;   no_choice_witness(Layer, S_Id, C, Keys, Witness)
    ).

no_choice_witness(Layer, S_Id, C, Keys, Witness) :-
    terminus_store:subject_id(Layer, Subject, S_Id),
    Witness = witness{ '@type': no_choice_is_cardinality_one,
                       instance: Subject,
                       class: C,
                       choices: Keys
                     }.


refute_built_in_value(Validation_Object, rdf:type,O,Witness) :-
    refute_class(Validation_Object, O,Witness).
refute_built_in_value(_Validation_Object, rdfs:comment,O@L,Witness) :-
    \+ (string(O),
        atom(L)),
    format(atom(Atom), '~q@~q', [O,L]),
    Witness = witness{
                  '@type': comment_not_valid,
                  comment: Atom
              }.
refute_built_in_value(_Validation_Object, rdfs:label,O@L,Witness) :-
    \+ (string(O),
        atom(L)),
    format(atom(Atom), '~q@~q', [O,L]),
    Witness = witness{
                  '@type': comment_not_valid,
                  comment: Atom
              }.

subject_changed(Validation_Object, S_Id) :-
    instance_layer(Validation_Object, Layer),
    distinct(S_Id,(   terminus_store:id_triple_removal(Layer, S_Id,_,_)
                  ;   terminus_store:id_triple_addition(Layer, S_Id,_,_))).

subject_inserted(Validation_Object, S_Id) :-
    instance_layer(Validation_Object, Layer),
    terminus_store:id_triple_addition(Layer, S_Id,_,_),
    \+ terminus_store:id_triple_removal(Layer, S_Id,_,_),
    !.

subject_updated(Validation_Object, S_Id) :-
    instance_layer(Validation_Object, Layer),
    distinct(S_Id,(terminus_store:id_triple_removal(Layer, S_Id,_,_),
                   terminus_store:id_triple_addition(Layer, S_Id,_,_))).

subject_deleted(Validation_Object, S_Id) :-
    instance_layer(Validation_Object, Layer),
    global_prefix_expand(rdf:type, Rdf_Type),
    terminus_store:predicate_id(Layer, Rdf_Type, Rdf_Type_Id),
    terminus_store:id_triple_removal(Layer, S_Id, Rdf_Type_Id, _),
    % A type removal paired with a type addition is a retype, not a
    % deletion — leave it to refute_subject_type_change so the witness
    % names the actual change.
    \+ terminus_store:id_triple_addition(Layer, S_Id, Rdf_Type_Id, _).


subject_predicate_changed(Validation_Object, S_Id, P_Id) :-
    instance_layer(Validation_Object, Layer),
    distinct(S_Id-P_Id,(   terminus_store:id_triple_removal(Layer, S_Id, P_Id,_)
                       ;   terminus_store:id_triple_addition(Layer, S_Id ,P_Id,_))).

subject_predicate_updated(Validation_Object, S_Id, P_Id) :-
    instance_layer(Validation_Object, Layer),
    distinct(S_Id-P_Id,(terminus_store:id_triple_removal(Layer, S_Id, P_Id,_),
                        terminus_store:id_triple_addition(Layer, S_Id ,P_Id,_))).

refute_key(_Schema,Validation_Object, S_Id,P_Id,Class,Witness) :-
    key_descriptor(Validation_Object, Class, Desc),
    subject_predicate_updated(Validation_Object,S_Id,P_Id),
    instance_layer(Validation_Object, Layer),
    terminus_store:subject_id(Layer, Subject_String, S_Id),
    atom_string(Subject, Subject_String),
    terminus_store:predicate_id(Layer, Predicate_String, P_Id),
    atom_string(Predicate, Predicate_String),
    refute_key_(Desc,Subject,Predicate,Witness).

refute_key_(lexical(_,Fields),Subject,Predicate,Witness) :-
    member(Predicate,Fields),
    Witness = json{ '@type' : lexical_key_changed,
                    subject: Subject,
                    predicate: Predicate}.
refute_key_(value_hash(_),Subject,Predicate,Witness) :-
    Witness = json{ '@type' : value_key_changed,
                    subject: Subject,
                    predicate: Predicate}.
refute_key_(hash(_,Fields),Subject,Predicate,Witness) :-
    member(Predicate,Fields),
    Witness = json{ '@type' : hash_key_changed,
                    subject: Subject,
                    predicate: Predicate}.

instance_layer(Validation_Object, Layer) :-
    database_instance(Validation_Object, Instance),
    member(G, Instance),
    read_write_obj_reader(G, Layer).

schema_layer(Validation_Object, Layer) :-
    database_schema(Validation_Object, Schema),
    member(G, Schema),
    read_write_obj_reader(G, Layer).

refute_existing_object_keys(Validation_Object,Class,Witness) :-
    % this is just wrong
    key_descriptor(Validation_Object, Class, Desc),
    instance_layer(Validation_Object, Layer),
    global_prefix_expand(rdf:type, Rdf_Type),
    terminus_store:predicate_id(Layer, Rdf_Type, Rdf_Type_Id),
    terminus_store:object_id(Layer, node(Class), Class_Id),
    distinct(
        S_Id,
        terminus_store:id_triple(Layer, S_Id,Rdf_Type_Id,Class_Id)
    ),

    instance_layer(Validation_Object, Layer),
    terminus_store:subject_id(Layer, Subject_String, S_Id),

    memberchk(Desc, [lexical(_,_), hash(_,_), value_hash]),
    % A subdocument's @id is minted under its parent's path, so the
    % standalone node can never re-elaborate — check the root document.
    (   is_subdocument(Validation_Object, Class)
    ->  atom_string(Subject_Atom, Subject_String),
        root_document_uri(Validation_Object, Subject_Atom, Check_Uri)
    ;   Check_Uri = Subject_String),
    'document/json':get_document(Validation_Object, Check_Uri, Document),
    catch(
        'document/json':json_elaborate(Validation_Object, Document, _),
        error(submitted_id_does_not_match_generated_id(Submitted,Generated),_),
        Witness = json{ '@type' : key_change_invalid,
                        id: Submitted,
                        generated_id: Generated
                      }
    ),
    (   var(Witness)
    ->  fail
    ;   true).

%% root_document_uri(+DB, +Uri, -Root_Uri)
%% Follow back-links from a subdocument URI upward to its root document.
%% Mirrors document/migration's find_root_document — kept local because
%% migration already depends on this module, so importing would cycle.
%% A node with no parent (corrupt data) makes the caller fail instead of
%% elaborating a standalone subdocument, which always throws.
root_document_uri(DB, Uri, Root_Uri) :-
    root_document_uri_(DB, Uri, [Uri], Root_Uri).

root_document_uri_(DB, Uri, Visited, Root_Uri) :-
    database_instance(DB, Instance),
    xrdf(Instance, Parent, _P, Uri),
    Parent \= Uri,
    \+ memberchk(Parent, Visited),
    xrdf(Instance, Parent, rdf:type, Parent_Type),
    (   is_subdocument(DB, Parent_Type)
    ->  root_document_uri_(DB, Parent, [Parent|Visited], Root_Uri)
    ;   Root_Uri = Parent
    ).

refute_subject_deletion(Validation_Object, S_Id, Witness) :-
    subject_deleted(Validation_Object, S_Id),
    refute_subject_deletion_(Validation_Object, S_Id, Witness).

refute_subject_deletion_(Validation_Object, S_Id,Witness) :-
    instance_layer(Validation_Object, Layer),
    (   terminus_store:id_triple(Layer,S_Id,P_Id,O_Id),
        terminus_store:subject_id(Layer, Subject_String, S_Id),
        terminus_store:predicate_id(Layer, Predicate_String, P_Id),
        terminus_store:object_id(Layer, node(Object_String), O_Id),
        atom_string(Subject, Subject_String),
        atom_string(Predicate, Predicate_String),
        atom_string(Object, Object_String),
        Witness = json{ '@type' : entire_object_not_deleted,
                        subject : Subject,
                        predicate : Predicate,
                        object : Object }
    ;   terminus_store:id_triple(Layer,OS_Id,P_Id,S_Id),
        terminus_store:subject_id(Layer, Other_Subject_String, OS_Id),
        terminus_store:predicate_id(Layer, Predicate_String, P_Id),
        terminus_store:object_id(Layer, node(Subject_String), S_Id),
        atom_string(Other_Subject, Other_Subject_String),
        atom_string(Subject, Subject_String),
        atom_string(Predicate, Predicate_String),
        Witness = json{ '@type' : deleted_object_still_referenced,
                        subject : Other_Subject,
                        predicate : Predicate,
                        object : Subject }).

/* Retyping is legal inside a migration transaction: operations such as
 * RebaseIRIPrefix rewrite class IRIs in place and are preflighted
 * before they run. Outside a migration the refutation still holds. */
refute_subject_type_change(Validation_Object, _S_Id, _Witness) :-
    get_dict(inside_migration, Validation_Object, true),
    !,
    fail.
refute_subject_type_change(Validation_Object,S_Id,Witness) :-
    instance_layer(Validation_Object, Layer),

    global_prefix_expand(rdf:type,Rdf_Type),
    terminus_store:predicate_id(Layer,Rdf_Type, Rdf_Type_Id),
    terminus_store:id_triple_removal(Layer,S_Id,Rdf_Type_Id,Old_Type_Id),
    terminus_store:id_triple_addition(Layer,S_Id,Rdf_Type_Id,New_Type_Id),

    terminus_store:object_id(Layer,Old_Type_Id,node(Old_Type)),
    terminus_store:object_id(Layer,New_Type_Id,node(New_Type)),
    Witness = json{ '@type' : subject_type_has_changed,
                    old_type : Old_Type,
                    new_type : New_Type}.

refute_object_type(_Schema,_Validation_Object,Class,_,_,_) :-
    (   is_json_document_type(Class)
    ;   is_json_subdocument_type(Class)
    ),
    % Extremely weak checking here - we could check the form of
    % predicates, but this will be faster.
    !,
    fail.
refute_object_type(_Schema,Validation_Object,Class,S_Id,P_Id,Witness) :-
    is_array_type(Class),
    !,
    instance_layer(Validation_Object, Layer),
    terminus_store:predicate_id(Layer, Predicate_String, P_Id),
    atom_string(Predicate, Predicate_String),
    \+ (   global_prefix_expand(sys:index3, SYS_Index4),
           global_prefix_expand(sys:index3, SYS_Index3),
           global_prefix_expand(sys:index2, SYS_Index2),
           global_prefix_expand(sys:index, SYS_Index),
           global_prefix_expand(sys:value, SYS_Value),
           global_prefix_expand(rdf:type, RDF_Type),
           memberchk(Predicate, [SYS_Index4,
                                 SYS_Index3,
                                 SYS_Index2,
                                 SYS_Index,
                                 SYS_Value,
                                 RDF_Type])),
    terminus_store:subject_id(Layer, Subject, S_Id),
    Witness = json{ '@type' : invalid_array_type,
                    subject: Subject,
                    class: Class }.
refute_object_type(_Schema,Validation_Object,Class,S_Id,P_Id,Witness) :-
    is_list_type(Class),
    !,
    instance_layer(Validation_Object, Layer),
    terminus_store:predicate_id(Layer, Predicate_String, P_Id),
    atom_string(Predicate, Predicate_String),
    \+ (   global_prefix_expand(rdf:first, RDF_First),
           global_prefix_expand(rdf:rest, RDF_Rest),
           global_prefix_expand(rdf:type, RDF_Type),
           memberchk(Predicate, [RDF_First, RDF_Rest, RDF_Type])),
    terminus_store:subject_id(Layer, Subject, S_Id),
    Witness = json{ '@type' : invalid_list_type,
                    subject: Subject,
                    class: Class }.
refute_object_type(Schema,Validation_Object, Class,S_Id,P_Id,Witness) :-
    instance_layer(Validation_Object, Layer),
    terminus_store:predicate_id(Layer, Predicate_String, P_Id),
    atom_string(Predicate, Predicate_String),
    (   schema_class_predicate_type(Schema, Class, Predicate, _)
    ->  terminus_store:id_triple_addition(Layer,S_Id,P_Id,O_Id),
        terminus_store:object_id(Layer,O,O_Id),
        storage_object(O,Object),
        % A subclass can declare an inherited property again, with a narrower
        % range. A value must fit every declaration.
        schema_class_predicate_type(Schema, Class, Predicate, Type),
        (   refute_object_type_(Schema,Type,Validation_Object,Object,Unplaced)
        *-> true
        ;   % The first check has read every member of a list.
            Type \= list(_),
            refute_reference(Type,Validation_Object,Layer,O,Unplaced)
        ),
        terminus_store:subject_id(Layer, Subject_String, S_Id),
        placed_witness(Layer, Subject_String, Predicate, Unplaced, Witness)
    ;   terminus_store:id_triple(Layer,S_Id,P_Id,_),
        terminus_store:subject_id(Layer, Subject_String, S_Id),
        atom_string(Subject, Subject_String),
        Witness = json{ '@type' : invalid_predicate,
                        class: Class,
                        predicate: Predicate,
                        subject: Subject }
    ).

refute_object_type_(_Schema,enum(C,List),_Validation_Object,Object,Witness) :-
    \+ memberchk(Object, List),
    Witness = witness{ '@type' : instance_not_of_class,
                       class: C,
                       instance: Object }.
refute_object_type_(_Schema,base_type(C),_Validation_Object,Object,Witness) :-
    refute_basetype_elt(Object,C,Witness).
refute_object_type_(_Schema,foreign(_),_,_,_) :-
    fail.
refute_object_type_(Schema,class(C),Validation_Object,Object,Witness) :-
    % Skip validation for sys:JSON - internal nodes have their own structure
    \+ is_internal_json_class(C),
    % Skip validation for Foreign types - they reference external data
    \+ is_schema_foreign(Schema, C),
    \+ is_value_of(Validation_Object,Object,C),
    Witness = witness{ '@type': instance_not_of_class,
                       class: C,
                       instance: Object }.
refute_object_type_(Schema,set(C),Validation_Object,Object,Witness) :-
    % Skip validation for sys:JSON - internal nodes have their own structure
    \+ is_internal_json_class(C),
    % Skip validation for Foreign types - they reference external data
    \+ is_schema_foreign(Schema, C),
    \+ is_value_of(Validation_Object,Object,C),
    Witness = witness{ '@type': instance_not_of_class,
                       class: C,
                       instance: Object }.
refute_object_type_(Schema,cardinality(C),Validation_Object,Object,Witness) :-
    % Skip validation for sys:JSON - internal nodes have their own structure
    \+ is_internal_json_class(C),
    % Skip validation for Foreign types - they reference external data
    \+ is_schema_foreign(Schema, C),
    \+ is_value_of(Validation_Object,Object,C),
    Witness = witness{ '@type': instance_not_of_class,
                       class: C,
                       instance: Object }.
refute_object_type_(Schema,optional(C),Validation_Object,Object,Witness) :-
    % Skip validation for sys:JSON - internal nodes have their own structure
    \+ is_internal_json_class(C),
    % Skip validation for Foreign types - they reference external data
    \+ is_schema_foreign(Schema, C),
    \+ is_value_of(Validation_Object,Object,C),
    Witness = witness{ '@type': instance_not_of_class,
                       class: C,
                       instance: Object }.
refute_object_type_(Schema,array(C,_D),Validation_Object,Object,Witness) :-
    % Skip validation for Foreign types - they reference external data
    \+ is_schema_foreign(Schema, C),
    database_instance(Validation_Object, Instance),
    xrdf_added(Instance,Object,sys:value,O),
    \+ is_value_of(Validation_Object,O,C),
    Witness = witness{
                  '@type': array_instance_not_of_class,
                  class: C,
                  object: O,
                  array: Object
              }.
refute_object_type_(Schema,list(C),Validation_Object,Object,Witness) :-
    % Skip validation for Foreign types - they reference external data
    \+ is_schema_foreign(Schema, C),
    (   \+ is_rdf_list(Validation_Object, Object)
    ->  Witness = witness{'@type':not_a_valid_list,
                          class:C,
                          list:Object}
    ;   member_list(Validation_Object, Elt,Object),
        \+ is_value_of(Validation_Object,Elt,C),
        Witness = witness{
                      '@type': list_element_of_wrong_type,
                      class: C,
                      object: Elt,
                      list: Object
                  }
    ).
refute_object_type_(Schema,table(C),Validation_Object,Object,Witness) :-
    (   \+ is_rdf_list(Validation_Object, Object)
    ->  Witness = witness{'@type':not_a_valid_table,
                          class:C,
                          table:Object}
    ;   member_array(Validation_Object, Array_Elt, Object),
        refute_object_type_(Schema,array(C,2),Validation_Object,Array_Elt,Array_Witness),
        (   witness{'@type':array_element_not_of_class,
                    object: Elt} :< Array_Witness,
            Witness = witness{
                          '@type': table_element_of_wrong_type,
                          class: C,
                          object: Elt,
                          list: Array_Elt,
                          table: Object
                      }
        )
    ).

% The value of sys:Unit is rdf:nil, a node without a type.
is_value_of(_Validation_Object, Value, C) :-
    is_unit(C),
    !,
    global_prefix_expand(rdf:nil, Value).
is_value_of(Validation_Object, Value, C) :-
    is_instance(Validation_Object, Value, C).

node_class(Layer, Node, Class) :-
    rdf_type(Rdf_Type),
    triple(Layer, Node, Rdf_Type, node(Class_String)),
    atom_string(Class, Class_String).

/*
 * placed_witness(+Layer, +Subject, +Predicate, +Witness, -Placed) is det.
 *
 * Placed also says which document has the refused value, in which property,
 * and the class of a node that is refused.
 */
placed_witness(Layer, Subject_String, Predicate, Witness, Placed) :-
    atom_string(Subject, Subject_String),
    put_dict(_{ subject: Subject, predicate: Predicate }, Witness, Located),
    (   refused_value(Witness, Value),
        atom(Value),
        node_class(Layer, Value, Class)
    ->  put_dict(actual_class, Located, Class, Placed)
    ;   Placed = Located
    ).

refused_value(Witness, Value) :-
    (   get_dict(instance, Witness, Value)
    ->  true
    ;   get_dict(object, Witness, Value)
    ->  true
    ;   get_dict(list, Witness, Value)
    ).

refute_built_in(Validation_Object,Subject,Predicate,Witness) :-
    database_instance(Validation_Object, Instance),
    xrdf_added(Instance,Subject,Predicate,Value),
    refute_built_in_value(Validation_Object,Predicate,Value,Witness).

refute_abstract(Validation_Object, S_Id, Class, Witness) :-
    instance_layer(Validation_Object, Layer),
    terminus_store:subject_id(Layer, Subject, S_Id),
    Witness = witness{
                  '@type': reifying_abstract_class,
                  class: Class,
                  subject: Subject
              }.

refute_added_class(Validation_Object, S_Id, Type_Id, Witness) :-
    instance_layer(Validation_Object, Layer),
    terminus_store:id_triple_addition(Layer, S_Id, Type_Id, Class_Id),
    terminus_store:object_id(Layer, Object, Class_Id),
    arg(1, Object, Class_String),
    atom_string(Class, Class_String),
    \+ is_storage_class(Class),
    refute_simple_class(Validation_Object, Class, Witness).

refute_typed_subject(Schema,Validation_Object,S_Id,Class,Witness) :-
    subject_predicate_changed(Validation_Object,S_Id,P_Id),
    % We also need to check arrays / lists for coherence here?
    (   instance_layer(Validation_Object, Layer),
        terminus_store:predicate_id(Layer, Predicate_String, P_Id),
        atom_string(Predicate,Predicate_String),
        is_built_in(Predicate)
    ->  (   refute_built_in(Validation_Object,S_Id,P_Id,Witness)
        ;   global_prefix_expand(rdf:type, Predicate),
            (   refute_subject_deletion(Validation_Object, S_Id, Witness)
            ;   refute_added_class(Validation_Object, S_Id, P_Id, Witness)
            ;   refute_subject_type_change(Validation_Object,S_Id,Witness)
            ;   refute_cardinality_new(Schema,Validation_Object,S_Id,Class,Witness)))
    ;   schema_is_abstract(Schema,Class)
    ->  refute_abstract(Validation_Object, S_Id, Class, Witness)
    ;   refute_subject_type_change(Validation_Object,S_Id,Witness)
    ;   refute_key(Schema,Validation_Object,S_Id,P_Id,Class,Witness)
        % NOTE: Perhaps this can be more intelligence predicates
    ;   refute_cardinality(Schema,Validation_Object,S_Id,P_Id,Class,Witness)
    ;   refute_object_type(Schema,Validation_Object,Class,S_Id,P_Id,Witness)
    ).

refute_subject(Schema,Validation_Object,S_Id,Witness) :-
    (   refute_subject_deletion(Validation_Object,S_Id,Witness)
    *-> true
    ;   refute_subject_1(Schema,Validation_Object, S_Id, Witness)).

refute_subject_1(_Schema,Validation_Object,S_Id,_Witness) :-
    instance_layer(Validation_Object, Layer),
    \+ terminus_store:id_triple(Layer,S_Id, _,_),
    !,
    fail.
refute_subject_1(_Schema,Validation_Object,S_Id,Witness) :-
    instance_layer(Validation_Object, Layer),
    terminus_store:subject_id(Layer, Subject, S_Id),
    foreign_instance_of(Validation_Object, Subject, Class),
    !,
    database_instance(Validation_Object, Instance),
    global_prefix_expand(sys:foreign_type,Foreign_Type),
    xrdf(Instance,Subject, P, _),
    \+ P = Foreign_Type,
    Witness = witness{
                  '@type': foreign_type_has_local_properties,
                  property: P,
                  foreign_type: Class,
                  instance: Subject
              }.
refute_subject_1(Schema,Validation_Object,S_Id,Witness) :-
    instance_layer(Validation_Object, Layer),
    terminus_store:subject_id(Layer, Subject, S_Id),
    (   instance_of(Validation_Object, Subject, Class)
    ->  refute_typed_subject(Schema, Validation_Object, S_Id, Class, Witness)
    ;   Witness = witness{
                      '@type': subject_has_no_type,
                      subject: Subject
                  }).

refute_instance(Validation_Object, Witness) :-
    database_schema(Validation_Object, Schema),
    subject_changed(Validation_Object, Subject),
    refute_subject(Schema,Validation_Object,Subject,Witness).
refute_instance(Validation_Object, Witness) :-
    refute_added_member(Validation_Object, Witness).

/*
 * refute_migration(+Validation_Object, +Concerns, -Witness) is nondet.
 *
 * A migration has converted the documents by now. The first witness counts the
 * documents which still do not fit. For Concerns see migration_concerns/4.
 */
refute_migration(Validation_Object, Concerns, Witness) :-
    documents_to_update(Validation_Object, Concerns, Count, Misfits),
    Count > 0,
    !,
    Witness = witness{ '@type': documents_need_updating,
                       count: Count,
                       misfits: Misfits }.
refute_migration(Validation_Object, _Concerns, Witness) :-
    instances_changed(Validation_Object),
    database_schema(Validation_Object, Schema),
    instance_layer(Validation_Object, Layer),
    subject_changed(Validation_Object, S_Id),
    \+ node_deleted(Layer, S_Id),
    once(terminus_store:id_triple(Layer, S_Id, _, _)),
    refute_subject(Schema,Validation_Object,S_Id,Witness).

documents_to_update(Validation_Object, Concerns, Count, Misfits) :-
    findall(misfit(Class, Part, Reason)-S_Id,
            distinct(S_Id-Part,
                     document_to_update(Validation_Object, Concerns, Class, S_Id, Part, Reason)),
            Unsorted),
    pairs_values(Unsorted, S_Ids),
    sort(S_Ids, Documents),
    length(Documents, Count),
    sort(Unsorted, Sorted),
    group_pairs_by_key(Sorted, Groups),
    maplist(misfit_report(Validation_Object), Groups, Misfits).

% A link to a deleted document comes first, because it can also show as a value
% of another type.
document_to_update(Validation_Object, _Concerns, Class, S_Id, Property, missing_document) :-
    instances_changed(Validation_Object),
    link_to_deleted_document(Validation_Object, Class, S_Id, Property).
document_to_update(Validation_Object, Concerns, Class, S_Id, Part, Reason) :-
    stored_misfit(Validation_Object, Concerns, Class, S_Id, Part, Witness),
    misfit_reason(Witness, Validation_Object, Class, Part, Reason).

% Links that the migration removed are visible only in the parent layer.
link_to_deleted_document(Validation_Object, Class, S_Id, Property) :-
    instance_layer(Validation_Object, Layer),
    parent(Layer, Parent),
    deleted_node_index(Layer, Deleted_Nodes, Deleted),
    member(Deleted_Id, Deleted_Nodes),
    (   terminus_store:id_triple(Parent, Holder_Id, P_Id, Deleted_Id)
    ;   terminus_store:id_triple_addition(Layer, Holder_Id, P_Id, Deleted_Id)
    ),
    \+ get_assoc(Holder_Id, Deleted, _),
    % The deletion of a document also takes away the links to it.
    (   terminus_store:id_triple_removal(Layer, Holder_Id, P_Id, Deleted_Id)
    ->  lost_link_was_needed(Validation_Object, Layer, Holder_Id, P_Id)
    ;   true
    ),
    document_with_node(Layer, Holder_Id, P_Id, Class, S_Id, Property).

deleted_node_index(Layer, Deleted_Nodes, Deleted) :-
    global_prefix_expand(rdf:type, Rdf_Type),
    terminus_store:predicate_id(Layer, Rdf_Type, Rdf_Type_Id),
    findall(Node_Id,
            terminus_store:id_triple_removal(Layer, Node_Id, Rdf_Type_Id, _),
            Removed_Nodes),
    findall(Node_Id,
            terminus_store:id_triple_addition(Layer, Node_Id, Rdf_Type_Id, _),
            Added_Nodes),
    % Delta enumeration is ordered already, so the ordset conversion only
    % drops the duplicates of a node that carries several type triples.
    list_to_ord_set(Removed_Nodes, Removed_Set),
    list_to_ord_set(Added_Nodes, Added_Set),
    ord_subtract(Removed_Set, Added_Set, Deleted_Nodes),
    maplist([Node_Id, Node_Id-true]>>true, Deleted_Nodes, Deleted_Pairs),
    list_to_assoc(Deleted_Pairs, Deleted).

node_deleted(Layer, Node_Id) :-
    global_prefix_expand(rdf:type, Rdf_Type),
    terminus_store:predicate_id(Layer, Rdf_Type, Rdf_Type_Id),
    once(terminus_store:id_triple_removal(Layer, Node_Id, Rdf_Type_Id, _)),
    \+ terminus_store:id_triple_addition(Layer, Node_Id, Rdf_Type_Id, _).

lost_link_was_needed(Validation_Object, Layer, Holder_Id, P_Id) :-
    class_of_node(Layer, Holder_Id, Class),
    database_schema(Validation_Object, Schema),
    terminus_store:predicate_id(Layer, Predicate, P_Id),
    (   schema_class_predicate_conjunctive_type(Schema, Class, Predicate, Type),
        bounded_cardinality(Type, Min, Max)
    ->  card_count(Validation_Object, Holder_Id, P_Id, Count),
        \+ (   Min =< Count,
               Count =< Max)
    ;   once(refute_cardinality(Schema, Validation_Object, Holder_Id, P_Id, Class, _))
    ).

bounded_cardinality(cardinality(_, Min, Max), Min, Max).
bounded_cardinality(set(_, Min, Max), Min, Max).

class_of_node(Layer, Node_Id, Class) :-
    global_prefix_expand(rdf:type, Rdf_Type),
    terminus_store:predicate_id(Layer, Rdf_Type, Rdf_Type_Id),
    terminus_store:id_triple(Layer, Node_Id, Rdf_Type_Id, Class_Id),
    terminus_store:object_id(Layer, node(Class_String), Class_Id),
    atom_string(Class, Class_String).

% A List and an Array keep their members in nodes of their own.
document_with_node(Layer, Node_Id, P_Id, Class, S_Id, Property) :-
    class_of_node(Layer, Node_Id, Node_Class),
    (   (   is_list_type(Node_Class)
        ;   is_array_type(Node_Class)
        )
    ->  terminus_store:id_triple(Layer, Parent_Id, Parent_P_Id, Node_Id),
        document_with_node(Layer, Parent_Id, Parent_P_Id, Class, S_Id, Property)
    ;   Class = Node_Class,
        S_Id = Node_Id,
        terminus_store:predicate_id(Layer, Property_String, P_Id),
        atom_string(Property, Property_String)
    ).

misfit_reason(Witness, Validation_Object, Class, Part, Reason) :-
    get_dict('@type', Witness, Type),
    (   misfit_reason_(Type, Witness, Validation_Object, Class, Part, Found)
    ->  Reason = Found
    ;   Reason = wrong_type
    ).

misfit_reason_(no_choice_is_cardinality_one, _, _, _, _, no_choice).
misfit_reason_(forbidden_oneof_property_present, _, _, _, _, too_many_choices).
misfit_reason_(invalid_predicate, _, _, _, _, not_in_schema).
misfit_reason_(class_not_defined, _, _, _, _, not_in_schema).
misfit_reason_(reifying_abstract_class, _, _, _, _, abstract_class).
misfit_reason_(instance_not_cardinality_one, Witness, Validation_Object, _, _, Reason) :-
    range_term_list(Validation_Object, Witness.instance, Witness.predicate, Values),
    (   Values = []
    ->  Reason = no_value
    ;   Reason = too_many_values
    ).
misfit_reason_(instance_has_wrong_cardinality, Witness, Validation_Object, Class, Property, Reason) :-
    Count = Witness.cardinality,
    (   Count = 0
    ->  Reason = no_value
    ;   class_predicate_conjunctive_type(Validation_Object, Class, Property, Descriptor),
        memberchk(Descriptor, [cardinality(_, Min, _), set(_, Min, _)]),
        Count < Min
    ->  Reason = too_few_values
    ;   Reason = too_many_values
    ).

misfit_report(Validation_Object, misfit(Class, Part, Reason)-S_Ids, Report) :-
    'document/json':database_and_default_prefixes(Validation_Object, Prefixes),
    instance_layer(Validation_Object, Layer),
    length(S_Ids, Count),
    findall(Id,
            limit(10,
                  (   member(S_Id, S_Ids),
                      terminus_store:subject_id(Layer, Subject, S_Id),
                      'document/json':compress_dict_uri(Subject, Prefixes, Id))),
            Examples),
    schema_name(Prefixes, Class, Class_Name),
    Common = _{ class: Class_Name, reason: Reason, count: Count, examples: Examples },
    (   Part = none
    ->  Report = Common
    ;   is_list(Part)
    ->  maplist(schema_name(Prefixes), Part, Names),
        Report = Common.put(choices, Names)
    ;   schema_name(Prefixes, Part, Name),
        Report = Common.put(property, Name)
    ).

schema_name(Prefixes, Uri, Name) :-
    'document/json':compress_schema_uri(Uri, Prefixes, Name).

/*
 * refute_instance_schema(+Validation_Object, +Concerns, -Witness) is nondet.
 *
 * Checks a transaction that changes the schema: the documents which it writes,
 * and the stored ones which the change of the schema concerns. The layer of
 * the transaction says nothing about documents of earlier commits, so those
 * are found by their class. For Concerns see schema_concerns/3.
 */
refute_instance_schema(Validation_Object, Concerns, Witness) :-
    distinct(Witness,
             (   refute_written_document(Validation_Object, Witness)
             ;   refute_stored_document(Validation_Object, Concerns, Witness))).

refute_written_document(Validation_Object, Witness) :-
    instances_changed(Validation_Object),
    refute_instance(Validation_Object, Witness).

instances_changed(Validation_Object) :-
    validation_object{ instance_objects: Instance_Objects } :< Validation_Object,
    exists(validation_object_changed, Instance_Objects).

refute_stored_document(Validation_Object, Concerns, Witness) :-
    stored_misfit(Validation_Object, Concerns, _Class, _S_Id, _Part, Witness).

/*
 * stored_misfit(+Validation_Object, +Concerns, -Class, -S_Id, -Part, -Witness) is nondet.
 *
 * Part is the property which does not fit, the keys of a group of @oneOf, or
 * none when the class itself is the reason.
 */
stored_misfit(Validation_Object, Concerns, Class, S_Id, Part, Witness) :-
    database_schema(Validation_Object, Schema),
    instance_layer(Validation_Object, Layer),
    member(Class-Concern, Concerns),
    refute_concern(Concern, Schema, Validation_Object, Layer, Class, S_Id, Part, Witness).

refute_concern(gone, Schema, Validation_Object, Layer, Class, S_Id, none, Witness) :-
    document_of_class(Layer, Class, S_Id),
    (   schema_is_abstract(Schema, Class)
    ->  refute_abstract(Validation_Object, S_Id, Class, Witness)
    ;   refute_document_without_class(Schema, Validation_Object, Layer, S_Id, Class, Witness)
    ).
refute_concern(parts(Choices, Properties), Schema, Validation_Object, Layer, Class, S_Id, Part, Witness) :-
    maplist(predicate_in_layer(Layer), Properties, Predicates),
    maplist(choices_in_layer(Layer), Choices, Groups),
    document_of_class(Layer, Class, S_Id),
    (   member(Group, Groups),
        Group = Part-_,
        refute_stored_choice(Validation_Object, Layer, S_Id, Class, Group, Witness)
    ;   member(Predicate, Predicates),
        property_of_predicate(Predicate, Part),
        refute_stored_property(Predicate, Schema, Validation_Object, Layer, S_Id, Class, Witness)
    ).

document_of_class(Layer, Class, S_Id) :-
    global_prefix_expand(rdf:type, Rdf_Type),
    terminus_store:predicate_id(Layer, Rdf_Type, Rdf_Type_Id),
    terminus_store:object_id(Layer, node(Class), Class_Id),
    terminus_store:id_triple(Layer, S_Id, Rdf_Type_Id, Class_Id).

% A property which no document has is not in the dictionary of the layer.
predicate_in_layer(Layer, Property, Predicate) :-
    (   terminus_store:predicate_id(Layer, Property, P_Id)
    ->  Predicate = stored(P_Id, Property)
    ;   Predicate = unknown(Property)
    ).

property_of_predicate(stored(_, Property), Property).
property_of_predicate(unknown(Property), Property).

choices_in_layer(Layer, Keys, Keys-P_Ids) :-
    findall(P_Id,
            (   member(Key, Keys),
                terminus_store:predicate_id(Layer, Key, P_Id)),
            P_Ids).

refute_document_without_class(Schema, Validation_Object, Layer, S_Id, Class, Witness) :-
    findall(P_Id,
            (   terminus_store:id_triple(Layer, S_Id, P_Id, _),
                terminus_store:predicate_id(Layer, Predicate_String, P_Id),
                atom_string(Predicate, Predicate_String),
                \+ is_built_in(Predicate)),
            Unsorted),
    sort(Unsorted, P_Ids),
    (   P_Ids = []
    ->  \+ is_schema_foreign(Schema, Class),
        terminus_store:subject_id(Layer, Subject, S_Id),
        Witness = witness{ '@type': class_not_defined,
                           class: Class,
                           instance: Subject }
    ;   member(P_Id, P_Ids),
        refute_object_type(Schema, Validation_Object, Class, S_Id, P_Id, Witness)
    ).

refute_stored_choice(Validation_Object, Layer, S_Id, Class, Keys-P_Ids, Witness) :-
    findall(P_Id,
            (   member(P_Id, P_Ids),
                once(terminus_store:id_triple(Layer, S_Id, P_Id, _))),
            Chosen),
    (   Chosen = [Choice|Others]
    ->  (   refute_cardinality_(tagged_union(Class,_), Validation_Object, S_Id, Choice, Witness)
        ;   member(Other, Others),
            refute_cardinality_(not_tagged_union(Class,_), Validation_Object, S_Id, Other, Witness)
        )
    ;   no_choice_witness(Layer, S_Id, Class, Keys, Witness)
    ).

refute_stored_property(stored(P_Id, Property), Schema, Validation_Object, Layer, S_Id, Class, Witness) :-
    (   once(terminus_store:id_triple(Layer, S_Id, P_Id, _))
    ->  (   refute_cardinality(Schema, Validation_Object, S_Id, P_Id, Class, Witness)
        ;   refute_stored_value(Schema, Validation_Object, Layer, S_Id, P_Id, Class, Property, Witness)
        )
    ;   refute_absent_property(Schema, Validation_Object, S_Id, P_Id, Class, Property, Witness)
    ).
refute_stored_property(unknown(Property), Schema, Validation_Object, _Layer, S_Id, Class, Witness) :-
    refute_absent_property(Schema, Validation_Object, S_Id, Property, Class, Property, Witness).

% The absence of a choice is for its group to judge.
refute_absent_property(Schema, Validation_Object, S_Id, P_Id, Class, Property, Witness) :-
    once(schema_class_predicate_conjunctive_type(Schema, Class, Property, _)),
    refute_cardinality(Schema, Validation_Object, S_Id, P_Id, Class, Witness).

refute_stored_value(Schema, Validation_Object, Layer, S_Id, P_Id, Class, Property, Witness) :-
    (   schema_class_predicate_type(Schema, Class, Property, Type)
    *-> terminus_store:id_triple(Layer, S_Id, P_Id, O_Id),
        terminus_store:object_id(Layer, O, O_Id),
        storage_object(O, Object),
        refute_stored_object(Type, Schema, Validation_Object, Object, Witness)
    ;   refute_object_type(Schema, Validation_Object, Class, S_Id, P_Id, Witness)
    ).

% refute_object_type_/5 looks at the elements which the last layer adds.
refute_stored_object(array(C,_), Schema, Validation_Object, Object, Witness) :-
    !,
    \+ is_schema_foreign(Schema, C),
    database_instance(Validation_Object, Instance),
    xrdf(Instance, Object, sys:value, Element),
    \+ is_value_of(Validation_Object, Element, C),
    Witness = witness{ '@type': array_instance_not_of_class,
                       class: C,
                       object: Element,
                       array: Object }.
refute_stored_object(Type, Schema, Validation_Object, Object, Witness) :-
    refute_object_type_(Schema, Type, Validation_Object, Object, Witness).

/*

Referential integrity only checking
===================================

↓ = subdocument link
⇓ = Document link
abc = Document id
a.n = Subdocument id (of a)

Deletion:
=========

If document 'b' is deleted in the following diagram, we must check to
see that a.1 has no remaining references

In general check:

* ∀y. -(s,p,o) ∧ doc(o) ∧ domain(p)=T ⇒ Card(x,p,T)
* ∀o. -o:S ∧ ¬ (s,p,o)

            a
          ↙
         a.1
         ⇓
         b
       ↙  ↘
      b.1   b.2
      ⇓     ⇓
      c     d

Insertion
=========

Supposing I insert documents 'a' and 'b'. I need to check that 'c and
'd' have the appropriate ascribed type.

In general check ∀o. +(s,p,o) ∧ doc(o) ∧ range(p)=T ⇒ o:T

            a
          ↙
         a.1
         ⇓
         b
       ↙  ↘
      b.1   b.2
      ⇓      ⇓
      c      d

a -q-> o     a:C, range(C,q) = T, o:T
b -p-/       b:D, range(D,p) = S, o:S

Linking
=======

Suppose we insert a document by using @linked-by. We now have to check:

* Type correctness of the object according to the subjects class & property.
* Cardinality of the subjects class & property.

For subdocuments we must also check:

* Uniqueness of reference

*/

validation_object_backlinks(Validation_Object, BackLinks) :-
    database_instance(Validation_Object, [RWO]),
    get_dict(backlinks,RWO,BackLinks).

is_document(Validation_Object, I) :-
    instance_layer(Validation_Object, Instance),
    global_prefix_expand(rdf:type, Rdf_Type),
    triple(Instance, I, Rdf_Type, node(CS)),
    atom_string(C, CS),
    is_simple_class(Validation_Object, C),
    \+ is_subdocument(Validation_Object, C).

was_document(Validation_Object, I) :-
    instance_layer(Validation_Object, Instance),
    global_prefix_expand(rdf:type, Rdf_Type),
    terminus_store:triple_removal(Instance, I, Rdf_Type, node(CS)),
    atom_string(C, CS),
    is_simple_class(Validation_Object, C),
    \+ is_subdocument(Validation_Object, C).

was_list(Validation_Object, I) :-
    instance_layer(Validation_Object, Instance),
    rdf_type(Rdf_Type),
    global_prefix_expand(rdf:type, Rdf_Type),
    global_prefix_expand(rdf:'List', Rdf_List),
    atom_string(Rdf_List, C),
    triple_removal(Instance, I, Rdf_Type, node(C)).

was_in_list(Validation_Object, L, O) :-
    instance_layer(Validation_Object, Instance),
    rdf_first(Rdf_First),
    rdf_type(Rdf_Type),
    triple_removal(Instance, O, Rdf_Type, node(_)),
    was_document(Validation_Object, O),
    triple(Instance, L, Rdf_First, node(O)).

/*
 * link_check(+Validation_Object, -Check) is semidet.
 *
 * What the check of the links of a commit needs. The links are read by their
 * numbers in the layer, and Known remembers for the commit which class fits
 * where, so names are read only for a link that is refused.
 */
link_check(Validation_Object, check(Validation_Object, Layer, Type_Id, Known)) :-
    instance_layer(Validation_Object, Layer),
    rdf_type(Rdf_Type),
    predicate_id(Layer, Rdf_Type, Type_Id),
    trie_new(Known).

:- meta_predicate known(+, +, 0).
known(check(_, _, _, Known), Question, Goal) :-
    (   trie_lookup(Known, Question, Answer)
    ->  true
    ;   (   call(Goal)
        ->  Answer = true
        ;   Answer = false
        ),
        trie_insert(Known, Question, Answer)
    ),
    Answer == true.

node_name(Layer, Id, Name) :-
    subject_id(Layer, Name_String, Id),
    atom_string(Name, Name_String).

/*
 * kind_of_value(+Check, +Id, -Kind) is semidet.
 *
 * Kind is the number of the class of a node, or node(Id) for a node without a
 * class. The class of a node is not proven when a document is read. Every other
 * value is proven then, and has no kind here.
 *
 * What the id names is asked first, and the class only of a node: the store is
 * slow to look up the id of a literal as a subject.
 */
kind_of_value(check(_, Layer, Type_Id, _), Id, Kind) :-
    object_id(Layer, Object, Id),
    Object = node(_),
    (   id_triple(Layer, Id, Type_Id, Class_Id)
    ->  Kind = Class_Id
    ;   Kind = node(Id)
    ).

% Fails also for a value that fits but needs a look at its name.
class_takes_kind(Check, Class, Kind) :-
    known(Check, takes(Class, Kind), class_takes_kind_(Kind, Class, Check)).

class_takes_kind_(_Kind, Class, check(Validation_Object, _, _, _)) :-
    (   is_internal_json_class(Class)
    ;   database_schema(Validation_Object, Schema),
        is_schema_foreign(Schema, Class)
    ),
    !.
class_takes_kind_(node(Id), Class, check(Validation_Object, Layer, _, _)) :-
    !,
    (   is_enum(Validation_Object, Class)
    ->  object_id(Layer, Node, Id),
        \+ refute_value(Class, Validation_Object, Layer, Node, _)
    ;   true
    ).
class_takes_kind_(Class_Id, Class, check(Validation_Object, Layer, _, _)) :-
    \+ is_enum(Validation_Object, Class),
    node_name(Layer, Class_Id, Node_Class),
    database_schema(Validation_Object, Schema),
    once(schema_class_subsumed(Schema, Node_Class, Class)).

property_takes_kind(Check, Class_Id, Predicate_Id, Kind) :-
    known(Check, property(Class_Id, Predicate_Id, Kind),
          (   property_type(Check, Class_Id, Predicate_Id, _),
              forall(property_type(Check, Class_Id, Predicate_Id, Type),
                     type_takes_kind(Type, Check, Kind))
          )).

property_type(check(Validation_Object, Layer, _, _), Class_Id, Predicate_Id, Type) :-
    node_name(Layer, Class_Id, Class),
    predicate_id(Layer, Predicate_String, Predicate_Id),
    atom_string(Predicate, Predicate_String),
    class_predicate_type(Validation_Object, Class, Predicate, Type).

type_takes_kind(list(_), _Check, _Kind) :-
    !,
    fail.
type_takes_kind(array(_, _), check(_, Layer, _, _), Kind) :-
    !,
    integer(Kind),
    node_name(Layer, Kind, Class),
    is_array_type(Class).
type_takes_kind(Type, Check, Kind) :-
    (   declared_class(Type, Class)
    ->  class_takes_kind(Check, Class, Kind)
    ;   true
    ).

% Every List, or every Array, that the schema declares takes the kind.
collections_take_kind(Check, Collection, Kind) :-
    known(Check, collections(Collection, Kind),
          \+ (   collection_class(Check, Collection, Class),
                 \+ class_takes_kind(Check, Class, Kind)
             )).

collection_class(check(Validation_Object, _, _, _), Collection, Class) :-
    database_schema(Validation_Object, Schema),
    collection_type(Collection, Collection_Type),
    distinct(Class,
             (   xrdf(Schema, Type, rdf:type, Collection_Type),
                 xrdf(Schema, Type, sys:class, Class)
             )).

collection_type(list, Type) :-
    global_prefix_expand(sys:'List', Type).
collection_type(array, Type) :-
    global_prefix_expand(sys:'Array', Type).

storage_node(Check, Class_Id) :-
    Check = check(_, Layer, _, _),
    known(Check, storage(Class_Id),
          (   node_name(Layer, Class_Id, Class),
              is_storage_class(Class)
          )).

/*
 * refute_added_reference(+Validation_Object, -Witness) is nondet.
 *
 * ∀ +(s,p,o). s:C ∧ range(C,p)=T ⇒ o:T
 *
 * A node without a class is left to references_untyped_range/4 and its
 * companions.
 */
refute_added_reference(Validation_Object, Witness) :-
    link_check(Validation_Object, Check),
    link_to_check(Check, S_Id, P_Id, O_Id, Origin),
    class_of_subject(Check, S_Id, C_Id),
    \+ storage_node(Check, C_Id),
    kind_of_value(Check, O_Id, Kind),
    \+ property_takes_kind(Check, C_Id, P_Id, Kind),
    refute_link(Check, link(S_Id, C_Id, P_Id, O_Id), Origin, Witness).

% A document with an array has a link to each entry of it.
class_of_subject(check(_, Layer, Type_Id, Known), S_Id, C_Id) :-
    (   trie_lookup(Known, class(S_Id), C_Id)
    ->  true
    ;   id_triple(Layer, S_Id, Type_Id, C_Id),
        trie_insert(Known, class(S_Id), C_Id)
    ).

link_to_check(check(_, Layer, Type_Id, _), S_Id, P_Id, O_Id, Origin) :-
    id_triple_addition(Layer, S_Id, P_Id, O_Id),
    P_Id =\= Type_Id,
    Origin = holder(S_Id, P_Id).
link_to_check(check(_, Layer, Type_Id, _), S_Id, P_Id, O_Id, anywhere) :-
    % Another class for a node gives the links that it keeps another range.
    id_triple_removal(Layer, S_Id, Type_Id, _),
    once(id_triple_addition(Layer, S_Id, Type_Id, _)),
    id_triple(Layer, S_Id, P_Id, O_Id),
    P_Id =\= Type_Id,
    \+ id_triple_addition(Layer, S_Id, P_Id, O_Id).

refute_link(Check, link(S_Id, C_Id, P_Id, O_Id), Origin, Witness) :-
    Check = check(Validation_Object, Layer, Type_Id, _),
    object_id(Layer, O, O_Id),
    (   property_type(Check, C_Id, P_Id, _)
    ->  property_type(Check, C_Id, P_Id, Type),
        (   Type = list(Class),
            O = node(_)
        ->  (   id_triple_addition(Layer, S_Id, Type_Id, _)
            ->  List_Origin = anywhere
            ;   List_Origin = Origin
            ),
            refute_list(Check, Class, O_Id, List_Origin, Unplaced)
        ;   refute_reference(Type, Validation_Object, Layer, O, Unplaced)
        ),
        placed_link_witness(Check, S_Id, P_Id, Unplaced, Witness)
    ;   O = node(Node),
        is_document(Validation_Object, Node),
        node_name(Layer, C_Id, C),
        predicate_id(Layer, P_String, P_Id),
        atom_string(P, P_String),
        Witness = json{ '@type' : unknown_property_for_type,
                        property : P,
                        type : C }
    ).

placed_link_witness(check(_, Layer, _, _), S_Id, P_Id, Unplaced, Witness) :-
    subject_id(Layer, S, S_Id),
    predicate_id(Layer, P_String, P_Id),
    atom_string(P, P_String),
    placed_witness(Layer, S, P, Unplaced, Witness).

% What a collection or a JSON value is stored as. No schema defines these.
is_storage_class(Class) :-
    (   is_list_type(Class)
    ;   is_array_type(Class)
    ;   is_json_document_type(Class)
    ;   is_json_subdocument_type(Class)
    ),
    !.

refute_list(Check, Class, List_Id, Origin, Witness) :-
    Check = check(_, Layer, Type_Id, _),
    id_triple(Layer, List_Id, Type_Id, List_Class_Id),
    node_name(Layer, List_Class_Id, List_Class),
    (   is_list_type(List_Class)
    ->  arrived_member(Check, List_Id, Origin, Member_Id),
        refute_list_member(Check, Class, List_Id, Member_Id, Witness)
    ;   node_name(Layer, List_Id, List),
        Witness = witness{ '@type': not_a_valid_list,
                           class: Class,
                           list: List }
    ).

refute_list_member(Check, Class, List_Id, Member_Id, Witness) :-
    Check = check(Validation_Object, Layer, _, _),
    kind_of_value(Check, Member_Id, Kind),
    \+ class_takes_kind(Check, Class, Kind),
    object_id(Layer, Member, Member_Id),
    refute_value(Class, Validation_Object, Layer, Member, Object),
    node_name(Layer, List_Id, List),
    Witness = witness{ '@type': list_element_of_wrong_type,
                       class: Class,
                       object: Object,
                       list: List }.

refute_reference(array(C, _), _Validation_Object, Layer, node(Array), Witness) :-
    !,
    node_class(Layer, Array, Class),
    \+ is_array_type(Class),
    atom_string(Array_Atom, Array),
    Witness = witness{ '@type': array_instance_not_of_class,
                       class: C,
                       object: Array_Atom }.
refute_reference(Type, Validation_Object, Layer, O, Witness) :-
    declared_class(Type, C),
    refute_value(C, Validation_Object, Layer, O, Object),
    Witness = witness{ '@type': instance_not_of_class,
                       class: C,
                       instance: Object }.

% The class of the values of a property, for each descriptor of
% schema_type_descriptor/3 that has one.
declared_class(base_class(C), C).
declared_class(class(C), C).
declared_class(enum(C, _), C).
declared_class(optional(C), C).
declared_class(set(C), C).
declared_class(set(C, _, _), C).
declared_class(cardinality(C, _, _), C).
declared_class(list(C), C).
declared_class(array(C, _), C).

/*
 * refute_value(+Class, +Validation_Object, +Layer, +Stored, -Object) is semidet.
 *
 * Object is the value Stored: a node that has another class than Class.
 */
refute_value(C, Validation_Object, Layer, Stored, Object) :-
    \+ is_internal_json_class(C),
    database_schema(Validation_Object, Schema),
    \+ is_schema_foreign(Schema, C),
    refute_stored_value(Stored, C, Schema, Layer),
    storage_object(Stored, Object).

refute_stored_value(node(Node), C, Schema, _Layer) :-
    is_schema_enum(Schema, C),
    !,
    schema_type_descriptor(Schema, C, enum(C, Members)),
    atom_string(Member, Node),
    \+ memberchk(Member, Members).
refute_stored_value(node(Node), C, Schema, Layer) :-
    once(node_class(Layer, Node, _)),
    \+ (   node_class(Layer, Node, Class),
           schema_class_subsumed(Schema, Class, C)
       ).

/*
 * refute_added_member(+Validation_Object, -Witness) is nondet.
 *
 * A commit can change an array or a list and not the property that holds it.
 * That property is looked for only when a collection of the schema does not take
 * the member, because the way back from a cell is as long as the list before it.
 */
refute_added_member(Validation_Object, Witness) :-
    link_check(Validation_Object, Check),
    Check = check(_, Layer, Type_Id, _),
    global_prefix_expand(sys:value, Sys_Value),
    predicate_id(Layer, Sys_Value, Value_Id),
    id_triple_addition(Layer, Array_Id, Value_Id, Member_Id),
    kind_of_value(Check, Member_Id, Kind),
    \+ collections_take_kind(Check, array, Kind),
    id_triple(Layer, S_Id, P_Id, Array_Id),
    id_triple(Layer, S_Id, Type_Id, C_Id),
    \+ storage_node(Check, C_Id),
    \+ array_takes_kind(Check, C_Id, P_Id, Kind),
    property_type(Check, C_Id, P_Id, array(Class, _)),
    \+ class_takes_kind(Check, Class, Kind),
    subject_id(Layer, Array_String, Array_Id),
    once(( node_class(Layer, Array_String, Array_Class),
           is_array_type(Array_Class) )),
    object_id(Layer, Member, Member_Id),
    refute_value(Class, Validation_Object, Layer, Member, Object),
    atom_string(Array, Array_String),
    placed_link_witness(Check, S_Id, P_Id,
                        witness{ '@type': array_instance_not_of_class,
                                 class: Class,
                                 object: Object,
                                 array: Array },
                        Witness).
refute_added_member(Validation_Object, Witness) :-
    link_check(Validation_Object, Check),
    Check = check(_, Layer, Type_Id, _),
    findall(Cell_Id-Member_Id,
            (   member_of_kept_cell(Check, Cell_Id, Member_Id),
                kind_of_value(Check, Member_Id, Kind),
                \+ collections_take_kind(Check, list, Kind)
            ),
            Doubtful),
    Doubtful \== [],
    pairs_keys(Doubtful, Cells),
    holders_of_cells(Check, Cells, Holders),
    member(holder(S_Id, P_Id, List_Id), Holders),
    id_triple(Layer, S_Id, Type_Id, C_Id),
    \+ storage_node(Check, C_Id),
    property_type(Check, C_Id, P_Id, list(Class)),
    findall(Cell_Id-Unplaced,
            (   member(Cell_Id-Member_Id, Doubtful),
                refute_list_member(Check, Class, List_Id, Member_Id, Unplaced)
            ),
            Refused),
    Refused \== [],
    cell_of_list(Check, List_Id, Cell_Id),
    member(Cell_Id-Unplaced, Refused),
    placed_link_witness(Check, S_Id, P_Id, Unplaced, Witness).

array_takes_kind(Check, Class_Id, Predicate_Id, Kind) :-
    known(Check, array(Class_Id, Predicate_Id, Kind),
          forall(property_type(Check, Class_Id, Predicate_Id, array(Class, _)),
                 class_takes_kind(Check, Class, Kind))).

/*
 * member_of_kept_cell(+Check, -Cell_Id, -Member_Id) is nondet.
 *
 * Cell_Id was in the store. The commit gives it another member, or another cell
 * after it, through which Member_Id comes to its list.
 */
member_of_kept_cell(Check, Cell_Id, Member_Id) :-
    Check = check(_, Layer, _, _),
    cell_predicate_ids(Layer, First_Id, _),
    id_triple_addition(Layer, Cell_Id, First_Id, Member_Id),
    \+ is_added_node(Check, Cell_Id).
member_of_kept_cell(Check, Cell_Id, Member_Id) :-
    Check = check(_, Layer, _, _),
    cell_predicate_ids(Layer, _, Rest_Id),
    id_triple_addition(Layer, Cell_Id, Rest_Id, Next_Id),
    \+ is_added_node(Check, Cell_Id),
    arrived_member(Check, Next_Id, holder(Cell_Id, Rest_Id), Member_Id).

is_added_node(check(_, Layer, Type_Id, _), Node_Id) :-
    once(id_triple_addition(Layer, Node_Id, Type_Id, _)).

cell_predicate_ids(Layer, First_Id, Rest_Id) :-
    rdf_first(Rdf_First),
    rdf_rest(Rdf_Rest),
    predicate_id(Layer, Rdf_First, First_Id),
    predicate_id(Layer, Rdf_Rest, Rest_Id).

/*
 * arrived_member(+Check, +Cell_Id, +Origin, -Member_Id) is nondet.
 *
 * The members from Cell_Id on that come to a list by a link that the commit
 * adds. Origin is holder(Subject_Id, Predicate_Id) for that link. A cell that
 * this subject led to before the commit too is still in its list, with the cells
 * after it. Origin is anywhere when every member must be seen.
 */
arrived_member(Check, Cell_Id, Origin, Member_Id) :-
    Check = check(_, Layer, _, _),
    cell_predicate_ids(Layer, First_Id, Rest_Id),
    arrived_member(Check, First_Id-Rest_Id, Cell_Id, Origin, seen(Cell_Id, 1, 1), Member_Id).

arrived_member(Check, Ids, Cell_Id, Origin, Seen, Member_Id) :-
    Check = check(_, Layer, _, _),
    Ids = First_Id-Rest_Id,
    (   Origin == anywhere
    ->  Next_Origin = anywhere
    ;   is_added_node(Check, Cell_Id)
    ->  Next_Origin = Origin
    ;   \+ was_in_list_of(Layer, Rest_Id, Cell_Id, Origin),
        Next_Origin = anywhere
    ),
    (   id_triple(Layer, Cell_Id, First_Id, Member_Id)
    ;   once(id_triple(Layer, Cell_Id, Rest_Id, Next_Id)),
        next_in_acyclic_list(Next_Id, Seen, Next_Seen),
        arrived_member(Check, Ids, Next_Id, Next_Origin, Next_Seen, Member_Id)
    ).

% The links that the commit removes lead back from the cell to Origin.
was_in_list_of(Layer, Rest_Id, Cell_Id, Origin) :-
    once(was_in_list_of(Layer, Rest_Id, Cell_Id, Origin, seen(Cell_Id, 1, 1))).

was_in_list_of(Layer, Rest_Id, Cell_Id, Origin, Seen) :-
    id_triple_removal(Layer, Before_Id, Predicate_Id, Cell_Id),
    (   Origin = holder(Before_Id, Predicate_Id)
    ->  true
    ;   Predicate_Id =:= Rest_Id,
        next_in_acyclic_list(Before_Id, Seen, Next_Seen),
        was_in_list_of(Layer, Rest_Id, Before_Id, Origin, Next_Seen)
    ).

/*
 * holders_of_cells(+Check, +Cells, -Holders) is det.
 *
 * Holders are the links from outside to the lists that Cells are in. Each cell is
 * seen once, so many changes in one long list stay in proportion to the list.
 */
holders_of_cells(check(_, Layer, _, _), Cells, Holders) :-
    findall(holder(Subject_Id, Predicate_Id, Head_Id),
            '$changes':list_link(Layer, Cells, Subject_Id, Predicate_Id, Head_Id),
            Holders).

cell_of_list(check(_, Layer, _, _), List_Id, Cell_Id) :-
    cell_predicate_ids(Layer, _, Rest_Id),
    cell_of_list(Layer, Rest_Id, List_Id, seen(List_Id, 1, 1), Cell_Id).

cell_of_list(_Layer, _Rest_Id, Cell_Id, _Seen, Cell_Id).
cell_of_list(Layer, Rest_Id, Before_Id, Seen, Cell_Id) :-
    once(id_triple(Layer, Before_Id, Rest_Id, Next_Id)),
    next_in_acyclic_list(Next_Id, Seen, Next_Seen),
    cell_of_list(Layer, Rest_Id, Next_Id, Next_Seen, Cell_Id).

% Fails when the list comes back to a cell: it keeps one cell to compare with,
% and moves it on after twice as many steps each time.
next_in_acyclic_list(Cell, seen(Mark, Steps, Limit), Next_Seen) :-
    Cell \== Mark,
    (   Steps =:= Limit
    ->  Next_Limit is Limit * 2,
        Next_Seen = seen(Cell, 1, Next_Limit)
    ;   Next_Steps is Steps + 1,
        Next_Seen = seen(Mark, Next_Steps, Limit)
    ).

% Generator for: ∃ s,o,p. +(s,p,o) ∧ ¬ (∃ T. o:T)
references_untyped_range(Validation_Object,S,P,O) :-
    instance_layer(Validation_Object, Instance),
    global_prefix_expand(rdf:type, Rdf_Type),
    global_prefix_expand(sys:foreign_type, Foreign_Type),
    global_prefix_expand(rdf:nil, Rdf_Nil),
    global_prefix_expand(sys:value, Value),
    global_prefix_expand(rdf:first, Rdf_First),
    % Shared dictionary for predicates would be handy here!
    distinct(S-P-O,
             (   triple_addition(Instance, S, P, node(O)),
                 %% valid typeless scenarios:
                 %% * P = rdf:type
                 %% * P = sys:foreign_type
                 %% * O is rdf:nil
                 %% * range(P) = C ∧ is_enum(C) ∨ is_foreign(C)
                 \+ (   atom_string(Rdf_Type,P)
                    ;   atom_string(Foreign_Type, P)
                    ;   atom_string(Rdf_Nil,O)
                    ;   atom_string(Value,P)
                    ;   atom_string(Rdf_First,P)
                    ;   triple(Instance, S, Rdf_Type, node(C)),
                        class_predicate_type(Validation_Object, C, P, Pre_Type),
                        (   Pre_Type = set(E)
                        ->  type_descriptor(Validation_Object, E, Type)
                        ;   Pre_Type = optional(E)
                        ->  type_descriptor(Validation_Object, E, Type)
                        ;   Pre_Type = cardinality(E,_,_)
                        ->  type_descriptor(Validation_Object, E, Type)
                        ;   Pre_Type = Type
                        ),
                        (   Type = enum(_,_)
                        ->  true
                        ;   Type = foreign(_)
                        )
                    ),
                 \+ triple(Instance, O, Rdf_Type, node(_))
             )).

references_untyped_array_range(Validation_Object,S,P,O) :-
    instance_layer(Validation_Object, Instance),
    global_prefix_expand(rdf:type, Rdf_Type),
    global_prefix_expand(sys:value, Value),
    % Shared dictionary for predicates would be handy here!
    distinct(S-P-O,
             (   triple_addition(Instance, Array, Value, node(O)),
                 \+ triple(Instance, O, Rdf_Type, node(_)),
                 triple(Instance, S, P, node(Array)),
                 triple(Instance, S, Rdf_Type, node(C)),
                 class_predicate_type(Validation_Object, C, P, array(E,_Dimensions)),
                 \+ (   type_descriptor(Validation_Object, E, Type),
                        (   Type = enum(_,_)
                        ->  true
                        ;   Type = foreign(_)
                        )
                     )
             )).

% Try to scan exactly once for lists. This is surely too much work, and
% relies on new cons cells being created, but should be correct.
references_untyped_list_range(Validation_Object,S,P,O,Idx) :-
    instance_layer(Validation_Object, Instance),
    global_prefix_expand(rdf:type, Rdf_Type),
    global_prefix_expand(rdf:'List', Rdf_List),
    distinct(S-P-O,
             (   triple_addition(Instance, S, P, node(List)),
                 triple_addition(Instance, List, Rdf_Type, node(Rdf_List)),
                 triple(Instance, S, Rdf_Type, node(C)),
                 class_predicate_type(Validation_Object, C, P, list(E)),
                 \+ (   type_descriptor(Validation_Object, E, Type),
                        (   Type = enum(_,_)
                        ->  true
                        ;   Type = foreign(_)
                        )
                    ),
                 find_untyped_element_in_list(Instance,List,O,Idx)
             )).

find_untyped_element_in_list(Instance,Cons,O,Idx) :-
    find_untyped_element_in_list(Instance,Cons,O,0,Idx).

find_untyped_element_in_list(Instance,Cons,O,Current_Idx,Idx) :-
    global_prefix_expand(rdf:first, Rdf_First),
    global_prefix_expand(rdf:rest, Rdf_Rest),
    global_prefix_expand(rdf:type, Rdf_Type),
    triple(Instance,Cons,Rdf_First,node(Elt)),
    (   \+ triple(Instance,Elt,Rdf_Type,node(_Type))
    ->  Current_Idx = Idx,
        O = Elt
    ;   Next_Idx is Current_Idx + 1,
        triple(Instance,Cons,Rdf_Rest,node(Next_Cons)),
        find_untyped_element_in_list(Instance,Next_Cons,O,Next_Idx,Idx)
    ).

instance_domain(Validation_Object, S, Descriptor) :-
    rdf_list(Rdf_List),
    rdf_type(Rdf_Type),
    instance_layer(Validation_Object, Instance),
    instance_layer(Validation_Object, Schema),
    triple(Instance, S, Rdf_Type, node(T)),
    (   atom_string(Rdf_List, T)
    ->  Descriptor = Rdf_List
    ;   schema_type_descriptor(Schema,T,Descriptor)
    ).

rdf_type(Rdf_Type) :-
    global_prefix_expand(rdf:type, Rdf_Type).

rdf_first(Rdf_First) :-
    global_prefix_expand(rdf:first, Rdf_First).

rdf_rest(Rdf_Rest) :-
    global_prefix_expand(rdf:rest, Rdf_Rest).

rdf_list(Rdf_List) :-
    global_prefix_expand(rdf:'List', Rdf_List).

% Generator for: ∃ s,p,o. -o:S ∧ (s,p,o)
dangling_reference_candidate(Validation_Object,S,P,O) :-
    instance_layer(Validation_Object, Instance),
    rdf_type(Rdf_Type),
    %test_utils:print_all_triples(Validation_Object, []),
    !,
    distinct(S-P-O,
             (   triple_removal(Instance, O, Rdf_Type, node(O_Type)),
                 % Exclude sys:JSON and rdf:List (Cons) nodes - they have their own
                 % reference-counted lifecycle managed by has_other_link in delete.rs
                 \+ is_internal_json_node(O_Type),
                 triple(Instance, S, P, node(O))
             ;   % check if we were dropped from a list
                 was_in_list(Validation_Object, S, O),
                 rdf_first(P)
             )).

% Check if a type is an internal JSON/Cons implementation node
is_internal_json_node(Type_String) :-
    global_prefix_expand(sys:'JSON', Sys_JSON_Atom),
    atom_string(Sys_JSON_Atom, Sys_JSON_String),
    Type_String = Sys_JSON_String.
is_internal_json_node(Type_String) :-
    global_prefix_expand(rdf:'List', Rdf_List_Atom),
    atom_string(Rdf_List_Atom, Rdf_List_String),
    Type_String = Rdf_List_String.

% Check if a class is sys:JSON (for validation skipping)
is_internal_json_class(C) :-
    global_prefix_expand(sys:'JSON', C).
is_internal_json_class(C) :-
    global_prefix_expand(rdf:'List', C).

% Generator for: ∀ -(s,p,o). ∃ o,p,C. doc(o) ∧ s:C ⇒ card(s,p,C)
referential_cardinality_candidate(Validation_Object,S,P,C) :-
    instance_layer(Validation_Object, Instance),
    rdf_type(Rdf_Type),
    validation_object_backlinks(Validation_Object, BackLinks),
    % Shared dictionary for predicates would be handy here!
    distinct(S-P-C,
             (   (   triple_removal(Instance, S, P, node(O)),
                     \+ atom_string(Rdf_Type,P),
                     was_document(Validation_Object, O)
                 ;   distinct(
                         S-P,
                         (   member(link(S,P,_),BackLinks),
                             \+ atom_string(Rdf_Type,P)
                         ))
                 ),
                 triple(Instance, S, Rdf_Type, node(C))
             )).

referential_unique_candidate(Validation_Object, O) :-
    validation_object_backlinks(Validation_Object, BackLinks),
    distinct(O,
             member(link(_,_,O), BackLinks)),
    is_subdocument(Validation_Object, O).

refute_uniqueness_of_reference(Validation_Object, O, Witness) :-
    database_instance(Validation_Object,Instance),
    findall(
        json{
            subject : S,
            predicate : P
        },
        xrdf(Instance,S,P,O),
        References),
    \+ References = [_],
    Witness = witness{'@type':referenced_document_is_not_unique,
                      object: O,
                      references: References}.

refute_referential_integrity(Validation_Object,Witness) :-
    referential_unique_candidate(Validation_Object, O),
    refute_uniqueness_of_reference(Validation_Object, O, Witness).
refute_referential_integrity(Validation_Object,Witness) :-
    referential_cardinality_candidate(Validation_Object, S, P, T),
    instance_layer(Validation_Object, Instance),
    terminus_store:subject_id(Instance,S,S_Id),
    terminus_store:predicate_id(Instance,P,P_Id),
    refute_cardinality(Validation_Object,S_Id,P_Id,T,Witness).
refute_referential_integrity(Validation_Object,Witness) :-
    dangling_reference_candidate(Validation_Object, S, P, O),
    Witness = witness{'@type':deleted_object_still_referenced,
                      object:O,
                      predicate:P,
                      subject:S}.
refute_referential_integrity(Validation_Object,Witness) :-
    refute_added_reference(Validation_Object, Witness).
refute_referential_integrity(Validation_Object,Witness) :-
    refute_added_member(Validation_Object, Witness).
refute_referential_integrity(Validation_Object,Witness) :-
    references_untyped_range(Validation_Object, S, P, O),
    Witness =
    witness{ '@type': references_untyped_object,
             subject: S,
             predicate : P,
             object: O
           }.
refute_referential_integrity(Validation_Object,Witness) :-
    references_untyped_array_range(Validation_Object, S, P, O),
    Witness =
    witness{ '@type': references_untyped_array_range,
             subject: S,
             predicate : P,
             object: O
           }.
refute_referential_integrity(Validation_Object,Witness) :-
    references_untyped_list_range(Validation_Object, S, P, O, Idx),
    Witness =
    witness{ '@type': references_untyped_list_range,
             subject: S,
             predicate : P,
             object: O,
             index: Idx
           }.

%%%%%%%%%%%%%%%%%%%%%%
%%  BASETYPES ONLY  %%
%%%%%%%%%%%%%%%%%%%%%%

/*
 * refute_basetype_elt(+Literal,+Type,-Reason)
 */
refute_basetype_elt(L,T,R) :-
    (   L = _^^T2,
        \+ basetype_subsumption_of(T,T2)
    ->  R = json{
                '@type' : 'vio:DataTypeSubsumptionViolation',
                'vio:message' : 'Could not subsume type1:required_type with type2:found_type',
			    'vio:base_type' : json{ '@type' : 'xsd:string', '@value' : T},
			    'vio:parent_type' : json{ '@type' : 'xsd:string', '@value' : T2}
            }
    ;   refute_basetype_elt_(T,L,R)
    ).

refute_basetype_elt_('http://www.w3.org/1999/02/22-rdf-syntax-ns#langString',S@L,Reason) :-
    (   \+ (atom(S) ; string(S)),
        term_to_atom(S@L,A)
    ->  Reason = json{
                     '@type' : 'vio:ViolationWithDatatypeObject',
			         'vio:message' : 'Expected atom or string for language value, found term.',
			         'vio:literal' : json{ '@value' : A, '@type' : 'xsd:anySimpleType'}
                 }
    ).
refute_basetype_elt_('http://www.w3.org/1999/02/22-rdf-syntax-ns#langString',S@L,Reason) :-
    (   \+ atom(L),
        term_to_atom(S@L,A)
    ->  Reason = json{
                     '@type' : 'vio:ViolationWithDatatypeObject',
			         'vio:message' : 'Expected atom in language section, found term.',
			         'vio:literal' : json{ '@value' : A, '@type' : 'xsd:anySimpleType'}
                 }
    ).
refute_basetype_elt_('http://www.w3.org/2001/XMLSchema#string',S@L,Reason) :-
    (   \+ atom(L),
        term_to_atom(S@L,A)
    ->  Reason = json{
                     '@type' : 'vio:ViolationWithDatatypeObject',
			         'vio:message' : 'Expected atom in language section, found term.',
			         'vio:literal' : json{ '@value' : A, '@type' : 'xsd:anySimpleType'}
                 }
    ).
refute_basetype_elt_('http://www.w3.org/2001/XMLSchema#string',S@L,Reason) :-
    (   \+ (atom(S) ; string(S)),
        term_to_atom(S@L,A)
    ->  Reason = json{
                     '@type' : 'vio:ViolationWithDatatypeObject',
			         'vio:message' : 'Expected atom or string for language value, found term.',
			         'vio:literal' : json{ '@value' : A, '@type' : 'xsd:anySimpleType'}
                 }
    ).
refute_basetype_elt_('http://www.w3.org/2001/XMLSchema#string',S^^_,Reason) :-
    (   \+ (atom(S) ; string(S)),
        term_to_atom(S,A)
    ->  Reason = json{
                     '@type' : 'vio:ViolationWithDatatypeObject',
			         'vio:message' : 'Expected atom, found term as element.',
			         'vio:literal' : json{ '@value' : A, '@type' : 'xsd:anySimpleType'}
                 }
    ).
refute_basetype_elt_('http://www.w3.org/2001/XMLSchema#string',S^^T,Reason) :-
    (   \+ atom(T),
        term_to_atom(S,A)
    ->  Reason = json{
                     '@type' : 'vio:ViolationWithDatatypeObject',
			         'vio:message' : 'Expected atom, found term as type.',
			         'vio:literal' : json{ '@value' : A, '@type' : 'xsd:anySimpleType'}
                 }
    ).
refute_basetype_elt_('http://terminusdb.com/schema/xdd#coordinatePolygon',S^^_, Reason) :-
    (   \+ is_coordinate_polygon(S),
        term_to_atom(S,A)
    ->  Reason = json{
                     '@type' : 'vio:ViolationWithDatatypeObject',
                     'vio:message' : 'Not a well formed coordinate polygon',
                     'vio:literal' : json{ '@type' : 'xsd:anySimpleType', '@value' : A},
                     'vio:base_type' : json{ '@type' : 'xsd:string', '@value' : 'xdd:coordinatePolygon'}
                 }
    ).
refute_basetype_elt_('http://terminusdb.com/schema/xdd#coordinatePolyline',S^^_, Reason) :-
    (   \+ is_coordinate_polygon(S),
        term_to_atom(S,A)
    ->  Reason = json{
                     '@type' : 'vio:ViolationWithDatatypeObject',
                     'vio:message' : 'Not a well formed coordinate polyline',
                     'vio:literal' : json{ '@type' : 'xsd:anySimpleType', '@value' : A},
                     'vio:base_type' : json{ '@type' : 'xsd:string', '@value' : 'xdd:coordinatePolyline'}
                 }
    ).
refute_basetype_elt_('http://terminusdb.com/schema/xdd#coordinate',S^^_, Reason) :-
    (   \+ is_point(S),
        term_to_atom(S,A)
    ->  Reason = json{
                     '@type' : 'vio:ViolationWithDatatypeObject',
                     'vio:message' : 'Not a well formed coordinate',
                     'vio:literal' : json{ '@type' : 'xsd:anySimpleType', '@value' : A},
                     'vio:base_type' : json{ '@type' : 'xsd:string', '@value' : 'xdd:coordinate'}
                 }
    ).
refute_basetype_elt_('http://terminusdb.com/schema/xdd#dateRange',S^^_, Reason) :-
    (   \+ is_date_range(S),
        term_to_atom(S,A)
    ->  Reason = json{
                     '@type' : 'vio:ViolationWithDatatypeObject',
                     'vio:message' : 'Not a well formed dateRange',
                     'vio:literal' : json{ '@type' : 'xsd:anySimpleType', '@value' : A},
                     'vio:base_type' : json{ '@type' : 'xsd:string', '@value' : 'xdd:dateRange'}
                 }
    ).
refute_basetype_elt_('http://terminusdb.com/schema/xdd#dateTimeInterval',S^^_, Reason) :-
    (   \+ is_date_time_interval(S),
        term_to_atom(S,A)
    ->  Reason = json{
                     '@type' : 'vio:ViolationWithDatatypeObject',
                     'vio:message' : 'Not a well formed dateTimeInterval',
                     'vio:literal' : json{ '@type' : 'xsd:anySimpleType', '@value' : A},
                     'vio:base_type' : json{ '@type' : 'xsd:string', '@value' : 'xdd:dateTimeInterval'}
                 }
    ).
refute_basetype_elt_('http://terminusdb.com/schema/xdd#integerRange',S^^_, Reason) :-
    (   \+ is_integer_range(S),
        term_to_atom(S,A)
    ->  Reason = json{
                     '@type' : 'vio:ViolationWithDatatypeObject',
                     'vio:message' : 'Not a well formed integerRange',
                     'vio:literal' : json{ '@type' : 'xsd:anySimpleType', '@value' : A},
                     'vio:base_type' : json{ '@type' : 'xsd:string', '@value' : 'xdd:integerRange'}
                 }
    ).
refute_basetype_elt_('http://terminusdb.com/schema/xdd#decimalRange',S^^_, Reason) :-
    (   \+ is_decimal_range(S),
        term_to_atom(S,A)
	->  Reason = json{
                     '@type' : 'vio:ViolationWithDatatypeObject',
                     'vio:message' : 'Not a well formed decimalRange',
                     'vio:literal' : json{ '@type' : 'xsd:anySimpleType', '@value' : A},
                     'vio:base_type' : json{ '@type' : 'xsd:string', '@value' : 'xdd:decimalRange'}
                 }
    ).
refute_basetype_elt_('http://terminusdb.com/schema/xdd#gYearRange',S^^_, Reason) :-
    (   \+ is_gyear_range(S),
        term_to_atom(S,A)
    ->  Reason = json{
                     '@type' : 'vio:ViolationWithDatatypeObject',
                     'vio:message' : 'Not a well formed gYearRange',
                     'vio:literal' : json{ '@type' : 'xsd:anySimpleType', '@value' : A},
                     'vio:base_type' : json{ '@type' : 'xsd:string', '@value' : 'xdd:gYearRange'}
                 }
    ).
refute_basetype_elt_('http://terminusdb.com/schema/xdd#url',S^^_, Reason) :-
    (   \+ (atom_codes(S,C), phrase(xsd_parser:url,C,[])),
        term_to_atom(S,A)
    ->  Reason = json{
                     '@type' : 'vio:ViolationWithDatatypeObject',
                     'vio:message' : 'Not a valid URL',
                     'vio:literal' : json{ '@type' : 'xsd:anySimpleType', '@value' : A},
                     'vio:base_type' : json{ '@type' : 'xsd:string', '@value' : 'xdd:url'}
                 }
    ).
refute_basetype_elt_('http://terminusdb.com/schema/xdd#email',S^^_, Reason) :-
    (   \+ (atom_codes(S,C), phrase(xsd_parser:email,C,[])),
        term_to_atom(S,A)
    ->  Reason = json{
                     '@type' : 'vio:ViolationWithDatatypeObject',
                     'vio:message' : 'Not a valid email address',
                     'vio:literal' : json{ '@type' : 'xsd:anySimpleType', '@value' : A},
                     'vio:base_type' : json{ '@type' : 'xsd:string', '@value' : 'xdd:email'}
                 }
    ).
refute_basetype_elt_('http://terminusdb.com/schema/xdd#json',S^^_, Reason) :-
    (   \+ (catch(atom_json_dict(S,_,[]),_,fail)),
        term_to_atom(S,A)
    ->  Reason = json{
                     '@type' : 'vio:ViolationWithDatatypeObject',
                     'vio:message' : 'Not a valid json object',
                     'vio:literal' : json{ '@type' : 'xsd:anySimpleType', '@value' : A},
                     'vio:base_type' : json{ '@type' : 'xsd:string', '@value' : 'xdd:json'}
                 }
    ).
refute_basetype_elt_('http://www.w3.org/2001/XMLSchema#boolean',S^^_,Reason) :-
    (   \+ is_boolean(S),
        term_to_atom(S,A)
    ->  Reason = json{
                     '@type' : 'vio:ViolationWithDatatypeObject',
                     'vio:message' : 'Not a well formed boolean.',
                     'vio:literal' : json{ '@type' : 'xsd:anySimpleType', '@value' : A},
                     'vio:base_type' : json{ '@type' : 'xsd:string', '@value' : 'xsd:boolean'}
                 }
    ).
refute_basetype_elt_('http://www.w3.org/2001/XMLSchema#decimal',S^^_,Reason) :-
    (   \+ number(S),
        term_to_atom(S,A)
    ->  Reason = json{
                     '@type' : 'vio:ViolationWithDatatypeObject',
                     'vio:message' : 'Not a well formed decimal.',
                     'vio:literal' : json{ '@type' : 'xsd:anySimpleType', '@value' : A},
                     'vio:base_type' : json{ '@type' : 'xsd:string', '@value' : 'xsd:decimal'}
                 }
    ).
refute_basetype_elt_('http://www.w3.org/2001/XMLSchema#integer',S^^_,Reason) :-
    (   \+ integer(S),
        term_to_atom(S,A)
    ->  Reason = json{
                     '@type' : 'vio:ViolationWithDatatypeObject',
                     'vio:message' : 'Not a well formed integer.',
                     'vio:literal' : json{ '@type' : 'xsd:anySimpleType', '@value' : A},
                     'vio:base_type' : json{ '@type' : 'xsd:string', '@value' : 'xsd:integer'}
                 }
    ).
refute_basetype_elt_('http://www.w3.org/2001/XMLSchema#double',S^^_,Reason) :-
    (   \+ is_double(S),
        term_to_atom(S,A)
    ->  Reason = json{
                     '@type' : 'vio:ViolationWithDatatypeObject',
                     'vio:message' : 'Not a well formed double.',
                     'vio:literal' : json{ '@type' : 'xsd:anySimpleType', '@value' : A},
                     'vio:base_type' : json{ '@type' : 'xsd:string', '@value' : 'xsd:double'}
                 }
    ).
refute_basetype_elt_('http://www.w3.org/2001/XMLSchema#float',S^^_,Reason) :-
    (   \+ is_float(S),
        term_to_atom(S,A)
    ->  Reason = json{
                     '@type' : 'vio:ViolationWithDatatypeObject',
                     'vio:message' : 'Not a well formed float.',
                     'vio:literal' : json{ '@type' : 'xsd:anySimpleType', '@value' : A},
                     'vio:base_type' : json{ '@type' : 'xsd:string', '@value' : 'xsd:float'}
                 }
    ).
refute_basetype_elt_('http://www.w3.org/2001/XMLSchema#time',S^^_,Reason) :-
    (   \+ is_time(S),
        term_to_atom(S,A)
    ->  Reason = json{
                     '@type' : 'vio:ViolationWithDatatypeObject',
                     'vio:message' : 'Not a well formed xsd:time',
                     'vio:literal' : json{ '@type' : 'xsd:anySimpleType', '@value' : A},
                     'vio:base_type' : json{ '@type' : 'xsd:string', '@value' : 'xsd:time'}
                 }
    ).
refute_basetype_elt_('http://www.w3.org/2001/XMLSchema#date',S^^_,Reason) :-
    (   \+ is_date(S),
        term_to_atom(S,A)
    ->  Reason = json{
                     '@type' : 'vio:ViolationWithDatatypeObject',
                     'vio:message' : 'Not a well formed xsd:date.',
                     'vio:literal' : json{ '@type' : 'xsd:anySimpleType', '@value' : A},
                     'vio:base_type' : json{ '@type' : 'xsd:string', '@value' : 'xsd:date'}
                 }
    ).
refute_basetype_elt_('http://www.w3.org/2001/XMLSchema#dateTime', S^^_,Reason) :-
    (   \+ is_date_time(S),
        term_to_atom(S,A)
    ->  Reason = json{
                     '@type' : 'vio:ViolationWithDatatypeObject',
                     'vio:message' : 'Not a well formed xsd:dateTime : parameter out of range.',
                     'vio:literal' : json{ '@type' : 'xsd:anySimpleType', '@value' : A},
                     'vio:base_type' : json{ '@type' : 'xsd:string', '@value' : 'xsd:dateTime'}
                 }
    ).
refute_basetype_elt_('http://www.w3.org/2001/XMLSchema#gYear',S^^_,Reason) :-
    (   \+ is_gyear(S),
        term_to_atom(S,A)
    ->  Reason = json{
                     '@type' : 'vio:ViolationWithDatatypeObject',
                     'vio:message' : 'Not a well formed xsd:gYear',
                     'vio:literal' : json{ '@type' : 'xsd:anySimpleType', '@value' : A},
                     'vio:base_type' : json{ '@type' : 'xsd:string', '@value' : 'xsd:gYear'}
                 }
    ).
refute_basetype_elt_('http://www.w3.org/2001/XMLSchema#gMonth',S^^_,Reason) :-
    (   \+ is_gmonth(S),
        term_to_atom(S,A)
    ->  Reason = json{
                     '@type' : 'vio:ViolationWithDatatypeObject',
                     'vio:message' : 'Not a well formed xsd:Month',
                     'vio:literal' : json{ '@type' : 'xsd:anySimpleType', '@value' : A},
                     'vio:base_type' : json{ '@type' : 'xsd:string', '@value' : 'xsd:gMonth'}
                 }
    ).
refute_basetype_elt_('http://www.w3.org/2001/XMLSchema#gDay',S^^_,Reason) :-
    (   \+ is_gday(S),
        term_to_atom(S,A)
    ->  Reason = json{
                     '@type' : 'vio:ViolationWithDatatypeObject',
                     'vio:message' : 'Not a well formed xsd:gMonth',
                     'vio:literal' : json{ '@type' : 'xsd:anySimpleType', '@value' : A},
                     'vio:base_type' : json{ '@type' : 'xsd:string', '@value' : 'xsd:gMonth'}
                 }
    ).
refute_basetype_elt_('http://www.w3.org/2001/XMLSchema#gYearMonth',S^^_,Reason) :-
    (   \+ is_gyear_month(S),
        term_to_atom(S,A)
    ->  Reason = json{
                     '@type' : 'vio:ViolationWithDatatypeObject',
                     'vio:message' : 'Not a well formed xsd:gYearMonth',
                     'vio:literal' : json{ '@type' : 'xsd:anySimpleType', '@value' : A},
                     'vio:base_type' : json{ '@type' : 'xsd:string', '@value' : 'xsd:gYearMonth'}
                 }
    ).
refute_basetype_elt_('http://www.w3.org/2001/XMLSchema#gMonthDay',S^^_,Reason) :-
    (   \+ is_gmonth_day(S),
        term_to_atom(S,A)
    ->  Reason = json{
                     '@type' : 'vio:ViolationWithDatatypeObject',
                     'vio:message' : 'Not a well formed xsd:gYearMonth',
                     'vio:literal' : json{ '@type' : 'xsd:anySimpleType', '@value' : A},
                     'vio:base_type' : json{ '@type' : 'xsd:string', '@value' : 'xsd:gMonthDay'}
                 }
    ).
refute_basetype_elt_('http://www.w3.org/2001/XMLSchema#duration',S^^_,Reason) :-
    (   \+ is_duration(S),
        term_to_atom(S,A)
    ->  Reason = json{
                     '@type' : 'vio:ViolationWithDatatypeObject',
                     'vio:message' : 'Not a well formed xsd:duration',
                     'vio:literal' : json{ '@type' : 'xsd:anySimpleType', '@value' : A},
                     'vio:base_type' : json{ '@type' : 'xsd:string', '@value' : 'xsd:duration'}
                 }
    ).
refute_basetype_elt_('http://www.w3.org/2001/XMLSchema#byte',S^^_,Reason) :-
    (   \+ is_byte(S),
        term_to_atom(S,A)
    ->  Reason = json{
                     '@type' : 'vio:ViolationWithDatatypeObject',
                     'vio:message' : 'Not a well formed xsd:byte',
                     'vio:literal' : json{ '@type' : 'xsd:anySimpleType', '@value' : A},
                     'vio:base_type' : json{ '@type' : 'xsd:string', '@value' : 'xsd:byte'}
                 }
    ).
refute_basetype_elt_('http://www.w3.org/2001/XMLSchema#short',S^^_,Reason) :-
    (   \+ is_short(S),
        term_to_atom(S,A)
    ->  Reason = json{
                     '@type' : 'vio:ViolationWithDatatypeObject',
                     'vio:message' : 'Not a well formed xsd:short',
                     'vio:literal' : json{ '@type' : 'xsd:anySimpleType', '@value' : A},
                     'vio:base_type' : json{ '@type' : 'xsd:string', '@value' : 'xsd:short'}
                 }
    ).
refute_basetype_elt_('http://www.w3.org/2001/XMLSchema#int',S^^_,Reason) :-
    (   \+ is_int(S),
        term_to_atom(S,A)
    ->  Reason = json{
                     '@type' : 'vio:ViolationWithDatatypeObject',
                     'vio:message' : 'Not a well formed xsd:int',
                     'vio:literal' : json{ '@type' : 'xsd:anySimpleType', '@value' : A},
                     'vio:base_type' : json{ '@type' : 'xsd:string', '@value' : 'xsd:int'}
                 }
    ).
refute_basetype_elt_('http://www.w3.org/2001/XMLSchema#long',S^^_,Reason) :-
    (   \+ is_long(S),
        term_to_atom(S,A)
    ->  Reason = json{
                     '@type' : 'vio:ViolationWithDatatypeObject',
                     'vio:message' : 'Not a well formed xsd:long',
                     'vio:literal' : json{ '@type' : 'xsd:anySimpleType', '@value' : A},
                     'vio:base_type' : json{ '@type' : 'xsd:string', '@value' : 'xsd:long'}
                 }
    ).
refute_basetype_elt_('http://www.w3.org/2001/XMLSchema#unsignedByte',S^^_,Reason) :-
    (   \+ is_unsigned_byte(S),
        term_to_atom(S,A)
    ->  Reason = json{
                     '@type' : 'vio:ViolationWithDatatypeObject',
                     'vio:message' : 'Not a well formed xsd:unsignedByte',
                     'vio:literal' : json{ '@type' : 'xsd:anySimpleType', '@value' : A},
                     'vio:base_type' : json{ '@type' : 'xsd:string', '@value' : 'xsd:unsignedByte'}
                 }
    ).
refute_basetype_elt_('http://www.w3.org/2001/XMLSchema#unsignedShort',S^^_,Reason) :-
    (   \+ is_unsigned_short(S),
        term_to_atom(S,A)
    ->  Reason = json{
                     '@type' : 'vio:ViolationWithDatatypeObject',
                     'vio:message' : 'Not a well formed xsd:unsignedShort',
                     'vio:literal' : json{ '@type' : 'xsd:anySimpleType', '@value' : A},
                     'vio:base_type' : json{ '@type' : 'xsd:string', '@value' : 'xsd:unsignedShort'}
                 }
    ).
refute_basetype_elt_('http://www.w3.org/2001/XMLSchema#unsignedInt',S^^_,Reason) :-
    (   \+ is_unsigned_int(S),
        term_to_atom(S,A)
    ->  Reason = json{
                     '@type' : 'vio:ViolationWithDatatypeObject',
                     'vio:message' : 'Not a well formed xsd:unsignedInt',
                     'vio:literal' : json{ '@type' : 'xsd:anySimpleType', '@value' : A},
                     'vio:base_type' : json{ '@type' : 'xsd:string', '@value' : 'xsd:unsignedInt'}
                 }
    ).
refute_basetype_elt_('http://www.w3.org/2001/XMLSchema#unsignedLong',S^^_,Reason) :-
    (   \+ is_unsigned_long(S),
        term_to_atom(S,A)
    ->  Reason = json{
                     '@type' : 'vio:ViolationWithDatatypeObject',
                     'vio:message' : 'Not a well formed xsd:unsignedLong',
                     'vio:literal' : json{ '@type' : 'xsd:anySimpleType', '@value' : A},
                     'vio:base_type' : json{ '@type' : 'xsd:string', '@value' : 'xsd:unsignedLong'}
                 }
    ).
refute_basetype_elt_('http://www.w3.org/2001/XMLSchema#positiveInteger',S^^_,Reason) :-
    (   \+ is_positive_integer(S),
        term_to_atom(S,A)
    ->  Reason = json{
                     '@type' : 'vio:ViolationWithDatatypeObject',
                     'vio:message' : 'Not a well formed xsd:positiveInteger',
                     'vio:literal' : json{ '@type' : 'xsd:anySimpleType', '@value' : A},
                     'vio:base_type' : json{ '@type' : 'xsd:string', '@value' : 'xsd:positiveInteger'}
                 }
    ).
refute_basetype_elt_('http://www.w3.org/2001/XMLSchema#nonNegativeInteger',S^^_,Reason) :-
    (   \+ is_nonnegative_integer(S),
        term_to_atom(S,A)
    ->  Reason = json{
                     '@type' : 'vio:ViolationWithDatatypeObject',
                     'vio:message' : 'Not a well formed xsd:nonNegativeInteger',
                     'vio:literal' : json{ '@type' : 'xsd:anySimpleType', '@value' : A},
	                 'vio:base_type' : json{ '@type' : 'xsd:string', '@value' : 'xsd:nonNegativeInteger'}
                 }
    ).
refute_basetype_elt_('http://www.w3.org/2001/XMLSchema#negativeInteger',S^^_,Reason) :-
    (   \+ is_negative_integer(S),
        term_to_atom(S,A)
    ->  Reason = json{
                     '@type' : 'vio:ViolationWithDatatypeObject',
                     'vio:message' : 'Not a well formed xsd:negativeInteger',
                     'vio:literal' : json{ '@type' : 'xsd:anySimpleType', '@value' : A},
                     'vio:base_type' : json{ '@type' : 'xsd:string', '@value' : 'xsd:negativeInteger'}
                 }
    ).
refute_basetype_elt_('http://www.w3.org/2001/XMLSchema#nonPositiveInteger',S^^_,Reason) :-
    (   \+ is_nonpositive_integer(S),
        term_to_atom(S,A)
    ->  Reason = json{
                     '@type' : 'vio:ViolationWithDatatypeObject',
                     'vio:message' : 'Not a well formed xsd:nonPositiveInteger',
                     'vio:literal' : json{ '@type' : 'xsd:anySimpleType', '@value' : A},
                     'vio:base_type' : json{ '@type' : 'xsd:string', '@value' : 'xsd:nonPositiveInteger'}
                 }
    ).
refute_basetype_elt_('http://www.w3.org/2001/XMLSchema#base64Binary',S^^_,Reason) :-
    (   \+ (atom_codes(S,C), phrase(xsd_parser:base64Binary,C,[])),
        term_to_atom(S,A)
    ->  Reason = json{
                     '@type' : 'vio:ViolationWithDatatypeObject',
                     'vio:message' : 'Not a well formed xsd:base64Binary',
                     'vio:literal' : json{ '@type' : 'xsd:anySimpleType', '@value' : A},
                     'vio:base_type' : json{ '@type' : 'xsd:string', '@value' : 'xsd:base64Binary'}
                 }
    ).
refute_basetype_elt_('http://www.w3.org/2001/XMLSchema#hexBinary',S^^_,Reason) :-
    (   \+ (atom_codes(S,C), phrase(xsd_parser:hexBinary,C,[])),
        term_to_atom(S,A)
    ->  Reason = json{
                     '@type' : 'vio:ViolationWithDatatypeObject',
                     'vio:message' : 'Not a well formed xsd:hexBinary',
                     'vio:literal' : json{ '@type' : 'xsd:anySimpleType', '@value' : A},
                     'vio:base_type' : json{ '@type' : 'xsd:string', '@value' : 'xsd:hexBinary'}
                 }
    ).
refute_basetype_elt_('http://www.w3.org/2001/XMLSchema#anyURI',S^^_,Reason) :-
    (   \+ uri_components(S,_),
        term_to_atom(S,A)
    ->  Reason = json{
                     '@type' : 'vio:ViolationWithDatatypeObject',
                     'vio:message' : 'Not a well formed xsd:anyUri',
                     'vio:literal' : json{ '@type' : 'xsd:anySimpleType', '@value' : A},
                     'vio:base_type' : json{ '@type' : 'xsd:string', '@value' : 'xsd:anyURI'}
                 }
    ).
refute_basetype_elt_('http://www.w3.org/2001/XMLSchema#language',S^^_,Reason) :-
    (   \+ (atom_codes(S,C), phrase(xsd_parser:language, C, [])),
        term_to_atom(S,A)
    ->  Reason = json{
                     '@type' : 'vio:ViolationWithDatatypeObject',
                     'vio:message' : 'Not a well formed xsd:language',
                     'vio:literal' : json{ '@type' : 'xsd:anySimpleType', '@value' : A},
                     'vio:base_type' : json{ '@type' : 'xsd:string', '@value' : 'xsd:language'}
                 }
    ).
refute_basetype_elt_('http://www.w3.org/2001/XMLSchema#normalizedString',S^^_,Reason) :-
    (   \+  (atom_codes(S,C), phrase(xsd_parser:normalizedString,C, [])),
        term_to_atom(S,A)
    ->  Reason = json{
                     '@type' : 'vio:ViolationWithDatatypeObject',
                     'vio:message' : 'Not a well formed xsd:normalizedString',
                     'vio:literal' : json{ '@type' : 'xsd:anySimpleType', '@value' : A},
                     'vio:base_type' : json{ '@type' : 'xsd:string', '@value' : 'xsd:normalizedString'}
                 }
    ).
refute_basetype_elt_('http://www.w3.org/2001/XMLSchema#token',S^^_,Reason) :-
    (   \+  (atom_codes(S,C), phrase(xsd_parser:normalizedString,C, [])),
        term_to_atom(S,A)
    ->  Reason = json{
                     '@type' : 'vio:ViolationWithDatatypeObject',
                     'vio:message' : 'Not a well formed xsd:token',
                     'vio:literal' : json{ '@type' : 'xsd:anySimpleType', '@value' : A},
                     'vio:base_type' : json{ '@type' : 'xsd:string', '@value' : 'xsd:token'}
                 }
    ).
refute_basetype_elt_('http://www.w3.org/2001/XMLSchema#NMTOKEN',S^^_,Reason) :-
    (   \+  (atom_codes(S,C), phrase(xsd_parser:nmtoken,C, [])),
        term_to_atom(S,A)
    ->  Reason = json{
                     '@type' : 'vio:ViolationWithDatatypeObject',
                     'vio:message' : 'Not a well formed xsd:NMTOKEN',
                     'vio:literal' : json{ '@type' : 'xsd:anySimpleType', '@value' : A},
                     'vio:base_type' : json{ '@type' : 'xsd:string', '@value' : 'xsd:NMTOKEN'}
                 }
    ).
refute_basetype_elt_('http://www.w3.org/2001/XMLSchema#Name',S^^_,Reason) :-
    (   \+  (atom_codes(S,C), phrase(xsd_parser:name,C, [])),
        term_to_atom(S,A)
    ->  Reason = json{
                     '@type' : 'vio:ViolationWithDatatypeObject',
                     'vio:message' : 'Not a well formed xsd:Name',
                     'vio:literal' : json{ '@type' : 'xsd:anySimpleType', '@value' : A},
                     'vio:base_type' : json{ '@type' : 'xsd:string', '@value' : 'xsd:Name'}
                 }
    ).
refute_basetype_elt_('http://www.w3.org/2001/XMLSchema#NCName',S^^_,Reason) :-
    (   \+  (atom_codes(S,C), phrase(xsd_parser:ncname,C, [])),
        term_to_atom(S,A)
    ->  Reason = json{
                     '@type' : 'vio:ViolationWithDatatypeObject',
                     'vio:message' : 'Not a well formed xsd:NCName',
                     'vio:literal' : json{ '@type' : 'xsd:anySimpleType', '@value' : A},
                     'vio:base_type' : json{ '@type' : 'xsd:string', '@value' : 'xsd:NCName'}
                 }
    ).
refute_basetype_elt_('http://www.w3.org/2001/XMLSchema#QName',S^^_,Reason) :-
    (   \+  (split_clark(S,_Ns,Local), is_ncname(Local)),
        term_to_atom(S,A)
    ->  Reason = json{
                     '@type' : 'vio:ViolationWithDatatypeObject',
                     'vio:message' : 'Not a well formed xsd:QName',
                     'vio:literal' : json{ '@type' : 'xsd:anySimpleType', '@value' : A},
                     'vio:base_type' : json{ '@type' : 'xsd:string', '@value' : 'xsd:QName'}
                 }
    ).
refute_basetype_elt_('https://xbrl.org/2021SQName',S^^_,Reason) :-
    (   \+  (split_clark(S,_Ns,Local), non_whitespace(Local)),
        term_to_atom(S,A)
    ->  Reason = json{
                     '@type' : 'vio:ViolationWithDatatypeObject',
                     'vio:message' : 'Not a well formed xbrl:SQName',
                     'vio:literal' : json{ '@type' : 'xsd:anySimpleType', '@value' : A},
                     'vio:base_type' : json{ '@type' : 'xsd:string', '@value' : 'xbrl:SQName'}
                 }
    ).
refute_basetype_elt_('http://www.w3.org/1999/02/22-rdf-syntax-ns#PlainLiteral',T,Reason) :-
    (   \+ (atom(T) ; string(T)),
        term_to_atom(T,A)
    ->  Reason = json{
                     '@type' : 'vio:ViolationWithDatatypeObject',
                     'vio:message' : 'Not a well formed rdf:PlainLiteral',
                     'vio:literal' : json{ '@type' : 'xsd:anySimpleType', '@value' : A},
                     'vio:base_type' : json{ '@type' : 'xsd:string', '@value' : 'rdf:PlainLiteral'}
                 }
    ).

:- begin_tests(basetype_literal_validation).

test('xsd:float accepts integral input', [fail]) :-
    refute_basetype_elt(5^^'http://www.w3.org/2001/XMLSchema#float',
                        'http://www.w3.org/2001/XMLSchema#float',
                        _Reason).

test('xsd:float accepts a float in range', [fail]) :-
    refute_basetype_elt(5.5^^'http://www.w3.org/2001/XMLSchema#float',
                        'http://www.w3.org/2001/XMLSchema#float',
                        _Reason).

test('xsd:float rejects values beyond the finite f32 range', []) :-
    refute_basetype_elt(1e40^^'http://www.w3.org/2001/XMLSchema#float',
                        'http://www.w3.org/2001/XMLSchema#float',
                        _Reason).

test('xsd:double accepts integral input', [fail]) :-
    refute_basetype_elt(5^^'http://www.w3.org/2001/XMLSchema#double',
                        'http://www.w3.org/2001/XMLSchema#double',
                        _Reason).

test('xsd:double rejects a non-numeric input', []) :-
    refute_basetype_elt("not a number"^^'http://www.w3.org/2001/XMLSchema#double',
                        'http://www.w3.org/2001/XMLSchema#double',
                        _Reason).

test('xsd:int accepts the i32 bounds', [fail]) :-
    refute_basetype_elt(2147483647^^'http://www.w3.org/2001/XMLSchema#int',
                        'http://www.w3.org/2001/XMLSchema#int',
                        _Reason).

test('xsd:int rejects values above the i32 bound', []) :-
    refute_basetype_elt(2147483648^^'http://www.w3.org/2001/XMLSchema#int',
                        'http://www.w3.org/2001/XMLSchema#int',
                        _Reason).

test('xsd:long accepts the i64 bounds', [fail]) :-
    refute_basetype_elt(9223372036854775807^^'http://www.w3.org/2001/XMLSchema#long',
                        'http://www.w3.org/2001/XMLSchema#long',
                        _Reason).

test('xsd:long rejects values above the i64 bound', []) :-
    refute_basetype_elt(9223372036854775808^^'http://www.w3.org/2001/XMLSchema#long',
                        'http://www.w3.org/2001/XMLSchema#long',
                        _Reason).

test('xsd:unsignedInt accepts the u32 bound', [fail]) :-
    refute_basetype_elt(4294967295^^'http://www.w3.org/2001/XMLSchema#unsignedInt',
                        'http://www.w3.org/2001/XMLSchema#unsignedInt',
                        _Reason).

test('xsd:unsignedInt rejects values above the u32 bound', []) :-
    refute_basetype_elt(4294967296^^'http://www.w3.org/2001/XMLSchema#unsignedInt',
                        'http://www.w3.org/2001/XMLSchema#unsignedInt',
                        _Reason).

test('xsd:unsignedLong accepts the u64 bound', [fail]) :-
    refute_basetype_elt(18446744073709551615^^'http://www.w3.org/2001/XMLSchema#unsignedLong',
                        'http://www.w3.org/2001/XMLSchema#unsignedLong',
                        _Reason).

test('xsd:unsignedLong rejects values above the u64 bound', []) :-
    refute_basetype_elt(18446744073709551616^^'http://www.w3.org/2001/XMLSchema#unsignedLong',
                        'http://www.w3.org/2001/XMLSchema#unsignedLong',
                        _Reason).

:- end_tests(basetype_literal_validation).

:- begin_tests(reference_check, [concurrent(true)]).

:- use_module(core(util/test_utils)).
:- use_module(core(document)).

reference_check_schema('
{ "@base": "terminusdb:///data/",
  "@schema": "terminusdb:///schema#",
  "@type": "@context" }

{ "@type" : "Class", "@id" : "Right" }

{ "@type" : "Class", "@id" : "Below", "@inherits" : "Right" }

{ "@type" : "Class", "@id" : "Lower", "@inherits" : "Below" }

{ "@type" : "Class", "@id" : "Wrong" }

{ "@type" : "Class", "@id" : "Holder",
  "one" : { "@type" : "Optional", "@class" : "Right" },
  "many" : { "@type" : "Set", "@class" : "Right" },
  "list" : { "@type" : "List", "@class" : "Right" },
  "array" : { "@type" : "Array", "@class" : "Right" } }
').

with_reference_check_store(Desc, State) :-
    setup_temp_store(State),
    test_document_label_descriptor(Desc),
    write_schema(reference_check_schema, Desc),
    with_test_transaction(
        Desc, C,
        forall(member(Class/Name, ['Right'/r, 'Below'/b, 'Lower'/l, 'Wrong'/w]),
               (   format(string(Id), "~w/~w", [Class, Name]),
                   insert_document(C, _{ '@type' : Class, '@id' : Id }, _)))).

holder(Desc, Id, Property, Value) :-
    dict_create(Document, _, ['@type'-"Holder", '@id'-Id, Property-Value]),
    with_test_transaction(Desc, C, insert_document(C, Document, _)).

refused_holder(Desc, Property, Value, Witness) :-
    catch((   holder(Desc, "Holder/x", Property, Value),
              Witness = accepted
          ),
          error(schema_check_failure([Witness|_]), _),
          true).

test(a_link_to_another_class_is_refused_with_its_place,
     [setup(with_reference_check_store(Desc, State)),
      cleanup(teardown_temp_store(State))]) :-
    refused_holder(Desc, one, "Wrong/w", Witness),
    Expected = witness{ '@type' : instance_not_of_class,
                        class : 'terminusdb:///schema#Right',
                        actual_class : 'terminusdb:///schema#Wrong',
                        instance : 'terminusdb:///data/Wrong/w',
                        subject : 'terminusdb:///data/Holder/x',
                        predicate : 'terminusdb:///schema#one' },
    assertion(Witness = Expected).

test(a_member_of_another_class_is_refused_wherever_it_is,
     [setup(with_reference_check_store(Desc, State)),
      cleanup(teardown_temp_store(State)),
      forall(member(Property-Type,
                    [many-instance_not_of_class,
                     list-list_element_of_wrong_type,
                     array-array_instance_not_of_class])),
      Refused == Type]) :-
    refused_holder(Desc, Property, ["Right/r", "Below/b", "Wrong/w"], Witness),
    get_dict('@type', Witness, Refused).

test(a_link_to_the_class_or_one_below_it_is_accepted,
     [setup(with_reference_check_store(Desc, State)),
      cleanup(teardown_temp_store(State)),
      forall(member(Property, [many, list, array]))]) :-
    holder(Desc, "Holder/x", Property, ["Right/r", "Below/b", "Lower/l"]).

test(a_link_to_no_document_keeps_its_own_witness,
     [setup(with_reference_check_store(Desc, State)),
      cleanup(teardown_temp_store(State)),
      Refused == references_untyped_object]) :-
    refused_holder(Desc, one, "Right/none", Witness),
    get_dict('@type', Witness, Refused).

test(every_cell_of_a_long_list_leads_to_its_one_holder,
     [setup(with_reference_check_store(Desc, State)),
      cleanup(teardown_temp_store(State))]) :-
    findall("Right/r", between(1, 3000, _), Members),
    holder(Desc, "Holder/x", list, Members),
    open_descriptor(Desc, Transaction),
    link_check(Transaction, Check),
    Check = check(_, Layer, _, _),
    cell_predicate_ids(Layer, First_Id, _),
    findall(Cell, id_triple(Layer, Cell, First_Id, _), Cells),
    assertion(length(Cells, 3000)),
    holders_of_cells(Check, Cells, Holders),
    assertion(Holders = [holder(_, _, _)]).

test(the_check_of_a_changed_cell_does_not_grow_with_its_list,
     [setup(with_reference_check_store(Desc, State)),
      cleanup(teardown_temp_store(State))]) :-
    findall("Right/r", between(1, 3000, _), Rights),
    append(Rights, ["Below/b"], Members),
    holder(Desc, "Holder/x", list, Members),
    with_test_transaction(
        Desc, C,
        ask(C, ( t(Cell, rdf:first, 'Below/b'),
                 delete(Cell, rdf:first, 'Below/b'),
                 insert(Cell, rdf:first, 'Lower/l') ))),
    open_descriptor(Desc, Transaction),
    statistics(inferences, Before),
    \+ refute_added_member(Transaction, _),
    statistics(inferences, After),
    assertion(After - Before < 3000).

test(a_list_that_comes_back_to_itself_ends) :-
    Seen = seen(a, 1, 1),
    Next_Cell = _{ a : b, b : c, c : d, d : b },
    follow_cells(Next_Cell, a, Seen, 0, Steps),
    assertion(Steps < 12).

follow_cells(Next_Cell, Cell, Seen, Steps, Total) :-
    get_dict(Cell, Next_Cell, Next),
    Steps < 100,
    (   next_in_acyclic_list(Next, Seen, Next_Seen)
    ->  Next_Steps is Steps + 1,
        follow_cells(Next_Cell, Next, Next_Seen, Next_Steps, Total)
    ;   Total = Steps
    ).

:- end_tests(reference_check).
