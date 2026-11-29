:- module('document/json_rdf', [
              is_json_document_type/1,
              is_json_subdocument_type/1,
              json_document_triple/3,
              json_subdocument_triple/2,
              json_subdocument_triple/4,
              assign_json_document_id/2,
              get_json_object/3,
              graph_get_json_object/3,
              insert_json_object/3,
              delete_json_object/3
          ]).

:- use_module(core(util)).
:- use_module(core(query)).
:- use_module(core(triple)).
:- use_module(core(transaction)).
:- use_module(core(document/json)).
:- use_module(core(document/instance)).
:- use_module(core(document/schema)).

:- use_module(library(lists)).
:- use_module(library(pcre)).
:- use_module(library(uri)).
:- use_module(library(plunit)).
% higher order
:- use_module(library(apply)).
:- use_module(library(yall)).
:- use_module(library(apply_macros)).

is_json_document_type(Type) :-
    global_prefix_expand(sys:'JSONDocument', Type).

is_json_subdocument_type(Type) :-
    global_prefix_expand(sys:'JSON', Type).

/** <module> JSON RDF
 **/
json_data_prefix('terminusdb:///json/').

json_type_rdf_type(X,R),
nonvar(X),
X = _^^T,
atom(T) =>
    % Pre-typed wire literal (e.g. 247r2^^xsd:decimal from the preserve
    % parser) — already a valid literal; process it as-is.
    R = X.
json_type_rdf_type(X,R),
string(X) =>
    % Strings are stored as xsd:string by default
    % Note: @@id and @@type values should be treated as xsd:anyURI when validated at dict level
    global_prefix_expand(xsd:string, T),
    R = X^^T.
json_type_rdf_type(X,R),
rational(X) =>
    % Prolog rational from Rust parser (e.g., r(123456, 1000) for 123.456)
    % Evaluate to decimal value and store as xsd:decimal with full precision
    Val is X,  % Evaluates r(123456, 1000) to 123.456
    global_prefix_expand(xsd:decimal, T),
    R = Val^^T.
json_type_rdf_type(X,R),
float(X) =>
    global_prefix_expand(xsd:double, T),
    R = X^^T.
json_type_rdf_type(X,R),
number(X) =>
    global_prefix_expand(xsd:decimal, T),
    R = X^^T.
json_type_rdf_type(X,R),
atom(X),
memberchk(X,[true,false]) =>
    global_prefix_expand(xsd:boolean, T),
    R = X^^T.
json_type_rdf_type(X,R),
atom(X),
X = null =>
    global_prefix_expand(xsd:token, T),
    R = X^^T.

%% Content-addressed node hashing for raw JSON values.
%% The digest input bytes are identical to the historical incremental
%% sha_hash_ctx encoding ("Dict(" prop "-" childhash ... ")"), but the
%% string is assembled once and hashed in Rust: hash_atom+atom_string
%% conversion dominated at ~4.6us per extraction.
json_pieces_hash(Pieces_Rev, Hash) :-
    reverse(Pieces_Rev, Pieces),
    atomics_to_string(Pieces, Input),
    utils:sha1_hex(Input, Hash).

json_document_triple(Dict, Id, Triple),
is_dict(Dict) =>
    global_prefix_expand(sys:'JSONDocument', Sys_JSON_Document),
    global_prefix_expand(rdf:type, Rdf_Type),

    % Validate sys:JSONDocument top-level @id field
    % @id: MUST be string IRI (xsd:anyURI) - strict validation
    % @type: Treated like sys:JSON - permissive (any JSON value), escaped to @@type
    dict_pairs(Dict, _, Pairs),
    (   member('@id'-Doc_Id_Value, Pairs)
    ->  do_or_die(
            string(Doc_Id_Value),
            error(invalid_jsondocument_at_id_must_be_iri(Doc_Id_Value), _))
    ;   true
    ),

    (   Triple = t(Id, Rdf_Type, Sys_JSON_Document)
    ;   dict_pairs(Dict, _, Pairs),
        member(Property-Value, Pairs),
        uri_encoded(segment, Property, Encoded_Property),
        global_prefix_expand(json:Encoded_Property, Expanded_Property),

        json_subdocument_triple(Value, X),
        (   X = t(_,_,_)
        ->  Triple = X
        ;   X = hash(_Inner_Hash, Link),
            Triple = t(Id, Expanded_Property, Link))).

json_subdocument_triple(Id, Property, Dict, Triple) :-
    json_subdocument_triple(Dict, Triple_Or_Hash),
    (   Triple_Or_Hash = t(_,_,_)
    ->  Triple = Triple_Or_Hash
    ;   Triple_Or_Hash = hash(_, Node),
        Triple = t(Id, Property, Node)).

json_subdocument_triple(Dict, Triple_Or_Hash),
is_dict(Dict) =>
    % sys:JSON nested dicts: pure JSON storage with no special treatment
    % @@id and @@type are stored as-is like any other JSON values
    dict_pairs(Dict, _, Pairs),
    State = state(["Dict("],[]),
    (   member(Property-Value, Pairs),
        json_subdocument_triple(Value, X),
        (   X = t(_,_,_)
        ->  Triple_Or_Hash = X
        ;   X = hash(Inner_Hash, Link),
            State = state(Pieces_In,Members_In),
            uri_encoded(segment, Property, Encoded_Property),
            global_prefix_expand(json:Encoded_Property, Expanded_Property),
            atom_string(Encoded_Property, Encoded_Property_String),
            term_string(Encoded_Property_String, Encoded_Property_String_Quoted),
            Pieces_Out = [Inner_Hash, "-", Encoded_Property_String_Quoted|Pieces_In],
            Members_Out = [Expanded_Property-Link|Members_In],
            nb_setarg(1, State, Pieces_Out),
            nb_setarg(2, State, Members_Out),
            fail)
    ;   State = state(Pieces_Rev, Members),
        json_pieces_hash([")"|Pieces_Rev], Hash),
        json_data_prefix(Data_Prefix),
        atomic_list_concat([Data_Prefix, 'JSON/SHA1/', Hash], Node),
        (   global_prefix_expand(rdf:type, Rdf_Type),
            global_prefix_expand(sys:'JSON', Json_Type),
            Triple_Or_Hash = t(Node, Rdf_Type, Json_Type)
        ;   member(Property-Link, Members),
            Triple_Or_Hash = t(Node, Property, Link)
        ;   Triple_Or_Hash = hash(Hash, Node))).
json_subdocument_triple(List, Triple_Or_Hash),
is_list(List) =>
    reverse(List, Rev),
    global_prefix_expand(rdf:nil, Rdf_Nil),
    Hash = hash(["List("], Rdf_Nil),
    json_list_triple(Rev, Hash, Triple_Or_Hash).
json_subdocument_triple(Val, Triple_Or_Hash) =>
    format(string(Val_Quoted), "~q", [Val]),
    json_pieces_hash([")", Val_Quoted, "val("], Hash),
    json_type_rdf_type(Val, Rdf_Val),
    Triple_Or_Hash = hash(Hash, Rdf_Val).

json_list_triple(Nil, hash(Pieces, Node), Triple_Or_Hash),
Nil == [] =>
    % The hash handed to the parent is the list's content hash: the head
    % cons cell's digest (sha1 of "List(" ++ all element digests ++ ")"),
    % or sha1("List()") for the empty list. The pre-refactor code handed
    % up the raw incremental SHA context string, a serialized C struct
    % containing pointers — process-dependent bytes, so dicts containing
    % lists never had stable node IRIs.
    json_pieces_hash([")"|Pieces], LastHash),
    Triple_Or_Hash = hash(LastHash, Node).
json_list_triple([First|Rest], hash(Pieces_In, Node_In), Triple_Or_Hash) =>
    json_subdocument_triple(First, X),
    (   X = t(_,_,_)
    ->  Triple_Or_Hash = X
    ;   X = hash(Document_Hash, Document_Node),
        % shortcut: cons input is O(len) string concat per cell, fine for
        % typical JSON list sizes; revisit if huge lists hash hot.
        Pieces_Out = [Document_Hash|Pieces_In],
        json_pieces_hash([")"|Pieces_Out], Hash_Out),
        json_data_prefix(Data_Prefix),
        atomic_list_concat([Data_Prefix, 'Cons/SHA1/', Hash_Out], Node_Out),
        global_prefix_expand(rdf:type, Rdf_Type),
        global_prefix_expand(rdf:first, Rdf_First),
        global_prefix_expand(rdf:rest, Rdf_Rest),
        global_prefix_expand(rdf:'List', Rdf_List),
        (   Triple_Or_Hash = t(Node_Out, Rdf_Type, Rdf_List)
        ;   Triple_Or_Hash = t(Node_Out, Rdf_First, Document_Node)
        ;   Triple_Or_Hash = t(Node_Out, Rdf_Rest, Node_In)
        ;   json_list_triple(Rest, hash(Pieces_Out, Node_Out), Triple_Or_Hash))).


assign_json_document_id(Prefixes,Id) :-
    get_dict('@base', Prefixes, Base),
    atom_concat(Base, 'JSONDocument/', Obj_Base),
    idgen_uuid_v7(Obj_Base, Id).

bind_vars(Object) :-
    term_variables(Object, Vars),
    maplist([json]>>true, Vars).

compress_json_field(Key, Prop) :-
    re_matchsub('^http://terminusdb.com/schema/json#(.*)',
                Key, Sub, []),
    get_dict(1, Sub, Encoded_Key),
    uri_encoded(segment, Prop, Encoded_Key).

get_json_object(Desc, Id, JSON) :-
    is_descriptor(Desc),
    !,
    open_descriptor(Desc, Trans),
    get_json_object(Trans, Id, JSON).
get_json_object(Query_Context, Id, JSON) :-
    is_query_context(Query_Context),
    !,
    query_default_collection(Query_Context, TO),
    get_json_object(TO, Id, JSON).
get_json_object(Transaction, Id, JSON) :-
    (   is_transaction(Transaction)
    ;   is_validation_object(Transaction)
    ),
    !,
    database_instance(Transaction, Instance),
    graph_get_json_object(Instance, Id, JSON).

marshall_value(_^^'http://www.w3.org/2001/XMLSchema#token', null) :-
    !.
marshall_value(Value^^_, Value).

graph_get_json_object(_Graph, Id, []) :-
    global_prefix_expand(rdf:nil, Id),
    !.
graph_get_json_object(Graph, Id, [Head|Tail]) :-
    xrdf(Graph, Id, rdf:type, rdf:'List'),
    !,
    xrdf(Graph, Id, rdf:first, First),
    (   marshall_value(First,Head)
    ->  true
    ;   graph_get_json_object(Graph, First, Head)
    ),
    xrdf(Graph, Id, rdf:rest, Rest),
    graph_get_json_object(Graph, Rest, Tail).

graph_get_json_object(Graph, Id, Document) :-
    (   xrdf(Graph, Id, rdf:type, sys:'JSONDocument')
    ;   xrdf(Graph, Id, rdf:type, sys:'JSON')),
    !,
    findall(Prop-Value,
            (   xrdf(Graph, Id, Key, Val_or_Uri),
                (   % Only skip the document's type declaration, not @@type data fields
                    Key = 'http://www.w3.org/1999/02/22-rdf-syntax-ns#type',
                    (   Val_or_Uri = 'http://terminusdb.com/schema/sys#JSON'
                    ;   Val_or_Uri = 'http://terminusdb.com/schema/sys#JSONDocument')
                ->  fail % Skip document type
                ;   marshall_value(Val_or_Uri,Value)
                ->  true % strip type from value
                ;   graph_get_json_object(Graph, Val_or_Uri, Value) % subdocument or list
                ),
                compress_json_field(Key,Prop)
            ),
            Pairs),
    dict_pairs(EscapedDocument, json, Pairs),
    % Unescape @@-prefixed keys back to @-prefixed keys for sys:JSON
    unescape_at_prefixed_keys(EscapedDocument, Document).

% Helper to recursively unescape @@-prefixed keys back to @-prefixed keys (for sys:JSON retrieval)
unescape_at_prefixed_keys(Value, UnescapedValue) :-
    is_dict(Value),
    !,
    dict_pairs(Value, Tag, Pairs),
    maplist([Key-Val, UnescapedKey-UnescapedVal]>>(
        (   atom_string(Key, KeyStr),
            sub_string(KeyStr, 0, 2, _, "@@")
        ->  sub_string(KeyStr, 1, _, 0, Rest),
            atom_string(UnescapedKey, Rest)
        ;   UnescapedKey = Key
        ),
        % Recursively unescape nested dicts
        unescape_at_prefixed_keys(Val, UnescapedVal)
    ), Pairs, UnescapedPairs),
    dict_pairs(UnescapedValue, Tag, UnescapedPairs).
unescape_at_prefixed_keys(Value, UnescapedValue) :-
    is_list(Value),
    !,
    maplist(unescape_at_prefixed_keys, Value, UnescapedValue).
unescape_at_prefixed_keys(Value, Value).

insert_json_object(Query_Context, JSON, Id) :-
    is_query_context(Query_Context),
    !,
    query_default_collection(Query_Context, TO),
    insert_json_object(TO, JSON, Id).
insert_json_object(Transaction, JSON, Id) :-
    database_instance(Transaction, [Instance]),
    database_prefixes(Transaction,Prefixes),
    % If no ID was provided by caller, generate one
    (   var(Id)
    ->  assign_json_document_id(Prefixes,Id)
    ;   true
    ),
    % insert
    forall(
        json_document_triple(JSON, Id, t(S,P,O)),
        insert(Instance, S, P, O, _)
    ).

has_no_other_link(DB, Id, V) :-
    database_instance(DB, I),
    forall(
        xrdf(I, Some, _, V),
        atom_string(Id,Some)
    ).

delete_json_object(Transaction, Id) :-
    delete_json_object(Transaction, true, Id).

delete_json_object(Transaction, Unlink, Id) :-
    is_transaction(Transaction),
    !,
    database_prefixes(Transaction, Prefixes),
    prefix_expand_schema(Id, Prefixes, Id_Ex),
    tabled_get_document_context(Transaction, Context),
    ensure_transaction_has_builder(instance, Transaction),
    '$doc':delete_json_document(Context, Transaction, Id_Ex, Unlink).
delete_json_object(Query_Context, Unlink, Id) :-
    is_query_context(Query_Context),
    !,
    query_default_collection(Query_Context, TO),
    delete_json_object(TO, Unlink, Id).

:- begin_tests(json_rdf, [concurrent(true)]).
:- use_module(core(util/test_utils), [ends_with_uuid_v7/1]).

test(assign_json_document_id,[]) :-
    Prefixes = _{ '@base' : 'foo/' },
    assign_json_document_id(Prefixes,Id),
    atom_concat('foo/JSONDocument/', _, Id),
    ends_with_uuid_v7(Id).

test(unescape_at_prefixed_keys_inside_lists,[]) :-
    unescape_at_prefixed_keys(
        json{ rows: [ json{ '@@id': "x",
                            nested: [ json{ '@@type': "y" } ] } ] },
        Unescaped),
    get_dict(rows, Unescaped, [Row]),
    get_dict('@id', Row, "x"),
    get_dict(nested, Row, [Nested]),
    get_dict('@type', Nested, "y").

test(generate_data_triples,[]) :-
    JSON = json{
               name : "Gavin",
               age : 45,
               hobby: null,
               sex : true
           },
    Prefixes = _{ '@base' : 'foo/' },
    assign_json_document_id(Prefixes,Id),
    findall(
        Triple,
        json_document_triple(JSON, Id, Triple),
        Triples),

    Triples =
    [t(Id,
       'http://www.w3.org/1999/02/22-rdf-syntax-ns#type',
       'http://terminusdb.com/schema/sys#JSONDocument'),
     t(Id,
       'http://terminusdb.com/schema/json#age',
       45^^'http://www.w3.org/2001/XMLSchema#decimal'),
     t(Id,
       'http://terminusdb.com/schema/json#hobby',
       null^^'http://www.w3.org/2001/XMLSchema#token'),
     t(Id,
       'http://terminusdb.com/schema/json#name',
       "Gavin"^^'http://www.w3.org/2001/XMLSchema#string'),
     t(Id,
       'http://terminusdb.com/schema/json#sex',
       true^^'http://www.w3.org/2001/XMLSchema#boolean')
    ].

test(generate_subdocument_triples,[]) :-
    JSON = json{
               name : "Susan",
               friend : json{
                            name : "Gavin",
                            age : 45,
                            hobby: null,
                            sex : true
                        }
           },
    Prefixes = _{ '@base' : 'foo/' },
    assign_json_document_id(Prefixes,Id),
    findall(
        Triple,
        json_document_triple(JSON, Id, Triple),
        Triples),

    Triples =
    [t(Id,
       'http://www.w3.org/1999/02/22-rdf-syntax-ns#type',
       'http://terminusdb.com/schema/sys#JSONDocument'),
     t('terminusdb:///json/JSON/SHA1/b75cadefaf8ec772ec68f8534ab2d2fd9465cf6d',
       'http://www.w3.org/1999/02/22-rdf-syntax-ns#type',
       'http://terminusdb.com/schema/sys#JSON'),
     t('terminusdb:///json/JSON/SHA1/b75cadefaf8ec772ec68f8534ab2d2fd9465cf6d',
       'http://terminusdb.com/schema/json#sex',
       true^^'http://www.w3.org/2001/XMLSchema#boolean'),
     t('terminusdb:///json/JSON/SHA1/b75cadefaf8ec772ec68f8534ab2d2fd9465cf6d',
       'http://terminusdb.com/schema/json#name',
       "Gavin"^^'http://www.w3.org/2001/XMLSchema#string'),
     t('terminusdb:///json/JSON/SHA1/b75cadefaf8ec772ec68f8534ab2d2fd9465cf6d',
       'http://terminusdb.com/schema/json#hobby',
       null^^'http://www.w3.org/2001/XMLSchema#token'),
     t('terminusdb:///json/JSON/SHA1/b75cadefaf8ec772ec68f8534ab2d2fd9465cf6d','http://terminusdb.com/schema/json#age',45^^'http://www.w3.org/2001/XMLSchema#decimal'),
     t(Id,
       'http://terminusdb.com/schema/json#friend',
       'terminusdb:///json/JSON/SHA1/b75cadefaf8ec772ec68f8534ab2d2fd9465cf6d'),
     t(Id,
       'http://terminusdb.com/schema/json#name',
       "Susan"^^'http://www.w3.org/2001/XMLSchema#string')
    ].

test(generate_list_triples,[]) :-
    JSON = json{
               name : "Susan",
               friends : [json{name : "Gavin"},json{name : "Tim"}]
           },
    Prefixes = _{ '@base' : 'foo/' },
    assign_json_document_id(Prefixes,Id),
    findall(
        Triple,
        json_document_triple(JSON, Id, Triple),
        Triples),
    Triples =
    [ t(Id,
		'http://www.w3.org/1999/02/22-rdf-syntax-ns#type',
		'http://terminusdb.com/schema/sys#JSONDocument'),
	  t('terminusdb:///json/JSON/SHA1/c23061edfc1f51ee7a7bf85600e735037010c0d8',
		'http://www.w3.org/1999/02/22-rdf-syntax-ns#type',
		'http://terminusdb.com/schema/sys#JSON'),
	  t('terminusdb:///json/JSON/SHA1/c23061edfc1f51ee7a7bf85600e735037010c0d8',
		'http://terminusdb.com/schema/json#name',
		"Tim"^^'http://www.w3.org/2001/XMLSchema#string'),
	  t('terminusdb:///json/Cons/SHA1/e6dba5bead04d2eab971eed16379d3b915c811b1',
		'http://www.w3.org/1999/02/22-rdf-syntax-ns#type',
		'http://www.w3.org/1999/02/22-rdf-syntax-ns#List'),
	  t('terminusdb:///json/Cons/SHA1/e6dba5bead04d2eab971eed16379d3b915c811b1',
		'http://www.w3.org/1999/02/22-rdf-syntax-ns#first',
		'terminusdb:///json/JSON/SHA1/c23061edfc1f51ee7a7bf85600e735037010c0d8'),
	  t('terminusdb:///json/Cons/SHA1/e6dba5bead04d2eab971eed16379d3b915c811b1',
		'http://www.w3.org/1999/02/22-rdf-syntax-ns#rest',
		'http://www.w3.org/1999/02/22-rdf-syntax-ns#nil'),
	  t('terminusdb:///json/JSON/SHA1/b17a67cefa99604c8fb9840bc22198a4bda93cff',
		'http://www.w3.org/1999/02/22-rdf-syntax-ns#type',
		'http://terminusdb.com/schema/sys#JSON'),
	  t('terminusdb:///json/JSON/SHA1/b17a67cefa99604c8fb9840bc22198a4bda93cff',
		'http://terminusdb.com/schema/json#name',
		"Gavin"^^'http://www.w3.org/2001/XMLSchema#string'),
	  t('terminusdb:///json/Cons/SHA1/1ef375511fd860b6716d56a865ebb6573bcee9aa',
		'http://www.w3.org/1999/02/22-rdf-syntax-ns#type',
		'http://www.w3.org/1999/02/22-rdf-syntax-ns#List'),
	  t('terminusdb:///json/Cons/SHA1/1ef375511fd860b6716d56a865ebb6573bcee9aa',
		'http://www.w3.org/1999/02/22-rdf-syntax-ns#first',
		'terminusdb:///json/JSON/SHA1/b17a67cefa99604c8fb9840bc22198a4bda93cff'),
	  t('terminusdb:///json/Cons/SHA1/1ef375511fd860b6716d56a865ebb6573bcee9aa',
		'http://www.w3.org/1999/02/22-rdf-syntax-ns#rest',
		'terminusdb:///json/Cons/SHA1/e6dba5bead04d2eab971eed16379d3b915c811b1'),
	  t(Id,
		'http://terminusdb.com/schema/json#friends',
		'terminusdb:///json/Cons/SHA1/1ef375511fd860b6716d56a865ebb6573bcee9aa'),
	  t(Id,
		'http://terminusdb.com/schema/json#name',
		"Susan"^^'http://www.w3.org/2001/XMLSchema#string')
	].

% UTF-8 content must hash byte-identically to the historical sha_hash_ctx
% path: Rust hashes the UTF-8 bytes of the assembled input string.
test(generate_utf8_triples,[]) :-
    JSON = json{'naïve_名前': json{'🎉_tag': ["ö-文字", "café"]}},
    findall(
        Triple,
        json_document_triple(JSON, 'x:id', Triple),
        Triples),

    Triples =
    [ t('x:id',
        'http://www.w3.org/1999/02/22-rdf-syntax-ns#type',
        'http://terminusdb.com/schema/sys#JSONDocument'),
      t('terminusdb:///json/Cons/SHA1/78cdeed354af13ad2fcca21ddb74880ce967c6d1',
        'http://www.w3.org/1999/02/22-rdf-syntax-ns#type',
        'http://www.w3.org/1999/02/22-rdf-syntax-ns#List'),
      t('terminusdb:///json/Cons/SHA1/78cdeed354af13ad2fcca21ddb74880ce967c6d1',
        'http://www.w3.org/1999/02/22-rdf-syntax-ns#first',
        "café"^^'http://www.w3.org/2001/XMLSchema#string'),
      t('terminusdb:///json/Cons/SHA1/78cdeed354af13ad2fcca21ddb74880ce967c6d1',
        'http://www.w3.org/1999/02/22-rdf-syntax-ns#rest',
        'http://www.w3.org/1999/02/22-rdf-syntax-ns#nil'),
      t('terminusdb:///json/Cons/SHA1/149a24210a3ae8c9a9d1c0865955fb72317a0e30',
        'http://www.w3.org/1999/02/22-rdf-syntax-ns#type',
        'http://www.w3.org/1999/02/22-rdf-syntax-ns#List'),
      t('terminusdb:///json/Cons/SHA1/149a24210a3ae8c9a9d1c0865955fb72317a0e30',
        'http://www.w3.org/1999/02/22-rdf-syntax-ns#first',
        "ö-文字"^^'http://www.w3.org/2001/XMLSchema#string'),
      t('terminusdb:///json/Cons/SHA1/149a24210a3ae8c9a9d1c0865955fb72317a0e30',
        'http://www.w3.org/1999/02/22-rdf-syntax-ns#rest',
        'terminusdb:///json/Cons/SHA1/78cdeed354af13ad2fcca21ddb74880ce967c6d1'),
      t('terminusdb:///json/JSON/SHA1/dc19ca5b3cfb8ca6cadd7d60b33ee288bdd4263c',
        'http://www.w3.org/1999/02/22-rdf-syntax-ns#type',
        'http://terminusdb.com/schema/sys#JSON'),
      t('terminusdb:///json/JSON/SHA1/dc19ca5b3cfb8ca6cadd7d60b33ee288bdd4263c',
        'http://terminusdb.com/schema/json#%F0%9F%8E%89_tag',
        'terminusdb:///json/Cons/SHA1/149a24210a3ae8c9a9d1c0865955fb72317a0e30'),
      t('x:id',
        'http://terminusdb.com/schema/json#na%C3%AFve_%E5%90%8D%E5%89%8D',
        'terminusdb:///json/JSON/SHA1/dc19ca5b3cfb8ca6cadd7d60b33ee288bdd4263c')
    ].

:- use_module(core(util/test_utils)).
test(round_trip_complex,[
         setup((setup_temp_store(State),
                create_db_without_schema(admin,test))),
         cleanup(teardown_temp_store(State))
     ]) :-

    JSON =
    json{
        name : "Susan",
        friends : [json{name : "Gavin",
                        height: 1.67,
                        year: 2012},
                   json{name : "Tim",
                        instrument: null}]
    },

    resolve_absolute_string_descriptor('admin/test', Descriptor),
    create_context(Descriptor,commit_info{ author : "automated test framework",
                                           message : "testing"}, Context),

    with_transaction(
        Context,
        insert_json_object(Context, JSON, Id),
        _
    ),

    get_json_object(Descriptor, Id, Document),

    Document =
    json{ friends:[ json{name:"Gavin",height:1.67,year:2012},
				    json{instrument:null,name:"Tim"}
				  ],
		  name:"Susan"
		}.


test(delete_complex,[
         setup((setup_temp_store(State),
                create_db_without_schema(admin,test))),
         cleanup(teardown_temp_store(State))
     ]) :-

    JSON =
    json{
        name : "Susan",
        friends : [json{name : "Gavin",
                        height: 1.67,
                        year: 2012},
                   json{name : "Tim",
                        instrument: null}]
    },

    resolve_absolute_string_descriptor('admin/test', Descriptor),
    create_context(Descriptor,commit_info{ author : "automated test framework",
                                           message : "testing"}, Context),

    with_transaction(
        Context,
        insert_json_object(Context, JSON, Id),
        _
    ),
    create_context(Descriptor,commit_info{ author : "automated test framework",
                                           message : "testing"}, Context2),

    with_transaction(
        Context2,
        delete_json_object(Context2, Id),
        _
    ),

    findall(
        t(X,Y,Z),
        ask(Descriptor, t(X,Y,Z)),
        []).

test(delete_overlap,[
         setup((setup_temp_store(State),
                create_db_without_schema(admin,test))),
         cleanup(teardown_temp_store(State))
     ]) :-

    JSON1 =
    json{
        name : "Susan",
        friends : [json{name : "Gavin",
                        height: 1.67,
                        year: 2012}]
    },

    JSON2 =
    json{
        name : "Dick",
        friends : [json{name : "Gavin",
                        height: 1.67,
                        year: 2012}]
    },

    resolve_absolute_string_descriptor('admin/test', Descriptor),
    create_context(Descriptor,commit_info{ author : "automated test framework",
                                           message : "testing"}, Context),

    with_transaction(
        Context,
        (   insert_json_object(Context, JSON1, Id1),
            insert_json_object(Context, JSON2, Id2)
        ),
        _
    ),
    create_context(Descriptor,commit_info{ author : "automated test framework",
                                           message : "testing"}, Context2),

    with_transaction(
        Context2,
        delete_json_object(Context2, Id1),
        _
    ),

    get_json_object(Descriptor, Id2, Document),
    Document =
    json{ friends:[json{height:1.67,name:"Gavin",year:2012}],
		  name:"Dick"
		},

    create_context(Descriptor,commit_info{ author : "automated test framework",
                                           message : "testing"}, Context3),

    with_transaction(
        Context3,
        delete_json_object(Context3, Id2),
        _
    ),

    findall(
        t(X,Y,Z),
        ask(Descriptor, t(X,Y,Z)),
        []).

:- end_tests(json_rdf).
