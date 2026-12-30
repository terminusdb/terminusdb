:- module('document/migration', [
              perform_instance_migration/5,
              perform_instance_migration_on_transaction/4,
              create_class_dictionary/2,
              plan_schema_migration/4,
              stage_schema_migration/4,
              infer_weakening_migration/3,
              infer_arbitrary_migration/3,
              schema_change_concerns/2,
              migration_validation_objects/3,
              type_weaken/3
          ]).

:- use_module(instance).
:- use_module(schema).
:- use_module(json).
:- use_module(core(triple/base_type)).

:- use_module(library(assoc)).
:- use_module(library(pcre)).
:- use_module(library(uri)).
:- use_module(library(when)).
:- use_module(library(option)).
:- use_module(library(lists)).
:- use_module(library(pairs), [pairs_keys/2]).

% performance
:- use_module(library(apply)).
:- use_module(library(yall)).
:- use_module(library(apply_macros)).

:- use_module(library(terminus_store)).
:- use_module(library(json)).
:- use_module(library(dicts)).
:- use_module(library(solution_sequences)).
:- use_module(library(random)).
:- use_module(library(plunit)).
:- use_module(library(ordsets)).

:- use_module(config(terminus_config)).

:- use_module(core(api)).
:- use_module(core(util)).
:- use_module(core(query)).
:- use_module(core(triple)).
:- use_module(core(transaction)).
:- use_module(core(util/tables)).
:- use_module(core(api/api_document)).

:- use_module(migration_dict).

/*
Operations Language:

Default_Or_Error := error
                 |  default(Default)
Op := delete_class(Name)
    | replace_context(Context)
    | replace_context_metadata(Metadata)
    | replace_context_documentation(Documentation)
    | create_class(ClassDocument)
    | expand_enum(Class,Values)
    | replace_class_metadata(Class,Metadata)
    | replace_class_documentation(Class,Documentation)
    | replace_class_base(Class,Base)
    | delete_class_base(Class)
    | delete_class_property(Class,Property)
    | create_class_property(Class,Property,Type)  % for optional type families
    | create_class_property(Class,Property,Type,Default)
    | move_class_property(Class, Old_Property, New_Property)
    | upcast_class_property(Class, Property, New_Type)
    | cast_class_property(Class, Property, New_Type, Default_Or_Error)
    | change_parents(Class,
           [Parent1,...ParentN],
           [property_default(Property1,Default1),
            ...,
            property_default(PropertyN,DefaultN)])
    | move_class(Old_Name,New_Name)
    | change_key(Class, KeyType, [Property1, ..., PropertyN])
    | unfoldable(Class)
    | not_unfoldable(Class)
    | abstract(Class)
    | not_abstract(Class)
*/

operation_string(Term,String) :-
    migration_dict_to_ast(Dict, Term),
    atom_json_dict(String, Dict, []).

/*
 * Dictionary keys and the references inside documents are stored in
 * the form they render under default prefixes only — database IRIs
 * fully expanded, xsd:/sys: forms compressed. The dictionary context
 * merged with the defaults supplies expansion; compression under the
 * defaults alone supplies the stored form. Expand, operate, contract.
 */
context_prefixes(Context, Prefixes, Defaults) :-
    default_prefixes(Defaults),
    put_dict(Context, Defaults, Prefixes).

normalize_schema_name(Name, Prefixes, Defaults, Normal) :-
    atom_string(Name_Atom, Name),
    prefix_expand_schema(Name_Atom, Prefixes, Expanded),
    compress_schema_uri(Expanded, Defaults, Compressed),
    atom_string(Normal, Compressed).

schema_name_key(Name, Dictionary, Key) :-
    atom_string(Name_Atom, Name),
    (   get_dict(Name_Atom, Dictionary, _)
    ->  Key = Name_Atom
    ;   get_dict('@context', Dictionary, Context)
    ->  context_prefixes(Context, Prefixes, Defaults),
        normalize_schema_name(Name_Atom, Prefixes, Defaults, Key)
    ;   Key = Name_Atom
    ).

/*
 * Normalize class references inside a property type specification:
 * bare names and @class / @elements / @oneOf values; family tags,
 * cardinalities and literal fields pass through untouched.
 */
expand_migration_type(Type, Context, Type_Ex) :-
    context_prefixes(Context, Prefixes, Defaults),
    expand_migration_type_(Type, Prefixes, Defaults, Type_Ex).

expand_migration_type_(Type, Prefixes, Defaults, Type_Ex) :-
    (   atom(Type) ; string(Type) ),
    !,
    normalize_schema_name(Type, Prefixes, Defaults, Type_Ex).
expand_migration_type_(Type, Prefixes, Defaults, Type_Ex) :-
    is_dict(Type),
    !,
    dict_pairs(Type, Tag, Pairs),
    maplist(
        {Prefixes, Defaults}/[K-V, K-V_Ex]>>(
            K = '@class'
        ->  (   is_list(V)
            ->  maplist({Prefixes, Defaults}/[V0, V0_Ex]>>expand_migration_type_(V0, Prefixes, Defaults, V0_Ex),
                        V, V_Ex)
            ;   expand_migration_type_(V, Prefixes, Defaults, V_Ex)
            )
        ;   V_Ex = V
        ),
        Pairs,
        Pairs_Ex),
    dict_pairs(Type_Ex, Tag, Pairs_Ex).
expand_migration_type_(Type, _Prefixes, _Defaults, Type).

/*
 * Normalize every IRI inside a class document destined for the
 * dictionary: '@id', '@inherits', '@key' fields, '@oneOf' members,
 * property keys, and type-spec values. Literal fields ('@type',
 * '@base', '@documentation', '@metadata', '@value', '@values') keep
 * their form.
 */
expand_class_document(Document, Context, Document_Ex) :-
    context_prefixes(Context, Prefixes, Defaults),
    expand_class_document_(Document, Prefixes, Defaults, Document_Ex).

expand_class_document_(Document, Prefixes, Defaults, Document_Ex) :-
    dict_pairs(Document, Tag, Pairs),
    maplist(
        {Prefixes, Defaults}/[K-V, K_Ex-V_Ex]>>(
            (   K = '@id'
            ->  K_Ex = K,
                (   has_at(V)
                ->  V_Ex = V
                ;   normalize_schema_name(V, Prefixes, Defaults, V_Ex)
                )
            ;   K = '@inherits'
            ->  K_Ex = K,
                (   is_list(V)
                ->  maplist({Prefixes, Defaults}/[V0, V0_Ex]>>normalize_schema_name(V0, Prefixes, Defaults, V0_Ex),
                            V, V_Ex)
                ;   normalize_schema_name(V, Prefixes, Defaults, V_Ex)
                )
            ;   K = '@key'
            ->  K_Ex = K,
                (   is_dict(V),
                    get_dict('@fields', V, Fields)
                ->  maplist({Prefixes, Defaults}/[F, F_Ex]>>normalize_schema_name(F, Prefixes, Defaults, F_Ex),
                            Fields, Fields_Ex),
                    put_dict('@fields', V, Fields_Ex, V_Ex)
                ;   V_Ex = V
                )
            ;   K = '@oneOf'
            ->  K_Ex = K,
                (   is_list(V)
                ->  maplist({Prefixes, Defaults}/[Member, Member_Ex]>>expand_class_document_(Member, Prefixes, Defaults, Member_Ex),
                            V, V_Ex)
                ;   expand_class_document_(V, Prefixes, Defaults, V_Ex)
                )
            ;   has_at(K)
            ->  K_Ex = K,
                V_Ex = V
            ;   normalize_schema_name(K, Prefixes, Defaults, K_Ex),
                expand_migration_type_(V, Prefixes, Defaults, V_Ex)
            )
        ),
        Pairs,
        Pairs_Ex),
    dict_pairs(Document_Ex, Tag, Pairs_Ex).

/*
 * The contract side of expand-operate-contract: names stored expanded
 * in the dictionary compress back under the target context merged with
 * the defaults — the form the user submitted. Names that cannot
 * compress stay fully expanded, which is still faithful: elaboration
 * re-expands either way. Contracting is required at two edges —
 * write-back, because '@key' fields, '@oneOf' member keys and
 * '@properties'/'@values' documentation keys mint their node IRIs
 * verbatim, and witnesses, because errors should name things the way
 * the user named them.
 */
/* Keep the input's representation: dict keys and IRIs stay atoms,
 * literal strings (messages, documentation) stay strings. */
contract_schema_name(Name, Prefixes, Contracted) :-
    atom_string(Name_Atom, Name),
    compress_schema_uri(Name_Atom, Prefixes, Compressed),
    atom_string(Compressed_Atom, Compressed),
    (   atom(Name)
    ->  Contracted = Compressed_Atom
    ;   atom_string(Compressed_Atom, Contracted)).

contract_migration_type_(Type, Prefixes, Type_C) :-
    (   atom(Type) ; string(Type) ),
    !,
    contract_schema_name(Type, Prefixes, Type_C).
contract_migration_type_(Type, Prefixes, Type_C) :-
    is_dict(Type),
    !,
    dict_pairs(Type, Tag, Pairs),
    maplist(
        {Prefixes}/[K-V, K-V_C]>>(
            K = '@class'
        ->  (   is_list(V)
            ->  maplist({Prefixes}/[V0, V0_C]>>contract_migration_type_(V0, Prefixes, V0_C),
                        V, V_C)
            ;   contract_migration_type_(V, Prefixes, V_C)
            )
        ;   V_C = V
        ),
        Pairs,
        Pairs_C),
    dict_pairs(Type_C, Tag, Pairs_C).
contract_migration_type_(Type, _Prefixes, Type).

contract_class_document(Document, Prefixes, Document_C) :-
    dict_pairs(Document, Tag, Pairs),
    maplist(
        {Prefixes}/[K-V, K_C-V_C]>>(
            (   K = '@id'
            ->  K_C = K,
                (   has_at(V)
                ->  V_C = V
                ;   contract_schema_name(V, Prefixes, V_C)
                )
            ;   K = '@inherits'
            ->  K_C = K,
                (   is_list(V)
                ->  maplist({Prefixes}/[V0, V0_C]>>contract_schema_name(V0, Prefixes, V0_C),
                            V, V_C)
                ;   contract_schema_name(V, Prefixes, V_C)
                )
            ;   K = '@key'
            ->  K_C = K,
                (   is_dict(V),
                    get_dict('@fields', V, Fields)
                ->  maplist({Prefixes}/[F, F_C]>>contract_schema_name(F, Prefixes, F_C),
                            Fields, Fields_C),
                    put_dict('@fields', V, Fields_C, V_C)
                ;   V_C = V
                )
            ;   K = '@oneOf'
            ->  K_C = K,
                (   is_list(V)
                ->  maplist({Prefixes}/[Member, Member_C]>>contract_class_document(Member, Prefixes, Member_C),
                            V, V_C)
                ;   contract_class_document(V, Prefixes, V_C)
                )
            ;   has_at(K)
            ->  K_C = K,
                V_C = V
            ;   contract_schema_name(K, Prefixes, K_C),
                contract_migration_type_(V, Prefixes, V_C)
            )
        ),
        Pairs,
        Pairs_C),
    dict_pairs(Document_C, Tag, Pairs_C).

contract_class_dictionary(Dictionary, Prefixes, Dictionary_C) :-
    dict_pairs(Dictionary, Tag, Pairs),
    maplist(
        {Prefixes}/[K-V, K_C-V_C]>>(
            K = '@context'
        ->  K_C = K, V_C = V
        ;   contract_schema_name(K, Prefixes, K_C),
            contract_class_document(V, Prefixes, V_C)
        ),
        Pairs,
        Pairs_C),
    dict_pairs(Dictionary_C, Tag, Pairs_C).

/*
 * Compress every compressible atom inside a witness payload — dict
 * keys, scalar values, nested documents and lists. Terms that match no
 * prefix (message strings, reason tags, cardinalities) pass through
 * untouched, so a single walk contracts any witness shape.
 */
contract_witness_json(Value, Prefixes, Contracted) :-
    is_dict(Value),
    !,
    dict_pairs(Value, Tag, Pairs),
    maplist({Prefixes}/[K-V, K_C-V_C]>>(
                contract_witness_json(K, Prefixes, K_C),
                contract_witness_json(V, Prefixes, V_C)),
            Pairs, Pairs_C),
    dict_pairs(Contracted, Tag, Pairs_C).
contract_witness_json(Value, Prefixes, Contracted) :-
    is_list(Value),
    !,
    maplist({Prefixes}/[V0, V0_C]>>contract_witness_json(V0, Prefixes, V0_C),
            Value, Contracted).
contract_witness_json(Value, Prefixes, Contracted) :-
    (   atom(Value)
    ;   string(Value)
    ),
    !,
    contract_schema_name(Value, Prefixes, Contracted).
contract_witness_json(Value, _Prefixes, Value).

/*
 * Recorded operations name classes and properties the way the user
 * would, so a migration replayed against another context re-expands
 * under that context. 'from'/'to'/'class'/'enum'/'property' are
 * schema-minted names; 'parents'/'fields' are lists of them;
 * 'properties' carries per-property defaults; 'type' is a type spec;
 * 'class_document' a whole class document. Everything else is literal.
 */
contract_operation_json(Operation, Prefixes, Operation_C) :-
    dict_pairs(Operation, Tag, Pairs),
    maplist(
        {Prefixes}/[K-V, K-V_C]>>(
            (   memberchk(K, [class, enum, from, to, property])
            ->  contract_schema_name(V, Prefixes, V_C)
            ;   memberchk(K, [parents, fields])
            ->  maplist({Prefixes}/[V0, V0_C]>>contract_schema_name(V0, Prefixes, V0_C),
                        V, V_C)
            ;   K = properties
            ->  maplist({Prefixes}/[D, D_C]>>(
                            get_dict(property, D, P),
                            contract_schema_name(P, Prefixes, P_C),
                            put_dict(property, D, P_C, D_C)),
                        V, V_C)
            ;   K = type
            ->  contract_migration_type_(V, Prefixes, V_C)
            ;   K = class_document
            ->  contract_class_document(V, Prefixes, V_C)
            ;   V_C = V
            )
        ),
        Pairs,
        Pairs_C),
    dict_pairs(Operation_C, Tag, Pairs_C).

/* delete_class(Name) */
delete_class(Name, Before, After) :-
    schema_name_key(Name, Before, Name_Key),
    del_dict(Name_Key, Before, _, After).

/* create_class(Class_Document) */
create_class(Class_Document, Before, After) :-
    get_dict('@context', Before, Context),
    expand_class_document(Class_Document, Context, Expanded_Document),
    get_dict('@id', Expanded_Document, Name),
    atom_string(Name_Key, Name),
    put_dict(Name_Key, Before, Expanded_Document, After).

/* move_class(Old_Name, New_Name) */
move_class_in_complex_target_type(Before_Class, After_Class, Before_Target_Type, After_Target_Type) :-
    (   get_dict('@class', Before_Target_Type, Old_Class)
    ->  move_class_in_required_target_type(Before_Class, After_Class, Old_Class, New_Class),
        put_dict(_{'@class' : New_Class}, Before_Target_Type, After_Target_Type)
    ;   After_Target_Type = Before_Target_Type
    ).

/*
 * References materialized from the store arrive as atoms, while the
 * operation arguments arrive as JSON strings. Compare through the atom
 * representation, but keep the value's own representation on output so
 * atoms stay atoms and strings stay strings.
 */
move_class_in_required_target_type(Before_Class, After_Class, Before_Target_Type, After_Target_Type) :-
    is_dict(Before_Target_Type),
    !,
    move_class_in_complex_target_type(Before_Class, After_Class, Before_Target_Type, After_Target_Type).
move_class_in_required_target_type(Before_Class, After_Class, Before_Target_Type, After_Target_Type) :-
    (   atom(Before_Target_Type)
    ;   string(Before_Target_Type)
    ),
    atom_string(Before_Atom, Before_Class),
    atom_string(Before_Target_Atom, Before_Target_Type),
    Before_Target_Atom == Before_Atom,
    !,
    (   atom(Before_Target_Type)
    ->  atom_string(After_Target_Type, After_Class)
    ;   After_Target_Type = After_Class
    ).
move_class_in_required_target_type(_Before_Class, _After_Class, Target_Type, Target_Type).

move_class_in_target_type('@id', Before_Class, After_Class, Before_Target_Type, After_Target_Type) :-
    !,
    (   atom_string(Before_Target_Type, Before_Class)
    ->  After_Target_Type = After_Class
    ;   After_Target_Type = Before_Target_Type
    ).
move_class_in_target_type('@inherits', Before_Class, After_Class, Before_Target_Type, After_Target_Type) :-
    !,
    (   is_list(Before_Target_Type)
    ->  maplist(move_class_in_required_target_type(Before_Class, After_Class),
                Before_Target_Type, After_Target_Type)
    ;   move_class_in_required_target_type(Before_Class, After_Class, Before_Target_Type, After_Target_Type)
    ).
move_class_in_target_type('@oneOf', Before_Class, After_Class, Before_Target_Type, After_Target_Type) :-
    !,
    (   is_list(Before_Target_Type)
    ->  maplist(move_class_in_document(Before_Class, After_Class),
                Before_Target_Type, After_Target_Type)
    ;   move_class_in_document(Before_Class, After_Class, Before_Target_Type, After_Target_Type)
    ).
move_class_in_target_type(Key, _Before_Class, _After_Class, Target_Type, Target_Type) :-
    has_at(Key),
    !.
move_class_in_target_type(_Key, Before_Class, After_Class, Before_Target_Type, After_Target_Type) :-
    (   is_dict(Before_Target_Type)
    ->  move_class_in_complex_target_type(Before_Class, After_Class, Before_Target_Type, After_Target_Type)
    ;   move_class_in_required_target_type(Before_Class, After_Class, Before_Target_Type, After_Target_Type)
    ).

move_class_in_document(Before_Class, After_Class, Before_Document, After_Document) :-
    findall(
        Property-After_Target_Type,
        (   get_dict(Property, Before_Document, Before_Target_Type),
            move_class_in_target_type(Property, Before_Class, After_Class,
                                      Before_Target_Type, After_Target_Type)),
        Pairs),
    dict_create(After_Document, json, Pairs).

move_class(Before_Class_Arg, After_Class_Arg, Before, After) :-
    schema_name_key(After_Class_Arg, Before, After_Name),
    die_if(
        get_dict(After_Name,Before,_),
        error(class_already_exists(After_Class_Arg), _)
    ),
    schema_name_key(Before_Class_Arg, Before, Before_Class),
    findall(
        Class-After_Document,
        (   get_dict(Name,Before,Before_Document),
            (   Name = Before_Class
            ->  Class = After_Name
            ;   Class = Name
            ),
            move_class_in_document(Before_Class, After_Name, Before_Document, After_Document)
        ),
        Pairs),
    dict_create(After, json, Pairs).

change_key(Class, Key_Type, Properties, Before, After) :-
    schema_name_key(Class, Before, Class_Key),
    atom_string(Key_Type_Key, Key_Type),
    do_or_die(
        get_dict(Class_Key, Before, Before_Class_Document),
        error(class_does_not_exist(Class), _)
    ),
    (   memberchk(Key_Type_Key, ['Random', 'ValueHash', 'UuidV7'])
    ->  put_dict('@key', Before_Class_Document,
                 _{ '@type' : Key_Type }, After_Class_Document)
    ;   memberchk(Key_Type_Key, ['Lexical', 'Hash'])
    ->  get_dict('@context', Before, Context),
        maplist({Context}/[P, P_Ex]>>expand_migration_type(P, Context, P_Ex),
                Properties, Properties_Ex),
        put_dict('@key', Before_Class_Document,
                 _{ '@type' : Key_Type,
                    '@fields' : Properties_Ex }, After_Class_Document)
    ;   throw(error(bad_key_type(Key_Type), _))
    ),
    put_dict(Class_Key, Before, After_Class_Document, After).

expand_enum(Class, Values, Before, After) :-
    schema_name_key(Class, Before, Class_Key),
    get_dict(Class_Key, Before, Class_Document),
    get_dict('@value', Class_Document, Old_Values),
    list_to_ord_set(Old_Values, Old_Set),
    list_to_ord_set(Values, New_Set),
    union(Old_Set,New_Set, New_Values),
    put_dict(json{ '@value' : New_Values}, Class_Document, After_Document),
    put_dict(Class_Key, Before, After_Document, After).

/* replace_class_metadata(Class,Metadata) */
replace_class_metadata(Class, Metadata, Before, After) :-
    schema_name_key(Class, Before, Class_Key),
    get_dict(Class_Key, Before, Class_Document),
    put_dict('@metadata', Class_Document, Metadata, Final_Document),
    put_dict(Class_Key, Before, Final_Document, After).

/* replace_class_documentation(Class,Documentation) */
replace_class_documentation(Class, Documentation, Before, After) :-
    schema_name_key(Class, Before, Class_Key),
    get_dict(Class_Key, Before, Class_Document),
    put_dict('@documentation', Class_Document, Documentation, Final_Document),
    put_dict(Class_Key, Before, Final_Document, After).

/* abstract(Class) */
abstract(Class, Before, After) :-
    schema_name_key(Class, Before, Class_Key),
    get_dict(Class_Key, Before, Class_Document),
    put_dict('@abstract', Class_Document, [], Final_Document),
    put_dict(Class_Key, Before, Final_Document, After).

/* not_abstract(Class) */
not_abstract(Class, Before, After) :-
    schema_name_key(Class, Before, Class_Key),
    get_dict(Class_Key, Before, Class_Document),
    del_dict('@abstract', Class_Document, [], Final_Document),
    put_dict(Class_Key, Before, Final_Document, After).

/* unfoldable(Class) */
unfoldable(Class, Before, After) :-
    schema_name_key(Class, Before, Class_Key),
    get_dict(Class_Key, Before, Class_Document),
    put_dict('@unfoldable', Class_Document, [], Final_Document),
    put_dict(Class_Key, Before, Final_Document, After).

/* not_unfoldable(Class) */
not_unfoldable(Class, Before, After) :-
    schema_name_key(Class, Before, Class_Key),
    get_dict(Class_Key, Before, Class_Document),
    del_dict('@unfoldable', Class_Document, [], Final_Document),
    put_dict(Class_Key, Before, Final_Document, After).

/* replace_class_base(Class, Base) — sets or replaces the class @base;
 * minting-only, no stored IRI moves. */
replace_class_base(Class, Base, Before, After) :-
    schema_name_key(Class, Before, Class_Key),
    get_dict(Class_Key, Before, Class_Document),
    put_dict('@base', Class_Document, Base, Final_Document),
    put_dict(Class_Key, Before, Final_Document, After).

/* delete_class_base(Class) — drops the class @base, reverting to
 * default minting; minting-only, no stored IRI moves. */
delete_class_base(Class, Before, After) :-
    schema_name_key(Class, Before, Class_Key),
    get_dict(Class_Key, Before, Class_Document),
    del_dict('@base', Class_Document, _Old, Final_Document),
    put_dict(Class_Key, Before, Final_Document, After).


/* replace_context(Context) */
replace_context(Context, Before, After) :-
    put_dict(_{'@context' : Context}, Before, After).


/* RebaseIRIPrefix{from,to} — the explicit destructive counterpart to
 * minting-only context changes: every stored IRI under `from` is
 * rewritten to `to` across the instance, schema and inference graphs.
 * Only atom positions are IRIs — minting prefixes ('@base', context
 * '@schema') and documentation text are strings and stay untouched.
 * Pair with ReplaceContext/ReplaceClassBase to also move the minting
 * prefixes. Never inferred; requires allow_destructive_migration.
 */

/* `from`/`to` may name a declared prefix ('myclass:') or give a literal
 * IRI prefix. Anything carrying a scheme is already absolute; other
 * forms expand under the dictionary's context. */
resolve_rebase_prefix(Name, Prefixes, Prefix_Ex) :-
    atom_string(Name_Atom, Name),
    (   sub_atom(Name_Atom, _, _, _, '://')
    ->  Prefix_Ex = Name_Atom
    ;   prefix_expand_schema(Name_Atom, Prefixes, Prefix_Ex)
    ->  true
    ;   Prefix_Ex = Name_Atom
    ).

/* rewrite one atom-position IRI under `from` to `to`; non-atoms and
 * non-matching atoms pass through */
rebase_atom_prefix(From, To, Atom, Out) :-
    (   atom(Atom),
        atom_concat(From, Suffix, Atom)
    ->  atom_concat(To, Suffix, Out)
    ;   Out = Atom).

/* recursively rewrite atom IRIs inside dictionaries and lists. Minting
 * declarations (@base/@schema) hold strings, so they take the
 * string-aware path — a class @base left at the old namespace would
 * keep minting under dead IRIs. */
rebase_iri_value(From, To, Value, Out) :-
    is_dict(Value),
    !,
    dict_pairs(Value, Tag, Pairs),
    maplist({From,To}/[K-V, K_Ex-V_Ex]>>(
                rebase_atom_prefix(From, To, K, K_Ex),
                (   memberchk(K_Ex, ['@base', '@schema'])
                ->  rebase_context_value(From, To, V, V_Ex)
                ;   rebase_iri_value(From, To, V, V_Ex))),
            Pairs, Pairs_Ex),
    dict_pairs(Out, Tag, Pairs_Ex).
rebase_iri_value(From, To, Value, Out) :-
    is_list(Value),
    !,
    maplist({From,To}/[V,V_Ex]>>rebase_iri_value(From, To, V, V_Ex),
            Value, Out).
rebase_iri_value(From, To, Atom, Out) :-
    rebase_atom_prefix(From, To, Atom, Out).

/* rebase_iri_prefix(From, To) — dictionary-level op: every expanded
 * IRI in the class dictionary under `from` is rewritten to `to`. The
 * write-back re-elaborates all schema documents, so minted node IRIs
 * (key, documentation, @oneOf choice nodes) follow their class. */
rebase_iri_prefix(From, To, Before, After) :-
    get_dict('@context', Before, Context),
    context_prefixes(Context, Prefixes, _Defaults),
    resolve_rebase_prefix(From, Prefixes, From_Ex),
    resolve_rebase_prefix(To, Prefixes, To_Ex),
    do_or_die(
        From_Ex \= To_Ex,
        error(rebase_prefix_unchanged(From), _)),
    rebase_dictionary_iris(From_Ex, To_Ex, Before, After).

rebase_dictionary_iris(From, To, Before, After) :-
    dict_pairs(Before, Tag, Pairs),
    maplist({From,To}/[K-V, K_Ex-V_Ex]>>(
                rebase_atom_prefix(From, To, K, K_Ex),
                (   K_Ex == '@context'
                ->  rebase_context_value(From, To, V, V_Ex)
                ;   rebase_iri_value(From, To, V, V_Ex))),
            Pairs, Pairs_Ex),
    dict_pairs(After, Tag, Pairs_Ex).

/* @context values are strings — prefix declarations, @base and @schema
 * are not atoms. The rebase must move them too: left pointing at the
 * old namespace, write-back contraction cannot compress the new IRIs
 * and minted node names (type-spec, key and choice nodes) percent-
 * encode. */
rebase_context_value(From, To, Value, Out) :-
    is_dict(Value),
    !,
    dict_pairs(Value, Tag, Pairs),
    maplist({From,To}/[K-V, K-V_Ex]>>(
                rebase_context_value(From, To, V, V_Ex)),
            Pairs, Pairs_Ex),
    dict_pairs(Out, Tag, Pairs_Ex).
rebase_context_value(From, To, Value, Out) :-
    is_list(Value),
    !,
    maplist({From,To}/[V, V_Ex]>>rebase_context_value(From, To, V, V_Ex),
            Value, Out).
rebase_context_value(From, To, Value, Out) :-
    (   string(Value)
    ->  atom_string(Atom, Value),
        rebase_atom_prefix(From, To, Atom, Atom_Ex),
        atom_string(Atom_Ex, Out)
    ;   rebase_atom_prefix(From, To, Value, Out)
    ).

/* One triple-level rewrite; fails when nothing changes so callers can
 * skip untouched triples. Literals (V^^T, V@L) are not IRI positions —
 * including the datatype slot — and are never rewritten. */
rebase_triple(From, To, t(S,P,O), t(S_Ex,P_Ex,O_Ex)) :-
    rebase_atom_prefix(From, To, S, S_Ex),
    rebase_atom_prefix(From, To, P, P_Ex),
    rebase_iri_value(From, To, O, O_Ex),
    \+ (S = S_Ex, P = P_Ex, O = O_Ex).

/* Raw rewrite of a list of read_write_obj graphs over xrdf, which
 * yields canonical expanded IRIs — ask/2 would compress them through
 * the context and prefix matching would miss. Delete and insert land
 * on the same graph the triple was read from. Counts rewritten
 * triples. */
rebase_graph_iris(From, To, Graphs, Count) :-
    findall(G-t(S,P,O),
            (   member(G, Graphs),
                xrdf([G], S, P, O)),
            Triples),
    count_solutions(
        (   member(G-t(S,P,O), Triples),
            rebase_triple(From, To, t(S,P,O), t(S_Ex,P_Ex,O_Ex)),
            delete(G, S, P, O, _),
            insert(G, S_Ex, P_Ex, O_Ex, _)
        ),
        Count).


/* replace_context_metadata(Metadata) */
replace_context_metadata(Metadata, Before, After) :-
    get_dict('@context', Before, Context),
    put_dict(_{'@metadata' : Metadata}, Context, New_Context),
    put_dict(_{'@context' : New_Context}, Before, After).


/* replace_context_documentation(Documentation) */
replace_context_documentation(Documentation, Before, After) :-
    get_dict('@context', Before, Context),
    put_dict(_{'@documentation' : Documentation}, Context, New_Context),
    put_dict(_{'@context' : New_Context}, Before, After).


/* delete_class_property(Class,Property) */
delete_class_property(Class, Property, Before, After) :-
    schema_name_key(Class, Before, Class_Key),
    schema_name_key(Property, Before, Property_Key),
    get_dict(Class_Key, Before, Class_Document),
    del_dict(Property_Key, Class_Document, _, Final_Document),
    put_dict(Class_Key, Before, Final_Document, After).

/* create_class_property(Class,Property,Type) */
create_class_property(Class, Property, Type, Before, After) :-
    schema_name_key(Class, Before, Class_Key),
    schema_name_key(Property, Before, Property_Key),
    get_dict(Class_Key, Before, Class_Document),
    \+ get_dict(Property_Key, Class_Document, _),
    get_dict('@context', Before, Context),
    expand_migration_type(Type, Context, Type_Ex),
    put_dict(Property_Key, Class_Document, Type_Ex, Final_Document),
    put_dict(Class_Key, Before, Final_Document, After),
    class_children_valid_properties(Class_Key, After).

/* create_class_property(Class,Property,Type,Default) */
create_class_property(Class, Property, Type, _Default, Before, After) :-
    schema_name_key(Class, Before, Class_Key),
    schema_name_key(Property, Before, Property_Key),
    get_dict(Class_Key, Before, Class_Document),
    \+ get_dict(Property_Key, Class_Document, _),
    get_dict('@context', Before, Context),
    expand_migration_type(Type, Context, Type_Ex),
    put_dict(Property_Key, Class_Document, Type_Ex, Final_Document),
    put_dict(Class_Key, Before, Final_Document, After),
    class_children_valid_properties(Class_Key, After).

/* move_class_property(Class, Old_Property, New_Property) */
move_class_property(Class, Old_Property, New_Property, Before, After) :-
    schema_name_key(Class, Before, Class_Key),
    schema_name_key(Old_Property, Before, Old_Property_Key),
    schema_name_key(New_Property, Before, New_Property_Key),
    get_dict(Class_Key, Before, Before_Class_Document),
    del_dict(Old_Property_Key, Before_Class_Document, Type_Definition, Class_Document0),
    put_dict(New_Property_Key, Class_Document0, Type_Definition, After_Class_Document),
    put_dict(Class_Key, Before, After_Class_Document, After),
    class_children_valid_properties(Class_Key, After),
    ensure_properties_not_defined_elsewhere(Class_Key, Old_Property_Key, After).

ensure_properties_not_defined_elsewhere(Class_Key, Old_Property, After) :-
    frame_supermap(After, Supermap),
    invert_supermap(Supermap, Childmap),
    ensure_properties_not_defined_elsewhere(Class_Key, Old_Property, Supermap, Childmap, After).

ensure_properties_not_defined_elsewhere(Class_Key, Old_Property, Supermap, Childmap, After) :-
    class_properties_valid_properties(Class_Key, Supermap, After, Properties),
    get_dict('@context', After, Context),
    context_prefixes(Context, Witness_Prefixes, _Defaults),
    contract_schema_name(Old_Property, Witness_Prefixes, Property_W),
    contract_schema_name(Class_Key, Witness_Prefixes, Class_W),
    die_if(
        get_dict(Old_Property,Properties, _),
        error(immovable_property(Property_W, Class_W), _)
    ),
    (   get_dict(Class_Key, Childmap, Children)
    ->  maplist({Old_Property, Supermap, Childmap, After}/[Child]>>(
                    atom_string(Child_Key, Child),
                    ensure_properties_not_defined_elsewhere(Child_Key, Old_Property, Supermap, Childmap, After)
                ), Children)
    ;   true
    ).

family_weaken('List','List').
family_weaken('Set','Set').
family_weaken('Optional', 'Optional').
family_weaken('Cardinality', 'Set').
family_weaken('Optional', 'Set').

class_weaken(Class, Class, _Supermap) :-
    !.
class_weaken(ClassA, ClassB, _Supermap) :-
    base_type(ClassA),
    !,
    base_type(ClassB),
    basetype_subsumption_of(ClassA, ClassB).
class_weaken(ClassA, ClassB, Supermap) :-
    atom_string(ClassA_Atom,ClassA),
    atom_string(ClassB_Atom,ClassB),
    get_dict(ClassA_Atom, Supermap, Supers),
    memberchk(ClassB_Atom, Supers).

type_weaken(Type1, Type2, SuperMap) :-
    is_dict(Type1),
    is_dict(Type2),
    !,
    get_dict('@type', Type1, FamilyString1),
    get_dict('@type', Type2, FamilyString2),
    atom_string(Family1,FamilyString1),
    atom_string(Family2,FamilyString2),
    \+ (   get_dict('@mandatory', Type2, _),
           \+ get_dict('@mandatory', Type1, _)),
    (   family_weaken(Family1, Family2)
    ->  true
    ;   Family1 = 'Cardinality',
        Family2 = 'Cardinality'
    ->  card_bounds(Type1, Min1, Max1),
        card_bounds(Type2, Min2, Max2),
        Min2 =< Min1,
        Max2 >= Max1
    ;   Family1 = 'Array',
        Family2 = 'Array'
    ->  get_dict('@dimensions', Type1, Dim1),
        get_dict('@dimensions', Type2, Dim2),
        Dim1 = Dim2
    ),
    get_dict('@class', Type1, Class1Text),
    get_dict('@class', Type2, Class2Text),
    atom_string(Class1, Class1Text),
    atom_string(Class2, Class2Text),
    class_weaken(Class1, Class2, SuperMap).
type_weaken(Type1Text, Type2, SuperMap) :-
    is_dict(Type2),
    text(Type1Text),
    !,
    atom_string(Type1, Type1Text),
    type_is_optional(Type2),
    \+ (   get_dict('@type', Type2, FamilyElt),
           atom_string(Family, FamilyElt),
           Family = 'List'),
    get_dict('@class', Type2, Class2Text),
    atom_string(Class2, Class2Text),
    class_weaken(Type1, Class2, SuperMap).
type_weaken(Type1Text, Type2Text, Supermap) :-
    text(Type1Text),
    text(Type2Text),
    !,
    atom_string(Type1, Type1Text),
    atom_string(Type2, Type2Text),
    supermap_class_subsumes(Supermap, Type1, Type2).
type_weaken(Type1, Type2, _) :-
    is_dict(Type1),
    text(Type2),
    !,
    fail.

supermap_class_subsumes(_, Type,Type) :-
    !.
supermap_class_subsumes(Supermap, Type1, Type2) :-
    get_dict(Type1, Supermap, Supers),
    memberchk(Type2, Supers).

type_is_optional(Type) :-
    is_dict(Type),
    get_dict('@type', Type, FamilyElt),
    atom_string(Family, FamilyElt),
    (   memberchk(Family, ['Set', 'Optional'])
    ->  true
    ;   Family = 'List'
    ->  \+ get_dict('@mandatory', Type, _)
    ;   Family = 'Cardinality'
    ->  card_bounds(Type, Min, Max),
        Min =< 1,
        Max >= 1
    ).

% An absent bound means the bound is unset: minimum 0, maximum
% unbounded (inf), matching type_family_parts/2 defaults. The
% @cardinality shorthand sets both bounds to the same value.
card_bounds(Type, Min, Max) :-
    (   get_dict('@cardinality', Type, Cardinality)
    ->  Min = Cardinality,
        Max = Cardinality
    ;   (   get_dict('@min_cardinality', Type, Min)
        ->  true
        ;   Min = 0),
        (   get_dict('@max_cardinality', Type, Max)
        ->  true
        ;   Max = inf)
    ).

one_of_subsumed(OriginalOneOf, WeakeningOneOf) :-
    forall(
        member(Spec, OriginalOneOf),
        \+ forall(
               member(Spec2, WeakeningOneOf),
               \+ Spec :< Spec2
           )
    ).

/* Failure is no-op, success is operation, and no clause head is an error

class_property_weakened(+,+,+,-) is semidet  + error
*/
class_property_weakened('@abstract', Original, Weakening, Class, _SuperMap, Operation) =>
    get_dict(Property,Original,[]),
    \+ get_dict(Property,Weakening,[]),
    Operation = not_abstract(Class).
class_property_weakened('@unfoldable', Original, Weakening, Class, _SuperMap, Operation) =>
    get_dict(Property,Original,[]),
    \+ get_dict(Property,Weakening,[]),
    Operation = not_unfoldable(Class).
class_property_weakened(Property, Original, Weakening, _Class, _SuperMap, _Operation),
memberchk(Property,['@type','@key','@subdocument','@inherits','@id']),
get_dict(Property,Weakening,New_Value),
get_dict(Property,Original,Old_Value),
New_Value = Old_Value =>
    fail.
class_property_weakened('@oneOf', Original, Weakening, Class, _SuperMap, _Operation) =>
    get_dict('@oneOf', Original, OriginalOneOf),
    get_dict('@oneOf', Weakening, WeakeningOneOf),
    do_or_die(
        one_of_subsumed(OriginalOneOf,WeakeningOneOf),
        error(weakening_failure(json{reason: class_enum_value_change_not_a_weakening,
                                     message: "An enum was changed to include a @oneOf specification which did not subsume the original",
                                     class: Class,
                                     old: OriginalOneOf,
                                     new: WeakeningOneOf}), _)
    ),
    fail.
class_property_weakened('@metadata', Original, Weakening, Class, _SuperMap, Operation) =>
    get_dict('@metadata',Original, Old_Metadata),
    get_dict('@metadata',Weakening, New_Metadata),
    \+ Old_Metadata = New_Metadata,
    Operation = replace_class_metadata(Class,New_Metadata).
class_property_weakened('@documentation', Original, Weakening, Class, _SuperMap, Operation) =>
    get_dict('@documentation',Original, Old_Docs),
    get_dict('@documentation',Weakening, New_Docs),
    \+ Old_Docs = New_Docs,
    Operation = replace_class_documentation(Class,New_Docs).
class_property_weakened('@base', Original, Weakening, Class, _SuperMap, Operation) =>
    get_dict('@base',Original, Old_Base),
    get_dict('@base',Weakening, New_Base),
    \+ Old_Base = New_Base,
    Operation = replace_class_base(Class,New_Base).
class_property_weakened(Property, Original, Weakening, _Class, _SuperMap, _Operation),
get_dict(Property,Weakening,New_Value),
get_dict(Property,Original,Old_Value),
New_Value = Old_Value =>
    fail.
class_property_weakened('@value', Original, Weakening, Class, _SuperMap, Operation),
get_dict('@value',Weakening,New_Value),
get_dict('@value',Original,Old_Value) =>
    list_to_ord_set(New_Value,New_Set),
    list_to_ord_set(Old_Value,Old_Set),
    (   ord_subset(Old_Set, New_Set)
    ->  subtract(New_Set, Old_Set, Difference),
        Operation = expand_enum(Class, Difference)
    ;   throw(error(weakening_failure(json{reason: class_enum_value_change_not_a_weakening,
                                           message: "An enum was changed to include a set of values which is not a superset",
                                           class: Class,
                                           old: Old_Set,
                                           new: New_Set}), _))
    ).
class_property_weakened(Property, Original, Weakening, Class, SuperMap, Operation),
get_dict(Property, Original, Original_Type),
get_dict(Property, Weakening, Weakening_Type) =>
    do_or_die(type_weaken(Original_Type, Weakening_Type, SuperMap),
              error(weakening_failure(json{ reason: class_property_change_not_a_weakening,
                                            message: "The class property was changed to a type which was not weaker",
                                            class: Class,
                                            property: Property,
                                            original: Original,
                                            candidate: Weakening}),_)),
    Operation = upcast_class_property(Class,Property,Weakening_Type).
class_property_weakened(Property, Value, Weakening, Class, _SuperMap, _Operation) =>
    throw(error(weakening_failure(json{ reason: class_definition_not_a_weakening,
                                        message: "The class definition was not a weakening of the original",
                                        class: Class,
                                        property: Property,
                                        value: Value,
                                        candidate: Weakening}),_)).

class_property_optional('@oneOf', Weakening, Class, _) :-
    throw(error(weakening_failure(json{ reason: class_property_addition_not_optional,
                                        message: "@oneOf can not include optionals",
                                        class: Class,
                                        property: '@oneOf',
                                        candidate: Weakening}),_)).
class_property_optional('@metadata',Weakening,Class,Operation) :-
    get_dict('@metadata',Weakening,Metadata),
    !,
    Operation = replace_class_metadata(Class,Metadata).
class_property_optional('@documentation',Weakening,Class,Operation) :-
    get_dict('@documentation',Weakening,Docs),
    !,
    Operation = replace_class_documentation(Class,Docs).
class_property_optional('@base',Weakening,Class,Operation) :-
    get_dict('@base',Weakening,Base),
    !,
    Operation = replace_class_base(Class,Base).
class_property_optional(Property,Weakening,Class,Operation) :-
    get_dict(Property,Weakening,Type),
    do_or_die(
        type_is_optional(Type),
        error(weakening_failure(json{ reason: class_property_addition_not_optional,
                                      message: "The class property which was added, did not have an optional type",
                                      class: Class,
                                      property: Property,
                                      candidate: Weakening}),_)),
    Operation = create_class_property(Class,Property,Type).

class_weakened(Class, Definition, Weakening, Supermap, Operations) :-
    dict_keys(Weakening, New),
    dict_keys(Definition, Old),
    ord_subtract(Old,New,Dropped),
    % A dropped @base reverts the class to default minting — future
    % instance IRIs only — so it weakens like any other @base change.
    % Every other deletion still rejects.
    (   select('@base', Dropped, Dropped_Rest)
    ->  Base_Ops = [delete_class_base(Class)]
    ;   Dropped_Rest = Dropped,
        Base_Ops = []
    ),
    % deleted
    do_or_die(
        Dropped_Rest = [],
        error(weakening_failure(json{ reason: class_property_deletion_not_a_weakening,
                                      message: "Deletion of a class property is never a weakening",
                                      dropped: Dropped_Rest,
                                      definition: Definition,
                                      candidate: Weakening}),_)
    ),
    % added
    ord_subtract(New,Old,Added),
    findall(Operation0,
            (   member(Property, Added),
                class_property_optional(Property,Weakening,Class,Operation0)
            ),
            Operations0),
    % shared
    ord_intersection(New,Old,Shared),
    findall(Operation1,
            (   member(Property,Shared),
                class_property_weakened(Property,Definition,Weakening,Class,Supermap,Operation1)
            ),
            Operations1),
    append([Operations0,Operations1,Base_Ops],Operations).

immediate_class_supers(Class, Schema, Immediate) :-
    get_dict(Class, Schema, Record),
    (   get_dict('@inherits', Record, Immediate_Parents)
    ->  (   is_list(Immediate_Parents)
        ->  maplist(atom_string, Immediate, Immediate_Parents)
        ;   atom_string(Parent, Immediate_Parents),
            Immediate = [Parent]
        )
    ;   Immediate = []
    ).

class_supers(Class, Schema, Supers) :-
    immediate_class_supers(Class, Schema, Immediate),
    maplist({Schema}/[I,Sups]>>class_supers(I,Schema,Sups), Immediate, Transitive),
    append(Transitive, Upper),
    append(Immediate, Upper, Supers).

frame_supermap(Schema,Supermap) :-
    dict_keys(Schema, Classes),
    findall(
        Class_Key-Supers,
        (   member(Class, Classes),
            atom_string(Class_Key, Class),
            class_supers(Class_Key, Schema, Supers)),
        Class_Supers),
    dict_create(Supermap, supermap, Class_Supers).

/*
 * context_weakened(+Old_Context, +New_Context, -Operations) is semidet.
 *
 * Emits the operations for a changed context. @metadata/@documentation
 * changes map to their dedicated ops; @base/@schema changes emit
 * replace_context/1, which is weakening because stored IRIs are
 * immutable — the new values steer only future IRI minting.
 */
context_weakened(Old_Context, New_Context, Operations) :-
    (   Old_Context = New_Context
    ->  !, fail
    ;   true
    ),
    % Structural fields steer only future IRI minting — stored IRIs are
    % immutable — so a changed @base or @schema is still a weakening
    % change carried out as a plain context replacement.
    context_structural_fields(Old_Context, Old_Base, Old_Schema),
    context_structural_fields(New_Context, New_Base, New_Schema),
    (   Old_Base \= New_Base
    ;   Old_Schema \= New_Schema
    ),
    !,
    Operations = [replace_context(New_Context)].

context_weakened(Old_Context, New_Context, Operations) :-
    findall(Op,
            (   context_metadata_changed(Old_Context, New_Context, Op)
            ;   context_documentation_changed(Old_Context, New_Context, Op)
            ),
            Operations).

context_structural_fields(Context, Base, Schema) :-
    (   get_dict('@base', Context, Base)
    ->  true
    ;   Base = ''
    ),
    (   get_dict('@schema', Context, Schema)
    ->  true
    ;   Schema = ''
    ).

context_metadata_changed(Old_Context, New_Context, replace_context_metadata(New_Metadata)) :-
    get_dict('@metadata', New_Context, New_Metadata),
    (   get_dict('@metadata', Old_Context, Old_Metadata)
    ->  Old_Metadata \= New_Metadata
    ;   true
    ).

context_documentation_changed(Old_Context, New_Context, replace_context_documentation(New_Docs)) :-
    get_dict('@documentation', New_Context, New_Docs),
    (   get_dict('@documentation', Old_Context, Old_Docs)
    ->  Old_Docs \= New_Docs
    ;   true
    ).

/*
 * Witnesses inside weakening failures name the user's classes and
 * properties — contract them back under the context before the error
 * surfaces, since the dictionary carries expanded IRIs internally.
 */
schema_weakening(Schema,Weakened,Operations) :-
    (   get_dict('@context', Schema, Context)
    ->  context_prefixes(Context, Witness_Prefixes, _Defaults)
    ;   default_prefixes(Witness_Prefixes)
    ),
    catch(
        schema_weakening_(Schema, Weakened, Operations),
        error(weakening_failure(Witness0), Ctx),
        (   contract_witness_json(Witness0, Witness_Prefixes, Witness),
            throw(error(weakening_failure(Witness), Ctx)))
    ).

schema_weakening_(Schema,Weakened,Operations) :-
    dict_keys(Schema,Old),
    dict_keys(Weakened,New),
    ord_subtract(Old,New,Deleted),
    do_or_die(
        Deleted = [],
        error(weakening_failure(json{ reason: not_a_weakening_class_definitions_deleted,
                                      message: "The specified class(es) were deleted, violating the weakening conditions",
                                      deleted: Deleted}),_)),
    ord_subtract(New,Old,Added),
    maplist({Weakened}/[Class,Operation]>>(
                get_dict(Class, Weakened, Definition),
                (   Class = '@context'
                ->  Operation = replace_context(Definition)
                ;   get_dict(Class, Weakened, Definition),
                    Operation = create_class(Definition)
                )
            ),
            Added,
            Operations0),
    ord_intersection(Old,New,Shared),
    (   Shared \= []
    ->  frame_supermap(Schema,Supermap)
    ;   Supermap = supermap{}
    ),
    findall(Intermediate_Operations,
            (   member(Key, Shared),
                get_dict(Key,Schema,Old_Class),
                get_dict(Key,Weakened,New_Class),
                (   Key = '@context'
                ->  context_weakened(Old_Class, New_Class, Intermediate_Operations)
                ;   class_weakened(Key,Old_Class,New_Class,Supermap,Intermediate_Operations)
                )
            ),
            Operations_List),
    append(Operations_List, Operations1),
    append(Operations0,Operations1,Operations).

class_strengthened('@context',Old_Class,New_Class,_Supermap,Operations) :-
    !,
    \+ Old_Class = New_Class,
    Operations = [replace_context(New_Class)].
class_strengthened(Key,Old_Class,New_Class,Supermap,Operations) :-
    class_weakened(Key,Old_Class,New_Class,Supermap,Operations).

schema_strengthening(Schema,Weakened,Operations) :-
    dict_keys(Schema,Old),
    dict_keys(Weakened,New),
    ord_subtract(Old,New,Deleted),
    maplist([Deleted,delete_class(Deleted)]>>true, Deleted, Operations0),
    ord_subtract(New,Old,Added),
    maplist({Weakened}/[Class,Operation]>>(
                (   Class = '@context'
                ->  get_dict(Class, Weakened, Definition),
                    Operation = replace_context(Definition)
                ;   get_dict(Class, Weakened, Definition),
                    Operation = create_class(Definition)
                )
            ),
            Added,
            Operations1),
    ord_intersection(Old,New,Shared),
    (   Shared \= []
    ->  frame_supermap(Schema,Supermap)
    ;   Supermap = supermap{}
    ),
    % We can do more here! Dropped properties should be accepted
    findall(Intermediate_Operations,
            (   member(Key, Shared),
                get_dict(Key,Schema,Old_Class),
                get_dict(Key,Weakened,New_Class),
                class_strengthened(Key,Old_Class,New_Class,Supermap,Intermediate_Operations)
            ),
            Operations_List),
    append(Operations_List, Operations2),
    append([Operations0,Operations1,Operations2],Operations).

/*
 * schema_concerns(+Before, +After, -Concerns) is det.
 *
 * The one place that says which stored documents can stop fitting when the
 * class dictionary Before becomes After. A class counts with everything that
 * it inherits. Concerns = [Class-Concern|_], for classes of Before only,
 * because no document can have a class which did not exist. A Concern is
 *
 *   gone                        the class cannot have documents any more
 *   parts(Choices, Properties)  the groups of @oneOf, by their keys, and the
 *                               properties whose change a document can miss
 *
 * A change that every document survives, such as a wider type, is no concern.
 */
schema_concerns(Before, After, Concerns) :-
    ancestors_by_class(Before, Old_Supermap),
    ancestors_by_class(After, New_Supermap),
    findall(Class, range_narrowed(Class, Before-Old_Supermap, After-New_Supermap), Narrowed_List),
    sort(Narrowed_List, Narrowed),
    default_prefixes(Defaults),
    findall(Class_Ex-Concern,
            (   get_dict(Class, Before, Definition),
                class_can_have_documents(Definition),
                class_concern(Class, Before-Old_Supermap, After-New_Supermap, Narrowed, Class_Concern),
                expand_concern(Class_Concern, Defaults, Concern),
                expand_dictionary_name(Class, Defaults, Class_Ex)),
            Unsorted),
    % A dict has no order that stays the same from one start to the next.
    sort(Unsorted, Concerns).

/*
 * migration_concerns(+Before, +After, +Operations, -Concerns) is det.
 *
 * As schema_concerns/3, for documents which the migration has converted. A
 * class that is new, or that another class was moved to, can have documents
 * here, and all of it is a concern.
 */
migration_concerns(Before, After, Operations, Concerns) :-
    migration_list_to_ast_list(Operations, Terms),
    findall(Key,
            (   member(move_class(_, Name), Terms),
                schema_name_key(Name, After, Key)),
            Moved),
    foldl([Key, Schema, Without]>>(
              del_dict(Key, Schema, _, Without)
          ->  true
          ;   Without = Schema),
          Moved, Before, Compared),
    schema_concerns(Compared, After, Changed),
    ancestors_by_class(After, Supermap),
    default_prefixes(Defaults),
    findall(Class_Ex-Concern,
            (   get_dict(Class, After, Definition),
                class_can_have_documents(Definition),
                \+ get_dict(Class, Compared, _),
                class_parts(Class, After, Supermap, Parts, Groups),
                pairs_keys(Parts, Properties),
                sort(Properties, Property_Set),
                expand_concern(parts(Groups, Property_Set), Defaults, Concern),
                expand_dictionary_name(Class, Defaults, Class_Ex)),
            New),
    append(Changed, New, Concerns).

migration_validation_objects(Concerns, Validations, New_Validations) :-
    maplist({Concerns}/[Validation, New_Validation]>>put_dict(
                _{ inside_migration: true, schema_concerns: Concerns },
                Validation, New_Validation),
            Validations, New_Validations).

expand_concern(gone, _Defaults, gone).
expand_concern(parts(Choices, Properties), Defaults, parts(Choices_Ex, Properties_Ex)) :-
    maplist(expand_names(Defaults), Choices, Choices_Ex),
    expand_names(Defaults, Properties, Properties_Ex).

expand_names(Defaults, Names, Names_Ex) :-
    maplist({Defaults}/[Name, Name_Ex]>>expand_dictionary_name(Name, Defaults, Name_Ex),
            Names, Names_Ex).

% A name in the class dictionary is shortened with the default prefixes only. A
% prefix that is not one of them belongs to an IRI that is complete, such as
% mycorp:schema:name.
expand_dictionary_name(Name, Defaults, Name_Ex) :-
    catch(prefix_expand_schema(Name, Defaults, Name_Ex),
          error(key_has_unknown_prefix(_), _),
          Name_Ex = Name).

/*
 * schema_change_concerns(+Validation_Object, -Concerns) is det.
 *
 * Every write of a schema opens its layer on the schema which it replaces, so
 * the parent of the layer is the schema before the change. The first schema
 * has no parent.
 */
schema_change_concerns(Validation_Object, Concerns) :-
    get_dict(schema_concerns, Validation_Object, Concerns),
    !.
schema_change_concerns(Validation_Object, Concerns) :-
    validation_objects_to_transaction_objects([Validation_Object], [After_Transaction]),
    maplist(schema_before_change, After_Transaction.schema_objects, Before_Schemas),
    create_class_dictionary(After_Transaction.put(schema_objects, Before_Schemas), Before),
    create_class_dictionary(After_Transaction, After),
    schema_concerns(Before, After, Concerns).

schema_before_change(After, Before) :-
    (   get_dict(read, After, Layer),
        ground(Layer),
        parent(Layer, Parent)
    ->  Before = After.put(read, Parent)
    ;   Before = After.put(read, _)
    ).

class_kind(Definition, Kind) :-
    get_dict('@type', Definition, Type),
    atom_string(Type_Atom, Type),
    memberchk(Type_Atom-Kind, ['Class'-class, 'TaggedUnion'-class, 'Enum'-enum, 'Foreign'-foreign]).

class_can_have_documents(Definition) :-
    class_kind(Definition, class),
    \+ get_dict('@abstract', Definition, _).

class_concern(Class, _, After-_, _, gone) :-
    \+ (   get_dict(Class, After, Definition),
           class_can_have_documents(Definition)),
    !.
class_concern(Class, Before-Old_Supermap, After-New_Supermap, Narrowed, parts(Choices, Properties)) :-
    class_parts(Class, Before, Old_Supermap, Old_Parts, Old_Groups),
    class_parts(Class, After, New_Supermap, New_Parts, New_Groups),
    findall(Property,
            (   member(Property-_, Old_Parts),
                \+ memberchk(Property-_, New_Parts)
            ;   member(Property-Part, New_Parts),
                findall(Old_Part, member(Property-Old_Part, Old_Parts), Same_Name),
                part_concerns(Same_Name, Part, Narrowed, New_Supermap)
            ),
            Property_List),
    sort(Property_List, Properties),
    exclude(choices_still_made(Old_Groups, Old_Parts), New_Groups, Choices),
    \+ ( Choices = [], Properties = [] ).

% The absence of a new choice is for its group to judge.
part_concerns([], property(Type), _Narrowed, _Supermap) :-
    \+ type_allows_absence(Type).
part_concerns([Old_Part|Old_Parts], Part, Narrowed, Supermap) :-
    \+ (   member(Same_Name, [Old_Part|Old_Parts]),
           part_still_fits(Same_Name, Part, Narrowed, Supermap)).

part_still_fits(property(Old), property(New), Narrowed, Supermap) :-
    type_still_fits(Old, New, Narrowed, Supermap).
part_still_fits(choice(Old), choice(New), Narrowed, Supermap) :-
    type_still_fits(Old, New, Narrowed, Supermap).

% A document makes exactly one choice in every group. It still does when the
% group has gained choices which the class did not know before.
choices_still_made(Old_Groups, Old_Parts, Keys) :-
    member(Old_Keys, Old_Groups),
    ord_subset(Old_Keys, Keys),
    ord_subtract(Keys, Old_Keys, Added),
    \+ (   member(Key, Added),
           memberchk(Key-_, Old_Parts)),
    !.

class_parts(Class, Schema, Supermap, Parts, Groups) :-
    get_dict(Class, Supermap, Supers),
    findall(Definition,
            (   member(Declaring, [Class|Supers]),
                get_dict(Declaring, Schema, Definition)),
            Definitions),
    findall(Property-property(Type),
            (   member(Definition, Definitions),
                \+ is_tagged_union_definition(Definition),
                declared_property(Definition, Property, Type)),
            Properties),
    findall(Group,
            (   member(Definition, Definitions),
                declared_group(Definition, Group)),
            Group_Dicts),
    findall(Key-choice(Type),
            (   member(Group, Group_Dicts),
                declared_property(Group, Key, Type)),
            Choices),
    append(Properties, Choices, Parts),
    findall(Keys,
            (   member(Group, Group_Dicts),
                findall(Key, declared_property(Group, Key, _), Key_List),
                sort(Key_List, Keys)),
            Groups).

declared_property(Definition, Property, Type) :-
    get_dict(Property, Definition, Type),
    \+ has_at(Property).

is_tagged_union_definition(Definition) :-
    get_dict('@type', Definition, Type),
    atom_string('TaggedUnion', Type).

% The class dictionary holds a single group as a dict, not as a list.
declared_group(Definition, Definition) :-
    is_tagged_union_definition(Definition).
declared_group(Definition, Group) :-
    get_dict('@oneOf', Definition, Groups),
    (   is_dict(Groups)
    ->  Group = Groups
    ;   member(Group, Groups)
    ).

type_still_fits(Old, New, Narrowed, Supermap) :-
    type_class(Old, Old_Class),
    \+ memberchk(Old_Class, Narrowed),
    (   Old =@= New
    ->  true
    ;   type_weaken(Old, New, Supermap),
        type_bounds(Old, Old_Min, Old_Max),
        type_bounds(New, New_Min, New_Max),
        New_Min =< Old_Min,
        New_Max >= Old_Max
    ).

type_class(Type, Class) :-
    (   is_dict(Type)
    ->  get_dict('@class', Type, Class_Text)
    ;   Class_Text = Type
    ),
    atom_string(Class, Class_Text).

type_allows_absence(Type) :-
    type_bounds(Type, Min, _),
    Min =:= 0.

% How many triples a document can have for a property of the type.
type_bounds(Type, Min, Max) :-
    is_dict(Type),
    !,
    get_dict('@type', Type, Family_Text),
    atom_string(Family, Family_Text),
    type_family_bounds(Family, Type, Min, Max).
type_bounds(_Type, 1, 1).

type_family_bounds('Optional', _Type, 0, 1) :- !.
type_family_bounds('List', Type, Min, 1) :-
    !,
    (   get_dict('@mandatory', Type, _)
    ->  Min = 1
    ;   Min = 0
    ).
type_family_bounds(Family, Type, Min, Max) :-
    memberchk(Family, ['Set', 'Cardinality']),
    !,
    card_bounds(Type, Min, Max).
type_family_bounds('Array', _Type, 0, inf) :- !.
type_family_bounds(_Family, _Type, 1, 1).

% A value of the class or enum before the change can be none after it.
range_narrowed(Class, Before-Old_Supermap, After-New_Supermap) :-
    (   get_dict(Heir, Old_Supermap, Old_Supers),
        get_dict(Heir, New_Supermap, New_Supers),
        member(Class, Old_Supers),
        \+ memberchk(Class, New_Supers)
    ;   get_dict(Class, Before, Old_Definition),
        class_kind(Old_Definition, Old_Kind),
        \+ (   get_dict(Class, After, New_Definition),
               class_kind(New_Definition, New_Kind),
               kind_still_fits(Old_Kind, New_Kind, Old_Definition, New_Definition))
    ).

% The target of a link to a foreign class is not checked.
kind_still_fits(_, foreign, _, _) :-
    !.
kind_still_fits(class, class, _, _).
kind_still_fits(enum, enum, Old_Definition, New_Definition) :-
    get_dict('@value', Old_Definition, Old_Values),
    get_dict('@value', New_Definition, New_Values),
    subset(Old_Values, New_Values).

% A schema is compared before it is known to be sound, so a missing parent or a
% cycle must not matter here.
ancestors_by_class(Schema, Supermap) :-
    dict_keys(Schema, Classes),
    maplist({Schema}/[Class, Class-Supers]>>(
                known_parents(Class, Schema, Parents),
                class_ancestors(Parents, Schema, [], Supers)),
            Classes, Pairs),
    dict_create(Supermap, supermap, Pairs).

class_ancestors([], _Schema, Ancestors, Ancestors).
class_ancestors([Class|Classes], Schema, Seen, Ancestors) :-
    (   memberchk(Class, Seen)
    ->  class_ancestors(Classes, Schema, Seen, Ancestors)
    ;   known_parents(Class, Schema, Parents),
        append(Parents, Classes, Rest),
        class_ancestors(Rest, Schema, [Class|Seen], Ancestors)
    ).

known_parents(Class, Schema, Parents) :-
    (   immediate_class_supers(Class, Schema, Parents)
    ->  true
    ;   Parents = []
    ).

schema_inference_rule(weakening, Before, After, Operations) :-
    catch(
        schema_weakening(Before, After, Operations),
        error(weakening_failure(_),_),
        fail
    ).
schema_inference_rule(strengthening, Before, After, Operations) :-
    schema_strengthening(Before, After, Operations).

plan_schema_migration(Before, After, Recorded, Operations) :-
    once((
        (   schema_inference_rule(weakening, Before, After, Terms),
            migration_terms_json(Terms, Before, After, Candidate)
        ;   Recorded \= [],
            Candidate = Recorded,
            migration_list_to_ast_list(Candidate, Terms)
        ;   catch(schema_inference_rule(strengthening, Before, After, Terms),
                  error(weakening_failure(_), _), fail),
            migration_terms_json(Terms, Before, After, Candidate)
        ),
        Terms \= [],
        catch(interpret_schema_operations(Terms, Before, Expected),
              error(schema_operation_failed(_, _), _), fail),
        atom_json_dict(Expected_JSON, Expected, [width(0)]),
        atom_json_dict(After_JSON, After, [width(0)]),
        Expected_JSON == After_JSON,
        Operations = Candidate
    )).

migration_terms_json(Terms, Before, After, Operations) :-
    (   get_dict('@context', Before, Context),
        get_dict('@context', After, Context)
    ->  migration_terms_json(Terms, After, Operations)
    ;   migration_list_to_ast_list(Operations, Terms)
    ).

migration_terms_json(Terms, Schema, Operations) :-
    migration_list_to_ast_list(Expanded, Terms),
    (   get_dict('@context', Schema, Context)
    ->  context_prefixes(Context, Prefixes, _),
        maplist({Prefixes}/[Ex, C]>>contract_operation_json(Ex, Prefixes, C),
                Expanded, Operations)
    ;   Expanded = Operations
    ).

stage_schema_migration(Before, Operations, Expected, After) :-
    perform_instance_migration_on_transaction(
        Before, Operations, Staged, _Result,
        [dry_run(true), forbid_instance_rewrites(true)]),
    Before.instance_objects = [Before_Instance],
    do_or_die(
        (   create_class_dictionary(Staged, Actual),
            Actual =@= Expected
        ),
        error(apply_unsupported_schema_migration, _)),
    put_dict(instance_objects, Staged, [Before_Instance.put(write, _)], After).

perform_migration_rule(weakening,_Before, After, Operations_List, Validation_Out, Meta_Data) :-
    transaction_objects_to_validation_objects([After], [Validation]),
    length(Operations_List, Schema_Operations),
    Meta_Data = _{ instance_operations:0,
				   schema_operations: Schema_Operations
                 },
    (   Operations_List = []
    ->  Validation = Validation_Out
    ;   get_dict(schema_objects, Validation, [Schema_Object]),
        put_dict(_{changed:true}, Schema_Object, Schema_Object_Changed),
        put_dict(_{schema_objects:[Schema_Object_Changed]}, Validation, Validation_Out)
    ).
perform_migration_rule(strengthening, Before, After, Operations_List, Validation_Out, Meta_Data) :-
    interpret_instance_operations(Operations_List, Before, After, Count),
    transaction_objects_to_validation_objects([After], [Validation]),
    length(Operations_List, Schema_Operations),
    Meta_Data = _{ instance_operations: Count,
				   schema_operations: Schema_Operations
                 },
    (   Operations_List = []
    ->  Validation = Validation0
    ;   get_dict(schema_objects, Validation, [Schema_Object]),
        put_dict(_{changed:true}, Schema_Object, Schema_Object_Changed),
        put_dict(_{schema_objects:[Schema_Object_Changed]}, Validation, Validation0)
    ),
    (   Count > 0
    ->  Validation0 = Validation_Out
    ;   get_dict(schema_objects, Validation0, [Schema_Object]),
        put_dict(_{changed:true}, Schema_Object, Schema_Object_Changed),
        put_dict(_{schema_objects:[Schema_Object_Changed]}, Validation0, Validation_Out)
    ).

infer_migration(Rule, [Validation], [New_Validation], Meta_Data) :-
    validation_objects_to_transaction_objects([Validation],[After_Transaction]),
    Descriptor = (Validation.descriptor),
    open_descriptor(Descriptor, Before_Transaction),
    create_class_dictionary(Before_Transaction, Before),
    create_class_dictionary(After_Transaction, After),
    schema_inference_rule(Rule, Before, After, Operations),
    /* Ops re-expand under the new context when replayed, so contract
     * under it here: the record stays portable and the perform path
     * sees the same vocabulary a user would submit. */
    migration_terms_json(Operations, After, Operations_List),
    !,
    perform_migration_rule(Rule, Before_Transaction, After_Transaction, Operations_List, Validation0, Meta_Data),
    atom_json_dict(Migration, Operations_List, [default_tag(json), width(0)]),
    (   get_dict(commit_info, Validation, Commit_Info)
    ->  true
    ;   Commit_Info = commit_info{}),
    put_dict(_{ migration: Migration }, Commit_Info, Commit_Info0),
    schema_concerns(Before, After, Concerns),
    put_dict(_{commit_info: Commit_Info0, schema_concerns: Concerns}, Validation0, New_Validation),
    copy_validation_change_status(Validation, New_Validation),
    keep_instance_changes(Validation, New_Validation).

copy_validation_change_status(Old_Validation,New_Validation) :-
    Old_Schemas = (Old_Validation.schema_objects),
    sort(descriptor, @<, Old_Schemas, Old_Schemas_Sorted),
    New_Schemas = (New_Validation.schema_objects),
    sort(descriptor, @<, New_Schemas, New_Schemas_Sorted),
    maplist(
        [Old_Schema, New_Schema]>>(
            get_dict(changed, Old_Schema, Changed),
            nb_set_dict(changed, New_Schema, Changed)
        ),
        Old_Schemas_Sorted,
        New_Schemas_Sorted
    ).

% The inferred migration starts from the layers which the transaction has
% already written, where the documents of that transaction no longer show as a
% change. They still have to be checked and committed as one.
keep_instance_changes(Old_Validation, New_Validation) :-
    [Old_Instance] = Old_Validation.instance_objects,
    [New_Instance] = New_Validation.instance_objects,
    keep_graph_change(Old_Instance, New_Instance).

keep_graph_change(Old_Graph, New_Graph) :-
    (   get_dict(changed, Old_Graph, true),
        get_dict(changed, New_Graph, false)
    ->  get_dict(layer_changes, Old_Graph, Layer_Changes),
        nb_set_dict(changed, New_Graph, true),
        nb_set_dict(layer_changes, New_Graph, Layer_Changes)
    ;   true
    ).

infer_weakening_migration(Validations,New_Validations, Meta_Data) :-
    infer_migration(weakening, Validations, New_Validations, Meta_Data).

infer_arbitrary_migration(Validations,New_Validations, Meta_Data) :-
    infer_migration(strengthening, Validations, New_Validations, Meta_Data).

/* upcast_class_property(Class, Property, New_Type) */
upcast_class_property(Class, Property, New_Type_Candidate, Before, After) :-
    schema_name_key(Class, Before, Class_Key),
    schema_name_key(Property, Before, Property_Key),

    % Backward compatible fix for bug https://github.com/terminusdb/terminusdb/issues/1853
    (   is_dict(New_Type_Candidate),
        get_dict('@type', New_Type_Candidate, 'Class')
    ->  atom_string(Raw_Property_Key, Property),
        get_dict(Raw_Property_Key, New_Type_Candidate, New_Type)
    ;   New_Type = New_Type_Candidate
    ),
    get_dict('@context', Before, Context),
    expand_migration_type(New_Type, Context, New_Type_Ex),

    get_dict(Class_Key, Before, Before_Class_Document),
    get_dict(Property_Key, Before_Class_Document, Type_Definition),
    frame_supermap(Before, Supermap),
    do_or_die(
        type_weaken(Type_Definition, New_Type_Ex, Supermap),
        error(not_an_irrefutable_weakening_operation(
                  upcast_class_property,
                  Class,
                  Property,
                  New_Type),
              _)
    ),
    put_dict(Property_Key, Before_Class_Document, New_Type_Ex, After_Class_Document),
    put_dict(Class_Key, Before, After_Class_Document, After),
    class_children_valid_properties(Class_Key, After).

/* cast_class_property(Class, Property, New_Type, Default_Or_Error) */
cast_class_property(Class, Property, New_Type, _Default_Or_Error, Before, After) :-
    schema_name_key(Class, Before, Class_Key),
    schema_name_key(Property, Before, Property_Key),

    get_dict(Class_Key, Before, Before_Class_Document),
    get_dict(Property_Key, Before_Class_Document, _Type_Definition),
    get_dict('@context', Before, Context),
    expand_migration_type(New_Type, Context, New_Type_Ex),
    put_dict(Property_Key, Before_Class_Document, New_Type_Ex, After_Class_Document),
    put_dict(Class_Key, Before, After_Class_Document, After),
    class_children_valid_properties(Class_Key, After).

/* change_parents(Class, [Parent1,...ParentN], [property_default(Property1, Default1)])
 */
change_parents(Class, Parent_List, Property_Defaults, Before, After) :-
    schema_name_key(Class, Before, Class_Key),
    get_dict('@context', Before, Context),
    maplist({Context}/[P, P_Ex]>>expand_migration_type(P, Context, P_Ex),
            Parent_List, Parent_List_Ex),
    get_dict(Class_Key, Before, Before_Class_Document),
    put_dict(_{ '@inherits' : Parent_List_Ex}, Before_Class_Document, After_Class_Document),
    put_dict(Class_Key, Before, After_Class_Document, After),
    check_children_property_defaults(Before, After, Class_Key, Property_Defaults).

check_children_property_defaults(Before, After, Class_Key, Property_Defaults) :-
    frame_supermap(After, After_Supermap),
    frame_supermap(Before, Before_Supermap),
    invert_supermap(After_Supermap, Childmap),
    check_children_property_defaults(Before, After, Class_Key, Before_Supermap, After_Supermap, Childmap, Property_Defaults).

check_children_property_defaults(Before, After, Class_Key, Before_Supermap, After_Supermap, Childmap, Property_Defaults) :-
    class_properties_valid_properties(Class_Key, After_Supermap, After, After_Properties),
    class_properties_valid_properties(Class_Key, Before_Supermap, Before, Before_Properties),
    get_dict('@context', Before, Context),
    context_prefixes(Context, Witness_Prefixes, _Defaults),
    maplist(
        {Context}/[property_default(P, D), property_default(P_Ex, D)]>>(
            expand_migration_type(P, Context, P_Ex)
        ),
        Property_Defaults,
        Property_Defaults_Ex),
    findall(
        Property-Type,
        (   get_dict(Property, After_Properties, Type),
            \+ get_dict(Property, Before_Properties, _)
        ),
        Added
    ),
    forall(
        member(Property-Type, Added),
        (   type_is_optional(Type)
        ->  true
        ;   contract_schema_name(Class_Key, Witness_Prefixes, Class_W),
            contract_schema_name(Property, Witness_Prefixes, Property_W),
            do_or_die(
                member(property_default(Property, _), Property_Defaults_Ex),
                error(required_property_has_no_default(Class_W,Property_W), _)
            )
        )
    ),
    forall(
        (   get_dict(Property, After_Properties, Type2),
            get_dict(Property, Before_Properties, Type1)
        ),
        (   contract_schema_name(Class_Key, Witness_Prefixes, Class_W2),
            contract_schema_name(Property, Witness_Prefixes, Property_W2),
            contract_migration_type_(Type1, Witness_Prefixes, Type1_W),
            contract_migration_type_(Type2, Witness_Prefixes, Type2_W),
            do_or_die(
                Type1 = Type2,
                error(property_type_changed_due_to_parent_change(Class_W2, Property_W2, Type1_W, Type2_W), _)
            )
        )
    ),
    forall(
        member(property_default(Property_Atom, _), Property_Defaults_Ex),
        (   contract_schema_name(Class_Key, Witness_Prefixes, Class_W3),
            contract_schema_name(Property_Atom, Witness_Prefixes, Property_W3),
            do_or_die(
                memberchk(Property_Atom-_, Added),
                error(unused_property_default(Class_W3, Property_W3), _)
            )
        )
    ),
    (   get_dict(Class_Key, Childmap, Child_Classes)
    ->  forall(
            member(Child, Child_Classes),
            (   atom_string(Child_Key, Child),
                check_children_property_defaults(Before, After, Child_Key, Before_Supermap, After_Supermap, Childmap, Property_Defaults)
            )
        )
    ;   true
    ).

invert_supermap(Supermap, Childmap) :-
    findall(
        Parent-Child,
        (   get_dict(Child, Supermap, Parents),
            member(Parent, Parents)
        ),
        Pairs
    ),
    sort(Pairs, Sorted_Pairs),
    create_childmap(Sorted_Pairs, Childmap).

create_childmap(Pairs, Childmap) :-
    maplist([Key-Value,Key-[Value]]>>true, Pairs, List_Pairs),
    create_child_lists(List_Pairs, Lists),
    dict_create(Childmap, children, Lists).

create_child_lists([], []).
create_child_lists([Key-Value], [Key-Value]).
create_child_lists([Key-Value1, Key-Value2|Rest], Result) :-
    !,
    append(Value1,Value2,Value),
    create_child_lists([Key-Value|Rest], Result).
create_child_lists([Key-Value|Rest], [Key-Value|Result]) :-
    create_child_lists(Rest, Result).

class_children_valid_properties(Class_Key, After) :-
    class_children_valid_properties(Class_Key, After, _).

class_children_valid_properties(Class_Key, After, Properties) :-
    frame_supermap(After, Supermap),
    invert_supermap(Supermap, Childmap),
    class_children_valid_properties(Class_Key, Supermap, Childmap, After, Properties).

class_children_valid_properties(Class_Key, Supermap, Childmap, After, Properties) :-
    class_properties_valid_properties(Class_Key, Supermap, After, Properties),
    (   get_dict(Class_Key, Childmap, Children)
    ->  maplist({Supermap, Childmap, After}/[Child]>>(
                    atom_string(Child_Key, Child),
                    class_children_valid_properties(Child_Key, Supermap, Childmap, After, _)
                ), Children)
    ;   true
    ).

class_properties_valid_properties(Class_Key, Supermap, After, Valid) :-
    get_dict(Class_Key, Supermap, Parents),
    findall(
        Property-Range,
        (   (   Current_Class = Class_Key
            ;   member(Parent, Parents),
                atom_string(Current_Class, Parent)
            ),
            get_dict(Current_Class, After, Class_Document),
            get_dict(Property, Class_Document, Range),
            \+ has_at(Property)
        ),
        Pairs
    ),
    pairs_satisfying_diamond_property(Pairs, Class_Key, Supermap, Collapsed_Pairs),
    get_dict(Class_Key, After, Class_Document),
    check_class_document_pairs(Class_Document, Collapsed_Pairs),
    dict_create(Valid, frame, Collapsed_Pairs).

check_class_document_pairs(Class_Document, Pairs) :-
    get_dict('@id', Class_Document, Class),
    forall(
        (   get_dict(Property, Class_Document, Range),
            \+ has_at(Property)
        ),
        do_or_die(
            member(Property-Range, Pairs),
            error(violation_of_diamond_property(Class, Property), _)
        )
    ).

/***********************************
 *                                 *
 *  The schema update interpreter  *
 *                                 *
 ***********************************/
/*
 * The operation witness echoes the dictionary it ran against —
 * contract it back to the user's names before it surfaces.
 */
schema_operation_failed_error(Op, Before, Error) :-
    operation_string(Op, Op_String),
    (   get_dict('@context', Before, Context)
    ->  context_prefixes(Context, Witness_Prefixes, _Defaults)
    ;   default_prefixes(Witness_Prefixes)
    ),
    contract_class_dictionary(Before, Witness_Prefixes, Before_C),
    Error = error(schema_operation_failed(Op_String, Before_C), _).

interpret_schema_operation_(Op, Before, After) :-
    Op =.. [OpName|Args],
    append(Args, [Before, After], Args1),
    Pred =.. [OpName|Args1],
    catch(
        call(Pred),
        error(existence_error(procedure,_), _),
        (   schema_operation_failed_error(Op, Before, Error),
            throw(Error)
        )
    ),
    !.
interpret_schema_operation_(Op, Before, _After) :-
    schema_operation_failed_error(Op, Before, Error),
    throw(Error).

interpret_schema_operations([], Schema, Schema).
interpret_schema_operations([Op|Operations], Before_Schema, After_Schema) :-
    interpret_schema_operation_(Op, Before_Schema, Middle_Schema),
    interpret_schema_operations(Operations, Middle_Schema, After_Schema).

/*
 * Deleting a foreign class while a bare Foreign spec still points at it
 * cannot succeed: re-elaborating the spec on write re-materializes the
 * sys:Foreign stub, silently undoing the delete. Reject with the same
 * witness a deleted normal class yields when references remain.
 */
refute_delete_referenced_foreign(Before, Name) :-
    database_schema(Before, Schema),
    database_prefixes(Before, Prefixes),
    prefix_expand_schema(Name, Prefixes, Name_Ex),
    global_prefix_expand(sys:'Foreign', Foreign),
    xrdf(Schema, Name_Ex, rdf:type, Foreign),
    global_prefix_expand(rdf:type, RDFType),
    global_prefix_expand(sys:class, SysClass),
    xrdf(Schema, _S, P_Ex, Name_Ex),
    \+ memberchk(P_Ex, [RDFType, SysClass]),
    !,
    throw(error(schema_check_failure([witness{ '@type': not_a_class_or_base_type,
                                             class: Name_Ex,
                                             property: P_Ex }]),_)).
refute_delete_referenced_foreign(_, _).

/* A sys:Foreign class is a stub whose real definition lives in another
 * database. Property-level ops on it would store phantom fields on the
 * stub, so reject them before the class dictionary is rebuilt.
 */
property_mutation_operation(create_class_property(Class,_,_), Class).
property_mutation_operation(create_class_property(Class,_,_,_), Class).
property_mutation_operation(delete_class_property(Class,_), Class).
property_mutation_operation(move_class_property(Class,_,_), Class).
property_mutation_operation(upcast_class_property(Class,_,_), Class).
property_mutation_operation(cast_class_property(Class,_,_,_), Class).

refute_foreign_class_mutation(Before, Name) :-
    database_schema(Before, Schema),
    database_prefixes(Before, Prefixes),
    prefix_expand_schema(Name, Prefixes, Name_Ex),
    global_prefix_expand(sys:'Foreign', Foreign),
    xrdf(Schema, Name_Ex, rdf:type, Foreign),
    !,
    throw(error(schema_check_failure([witness{ '@type': cannot_modify_foreign_class,
                                             class: Name_Ex }]),_)).
refute_foreign_class_mutation(_, _).

/* Both foreign-class guards must run on the parsed ops before
 * calculate_schema_migration interprets them on the class dictionary:
 * the dictionary path fails generically (delete of a missing property)
 * or silently resurrects foreign stubs, losing the typed witness.
 */
refute_foreign_schema_operation(Before, delete_class(Name)) :-
    !,
    refute_delete_referenced_foreign(Before, Name).
refute_foreign_schema_operation(Before, Operation) :-
    property_mutation_operation(Operation, Name),
    !,
    refute_foreign_class_mutation(Before, Name).
refute_foreign_schema_operation(_, _).

/* A context replacement swaps only the context node. The generic
 * path would re-elaborate every class under the new @base/@schema,
 * re-minting their IRIs and orphaning stored instance references —
 * minting must steer only new identifiers. The op's context field is
 * unambiguous, so a missing '@type' means "@context". */
interpret_schema_operation(replace_context(Context_In), Before, Before) :-
    !,
    (   get_dict('@type', Context_In, "@context")
    ->  Context = Context_In
    ;   put_dict('@type', Context_In, "@context", Context)
    ),
    replace_context_document(Before, Context).
interpret_schema_operation(Operation, Before, After) :-
    calculate_schema_migration(Before, [Operation], Schema),
    replace_schema(Before, Schema, After).

/*************************************
 *                                   *
 *  The instance update interpreter  *
 *                                   *
 *************************************/
/*

We will use a shared instance, but a different schema

Schema1   Instance   Schema2
       \  /       \   /
     Before,      After


TODO: We need to pay attempt to the schema type, as we need to know if we are an Array, or List.

*/


extract_simple_type(Type, Simple) :-
    is_dict(Type),
    !,
    get_dict('@type', Type, Family),
    atom_string(Family_Name, Family),
    memberchk(Family_Name, ['Set', 'Optional', 'Cardinality']),
    get_dict('@class', Type, Simple_Unexpanded),
    default_prefixes(Prefixes),
    prefix_expand_schema(Simple_Unexpanded, Prefixes, Simple).
extract_simple_type(Type, Type). % implict \+ is_dict(Type)


rewrite_document_key_value('@id',Id_A,Type_A,Type_B,Key,Id_B) =>
    atom_concat(Type_A, Id_Suffix, Id_A),
    atom_concat(Type_B, Id_Suffix, Id_B),
    Key = '@id'.
rewrite_document_key_value('@type',Type,Type_A,Type_B,Key,Value),
atom_string(Type,Type_A) =>
    atom_string(Value,Type_B),
    Key = '@type'.
rewrite_document_key_value(P,V,Type_A,Type_B,Key,Value) =>
    P = Key,
    rewrite_document_ids(V,Type_A,Type_B,Value).

rewrite_document_ids(Document, Class_A, Class_B, New_Document),
is_dict(Document) =>
    findall(
        Key-Value,
        (   get_dict(K, Document, V),
            rewrite_document_key_value(K,V,Class_A,Class_B,Key,Value)
        ),
        Pairs
    ),
    dict_create(New_Document, json, Pairs).
rewrite_document_ids(Document, Class_A, Class_B, New_Document),
is_list(Document) =>
    maplist({Class_A,Class_B}/[D0,D1]>>rewrite_document_ids(D0,Class_A,Class_B,D1),
            Document, New_Document).
rewrite_document_ids(Value, _Class_A, _Class_B, New_Value) =>
    Value = New_Value.

delete_document_ids_key_value('@id',_,_,_) =>
    fail.
delete_document_ids_key_value(P,V,Key,Value) =>
    P = Key,
    delete_document_ids(V,Value).

delete_document_ids(Document, New_Document),
is_dict(Document) =>
    findall(
        Key-Value,
        (   get_dict(K, Document, V),
            delete_document_ids_key_value(K,V,Key,Value)
        ),
        Pairs
    ),
    dict_create(New_Document, json, Pairs).
delete_document_ids(Document, New_Document),
is_list(Document) =>
    maplist([D0,D1]>>delete_document_ids(D0,D1),
            Document, New_Document).
delete_document_ids(Value, New_Value) =>
    Value = New_Value.

%% same_key_strategy(+Old_Descriptor, +New_Descriptor, -Same)
%% Check if two key descriptors have the same strategy (type and fields).
%% Note: base(_) is the default key which generates random IDs identically
%% to random(_), so they are treated as equivalent strategies.
same_key_strategy(random(_), random(_), true) :- !.
same_key_strategy(base(_), random(_), true) :- !.
same_key_strategy(random(_), base(_), true) :- !.
same_key_strategy(base(_), base(_), true) :- !.
same_key_strategy(lexical(_, F), lexical(_, F), true) :- !.
same_key_strategy(hash(_, F), hash(_, F), true) :- !.
same_key_strategy(value_hash(_), value_hash(_), true) :- !.
same_key_strategy(_, _, false).

%% descriptor_base(+Descriptor, -Base)
%% Extract the base from a key descriptor.
descriptor_base(random(Base), Base).
descriptor_base(lexical(Base, _), Base).
descriptor_base(hash(Base, _), Base).
descriptor_base(value_hash(Base), Base).
descriptor_base(base(Base), Base).

%% find_root_document(+DB, +Uri, -Root_Uri)
%% Follow back-links from a subdocument URI upward to its root document.
%% Uses a visited set to detect cycles in corrupt data (analogous to the
%% open set cycle detection in path.pl's run_pattern_).
find_root_document(DB, Uri, Root_Uri) :-
    find_root_document_(DB, Uri, [Uri], Root_Uri).

find_root_document_(DB, Uri, Visited, Root_Uri) :-
    database_instance(DB, Instance),
    xrdf(Instance, Parent, _P, Uri),
    Parent \= Uri,
    \+ memberchk(Parent, Visited),
    xrdf(Instance, Parent, rdf:type, Parent_Type),
    (   is_subdocument(DB, Parent_Type)
    ->  find_root_document_(DB, Parent, [Parent|Visited], Root_Uri)
    ;   Root_Uri = Parent
    ).

%% strip_nonconforming_ids(+DB, +Prefixes, +JSON, -Clean_JSON)
%% Walk a document tree and selectively strip @id from subdocuments
%% whose ID prefix doesn't conform to the expected prefix for their type.
%% Preserves the top-level @id unconditionally.
strip_nonconforming_ids(DB, Prefixes, JSON, Clean_JSON) :-
    database_schema(DB, Schema),
    get_dict('@id', JSON, Id),
    dict_pairs(JSON, Tag, Pairs),
    convlist({Schema, Prefixes, Id}/[K-V, K-V2]>>(
                 strip_nonconforming_value_(Schema, Prefixes, [property(K), node(Id)], V, V2)
             ), Pairs, Clean_Pairs),
    dict_pairs(Clean_JSON, Tag, Clean_Pairs).

%% strip_nonconforming_value_(+Schema, +Prefixes, +Path, +Value, -Clean_Value)
%% For subdocument dicts: check prefix conformance, strip if non-conforming.
%% When a parent ID is stripped, all descendants are also stripped (cascading)
%% since their path prefixes embed the parent's ID.
%% Takes lightweight Schema instead of full transaction_object to reduce stack pressure.
strip_nonconforming_value_(Schema, Prefixes, Path, Value, Clean_Value) :-
    is_dict(Value),
    get_dict('@type', Value, SubType_Short),
    prefix_expand_schema(SubType_Short, Prefixes, SubType),
    schema_is_subdocument(Schema, SubType),
    !,
    schema_key_descriptor(Schema, Prefixes, SubType, Descriptor),
    descriptor_base(Descriptor, Base),
    'document/json':path_component([type(Base)|Path], Prefixes, [Expected_Prefix]),
    prefix_expand(Expected_Prefix, Prefixes, Expected_Prefix_Ex),
    (   get_dict('@id', Value, Sub_Id),
        prefix_expand(Sub_Id, Prefixes, Sub_Id_Ex),
        atom_concat(Expected_Prefix_Ex, _, Sub_Id_Ex)
    ->  % ID conforms - keep it, recurse into children with this ID as parent
        dict_pairs(Value, VTag, VPairs),
        convlist({Schema, Prefixes, Sub_Id}/[K-V0, K-V1]>>(
                     strip_nonconforming_value_(Schema, Prefixes, [property(K), node(Sub_Id)], V0, V1)
                 ), VPairs, Clean_VPairs),
        dict_pairs(Clean_Value, VTag, Clean_VPairs)
    ;   % ID doesn't conform - strip it and all descendant IDs (cascading)
        delete_document_ids(Value, Clean_Value)
    ).
strip_nonconforming_value_(Schema, Prefixes, Path, Value, Clean_Value) :-
    is_list(Value),
    !,
    convlist({Schema, Prefixes, Path}/[V0, V1]>>(
                 strip_nonconforming_value_(Schema, Prefixes, Path, V0, V1)
             ), Value, Clean_Value).
strip_nonconforming_value_(_Schema, _Prefixes, _Path, Value, Value).

delete_value(base_class(_),_,_) => true.
delete_value(unit,_,_) => true.
delete_value(enum(_,_),_,_) => true.
delete_value(_, Before, Value) =>
    database_prefixes(Before, Prefixes),
    delete_subdocument(Before, Prefixes, Value).


create_class_property_default_operation(Class, Property, Type, Default, After, Count) :-
    (   is_dict(Type),
        get_dict('@type', Type, FamilyElt),
        atom_string(Family, FamilyElt),
        Family = 'List'
    ->  database_and_default_prefixes(After, Prefixes),
        get_dict('@class', Type, List_Class),
        prefix_expand_schema(List_Class, Prefixes, List_Class_Ex),
        prefix_expand_schema(Property, Prefixes, P),
        count_solutions(
            (   ask(After,
                    isa(X, Class)),
                forall(
                    'document/json':list_id_key_context_triple(
                        Default,
                        object{'@type' : List_Class_Ex},
                        X,
                        P,
                        Prefixes,
                        t(ListS,ListP,ListO)),
                    ask(After,
                        insert(ListS, ListP, ListO)))),
            Count
        )
    ;   is_dict(Type),
        get_dict('@type', Type, "Array")
    ->  database_and_default_prefixes(After, Prefixes),
        get_dict('@dimensions', Type, Dimensions),
        get_dict('@class', Type, Array_Class),
        prefix_expand_schema(Array_Class, Prefixes, Array_Class_Ex),
        prefix_expand_schema(Property, Prefixes, P),
        count_solutions(
            (   ask(After,
                    isa(X, Class)),
                (   Default = []
                ->  true % an empty array stores no triples; the property is absent
                ;   elaborate_array_default(Default, Array_Class_Ex, Prefixes, Default_Dicts),
                    forall(
                        'document/json':array_id_key_context_triple(
                            Default_Dicts,
                            object{'@type' : Array_Class_Ex},
                            Dimensions,
                            X,
                            P,
                            Prefixes,
                            t(ListS,ListP,ListO)),
                        ask(After,
                            insert(ListS, ListP, ListO)))
                )),
            Count
        )
    ;   is_dict(Type),
        get_dict('@type', Type, "Foreign")
    ->  database_and_default_prefixes(After, Prefixes),
        prefix_expand(Default, Prefixes, Default_Id),
        count_solutions(
            ask(After,
                (   isa(X, Class),
                    insert(X, Property, Default_Id))),
            Count)
    ;   extract_simple_type(Type, Simple_Type)
    ->  (   is_list(Default),
            is_dict(Type),
            \+ type_bounds(Type, _, 1)
        ->  Defaults = Default
        ;   Defaults = [Default]
        ),
        database_and_default_prefixes(After, Prefixes),
        prefix_expand_schema(Simple_Type, Prefixes, Value_Type),
        count_solutions(
            (   ask(After,
                    isa(X, Class)),
                forall(
                    member(D, Defaults),
                    (   given_default(After, Prefixes, Value_Type, D, Value),
                        ask(After,
                            insert(X, Property, Value))))
            ),
            Count
        )
    ;   throw(
            error(
                not_irrefutable_property_creation(Class,Property,Type)))
    ).

/*
 * fitting_default(+After, +Type, +Default, -Values) is semidet.
 *
 * The values which a document needs for a property of the type. A default is
 * one value or a list of values. Fails when the default does not satisfy the
 * type.
 */
fitting_default(After, Type, Default, Values) :-
    (   is_list(Default)
    ->  Defaults = Default
    ;   Defaults = [Default]
    ),
    length(Defaults, Count),
    type_bounds(Type, Min, Max),
    Min =< Count,
    Count =< Max,
    type_class(Type, Class),
    database_and_default_prefixes(After, Prefixes),
    prefix_expand_schema(Class, Prefixes, Class_Ex),
    maplist(default_value(After, Prefixes, Class_Ex), Defaults, Values).

given_default(After, Prefixes, Class, Default, Value) :-
    do_or_die(default_value(After, Prefixes, Class, Default, Value),
              error(domain_error(Class, Default), _)).

default_value(After, Prefixes, Class, Default, Value) :-
    (   is_base_type(Class)
    ->  json_literal(Default, Literal),
        catch(typecast(Literal, Class, [prefixes(Prefixes)], Value),
              error(_, _),
              fail)
    ;   text(Default),
        (   enum_from_string_literal(After, Class, Default, Value)
        ->  true
        ;   prefix_expand(Default, Prefixes, Value),
            is_instance(After, Value, Class)
        )
    ).

json_literal(Default, Default^^Type) :-
    (   memberchk(Default, [true, false])
    ->  global_prefix_expand(xsd:boolean, Type)
    ;   text(Default)
    ->  global_prefix_expand(xsd:string, Type)
    ;   integer(Default)
    ->  global_prefix_expand(xsd:integer, Type)
    ;   number(Default)
    ->  global_prefix_expand(xsd:decimal, Type)
    ).

/*
 * A cast has nothing to convert in a document without a value. When the new
 * type requires one, the default is that value.
 */
fill_required_default(Before, After, Class, Property, Type, Default_Or_Error, Count) :-
    (   memberchk(Default_Or_Error, [default(Default), value(Default)]),
        \+ type_allows_absence(Type),
        fitting_default(After, Type, Default, Values)
    ->  count_solutions(
            (   distinct(X, ask(Before,
                                (   isa(X, Class),
                                    not(t(X, Property, _))))),
                forall(member(Value, Values),
                       ask(After, insert(X, Property, Value)))
            ),
            Count)
    ;   Count = 0
    ).

% array_id_key_context_triple expects elements in their elaborated
% document form: literals as {"@value":V,"@type":T} and references as
% {"@id":I}. Raw migration defaults arrive unelaborated, so wrap atomic
% leaf values accordingly and leave dicts (references, subdocuments)
% untouched.
elaborate_array_default([], _, _, []).
elaborate_array_default([H|T], Class_Ex, Prefixes, [HE|TE]) :-
    (   is_list(H)
    ->  elaborate_array_default(H, Class_Ex, Prefixes, HE)
    ;   is_dict(H)
    ->  HE = H
    ;   is_base_type(Class_Ex)
    ->  HE = json{'@value' : H, '@type' : Class_Ex}
    ;   prefix_expand(H, Prefixes, H_Ex),
        HE = json{'@id' : H_Ex}),
    elaborate_array_default(T, Class_Ex, Prefixes, TE).

create_class_property_operation(Class, Property, Type, _After, Count) :-
    (   is_dict(Type),
        type_is_optional(Type)
    ->  Count = 0
    ;   throw(
            error(
                unknown_irrefutable_property_creation(Class,Property,Type)))
    ).

delete_class_property_operation(Before, Class, Property, Type, Count) :-
    count_solutions(
        (   ask(Before,
                (   isa(X, Class),
                    t(X, Property, Value),
                    delete(X, Property, Value))),
            delete_value(Type,Before,Value)
        ),
        Count
    ).

class_properties_deleted_and_added(Before, After, C, Deleted, Added) :-
    class_frame(Before, C, Before_Frame),
    class_frame(After, C, After_Frame),
    findall(
        Prop-Type,
        (   get_dict(Prop, Before_Frame, Type),
            \+ has_at(Prop),
            \+ get_dict(Prop, After_Frame, _)
        ),
        Deleted
    ),
    findall(
        Prop-Type,
        (   get_dict(Prop, After_Frame, Type),
            \+ has_at(Prop),
            \+ get_dict(Prop, Before_Frame, _)
        ),
        Added
    ).

interpret_instance_operation_(delete_class(Class), Before, After, Count) :-
    count_solutions(
        (   get_document_uri_by_type(Before, Class, Uri),
            delete_document(After, Uri)
        ),
        Count
    ).
interpret_instance_operation_(create_class(_), _Before, _After, 0).
interpret_instance_operation_(abstract(Class), Before, _After, Count) :-
    database_prefixes(Before, Prefixes),
    prefix_expand_schema(Class, Prefixes, Class_Ex),
    count_solutions(
        (   ask(Before,
                t(Uri, rdf:type, Class_Ex)),
            once(delete_document(Before, Uri))
        ),
        Count
    ).
interpret_instance_operation_(not_abstract(_), _Before, _After, 0).
interpret_instance_operation_(unfoldable(_), _Before, _After, 0).
interpret_instance_operation_(not_unfoldable(_), _Before, _After, 0).
interpret_instance_operation_(replace_class_metadata(_,_), _Before, _After, 0).
interpret_instance_operation_(replace_class_documentation(_,_), _Before, _After, 0).
interpret_instance_operation_(replace_class_base(_,_), _Before, _After, 0).
interpret_instance_operation_(delete_class_base(_), _Before, _After, 0).
interpret_instance_operation_(replace_context_metadata(_), _Before, _After, 0).
interpret_instance_operation_(replace_context_documentation(_), _Before, _After, 0).
/* A context @base/@schema change is minting-only: stored IRIs are
 * immutable and references remain valid, so no instance triple moves.
 */
interpret_instance_operation_(replace_context(_), _Before, _After, 0).
interpret_instance_operation_(expand_enum(_Class, _Values), _Before, _After, 0).
/* Instance side of RebaseIRIPrefix: rewrite every triple whose
 * subject, predicate or object IRI starts with `from` — which includes
 * rdf:type class references, property predicates, document and
 * subdocument links, captured backlinks and list cons cells. Literal
 * objects are untouched (they are values, not IRI positions). The
 * schema graph is rewritten separately by the dictionary op;
 * inference graphs are rewritten here because no document layer owns
 * them. Counts rewritten triples. */
interpret_instance_operation_(rebase_iri_prefix(From, To), Before, _After, Count) :-
    database_prefixes(Before, DB_Prefixes),
    default_prefixes(Defaults),
    Prefixes = (Defaults.put(DB_Prefixes)),
    resolve_rebase_prefix(From, Prefixes, From_Ex),
    resolve_rebase_prefix(To, Prefixes, To_Ex),
    rebase_graph_iris(From_Ex, To_Ex, Before.instance_objects, Instance_Count),
    rebase_graph_iris(From_Ex, To_Ex, Before.inference_objects, Inference_Count),
    Count is Instance_Count + Inference_Count.
interpret_instance_operation_(move_class(Old_Class, New_Class), Before, After, Count) :-
    database_prefixes(Before, Prefixes),
    prefix_expand_schema(Old_Class, Prefixes, Old_Class_Ex),
    count_solutions(
        (   ask(Before,
                t(Uri, rdf:type, Old_Class_Ex)),
            once(
                (   get_document(Before, Uri, Document),
                    delete_document(Before, Uri),
                    rewrite_document_ids(Document, Old_Class, New_Class, Final_Document),
                    insert_document(After, Final_Document, New_Uri),
                    forall(
                        ask(After,
                            (   t(X, P, Uri),
                                delete(X, P, Uri),
                                insert(X, P, New_Uri))),
                        true)
                )
            )
        ),
        Count
    ).
interpret_instance_operation_(change_key(Class, _Type, _Properties), Before, After, Count) :-
    database_prefixes(Before, Prefixes),
    prefix_expand_schema(Class, Prefixes, Class_Ex),
    is_subdocument(After, Class_Ex),
    !,
    % For subdocument classes, we must process via their root parent documents
    % since subdocuments cannot be inserted as standalone documents.
    findall(Root_Uri,
        (   ask(Before, t(SubUri, rdf:type, Class_Ex)),
            find_root_document(Before, SubUri, Root_Uri)
        ),
        Root_Uris_Dup),
    sort(Root_Uris_Dup, Root_Uris),
    length(Root_Uris, Count),
    forall(
        member(Root_Uri, Root_Uris),
        (   get_document(Before, Root_Uri, Document),
            delete_document(Before, Root_Uri),
            strip_nonconforming_ids(After, Prefixes, Document, Final_Document),
            insert_document(After, Final_Document, _New_Uri)
        )
    ).
interpret_instance_operation_(change_key(Class, _Type, _Properties), Before, After, Count) :-
    database_prefixes(Before, Prefixes),
    prefix_expand_schema(Class, Prefixes, Class_Ex),
    \+ is_subdocument(After, Class_Ex),
    key_descriptor(Before, Prefixes, Class_Ex, Old_Descriptor),
    key_descriptor(After, Prefixes, Class_Ex, New_Descriptor),
    same_key_strategy(Old_Descriptor, New_Descriptor, true),
    !,
    % Same strategy: preserve top-level ID, selectively strip non-conforming subdoc IDs.
    % Use replace_document to handle delete+insert in the same transaction layer.
    % Since the top-level ID is preserved, no referencing triple updates needed.
    count_solutions(
        (   ask(Before,
                t(Uri, rdf:type, Class_Ex)),
            once(
                (   get_document(Before, Uri, Document),
                    strip_nonconforming_ids(After, Prefixes, Document, Final_Document),
                    replace_document(After, Final_Document, _New_Uri)
                )
            )
        ),
        Count
    ).
interpret_instance_operation_(change_key(Class, _Type, _Properties), Before, After, Count) :-
    database_prefixes(Before, Prefixes),
    prefix_expand_schema(Class, Prefixes, Class_Ex),
    \+ is_subdocument(After, Class_Ex),
    % Different strategy: strip all IDs and regenerate (original behavior)
    findall(
        New_Uri,
        (   ask(Before,
                t(Uri, rdf:type, Class_Ex)),
            once(
                (   get_document(Before, Uri, Document),
                    delete_document(Before, Uri),
                    delete_document_ids(Document, Final_Document),
                    insert_document(After, Final_Document, New_Uri),
                    forall(
                        ask(After,
                            (   t(X, P, Uri),
                                delete(X, P, Uri),
                                insert(X, P, New_Uri))),
                        true)
                )
            )
        ),
        Uris
    ),

    (   has_duplicates(Uris, Duplicates)
    ->  throw(error(id_overlap_after_key_change(Duplicates)))
    ;   true
    ),

    length(Uris, Count).

interpret_instance_operation_(delete_class_property(Class, Property), Before, _After, Count) :-
    % Todo: Tagged Union
    database_prefixes(Before, Prefixes),
    prefix_expand_schema(Class, Prefixes, Class_Ex),
    prefix_expand_schema(Property, Prefixes, P),
    once(class_predicate_type(Before,Class_Ex, P, Type)),
    delete_class_property_operation(Before, Class_Ex, P, Type, Count).
interpret_instance_operation_(create_class_property(Class, Property, Type, Default), _Before, After, Count) :-
    create_class_property_default_operation(Class, Property, Type, Default, After, Count).
interpret_instance_operation_(create_class_property(Class, Property, Type), _Before, After, Count) :-
    create_class_property_operation(Class, Property, Type, After, Count).
interpret_instance_operation_(upcast_class_property(Class, Property, New_Type_Candidate), _Before, After, Count) :-
    % Backward compatible fix for bug https://github.com/terminusdb/terminusdb/issues/1853
    (   is_dict(New_Type_Candidate),
        get_dict('@type', New_Type_Candidate, 'Class'),
        atom_string(Property_Key, Property)
    ->  get_dict(Property_Key, New_Type_Candidate, New_Type)
    ;   New_Type = New_Type_Candidate
    ),

    (   is_dict(New_Type),
        get_dict('@type', New_Type, Family),
        atom_string(Family_Name, Family),
        Family_Name = 'List'
    ->  % type_weaken only admits same-class or document-class weakening
        % for lists, so elements never need a rewrite.
        Count = 0
    ;   extract_simple_type(New_Type, Simple_Type)
    ->  count_solutions(
            (   default_prefixes(Prefixes),
                prefix_expand_schema(Simple_Type, Prefixes, Simple_Type_Ex),
                ask(After,
                    (   isa(X, Class),
                        t(X, Property, Old_Value),
                        delete(X, Property, Old_Value),
                        typecast(Old_Value, Simple_Type_Ex, Cast),
                        insert(X, Property, Cast)
                    )
                   )
            ),
            Count
        )
    ;   % Todo: Array / List
        operation_string(upcast_class_property(Class,Property,New_Type), Op_String),
        throw(error(not_implemented(Op_String), _))
    ).
interpret_instance_operation_(cast_class_property(Class, Property, New_Type, Default_or_Error), Before, After, Count) :-
    (   extract_simple_type(New_Type, Simple_Type)
    ->  count_solutions(
            (   % DB prefixes override defaults — (S)QName casts split on
                % the namespaces this database actually binds.
                database_and_default_prefixes(Before, DB_Prefixes),
                prefix_expand_schema(Simple_Type, DB_Prefixes, Simple_Type_Ex0),
                (   sub_atom(Simple_Type_Ex0, _, _, _, ':')
                ->  Simple_Type_Ex = Simple_Type_Ex0
                ;   % A bare name refers into the schema namespace —
                    % default_prefixes cannot see it, the database can.
                    prefix_expand_schema(Simple_Type_Ex0, DB_Prefixes, Simple_Type_Ex)
                ),
                class_with_property_of(Before, DB_Prefixes, Class, Property, Holder),
                ask(Before,
                    (   t(X, rdf:type, Holder),
                        t(X, Property, Value),
                        delete(X, Property, Value)
                    )),
                once(
                    (   (   Value = V^^Old_Type
                        ->  global_prefix_expand(Old_Type, Old_Type_Ex),
                            (   catch(typecast(V^^Old_Type_Ex, Simple_Type_Ex, [prefixes(DB_Prefixes)], Cast),
                                      error(E,_),
                                      (   (   E = casting_error(_,_)
                                          ;   E = unknown_type_casting_error(_,_)
                                          ;   E = unbound_prefix(_,_,_) )
                                      ->  fail
                                      ;   throw(error(E,_))))
                            ->  true
                            ;   % A string literal casts into an enum
                                % range when it names a member.
                                enum_from_string_literal(After, Simple_Type_Ex, V, Cast)
                            ->  true
                            ;   member(Default_or_Error, [default(Default), value(Default)])
                            ->  given_default(After, DB_Prefixes, Simple_Type_Ex, Default, Cast)
                            ;   Value = _^^Old_Type,
                                throw(error(bad_cast_in_schema_migration(Class,Property,Old_Type,New_Type), _))
                            )
                        ;   % A reference, not a typed literal —
                            % conversion depends on the target.
                            atomic(Value)
                        ->  (   database_context_object(Before, Data_Context),
                                prefix_expand(Value, Data_Context, Value_Ex),
                                prefix_expand_schema(Class, DB_Prefixes, Class_Ex),
                                prefix_expand_schema(Property, DB_Prefixes, Property_Ex),
                                cast_node_value(Before, After, Class_Ex, Property_Ex, Value_Ex, Simple_Type_Ex, Cast)
                            ->  true
                            ;   member(Default_or_Error, [default(Default), value(Default)])
                            ->  given_default(After, DB_Prefixes, Simple_Type_Ex, Default, Cast)
                            ;   throw(error(bad_cast_in_schema_migration(Class,Property,node,New_Type), _))
                            )
                        ;   member(Default_or_Error, [default(Default), value(Default)])
                        ->  given_default(After, DB_Prefixes, Simple_Type_Ex, Default, Cast)
                        ;   throw(error(bad_cast_in_schema_migration(Class,Property,node,New_Type), _))
                        ),
                        ask(After,
                            (   insert(X, Property, Cast)))
                    ))
            ),
            Cast_Count
        ),
        fill_required_default(Before, After, Class, Property, New_Type, Default_or_Error, Filled_Count),
        Count is Cast_Count + Filled_Count
    ;   % Todo: Array / List
        operation_string(cast_class_property(Class, Property, New_Type, Default_or_Error), Op_String),
        throw(error(not_implemented(Op_String), _))
    ).

interpret_instance_operation_(move_class_property(Class,Old_Property,New_Property), _Before, After, Count) :-
    count_solutions(
        ask(After,
            (   isa(X, Class),
                t(X, Old_Property, Y),
                delete(X, Old_Property, Y),
                insert(X, New_Property, Y))),
        Count
    ).
interpret_instance_operation_(change_parents(Class,_,Property_Defaults), Before, After, Count) :-
    findall(C,
            class_subsumed(Before, C, Class),
            Before_Classes),
    findall(C,
            class_subsumed(After, C, Class),
            After_Classes),
    append(Before_Classes, After_Classes, Changed_Classes_Unsorted),
    sort(Changed_Classes_Unsorted, Changed_Classes),
    findall(
        Count,
        (   member(C, Changed_Classes),
            class_properties_deleted_and_added(Before, After, C, Deleted, Added),
            (   member(P-T, Deleted),
                delete_class_property_operation(Before, C, P, T, Count)
            ;   member(P-T, Added),
                atom_string(P, PString),
                (   memberchk(property_default(PString,Default), Property_Defaults)
                ->  create_class_property_default_operation(C, P, T, Default, After, Count)
                ;   create_class_property_operation(C, P, T, After, Count)
                )
            )
        ),
        Counts
    ),
    sum_list(Counts, Count).

interpret_instance_operation(Op, Before, After, Count) :-
    interpret_instance_operation_(Op, Before, After, Count),
    !.
interpret_instance_operation(Op, _Before, _After, _Count) :-
    operation_string(Op, Op_String),
    throw(error(instance_operation_failed(Op_String), _)).

/*
 * class_with_property_of(+Before, +Prefixes, +Class, +Property, -Holder) is nondet.
 *
 * Holder is Class, or an heir which takes the type of the property from it.
 * An heir which declares the property itself keeps its own type.
 */
class_with_property_of(Before, Prefixes, Class, Property, Holder) :-
    prefix_expand_schema(Class, Prefixes, Class_Ex),
    prefix_expand_schema(Property, Prefixes, Property_Ex),
    database_schema(Before, Schema),
    findall(Heir, class_subsumed(Before, Heir, Class_Ex), Heirs_Unsorted),
    sort([Class_Ex|Heirs_Unsorted], Heirs),
    include({Schema, Property_Ex}/[Heir]>>once(xrdf(Schema, Heir, Property_Ex, _)),
            Heirs, Declaring_Heirs),
    exclude(==(Class_Ex), Declaring_Heirs, Declaring),
    member(Holder, Heirs),
    \+ (   member(Other, Declaring),
           class_subsumed(Before, Holder, Other)).

/* Casting stored node references. The lexical value is an enum
 * member's canonical string form — it roundtrips into any enum whose
 * range contains it, so it is also what remaps a member across
 * enum→enum casts. Other references (documents, subdocuments) keep
 * their uncompressed IRI. Non-string, non-enum targets cannot hold
 * either form and reject.
 */
cast_node_value(Before, After, Class_Ex, Property_Ex, Value_Ex, Target_Ex, Cast) :-
    (   global_prefix_expand(xsd:string, Target_Ex)
    ->  (   cast_source_enum(Before, Class_Ex, Property_Ex, Enum_Ex),
            enum_value(Enum_Ex, Lexical, Value_Ex)
        ->  Cast = Lexical^^Target_Ex
        ;   Cast = Value_Ex^^Target_Ex
        )
    ;   database_schema(After, After_Schema),
        schema_type_descriptor(After_Schema, Target_Ex, enum(Target_Ex, Members)),
        cast_source_enum(Before, Class_Ex, Property_Ex, Enum_Ex),
        enum_value(Enum_Ex, Lexical, Value_Ex),
        member(Cast, Members),
        enum_value(_, Cast_Lexical, Cast),
        atom_string(Cast_Lexical, Lexical)
    ).

/* The old spec's innermost type resolves to an enum when the property
 * being cast was enum-typed — the discrimination between a member
 * node and a document link.
 */
cast_source_enum(Before, Class_Ex, Property_Ex, Enum_Ex) :-
    class_predicate_type(Before, Class_Ex, Property_Ex, Desc),
    cast_base_descriptor(Desc, Base),
    (   Base = enum(Enum_Ex, _)
    ->  true
    ;   atomic(Base),
        database_schema(Before, Schema),
        schema_type_descriptor(Schema, Base, enum(Enum_Ex, _))
    ).

cast_base_descriptor(optional(Desc), Base) :-
    !,
    cast_base_descriptor(Desc, Base).
cast_base_descriptor(set(Desc), Base) :-
    !,
    cast_base_descriptor(Desc, Base).
cast_base_descriptor(set(Desc,_,_), Base) :-
    !,
    cast_base_descriptor(Desc, Base).
cast_base_descriptor(cardinality(Desc,_,_), Base) :-
    !,
    cast_base_descriptor(Desc, Base).
cast_base_descriptor(Desc, Desc).

/* A string literal naming a member of the target enum casts to that
 * member's node — the symmetric direction of enum→string. */
enum_from_string_literal(After, Target_Ex, Value, Cast) :-
    database_schema(After, After_Schema),
    schema_type_descriptor(After_Schema, Target_Ex, enum(Target_Ex, Members)),
    member(Cast, Members),
    enum_value(_, Lexical, Cast),
    atom_string(Lexical, Value).

object_type(instance,instance_objects).
object_type(schema,schema_objects).

cycle_layer(Type, Before_Transaction, After_Transaction) :-
    object_type(Type,OT),
    get_dict(OT, Before_Transaction, [RWO]),
    get_dict(write, RWO, Builder),
    (   var(Builder)
    ->  Before_Transaction = After_Transaction
    ;   nb_commit(Builder, Layer),
        put_dict(_{read: Layer, write: _}, RWO, New_RWO),
        put_dict(OT, Before_Transaction, [New_RWO], After_Transaction)
    ),
    ensure_transaction_has_builder(Type, After_Transaction).

interpret_instance_operations([], _Before, _After, Instance_Count, Instance_Count).
interpret_instance_operations([Operation|Operations], Before, After, Instance_Count_In, Instance_Count_Out) :-
    interpret_instance_operation(Operation, Before, After, Instance_Count),
    Instance_Count1 is Instance_Count + Instance_Count_In,

    interpret_instance_operations(Operations, Before, After, Instance_Count1, Instance_Count_Out).

interpret_instance_operations(JSONOps, Before, After, Instance_Count) :-
    migration_list_to_ast_list(JSONOps, Ops),
    interpret_instance_operations(Ops, Before, After, 0, Instance_Count).


interpret_operations([], After_Transaction, After_Transaction, _, Instance_Count, Instance_Count).
interpret_operations([Operation|Operations], Before, After, Options, Instance_Count_In, Instance_Count_Out) :-
    interpret_schema_operation(Operation, Before, Intermediate0),
    cycle_layer(schema,Intermediate0,Intermediate1),

    interpret_instance_operation(Operation, Before, Intermediate1, Instance_Count),
    Instance_Count1 is Instance_Count + Instance_Count_In,
    cycle_layer(instance,Intermediate1, Intermediate2),
    check_instance_migration_delta(Intermediate2, Options),

    interpret_operations(Operations, Intermediate2, After, Options, Instance_Count1, Instance_Count_Out).

check_instance_migration_delta(Transaction, Options) :-
    (   option(forbid_instance_rewrites(true), Options)
    ->  Transaction.instance_objects = [Instance],
        do_or_die(
            (   layer_addition_count(Instance.read, 0),
                layer_removal_count(Instance.read, 0)
            ),
            error(apply_migration_rewrites_instances, _))
    ;   true
    ).

interpret_operations(JSONOps, Before, After, Options, Instance_Count) :-
    migration_list_to_ast_list(JSONOps, Ops),
    % Foreign-class guards before the dictionary preflight.
    maplist(refute_foreign_schema_operation(Before), Ops),
    % Preflight to test that everything is ok...
    calculate_schema_migration(Before, Ops, _),
    interpret_operations(Ops, Before, Intermediate, Options, 0, Instance_Count),
    squash_layer(Before, Intermediate, After).

squash_layer(Before,Intermediate,After) :-
    squash_layer(instance, Before, Intermediate, Intermediate0),
    squash_layer(schema, Before, Intermediate0, After).

squash_layer(Type,Before,Intermediate,After) :-
    % squash the result
    object_type(Type,OT),
    get_dict(OT, Before, [Before_RWO]),
    get_dict(read, Before_RWO, Before_Layer),

    get_dict(OT, Intermediate, [Intermediate_RWO]),
    get_dict(read, Intermediate_RWO, Intermediate_Layer),

    (   ground(Intermediate_Layer)
    ->  (   ground(Before_Layer)
        ->  squash_upto(Intermediate_Layer, Before_Layer, After_Layer)
        ;   After_Layer = Intermediate_Layer % first write to DB
        ),
        (   layer_addition_count(After_Layer, Additions),
            layer_removal_count(After_Layer, Removals),
            (   Additions \= 0
            ;   Removals \= 0)
        ->  Force_Write = true
        ;   Force_Write = false
        )
    ;   Force_Write = false % no data ever written to db
    ),

    put_dict(_{read: After_Layer, write: _, force_write: Force_Write}, Intermediate_RWO, After_RWO),
    put_dict(OT, Intermediate, [After_RWO], After).

/*
 * A convenient intermediate form using a dictionary:
 * { Class1 : Class_Description1, ... ClassN : Class_DescriptionN }
 *
 */
create_class_dictionary(Transaction, Dictionary) :-
    is_transaction(Transaction),
    Schema_Objects = (Transaction.schema_objects),
    forall(
        member(Schema_Object,Schema_Objects),
        (   get_dict(read, Schema_Object, Read),
            var(Read))
    ),
    !,
    Dictionary = json{}.
create_class_dictionary(Transaction, Dictionary) :-
    % The dictionary is the operate layer: documents are normalized to
    % the default-prefix rendering — database IRIs fully expanded,
    % xsd:/sys: forms compressed — so identity survives a context swap.
    % Rendering under the transaction's own context would make a context
    % change look like every class was deleted and recreated.
    Config = config{
                 skip: 0,
                 count: unlimited,
                 as_list: false,
                 compress: true,
                 unfold: true,
                 minimized: true
             },
    database_context_object(Transaction, Context),
    context_prefixes(Context, Prefixes, Defaults),
    findall(
        Class-Expanded_Document,
        (   api_document:api_get_documents(Transaction, schema, Config, Class_Document),
            expand_class_document_(Class_Document, Prefixes, Defaults, Expanded_Document),
            get_dict('@id',Expanded_Document, Class_String),
            atom_string(Class,Class_String)
        ),
        Pairs
    ),
    dict_create(Dictionary, json, ['@context'-Context|Pairs]).

class_dictionary_to_schema(Dictionary, [Context|Schema]) :-
    del_dict('@context', Dictionary, Context0, Class_Dictionary),
    put_dict(_{ '@type' : "@context"}, Context0, Context),
    context_prefixes(Context0, Merged_Prefixes, _Defaults),
    dict_pairs(Class_Dictionary, _, Pairs),
    maplist({Merged_Prefixes}/[_-Class,Contracted]>>contract_class_document(Class, Merged_Prefixes, Contracted), Pairs, Schema).

calculate_schema_migration(Transaction, Ops, Schema) :-
    create_class_dictionary(Transaction, Dictionary),
    interpret_schema_operations(Ops, Dictionary, After),
    class_dictionary_to_schema(After, Schema).

/*
 * Actually perform the upgrade
 */

replace_schema(Before_Transaction, Schema, After_Transaction) :-
    api_full_replace_schema(Before_Transaction, Schema),
    get_dict(schema_objects,Before_Transaction,[Schema_RW_Obj]),
    get_dict(write,Schema_RW_Obj,Builder),
    nb_commit(Builder, Layer),
    put_dict(_{write:_, read:Layer, force_write: true}, Schema_RW_Obj, New_Schema_RW_Obj),
    put_dict(_{schema_objects: [New_Schema_RW_Obj]}, Before_Transaction, After_Transaction).

perform_instance_migration(Descriptor, Commit_Info, Operations, Result, Options) :-
    (   option(dry_run(true), Options)
    ->  do_or_die(
            open_descriptor(Descriptor, Commit_Info, Transaction),
            error(unresolvable_absolute_descriptor(Descriptor),_)
        ),
        perform_instance_migration_on_transaction(Transaction, Operations, Result, Options)
    ;   perform_instance_migration_retry(Descriptor, Commit_Info, Operations, Result, Options)
    ).

perform_instance_migration_retry(Descriptor, Commit_Info, Operations, Result, Options) :-
    % restart logic here
    max_transaction_retries(Max),
    between(0, Max, _),
    do_or_die(
        open_descriptor(Descriptor, Commit_Info, Transaction),
        error(unresolvable_absolute_descriptor(Descriptor),_)
    ),
    perform_instance_migration_on_transaction(Transaction, Operations, Result, Options),
    !.
perform_instance_migration_retry(_, _, _, _, _) :-
    throw(error(transaction_retry_exceeded, _)).

perform_instance_migration_on_transaction(Before_Transaction, Operations, Result, Options) :-
    perform_instance_migration_on_transaction(Before_Transaction, Operations, _, Result, Options).

perform_instance_migration_on_transaction(Before_Transaction, Operations, After_Transaction, Result, Options) :-
    ensure_transaction_has_builder(instance, Before_Transaction),
    ensure_transaction_has_builder(schema, Before_Transaction),
    refute_ungated_rebase(Operations, Options),
    create_class_dictionary(Before_Transaction, Before),
    interpret_operations(Operations, Before_Transaction, After_Transaction, Options, Count),
    length(Operations, Op_Count),
    (   option(forbid_instance_rewrites(true), Options)
    ->  true % an apply checks what it commits
    ;   create_class_dictionary(After_Transaction, After),
        migration_concerns(Before, After, Operations, Concerns),
        (   option(dry_run(true), Options)
        ->  check_migration(After_Transaction, Concerns)
        ;   run_transactions([After_Transaction], false, _, [inside_migration(Concerns)])
        )
    ),

    (   option(verbose(true), Options)
    ->  create_class_dictionary(After_Transaction, Dictionary),
        class_dictionary_to_schema(Dictionary, Schema),
        Result = metadata{ schema_operations: Op_Count,
                           schema: Schema,
                           instance_operations: Count }
    ;   Result = metadata{ schema_operations: Op_Count,
                           instance_operations: Count }
    ).


check_migration(Transaction, Concerns) :-
    transaction_objects_to_validation_objects([Transaction], Validations0),
    migration_validation_objects(Concerns, Validations0, Validations),
    validate_validation_objects(Validations, false, Witnesses),
    do_or_die(Witnesses = [],
              error(schema_check_failure(Witnesses), _)).

/* RebaseIRIPrefix rewrites every stored IRI under `from` — destructive
 * enough that even as an explicit operation it requires opt-in. */
refute_ungated_rebase(Operations, Options) :-
    (   member(Operation, Operations),
        is_dict(Operation),
        get_dict('@type', Operation, "RebaseIRIPrefix"),
        \+ option(allow_destructive_migration(true), Options)
    ->  throw(error(destructive_migration_requires_opt_in("RebaseIRIPrefix"), _))
    ;   true).

:- begin_tests(migration).

:- use_module(core(util/test_utils)).

test(property_weakening_optional, [
         error(
             weakening_failure(
                 json{ reason: class_property_addition_not_optional,
                       message: "The class property which was added, did not have an optional type",
                       class: 'Squash',
                       property: is_a_pumpkin,
                       candidate: _Weakening}),
             _)]) :-

    class_property_optional(
        is_a_pumpkin,
        json{'@id':'Squash', '@key':json{'@fields':[genus, species], '@type':"Hash"}, '@type':'Class', colour:'xsd:string', genus:'xsd:string', is_a_pumpkin:'xsd:boolean', name:'xsd:string', shape:'xsd:string', species:'xsd:string'},
        'Squash', _Optional).

test(property_weakening, []) :-
    \+ class_property_weakened(
           d,
           json{'@id':'D', '@type':'Class', d:json{'@class':'xsd:string', '@type':'List'}},
           json{'@id':'D', '@type':'Class', d:json{'@class':'xsd:string', '@type':'List'}},
           'D',
           json{'D' : []},
           _Weakened).

test(scalar_to_list_is_not_weakening, []) :-
    \+ type_weaken('xsd:string',
                  json{'@class':'xsd:string', '@type':'List'},
                  json{}).

test(list_mandatory_marker_weakening, []) :-
    Optional = json{'@class':'xsd:string', '@type':'List'},
    Mandatory = json{'@class':'xsd:string', '@type':'List', '@mandatory':[]},
    type_weaken(Mandatory, Optional, json{}),
    \+ type_weaken(Optional, Mandatory, json{}),
    type_is_optional(Optional),
    \+ type_is_optional(Mandatory).

test(weaken_enum_failure, [
         error(weakening_failure(json{class:'Team',message:"An enum was changed to include a set of values which is not a superset",new:['Amazing Marketing','Information Technology'],old:['IT','Marketing'],reason:class_enum_value_change_not_a_weakening}), _)
     ]) :-
    schema_weakening(json{'@context':_1124{'@base':"http://i/",
                                           '@schema':"http://s/",
                                           '@type':'Context'},
                      'http://s/Team':json{'@id':'http://s/Team', '@type':'Enum',
                                  '@value':['IT', 'Marketing']}},
                     json{'@context':_1580{'@base':"http://i/",
                                           '@schema':"http://s/",
                                           '@type':'Context'},
                      'http://s/Team':json{'@id':'http://s/Team', '@type':'Enum',
                                  '@value':['Information Technology', 'Amazing Marketing']}}, _8856).

test(weaken_enum_success, []) :-
    schema_weakening(json{'@context':_1124{'@base':"http://i/",
                                           '@schema':"http://s/",
                                           '@type':'Context'},
                          'http://s/Team':json{'@id':'http://s/Team', '@type':'Enum',
                                      '@value':['IT', 'Marketing']}},
                     json{'@context':_1580{'@base':"http://i/",
                                           '@schema':"http://s/",
                                           '@type':'Context'},
                          'http://s/Team':json{'@id':'http://s/Team', '@type':'Enum',
                                      '@value':['IT', 'Marketing', 'Finance']}}, Operations),

    Operations = [  expand_enum('http://s/Team',['Finance']) ].

test(context_metadata_only_change_is_weakening, []) :-
    schema_weakening(
        json{'@context':json{'@base':"http://i/",
                             '@schema':"http://s/",
                             '@type':'Context',
                             '@metadata':json{foo:1}}},
        json{'@context':json{'@base':"http://i/",
                             '@schema':"http://s/",
                             '@type':'Context',
                             '@metadata':json{foo:2}}},
        Operations),
    Operations = [replace_context_metadata(json{foo:2})].

test(context_documentation_only_change_is_weakening, []) :-
    schema_weakening(
        json{'@context':json{'@base':"http://i/",
                             '@schema':"http://s/",
                             '@type':'Context',
                             '@documentation':json{'@title':"Old"}}},
        json{'@context':json{'@base':"http://i/",
                             '@schema':"http://s/",
                             '@type':'Context',
                             '@documentation':json{'@title':"New"}}},
        Operations),
    Operations = [replace_context_documentation(json{'@title':"New"})].

test(class_base_change_is_weakening, []) :-
    schema_weakening(
        json{'@context':json{'@base':"http://i/",
                             '@schema':"http://s/",
                             '@type':'Context'},
             'http://s/F':json{'@id':'http://s/F', '@type':'Class',
                      '@base':"things/",
                      'http://s/f':'xsd:string'}},
        json{'@context':json{'@base':"http://i/",
                             '@schema':"http://s/",
                             '@type':'Context'},
             'http://s/F':json{'@id':'http://s/F', '@type':'Class',
                      '@base':"objects/",
                      'http://s/f':'xsd:string'}},
        Operations),
    Operations = [replace_class_base('http://s/F',"objects/")].

test(class_base_addition_is_weakening, []) :-
    schema_weakening(
        json{'@context':json{'@base':"http://i/",
                             '@schema':"http://s/",
                             '@type':'Context'},
             'http://s/F':json{'@id':'http://s/F', '@type':'Class',
                      'http://s/f':'xsd:string'}},
        json{'@context':json{'@base':"http://i/",
                             '@schema':"http://s/",
                             '@type':'Context'},
             'http://s/F':json{'@id':'http://s/F', '@type':'Class',
                      '@base':"objects/",
                      'http://s/f':'xsd:string'}},
        Operations),
    Operations = [replace_class_base('http://s/F',"objects/")].

test(class_base_removal_is_weakening, []) :-
    schema_weakening(
        json{'@context':json{'@base':"http://i/",
                             '@schema':"http://s/",
                             '@type':'Context'},
             'http://s/F':json{'@id':'http://s/F', '@type':'Class',
                      '@base':"things/",
                      'http://s/f':'xsd:string'}},
        json{'@context':json{'@base':"http://i/",
                             '@schema':"http://s/",
                             '@type':'Context'},
             'http://s/F':json{'@id':'http://s/F', '@type':'Class',
                      'http://s/f':'xsd:string'}},
        Operations),
    Operations = [delete_class_base('http://s/F')].

test(context_metadata_and_documentation_change_is_weakening, []) :-
    schema_weakening(
        json{'@context':json{'@base':"http://i/",
                             '@schema':"http://s/",
                             '@type':'Context',
                             '@metadata':json{foo:1},
                             '@documentation':json{'@title':"Old"}}},
        json{'@context':json{'@base':"http://i/",
                             '@schema':"http://s/",
                             '@type':'Context',
                             '@metadata':json{foo:2},
                             '@documentation':json{'@title':"New"}}},
        Operations),
    msort(Operations, [replace_context_documentation(json{'@title':"New"}),
                       replace_context_metadata(json{foo:2})]).

test(context_base_change_is_weakening, []) :-
    schema_weakening(
        json{'@context':json{'@base':"http://i/",
                             '@schema':"http://s/",
                             '@type':'Context'}},
        json{'@context':json{'@base':"http://j/",
                             '@schema':"http://s/",
                             '@type':'Context'}},
        Operations),
    Operations = [replace_context(json{'@base':"http://j/",
                                       '@schema':"http://s/",
                                       '@type':'Context'})].

test(context_schema_change_is_weakening, []) :-
    schema_weakening(
        json{'@context':json{'@base':"http://i/",
                             '@schema':"http://s/",
                             '@type':'Context'}},
        json{'@context':json{'@base':"http://i/",
                             '@schema':"http://t/",
                             '@type':'Context'}},
        Operations),
    Operations = [replace_context(json{'@base':"http://i/",
                                       '@schema':"http://t/",
                                       '@type':'Context'})].

test(context_metadata_added_is_weakening, []) :-
    schema_weakening(
        json{'@context':json{'@base':"http://i/",
                             '@schema':"http://s/",
                             '@type':'Context'}},
        json{'@context':json{'@base':"http://i/",
                             '@schema':"http://s/",
                             '@type':'Context',
                             '@metadata':json{foo:1}}},
        Operations),
    Operations = [replace_context_metadata(json{foo:1})].

test(context_no_change_produces_no_operations, []) :-
    schema_weakening(
        json{'@context':json{'@base':"http://i/",
                             '@schema':"http://s/",
                             '@type':'Context'}},
        json{'@context':json{'@base':"http://i/",
                             '@schema':"http://s/",
                             '@type':'Context'}},
        Operations),
    Operations = [].

before1('
{ "@base": "terminusdb:///data/",
  "@schema": "terminusdb:///schema#",
  "@type": "@context"}


{ "@type" : "Class",
  "@id" : "A",
  "a" : "xsd:string" }

').

test(add_remove_classes,
     [setup((setup_temp_store(State),
             test_document_label_descriptor(Before),
             write_schema(before1,Before)
            )),
      cleanup(teardown_temp_store(State))
     ]) :-

    Ops = [
        delete_class("A"),
        create_class(json{ '@type' : "Class",
                           '@id' : "C",
                           c : "xsd:string" })
    ],
    open_descriptor(Before, Transaction),
    create_class_dictionary(Transaction, Dictionary),
    Dictionary = json{'@context':json{'@base':"terminusdb:///data/",
                                      '@schema':"terminusdb:///schema#",
                                      '@type':'Context'},
                      'terminusdb:///schema#A':json{'@id':'terminusdb:///schema#A',
                                                    '@type':'Class',
                                                    'terminusdb:///schema#a':'xsd:string'}},

    interpret_schema_operations(Ops, Dictionary, After),

    After = json{'@context':json{'@base':"terminusdb:///data/",
                                 '@schema':"terminusdb:///schema#",
                                 '@type':'Context'},
                 'terminusdb:///schema#C':json{'@id':'terminusdb:///schema#C',
                                               '@type':"Class",
                                               'terminusdb:///schema#c':'xsd:string'}}.


before_foreign('
{ "@base": "terminusdb:///data/",
  "@schema": "terminusdb:///schema#",
  "@type": "@context"}

{ "@type" : "Foreign",
  "@id" : "ExtDoc" }

{ "@type" : "Foreign",
  "@id" : "Alone" }

{ "@type" : "Class",
  "@id" : "Host",
  "@key" : { "@type" : "Random" },
  "ext" : { "@type" : "Foreign", "@class" : "Host", "@id" : "ExtDoc" } }

').

test(delete_unreferenced_foreign_class,
     [setup((setup_temp_store(State),
             test_document_label_descriptor(database,Descriptor),
             write_schema(before_foreign,Descriptor)
            )),
      cleanup(teardown_temp_store(State))
     ]) :-

    Ops = [json{ '@type' : "DeleteClass", 'class' : "Alone" }],
    perform_instance_migration(Descriptor, commit_info{ author: "me",
                                                        message: "drop" },
                               Ops,
                               Result,
                               []),
    Result = metadata{instance_operations:0,schema_operations:1},

    open_descriptor(Descriptor, Transaction),
    create_class_dictionary(Transaction, Dictionary),
    \+ get_dict('Alone', Dictionary, _).

test(delete_referenced_foreign_class,
     [setup((setup_temp_store(State),
             test_document_label_descriptor(database,Descriptor),
             write_schema(before_foreign,Descriptor)
            )),
      cleanup(teardown_temp_store(State)),
      error(schema_check_failure([witness{'@type':not_a_class_or_base_type,
                                          class:_,
                                          property:_}]),_)
     ]) :-

    Ops = [json{ '@type' : "DeleteClass", 'class' : "ExtDoc" }],
    perform_instance_migration(Descriptor, commit_info{ author: "me",
                                                        message: "drop" },
                               Ops,
                               _Result,
                               []).

% A sys:Foreign class is a stub for a definition living in another
% database — mutating its local property set is meaningless, so the
% property ops must reject it rather than store phantom fields.
test(create_property_on_foreign_rejected,
     [setup((setup_temp_store(State),
             test_document_label_descriptor(database,Descriptor),
             write_schema(before_foreign,Descriptor)
            )),
      cleanup(teardown_temp_store(State)),
      error(schema_check_failure([witness{'@type':cannot_modify_foreign_class,
                                          class:_}]),_)
     ]) :-

    Ops = [json{ '@type' : "CreateClassProperty",
                 'class' : "Alone",
                 'property' : "x",
                 'type' : json{ '@type' : "Optional",
                                '@class' : "xsd:string" } }],
    perform_instance_migration(Descriptor, commit_info{ author: "me",
                                                        message: "mutate" },
                               Ops,
                               _Result,
                               []).

test(delete_property_on_foreign_rejected,
     [setup((setup_temp_store(State),
             test_document_label_descriptor(database,Descriptor),
             write_schema(before_foreign,Descriptor)
            )),
      cleanup(teardown_temp_store(State)),
      error(schema_check_failure([witness{'@type':cannot_modify_foreign_class,
                                          class:_}]),_)
     ]) :-

    Ops = [json{ '@type' : "DeleteClassProperty",
                 'class' : "Alone",
                 'property' : "x" }],
    perform_instance_migration(Descriptor, commit_info{ author: "me",
                                                        message: "mutate" },
                               Ops,
                               _Result,
                               []).


before_cast_link('
{ "@base": "terminusdb:///data/",
  "@schema": "terminusdb:///schema#",
  "@type": "@context"}

{ "@type" : "Class",
  "@id" : "LKB",
  "@key" : { "@type" : "Lexical", "@fields" : ["n"] },
  "n" : "xsd:string" }

{ "@type" : "Class",
  "@id" : "LKA",
  "@key" : { "@type" : "Random" },
  "ref" : "LKB",
  "oref" : { "@type" : "Optional", "@class" : "LKB" } }

{ "@type" : "Enum",
  "@id" : "CE",
  "@value" : ["x", "y"] }

{ "@type" : "Enum",
  "@id" : "CE2",
  "@value" : ["x", "z"] }

{ "@type" : "Enum",
  "@id" : "CE3",
  "@value" : ["z"] }

{ "@type" : "Class",
  "@id" : "CEU",
  "@key" : { "@type" : "Random" },
  "p" : "CE" }

{ "@type" : "Class",
  "@id" : "CS",
  "@key" : { "@type" : "Random" },
  "s" : "xsd:string" }

').

% A cast to xsd:string of a link-typed property must convert each stored
% reference into its uncompressed IRI string — the only form that
% roundtrips — instead of dropping it.
test(cast_link_to_string_converts_values,
     [setup((setup_temp_store(State),
             test_document_label_descriptor(database,Descriptor),
             write_schema(before_cast_link,Descriptor)
            )),
      cleanup(teardown_temp_store(State))
     ]) :-

    with_test_transaction(
        Descriptor,
        C1,
        (   insert_document(C1, _{ '@id' : 'LKB/b1', n : "b1" }, _),
            insert_document(C1, _{ '@id' : 'LKA/1', ref : 'LKB/b1' }, _),
            insert_document(C1, _{ '@id' : 'LKA/2', ref : 'LKB/b1', oref : 'LKB/b1' }, _)
        )),

    Term_Ops = [
        cast_class_property("LKA", "ref", "xsd:string", error),
        cast_class_property("LKA", "oref", json{ '@type' : "Optional",
                                                 '@class' : "xsd:string" }, error)
    ],
    migration_list_to_ast_list(Ops, Term_Ops),

    perform_instance_migration(Descriptor, commit_info{ author: "me",
                                                        message: "cast" },
                               Ops, _Result, []),

    get_document(Descriptor, 'LKA/1', Doc1),
    get_dict(ref, Doc1, "terminusdb:///data/LKB/b1"),
    get_document(Descriptor, 'LKA/2', Doc2),
    get_dict(oref, Doc2, "terminusdb:///data/LKB/b1").

% An enum member's canonical string form is its lexical value — that
% form roundtrips back into any enum containing the member.
test(cast_enum_to_string_converts_to_lexical,
     [setup((setup_temp_store(State),
             test_document_label_descriptor(database,Descriptor),
             write_schema(before_cast_link,Descriptor)
            )),
      cleanup(teardown_temp_store(State))
     ]) :-

    with_test_transaction(
        Descriptor,
        C1,
        insert_document(C1, _{ '@id' : 'CEU/1', p : "x" }, _)),

    Term_Ops = [
        cast_class_property("CEU", "p", "xsd:string", error)
    ],
    migration_list_to_ast_list(Ops, Term_Ops),

    perform_instance_migration(Descriptor, commit_info{ author: "me",
                                                        message: "cast" },
                               Ops, _Result, []),

    get_document(Descriptor, 'CEU/1', Doc),
    get_dict(p, Doc, "x").

% Casting an enum property to another enum remaps members by lexical
% value: CE/x becomes CE2/x. The cast is legal exactly when every stored
% member exists in the target range.
test(cast_enum_to_enum_remaps_members,
     [setup((setup_temp_store(State),
             test_document_label_descriptor(database,Descriptor),
             write_schema(before_cast_link,Descriptor)
            )),
      cleanup(teardown_temp_store(State))
     ]) :-

    with_test_transaction(
        Descriptor,
        C1,
        insert_document(C1, _{ '@id' : 'CEU/1', p : "x" }, _)),

    Term_Ops = [
        cast_class_property("CEU", "p", "CE2", error)
    ],
    migration_list_to_ast_list(Ops, Term_Ops),

    perform_instance_migration(Descriptor, commit_info{ author: "me",
                                                        message: "cast" },
                               Ops, _Result, []),

    get_document(Descriptor, 'CEU/1', Doc),
    get_dict(p, Doc, x).

% A stored member with no counterpart in the target enum cannot
% roundtrip — the cast rejects rather than inventing a member.
test(cast_enum_to_enum_rejects_stray_member,
     [setup((setup_temp_store(State),
             test_document_label_descriptor(database,Descriptor),
             write_schema(before_cast_link,Descriptor)
            )),
      cleanup(teardown_temp_store(State)),
      error(bad_cast_in_schema_migration("CEU","p",_,"CE3"),_)
     ]) :-

    with_test_transaction(
        Descriptor,
        C1,
        insert_document(C1, _{ '@id' : 'CEU/1', p : "x" }, _)),

    Term_Ops = [
        cast_class_property("CEU", "p", "CE3", error)
    ],
    migration_list_to_ast_list(Ops, Term_Ops),

    perform_instance_migration(Descriptor, commit_info{ author: "me",
                                                        message: "cast" },
                               Ops, _Result, []).

% The lexical form is canonical, so a string literal casts into an enum
% range when it names a member — the symmetric direction of
% enum→string.
test(cast_string_to_enum_coerces_member,
     [setup((setup_temp_store(State),
             test_document_label_descriptor(database,Descriptor),
             write_schema(before_cast_link,Descriptor)
            )),
      cleanup(teardown_temp_store(State))
     ]) :-

    with_test_transaction(
        Descriptor,
        C1,
        insert_document(C1, _{ '@id' : 'CS/1', s : "x" }, _)),

    Term_Ops = [
        cast_class_property("CS", "s", "CE2", error)
    ],
    migration_list_to_ast_list(Ops, Term_Ops),

    perform_instance_migration(Descriptor, commit_info{ author: "me",
                                                        message: "cast" },
                               Ops, _Result, []),

    get_document(Descriptor, 'CS/1', Doc),
    get_dict(s, Doc, x).

% A link cannot roundtrip into a non-string primitive — the IRI is not a
% number — so the cast must fail with a bad_cast witness, not drop data.
test(cast_link_to_integer_rejected,
     [setup((setup_temp_store(State),
             test_document_label_descriptor(database,Descriptor),
             write_schema(before_cast_link,Descriptor)
            )),
      cleanup(teardown_temp_store(State)),
      error(bad_cast_in_schema_migration("LKA","ref",_,"xsd:integer"),_)
     ]) :-

    with_test_transaction(
        Descriptor,
        C1,
        (   insert_document(C1, _{ '@id' : 'LKB/b1', n : "b1" }, _),
            insert_document(C1, _{ '@id' : 'LKA/1', ref : 'LKB/b1' }, _)
        )),

    Term_Ops = [
        cast_class_property("LKA", "ref", "xsd:integer", error)
    ],
    migration_list_to_ast_list(Ops, Term_Ops),

    perform_instance_migration(Descriptor, commit_info{ author: "me",
                                                        message: "cast" },
                               Ops, _Result, []).


before2('
{ "@base": "terminusdb:///data/",
  "@schema": "terminusdb:///schema#",
  "@type": "@context"}

{ "@type" : "Class",
  "@id" : "A",
  "a" : "xsd:string" }

{ "@type" : "Class",
  "@id" : "Super",
  "sub" : "Sub" }

{ "@type" : "Class",
  "@id" : "Sub",
  "@subdocument" : [],
  "@key" : { "@type" : "Lexical", "@fields" : ["value"] },
  "value" : "xsd:string" }

{ "@type" : "Class",
  "@id" : "C",
  "c" : "xsd:string" }

{ "@type" : "Class",
  "@id" : "D",
  "d" : { "@type" : "List",
          "@class" : "xsd:string" }}

{ "@type" : "Class",
  "@id" : "E",
  "e" : { "@type" : "List",
          "@class" : "Sub" }}

{ "@type" : "Class",
  "@id" : "F",
  "f" : { "@type" : "Optional", "@class" : "xsd:float" }}

').

test(move_and_weaken,
     [setup((setup_temp_store(State),
             test_document_label_descriptor(Before),
             write_schema(before2,Before)
            )),
      cleanup(teardown_temp_store(State))
     ]) :-

    Term_Ops = [
        move_class("A", "B"),
        upcast_class_property("B", "a", _{ '@type' : "Optional", '@class' : "xsd:string"})
    ],

    open_descriptor(Before, Transaction),
    create_class_dictionary(Transaction, Dictionary),

    json{'terminusdb:///schema#A':json{'@id':'terminusdb:///schema#A',
                                       '@type':'Class',
                                       'terminusdb:///schema#a':'xsd:string'}} :< Dictionary,

    interpret_schema_operations(Term_Ops, Dictionary, After),

    json{ 'terminusdb:///schema#B': json{ '@id':'terminusdb:///schema#B',
					 '@type':'Class',
					 'terminusdb:///schema#a':_{ '@class':'xsd:string',
						  '@type':"Optional"
						}
				   }
		} :< After.

test(move_and_weaken_with_instance_data,
     [setup((setup_temp_store(State),
             test_document_label_descriptor(database,Descriptor),
             write_schema(before2,Descriptor)
            )),
      cleanup(teardown_temp_store(State))
     ]) :-

    with_test_transaction(
        Descriptor,
        C1,
        (   insert_document(C1,
                            _{ '@id' : 'A/1', a : "foo" },
                            _),
            insert_document(C1,
                            _{ '@id' : 'A/2', a : "bar" },
                            _)
        )
    ),

    Term_Ops = [
        move_class("A", "B"),
        upcast_class_property("B", "a", _{ '@type' : "Optional", '@class' : "xsd:string"})
    ],
    migration_list_to_ast_list(Ops,Term_Ops),
    perform_instance_migration(Descriptor, commit_info{ author: "me",
                                                        message: "Fancy" },
                               Ops,
                               Result,
                               []),
    Result = metadata{instance_operations:4,schema_operations:2},
    findall(
        DocA,
        get_document_by_type(Descriptor, "A", DocA),
        A_Docs),
    A_Docs = [],
    findall(
        DocB,
        get_document_by_type(Descriptor, "B", DocB),
        B_Docs),

    B_Docs = [ json{'@id':'B/1','@type':'B',a:"foo"},
	           json{'@id':'B/2','@type':'B',a:"bar"}
	         ].

test(move_and_weaken_with_deformed_upcast,
     [setup((setup_temp_store(State),
             test_document_label_descriptor(database,Descriptor),
             write_schema(before2,Descriptor)
            )),
      cleanup(teardown_temp_store(State))
     ]) :-

    with_test_transaction(
        Descriptor,
        C1,
        (   insert_document(C1,
                            _{ '@id' : 'A/1', a : "foo" },
                            _),
            insert_document(C1,
                            _{ '@id' : 'A/2', a : "bar" },
                            _)
        )
    ),

    Term_Ops = [
        move_class("A", "B"),
        upcast_class_property("B", "a", json{ '@id' : "B",
                                              '@type' : 'Class',
                                              a:json{ '@type' : "Optional",
                                                      '@class' : "xsd:string"}})
    ],
    migration_list_to_ast_list(Ops,Term_Ops),
    perform_instance_migration(Descriptor, commit_info{ author: "me",
                                                        message: "Fancy" },
                               Ops,
                               Result,
                               []),
    Result = metadata{instance_operations:4,schema_operations:2},
    findall(
        DocA,
        get_document_by_type(Descriptor, "A", DocA),
        A_Docs),
    A_Docs = [],
    findall(
        DocB,
        get_document_by_type(Descriptor, "B", DocB),
        B_Docs),

    B_Docs = [ json{'@id':'B/1','@type':'B',a:"foo"},
	           json{'@id':'B/2','@type':'B',a:"bar"}
	         ].

test(delete_class_property,
     [setup((setup_temp_store(State),
             test_document_label_descriptor(database,Descriptor),
             write_schema(before2,Descriptor)
            )),
      cleanup(teardown_temp_store(State))
     ]) :-

    with_test_transaction(
        Descriptor,
        C1,
        (   insert_document(C1,
                            _{ '@id' : 'A/1', a : "foo" },
                            _),
            insert_document(C1,
                            _{ '@id' : 'A/2', a : "bar" },
                            _)
        )
    ),

    Term_Ops = [
        delete_class_property("A", "a")
    ],
    migration_list_to_ast_list(Ops,Term_Ops),
    perform_instance_migration(Descriptor, commit_info{ author: "me",
                                                        message: "Fancy" },
                               Ops,
                               Result,
                               []),

    Result = metadata{instance_operations:2,schema_operations:1},
    findall(
        DocA,
        get_document_by_type(Descriptor, "A", DocA),
        A_Docs),

    A_Docs = [ json{ '@id':'A/1',
					 '@type':'A'
				   },
			   json{ '@id':'A/2',
					 '@type':'A'
				   }
			 ].

test(rewrite_subdocument_ids, []) :-
    rewrite_document_ids(
        json{'@id':'Super/1', '@type':'Super',
             sub:json{'@id':'Super/1/sub/Sub/asdf',
                      '@type':'Sub', value:"asdf"}},
        "Super",
        "Duper",
        Result),
    Result =
    json{'@id':'Duper/1', '@type':'Duper',
         sub:json{'@id':'Duper/1/sub/Sub/asdf',
                  '@type':'Sub', value:"asdf"}}.

test(subdocument_move_class,
     [setup((setup_temp_store(State),
             test_document_label_descriptor(database,Descriptor),
             write_schema(before2,Descriptor)
            )),
      cleanup(teardown_temp_store(State))
     ]) :-

    with_test_transaction(
        Descriptor,
        C1,
        (   insert_document(C1,
                            _{ '@id' : 'Super/1', sub : _{ '@id' : "Super/1/sub/Sub/asdf",
                                                           value : "asdf" }},
                            _),
            insert_document(C1,
                            _{ '@id' : 'Super/2', sub : _{ '@id' : "Super/2/sub/Sub/fdsa",
                                                           value: "fdsa" }},
                            _)
        )
    ),

    Term_Ops = [
        move_class("Super", "Duper")
    ],
    migration_list_to_ast_list(Ops,Term_Ops),
    perform_instance_migration(Descriptor, commit_info{ author: "me",
                                                        message: "Fancy" },
                               Ops,
                               Result,
                               []),

    Result = metadata{instance_operations:2,schema_operations:1},
    findall(
        DocDuper,
        get_document_by_type(Descriptor, "Duper", DocDuper),
        Duper_Docs),
    Duper_Docs = [
        json{ '@id':'Duper/1',
			  '@type':'Duper',
			  sub:json{ '@id':'Duper/1/sub/Sub/asdf',
						'@type':'Sub',
						value:"asdf"
					  }
			},
		json{ '@id':'Duper/2',
			  '@type':'Duper',
			  sub:json{ '@id':'Duper/2/sub/Sub/fdsa',
						'@type':'Sub',
						value:"fdsa"
					  }
			}
	].

test(move_to_existing_fails,
     [setup((setup_temp_store(State),
             test_document_label_descriptor(database,Descriptor),
             write_schema(before2,Descriptor)
            )),
      cleanup(teardown_temp_store(State)),
      error(class_already_exists("C"),_)
     ]) :-

    with_test_transaction(
        Descriptor,
        C1,
        (   insert_document(C1,
                            _{ '@id' : 'A/1', a : "foo" },
                            _),
            insert_document(C1,
                            _{ '@id' : 'A/2', a : "bar" },
                            _)
        )
    ),

    Term_Ops = [
        move_class("A", "C")
    ],
    migration_list_to_ast_list(Ops,Term_Ops),
    perform_instance_migration(Descriptor, commit_info{ author: "me",
                                                        message: "Fancy" },
                               Ops,
                               Result,
                               []),

    Result = metadata{instance_operations:2,schema_operations:1},
    findall(
        DocDuper,
        get_document_by_type(Descriptor, "Duper", DocDuper),
        Duper_Docs),
    Duper_Docs = [
        json{ '@id':'Duper/1',
			  '@type':'Duper',
			  sub:json{ '@id':'Duper/1/sub/Sub/asdf',
						'@type':'Sub',
						value:"asdf"
					  }
			},
		json{ '@id':'Duper/2',
			  '@type':'Duper',
			  sub:json{ '@id':'Duper/2/sub/Sub/fdsa',
						'@type':'Sub',
						value:"fdsa"
					  }
			}
	].


before_refs('
{ "@base": "terminusdb:///data/",
  "@schema": "terminusdb:///schema#",
  "@type": "@context"}

{ "@type" : "Class",
  "@id" : "Ref",
  "name" : "xsd:string" }

{ "@type" : "Class",
  "@id" : "Other",
  "name" : "xsd:string" }

{ "@type" : "Class",
  "@id" : "Linky",
  "link" : "Ref",
  "other" : "Other",
  "st" : "xsd:string" }

{ "@type" : "Class",
  "@id" : "OptLinky",
  "link" : { "@type" : "Optional", "@class" : "Ref" } }

{ "@type" : "Class",
  "@id" : "Kid",
  "@inherits" : ["Ref", "Other"],
  "k" : "xsd:string" }

{ "@type" : "Class",
  "@id" : "Chooser",
  "@oneOf" : [ { "pick" : "Ref" } ] }

{ "@type" : "Class",
  "@id" : "Chooser2",
  "@oneOf" : [ { "pick" : "Ref" }, { "alt" : "xsd:string" } ] }

{ "@type" : "TaggedUnion",
  "@id" : "TU",
  "a" : "sys:Unit",
  "b" : "Ref" }

').


before_mandatory_list('
{ "@base": "terminusdb:///data/",
  "@schema": "terminusdb:///schema#",
  "@type": "@context"}

{ "@type" : "Class",
  "@id" : "Tgt",
  "tags" : { "@type" : "List", "@class" : "xsd:string", "@mandatory" : [] } }

').

before_ccp('
{ "@base": "terminusdb:///data/",
  "@schema": "terminusdb:///schema#",
  "@type": "@context"}

{ "@type" : "Class",
  "@id" : "Tgt" }

{ "@type" : "Foreign",
  "@id" : "ExtDoc" }

').

before_unbounded('
{ "@base": "terminusdb:///data/",
  "@schema": "terminusdb:///schema#",
  "@type": "@context"}

{ "@type" : "Class",
  "@id" : "Min",
  "a" : { "@type" : "Cardinality",
          "@class" : "xsd:integer",
          "@min_cardinality" : 1 } }

{ "@type" : "Class",
  "@id" : "Tgt" }

').

test(move_class_rewrites_property_range,
     [setup((setup_temp_store(State),
             test_document_label_descriptor(database,Descriptor),
             write_schema(before_refs,Descriptor)
            )),
      cleanup(teardown_temp_store(State))
     ]) :-

    open_descriptor(Descriptor, Transaction),
    create_class_dictionary(Transaction, Dictionary),

    interpret_schema_operations([move_class("Ref", "Renamed")], Dictionary, After),

    % The range of a plain property follows the rename...
    get_dict('terminusdb:///schema#Linky', After, Linky),
    get_dict('terminusdb:///schema#link', Linky, 'terminusdb:///schema#Renamed'),
    % ...while non-matching references and base types are untouched.
    get_dict('terminusdb:///schema#other', Linky, 'terminusdb:///schema#Other'),
    get_dict('terminusdb:///schema#st', Linky, 'xsd:string').

test(move_class_rewrites_complex_property_class,
     [setup((setup_temp_store(State),
             test_document_label_descriptor(database,Descriptor),
             write_schema(before_refs,Descriptor)
            )),
      cleanup(teardown_temp_store(State))
     ]) :-

    open_descriptor(Descriptor, Transaction),
    create_class_dictionary(Transaction, Dictionary),

    interpret_schema_operations([move_class("Ref", "Renamed")], Dictionary, After),

    get_dict('terminusdb:///schema#OptLinky', After, OptLinky),
    get_dict('terminusdb:///schema#link', OptLinky, Link_Spec),
    get_dict('@type', Link_Spec, 'Optional'),
    get_dict('@class', Link_Spec, 'terminusdb:///schema#Renamed').

test(move_class_rewrites_inherits,
     [setup((setup_temp_store(State),
             test_document_label_descriptor(database,Descriptor),
             write_schema(before_refs,Descriptor)
            )),
      cleanup(teardown_temp_store(State))
     ]) :-

    open_descriptor(Descriptor, Transaction),
    create_class_dictionary(Transaction, Dictionary),

    interpret_schema_operations([move_class("Ref", "Renamed")], Dictionary, After),

    get_dict('terminusdb:///schema#Kid', After, Kid),
    % @inherits materializes sorted; only the moved class is rewritten.
    get_dict('@inherits', Kid, ['terminusdb:///schema#Other', 'terminusdb:///schema#Renamed']).

test(move_class_rewrites_oneof_member,
     [setup((setup_temp_store(State),
             test_document_label_descriptor(database,Descriptor),
             write_schema(before_refs,Descriptor)
            )),
      cleanup(teardown_temp_store(State))
     ]) :-

    open_descriptor(Descriptor, Transaction),
    create_class_dictionary(Transaction, Dictionary),

    interpret_schema_operations([move_class("Ref", "Renamed")], Dictionary, After),

    % @oneOf materializes as a dict of members, or a list of dicts when
    % there is more than one group — cover both shapes.
    get_dict('terminusdb:///schema#Chooser', After, Chooser),
    get_dict('@oneOf', Chooser, Choices),
    get_dict('terminusdb:///schema#pick', Choices, 'terminusdb:///schema#Renamed'),

    get_dict('terminusdb:///schema#Chooser2', After, Chooser2),
    get_dict('@oneOf', Chooser2, Choice_Maps),
    is_list(Choice_Maps),
    once((
        member(Pick_Map, Choice_Maps),
        get_dict('terminusdb:///schema#pick', Pick_Map, 'terminusdb:///schema#Renamed'),
        member(Alt_Map, Choice_Maps),
        get_dict('terminusdb:///schema#alt', Alt_Map, 'xsd:string')
    )).

test(move_class_rewrites_tagged_union_member,
     [setup((setup_temp_store(State),
             test_document_label_descriptor(database,Descriptor),
             write_schema(before_refs,Descriptor)
            )),
      cleanup(teardown_temp_store(State))
     ]) :-

    open_descriptor(Descriptor, Transaction),
    create_class_dictionary(Transaction, Dictionary),

    interpret_schema_operations([move_class("Ref", "Renamed")], Dictionary, After),

    % The member referencing the moved class is rewritten, not dropped.
    get_dict('terminusdb:///schema#TU', After, TU),
    get_dict('terminusdb:///schema#b', TU, 'terminusdb:///schema#Renamed'),
    get_dict('terminusdb:///schema#a', TU, 'sys:Unit').

test(move_class_referenced_class_with_instances,
     [setup((setup_temp_store(State),
             test_document_label_descriptor(database,Descriptor),
             write_schema(before_refs,Descriptor)
            )),
      cleanup(teardown_temp_store(State))
     ]) :-

    with_test_transaction(
        Descriptor,
        C1,
        (   insert_document(C1,
                            _{ '@id' : 'Ref/1', '@type' : 'Ref',
                               name : "foo" },
                            _),
            insert_document(C1,
                            _{ '@id' : 'Other/1', '@type' : 'Other',
                               name : "other" },
                            _),
            insert_document(C1,
                            _{ '@id' : 'Linky/1', '@type' : 'Linky',
                               link : "Ref/1",
                               other : "Other/1", st : "x" },
                            _)
        )
    ),

    Term_Ops = [
        move_class("Ref", "Renamed")
    ],
    migration_list_to_ast_list(Ops,Term_Ops),
    perform_instance_migration(Descriptor, commit_info{ author: "me",
                                                        message: "Fancy" },
                               Ops,
                               Result,
                               []),

    Result = metadata{instance_operations:1,schema_operations:1},

    % The instance was re-keyed and the incoming link followed the rename.
    get_document(Descriptor, "Renamed/1", _Renamed_Doc),
    get_document(Descriptor, "Linky/1", Linky_Doc),
    get_dict(link, Linky_Doc, Link_Target),
    atom_string(Link_Atom, Link_Target),
    atom_concat('Renamed/', _, Link_Atom),

    % The TaggedUnion member was rewritten, not dropped.
    open_descriptor(Descriptor, After_Transaction),
    create_class_dictionary(After_Transaction, After_Dictionary),
    get_dict('terminusdb:///schema#TU', After_Dictionary, TU_Doc),
    get_dict('terminusdb:///schema#b', TU_Doc, 'terminusdb:///schema#Renamed').

% The dictionary expands @oneOf member names for identity, but the
% Choice node IRI mints verbatim from the member keys. Write-back must
% contract them again or a schema reinsert re-mints percent-encoded
% Choice IRIs — silent schema drift on every migration.
test(oneof_choice_ids_survive_schema_reinsert,
     [setup((setup_temp_store(State),
             test_document_label_descriptor(database,Descriptor),
             write_schema(before_refs,Descriptor)
            )),
      cleanup(teardown_temp_store(State))
     ]) :-

    global_prefix_expand(sys:oneOf, OneOf_Ex),
    open_descriptor(Descriptor, T0),
    database_schema(T0, S0),
    findall(O, xrdf(S0, _S, OneOf_Ex, O), Before_Ids),
    sort(Before_Ids, Before_Sorted),

    perform_instance_migration(Descriptor, commit_info{ author: "me",
                                                        message: "meta" },
                               [json{ '@type' : "ReplaceClassMetadata",
                                      class: "Ref",
                                      metadata: json{ tag: "x" }}],
                               _Result,
                               []),

    open_descriptor(Descriptor, T3),
    database_schema(T3, S3),
    findall(O, xrdf(S3, _S2, OneOf_Ex, O), After_Ids),
    sort(After_Ids, After_Sorted),

    After_Sorted = Before_Sorted.


before_bad_tu('
{ "@base": "terminusdb:///data/",
  "@schema": "terminusdb:///schema#",
  "@type": "@context"}

{ "@type" : "TaggedUnion",
  "@id" : "BadTU",
  "a" : "sys:Unit",
  "b" : "Missing" }

').

test(tagged_union_member_references_non_existent_class,
     [setup((setup_temp_store(State),
             test_document_label_descriptor(database,Descriptor)
            )),
      cleanup(teardown_temp_store(State)),
      error(schema_check_failure(_), _)
     ]) :-
    write_schema(before_bad_tu, Descriptor).


test(delete_list_property,
     [setup((setup_temp_store(State),
             test_document_label_descriptor(database,Descriptor),
             write_schema(before2,Descriptor)
            )),
      cleanup(teardown_temp_store(State))
     ]) :-

    with_test_transaction(
        Descriptor,
        C1,
        (   insert_document(C1,
                            _{ '@id' : 'D/1', d : ["foo","bar"] },
                            _),
            insert_document(C1,
                            _{ '@id' : 'D/2', d : ["baz","qux"] },
                            _)
        )
    ),

    Term_Ops = [
        delete_class_property("D", "d")
    ],
    migration_list_to_ast_list(Ops,Term_Ops),
    perform_instance_migration(Descriptor, commit_info{ author: "me",
                                                        message: "Fancy" },
                               Ops,
                               Result,
                               []),

    Result = metadata{instance_operations:2,schema_operations:1},
    findall(
        DocD,
        get_document_by_type(Descriptor, "D", DocD),
        D_Docs),

    D_Docs = [ json{ '@id':'D/1',
					 '@type':'D'
				   },
			   json{ '@id':'D/2',
					 '@type':'D'
				   }
			 ].

test(delete_list_of_subdocument_property,
     [setup((setup_temp_store(State),
             test_document_label_descriptor(database,Descriptor),
             write_schema(before2,Descriptor)
            )),
      cleanup(teardown_temp_store(State))
     ]) :-

    with_test_transaction(
        Descriptor,
        C1,
        (   insert_document(C1,
                            _{ '@id' : 'E/1',
                               e :
                               [
                                   json{ '@type':'Sub',
						                 value:"asdf"
					                   },
                                   json{ '@type':'Sub',
						                 value:"fdsa"
					                   }
                               ] },
                            _),
            insert_document(C1,
                            _{ '@id' : 'E/2',
                               e :
                               [
                                   json{ '@type':'Sub',
						                 value:"boo"
					                   },
                                   json{ '@type':'Sub',
						                 value:"oob"
					                   }
                               ] },
                            _)
        )
    ),

    Term_Ops = [
        delete_class_property("E", "e")
    ],
    migration_list_to_ast_list(Ops,Term_Ops),

    perform_instance_migration(Descriptor, commit_info{ author: "me",
                                                        message: "Fancy" },
                               Ops,
                               Result,
                               []),

    Result = metadata{instance_operations:2,schema_operations:1},
    findall(
        DocE,
        get_document_by_type(Descriptor, "E", DocE),
        E_Docs),

    E_Docs = [ json{ '@id':'E/1',
					 '@type':'E'
				   },
			   json{ '@id':'E/2',
					 '@type':'E'
				   }
			 ].


test(delete_and_create_class_property,
     [setup((setup_temp_store(State),
             test_document_label_descriptor(database,Descriptor),
             write_schema(before2,Descriptor)
            )),
      cleanup(teardown_temp_store(State))
     ]) :-

    with_test_transaction(
        Descriptor,
        C1,
        (   insert_document(C1,
                            _{ '@id' : 'A/1', a : "foo" },
                            _),
            insert_document(C1,
                            _{ '@id' : 'A/2', a : "bar" },
                            _)
        )
    ),

    Term_Ops = [
        delete_class_property("A", "a"),
        create_class_property("A", "a",
                              _{'@type' : "Optional",
                                '@class': "xsd:integer"})
    ],
    migration_list_to_ast_list(Ops,Term_Ops),

    perform_instance_migration(Descriptor, commit_info{ author: "me",
                                                        message: "Fancy" },
                               Ops,
                               Result,
                               []),
    Result = metadata{instance_operations:2,schema_operations:2},
    findall(
        DocA,
        get_document_by_type(Descriptor, "A", DocA),
        A_Docs),

    A_Docs = [ json{ '@id':'A/1',
					 '@type':'A'
				   },
			   json{ '@id':'A/2',
					 '@type':'A'
				   }
			 ].

test(float_to_string,
     [setup((setup_temp_store(State),
             test_document_label_descriptor(database,Descriptor),
             write_schema(before2,Descriptor)
            )),
      cleanup(teardown_temp_store(State))
     ]) :-

    with_test_transaction(
        Descriptor,
        C1,
        (   insert_document(C1,
                            _{ '@id' : 'F/1', f : 33.4 },
                            _),
            insert_document(C1,
                            _{ '@id' : 'F/2', f : 44.3 },
                            _)
        )
    ),

    Term_Ops = [
        cast_class_property("F", "f",_{ '@type' : "Optional",
                                        '@class' : "xsd:string"},error)
    ],
    migration_list_to_ast_list(Ops,Term_Ops),

    perform_instance_migration(Descriptor, commit_info{ author: "me",
                                                        message: "Fancy" },
                               Ops,
                               Result,
                               []),

    Result = metadata{instance_operations:2,schema_operations:1},
    findall(
        DocF,
        get_document_by_type(Descriptor, "F", DocF),
        F_Docs),

    F_Docs = [ json{'@id':'F/1','@type':'F',f:"33.400001525878906"},
			   json{'@id':'F/2','@type':'F',f:"44.29999923706055"}
			 ].

test(cast_to_required_fails,
     [setup((setup_temp_store(State),
             test_document_label_descriptor(database,Descriptor),
             write_schema(before2,Descriptor)
            )),
      cleanup(teardown_temp_store(State)),
      error(not_an_irrefutable_weakening_operation(
                upcast_class_property,"F","f","xsd:string"
            ),_)
     ]) :-


    with_test_transaction(
        Descriptor,
        C1,
        (   insert_document(C1,
                            _{ '@id' : 'F/1', f : 33.4 },
                            _),
            insert_document(C1,
                            _{ '@id' : 'F/2', f : 44.3 },
                            _)
        )
    ),

    Term_Ops = [
        upcast_class_property("F", "f","xsd:string")
    ],
    migration_list_to_ast_list(Ops,Term_Ops),

    perform_instance_migration(Descriptor, commit_info{ author: "me",
                                                        message: "Fancy" },
                               Ops,
                               _Result,
                               []).

test(cast_to_required_or_error,
     [setup((setup_temp_store(State),
             test_document_label_descriptor(database,Descriptor),
             write_schema(before2,Descriptor)
            )),
      cleanup(teardown_temp_store(State))
     ]) :-


    with_test_transaction(
        Descriptor,
        C1,
        (   insert_document(C1,
                            _{ '@id' : 'F/1', f : 33.4 },
                            _),
            insert_document(C1,
                            _{ '@id' : 'F/2', f : 44.3 },
                            _)
        )
    ),

    Term_Ops = [
        cast_class_property("F", "f", "xsd:string", error)
    ],
    migration_list_to_ast_list(Ops,Term_Ops),

    perform_instance_migration(Descriptor, commit_info{ author: "me",
                                                        message: "Fancy" },
                               Ops,
                               Result,
                               []),
    Result = metadata{ instance_operations:2,
					   schema_operations:1
					 },
    findall(
        DocF,
        get_document_by_type(Descriptor, "F", DocF),
        F_Docs),

    F_Docs = [ json{'@id':'F/1','@type':'F',f:"33.400001525878906"},
			   json{'@id':'F/2','@type':'F',f:"44.29999923706055"}
			 ].

test(cast_bad_value_with_default,
     [setup((setup_temp_store(State),
             test_document_label_descriptor(database,Descriptor),
             write_schema(before2,Descriptor)
            )),
      cleanup(teardown_temp_store(State))
     ]) :-

    with_test_transaction(
        Descriptor,
        C1,
        insert_document(C1, _{ '@id' : 'C/1', c : "abc" }, _)),

    Term_Ops = [
        cast_class_property("C", "c", "xsd:integer", value(0))
    ],
    migration_list_to_ast_list(Ops,Term_Ops),

    % typecast/4 throws casting_error rather than failing; the default
    % fallback must still apply and store an expanded datatype IRI.
    perform_instance_migration(Descriptor, commit_info{ author: "me",
                                                        message: "Fancy" },
                               Ops, _Result, []),

    get_document(Descriptor, 'C/1', Doc),
    Doc = json{'@id':'C/1','@type':'C',c:0}.

test(cast_bad_value_error_mode,
     [setup((setup_temp_store(State),
             test_document_label_descriptor(database,Descriptor),
             write_schema(before2,Descriptor)
            )),
      cleanup(teardown_temp_store(State)),
      error(bad_cast_in_schema_migration("C","c",_Old_Type,"xsd:integer"),_)
     ]) :-

    with_test_transaction(
        Descriptor,
        C1,
        insert_document(C1, _{ '@id' : 'C/1', c : "abc" }, _)),

    Term_Ops = [
        cast_class_property("C", "c", "xsd:integer", error)
    ],
    migration_list_to_ast_list(Ops,Term_Ops),

    perform_instance_migration(Descriptor, commit_info{ author: "me",
                                                        message: "Fancy" },
                               Ops, _Result, []).

test(create_class_property_list_leaves_existing_documents_unset,
     [setup((setup_temp_store(State),
             test_document_label_descriptor(database,Descriptor),
             write_schema(before_ccp,Descriptor)
            )),
      cleanup(teardown_temp_store(State))
     ]) :-

    with_test_transaction(
        Descriptor,
        C1,
        insert_document(C1, _{ '@type' : "Tgt", '@id' : 'Tgt/1' }, _)),

    Ops = [_{'@type' : "CreateClassProperty",
             class : "Tgt",
             property : "tags",
             type : _{'@type' : "List", '@class' : "xsd:string"}}],

    perform_instance_migration(Descriptor, commit_info{ author: "me",
                                                        message: "Fancy" },
                               Ops, _Result, []),

    get_document(Descriptor, 'Tgt/1', Doc),
    \+ get_dict(tags, Doc, _).

test(upcast_list_leaves_instances_unchanged,
     [setup((setup_temp_store(State),
             test_document_label_descriptor(database,Descriptor),
             write_schema(before_mandatory_list,Descriptor)
            )),
      cleanup(teardown_temp_store(State))
     ]) :-

    with_test_transaction(
        Descriptor,
        C1,
        insert_document(C1, _{ '@type' : "Tgt", '@id' : 'Tgt/1', tags : ["a","b"] }, _)),

    Term_Ops = [
        upcast_class_property("Tgt", "tags", _{ '@type' : "List", '@class' : "xsd:string"})
    ],
    migration_list_to_ast_list(Ops,Term_Ops),
    perform_instance_migration(Descriptor, commit_info{ author: "me",
                                                        message: "Fancy" },
                               Ops, _Result, []),

    get_document(Descriptor, 'Tgt/1', Doc),
    get_dict(tags, Doc, ["a","b"]).


test(create_class_property_mandatory_spec,
     [setup((setup_temp_store(State),
             test_document_label_descriptor(database,Descriptor),
             write_schema(before_ccp,Descriptor)
            )),
      cleanup(teardown_temp_store(State))
     ]) :-

    with_test_transaction(
        Descriptor,
        C1,
        insert_document(C1, _{ '@type' : "Tgt", '@id' : 'Tgt/1' }, _)),

    % {"@type":"Mandatory","@class":C} is an irrefutable alias for bare C;
    % the schema document must store the canonical bare form.
    Ops = [_{'@type' : "CreateClassProperty",
             class : "Tgt",
             property : "req",
             type : _{'@type' : "Mandatory", '@class' : "xsd:string"},
             default : "dflt"}],

    perform_instance_migration(Descriptor, commit_info{ author: "me",
                                                        message: "Fancy" },
                               Ops, _Result, []),

    open_descriptor(Descriptor, Transaction),
    create_class_dictionary(Transaction, Dictionary),
    get_dict('terminusdb:///schema#Tgt', Dictionary, Tgt),
    get_dict('terminusdb:///schema#req', Tgt, 'xsd:string'),

    get_document(Descriptor, 'Tgt/1', Doc),
    get_dict(req, Doc, "dflt").

test(create_class_property_array_default_empty,
     [setup((setup_temp_store(State),
             test_document_label_descriptor(database,Descriptor),
             write_schema(before_ccp,Descriptor)
            )),
      cleanup(teardown_temp_store(State))
     ]) :-

    with_test_transaction(
        Descriptor,
        C1,
        insert_document(C1, _{ '@type' : "Tgt", '@id' : 'Tgt/1' }, _)),

    % An empty array stores no triples, mirroring document insertion of
    % an empty array value; the property reads back as absent.
    Ops = [_{'@type' : "CreateClassProperty",
             class : "Tgt",
             property : "arr",
             type : _{'@type' : "Array", '@class' : "xsd:string", '@dimensions' : 1},
             default : []}],

    perform_instance_migration(Descriptor, commit_info{ author: "me",
                                                        message: "Fancy" },
                               Ops, _Result, []),

    get_document(Descriptor, 'Tgt/1', Doc),
    \+ get_dict(arr, Doc, _).

test(create_class_property_array_default_values,
     [setup((setup_temp_store(State),
             test_document_label_descriptor(database,Descriptor),
             write_schema(before_ccp,Descriptor)
            )),
      cleanup(teardown_temp_store(State))
     ]) :-

    with_test_transaction(
        Descriptor,
        C1,
        insert_document(C1, _{ '@type' : "Tgt", '@id' : 'Tgt/1' }, _)),

    Ops = [_{'@type' : "CreateClassProperty",
             class : "Tgt",
             property : "arr",
             type : _{'@type' : "Array", '@class' : "xsd:string", '@dimensions' : 1},
             default : ["a", "b"]}],

    perform_instance_migration(Descriptor, commit_info{ author: "me",
                                                        message: "Fancy" },
                               Ops, _Result, []),

    get_document(Descriptor, 'Tgt/1', Doc),
    get_dict(arr, Doc, ["a", "b"]).

test(create_class_property_foreign_default,
     [setup((setup_temp_store(State),
             test_document_label_descriptor(database,Descriptor),
             write_schema(before_ccp,Descriptor)
            )),
      cleanup(teardown_temp_store(State))
     ]) :-

    with_test_transaction(
        Descriptor,
        C1,
        insert_document(C1, _{ '@type' : "Tgt", '@id' : 'Tgt/1' }, _)),

    Ops = [_{'@type' : "CreateClassProperty",
             class : "Tgt",
             property : "f",
             type : _{'@type' : "Foreign", '@class' : "ExtDoc", '@id' : "ExtDoc"},
             default : "x"}],

    perform_instance_migration(Descriptor, commit_info{ author: "me",
                                                        message: "Fancy" },
                               Ops, _Result, []),

    get_document(Descriptor, 'Tgt/1', Doc),
    get_dict(f, Doc, _).

test(foreign_property_spec_round_trips_in_schema,
     [setup((setup_temp_store(State),
             test_document_label_descriptor(database,Descriptor),
             write_schema(before_ccp,Descriptor)
            )),
      cleanup(teardown_temp_store(State))
     ]) :-

    Ops = [_{'@type' : "CreateClassProperty",
             class : "Tgt",
             property : "f",
             type : _{'@type' : "Foreign", '@class' : "ExtDoc", '@id' : "ExtDoc"},
             default : "x"}],

    perform_instance_migration(Descriptor, commit_info{ author: "me",
                                                        message: "Fancy" },
                               Ops, _Result, []),

    % The schema document must read back with the foreign class id so it
    % re-elaborates to the same node when a later migration rewrites it.
    get_schema_document(Descriptor, 'Tgt', Tgt_Doc),
    get_dict(f, Tgt_Doc, F_Spec),
    get_dict('@id', F_Spec, 'ExtDoc'),

    % A subsequent migration on an unrelated class rewrites the class
    % dictionary; the foreign spec must survive re-elaboration.
    Ops2 = [_{'@type' : "DeleteClassProperty",
              class : "Tgt",
              property : "f"}],

    perform_instance_migration(Descriptor, commit_info{ author: "me",
                                                        message: "Fancy" },
                               Ops2, _Result2, []).

test(unbounded_cardinality_spec_round_trips_in_schema,
     [setup((setup_temp_store(State),
             test_document_label_descriptor(database,Descriptor),
             write_schema(before_unbounded,Descriptor)
            )),
      cleanup(teardown_temp_store(State))
     ]) :-

    % An unbounded Cardinality spec omits the max key, matching the
    % form a client submits; emitting the internal inf sentinel would
    % fail re-elaboration with a type error on the next rewrite.
    get_schema_document(Descriptor, 'Min', Min_Doc),
    get_dict(a, Min_Doc, A_Spec),
    \+ get_dict('@max_cardinality', A_Spec, _),

    % A migration on an unrelated class rewrites the class dictionary;
    % the unbounded spec must survive re-elaboration.
    Ops = [_{'@type' : "CreateClassProperty",
             class : "Tgt",
             property : "m",
             type : _{'@type' : "Optional", '@class' : "xsd:string"}}],

    perform_instance_migration(Descriptor, commit_info{ author: "me",
                                                        message: "Fancy" },
                               Ops, _Result, []).

test(type_weaken_unbounded_cardinality, []) :-
    type_weaken(json{'@type' : 'Cardinality',
                     '@class' : 'xsd:integer',
                     '@min_cardinality' : 0},
                json{'@type' : 'Cardinality',
                     '@class' : 'xsd:integer',
                     '@min_cardinality' : 0},
                supermap{}).

test(cardinality_shorthand_is_not_optional, []) :-
    % @cardinality:N means min=max=N; an absent @min_cardinality must
    % not collapse the lower bound to 0 and fake optionality.
    \+ type_is_optional(json{'@type' : 'Cardinality',
                             '@class' : 'xsd:integer',
                             '@cardinality' : 2}),
    type_is_optional(json{'@type' : 'Cardinality',
                          '@class' : 'xsd:integer',
                          '@cardinality' : 1}).


test(type_allows_absence, []) :-
    Cardinality = json{'@type' : 'Cardinality', '@class' : 'xsd:integer'},
    \+ type_allows_absence(Cardinality.put('@min_cardinality', 1)),
    \+ type_allows_absence(Cardinality.put('@cardinality', 1)),
    type_allows_absence(Cardinality.put('@max_cardinality', 3)),
    \+ type_allows_absence(json{'@type' : 'Set', '@class' : 'xsd:integer', '@min_cardinality' : 1}),
    type_allows_absence(json{'@type' : 'Optional', '@class' : 'xsd:integer'}),
    type_allows_absence(json{'@type' : 'List', '@class' : 'xsd:integer'}),
    \+ type_allows_absence(json{'@type' : 'List', '@class' : 'xsd:integer', '@mandatory' : []}),
    \+ type_allows_absence('xsd:integer').

concerned_schema(json{ '@context' : json{},
                       'Colour' : json{ '@type':'Enum', '@id':'Colour', '@value':[red, green] },
                       'Parent' : json{ '@type':'Class', '@id':'Parent', p:'xsd:string' },
                       'Child' : json{ '@type':'Class', '@id':'Child', '@inherits':['Parent'], c:'Colour' },
                       'Link' : json{ '@type':'Class', '@id':'Link',
                                      to: json{ '@type':'Optional', '@class':'Parent' } },
                       'Choice' : json{ '@type':'Class', '@id':'Choice',
                                        '@oneOf': json{ i:'xsd:integer', j:'xsd:string' },
                                        o: json{ '@type':'Optional', '@class':'xsd:string' } } }).

concerns_of_change(Class, Definition, Concerns) :-
    concerned_schema(Before),
    schema_concerns(Before, Before.put(Class, Definition), Concerns).

test(unchanged_schema_concerns_nothing, []) :-
    concerned_schema(Schema),
    schema_concerns(Schema, Schema, []).

test(a_name_with_an_undeclared_prefix_is_complete,
     [setup(global_prefix_expand(rdfs:label, Label)),
      true(Concerns == ['mycorp:schema:B'-parts([], ['mycorp:schema:st', Label])])]) :-
    Before = json{ '@context' : json{},
                   'mycorp:schema:St' : json{ '@type':'Enum', '@id':'mycorp:schema:St', '@value':[a, b] },
                   'mycorp:schema:B' : json{ '@type':'Class', '@id':'mycorp:schema:B',
                                             'mycorp:schema:st':'mycorp:schema:St',
                                             'rdfs:label':'mycorp:schema:St' } },
    schema_concerns(Before,
                    Before.put('mycorp:schema:St',
                               json{ '@type':'Enum', '@id':'mycorp:schema:St', '@value':[a] }),
                    Concerns).

test(new_required_property_concerns_the_class_and_its_heirs, []) :-
    concerns_of_change('Parent',
                       json{ '@type':'Class', '@id':'Parent', p:'xsd:string', q:'xsd:string' },
                       Concerns),
    Concerns = ['Child'-parts([], [q]), 'Parent'-parts([], [q])].

test(new_optional_property_concerns_nothing, []) :-
    concerns_of_change('Parent',
                       json{ '@type':'Class', '@id':'Parent', p:'xsd:string',
                             q: json{ '@type':'Optional', '@class':'xsd:string' } },
                       []).

test(only_the_changed_property_is_a_concern, []) :-
    concerns_of_change('Parent',
                       json{ '@type':'Class', '@id':'Parent',
                             '@documentation': json{ '@comment':"text" }, '@unfoldable':[],
                             p:'xsd:integer' },
                       ['Child'-parts([], [p]), 'Parent'-parts([], [p])]).

test(lost_enum_value_concerns_the_properties_which_hold_the_enum, []) :-
    concerns_of_change('Colour', json{ '@type':'Enum', '@id':'Colour', '@value':[red] },
                       ['Child'-parts([], [c])]),
    concerns_of_change('Colour', json{ '@type':'Enum', '@id':'Colour', '@value':[red, green, blue] },
                       []).

test(lost_parent_concerns_the_class_and_the_links_to_the_parent, []) :-
    concerns_of_change('Child', json{ '@type':'Class', '@id':'Child', c:'Colour' },
                       ['Child'-parts([], [p]), 'Link'-parts([], [to])]).

test(property_moved_to_the_parent_concerns_only_the_parent, []) :-
    concerned_schema(Before),
    After = (Before.put(_{ 'Parent' : json{ '@type':'Class', '@id':'Parent', p:'xsd:string', c:'Colour' },
                           'Child' : json{ '@type':'Class', '@id':'Child', '@inherits':['Parent'] } })),
    schema_concerns(Before, After, ['Parent'-parts([], [c])]).

test(removed_or_abstract_class_concerns_its_own_documents, []) :-
    concerned_schema(Before),
    del_dict('Link', Before, _, After),
    schema_concerns(Before, After, ['Link'-gone]),
    concerns_of_change('Parent', json{ '@type':'Class', '@id':'Parent', '@abstract':[], p:'xsd:string' },
                       ['Parent'-gone]).

test(choices_concern_a_document_when_it_may_miss_the_group, []) :-
    Optional = json{ '@type':'Optional', '@class':'xsd:string' },
    Class = json{ '@type':'Class', '@id':'Choice', o: Optional },
    IJ = json{ i:'xsd:integer', j:'xsd:string' },
    KL = json{ k:'xsd:integer', l:'xsd:string' },
    concerns_of_change('Choice', Class.put('@oneOf', IJ.put(k, 'xsd:string')), []),
    concerns_of_change('Choice', Class.put('@oneOf', [IJ, KL]),
                       ['Choice'-parts([[k,l]], [])]),
    concerns_of_change('Choice', Class.put('@oneOf', json{ j:'xsd:string' }),
                       ['Choice'-parts([[j]], [i])]),
    del_dict(o, Class, _, Without_O),
    concerns_of_change('Choice', Without_O.put('@oneOf', IJ.put(o, 'xsd:string')),
                       ['Choice'-parts([[i,j,o]], [o])]).

test(schema_with_a_cycle_can_be_compared, []) :-
    concerns_of_change('Parent',
                       json{ '@type':'Class', '@id':'Parent', '@inherits':['Child', 'Nowhere'], p:'xsd:string' },
                       ['Parent'-parts([], [c])]).

create_class_property_without_value(Type, Default, Values) :-
    test_document_label_descriptor(database,Descriptor),
    write_schema(before2,Descriptor),
    with_test_transaction(Descriptor, C, insert_document(C, _{ '@id' : 'A/1', a : "a" }, _)),
    Op = _{'@type' : "CreateClassProperty", class : "A", property : "some", type : Type },
    (   Default = some(Value)
    ->  Ops = [Op.put(default, Value)]
    ;   Ops = [Op]
    ),
    perform_instance_migration(Descriptor, commit_info{ author: "me", message: "Fancy" }, Ops, _, []),
    get_document(Descriptor, 'A/1', Document),
    (   get_dict(some, Document, Values)
    ->  true
    ;   Values = none
    ).

:- meta_predicate documents_to_update_after(0, -).
documents_to_update_after(Goal, Class-Property-Reason-Count) :-
    catch((Goal, Witnesses = none),
          error(schema_check_failure(Witnesses), _),
          true),
    Witnesses = [Witness],
    _{ '@type' : documents_need_updating, count : Count, misfits : Misfits } :< Witness,
    member(Misfit, Misfits),
    _{ class : Class, property : Property, reason : Reason } :< Misfit.

test(create_property_with_a_minimum_and_no_default,
     [setup(setup_temp_store(State)),
      cleanup(teardown_temp_store(State)),
      all(Found == ['A'-some-no_value-1])
     ]) :-
    documents_to_update_after(
        create_class_property_without_value(
            _{'@type' : "Cardinality", '@class' : "xsd:string", '@min_cardinality' : 1},
            none, _),
        Found).

test(create_property_with_a_minimum_and_one_default,
     [setup(setup_temp_store(State)),
      cleanup(teardown_temp_store(State)),
      true(Values == ["d"])
     ]) :-
    create_class_property_without_value(
        _{'@type' : "Cardinality", '@class' : "xsd:string", '@min_cardinality' : 1},
        some("d"), Values).

test(create_property_with_a_default_that_cannot_reach_the_minimum,
     [setup(setup_temp_store(State)),
      cleanup(teardown_temp_store(State)),
      all(Found == ['A'-some-too_few_values-1])
     ]) :-
    documents_to_update_after(
        create_class_property_without_value(
            _{'@type' : "Cardinality", '@class' : "xsd:string", '@min_cardinality' : 2},
            some("d"), _),
        Found).

cast_schema('
{ "@base": "terminusdb:///data/",
  "@schema": "terminusdb:///schema#",
  "@type": "@context"}

{ "@type" : "Enum", "@id" : "Colour", "@value" : ["red", "green"] }

{ "@type" : "Class", "@id" : "Other", "@key" : { "@type" : "Lexical", "@fields" : ["n"] }, "n" : "xsd:string" }

{ "@type" : "Class",
  "@id" : "Cast",
  "n" : { "@type" : "Optional", "@class" : "xsd:integer" },
  "c" : { "@type" : "Optional", "@class" : "Colour" },
  "o" : { "@type" : "Optional", "@class" : "Other" } }

{ "@type" : "Class", "@id" : "CastChild", "@inherits" : ["Cast"] }

').

cast_property(Property, Type, Default, Has, Lacks, Child_Lacks) :-
    test_document_label_descriptor(database,Descriptor),
    write_schema(cast_schema,Descriptor),
    with_test_transaction(
        Descriptor, C1,
        (   insert_document(C1, _{ '@type' : 'Other', n : "x" }, _),
            insert_document(C1, _{ '@id' : 'Cast/has', '@type' : 'Cast', n : 5, c : "red" }, _),
            insert_document(C1, _{ '@id' : 'Cast/lacks', '@type' : 'Cast' }, _),
            insert_document(C1, _{ '@id' : 'CastChild/lacks', '@type' : 'CastChild' }, _))),
    with_test_transaction(Descriptor, C2, insert_document(C2, _{ '@type' : 'Other', n : "y" }, _)),
    migration_list_to_ast_list(Ops, [cast_class_property("Cast", Property, Type, Default)]),
    perform_instance_migration(Descriptor, commit_info{ author: "me", message: "cast" }, Ops, _, []),
    atom_string(Key, Property),
    maplist({Descriptor, Key}/[Id, Value]>>(
                get_document(Descriptor, Id, Document),
                (   get_dict(Key, Document, Value)
                ->  true
                ;   Value = none)),
            ['Cast/has', 'Cast/lacks', 'CastChild/lacks'],
            [Has, Lacks, Child_Lacks]).

test(cast_to_required_fills_the_default,
     [setup(setup_temp_store(State)),
      cleanup(teardown_temp_store(State)),
      forall(member(Property-Type-Default-Expected,
                    ["n"-"xsd:integer"-9-[5, 9, 9],
                     "n"-"xsd:string"-"d"-["5", "d", "d"],
                     "n"-json{'@type':"Cardinality", '@class':"xsd:integer", '@min_cardinality':1}-9-[[5], [9], [9]],
                     "n"-json{'@type':"Cardinality", '@class':"xsd:integer", '@min_cardinality':1}-[8,9]-[[5], [8,9], [8,9]],
                     "c"-"Colour"-"green"-[red, green, green]])),
      true(Values == Expected)
     ]) :-
    Values = [_, _, _],
    apply(cast_property(Property, Type, value(Default)), Values).

test(cast_to_optional_leaves_a_document_without_a_value_as_it_is,
     [setup(setup_temp_store(State)),
      cleanup(teardown_temp_store(State)),
      true(Values == [5, none, none])
     ]) :-
    Values = [_, _, _],
    apply(cast_property("n", json{'@type':"Optional", '@class':"xsd:integer"}, value(9)), Values).

test(cast_to_required_needs_a_value_in_each_document,
     [setup(setup_temp_store(State)),
      cleanup(teardown_temp_store(State)),
      forall(member(Default, [error, value("not a number")])),
      all(Found == ['Cast'-n-no_value-2, 'CastChild'-n-no_value-2])
     ]) :-
    documents_to_update_after(cast_property("n", "xsd:integer", Default, _, _, _), Found).

test(create_required_property_with_a_default_of_any_type,
     [setup(setup_temp_store(State)),
      cleanup(teardown_temp_store(State)),
      forall(member(Type-Default-Expected,
                    ["xsd:date"-"2020-01-01"-"2020-01-01",
                     "xsd:decimal"-2-2,
                     "xsd:boolean"-true-true,
                     "Colour"-"green"-green,
                     "Other"-"Other/x"-'Other/x',
                     _{'@type' : "Optional", '@class' : "xsd:date"}-"2020-01-01"-"2020-01-01"])),
      true(Value =@= Expected)
     ]) :-
    test_document_label_descriptor(database,Descriptor),
    write_schema(cast_schema,Descriptor),
    with_test_transaction(
        Descriptor, C1,
        (   insert_document(C1, _{ '@type' : 'Other', n : "x" }, _),
            insert_document(C1, _{ '@id' : 'CastChild/1', '@type' : 'CastChild' }, _))),
    Ops = [_{'@type' : "CreateClassProperty", class : "Cast", property : "some", type : Type, default : Default }],
    perform_instance_migration(Descriptor, commit_info{ author: "me", message: "Fancy" }, Ops, _, []),
    get_document(Descriptor, 'CastChild/1', Document),
    get_dict(some, Document, Value).

test(create_required_property_with_a_default_of_another_type,
     [setup(setup_temp_store(State)),
      cleanup(teardown_temp_store(State)),
      forall(member(Type-Default, ["xsd:date"-"no date", "Colour"-"pink", "Other"-"Other/none"])),
      error(domain_error(_, Default), _)
     ]) :-
    create_schema_and_cast_document(Descriptor),
    Ops = [_{'@type' : "CreateClassProperty", class : "Cast", property : "some", type : Type, default : Default }],
    perform_instance_migration(Descriptor, commit_info{ author: "me", message: "Fancy" }, Ops, _, []).

create_schema_and_cast_document(Descriptor) :-
    test_document_label_descriptor(database,Descriptor),
    write_schema(cast_schema,Descriptor),
    with_test_transaction(
        Descriptor, C1,
        insert_document(C1, _{ '@id' : 'Cast/1', '@type' : 'Cast', n : 5 }, _)).

test(change_parents_fills_a_default_with_a_minimum,
     [setup(setup_temp_store(State)),
      cleanup(teardown_temp_store(State)),
      forall(member(Default, ["d", ["d"]])),
      true(Values == ["d"])
     ]) :-
    create_schema_and_cast_document(Descriptor),
    with_test_transaction(
        Descriptor, C2,
        insert_schema_document(C2, _{ '@type' : "Class", '@id' : "Some",
                                      some : _{ '@type' : "Cardinality", '@class' : "xsd:string", '@min_cardinality' : 1 } })),
    migration_list_to_ast_list(Ops, [change_parents("Cast", ["Some"], [property_default("some", Default)])]),
    perform_instance_migration(Descriptor, commit_info{ author: "me", message: "Fancy" }, Ops, _, []),
    get_document(Descriptor, 'Cast/1', Document),
    get_dict(some, Document, Values).

test(cast_converts_the_values_of_heirs,
     [setup(setup_temp_store(State)),
      cleanup(teardown_temp_store(State)),
      true([Child, Grandchild] = ["6"^^_, "7"^^_])
     ]) :-
    test_document_label_descriptor(database,Descriptor),
    write_schema(cast_schema,Descriptor),
    with_test_transaction(
        Descriptor, C1,
        insert_schema_document(C1, _{ '@type' : "Class", '@id' : "CastGrandchild", '@inherits' : ["CastChild"] })),
    with_test_transaction(
        Descriptor, C2,
        (   insert_document(C2, _{ '@id' : 'CastChild/1', '@type' : 'CastChild', n : 6 }, _),
            insert_document(C2, _{ '@id' : 'CastGrandchild/1', '@type' : 'CastGrandchild', n : 7 }, _))),
    perform_instance_migration(
        Descriptor, commit_info{ author: "me", message: "cast" },
        [ _{ '@type' : "CastClassProperty", class : "Cast", property : "n",
             type : _{ '@type' : "Optional", '@class' : "xsd:string" },
             default : _{ '@type' : "Error" } } ],
        Result, []),
    Result.instance_operations == 2,
    open_descriptor(Descriptor, After),
    ask(After, (   t('CastChild/1', n, Child),
                   t('CastGrandchild/1', n, Grandchild))).

test(cast_link_to_required_fills_the_default,
     [setup(setup_temp_store(State)),
      cleanup(teardown_temp_store(State)),
      true([Lacks, Child] == ['Other/x', 'Other/x'])
     ]) :-
    cast_property("o", "Other", value("Other/x"), _Has, Lacks, Child).

test(garbage_op,
     [setup((setup_temp_store(State),
             test_document_label_descriptor(database,Descriptor),
             write_schema(before2,Descriptor)
            )),
      cleanup(teardown_temp_store(State)),
      error(unknown_schema_migration_operation(foo),_)
     ]) :-

    Ops = [
        foo
    ],

    perform_instance_migration(Descriptor, commit_info{ author: "me",
                                                        message: "Fancy" },
                               Ops,
                               _Result,
                               []).

test(replace_metadata,
     [setup((setup_temp_store(State),
             test_document_label_descriptor(database,Descriptor),
             write_schema(before2,Descriptor)
            )),
      cleanup(teardown_temp_store(State))
     ]) :-

    Term_Ops = [
        replace_class_metadata("F", _{ asdf : "fdsa" })
    ],
    migration_list_to_ast_list(Ops,Term_Ops),

    perform_instance_migration(Descriptor, commit_info{ author: "me",
                                                        message: "Fancy" },
                               Ops,
                               Result,
                               []),

    get_schema_document(Descriptor, "F", F),
    F = json{ '@id':'F',
              '@metadata':json{asdf:"fdsa"},
              '@type':'Class',
              f:json{'@class':'xsd:float','@type':'Optional'}
            },
    Result = metadata{instance_operations:0,schema_operations:1}.

test(weakening_inference,
     [setup((setup_temp_store(State),
             test_document_label_descriptor(database,Descriptor),
             write_schema(before1,Descriptor)
            )),
      cleanup(teardown_temp_store(State))
     ]) :-
    create_class_dictionary(Descriptor, Before),
    After = json{'@context':_{ '@base':"terminusdb:///data/",
							   '@schema':"terminusdb:///schema#",
							   '@type':'Context'
						     },
                 'terminusdb:///schema#A':json{'@id':'terminusdb:///schema#A','@type':'Class',
                                             'terminusdb:///schema#a':json{ '@type' : "Optional",
                                                                            '@class' : 'xsd:string'}},
                 'terminusdb:///schema#B':json{'@id':'terminusdb:///schema#B','@type':'Class',
                                             'terminusdb:///schema#b':'xsd:integer'}},
    schema_weakening(Before, After, Operations),

    Operations = [ create_class(json{ '@id':'terminusdb:///schema#B',
							          '@type':'Class',
							          'terminusdb:///schema#b':'xsd:integer'
							        }),
				   upcast_class_property('terminusdb:///schema#A',
								         'terminusdb:///schema#a',
								         json{ '@class':'xsd:string',
									           '@type':"Optional"
									         })
				 ].

test(weakening_inference_class_missing,
     [setup((setup_temp_store(State),
             test_document_label_descriptor(database,Descriptor),
             write_schema(before1,Descriptor)
            )),
      cleanup(teardown_temp_store(State)),
      error(weakening_failure(json{deleted:['A'],
                                   message:"The specified class(es) were deleted, violating the weakening conditions",
                                   reason:not_a_weakening_class_definitions_deleted}),_)
     ]) :-

    create_class_dictionary(Descriptor, Before),
    After = json{
                '@context':_{ '@base':"terminusdb:///data/",
							  '@schema':"terminusdb:///schema#",
							  '@type':'Context'
							}
			},
    schema_weakening(Before, After, _Operations).


test(weakening_inference_property_missing,
     [setup((setup_temp_store(State),
             test_document_label_descriptor(database,Descriptor),
             write_schema(before1,Descriptor)
            )),
      cleanup(teardown_temp_store(State)),
      error(weakening_failure(json{definition:json{'@id':'A','@type':'Class',a:'xsd:string'},
                                   dropped:[a],
                                   message:"Deletion of a class property is never a weakening",
                                   reason:class_property_deletion_not_a_weakening,
                                   candidate:json{'@id':'A','@type':'Class'}}),_)
     ]) :-

    create_class_dictionary(Descriptor, Before),
    After = json{ '@context':_{ '@base':"terminusdb:///data/",
							    '@schema':"terminusdb:///schema#",
							    '@type':'Context'
							  },
                  'terminusdb:///schema#A':json{'@id':'terminusdb:///schema#A','@type':'Class'}},
    schema_weakening(Before, After, _Operations).

test(dry_run,
     [setup((setup_temp_store(State),
             test_document_label_descriptor(database,Descriptor),
             write_schema(before2,Descriptor)
            )),
      cleanup(teardown_temp_store(State))
     ]) :-

    with_test_transaction(
        Descriptor,
        C1,
        (   insert_document(C1,
                            _{ '@id' : 'F/1', f : 33.4 },
                            _),
            insert_document(C1,
                            _{ '@id' : 'F/2', f : 44.3 },
                            _)
        )
    ),

    Term_Ops = [
        cast_class_property("F", "f", "xsd:string", error)
    ],
    migration_list_to_ast_list(Ops,Term_Ops),

    perform_instance_migration(Descriptor, commit_info{ author: "me",
                                                        message: "Fancy" },
                               Ops,
                               Result,
                               [dry_run(true), verbose(true)]),

    Result = metadata{ instance_operations:2,
					   schema_operations:1,
                       schema: Schema
					 },

    memberchk(json{'@id':'F','@type':'Class',f:'xsd:string'}, Schema),

    findall(
        DocF,
        get_document_by_type(Descriptor, "F", DocF),
        F_Docs),

    F_Docs = [ json{'@id':'F/1','@type':'F',f:33.400001525878906},
			   json{'@id':'F/2','@type':'F',f:44.29999923706055}
			 ].

test(verbose,
     [setup((setup_temp_store(State),
             test_document_label_descriptor(database,Descriptor),
             write_schema(before2,Descriptor)
            )),
      cleanup(teardown_temp_store(State))
     ]) :-

    with_test_transaction(
        Descriptor,
        C1,
        (   insert_document(C1,
                            _{ '@id' : 'F/1', f : 33.4 },
                            _),
            insert_document(C1,
                            _{ '@id' : 'F/2', f : 44.3 },
                            _)
        )
    ),

    Term_Ops = [
        cast_class_property("F", "f", "xsd:string", error)
    ],
    migration_list_to_ast_list(Ops,Term_Ops),

    perform_instance_migration(Descriptor, commit_info{ author: "me",
                                                        message: "Fancy" },
                               Ops,
                               Result,
                               [verbose(true)]),

    Result = metadata{ instance_operations:2,
					   schema_operations:1,
                       schema: Schema
					 },

    memberchk(json{'@id':'F','@type':'Class',f:'xsd:string'}, Schema),

    findall(
        DocF,
        get_document_by_type(Descriptor, "F", DocF),
        F_Docs),

    F_Docs = [ json{'@id':'F/1','@type':'F',f:"33.400001525878906"},
			   json{'@id':'F/2','@type':'F',f:"44.29999923706055"}
			 ].

% A context @base/@schema change is minting-only: it steers where new
% identifiers are created and never rebases stored IRIs — a minted IRI
% is immutable even across class changes, stored references always
% remain valid, and no instance triple is rewritten.
test(change_context_mints_only,
     [setup((setup_temp_store(State),
             test_document_label_descriptor(database,Descriptor),
             write_schema(before2,Descriptor)
            )),
      cleanup(teardown_temp_store(State))
     ]) :-

    with_test_transaction(
        Descriptor,
        C1,
        (   insert_document(C1,
                            _{ '@id' : 'F/1', f : 33.4 },
                            _),
            insert_document(C1,
                            _{ '@id' : 'F/2', f : 44.3 },
                            _)
        )
    ),
    perform_instance_migration(
        Descriptor,
        commit_info{author:"me", message:"yes"},
        [json{ '@type' : "ReplaceContext",
               context: _{ '@type' : "@context",
                           '@base' : "http://a/",
                           '@schema' : "http://a#"}}],
        _Result,
        []),

    % Minted documents keep their original IRIs and content — the old
    % base is immutable, so they are addressed by their full minted IRI
    % rather than by the new context's @base.
    create_context(Descriptor, commit_info{author:"me",
                                           message:"yes"}, C3),
    once(get_document_by_type(C3, 'terminusdb:///schema#F', _)),
    get_document(C3, 'terminusdb:///data/F/1', Doc1),
    get_document(C3, 'terminusdb:///data/F/2', Doc2),
    Doc1.'@id' = 'terminusdb:///data/F/1',
    Doc2.'@id' = 'terminusdb:///data/F/2',
    Doc1.'terminusdb:///schema#f' = 33.400001525878906,
    Doc2.'terminusdb:///schema#f' = 44.29999923706055,

    % The context itself reflects the replacement.
    database_context_object(C3, New_Context),
    New_Context.'@base' = "http://a/",
    New_Context.'@schema' = "http://a#",

    % A class outside the @schema namespace roots its instances at its
    % own IRI — the same rule prefixed classes already follow, since
    % @base only expands segments that can compress under @schema.
    with_test_transaction(
        Descriptor,
        C4,
        insert_document(C4,
                        _{ '@type' : 'terminusdb:///schema#F',
                           'terminusdb:///schema#f' : 55.5 },
                        Id)
    ),
    atom_concat('terminusdb:///schema#F/', _, Id).

% A class @base change is minting-only too: stored documents keep their
% IRIs and content, and only future mints root at the new class base.
test(change_class_base_mints_only,
     [setup((setup_temp_store(State),
             test_document_label_descriptor(database,Descriptor),
             write_schema(before2,Descriptor)
            )),
      cleanup(teardown_temp_store(State))
     ]) :-

    with_test_transaction(
        Descriptor,
        C1,
        insert_document(C1,
                        _{ '@id' : 'F/1', f : 33.4 },
                        _)
    ),
    perform_instance_migration(
        Descriptor,
        commit_info{author:"me", message:"yes"},
        [json{ '@type' : "ReplaceClassBase",
               class: 'F',
               base: "http://b/"}],
        _Result,
        []),

    create_context(Descriptor, commit_info{author:"me",
                                           message:"yes"}, C3),
    get_document(C3, 'terminusdb:///data/F/1', Doc1),
    Doc1.'@id' = 'F/1',
    Doc1.f = 33.400001525878906,

    % The schema document carries the new base.
    get_schema_document(C3, 'F', FDoc),
    FDoc.'@base' = "http://b/",

    % New documents mint under the class's new base.
    with_test_transaction(
        Descriptor,
        C4,
        insert_document(C4, _{ '@type' : 'F', f : 55.5 }, Id)
    ),
    atom_concat('http://b/', _, Id).

% Replacing the @context document through the document API must infer
% the same weakening migration — stored documents and links survive.
test(change_context_via_document_api_preserves_data,
     [setup((setup_temp_store(State),
             test_document_label_descriptor(database,Descriptor),
             write_schema(before2,Descriptor)
            )),
      cleanup(teardown_temp_store(State))
     ]) :-

    with_test_transaction(
        Descriptor,
        C1,
        insert_document(C1,
                        _{ '@id' : 'F/1', f : 33.4 },
                        _)
    ),
    create_context(Descriptor, commit_info{author:"me",
                                           message:"ctx"}, C2),
    with_transaction(
        C2,
        replace_context_document(C2,
                                 _{ '@type' : "@context",
                                    '@base' : "http://a/",
                                    '@schema' : "http://a#"}),
        _Meta_Data,
        [require_migration(true)]
    ),

    create_context(Descriptor, commit_info{author:"me",
                                           message:"yes"}, C3),
    once(get_document_by_type(C3, 'terminusdb:///schema#F', _)),
    get_document(C3, 'terminusdb:///data/F/1', Doc1),
    Doc1.'@id' = 'terminusdb:///data/F/1',
    Doc1.'terminusdb:///schema#f' = 33.400001525878906.

/* Data-preservation matrix for inferred migrations (the require_migration
 * surface): every weakening op must leave the instance graph untouched.
 * Each test replaces a schema document through the document API, asserts
 * the commit performed schema operations but zero instance operations,
 * and asserts every stored document is identical before and after. */
preservation_schema('
{ "@base": "terminusdb:///data/",
  "@schema": "terminusdb:///schema#",
  "@type": "@context"}

{ "@type" : "Class",
  "@id" : "Doc",
  "@documentation" : { "@comment" : "a doc" },
  "@metadata" : { "embedding" : { "graphql" : "query { Doc { name } }" } },
  "name" : "xsd:string",
  "shade" : { "@type" : "Optional", "@class" : "Colour" } }

{ "@type" : "Class",
  "@id" : "Based",
  "@base" : "terminusdb:///based/",
  "b" : "xsd:string" }

{ "@type" : "Enum",
  "@id" : "Colour",
  "@value" : ["red", "blue"] }
').

instance_snapshot(Descriptor, Snapshot) :-
    create_context(Descriptor, commit_info{author:"me", message:"snap"}, C),
    findall(
        Id-Doc,
        (   get_document_uri(Descriptor, false, Id),
            get_document(C, Id, Doc)),
        Pairs),
    sort(Pairs, Snapshot).

test(metadata_change_preserves_instances,
     [setup((setup_temp_store(State),
             test_document_label_descriptor(database,Descriptor),
             write_schema(preservation_schema,Descriptor)
            )),
      cleanup(teardown_temp_store(State))
     ]) :-
    with_test_transaction(
        Descriptor,
        C1,
        insert_document(C1,
                        _{ '@id' : 'Doc/1', name : "foo", shade : "red" },
                        _)
    ),
    instance_snapshot(Descriptor, Before),
    create_context(Descriptor, commit_info{author:"me", message:"m"}, C2),
    with_transaction(
        C2,
        replace_schema_document(
            C2,
            _{ '@type' : "Class",
               '@id' : "Doc",
               '@documentation' : _{ '@comment' : "a doc" },
               '@metadata' : _{ embedding : _{ graphql : "query { Doc { name shade } }" } },
               name : "xsd:string",
               shade : _{ '@type' : "Optional", '@class' : "Colour" }}),
        Meta_Data,
        [require_migration(true)]
    ),
    get_dict(schema_operations, Meta_Data, Schema_Count),
    Schema_Count > 0,
    get_dict(instance_operations, Meta_Data, 0),
    instance_snapshot(Descriptor, Before).

test(documentation_change_preserves_instances,
     [setup((setup_temp_store(State),
             test_document_label_descriptor(database,Descriptor),
             write_schema(preservation_schema,Descriptor)
            )),
      cleanup(teardown_temp_store(State))
     ]) :-
    with_test_transaction(
        Descriptor,
        C1,
        insert_document(C1,
                        _{ '@id' : 'Doc/1', name : "foo" },
                        _)
    ),
    instance_snapshot(Descriptor, Before),
    create_context(Descriptor, commit_info{author:"me", message:"m"}, C2),
    with_transaction(
        C2,
        replace_schema_document(
            C2,
            _{ '@type' : "Class",
               '@id' : "Doc",
               '@documentation' : _{ '@comment' : "a better doc" },
               '@metadata' : _{ embedding : _{ graphql : "query { Doc { name } }" } },
               name : "xsd:string",
               shade : _{ '@type' : "Optional", '@class' : "Colour" }}),
        Meta_Data,
        [require_migration(true)]
    ),
    get_dict(schema_operations, Meta_Data, Schema_Count),
    Schema_Count > 0,
    get_dict(instance_operations, Meta_Data, 0),
    instance_snapshot(Descriptor, Before).

test(class_base_addition_preserves_instances,
     [setup((setup_temp_store(State),
             test_document_label_descriptor(database,Descriptor),
             write_schema(preservation_schema,Descriptor)
            )),
      cleanup(teardown_temp_store(State))
     ]) :-
    with_test_transaction(
        Descriptor,
        C1,
        insert_document(C1,
                        _{ '@id' : 'Doc/1', name : "foo" },
                        _)
    ),
    instance_snapshot(Descriptor, Before),
    create_context(Descriptor, commit_info{author:"me", message:"m"}, C2),
    with_transaction(
        C2,
        replace_schema_document(
            C2,
            _{ '@type' : "Class",
               '@id' : "Doc",
               '@documentation' : _{ '@comment' : "a doc" },
               '@metadata' : _{ embedding : _{ graphql : "query { Doc { name } }" } },
               '@base' : "terminusdb:///elsewhere/",
               name : "xsd:string",
               shade : _{ '@type' : "Optional", '@class' : "Colour" }}),
        Meta_Data,
        [require_migration(true)]
    ),
    get_dict(schema_operations, Meta_Data, Schema_Count),
    Schema_Count > 0,
    get_dict(instance_operations, Meta_Data, 0),
    instance_snapshot(Descriptor, Before).

test(class_base_change_preserves_instances,
     [setup((setup_temp_store(State),
             test_document_label_descriptor(database,Descriptor),
             write_schema(preservation_schema,Descriptor)
            )),
      cleanup(teardown_temp_store(State))
     ]) :-
    with_test_transaction(
        Descriptor,
        C1,
        insert_document(C1,
                        _{ '@type' : 'Based', b : "foo" },
                        _)
    ),
    instance_snapshot(Descriptor, Before),
    create_context(Descriptor, commit_info{author:"me", message:"m"}, C2),
    with_transaction(
        C2,
        replace_schema_document(
            C2,
            _{ '@type' : "Class",
               '@id' : "Based",
               '@base' : "terminusdb:///rebased/",
               b : "xsd:string"}),
        Meta_Data,
        [require_migration(true)]
    ),
    get_dict(schema_operations, Meta_Data, Schema_Count),
    Schema_Count > 0,
    get_dict(instance_operations, Meta_Data, 0),
    instance_snapshot(Descriptor, Before).

test(class_base_removal_preserves_instances,
     [setup((setup_temp_store(State),
             test_document_label_descriptor(database,Descriptor),
             write_schema(preservation_schema,Descriptor)
            )),
      cleanup(teardown_temp_store(State))
     ]) :-
    with_test_transaction(
        Descriptor,
        C1,
        insert_document(C1,
                        _{ '@type' : 'Based', b : "foo" },
                        _)
    ),
    instance_snapshot(Descriptor, Before),
    create_context(Descriptor, commit_info{author:"me", message:"m"}, C2),
    with_transaction(
        C2,
        replace_schema_document(
            C2,
            _{ '@type' : "Class",
               '@id' : "Based",
               b : "xsd:string"}),
        Meta_Data,
        [require_migration(true)]
    ),
    get_dict(schema_operations, Meta_Data, Schema_Count),
    Schema_Count > 0,
    get_dict(instance_operations, Meta_Data, 0),
    instance_snapshot(Descriptor, Before).

test(optional_property_addition_preserves_instances,
     [setup((setup_temp_store(State),
             test_document_label_descriptor(database,Descriptor),
             write_schema(preservation_schema,Descriptor)
            )),
      cleanup(teardown_temp_store(State))
     ]) :-
    with_test_transaction(
        Descriptor,
        C1,
        insert_document(C1,
                        _{ '@id' : 'Doc/1', name : "foo" },
                        _)
    ),
    instance_snapshot(Descriptor, Before),
    create_context(Descriptor, commit_info{author:"me", message:"m"}, C2),
    with_transaction(
        C2,
        replace_schema_document(
            C2,
            _{ '@type' : "Class",
               '@id' : "Doc",
               '@documentation' : _{ '@comment' : "a doc" },
               '@metadata' : _{ embedding : _{ graphql : "query { Doc { name } }" } },
               name : "xsd:string",
               shade : _{ '@type' : "Optional", '@class' : "Colour" },
               extra : _{ '@type' : "Optional", '@class' : "xsd:integer" }}),
        Meta_Data,
        [require_migration(true)]
    ),
    get_dict(schema_operations, Meta_Data, Schema_Count),
    Schema_Count > 0,
    get_dict(instance_operations, Meta_Data, 0),
    instance_snapshot(Descriptor, Before).

test(enum_expansion_preserves_instances,
     [setup((setup_temp_store(State),
             test_document_label_descriptor(database,Descriptor),
             write_schema(preservation_schema,Descriptor)
            )),
      cleanup(teardown_temp_store(State))
     ]) :-
    with_test_transaction(
        Descriptor,
        C1,
        insert_document(C1,
                        _{ '@id' : 'Doc/1', name : "foo", shade : "red" },
                        _)
    ),
    instance_snapshot(Descriptor, Before),
    create_context(Descriptor, commit_info{author:"me", message:"m"}, C2),
    with_transaction(
        C2,
        replace_schema_document(
            C2,
            _{ '@type' : "Enum",
               '@id' : "Colour",
               '@value' : ["red", "blue", "green"]}),
        Meta_Data,
        [require_migration(true)]
    ),
    get_dict(schema_operations, Meta_Data, Schema_Count),
    Schema_Count > 0,
    get_dict(instance_operations, Meta_Data, 0),
    instance_snapshot(Descriptor, Before).

test(cardinality_weakening_preserves_instances,
     [setup((setup_temp_store(State),
             test_document_label_descriptor(database,Descriptor),
             write_schema(preservation_schema,Descriptor)
            )),
      cleanup(teardown_temp_store(State))
     ]) :-
    with_test_transaction(
        Descriptor,
        C1,
        insert_document(C1,
                        _{ '@id' : 'Doc/1', name : "foo" },
                        _)
    ),
    instance_snapshot(Descriptor, Before),
    create_context(Descriptor, commit_info{author:"me", message:"m"}, C2),
    with_transaction(
        C2,
        replace_schema_document(
            C2,
            _{ '@type' : "Class",
               '@id' : "Doc",
               '@documentation' : _{ '@comment' : "a doc" },
               '@metadata' : _{ embedding : _{ graphql : "query { Doc { name } }" } },
               name : _{ '@type' : "Optional", '@class' : "xsd:string" },
               shade : _{ '@type' : "Optional", '@class' : "Colour" }}),
        Meta_Data,
        [require_migration(true)]
    ),
    get_dict(schema_operations, Meta_Data, Schema_Count),
    Schema_Count > 0,
    get_dict(instance_operations, Meta_Data, 0),
    instance_snapshot(Descriptor, Before).

% The document rendering vocabulary follows the context, so after a
% context swap the same instance triples render under different names —
% snapshot equality is the wrong shape here. The preservation guarantee is
% zero instance operations plus the documents still answering to their
% immutable minted IRIs.
test(context_change_preserves_instances,
     [setup((setup_temp_store(State),
             test_document_label_descriptor(database,Descriptor),
             write_schema(preservation_schema,Descriptor)
            )),
      cleanup(teardown_temp_store(State))
     ]) :-
    with_test_transaction(
        Descriptor,
        C1,
        insert_document(C1,
                        _{ '@id' : 'Doc/1', name : "foo" },
                        _)
    ),
    findall(
        Id,
        get_document_uri(Descriptor, false, Id),
        Before_Ids),
    create_context(Descriptor, commit_info{author:"me", message:"m"}, C2),
    with_transaction(
        C2,
        replace_context_document(
            C2,
            _{ '@type' : "@context",
               '@base' : "http://a/",
               '@schema' : "http://a#"}),
        Meta_Data,
        [require_migration(true)]
    ),
    get_dict(schema_operations, Meta_Data, Schema_Count),
    Schema_Count > 0,
    get_dict(instance_operations, Meta_Data, 0),
    findall(
        Id2,
        get_document_uri(Descriptor, false, Id2),
        After_Ids),
    Before_Ids = After_Ids,
    create_context(Descriptor, commit_info{author:"me", message:"chk"}, C3),
    forall(
        member(Id, Before_Ids),
        get_document(C3, Id, _Doc)).

/* A ReplaceContext op whose context omits '@type' still writes a
 * sys:Context node — the field is already named 'context'. */
test(replace_context_accepts_bare_context_object,
     [setup((setup_temp_store(State),
             test_document_label_descriptor(database,Descriptor),
             write_schema(preservation_schema,Descriptor)
            )),
      cleanup(teardown_temp_store(State))
     ]) :-
    perform_instance_migration(
        Descriptor,
        commit_info{author:"me", message:"ctx"},
        [json{ '@type' : "ReplaceContext",
               context : _{ '@base' : "http://a/",
                            '@schema' : "http://a#" } }],
        _Result,
        []),
    create_context(Descriptor, commit_info{author:"me", message:"chk"}, C2),
    database_context_object(C2, New_Context),
    New_Context.'@base' = "http://a/".

/* RebaseIRIPrefix — the explicit destructive op: rewrites every stored
 * IRI under `from` to `to` in instance, schema and inference graphs.
 * Strings (minting prefixes, documentation) never move — a paired
 * ReplaceContext moves the minting prefixes so the new namespace
 * compresses again. */
rebase_schema('
{ "@base": "terminusdb:///data/",
  "@schema": "terminusdb:///schema#",
  "@type": "@context"}

{ "@type" : "Class",
  "@id" : "Parent",
  "p" : "xsd:string" }

{ "@type" : "Class",
  "@id" : "Child",
  "@inherits" : "Parent",
  "c" : "xsd:string" }

{ "@type" : "Class",
  "@id" : "Holder",
  "sub" : { "@type" : "Optional", "@class" : "SubDoc" },
  "shade" : { "@type" : "Optional", "@class" : "Colour" } }

{ "@type" : "Class",
  "@id" : "SubDoc",
  "@subdocument" : [],
  "@key" : { "@type" : "Lexical", "@fields" : ["v"] },
  "v" : "xsd:string" }

{ "@type" : "Enum",
  "@id" : "Colour",
  "@value" : ["red", "blue"] }

{ "@type" : "TaggedUnion",
  "@id" : "Shape",
  "circle" : "xsd:decimal",
  "sub"    : "SubDoc" }

{ "@type" : "Class",
  "@id" : "Pinned",
  "@base" : "terminusdb:///schema#pinned/" }
').

test(rebase_prefix_rewrites_schema_and_instances,
     [setup((setup_temp_store(State),
             test_document_label_descriptor(database,Descriptor),
             write_schema(rebase_schema,Descriptor)
            )),
      cleanup(teardown_temp_store(State))
     ]) :-
    with_test_transaction(
        Descriptor,
        C1,
        (   insert_document(C1,
                            _{ '@id' : 'Holder/1',
                               sub : _{ v : "x" },
                               shade : "red" },
                            _),
            insert_document(C1,
                            _{ '@id' : 'Child/1', p : "a", c : "b" },
                            _)
        )
    ),
    perform_instance_migration(
        Descriptor,
        commit_info{author:"me", message:"rebase"},
        [json{ '@type' : "RebaseIRIPrefix",
               from : "terminusdb:///schema#",
               to : "http://example.com/schema#" },
         json{ '@type' : "ReplaceContext",
               context : _{ '@type' : "@context",
                            '@base' : "terminusdb:///data/",
                            '@schema' : "http://example.com/schema#" }}],
        _Result,
        [allow_destructive_migration(true)]),

    % Schema side: class, inherits and enum member nodes now live under
    % the new namespace — nothing under the old one remains.
    once(ask(Descriptor,
        t('http://example.com/schema#Child', rdf:type, sys:'Class', schema))),
    once(ask(Descriptor,
        t('http://example.com/schema#Child', sys:inherits, 'http://example.com/schema#Parent', schema))),
    once(ask(Descriptor,
        t(_, rdf:first, 'http://example.com/schema#Colour/red', schema))),
    once(ask(Descriptor,
        t('http://example.com/schema#SubDoc/key/Lexical/v', _, _, schema))),
    % TaggedUnion member predicates and targets, and a class @base
    % minting prefix, follow the namespace too — nothing under the old
    % one remains.
    once(ask(Descriptor,
        t('http://example.com/schema#Shape', 'http://example.com/schema#sub',
          'http://example.com/schema#SubDoc', schema))),
    once(ask(Descriptor,
        t('http://example.com/schema#Pinned', sys:base,
          "http://example.com/schema#pinned/"^^xsd:string, schema))),
    \+ ask(Descriptor,
           t('terminusdb:///schema#Child', _, _, schema)),
    \+ ask(Descriptor,
           t('terminusdb:///schema#Colour/red', _, _, schema)),
    \+ ( ask(Descriptor, t(Old_Subject, _, _, schema)),
         sub_atom(Old_Subject, 0, _, _, 'terminusdb:///schema#') ),

    % Instance side: document IRIs are immutable (data prefix
    % untouched), but every schema-IRI position moved — rdf:type,
    % property predicates, the enum member object and the subdocument's
    % type reference.
    once(ask(Descriptor,
        t('terminusdb:///data/Child/1', rdf:type, 'http://example.com/schema#Child'))),
    once(ask(Descriptor,
        t('terminusdb:///data/Child/1', 'http://example.com/schema#p',
          "a"^^xsd:string))),
    once(ask(Descriptor,
        t('terminusdb:///data/Holder/1', 'http://example.com/schema#shade',
          'http://example.com/schema#Colour/red'))),
    once(ask(Descriptor,
        t('terminusdb:///data/Holder/1', 'http://example.com/schema#sub', Sub_Id))),
    once(ask(Descriptor,
        t(Sub_Id, rdf:type, 'http://example.com/schema#SubDoc'))),
    sub_atom(Sub_Id, 0, _, _, 'Holder/1/sub/'),
    \+ ask(Descriptor,
           t(_, 'terminusdb:///schema#shade', _)),
    \+ ask(Descriptor,
           t(_, _, 'terminusdb:///schema#SubDoc')),

    % Under the paired context the documents read back with compressed
    % names again.
    create_context(Descriptor, commit_info{author:"me", message:"chk"}, C2),
    get_document(C2, 'terminusdb:///data/Holder/1', Holder),
    Holder.shade = red,
    get_dict(sub, Holder, Sub),
    get_dict(v, Sub, "x"),
    once(get_schema_document(C2, 'Child', _)).

test(rebase_prefix_requires_destructive_opt_in,
     [setup((setup_temp_store(State),
             test_document_label_descriptor(database,Descriptor),
             write_schema(rebase_schema,Descriptor)
            )),
      cleanup(teardown_temp_store(State)),
      error(destructive_migration_requires_opt_in("RebaseIRIPrefix"), _)
     ]) :-
    perform_instance_migration(
        Descriptor,
        commit_info{author:"me", message:"rebase"},
        [json{ '@type' : "RebaseIRIPrefix",
               from : "terminusdb:///schema#",
               to : "http://example.com/schema#" }],
        _Result,
        []).

/* from = to is rejected in the dictionary preflight, before any triple
 * moves — the op list aborts atomically. */
test(rebase_prefix_unchanged_is_an_error,
     [setup((setup_temp_store(State),
             test_document_label_descriptor(database,Descriptor),
             write_schema(rebase_schema,Descriptor)
            )),
      cleanup(teardown_temp_store(State)),
      error(rebase_prefix_unchanged("terminusdb:///schema#"), _)
     ]) :-
    perform_instance_migration(
        Descriptor,
        commit_info{author:"me", message:"rebase"},
        [json{ '@type' : "RebaseIRIPrefix",
               from : "terminusdb:///schema#",
               to : "terminusdb:///schema#" }],
        _Result,
        [allow_destructive_migration(true)]).

rebase_prefixed_schema('
{ "@base": "terminusdb:///data/",
  "@schema": "terminusdb:///schema#",
  "myns" : "http://myns.example/",
  "@type": "@context"}

{ "@type" : "Class",
  "@id" : "myns:Widget",
  "w" : "xsd:string" }
').

/* `from` may name a declared prefix — it resolves under the context
 * before matching stored IRIs. */
test(rebase_prefix_accepts_declared_prefix,
     [setup((setup_temp_store(State),
             test_document_label_descriptor(database,Descriptor),
             write_schema(rebase_prefixed_schema,Descriptor)
            )),
      cleanup(teardown_temp_store(State))
     ]) :-
    with_test_transaction(
        Descriptor,
        C1,
        insert_document(C1,
                        _{ '@id' : 'myns:Widget/1', w : "x" },
                        _)
    ),
    perform_instance_migration(
        Descriptor,
        commit_info{author:"me", message:"rebase"},
        [json{ '@type' : "RebaseIRIPrefix",
               from : "myns:",
               to : "http://newns.example/" }],
        _Result,
        [allow_destructive_migration(true)]),

    ask(Descriptor,
        t('http://newns.example/Widget/1', rdf:type, 'http://newns.example/Widget')),
    \+ ask(Descriptor,
           t('http://myns.example/Widget/1', _, _)).

test(infer_destructive_migration,
     [setup((setup_temp_store(State),
             test_document_label_descriptor(database,Descriptor),
             write_schema(before2,Descriptor)
            )),
      cleanup(teardown_temp_store(State))
     ]) :-

    with_test_transaction(
        Descriptor,
        C1,
        (   insert_document(C1,
                            _{ '@id' : 'A/1', a : "foo" },
                            _),
            insert_document(C1,
                            _{ '@id' : 'F/1', f : 33.4 },
                            _),
            insert_document(C1,
                            _{ '@id' : 'F/2', f : 44.3 },
                            _)
        )
    ),

    create_context(Descriptor, commit_info{author:"me",
                                           message:"yes"}, Context),

    with_transaction(
        Context,
        delete_schema_document(Context, "F"),
        Meta_Data,
        [require_migration(true), allow_destructive_migration(true)]
    ),
    Meta_Data = meta_data{
                    data_versions:[],
					deletes:0,
					inserts:0,
					instance_operations:2,
					schema_operations:1,
					transaction_retry_count:0
				},
    findall(
        Doc_Id,
        get_document_uri(Descriptor, false, Doc_Id),
        Docs
    ),
    Docs = ['terminusdb:///data/A/1'],

    \+ ask(Descriptor,
           t('@schema':'F', rdf:type, sys:'Class', schema)
          ).

test(infer_class_property_weakening,
     [setup((setup_temp_store(State),
             test_document_label_descriptor(database,Descriptor),
             write_schema(before2,Descriptor)
            )),
      cleanup(teardown_temp_store(State))
     ]) :-

    create_context(Descriptor, commit_info{author:"me",
                                           message:"yes"}, C1),
    with_transaction(
        C1,
        replace_schema_document(C1,
                                _{ '@type' : "Class",
                                   '@id' : "A",
                                   a : "xsd:string",
                                   b : _{ '@type' : "Optional",
                                          '@class' : "xsd:boolean"}
                                 }),
        Meta_Data
    ),
    get_dict(schema_operations, Meta_Data, 1).

test(subsumes_oneof, []) :-
    New = [json{parameters:json{'@class':'Parameter','@type':'List'},
                receives:json{'@class':'Parameter','@type':'List'}},
           json{returns:'Returns',
                returns_multiple:json{'@class':'Returns','@type':'List'},
                yields:'Returns'}],
    Old = [json{parameters:json{'@class':'Parameter','@type':'List'},
                receives:json{'@class':'Parameter','@type':'List'}},
           json{returns:'Returns',
                returns_multiple:json{'@class':'Returns','@type':'List'},
                void:'sys:Unit',yields:'Returns'}],
    one_of_subsumed(New, Old),
    \+ one_of_subsumed(Old, New).

test(weaken_oneof, [
         error(weakening_failure(json{class:'Definition',message:"An enum was changed to include a @oneOf specification which did not subsume the original",new:[json{parameters:json{'@class':'Parameter','@type':'List'},receives:json{'@class':'Parameter','@type':'List'}},json{returns:'Returns',returns_multiple:json{'@class':'Returns','@type':'List'},yields:'Returns'}],old:[json{parameters:json{'@class':'Parameter','@type':'List'},receives:json{'@class':'Parameter','@type':'List'}},json{returns:'Returns',returns_multiple:json{'@class':'Returns','@type':'List'},void:'sys:Unit',yields:'Returns'}],reason:class_enum_value_change_not_a_weakening}), _)
     ]) :-
    Before = json{'@id':'Definition', '@inherits':'Documented', '@oneOf':[json{parameters:json{'@class':'Parameter', '@type':'List'}, receives:json{'@class':'Parameter', '@type':'List'}}, json{returns:'Returns', returns_multiple:json{'@class':'Returns', '@type':'List'}, void:'sys:Unit', yields:'Returns'}], '@type':'Class', examples:json{'@class':'xsd:string', '@dimensions':1, '@type':'Array'}, extendedSummary:json{'@class':'xsd:string', '@type':'Optional'}, index:json{'@class':'xsd:integer', '@type':'Optional'}, notes:json{'@class':'xsd:string', '@type':'Optional'}, raises:json{'@class':'Exception', '@type':'Set'}, references:json{'@class':'xsd:string', '@type':'Optional'}, section:json{'@class':'xsd:string', '@type':'Optional'}, seeAlso:json{'@class':'Definition', '@type':'Set'}, signature:json{'@class':'xsd:string', '@type':'Optional'}},
    After = json{'@id':'Definition', '@inherits':'Documented', '@oneOf':[json{parameters:json{'@class':'Parameter', '@type':'List'}, receives:json{'@class':'Parameter', '@type':'List'}}, json{returns:'Returns', returns_multiple:json{'@class':'Returns', '@type':'List'}, yields:'Returns'}], '@type':'Class', examples:json{'@class':'xsd:string', '@dimensions':1, '@type':'Array'}, extendedSummary:json{'@class':'xsd:string', '@type':'Optional'}, index:json{'@class':'xsd:integer', '@type':'Optional'}, notes:json{'@class':'xsd:string', '@type':'Optional'}, raises:json{'@class':'Exception', '@type':'Set'}, references:json{'@class':'xsd:string', '@type':'Optional'}, section:json{'@class':'xsd:string', '@type':'Optional'}, seeAlso:json{'@class':'Definition', '@type':'Set'}, signature:json{'@class':'xsd:string', '@type':'Optional'}},
    class_weakened('Definition', Before, After, supermap{}, _5762).

test(weaken_subsumed_range, []) :-
    Before = json{'@id':'A', '@type':'Class', b : 'B1'},
    After = json{'@id':'A', '@type':'Class', b : 'B2'},
    class_weakened('A', Before, After, supermap{'B1' : ['B2']}, Result),
    Result = [ upcast_class_property('A',b,'B2')].

test(double_type_weaken, []) :-
    type_weaken('B1', json{'@type':'Optional', '@class':'B2'}, supermap{'B1':['B2']}).

test(weaken_subsumed_and_optional_range, []) :-
    Before = json{'@id':'A', '@type':'Class', b : 'B1'},
    After = json{'@id':'A', '@type':'Class', b : json{'@type' : 'Optional', '@class' : 'B2'}},
    class_weakened('A', Before, After, supermap{'B1' : ['B2']}, Result),
    Result = [ upcast_class_property('A',
									 b,
									 json{ '@class':'B2',
										   '@type':'Optional'
										 })
			 ].


test(same_metadata,
     [setup((setup_temp_store(State),
             test_document_label_descriptor(database,Descriptor),
             write_schema(before2,Descriptor)
            )),
      cleanup(teardown_temp_store(State))
     ]) :-

    Term_Ops = [
        replace_class_metadata("F", _{ asdf : "fdsa" })
    ],
    migration_list_to_ast_list(Ops,Term_Ops),

    perform_instance_migration(Descriptor, commit_info{ author: "me",
                                                        message: "Fancy" },
                               Ops,
                               _Result,
                               []),

    get_schema_document(Descriptor, "F", F),
    F = json{ '@id':'F',
              '@metadata':json{asdf:"fdsa"},
              '@type':'Class',
              f:json{'@class':'xsd:float','@type':'Optional'}
            },

    create_class_dictionary(Descriptor, Dictionary),

    schema_inference_rule(
        weakening,
        Dictionary,
        Dictionary,
        Operations
    ),
    Operations = [].

test(change_a_parent,
     [setup((setup_temp_store(State),
             test_document_label_descriptor(database,Descriptor),
             write_schema(before2,Descriptor)
            )),
      cleanup(teardown_temp_store(State))
     ]) :-

    with_test_transaction(
        Descriptor,
        C1,
        (   insert_document(C1,
                            _{ '@id' : 'D/1', d : ["foo"] },
                            _),
            insert_document(C1,
                            _{ '@id' : 'D/2', d : ["bar"] },
                            _)
        )
    ),

    Term_Ops = [
        change_parents("D", ["A"], [property_default("a", "Some data")])
    ],
    migration_list_to_ast_list(Ops,Term_Ops),

    perform_instance_migration(Descriptor, commit_info{ author: "me",
                                                        message: "Fancy" },
                               Ops,
                               Result,
                               []),
    Result = metadata{
                 instance_operations:2,
				 schema_operations:1
			 },

    findall(
        DocD,
        get_document_by_type(Descriptor, "D", DocD),
        D_Docs),
    D_Docs = [ json{ '@id':'D/1',
					 '@type':'D',
					 a:"Some data",
					 d:["foo"]
				   },
			   json{ '@id':'D/2',
					 '@type':'D',
					 a:"Some data",
					 d:["bar"]
				   }
			 ].

test(change_a_parent_with_optional,
     [setup((setup_temp_store(State),
             test_document_label_descriptor(database,Descriptor),
             write_schema(before2,Descriptor)
            )),
      cleanup(teardown_temp_store(State))
     ]) :-

    with_test_transaction(
        Descriptor,
        C1,
        (   insert_document(C1,
                            _{ '@id' : 'C/1', c : "foo" },
                            _),
            insert_document(C1,
                            _{ '@id' : 'C/2', c : "bar" },
                            _)
        )
    ),

    Term_Ops = [
        change_parents("C", ["F"], [])
    ],
    migration_list_to_ast_list(Ops,Term_Ops),

    perform_instance_migration(Descriptor, commit_info{ author: "me",
                                                        message: "Fancy" },
                               Ops,
                               Result,
                               []),
    Result = metadata{
                 instance_operations:0,
				 schema_operations:1
			 },

    findall(
        DocC,
        get_document_by_type(Descriptor, "C", DocC),
        C_Docs),
    C_Docs = [ json{ '@id':'C/1',
					 '@type':'C',
					 c:"foo"
				   },
			   json{ '@id':'C/2',
					 '@type':'C',
					 c:"bar"
				   }
			 ].

test(change_a_parent_with_unused_default,
     [setup((setup_temp_store(State),
             test_document_label_descriptor(database,Descriptor),
             write_schema(before2,Descriptor)
            )),
      cleanup(teardown_temp_store(State)),
      error(unused_property_default('C',d), _)
     ]) :-

    with_test_transaction(
        Descriptor,
        C1,
        (   insert_document(C1,
                            _{ '@id' : 'C/1', c : "foo" },
                            _),
            insert_document(C1,
                            _{ '@id' : 'C/2', c : "bar" },
                            _)
        )
    ),

    Term_Ops = [
        change_parents("C", ["F"], [property_default("d", "foo")])
    ],
    migration_list_to_ast_list(Ops,Term_Ops),

    perform_instance_migration(Descriptor, commit_info{ author: "me",
                                                        message: "Fancy" },
                               Ops,
                               _Result,
                               []).

test(change_a_parent_with_default_for_existing_property,
     [setup((setup_temp_store(State),
             test_document_label_descriptor(database,Descriptor),
             write_schema(before2,Descriptor)
            )),
      cleanup(teardown_temp_store(State)),
      error(unused_property_default('C',c), _)
     ]) :-

    with_test_transaction(
        Descriptor,
        C1,
        (   insert_document(C1,
                            _{ '@id' : 'C/1', c : "foo" },
                            _),
            insert_document(C1,
                            _{ '@id' : 'C/2', c : "bar" },
                            _)
        )
    ),

    Term_Ops = [
        change_parents("C", ["F"], [property_default("c", "baz")])
    ],
    migration_list_to_ast_list(Ops,Term_Ops),

    perform_instance_migration(Descriptor, commit_info{ author: "me",
                                                        message: "Fancy" },
                               Ops,
                               _Result,
                               []).

test(move_class_property,
     [setup((setup_temp_store(State),
             test_document_label_descriptor(database,Descriptor),
             write_schema(before2,Descriptor)
            )),
      cleanup(teardown_temp_store(State))
     ]) :-

    Term_Ops = [
        move_class_property("A", "a", "b")
    ],
    migration_list_to_ast_list(Ops,Term_Ops),

    perform_instance_migration(Descriptor, commit_info{ author: "me",
                                                        message: "Fancy" },
                               Ops,
                               _Result,
                               []).

before3('
{ "@base": "terminusdb:///data/",
  "@schema": "terminusdb:///schema#",
  "@type": "@context"}

{ "@type" : "Class",
  "@id" : "A",
  "a" : "xsd:string" }

{ "@type" : "Class",
  "@id" : "B",
  "a" : "xsd:string" }

{ "@type" : "Class",
  "@id" : "Sub",
  "@inherits" : ["A", "B"] }
').

test(move_class_property_inheritance_conflict,
     [setup((setup_temp_store(State),
             test_document_label_descriptor(database,Descriptor),
             write_schema(before3,Descriptor)
            )),
      cleanup(teardown_temp_store(State)),
      error(immovable_property(a,'Sub'), _)
     ]) :-

    Term_Ops = [
        move_class_property("B", "a", "b")
    ],
    migration_list_to_ast_list(Ops,Term_Ops),

    perform_instance_migration(Descriptor, commit_info{ author: "me",
                                                        message: "Fancy" },
                               Ops,
                               _,
                               []).

before4('
{ "@base": "terminusdb:///data/",
  "@schema": "terminusdb:///schema#",
  "@type": "@context"}

{ "@type" : "Class",
  "@id" : "A",
  "a" : "xsd:string" }

{ "@type" : "Class",
  "@id" : "B",
  "@inherits" : "A" }
').

test(move_class_property_inheritance_no_conflict,
     [setup((setup_temp_store(State),
             test_document_label_descriptor(database,Descriptor),
             write_schema(before4,Descriptor)
            )),
      cleanup(teardown_temp_store(State))
     ]) :-

    with_test_transaction(
        Descriptor,
        C1,
        (   insert_document(C1,
                            _{ '@type' : "A", '@id' : 'A/1', a : "foo" },
                            _),
            insert_document(C1,
                            _{ '@type' : "B", '@id' : 'B/2', a : "bar" },
                            _)
        )
    ),


    Term_Ops = [
        move_class_property("A", "a", "b")
    ],
    migration_list_to_ast_list(Ops,Term_Ops),

    perform_instance_migration(Descriptor, commit_info{ author: "me",
                                                        message: "Fancy" },
                               Ops,
                               Result,
                               []),

    Result = metadata{ instance_operations:2,
					   schema_operations:1
					 },

    findall(
        DocA,
        get_document_by_type(Descriptor, "A", DocA),
        A_Docs),

    A_Docs = [ json{ '@id':'A/1',
					 '@type':'A',
					 b:"foo"
				   },
			   json{ '@id':'B/2',
					 '@type':'B',
					 b:"bar"
				   }
			 ].


test(move_class_property_which_doesnt_exist,
     [setup((setup_temp_store(State),
             test_document_label_descriptor(database,Descriptor),
             write_schema(before4,Descriptor)
            )),
      cleanup(teardown_temp_store(State))
     ]) :-

    Term_Ops = [
        move_class_property("A", "b", "c")
    ],
    migration_list_to_ast_list(Ops,Term_Ops),

    catch(
        (   perform_instance_migration(Descriptor, commit_info{ author: "me",
                                                                message: "Fancy" },
                                       Ops,
                                       _,
                                       []),
            fail
        ),
        error(Error, _Ctx),
        (
            Error = schema_operation_failed(MoveClassProperty, json{'@context':_{'@base':"terminusdb:///data/",'@schema':"terminusdb:///schema#",'@type':'Context'},
                     'A':json{'@id':'A','@type':'Class',a:'xsd:string'},
                     'B':json{'@id':'B','@inherits':'A','@type':'Class'}}),
            atom_json_dict(MoveClassProperty, Dict, [as(json)]),
            Dict = _{'@type':"MoveClassProperty", class:"A", from:"b", to:"c"}
        )
    ).

before_inheriting_child('
{ "@base": "terminusdb:///data/",
  "@schema": "terminusdb:///schema#",
  "@type": "@context"}

{ "@type" : "Class",
  "@id" : "A",
  "@abstract" : [] }

{ "@type" : "Class",
  "@id" : "B",
  "@inherits" : "A",
  "b" : "xsd:string" }
').

test(move_class_property_on_inheriting_class,
     [setup((setup_temp_store(State),
             test_document_label_descriptor(database,Descriptor),
             write_schema(before_inheriting_child,Descriptor)
            )),
      cleanup(teardown_temp_store(State))
     ]) :-

    with_test_transaction(
        Descriptor,
        C1,
        insert_document(C1,
                        _{ '@type' : "B", '@id' : 'B/1', b : "hello" },
                        _)
    ),

    Term_Ops = [
        move_class_property("B", "b", "z")
    ],
    migration_list_to_ast_list(Ops,Term_Ops),

    perform_instance_migration(Descriptor, commit_info{ author: "me",
                                                        message: "Fancy" },
                               Ops,
                               Result,
                               []),

    Result = metadata{ instance_operations:1,
                       schema_operations:1
                     },

    findall(
        Doc,
        get_document_by_type(Descriptor, "B", Doc),
        B_Docs),

    B_Docs = [ json{ '@id':'B/1',
                     '@type':'B',
                     z:"hello"
                   }
             ].

test(create_class_property_on_inheriting_class,
     [setup((setup_temp_store(State),
             test_document_label_descriptor(database,Descriptor),
             write_schema(before_inheriting_child,Descriptor)
            )),
      cleanup(teardown_temp_store(State))
     ]) :-

    Term_Ops = [
        create_class_property("B", "c", _{ '@type' : "Optional", '@class' : "xsd:string"})
    ],
    migration_list_to_ast_list(Ops,Term_Ops),

    perform_instance_migration(Descriptor, commit_info{ author: "me",
                                                        message: "Fancy" },
                               Ops,
                               Result,
                               []),

    Result = metadata{ instance_operations:0,
                       schema_operations:1
                     }.

test(change_key,
     [setup((setup_temp_store(State),
             test_document_label_descriptor(database,Descriptor),
             write_schema(before4,Descriptor)
            )),
      cleanup(teardown_temp_store(State))
     ]) :-

    with_test_transaction(
        Descriptor,
        C1,
        (   insert_document(C1,
                            _{ '@type' : "A", '@id' : 'A/1', a : "foo" },
                            _),
            insert_document(C1,
                            _{ '@type' : "B", '@id' : 'B/2', a : "bar" },
                            _)
        )
    ),

    Term_Ops = [
        change_key("B", "Lexical", ["a"])
    ],
    migration_list_to_ast_list(Ops,Term_Ops),

    perform_instance_migration(Descriptor, commit_info{ author: "me",
                                                        message: "Fancy" },
                               Ops,
                               Results,
                               []),

    Results = metadata{instance_operations:1,schema_operations:1},

    findall(
        DocA,
        get_document_by_type(Descriptor, "A", DocA),
        A_Docs),

    A_Docs = [ json{ '@id':'A/1',
					 '@type':'A',
					 a:"foo"
				   },
			   json{ '@id':'B/bar',
					 '@type':'B',
					 a:"bar"
				   }
			 ].


before5('
{ "@base": "terminusdb:///data/",
  "@schema": "terminusdb:///schema#",
  "@type": "@context"}

{ "@type" : "Class",
  "@id" : "A",
  "a" : "xsd:string" }

{ "@type" : "Class",
  "@id" : "B",
  "b" : "xsd:string" }

{ "@type" : "Class",
  "@id" : "C",
  "@abstract" : [],
  "c" : "xsd:string" }

{ "@type" : "Class",
  "@id" : "D",
  "@unfoldable" : [],
  "d" : "xsd:string" }
').

test(abstract,
     [setup((setup_temp_store(State),
             test_document_label_descriptor(database,Descriptor),
             write_schema(before4,Descriptor)
            )),
      cleanup(teardown_temp_store(State))
     ]) :-

    with_test_transaction(
        Descriptor,
        C1,
        (   insert_document(C1,
                            _{ '@type' : "A", '@id' : 'A/2', a : "bar" },
                            _)
        )
    ),

    Term_Ops = [
        abstract("A")
    ],
    migration_list_to_ast_list(Ops,Term_Ops),

    perform_instance_migration(Descriptor, commit_info{ author: "me",
                                                        message: "Fancy" },
                               Ops,
                               Results,
                               []),

    Results = metadata{instance_operations:1,schema_operations:1},

    findall(
        DocA,
        get_document_by_type(Descriptor, "A", DocA),
        A_Docs),
    A_Docs = [],
    get_schema_document(Descriptor, "A", Document),

    Document = json{ '@abstract':[],
				    '@id':'A',
				    '@type':'Class',
                     a : 'xsd:string'
				  }.

test(unfoldable,
     [setup((setup_temp_store(State),
             test_document_label_descriptor(database,Descriptor),
             write_schema(before5,Descriptor)
            )),
      cleanup(teardown_temp_store(State))
     ]) :-

    with_test_transaction(
        Descriptor,
        C1,
        (   insert_document(C1,
                            _{ '@type' : "B", '@id' : 'B/2', b : "bar" },
                            _)
        )
    ),

    Term_Ops = [
        unfoldable("B")
    ],
    migration_list_to_ast_list(Ops,Term_Ops),

    perform_instance_migration(Descriptor, commit_info{ author: "me",
                                                        message: "Fancy" },
                               Ops,
                               Results,
                               []),

    Results = metadata{instance_operations:0,schema_operations:1},

    findall(
        DocB,
        get_document_by_type(Descriptor, "B", DocB),
        B_Docs),

    B_Docs = [json{'@id':'B/2','@type':'B',b:"bar"}],
    get_schema_document(Descriptor, "B", Document),

    Document = json{ '@id':'B',
					 '@type':'Class',
					 '@unfoldable':[],
					 b:'xsd:string'
				   }.

test(not_abstract,
     [setup((setup_temp_store(State),
             test_document_label_descriptor(database,Descriptor),
             write_schema(before5,Descriptor)
            )),
      cleanup(teardown_temp_store(State))
     ]) :-

    Term_Ops = [
        not_abstract("C")
    ],
    migration_list_to_ast_list(Ops,Term_Ops),

    perform_instance_migration(Descriptor, commit_info{ author: "me",
                                                        message: "Fancy" },
                               Ops,
                               Results,
                               []),


    Results = metadata{instance_operations:0,schema_operations:1},

    findall(
        DocC,
        get_document_by_type(Descriptor, "C", DocC),
        C_Docs),

    C_Docs = [],
    get_schema_document(Descriptor, "C", Document),

    Document = json{
                   '@id':'C',
				   '@type':'Class',
                   c : 'xsd:string'
			   }.

test(not_unfoldable,
     [setup((setup_temp_store(State),
             test_document_label_descriptor(database,Descriptor),
             write_schema(before5,Descriptor)
            )),
      cleanup(teardown_temp_store(State))
     ]) :-

    with_test_transaction(
        Descriptor,
        C1,
        (   insert_document(C1,
                            _{ '@type' : "D", '@id' : 'D/2', d : "bar" },
                            _)
        )
    ),

    Term_Ops = [
        not_unfoldable("D")
    ],
    migration_list_to_ast_list(Ops,Term_Ops),

    perform_instance_migration(Descriptor, commit_info{ author: "me",
                                                        message: "Fancy" },
                               Ops,
                               Results,
                               []),

    Results = metadata{instance_operations:0,schema_operations:1},

    findall(
        DocD,
        get_document_by_type(Descriptor, "D", DocD),
        D_Docs),

    D_Docs = [_{ '@type' : 'D', '@id' : 'D/2', d : "bar" }],
    get_schema_document(Descriptor, "D", Document),

    Document = json{'@id':'D',
				    '@type':'Class',
                    d : 'xsd:string'
				   }.

test(class_weakened_metadata, []) :-
    Before = json{'@id':'terminusdb:///schema#A', '@type':'Class', 'terminusdb:///schema#a':'xsd:string'},
    After = json{'@id':'terminusdb:///schema#A', '@metadata':json{embeddings:json{}}, '@type':'Class', 'terminusdb:///schema#a':'xsd:string'},
    class_weakened('terminusdb:///schema#A', Before, After, supermap{'@context':[], 'terminusdb:///schema#A':[]}, Ops),
    Ops = [ replace_class_metadata('terminusdb:///schema#A',
								   json{ embeddings:json{}
									   })
		  ].

test(metadata_schema_inference_rule,
     []) :-
    Before = json{'@context':_{'@base':"http://somewhere.for.now/document/",
                               '@schema':"http://somewhere.for.now/schema#",
                               '@type':'Context'},
                  'http://somewhere.for.now/schema#A':json{'@id':'http://somewhere.for.now/schema#A',
                           '@type':'Class',
                           'http://somewhere.for.now/schema#a':'xsd:string'}},
    After = json{'@context':_{'@base':"http://somewhere.for.now/document/",
                              '@schema':"http://somewhere.for.now/schema#",
                              '@type':'Context'},
                 'http://somewhere.for.now/schema#A':json{'@id':'http://somewhere.for.now/schema#A',
                          '@metadata':json{embeddings:json{}},
                          '@type':'Class',
                          'http://somewhere.for.now/schema#a':'xsd:string'}},
    schema_inference_rule(weakening, Before, After, Operations),
    Operations = [ replace_class_metadata('http://somewhere.for.now/schema#A',
								          json{ embeddings:json{}
									          })
		         ].

test(metadata_weakening_inference,
     [setup((setup_temp_store(State),
             create_db_without_schema(admin, metadata)
            )),
      cleanup(teardown_temp_store(State))
     ]) :-
    resolve_absolute_string_descriptor("admin/metadata", Descriptor),

    with_test_transaction(
        Descriptor,
        C1,
        (   insert_schema_document(C1,
                                    _{ '@type' : "Class",
                                       '@id' : "A",
                                       'a' : "xsd:string"})
        )
    ),

    with_test_transaction(
        Descriptor,
        C2,
        (   insert_document(C2,
                            _{ '@type' : "A", '@id' : 'A/1', a : "asdf" },
                            _)
        )
    ),

    with_test_transaction(
        Descriptor,
        C3,
        (   replace_schema_document(C3,
                                    _{ '@type' : "Class",
                                       '@id' : "A",
                                       'a' : "xsd:string",
                                       '@metadata' : _{ 'embeddings' : _{ } }})
        )
    ),

    Repo = (Descriptor.repository_descriptor),
    branch_head_commit(Repo, "main", Commit_Uri),
    commit_id_uri(Repo, Commit_Id, Commit_Uri),
    schema_change_for_commit(Repo, Commit_Id, Change),
    Change = migration([ json{ '@type':"ReplaceClassMetadata",
		                       class:"A",
		                       metadata:json{embeddings:json{}}
		}
	  ]).

test(documentation_weakening_inference,
     [setup((setup_temp_store(State),
             create_db_without_schema(admin, metadata)
            )),
      cleanup(teardown_temp_store(State))
     ]) :-
    resolve_absolute_string_descriptor("admin/metadata", Descriptor),

    with_test_transaction(
        Descriptor,
        C1,
        (   insert_schema_document(C1,
                                    _{ '@type' : "Class",
                                       '@id' : "A",
                                       'a' : "xsd:string"})
        )
    ),

    with_test_transaction(
        Descriptor,
        C2,
        (   insert_document(C2,
                            _{ '@type' : "A", '@id' : 'A/1', a : "asdf" },
                            _)
        )
    ),

    with_test_transaction(
        Descriptor,
        C3,
        (   replace_schema_document(C3,
                                    _{ '@type' : "Class",
                                       '@id' : "A",
                                       '@documentation' :
                                       _{ '@label': "Le A",
                                          '@comment' : "An A.",
                                          '@properties' : _{ a : "Of course it has an a" }
                                        },
                                       'a' : "xsd:string",
                                       '@metadata' : _{ some : _{ garbage: "fo you" }}})
        )
    ),

    Repo = (Descriptor.repository_descriptor),
    branch_head_commit(Repo, "main", Commit_Uri),
    commit_id_uri(Repo, Commit_Id, Commit_Uri),
    schema_change_for_commit(Repo, Commit_Id, Change),
    Change = migration([ json{ '@type':"ReplaceClassDocumentation",
							   class:"A",
							   documentation:json{ '@comment':"An A.",
											     '@label':"Le A",
											     '@properties':json{ a:"Of course it has an a"
													               }
											   }
							 },
						 json{ '@type':"ReplaceClassMetadata",
							   class:"A",
							   metadata:json{ some:json{ garbage:"fo you"
												       }
										    }
							 }
					   ]).

change_key_subdoc_schema('
{ "@base": "terminusdb:///data/",
  "@schema": "terminusdb:///schema#",
  "@type": "@context"}

{ "@type" : "Class",
  "@id" : "Parent",
  "name" : "xsd:string",
  "child" : "Child" }

{ "@type" : "Class",
  "@id" : "Child",
  "@subdocument" : [],
  "@key" : { "@type" : "Random" },
  "value" : "xsd:string" }
').

test(change_key_random_to_random_preserves_top_level_id,
     [setup((setup_temp_store(State),
             test_document_label_descriptor(database,Descriptor),
             write_schema(change_key_subdoc_schema,Descriptor)
            )),
      cleanup(teardown_temp_store(State))
     ]) :-

    with_test_transaction(
        Descriptor,
        C1,
        insert_document(C1,
                        _{ '@type' : "Parent",
                           name : "alice",
                           child : _{ '@type' : "Child",
                                      value : "hello" }},
                        _)
    ),

    findall(Doc, get_document_by_type(Descriptor, "Parent", Doc), [Before_Doc]),
    get_dict('@id', Before_Doc, Before_Id),

    Term_Ops = [
        change_key("Parent", "Random", [])
    ],
    migration_list_to_ast_list(Ops, Term_Ops),

    perform_instance_migration(Descriptor, commit_info{ author: "me",
                                                        message: "Random to Random" },
                               Ops,
                               _Results,
                               []),

    findall(Doc2, get_document_by_type(Descriptor, "Parent", Doc2), [After_Doc]),
    get_dict('@id', After_Doc, After_Id),

    % Top-level ID must be preserved for same-strategy change_key
    Before_Id = After_Id,

    % Data must be intact
    get_dict(name, After_Doc, "alice"),
    get_dict(child, After_Doc, After_Child),
    get_dict(value, After_Child, "hello").

test(change_key_random_to_lexical_regenerates_all_ids,
     [setup((setup_temp_store(State),
             test_document_label_descriptor(database,Descriptor),
             write_schema(change_key_subdoc_schema,Descriptor)
            )),
      cleanup(teardown_temp_store(State))
     ]) :-

    with_test_transaction(
        Descriptor,
        C1,
        insert_document(C1,
                        _{ '@type' : "Parent",
                           name : "bob",
                           child : _{ '@type' : "Child",
                                      value : "world" }},
                        _)
    ),

    findall(Doc, get_document_by_type(Descriptor, "Parent", Doc), [Before_Doc]),
    get_dict('@id', Before_Doc, Before_Id),

    Term_Ops = [
        change_key("Parent", "Lexical", ["name"])
    ],
    migration_list_to_ast_list(Ops, Term_Ops),

    perform_instance_migration(Descriptor, commit_info{ author: "me",
                                                        message: "Random to Lexical" },
                               Ops,
                               _Results,
                               []),

    findall(Doc2, get_document_by_type(Descriptor, "Parent", Doc2), [After_Doc]),
    get_dict('@id', After_Doc, After_Id),

    % Different strategy: top-level ID must change to lexical-based
    Before_Id \= After_Id,
    After_Id = 'Parent/bob',

    % Data must be intact
    get_dict(name, After_Doc, "bob"),
    get_dict(child, After_Doc, After_Child),
    get_dict(value, After_Child, "world").

test(change_key_random_to_random_preserves_conforming_subdoc_ids,
     [setup((setup_temp_store(State),
             test_document_label_descriptor(database,Descriptor),
             write_schema(change_key_subdoc_schema,Descriptor)
            )),
      cleanup(teardown_temp_store(State))
     ]) :-

    with_test_transaction(
        Descriptor,
        C1,
        insert_document(C1,
                        _{ '@type' : "Parent",
                           name : "carol",
                           child : _{ '@type' : "Child",
                                      value : "test" }},
                        _)
    ),

    findall(Doc, get_document_by_type(Descriptor, "Parent", Doc), [Before_Doc]),
    get_dict(child, Before_Doc, Before_Child),
    get_dict('@id', Before_Child, Before_Child_Id),

    Term_Ops = [
        change_key("Parent", "Random", [])
    ],
    migration_list_to_ast_list(Ops, Term_Ops),

    perform_instance_migration(Descriptor, commit_info{ author: "me",
                                                        message: "Random to Random" },
                               Ops,
                               _Results,
                               []),

    findall(Doc2, get_document_by_type(Descriptor, "Parent", Doc2), [After_Doc]),
    get_dict(child, After_Doc, After_Child),
    get_dict('@id', After_Child, After_Child_Id),

    % Conforming subdocument IDs must be preserved
    Before_Child_Id = After_Child_Id.

test(change_key_fixes_nonconforming_subdoc_id,
     [setup((setup_temp_store(State),
             test_document_label_descriptor(database,Descriptor),
             write_schema(change_key_subdoc_schema,Descriptor)
            )),
      cleanup(teardown_temp_store(State))
     ]) :-

    % Step 1: Insert a conforming document
    with_test_transaction(
        Descriptor,
        C1,
        insert_document(C1,
                        _{ '@type' : "Parent",
                           name : "dave",
                           child : _{ '@type' : "Child",
                                      value : "original" }},
                        _)
    ),

    % Step 2: Get the document and note IDs
    findall(Doc, get_document_by_type(Descriptor, "Parent", Doc), [Before_Doc]),
    get_dict('@id', Before_Doc, Parent_Id_Str),
    get_dict(child, Before_Doc, Before_Child),
    get_dict('@id', Before_Child, Old_Child_Id_Str),

    % Convert compressed ID strings to atoms so WOQL resolve expands them with @base
    atom_string(Parent_Id_Atom, Parent_Id_Str),
    atom_string(Old_Child_Id_Atom, Old_Child_Id_Str),

    % Step 3: Make DB schemaless to allow non-conforming data
    with_test_transaction(
        Descriptor,
        C2,
        ask(C2, insert('terminusdb://data/Schema', rdf:type, rdf:nil, "schema"))
    ),

    % Step 4: Create non-conforming child URI (wrong prefix, simulates imported data)
    Bad_Child_Id = 'terminusdb:///data/wrong_base/Child/abc123',

    % Rename child subdoc URI to non-conforming via triple manipulation
    with_test_transaction(
        Descriptor,
        C3,
        (   forall(
                ask(C3, t(Old_Child_Id_Atom, P1, O1)),
                ask(C3, (delete(Old_Child_Id_Atom, P1, O1),
                         insert(Bad_Child_Id, P1, O1)))
            ),
            forall(
                ask(C3, t(Parent_Id_Atom, P2, Old_Child_Id_Atom)),
                ask(C3, (delete(Parent_Id_Atom, P2, Old_Child_Id_Atom),
                         insert(Parent_Id_Atom, P2, Bad_Child_Id)))
            )
        )
    ),

    % Step 5: Drop schemaless mode
    with_test_transaction(
        Descriptor,
        C4,
        ask(C4, delete('terminusdb://data/Schema', rdf:type, rdf:nil, "schema"))
    ),

    % Verify non-conforming data is in place
    findall(Doc2, get_document_by_type(Descriptor, "Parent", Doc2), [Mid_Doc]),
    get_dict(child, Mid_Doc, Mid_Child),
    get_dict('@id', Mid_Child, Mid_Child_Id),

    % Step 6: Run change_key Random->Random migration to fix non-conforming IDs
    Term_Ops = [
        change_key("Parent", "Random", [])
    ],
    migration_list_to_ast_list(Ops, Term_Ops),

    perform_instance_migration(Descriptor, commit_info{ author: "me",
                                                        message: "Fix non-conforming IDs" },
                               Ops,
                               _Results,
                               []),

    % Step 7: Verify the fix
    findall(Doc3, get_document_by_type(Descriptor, "Parent", Doc3), [After_Doc]),
    get_dict('@id', After_Doc, After_Parent_Id),
    % Parent ID must be preserved (same-strategy)
    Parent_Id_Str = After_Parent_Id,
    % Child subdoc ID must have changed from non-conforming to a new conforming one
    get_dict(child, After_Doc, After_Child),
    get_dict('@id', After_Child, After_Child_Id),
    After_Child_Id \= Mid_Child_Id,
    % Data must be intact
    get_dict(name, After_Doc, "dave"),
    get_dict(value, After_Child, "original").

before_cast_qname('
{ "@base": "terminusdb:///data/",
  "@schema": "terminusdb:///schema#",
  "iso4217": "http://www.xbrl.org/2003/iso4217",
  "@type": "@context"}

{ "@type" : "Class",
  "@id" : "UR",
  "@key" : { "@type" : "Random" },
  "u" : "xsd:anyURI" }

{ "@type" : "Class",
  "@id" : "DT",
  "@key" : { "@type" : "Random" },
  "d" : "xsd:date" }

{ "@type" : "Class",
  "@id" : "DTC",
  "@key" : { "@type" : "Random" },
  "t" : "xsd:dateTime" }

{ "@type" : "Class",
  "@id" : "IV",
  "@key" : { "@type" : "Random" },
  "i" : "xdd:dateTimeInterval" }

').

% An anyURI value decomposes through the database's own prefix map: the
% longest bound expansion becomes the (S)QName namespace, the rest the
% localname. The cast writes Clark {ns}local; rendering contracts back to
% the bound prefix.
test(cast_anyuri_to_sqname_uses_db_prefixes,
     [setup((setup_temp_store(State),
             test_document_label_descriptor(database,Descriptor),
             write_schema(before_cast_qname,Descriptor)
            )),
      cleanup(teardown_temp_store(State))
     ]) :-

    with_test_transaction(
        Descriptor,
        C1,
        (   insert_document(C1, _{ '@id' : 'UR/1', u : "http://www.xbrl.org/2003/iso4217EUR" }, _),
            insert_document(C1, _{ '@id' : 'UR/2', u : "iso4217:CHF" }, _)
        )),

    Term_Ops = [
        cast_class_property("UR", "u", "xbrl:SQName", error)
    ],
    migration_list_to_ast_list(Ops, Term_Ops),

    perform_instance_migration(Descriptor, commit_info{ author: "me",
                                                        message: "cast" },
                               Ops, _Result, []),

    get_document(Descriptor, 'UR/1', Doc1),
    get_dict(u, Doc1, "iso4217:EUR"),
    get_document(Descriptor, 'UR/2', Doc2),
    get_dict(u, Doc2, "iso4217:CHF").

% Same decomposition into xsd:QName — requires an NCName localname.
test(cast_anyuri_to_qname_uses_db_prefixes,
     [setup((setup_temp_store(State),
             test_document_label_descriptor(database,Descriptor),
             write_schema(before_cast_qname,Descriptor)
            )),
      cleanup(teardown_temp_store(State))
     ]) :-

    with_test_transaction(
        Descriptor,
        C1,
        insert_document(C1, _{ '@id' : 'UR/1', u : "http://www.xbrl.org/2003/iso4217EUR" }, _)),

    Term_Ops = [
        cast_class_property("UR", "u", "xsd:QName", error)
    ],
    migration_list_to_ast_list(Ops, Term_Ops),

    perform_instance_migration(Descriptor, commit_info{ author: "me",
                                                        message: "cast" },
                               Ops, _Result, []),

    get_document(Descriptor, 'UR/1', Doc),
    get_dict(u, Doc, "iso4217:EUR").

% A namespace the database does not bind cannot be decomposed — the cast
% fails rather than guessing a boundary.
test(cast_anyuri_to_sqname_unbound_namespace_fails,
     [setup((setup_temp_store(State),
             test_document_label_descriptor(database,Descriptor),
             write_schema(before_cast_qname,Descriptor)
            )),
      cleanup(teardown_temp_store(State)),
      error(bad_cast_in_schema_migration("UR","u",_,"xbrl:SQName"),_)
     ]) :-

    with_test_transaction(
        Descriptor,
        C1,
        insert_document(C1, _{ '@id' : 'UR/1', u : "https://unbound.example/x#foo" }, _)),

    Term_Ops = [
        cast_class_property("UR", "u", "xbrl:SQName", error)
    ],
    migration_list_to_ast_list(Ops, Term_Ops),

    perform_instance_migration(Descriptor, commit_info{ author: "me",
                                                        message: "cast" },
                               Ops, _Result, []).

% A date folds into the [midnight, next midnight) interval that covers it.
test(cast_date_to_datetimeinterval,
     [setup((setup_temp_store(State),
             test_document_label_descriptor(database,Descriptor),
             write_schema(before_cast_qname,Descriptor)
            )),
      cleanup(teardown_temp_store(State))
     ]) :-

    with_test_transaction(
        Descriptor,
        C1,
        insert_document(C1, _{ '@id' : 'DT/1', d : "2020-01-15" }, _)),

    Term_Ops = [
        cast_class_property("DT", "d", "xdd:dateTimeInterval", error)
    ],
    migration_list_to_ast_list(Ops, Term_Ops),

    perform_instance_migration(Descriptor, commit_info{ author: "me",
                                                        message: "cast" },
                               Ops, _Result, []),

    get_document(Descriptor, 'DT/1', Doc),
    get_dict(d, Doc, "2020-01-15T00:00:00Z/2020-01-16T00:00:00Z").

% A dateTime becomes the zero-length point interval [T, T).
test(cast_datetime_to_datetimeinterval,
     [setup((setup_temp_store(State),
             test_document_label_descriptor(database,Descriptor),
             write_schema(before_cast_qname,Descriptor)
            )),
      cleanup(teardown_temp_store(State))
     ]) :-

    with_test_transaction(
        Descriptor,
        C1,
        insert_document(C1, _{ '@id' : 'DTC/1', t : "2020-01-15T12:30:45Z" }, _)),

    Term_Ops = [
        cast_class_property("DTC", "t", "xdd:dateTimeInterval", error)
    ],
    migration_list_to_ast_list(Ops, Term_Ops),

    perform_instance_migration(Descriptor, commit_info{ author: "me",
                                                        message: "cast" },
                               Ops, _Result, []),

    get_document(Descriptor, 'DTC/1', Doc),
    get_dict(t, Doc, "2020-01-15T12:30:45Z/2020-01-15T12:30:45Z").

% Only a zero-length interval names an instant on the way back.
test(cast_datetimeinterval_point_to_datetime,
     [setup((setup_temp_store(State),
             test_document_label_descriptor(database,Descriptor),
             write_schema(before_cast_qname,Descriptor)
            )),
      cleanup(teardown_temp_store(State))
     ]) :-

    with_test_transaction(
        Descriptor,
        C1,
        insert_document(C1, _{ '@id' : 'IV/1', i : "2020-01-15T12:30:45Z/2020-01-15T12:30:45Z" }, _)),

    Term_Ops = [
        cast_class_property("IV", "i", "xsd:dateTime", error)
    ],
    migration_list_to_ast_list(Ops, Term_Ops),

    perform_instance_migration(Descriptor, commit_info{ author: "me",
                                                        message: "cast" },
                               Ops, _Result, []),

    get_document(Descriptor, 'IV/1', Doc),
    get_dict(i, Doc, "2020-01-15T12:30:45Z").

test(cast_datetimeinterval_nonzero_to_datetime_fails,
     [setup((setup_temp_store(State),
             test_document_label_descriptor(database,Descriptor),
             write_schema(before_cast_qname,Descriptor)
            )),
      cleanup(teardown_temp_store(State)),
      error(bad_cast_in_schema_migration("IV","i",_,"xsd:dateTime"),_)
     ]) :-

    with_test_transaction(
        Descriptor,
        C1,
        insert_document(C1, _{ '@id' : 'IV/1', i : "2020-01-15T00:00:00Z/2020-01-16T00:00:00Z" }, _)),

    Term_Ops = [
        cast_class_property("IV", "i", "xsd:dateTime", error)
    ],
    migration_list_to_ast_list(Ops, Term_Ops),

    perform_instance_migration(Descriptor, commit_info{ author: "me",
                                                        message: "cast" },
                               Ops, _Result, []).

:- end_tests(migration).
