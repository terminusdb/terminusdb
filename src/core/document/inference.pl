:- module('document/inference', [
              infer_type/4,
              infer_type/5,
              infer_type/6,
              infer_type/7,
              escape_at_prefixed_keys/2,
              check_type/6
          ]).

:- use_module(library(plunit)).
:- use_module(library(lists)).
:- use_module(library(yall)).
:- use_module(library(apply)).
:- use_module(library(dicts)).
:- use_module(library(assoc)).

:- use_module(core(transaction)).
:- use_module(core(query)).
:- use_module(core('document/schema')).
:- use_module(core('document/json')).
:- use_module(core(util)).
:- use_module(core(util/syntax)).
:- use_module(core(triple)).

% Helper to recursively escape @-prefixed keys in dictionaries (for sys:JSON storage)
% Escapes by adding an extra @ sign: @id → @@id, @type → @@type, @context → @@context, etc.
escape_at_prefixed_keys(Value, EscapedValue) :-
    is_dict(Value),
    !,
    dict_pairs(Value, Tag, Pairs),
    maplist([Key-Val, EscapedKey-EscapedVal]>>(
        (   atom_string(Key, KeyStr),
            sub_string(KeyStr, 0, 1, _, "@")
        ->  atom_concat('@', Key, EscapedKey)
        ;   EscapedKey = Key
        ),
        % Recursively escape nested values
        escape_at_prefixed_keys(Val, EscapedVal)
    ), Pairs, EscapedPairs),
    dict_pairs(EscapedValue, Tag, EscapedPairs).
escape_at_prefixed_keys(Value, EscapedValue) :-
    is_list(Value),
    !,
    maplist(escape_at_prefixed_keys, Value, EscapedValue).
escape_at_prefixed_keys(Value, Value).


/*

Todo:

[X] Add disjoint union
[X] Add enum
[X] Add unit
[X] Add ID captures

*/


/*

           Top{}
             |
         NamedThing{name}
          /           \
Person{name}         Company{name,Optional[address]}
        |                   /
CompanyPerson{name}        /
          \               /
        Something{name,address}

insert_document({name:"Gavin"})

Error: Could not find a principal type.
*/

update_document_links_monadic([], [], _Subdoc, _Schema, _Id, captures(In, D-D, S-S, In)).
update_document_links_monadic([Parent|Parents], [ParentOut|ParentsOut], Subdoc, Schema, Id, captures(In, DepH-DepT, SubH-SubT, Out)) :-
    do_or_die(get_dict('@property', Parent, Property),
              error(no_property_specified_in_link(Parent),_)),
    prefix_expand_schema(Property, Schema, Property_Ex),
    (   get_dict('@id', Parent, Parent_Id0)
    ->  (   is_dict(Parent_Id0)
        ->  do_or_die(get_dict('@ref', Parent_Id0, Ref),
                      error(no_ref_in_link(Parent),_)),
            capture_ref(In, Ref, Parent_Id, Mid),
            (   Subdoc = true
            ->  DepH = [Parent_Id|DepMid]
            ;   DepMid = DepH),
            put_dict(_{'@id': Parent_Id}, Parent, ParentOut)
        ;   do_or_die(
                (   \+ is_list(Parent_Id0),
                    text(Parent_Id0),
                    ground(Parent_Id0)),
                error(link_id_specified_but_not_valid(Parent),_)),
            ParentOut = Parent,
            Out = In,
            DepMid = DepH,
            Parent_Id = Parent_Id0)
    ;   get_dict('@ref', Parent, Ref)
    ->  capture_ref(In, Ref, Parent_Id, Mid),
        (   Subdoc = true
        ->  DepH = [Parent_Id|DepMid]
        ;   DepMid = DepH),
        del_dict('@ref', Parent, _, ParentMid),
        put_dict(_{'@id': Parent_Id}, ParentMid, ParentOut)
    ;   throw(error(no_ref_or_id_in_link(Parent),_))),

    SubH=[link(Parent_Id,Property_Ex,Id)|SubMid],

    update_document_links_monadic(Parents, ParentsOut, Subdoc, Schema, Id, captures(Mid, DepMid-DepT, SubMid-SubT, Out)).

update_document_links(Value, ValueOut, Schema, _Prefixes, Type, Captures),
is_dict(Value),
get_dict('@linked-by', Value, Parent) =>
    update_id_field(Value, Schema, ValueMid),
    get_dict('@id', ValueMid, Id),

    (   is_list(Parent)
    ->  Parents = Parent
    ;   Parents = [Parent]),

    (   schema_is_subdocument(Schema, Type)
    ->  do_or_die(Parents = [_],
                  error(not_one_parent_of_subdocument(Parents),_)),
        Subdoc = true
    ;   Subdoc = false),

    update_document_links_monadic(Parents, ParentsOut, Subdoc, Schema, Id, Captures),

    put_dict(_{'@linked-by': ParentsOut}, ValueMid, ValueOut).
update_document_links(Value, ValueOut, _Schema, _Prefixes, _Type, captures(In, DepH-DepT, SubH-SubT, Out)) =>
    ValueOut = Value,
    DepH = DepT,
    SubH = SubT,
    In = Out.

foreign_class(Foreign,Class) :-
    is_dict(Foreign),
    _{ '@type' : 'http://terminusdb.com/schema/sys#Foreign',
       '@class' : Class} :< Foreign.

expand_type(Type, Schema, Type_Ex),
text(Type) =>
    prefix_expand_schema(Type, Schema, Type_Ex).
expand_type(Type, Schema, Type_Ex),
foreign_class(Type,Class) =>
    prefix_expand_schema(Class, Schema, Class_Ex),
    Type_Ex = _{ '@type' : 'http://terminusdb.com/schema/sys#Foreign',
                 '@class' : Class_Ex}.

% DB, Prefixes |- Value <= Type
check_type(Database,Prefixes,Value,Type,Annotated,Captures) :-
    database_schema(Database, Schema),
    default_prefixes(Default_Prefixes),
    put_dict(Prefixes, Default_Prefixes, Merged_Prefixes),
    check_type_(Schema,Merged_Prefixes,Value,Type,Annotated,Captures).

check_type_(Schema,_Prefixes,Value,Type,Annotated,Captures) :-
    schema_is_abstract(Schema, Type),
    !,
    (   schemaless_shape_check_disabled(Schema)
    ->  no_captures(Captures),
        (   is_dict(Value)
        ->  expand_dictionary_keys(Value, Schema, Expanded)
        ;   Expanded = Value
        ),
        Annotated = success(Expanded)
    ;   (   is_dict(Value),
            get_dict('@id', Value, Id)
        ->  true
        ;   Id = unknown
        ),
        throw(error(schema_check_failure([witness{
            '@type': reifying_abstract_class,
            class: Type,
            subject: Id
        }]), _))
    ).
check_type_(Schema,Prefixes,Value,Type,Annotated,captures(In, DepH-DepT, SubH-SubT, Out)) :-
    update_document_links(Value, ValueOut, Schema, Prefixes, Type, captures(In, DepH-DepMid, SubH-SubMid, Mid)),
    NextCaptures = captures(Mid, DepMid-DepT, SubMid-SubT, Out),
    prefix_expand_schema(Type, Schema, Type_Ex),
    schema_class_frame(Schema, Prefixes, Type_Ex, Frame, [expand_abstract(false),
                                                          compress_ids(false)]),
    (   is_dict(Value),
        shape_mismatch_(Schema,Type,ValueOut,Properties),
        \+ schemaless_shape_check_disabled(Schema)
    ->  no_captures(NextCaptures),
        missing_property_witness(ValueOut,Properties,Type,Annotated)
    ;   check_frame_(Frame,Schema,Prefixes,ValueOut,Type,Annotated,NextCaptures)
    ).

missing_property_witness(Dictionary,Properties,Type,witness(Result)) :-
    Result = json{ '@type' : unknown_property_for_type,
                   property : Properties,
                   document : Dictionary,
                   type : Type }.

no_captures(captures(C,T-T,S-S,C)).

/*
 * Specificity staircase for type inference.
 *
 * When no '@type' is present the document's class is inferred by
 * testing it against every candidate class that matches its shape.  A
 * candidate is only a *unique* interpretation when it succeeds at a
 * strictly better specificity level than every rival, where a level
 * summarises how faithful the required lexical interpretations are.
 * Lower is better: each field value contributes the level at which its
 * untyped JSON value must be interpreted to satisfy the field's
 * declared base type, and a candidate's level is the worst such level
 * over all its fields (its weakest link).
 *
 * Staircase per JSON input kind (integers are more specific than
 * decimals — not every decimal renders as an integer):
 *
 *   integer: integer-family 0, xsd:decimal 1, float/double 2, json 3, string 4, other 5
 *   float:   xsd:decimal 0, integer-family 1, float/double 2, json 3, string 4, other 5
 *   string:  integer-family 1, xsd:decimal 2, float/double 3, other-typed 4, json 5, xsd:string 6
 *   boolean: xsd:boolean 0, json 1, string 2, other 3
 *   typed V^^T: identical type 0, any other cast 5
 *
 * The running level is kept in a thread-local accumulator: the
 * candidate loop resets it per candidate, base-type and sys:JSON checks
 * fold their own level in, and nested inference propagates its resolved
 * level back into the enclosing candidate.
 */
/* cast_level/4 is pure in (Value,Type) and cheap (a staircase lookup, not
 * a search): callers run it directly.  An earlier draft memoized it per
 * (Value,Type) — profiling on unique-valued inserts showed the asserta
 * costing ~50x the computation it replayed. */

/* The level accumulator is a thread-local nb_setval cell.  flag/3 is
 * process-global and races concurrent infer_type calls (concurrent
 * plunit tests, parallel request workers) into scrambled levels;
 * nb_setval is per-thread and equally cheap.  A thread that only runs
 * the exported check_type path has no binding, which reads as 0. */
inference_level(Current) :-
    (   nb_current(inference_level, Current)
    ->  true
    ;   Current = 0
    ).

inference_level_save(Saved) :-
    inference_level(Saved),
    nb_setval(inference_level, 0).

inference_level_set(Level) :-
    nb_setval(inference_level, Level).

inference_level_note(Level) :-
    inference_level(Current),
    New is Current + Level,
    nb_setval(inference_level, New).

inference_level_read(Level) :-
    inference_level(Level).

integer_family_type(Type) :-
    basetype_subsumption_of(Type, 'http://www.w3.org/2001/XMLSchema#integer'),
    Type \= 'http://www.w3.org/2001/XMLSchema#decimal'.

% The lexical is in integer form ("5", "+5", "-12") — a loose cast like
% "1.0" to xsd:integer succeeds but does not *render* as an integer.
integer_lexical(Value) :-
    (   string(Value)
    ->  S = Value
    ;   atom(Value)
    ->  atom_string(Value, S)
    ),
    string_codes(S, Codes),
    catch(number_codes(Number, Codes), _, fail),
    integer(Number).

float_family_type(Type) :-
    memberchk(Type, ['http://www.w3.org/2001/XMLSchema#float',
                     'http://www.w3.org/2001/XMLSchema#double']).

string_family_type(Type) :-
    basetype_subsumption_of(Type, 'http://www.w3.org/2001/XMLSchema#string').

json_family_type(Type) :-
    memberchk(Type, ['http://terminusdb.com/schema/xdd#json',
                     'http://terminusdb.com/schema/sys#JSON',
                     'http://terminusdb.com/schema/sys#JSONDocument']).

cast_specificity(Value, Type, Level) :-
    global_prefix_expand_safe(Type, Type_Ex),
    (   nonvar(Value), Value = _^^VType
    ->  (   VType == Type_Ex
        ->  Level = 0
        ;   Level = 5
        )
    ;   integer(Value)
    ->  (   integer_family_type(Type_Ex)
        ->  Level = 0
        ;   Type_Ex == 'http://www.w3.org/2001/XMLSchema#decimal'
        ->  Level = 1
        ;   float_family_type(Type_Ex)
        ->  Level = 2
        ;   json_family_type(Type_Ex)
        ->  Level = 3
        ;   string_family_type(Type_Ex)
        ->  Level = 4
        ;   Level = 5
        )
    ;   number(Value)
    ->  (   Type_Ex == 'http://www.w3.org/2001/XMLSchema#decimal'
        ->  Level = 0
        ;   integer_family_type(Type_Ex)
        ->  Level = 1
        ;   float_family_type(Type_Ex)
        ->  Level = 2
        ;   json_family_type(Type_Ex)
        ->  Level = 3
        ;   string_family_type(Type_Ex)
        ->  Level = 4
        ;   Level = 5
        )
    ;   memberchk(Value, [true, false])
    ->  (   Type_Ex == 'http://www.w3.org/2001/XMLSchema#boolean'
        ->  Level = 0
        ;   json_family_type(Type_Ex)
        ->  Level = 1
        ;   string_family_type(Type_Ex)
        ->  Level = 2
        ;   Level = 3
        )
    ;   (   string(Value)
        ;   atom(Value)
        )
    ->  (   integer_family_type(Type_Ex)
        ->  (   integer_lexical(Value)
            ->  Level = 1
            ;   Level = 4
            )
        ;   Type_Ex == 'http://www.w3.org/2001/XMLSchema#decimal'
        ->  Level = 2
        ;   float_family_type(Type_Ex)
        ->  Level = 3
        ;   json_family_type(Type_Ex)
        ->  Level = 5
        ;   string_family_type(Type_Ex)
        ->  Level = 6
        ;   memberchk(Type_Ex, ['http://terminusdb.com/schema/xdd#dateTimeInterval',
                                'xdd:dateTimeInterval'])
        ->  % An instant lexical (no '/') only satisfies an interval type as
            % a degenerate [t,t] range — weaker than the exact instant-type
            % match.  Rank it below other-typed (4) so xsd:date/dateTime
            % candidates win the tie; true 'A/B' interval lexicals stay at 4.
            (   sub_string(Value, _, _, _, '/')
            ->  Level = 4
            ;   Level = 5
            )
        ;   Level = 4
        )
    ;   Level = 5
    ).

check_enum(Enum_Value,Type,Enums,Annotated),
text(Enum_Value) =>
    (   member(Value, Enums),
        (   atom_string(Value, Enum_Value)
        ;   enum_value(_,Lexical,Value),
            atom_string(Lexical, Enum_Value)
        )
    ->  Annotated = success(json{ '@type' : "@id", '@id' : Value})
    ;   Annotated = witness(json{ '@type' : not_a_valid_enum,
                                  enum : Type,
                                  value : Enum_Value})
    ).
% Already-elaborated enum members arrive as {"@type":"@id","@id":MemberId};
% accept the member id as a repeat of the elaboration instead of rejecting
% the dict as a non-text value.  This keeps re-insertion of elaborated or
% unfolded documents (and merge_repeats member comparison) idempotent.
check_enum(Enum_Value,Type,Enums,Annotated),
is_dict(Enum_Value),
_{'@type' : "@id", '@id' : Id} :< Enum_Value =>
    (   member(Value, Enums),
        (   Value == Id
        ;   atom_string(Value, Id)
        ;   atom_string(Id, Value)
        )
    ->  Annotated = success(Enum_Value)
    ;   Annotated = witness(json{ '@type' : not_a_valid_enum,
                                  enum : Type,
                                  value : Enum_Value})
    ).
check_enum(Enum_Value,Type,_,Annotated) =>
    Annotated = witness(json{ '@type' : not_a_valid_enum,
                              enum : Type,
                              value : Enum_Value}).

get_dict_not_null(Key,Dict,Value) :-
    get_dict(Key,Dict,Value),
    \+ Value = null.

drop_key(Key,Dict,New) :-
    (   del_dict(Key,Dict, _, New)
    ->  true
    ;   Dict = New
    ).

check_frame_(_Frame,_Schema,_Prefixes,Value,Type,Annotated,Captures),
Type = 'http://terminusdb.com/schema/sys#Unit' =>
    no_captures(Captures),
    (   Value = []
    ->  Annotated = success([])
    ;   no_captures(Captures),
        Annotated = witness(json{ '@type' : not_a_sys_unit,
                                  document : Value })
    ).
check_frame_(Frame,_Schema,_Prefixes,Enum_Value,Type,Annotated,Captures),
is_dict(Frame),
_{'@type' : 'http://terminusdb.com/schema/sys#Enum',
  '@values': Enums
 } :< Frame =>
    no_captures(Captures),
    check_enum(Enum_Value,Type,Enums,Annotated).
check_frame_(Frame,Schema,Prefixes,Value,_Type,Annotated,Captures),
is_dict(Frame),
get_dict('@type', Frame, Frame_Type),
memberchk(Frame_Type, ['http://terminusdb.com/schema/sys#Class',
                       'http://terminusdb.com/schema/sys#TaggedUnion']) =>
    dict_pairs(Frame,json,Pairs),
    (   is_dict(Value)
    ->  expand_dictionary_keys(Value,Schema,Expanded)
    ;   Value = Expanded),
    check_type_pairs_(Pairs,Schema,Prefixes,success(Expanded),Annotated,Captures).
check_frame_(Frame,_Schema,_Prefixes,Value,_Type,Annotated,Captures),
is_dict(Frame),
_{'@type' : 'http://terminusdb.com/schema/sys#Foreign'} :< Frame =>
    % Foreign classes have no local properties to check against.
    no_captures(Captures),
    Annotated = success(Value).

expand_dictionary_pairs([],_Schema,[]).
expand_dictionary_pairs([Key-Value|Pairs],Schema,[Key_Ex-Value_Ex|Expanded_Pairs]) :-
    (   Key = '@id'
    ->  Key = Key_Ex,
        prefix_expand(Value, Schema, Value_Ex)
    ;   prefix_expand_schema(Key, Schema, Key_Ex),
        Value = Value_Ex
    ),
    expand_dictionary_pairs(Pairs,Schema,Expanded_Pairs).

expand_dictionary_keys(Dictionary, Schema, Expanded) :-
    dict_pairs(Dictionary, json, Pairs),
    expand_dictionary_pairs(Pairs,Schema,Expanded_Pairs),
    dict_pairs(Expanded, json, Expanded_Pairs).

promote_result_list(List, Promoted) :-
    (   maplist([success(Success),Success]>>true, List, Successes)
    ->  Promoted = success(Successes)
    ;   maplist([Result,Witness]>>
                (   Result = success(_)
                ->  Witness = null
                ;   Result = witness(Witness)
                ), List, Witnesses),
        Promoted = witness(Witnesses)
    ).

process_choices_([],_Schema,_Prefixes,Result,Result,captures(In,T-T,S-S,In)).
process_choices_([_|_],_Schema,_Prefixes,witness(Witness),witness(Witness),captures(In,T-T,S-S,In)).
process_choices_([Choice|Choices],Schema,Prefixes,success(Dictionary),Annotated,Captures) :-
    Captures = captures(In,DepH-DepT,SubH-SubT,Out),
    % First, enumerate which discriminator keys exist in BOTH the Choice
    % schema and the Dictionary instance. We collect keys (atoms) only, so
    % findall's copy_term has nothing to break here.
    %
    % We must NOT run check_type_pair_/7 inside findall: that would copy
    % Result and Out0, severing the shared identity between the captures
    % assoc and the @id slots populated by capture_ref/4 inside Result.
    % That severance would leave outer @ref slots pointing at variables
    % that are no longer reachable from the captures assoc, which then
    % stay unbound after update_captures/3 runs and crash idgen_suffix
    % with instantiation_error during hash key generation.
    findall(Key,
            (   get_dict(Key,Choice,_Type),
                get_dict(Key,Dictionary,_Value)
            ),
            Keys),
    (   Keys = [Key]
    ->  get_dict(Key,Choice,Type),
        check_type_pair_(Key,Type,Schema,Prefixes,success(Dictionary),Result,
                         captures(In,DepH-DepT0,SubH-SubT0,C1)),
        (   Result = success(OutDict)
        ->  Capture1 = captures(C1,DepT0-DepT,SubT0-SubT,Out),
            process_choices_(Choices,Schema,Prefixes,success(OutDict),Annotated,Capture1)
        ;   Result = witness(Witness)
        ->  no_captures(Captures),
            Annotated = witness(Witness)
        )
    ;   Keys = []
    ->  no_captures(Captures),
        Annotated =
        witness(json{'@type' : no_choice_is_cardinality_one,
                     choice : Choice,
                     document : Dictionary})
    ;   no_captures(Captures),
        Annotated =
        witness(json{'@type' : choice_has_too_many_answers,
                     choice : Choice,
                     document : Dictionary})
    ).

check_type_pairs_([],_,_,Dictionary,Dictionary,captures(In,T-T,S-S,In)).
check_type_pairs_([Key-Range|Pairs],Schema,Prefixes,Dictionary,Annotated,captures(In,DepH-DepT,SubH-SubT,Out)) :-
    check_type_pair_(Key,Range,Schema,Prefixes,Dictionary,Dictionary0,captures(In,DepH-DepM,SubH-SubM,Middle)),
    check_type_pairs_(Pairs,Schema,Prefixes,Dictionary0,Annotated,captures(Middle,DepM-DepT,SubM-SubT,Out)).

non_sys_json_type(Type, Schema) :-
    \+ (   text(Type),
           expand_type(Type, Schema, Type_Ex),
           global_prefix_expand(sys:'JSON', Type_Ex)
       ).

check_non_collection_type_(Key,Kind,Schema,Prefixes,Value,Type,Annotated,Captures) :-
    (   is_list(Value),
        non_sys_json_type(Type, Schema),
        length(Value, Count),
        Count > 1
    ->  Captures = captures(In,DepH-DepT,SubH-SubT,Out),
        mapm(
            {Schema,Prefixes,Type}/
            [Member,Exp,DepH0-SubH0-In0,DepT0-SubT0-Out0]>>(
                Capture0 = captures(In0,DepH0-DepT0,SubH0-SubT0,Out0),
                check_simple_or_compound_type_(Schema,Prefixes,Member,Type,Exp,Capture0)
            ),
            Value,Expanded,DepH-SubH-In,DepT-SubT-Out),
        promote_result_list(Expanded,Result_List),
        (   Result_List = witness(_)
        ->  Annotated = Result_List
        ;   Result_List = success(List),
            sort(List, Unique),
            (   Unique = [_,_|_]
            ->  presentation_type(Type, Presentation),
                Annotated = success(cardinality_violation{ '@container' : "@set",
                                                           '@type' : Presentation,
                                                           '@value' : Unique,
                                                           kind: Kind,
                                                           class: Presentation,
                                                           predicate: Key })
            ;   throw(error(schema_check_failure([witness{ '@type' : unexpected_list,
                                                           value: Value, type : Type }]), _))
            )
        )
    ;   check_simple_or_compound_type_(Schema, Prefixes, Value, Type, Annotated, Captures)
    ).

check_type_pair_(_Key,_Range,_Schema,_Prefixes,witness(Failure),Annotated,Captures) =>
    no_captures(Captures),
    witness(Failure) = Annotated.
check_type_pair_('@oneOf',Range,Schema,Prefixes,success(Dictionary),Annotated,Captures) =>
    process_choices_(Range,Schema,Prefixes,success(Dictionary),Annotated,Captures).
check_type_pair_(Key,_Range,_Schema,_Prefixes,success(Dictionary),Annotated,Captures),
has_at(Key) =>
    no_captures(Captures),
    success(Dictionary) = Annotated.
check_type_pair_(Key,Type,_Schema,_Prefixes,success(Dictionary),Annotated,Captures),
Type = 'http://terminusdb.com/schema/sys#Unit' =>
    no_captures(Captures),
    (   get_dict(Key, Dictionary, [])
    ->  Annotated = success(Dictionary)
    ;   no_captures(Captures),
        Annotated = witness(json{ '@type' : not_a_sys_unit,
                                  field : Key,
                                  document : Dictionary })
    ).
check_type_pair_(Key,Type,Schema,Prefixes,success(Dictionary),Annotated,Captures),
(   atom(Type)
;   foreign_class(Type, _)) =>
    expand_type(Type, Schema, Type_Ex),
    (   get_dict_not_null(Key,Dictionary,Value)
    ->  (   check_non_collection_type_(Key, plain, Schema, Prefixes, Value, Type_Ex, Annotated_Value,Captures)
        ->  (   Annotated_Value = success(Success_Value)
            ->  put_dict(Key,Dictionary,Success_Value,Annotated_Success),
                Annotated = success(Annotated_Success)
            ;   Annotated_Value = witness(Witness_Value)
            ->  (   schemaless_shape_check_disabled(Schema)
                ->  no_captures(Captures),
                    Annotated = success(Dictionary)
                ;   dict_pairs(Witness, json, [Key-Witness_Value]),
                    Annotated = witness(Witness)
                )
            )
        ;   (   schemaless_shape_check_disabled(Schema)
            ->  no_captures(Captures),
                Annotated = success(Dictionary)
            ;   no_captures(Captures),
                Annotated = witness(json{ '@type' : value_invalid_at_type,
                                          document : Dictionary,
                                          value : Value,
                                          type : Type_Ex })
            )
        )
    ;   (   schemaless_shape_check_disabled(Schema)
        ->  no_captures(Captures),
            Annotated = success(Dictionary)
        ;   no_captures(Captures),
            Annotated = witness(json{ '@type' : required_field_does_not_exist_in_document,
                                      document : Dictionary,
                                      field : Key })
        )
    ).
check_type_pair_(Key,Range,Schema,_Prefixes,success(Dictionary),Annotated,Captures),
_{ '@type':'http://terminusdb.com/schema/sys#Enum', '@id' : Enum,
   '@values' : Enums} :< Range =>
    no_captures(Captures),
    (   get_dict_not_null(Key,Dictionary,Value)
    ->  check_enum(Value,Enum,Enums,Annotated_Value),
        (   Annotated_Value = success(Success_Value)
        ->  put_dict(Key,Dictionary,Success_Value,Annotated_Success),
            Annotated = success(Annotated_Success)
        ;   Annotated_Value = witness(Witness_Value)
        ->  (   schemaless_shape_check_disabled(Schema)
            ->  Annotated = success(Dictionary)
            ;   dict_pairs(Witness, json, [Key-Witness_Value]),
                Annotated = witness(Witness)
            )
        )
    ;   (   schemaless_shape_check_disabled(Schema)
        ->  Annotated = success(Dictionary)
        ;   Annotated = witness(json{ '@type' : required_field_does_not_exist_in_document,
                                      document : Dictionary,
                                      field : Key })
        )
    ).
check_type_pair_(Key,Range,Schema,Prefixes,success(Dictionary),Annotated,Captures),
_{ '@subdocument' : [], '@class' : Type} :< Range =>
    (   get_dict_not_null(Key,Dictionary,Value)
    ->  check_non_collection_type_(Key, plain, Schema, Prefixes, Value, Type, Annotated_Value, Captures),
        (   Annotated_Value = success(Success_Value)
        ->  put_dict(Key,Dictionary,Success_Value,Annotated_Success),
            Annotated = success(Annotated_Success)
        ;   Annotated_Value = witness(Witness_Value)
        ->  (   schemaless_shape_check_disabled(Schema)
            ->  Annotated = success(Dictionary)
            ;   dict_pairs(Witness, json, [Key-Witness_Value]),
                Annotated = witness(Witness)
            )
        )
    ;   (   schemaless_shape_check_disabled(Schema)
        ->  no_captures(Captures),
            Annotated = success(Dictionary)
        ;   no_captures(Captures),
            Annotated = witness(json{ '@type' : required_field_does_not_exist_in_document,
                                      document : Dictionary,
                                      field : Key })
        )
    ).
check_type_pair_(Key,Range,Schema,Prefixes,success(Dictionary),Annotated,Captures),
_{ '@unfoldable' : [], '@class' : Type} :< Range =>
    (   get_dict_not_null(Key,Dictionary,Value)
    ->  check_non_collection_type_(Key, plain, Schema, Prefixes, Value, Type, Annotated_Value, Captures),
        (   Annotated_Value = success(Success_Value)
        ->  put_dict(Key,Dictionary,Success_Value,Annotated_Success),
            Annotated = success(Annotated_Success)
        ;   Annotated_Value = witness(Witness_Value)
        ->  (   schemaless_shape_check_disabled(Schema)
            ->  Annotated = success(Dictionary)
            ;   dict_pairs(Witness, json, [Key-Witness_Value]),
                Annotated = witness(Witness)
            )
        )
    ;   (   schemaless_shape_check_disabled(Schema)
        ->  no_captures(Captures),
            Annotated = success(Dictionary)
        ;   no_captures(Captures),
            Annotated = witness(json{ '@type' : required_field_does_not_exist_in_document,
                                      document : Dictionary,
                                      field : Key })
        )
    ).

check_type_pair_(Key,Range,Schema,Prefixes,success(Dictionary),Annotated,Captures),
_{'@type':'http://terminusdb.com/schema/sys#Cardinality',
  '@min':Min,'@class': Type} :< Range =>
    % @max is omitted when the bound is unbounded
    (   get_dict('@max', Range, Max)
    ->  true
    ;   Max = inf
    ),
    check_bounded_set_type_(Key,Min,Max,Type,Schema,Prefixes,Dictionary,Annotated,Captures).
check_type_pair_(Key,Range,Schema,Prefixes,success(Dictionary),Annotated,Captures),
_{'@type':'http://terminusdb.com/schema/sys#Set',
  '@min':Min,'@class': Type} :< Range =>
    % @max is omitted when the bound is unbounded
    (   get_dict('@max', Range, Max)
    ->  true
    ;   Max = inf
    ),
    check_bounded_set_type_(Key,Min,Max,Type,Schema,Prefixes,Dictionary,Annotated,Captures).
check_type_pair_(Key,Range,Schema,Prefixes,success(Dictionary),Annotated,Captures),
_{ '@type' : 'http://terminusdb.com/schema/sys#Set', '@class' : Type} :< Range =>
    % Unconstrained Set
    (   get_dict_not_null(Key,Dictionary,Values)
    ->  (   is_list(Values)
        ->  Captures = captures(In,DepH-DepT,SubH-SubT,Out),
            mapm(
                {Schema,Prefixes,Type}/
                [Value,Exp,DepH0-SubH0-In0,DepT0-SubT0-Out0]>>(
                    Capture0 = captures(In0,DepH0-DepT0,SubH0-SubT0,Out0),
                    check_simple_or_compound_type_(Schema,Prefixes,Value,Type,Exp,Capture0)
                ),
                Values,Expanded,DepH-SubH-In,DepT-SubT-Out),
            promote_result_list(Expanded,Result_List),
            (   Result_List = witness(Witness_Value)
            ->  dict_pairs(Witness, json, [Key-Witness_Value]),
                Annotated = witness(Witness)
            ;   Result_List = success(List),
                presentation_type(Type, Presentation),
                put_dict(Key,Dictionary,
                         json{ '@container' : "@set",
                               '@type' : Presentation,
                               '@value' : List },
                         Annotated_Dict),
                success(Annotated_Dict) = Annotated
            )
        ;   check_simple_or_compound_type_(Schema,Prefixes,Values,Type,Result,Captures),
            (   Result = witness(Witness_Value)
            ->  dict_pairs(Witness, json, [Key-Witness_Value]),
                Annotated = witness(Witness)
            ;   Result = success(Term),
                presentation_type(Type, Presentation),
                put_dict(Key,Dictionary,
                         json{ '@container' : "@set",
                               '@type' : Presentation,
                               '@value' : [Term] },
                         Annotated_Dict),
                success(Annotated_Dict) = Annotated
            )
        )
    ;   no_captures(Captures),
        drop_key(Key,Dictionary,New),
        success(New) = Annotated
    ).
check_type_pair_(Key,Range,Schema,Prefixes,success(Dictionary),Annotated,Captures),
_{ '@type' : 'http://terminusdb.com/schema/sys#Optional', '@class' : Class } :< Range =>
    (   get_dict_not_null(Key, Dictionary, Value)
    ->  (   foreign_class(Range,Type)
        ->  check_type_pair_(Key,Type,Schema,Prefixes,success(Dictionary),Annotated,Captures)
        ;   check_non_collection_type_(Key, optional, Schema, Prefixes, Value, Class, Annotated_Value,Captures),
            (   Annotated_Value = success(Success_Value)
            ->  put_dict(Key,Dictionary,Success_Value,Annotated_Success),
                Annotated = success(Annotated_Success)
            ;   Annotated_Value = witness(Witness_Value)
            ->  dict_pairs(Witness, json, [Key-Witness_Value]),
                Annotated = witness(Witness)
            )
        )
    ;   no_captures(Captures),
        drop_key(Key,Dictionary,New),
        success(New) = Annotated
    ).
check_type_pair_(Key,Range,Schema,Prefixes,success(Dictionary),Annotated,Captures),
_{ '@type' : 'http://terminusdb.com/schema/sys#Array', '@class' : Type,
   '@dimensions' : N } :< Range =>
    (   get_dict_not_null(Key,Dictionary,Values)
    ->  check_n_dim_array_(Values, N, Schema, Prefixes, Type, Result_List, Captures),
        (   Result_List = witness(_)
        ->  Annotated = Result_List
        ;   Result_List = success(List)
        ->  presentation_type(Type, Presentation),
            put_dict(Key,Dictionary,
                     json{ '@container' : "@array",
                           '@dimensions' : N,
                           '@type' : Presentation,
                           '@value' : List },
                     Annotated_Dictionary),
            Annotated = success(Annotated_Dictionary)
        )
    ;   no_captures(Captures),
        presentation_type(Type, Presentation),
        put_dict(Key,Dictionary,
                 json{ '@container' : "@array",
                       '@dimensions' : N,
                       '@type' : Presentation,
                       '@value' : [] },
                 Annotated_Dictionary),
        Annotated = success(Annotated_Dictionary)
    ).
check_type_pair_(Key,Range,Schema,Prefixes,success(Dictionary),Annotated,Captures),
_{ '@type' : 'http://terminusdb.com/schema/sys#List',
   '@class' : Type} :< Range =>
    (   get_dict_not_null(Key,Dictionary,Values)
    ->  Captures = captures(In,DepH-DepT,SubH-SubT,Out),
        mapm(
            {Schema,Prefixes,Type}/
            [Value,Exp,DepH0-SubH0-In0,DepT0-SubT0-Out0]>>(
                Capture0 = captures(In0,DepH0-DepT0,SubH0-SubT0,Out0),
                check_simple_or_compound_type_(Schema,Prefixes,Value,Type,Exp,Capture0)
            ),
            Values,Expanded,DepH-SubH-In,DepT-SubT-Out),
        promote_result_list(Expanded,Result_List),
        (   Result_List = witness(_)
        ->  Annotated = Result_List
        ;   Result_List = success(List)
        ->  presentation_type(Type, Presentation),
            put_dict(Key,Dictionary,
                     json{ '@container' : "@list",
                           '@type' : Presentation,
                           '@value' : List },
                     Annotated_Dictionary),
            Annotated = success(Annotated_Dictionary)
        )
    ;   (   get_dict('@mandatory', Range, _)
        ->  no_captures(Captures),
            Annotated = witness(json{ '@type' : required_field_does_not_exist_in_document,
                                      document : Dictionary,
                                      field : Key })
        ;   no_captures(Captures),
            drop_key(Key,Dictionary,Annotated_Dictionary),
            Annotated = success(Annotated_Dictionary)
        )
    ).

check_bounded_set_type_(Key,Min,Max,Type,Schema,Prefixes,Dictionary,Annotated,Captures) :-
    (   get_dict_not_null(Key,Dictionary,Values)
    ->  (   is_list(Values),
            length(Values, N)
        ->  (   N >= Min, N =< Max
            ->  Captures = captures(In,DepH-DepT,SubH-SubT,Out),
                mapm(
                    {Schema,Prefixes,Type}/
                    [Value,Exp,DepH0-SubH0-In0,DepT0-SubT0-Out0]>>(
                        Capture0 = captures(In0,DepH0-DepT0,SubH0-SubT0,Out0),
                        check_simple_or_compound_type_(Schema,Prefixes,Value,Type,Exp,Capture0)
                    ),
                    Values,Expanded,DepH-SubH-In,DepT-SubT-Out),
                promote_result_list(Expanded,Result_List),
                (   Result_List = witness(Witness_Value)
                ->  dict_pairs(Witness, json, [Key-Witness_Value]),
                    Annotated = witness(Witness)
                ;   Result_List = success(List),
                    presentation_type(Type, Presentation),
                    put_dict(Key,Dictionary,
                             json{ '@container' : "@set",
                                   '@type' : Presentation,
                                   '@value' : List },
                             Annotated_Dict),
                    success(Annotated_Dict) = Annotated
                )
            ;   no_captures(Captures),
                Annotated = witness(json{ '@type' : field_has_wrong_cardinality,
                                          min: Min,
                                          max: Max,
                                          actual: N,
                                          document : Dictionary,
                                          field : Key })
            )
        ;   check_simple_or_compound_type_(Schema,Prefixes,Values,Type,Result,Captures),
            (   Result = witness(Witness_Value)
            ->  dict_pairs(Witness, json, [Key-Witness_Value]),
                Annotated = witness(Witness)
            ;   Result = success(Term),
                presentation_type(Type, Presentation),
                put_dict(Key,Dictionary,
                         json{ '@container' : "@set",
                               '@type' : Presentation,
                               '@value' : [Term] },
                         Annotated_Dict),
                success(Annotated_Dict) = Annotated
            )
        )
    ;   Min =< 0
    ->  no_captures(Captures),
        drop_key(Key,Dictionary,New),
        success(New) = Annotated
    ;   no_captures(Captures),
        Annotated = witness(json{ '@type' : required_field_does_not_exist_in_document,
                                  document : Dictionary,
                                  field : Key })
    ).

presentation_type(Type, Presentation),
is_dict(Type),
_{ '@type' : 'http://terminusdb.com/schema/sys#Enum', '@id' : Result} :< Type =>
    Presentation = Result.
presentation_type(Type, Presentation),
is_dict(Type),
_{ '@subdocument' : [], '@class' : Class} :< Type =>
    presentation_type(Class, Presentation).
presentation_type(Type, Presentation),
foreign_class(Type, Class) =>
    presentation_type(Class, Presentation).
presentation_type(Type, Presentation),
atom(Type) =>
    Presentation = Type.

has_n_dim([], _).
has_n_dim([V|_], 1) :-
    \+ is_list(V),
    !.
has_n_dim([V|_], N) :-
    has_n_dim(V, M),
    N is M + 1.

check_n_dim_array_(Values, N, Schema, Prefixes, Type, Expanded, Captures) :-
    (   has_n_dim(Values,N)
    ->  catch(
            (   check_n_dim_array__(Values, N, Schema, Prefixes, Type,
                                    Expanded_Candidate, Captures),
                Expanded = success(Expanded_Candidate)
            ),
            witness(W),
            (   no_captures(Captures),
                Expanded = witness(W)
            )
        )
    ;   no_captures(Captures),
        Expanded = witness(json{ '@type' : invalid_array_dimensions,
                                 array : Values,
                                 dimensions : N })
    ).

is_witness(witness(_)).

check_n_dim_array__([], _, _Schema, _Prefixes, _Type, [], captures(In,T-T,S-S,In)).
check_n_dim_array__([null|Values], 1, Schema, Prefixes, Type, [null|Expanded],
                    captures(In,H-T,SH-ST,Out)) :-
    !,
    check_n_dim_array__(Values, 1, Schema, Prefixes, Type, Expanded, captures(In,H-T,SH-ST,Out)).
check_n_dim_array__([Value|Values], 1, Schema, Prefixes, Type, [E|Expanded],
                    captures(In,H-T,SH-ST,Out)) :-
    !,
    check_simple_or_compound_type_(Schema, Prefixes,Value,Type, Exp, captures(In,H-MT,SH-SMT,Mid)),
    (   is_witness(Exp)
    ->  throw(Exp)
    ;   Exp = success(E)
    ),
    check_n_dim_array__(Values, 1, Schema, Prefixes, Type, Expanded, captures(Mid,MT-T,SMT-ST,Out)).
check_n_dim_array__([null|Values], N, Schema, Prefixes, Type, [null|Expanded],
                    captures(In,H-T,SH-ST,Out)) :-
    !,
    check_n_dim_array__(Values, N, Schema, Prefixes, Type, Expanded,
                        captures(In,H-T,SH-ST,Out)).
check_n_dim_array__([Value|Values], N, Schema, Prefixes, Type, [Exp|Expanded],
                    captures(In,H-T,SH-ST,Out)) :-
    M is N - 1,
    check_n_dim_array__(Value, M, Schema, Prefixes, Type, Exp,
                        captures(In,H-MT,SH-SMT,Mid)),
    check_n_dim_array__(Values, N, Schema, Prefixes, Type, Expanded,
                        captures(Mid,MT-T,SMT-ST,Out)).

check_simple_or_compound_type_(Schema,Prefixes,Value,Type,Annotated,Captures),
(   atom(Type)
;   foreign_class(Type,_)) =>
    expand_type(Type, Schema, Type_Ex),
    check_value_type_(Schema,Prefixes,Value,Type_Ex,Annotated,Captures).
check_simple_or_compound_type_(Schema,Prefixes,Value,Type,Annotated,Captures),
_{ '@subdocument' : _, '@class' : Class} :< Type =>
    check_simple_or_compound_type_(Schema,Prefixes,Value,Class,Annotated,Captures).
check_simple_or_compound_type_(Schema,Prefixes,Value,Type,Annotated,Captures),
_{ '@id' : Type_Id } :< Type =>
    check_frame_(Type,Schema,Prefixes,Value,Type_Id,Annotated,Captures).

check_value_type_(_Schema,_Prefixes,Value,_Type,Annotated,captures(Capture_In,Dep-DepT,Sub-SubT,Capture_Out)),
is_dict(Value),
get_dict('@ref', Value, Ref) =>
    Sub=SubT,
    capture_ref(Capture_In, Ref, Capture_Var, Capture_Out),
    put_dict(_{'@id' : Capture_Var, '@type': "@id"},Value, Result),
    Dep = [Capture_Var|DepT],
    Annotated = success(Result).
check_value_type_(Schema,_Prefixes,Value,Type,Annotated,Captures),
foreign_class(Type,Class) =>
    no_captures(Captures),
    (   text(Value)
    ->  prefix_expand(Value, Schema, Value_Ex),
        Result = json{ '@type' : "@id",
                       '@id' : Value_Ex,
                       '@foreign' : Class},
        Annotated = success(Result)
    ;   Error = json{ '@type' : foreign_type_not_id,
                      value : Value },
        Annotated = witness(Error)
    ).
check_value_type_(Schema,Prefixes,Value,Type,Annotated,Captures),
is_dict(Value),
Type = 'http://terminusdb.com/schema/sys#JSON' =>
    % For sys:JSON, recursively escape all @-prefixed keys to prevent them being treated as control fields
    escape_at_prefixed_keys(Value, EscapedValue),
    inference_level_note(5),
    infer_type_(Schema, Prefixes, Type, EscapedValue, _, Annotated, Captures).
check_value_type_(Schema,Prefixes,Value,Type,Annotated,Captures),
is_dict(Value),
get_dict('@value', Value, Values),
is_list(Values),
get_dict('@container', Value, _Container) =>
    % An elaborated collection wrapper ({"@container":C,"@type":T,
    % "@value":[...]}) is not itself a document of Type: check each member
    % against the expected member type and rebuild the wrapper, so
    % re-insertion of elaborated or unfolded documents stays idempotent.
    Captures = captures(In,DepH-DepT,SubH-SubT,Out),
    mapm(
        {Schema,Prefixes,Type}/
        [Member,Exp,DepH0-SubH0-In0,DepT0-SubT0-Out0]>>(
            Capture0 = captures(In0,DepH0-DepT0,SubH0-SubT0,Out0),
            check_simple_or_compound_type_(Schema,Prefixes,Member,Type,Exp,Capture0)
        ),
        Values,Expanded,DepH-SubH-In,DepT-SubT-Out),
    promote_result_list(Expanded,Result_List),
    (   Result_List = witness(_)
    ->  Annotated = Result_List
    ;   Result_List = success(Checked),
        put_dict('@value', Value, Checked, Annotated_Value),
        Annotated = success(Annotated_Value)
    ).
check_value_type_(Schema,Prefixes,Value,Type,Annotated,Captures),
is_dict(Value) =>
    infer_type_(Schema, Prefixes, Type, Value, _, Annotated, Captures).
check_value_type_(_Schema,_Prefixes,Value,Type,Annotated,Captures),
Type = 'http://terminusdb.com/schema/sys#Unit',
is_list(Value) =>
    no_captures(Captures),
    Annotated = success([]).
check_value_type_(_Schema,_Prefixes,Value,Type,Annotated,Captures),
Type = 'http://terminusdb.com/schema/sys#JSON',
is_list(Value) =>
    % Arrays are valid JSON values for sys:JSON
    no_captures(Captures),
    inference_level_note(5),
    escape_at_prefixed_keys(Value, EscapedValue),
    Annotated = success(json{ '@type' : Type,
                              '@value' : EscapedValue }).
check_value_type_(_Schema,_Prefixes,Value,Type,_Annotated,_Captures),
is_list(Value) =>
    throw(error(schema_check_failure([witness{ '@type' : unexpected_list,
                                               value: Value, type : Type }]), _)).
check_value_type_(_Schema,_Prefixes,Value,Type,Annotated,Captures),
Type = 'http://terminusdb.com/schema/sys#JSON',
(Value = _Val^^_ValType ; string(Value) ; number(Value) ; memberchk(Value, [true, false, null])) =>
    % Accept primitive types (typed or untyped) for sys:JSON
    no_captures(Captures),
    cast_specificity(Value, Type, Level),
    inference_level_note(Level),
    Annotated = success(json{'@type' : Type,
                             '@value' : Value }).
check_value_type_(Schema,Prefixes,Value,Type,Annotated,Captures),
is_base_type(Type) =>
    no_captures(Captures),
    '$inference':cast_level(Value, Type, Level, Wit),
    (   integer(Level)
    ->  inference_level_note(Level),
        % Pre-typed wire values (e.g. 1^^xsd:decimal) carry the tag only as
        % a ladder hint; the stored @value must be the bare literal so
        % json_to_database_type re-casts it against the chosen field type.
        (   Value = Bare^^_
        ->  Annotated = success(json{ '@type' : Type,
                                      '@value' : Bare })
        ;   Annotated = success(json{ '@type' : Type,
                                      '@value' : Value })
        )
    ;   Level == unhandled
    ->  check_value_type_cast_(Schema, Prefixes, Value, Type, Annotated)
    ;   check_value_type_cast_failure_(Schema, Wit, Type, Annotated)
    ).

check_value_type_(Schema,Prefixes,Value,Type,Annotated,Captures),
is_schema_enum(Schema,Type) =>
    check_type_(Schema, Prefixes, Value, Type, Annotated, Captures).
check_value_type_(Schema,_Prefixes,Value,Type,Annotated,Captures) =>
    no_captures(Captures),
    (   is_schema_simple_class(Schema,Type)
    ->  (   (   string(Value)
            ;   atom(Value))
        ->  prefix_expand(Value,Schema,Exp),
            Annotated = success(json{ '@type' : "@id",
                                      '@id' : Exp })
        ;   is_dict(Value),
            get_dict('@type', Value, "@id")
        ->  Annotated = success(Value)
        ;   Annotated = witness(json{ '@type' : not_an_object_identifier,
                                      value : Value,
                                      type : Type })
        )
    ;   Annotated = witness(json{ '@type' : invalid_class,
                                  value : Value,
                                  type : Type })
    ).

check_value_type_cast_(Schema,Prefixes,Value,Type,Annotated) :-
    catch(
        (   (   context_prefix_datatype(Type)
            ->  json_value_cast_type(Value,Type,[prefixes(Prefixes)],_)
            ;   json_value_cast_type(Value,Type,_)
            ),
            cast_specificity(Value, Type, Level),
            inference_level_note(Level),
            % Pre-typed wire values (e.g. 1^^xsd:decimal) carry the type only
            % as a ladder hint; the stored @value must be the bare literal so
            % json_to_database_type re-casts it against the chosen field type.
            (   Value = Bare^^_
            ->  Annotated = success(json{ '@type' : Type,
                                          '@value' : Bare })
            ;   Annotated = success(json{ '@type' : Type,
                                          '@value' : Value })
            )
        ),
        error(casting_error(Val, Type), _),
        check_value_type_cast_failure_(Schema, Val, Type, Annotated)
    ).

check_value_type_cast_failure_(Schema, Val, Type, Annotated) :-
    (   schemaless_shape_check_disabled(Schema)
    ->  Annotated = success(json{'@type': 'http://www.w3.org/2001/XMLSchema#string',
                                 '@value': Val })
    ;   Annotated = witness(json{'@type':could_not_interpret_as_type,
                                  'value': Val,
                                  'type' : Type })
    ).

schema_class_has_property(Schema, Class, Property) :-
    (   schema_read_layer(Schema, Layer)
    ->  schema_class_has_property_tabled(Layer, Class, Property)
    ;   schema_class_has_property_compute(Schema, Class, Property)
    ).

:- table schema_class_has_property_tabled/3 as private.
schema_class_has_property_tabled(Layer, Class, Property) :-
    schema_class_has_property_compute([_{read: Layer}], Class, Property).

schema_class_has_property_compute(Schema, Class,Property) :-
    xrdf(Schema,Class,Property,_).
schema_class_has_property_compute(Schema, Class, Property) :-
    xrdf(Schema,Class,sys:inherits,Parent),
    schema_class_has_property(Schema, Parent, Property).
schema_class_has_property_compute(Schema, Class, Property) :-
    xrdf(Schema,Class,sys:oneOf,OneOf),
    xrdf(Schema,OneOf,Property,_).

schema_matches_shape(Schema,Candidate,Dictionary) :-
    dict_keys(Dictionary,Keys),
    exclude(has_at,Keys,Properties),
    maplist({Schema,Candidate}/[Prop]>>schema_class_has_property(Schema,Candidate,Prop),
            Properties).

matches_shape(Database,Candidate,Dictionary) :-
    database_schema(Database,Schema),
    schema_matches_shape(Schema,Candidate,Dictionary).

shape_mismatch(Database,Candidate,Dictionary,Properties) :-
    database_schema(Database,Schema),
    shape_mismatch_(Schema,Candidate,Dictionary,Properties).

shape_mismatch_(Schema,Candidate,Dictionary,Properties) :-
    dict_keys(Dictionary,Keys),
    exclude(has_at,Keys,Props),
    exclude({Schema,Candidate}/[Prop]>>
            schema_class_has_property(Schema,Candidate,Prop),
            Props, Properties),
    \+ Properties = [].

candidate_subsumed(Database,'http://terminusdb.com/schema/sys#Top', Candidate, Dictionary) =>
    matches_shape(Database, Candidate, Dictionary),
    is_simple_class(Database, Candidate),
    \+ is_subdocument(Database, Candidate),
    \+ is_abstract(Database, Candidate).
candidate_subsumed(Database, Super, Candidate, Dictionary) =>
    matches_shape(Database, Candidate, Dictionary),
    class_subsumed(Database, Candidate, Super).

candidate_subsumed_(Schema,'http://terminusdb.com/schema/sys#Top', Candidate, Dictionary) =>
    schema_matches_shape(Schema, Candidate, Dictionary),
    is_schema_simple_class(Schema, Candidate),
    \+ schema_is_subdocument(Schema, Candidate),
    \+ schema_is_abstract(Schema, Candidate).
candidate_subsumed_(Schema, Super, Candidate, Dictionary) =>
    schema_matches_shape(Schema, Candidate, Dictionary),
    schema_class_subsumed(Schema, Candidate, Super).

infer_type(Database, Prefixes, Dictionary, Type, Annotated) :-
    empty_assoc(In),
    infer_type(Database, Prefixes, Dictionary, Type, Annotated,
               captures(In,_H-_T,_H2-_T2,_Out)).

infer_type(Database, Prefixes, Dictionary, Type, Annotated, Captures) :-
    database_schema(Database, Schema),
    default_prefixes(Default_Prefixes),
    put_dict(Prefixes, Default_Prefixes, Merged_Prefixes),
    inference_level_set(0),
    infer_type_(Schema, Merged_Prefixes, 'http://terminusdb.com/schema/sys#Top', Dictionary,
                Type, Annotated, Captures).

infer_type(Database, Prefixes, Super, Dictionary, Type, Annotated, Captures) :-
    database_schema(Database, Schema),
    default_prefixes(Default_Prefixes),
    put_dict(Prefixes, Default_Prefixes, Merged_Prefixes),
    inference_level_set(0),
    infer_type_(Schema, Merged_Prefixes, Super, Dictionary, Type, Annotated, Captures).

infer_type_(Schema, Prefixes, Super, Dictionary, Type, Annotated, captures(In,DepH-DepT,SubH-SubT,Out)) :-
    infer_type_or_check_(Schema, Prefixes, Super, Dictionary, Type, Annotated0,
                         captures(In,DepH-DepT,SubH-SubT,Middle)),
    (   success(Dict) = Annotated0
    ->  update_id_field(Dict,Schema,Result),
        update_captures(Result,Middle,Out),
        Annotated = success(Result)
    ;   Annotated = Annotated0,
        In = Out
    ).

cardinality_violation_in(Term) :-
    is_dict(Term, cardinality_violation),
    !.
cardinality_violation_in(Dict) :-
    is_dict(Dict),
    !,
    dict_pairs(Dict, _, Pairs),
    member(_-Value, Pairs),
    cardinality_violation_in(Value).
cardinality_violation_in(List) :-
    is_list(List),
    member(Value, List),
    cardinality_violation_in(Value).

check_type_candidate_(Schema, Prefixes, Dictionary, Candidate, Annotated, Captures) :-
    catch(
        check_type_(Schema, Prefixes, Dictionary, Candidate, Annotated, Captures),
        error(schema_check_failure(Witnesses), Context),
        Annotated = thrown(error(schema_check_failure(Witnesses), Context))
    ).

failed_candidate_result(_-witness(_)-_-_).
failed_candidate_result(_-thrown(_)-_-_).

split_cardinality_successes([], [], []).
split_cardinality_successes([Success|Successes], Violating, Conforming) :-
    (   Success = _-success(Annotated)-_-_,
        cardinality_violation_in(Annotated)
    ->  Violating = [Success|Violating_Rest],
        Conforming = Conforming_Rest
    ;   Violating = Violating_Rest,
        Conforming = [Success|Conforming_Rest]
    ),
    split_cardinality_successes(Successes, Violating_Rest, Conforming_Rest).

infer_type_or_check_(Schema, _Prefixes, _Super, Dictionary, _Inferred_Type, Annotated, Captures),
get_dict('@type', Dictionary, "@id"),
get_dict('@id', Dictionary, Id),
text(Id) =>
    no_captures(Captures),
    prefix_expand(Id, Schema, Id_Ex),
    Annotated = success(json{ '@type' : "@id",
                              '@id' : Id_Ex }).
infer_type_or_check_(_Schema, _Prefixes, Super, Value, _Inferred_Type, Annotated, Captures),
Super = 'http://terminusdb.com/schema/sys#JSON',
\+ is_dict(Value) =>
    % Handle primitive JSON values and arrays: strings, numbers, booleans, null
    no_captures(Captures),
    escape_at_prefixed_keys(Value, EscapedValue),
    Annotated = success(json{ '@type' : Super,
                              '@value' : EscapedValue }).
infer_type_or_check_(_Schema, _Prefixes, Super, Dictionary, _Inferred_Type, Annotated, Captures),
memberchk(Super, ['http://terminusdb.com/schema/sys#JSON',
                  'http://terminusdb.com/schema/sys#JSONDocument']) =>
    no_captures(Captures),
    put_dict(json{ '@type' : Super },
             Dictionary,
             Result),
    Annotated = success(Result).
infer_type_or_check_(Schema, Prefixes, Super, Dictionary, Inferred_Type, Annotated,Captures),
get_dict('@type', Dictionary, Type) =>
    prefix_expand_schema(Type, Schema, Type_Ex),
    (   (   is_base_type(Type_Ex),
            basetype_subsumption_of(Type_Ex,Super)
        ;   schema_class_subsumed(Schema, Type_Ex, Super)
        ;   Super = 'http://terminusdb.com/schema/sys#Top',
            is_schema_simple_class(Schema, Type_Ex)
        )
    ->  put_dict('@type', Dictionary, Type_Ex, New_Dictionary),
        expand_dictionary_keys(New_Dictionary,Schema,Dictionary_Expanded),
        check_type_(Schema,Prefixes,Dictionary_Expanded,Type_Ex,Annotated,Captures),
        Inferred_Type = Type_Ex
    ;   no_captures(Captures),
        (   (   is_schema_simple_class(Schema, Type_Ex)
            ;   is_base_type(Type_Ex))
        ->      Annotated = witness(json{ '@type' : ascribed_type_not_subsumed,
                                          'document' : Dictionary,
                                          'ascribed_type' : Type_Ex,
                                          'required_type' : Super})
        ;   Annotated = witness(json{ '@type' : ascribed_type_does_not_exist,
                                      'document' : Dictionary,
                                      'ascribed_type' : Type_Ex})
        )
    ).
infer_type_or_check_(Schema, Prefixes, Super, Dictionary, Type, Annotated,captures(In,DepH-DepT,SubH-SubT,Out)) =>
    expand_dictionary_keys(Dictionary,Schema,Dictionary_Expanded),
    inference_level_save(Saved_Level),
    findall(Candidate-Annotated0-captures(In,DepH-DepT0,SubH-SubT0,Out0)-Cand_Level,
            (   Captures0 = captures(In,DepH-DepT0,SubH-SubT0, Out0),
                candidate_subsumed_(Schema, Super, Candidate, Dictionary_Expanded),
                inference_level_set(0),
                check_type_candidate_(Schema,Prefixes,Dictionary_Expanded,Candidate,Annotated0,Captures0),
                inference_level_read(Cand_Level)
            ),
            Results),
    exclude(failed_candidate_result, Results, Successes),
    (   Successes = []
    ->  inference_level_set(Saved_Level),
        (   member(_-thrown(Error)-_-_, Results)
        ->  throw(Error)
        ;   (   [_-witness(Witness)-_-_] = Results
            ->  Annotated = witness(json{ '@type' : no_unique_type_for_document,
                                          'reason' : Witness,
                                          'document' : Dictionary})
            ;   Annotated = witness(json{ '@type' : no_unique_type_for_document,
                                          'document' : Dictionary})
            )
        )
    ;   split_cardinality_successes(Successes, Violating, Conforming),
        (   Conforming = []
        ->  Candidates = Violating
        ;   Candidates = Conforming
        ),
        findall(L, member(_-_-_-L, Candidates), Levels),
        min_list(Levels, Best_Level),
        findall(E, (member(E, Candidates), E = _-_-_-Best_Level), Best),
        (   Best = [Type-success(Annotated0)-captures(In,DepH-DepT,SubH-SubT,Out)-Best_Level]
        ->  put_dict(json{'@type' : Type}, Annotated0, Annotated1),
            Annotated = success(Annotated1),
            Combined is Saved_Level + Best_Level,
            inference_level_set(Combined)
        ;   inference_level_set(Saved_Level),
            maplist([C-_-_-_,C]>>true,Best,Types)
        ->  Annotated = witness(json{ '@type' : no_unique_type_for_document,
                                      'document' : Dictionary,
                                      'candidates' : Types})
        ;   Annotated = witness(json{ '@type' : no_unique_type_for_document,
                                      'document' : Dictionary})
        )
    ).

infer_type(Database, Dictionary, Type, Annotated) :-
    database_prefixes(Database, DB_Prefixes),
    default_prefixes(Default_Prefixes),
    Prefixes = (Default_Prefixes.put(DB_Prefixes)),
    infer_type(Database, Prefixes, Dictionary, Type, Annotated).

:- begin_tests(infer,[concurrent(true)]).
:- use_module(core(util/test_utils)).

multi('
{ "@base": "terminusdb:///data/",
  "@schema": "terminusdb:///schema#",
  "@type": "@context"}

{ "@type": "Class",
  "@id": "Multi",
  "set_decimal": { "@type" : "Set",
                   "@class" : "xsd:decimal" },
  "option_string": { "@type" : "Optional",
                     "@class" : "xsd:string" },
  "mandatory_string": "xsd:string",
  "mandatory_decimal": "xsd:decimal"
}

{ "@type" : "Class",
  "@id" : "MultiSub",
  "@subdocument" : [],
  "@key" : { "@type" : "Random"},
  "set_decimal": { "@type" : "Set",
                   "@class" : "xsd:decimal" },
  "option_string": { "@type" : "Optional",
                     "@class" : "xsd:string" },
  "mandatory_decimal": "xsd:decimal"
}

{ "@type" : "Class",
  "@id" : "HasSubdocument",
  "subdocument" : "MultiSub",
}

{ "@type" : "Class",
  "@id" : "NonUnique",
  "name" : "xsd:string"
}

{ "@type" : "Class",
  "@id" : "NonUniqueA",
  "@inherits" : "NonUnique"
}

{ "@type" : "Class",
  "@id" : "NonUniqueB",
  "@inherits" : "NonUnique"
}

{ "@type" : "Class",
  "@id" : "Mentions",
  "mentions" : "Mentioned"
}

{ "@type" : "Class",
  "@id" : "Mentioned",
  "thing" : "xsd:string"
}

{ "@type" : "Enum",
  "@id" : "Rocks",
  "@value" : [ "big", "medium", "small" ]
}

{ "@type" : "Enum",
  "@id" : "Gas",
  "@value" : [ "light", "medium", "heavy" ]
}

{ "@type" : "Class",
  "@id" : "Planet",
  "@oneOf" : { "rocks" : "Rocks",
               "gas" : "Gas" }
}

{ "@type" : "TaggedUnion",
  "@id" : "ThisOrThat",
  "this" : "Rocks",
  "that" : "Gas"
}

{ "@type" : "Class",
  "@id" : "UnitTest",
  "unit" : "sys:Unit"
}

{ "@type" : "Class",
  "@id" : "Person",
  "forename" : "xsd:string",
  "surname" : "xsd:string",
  "rival" : { "@type" : "Optional", "@class" : "Person" }
}

{ "@type" : "Class",
  "@id" : "EnumSet",
  "enum" : { "@type" : "Set", "@class" : "Rocks"}
}

{ "@type" : "Class",
  "@id" : "HasArray",
  "array" : { "@type" : "Array",
              "@class" : "Person",
              "@dimensions" : 2 }
}
').

test(infer_multi_success,
     [setup((setup_temp_store(State),
             test_document_label_descriptor(Desc),
             write_schema(multi,Desc)
            )),
      cleanup(teardown_temp_store(State))
     ]) :-

    Document =
    json{
        'set_decimal' : [1,3,3],
        'mandatory_string' : "asdf",
        'mandatory_decimal' : 30
    },
    open_descriptor(Desc,Database),
    infer_type(Database,Document,Type,success(Annotated)),

    Type = 'terminusdb:///schema#Multi',
    Annotated = json{'@id' : _,
                     '@type':'terminusdb:///schema#Multi',
                     'terminusdb:///schema#mandatory_decimal':
                     json{'@type':'http://www.w3.org/2001/XMLSchema#decimal',
                          '@value':30},
                     'terminusdb:///schema#mandatory_string':
                     json{'@type':'http://www.w3.org/2001/XMLSchema#string',
                          '@value':"asdf"},
                     'terminusdb:///schema#set_decimal':
                     json{'@container':"@set",
                          '@type' : 'http://www.w3.org/2001/XMLSchema#decimal',
                          '@value':[json{'@type':'http://www.w3.org/2001/XMLSchema#decimal',
                                         '@value':1},
                                    json{'@type':'http://www.w3.org/2001/XMLSchema#decimal',
                                         '@value':3},
                                    json{'@type':'http://www.w3.org/2001/XMLSchema#decimal',
                                         '@value':3}]}}.

test(infer_multisub_success,
     [setup((setup_temp_store(State),
             test_document_label_descriptor(Desc),
             write_schema(multi,Desc)
            )),
      cleanup(teardown_temp_store(State))
     ]) :-

    Document =
    json{
        subdocument : json{
                          'set_decimal' : [1,3,3],
                          'mandatory_decimal' : 30
                      }
    },
    open_descriptor(Desc,Database),
    infer_type(Database,Document,Type,success(Annotated)),

    Type = 'terminusdb:///schema#HasSubdocument',
    Annotated =
    json{'@id':_27242,
     '@type':'terminusdb:///schema#HasSubdocument',
     'terminusdb:///schema#subdocument':
     json{'@id':_27080,
          '@type':'terminusdb:///schema#MultiSub',
          'terminusdb:///schema#mandatory_decimal':
          json{'@type':'http://www.w3.org/2001/XMLSchema#decimal','@value':30},
          'terminusdb:///schema#set_decimal':
          json{'@container':"@set",'@type':'http://www.w3.org/2001/XMLSchema#decimal',
               '@value':[json{'@type':'http://www.w3.org/2001/XMLSchema#decimal','@value':1},
                         json{'@type':'http://www.w3.org/2001/XMLSchema#decimal','@value':3},
                         json{'@type':'http://www.w3.org/2001/XMLSchema#decimal','@value':3}]}}}.

test(infer_nonunique_failure,
     [setup((setup_temp_store(State),
             test_document_label_descriptor(Desc),
             write_schema(multi,Desc)
            )),
      cleanup(teardown_temp_store(State))
     ]) :-

    Document =
    json{
        name : "Goober"
    },
    open_descriptor(Desc,Database),
    infer_type(Database,Document,_Type,witness(Witness)),

    Witness = json{'@type':no_unique_type_for_document,
                   candidates:Candidates,
                   document:json{name:"Goober"}},
    sort(Candidates,['terminusdb:///schema#NonUnique',
                     'terminusdb:///schema#NonUniqueA',
                     'terminusdb:///schema#NonUniqueB']).

test(annotated_success,
     [setup((setup_temp_store(State),
             test_document_label_descriptor(Desc),
             write_schema(multi,Desc)
            )),
      cleanup(teardown_temp_store(State))
     ]) :-

    Document =
    json{
        '@type' : 'NonUnique',
        name : "Goober"
    },
    open_descriptor(Desc,Database),
    infer_type(Database,Document,Type,success(Annotated)),
    Type = 'terminusdb:///schema#NonUnique',
    Annotated = json{'@id' : _,
                     '@type':'terminusdb:///schema#NonUnique',
                     'terminusdb:///schema#name'
                     :json{'@type':'http://www.w3.org/2001/XMLSchema#string',
                           '@value':"Goober"}}.


test(reference_success,
     [setup((setup_temp_store(State),
             test_document_label_descriptor(Desc),
             write_schema(multi,Desc)
            )),
      cleanup(teardown_temp_store(State))
     ]) :-

    Document =
    json{
        mentions : "Mentioned/something_or_other"
    },
    open_descriptor(Desc,Database),
    infer_type(Database,Document,Type,success(Annotated)),
    Type = 'terminusdb:///schema#Mentions',
    Annotated = json{'@id':_,
                     '@type':'terminusdb:///schema#Mentions',
                     'terminusdb:///schema#mentions':
                     json{'@id':'terminusdb:///data/Mentioned/something_or_other',
                          '@type':"@id"}}.

scalar_or_set_inference('
{ "@base": "terminusdb:///data/",
  "@schema": "terminusdb:///schema#",
  "@type": "@context"}

{ "@type" : "Class",
  "@id" : "InferenceTarget" }

{ "@type" : "Class",
  "@id" : "ScalarMentions",
  "mentions" : "InferenceTarget" }

{ "@type" : "Class",
  "@id" : "SetMentions",
  "mentions" : { "@type" : "Set",
                 "@class" : "xsd:string" } }
').

test(infer_list_as_set_over_invalid_scalar_cardinality,
     [setup((setup_temp_store(State),
             test_document_label_descriptor(Desc),
             write_schema(scalar_or_set_inference,Desc)
            )),
      cleanup(teardown_temp_store(State))
     ]) :-

    Cases = [
        ["Target/one"],
        ["Target/one", "Target/one"],
        ["Target/one", "Target/two"]
    ],
    open_descriptor(Desc,Database),
    forall(
        member(Mentions, Cases),
        (   Document =
            json{
                mentions : Mentions
            },
            infer_type(Database,Document,Type,success(_)),
            Type = 'terminusdb:///schema#SetMentions'
        )).

scalar_only_inference('
{ "@base": "terminusdb:///data/",
  "@schema": "terminusdb:///schema#",
  "@type": "@context"}

{ "@type" : "Class",
  "@id" : "ScalarOnlyTarget" }

{ "@type" : "Class",
  "@id" : "ScalarOnlyMentions",
  "mentions" : "ScalarOnlyTarget" }

{ "@type" : "Class",
  "@id" : "OtherScalarOnlyMentions",
  "mentions" : "ScalarOnlyTarget" }
').

test(infer_list_error_survives_failed_inference,
     [setup((setup_temp_store(State),
             test_document_label_descriptor(Desc),
             write_schema(scalar_only_inference,Desc)
            )),
      cleanup(teardown_temp_store(State)),
      error(schema_check_failure(
                [witness{'@type':unexpected_list,
                         type:'terminusdb:///schema#ScalarOnlyTarget',
                         value:["Target/one"]}]),
            _)
     ]) :-

    Document =
    json{
        mentions : ["Target/one"]
    },
    open_descriptor(Desc,Database),
    infer_type(Database,Document,_,_).

abstract_nested_inference('
{ "@base": "terminusdb:///data/",
  "@schema": "terminusdb:///schema#",
  "@type": "@context"}

{ "@type" : "Class",
  "@id" : "Entity",
  "@abstract" : [],
  "name" : { "@type" : "Optional",
             "@class" : "xsd:string" } }

{ "@type" : "Class",
  "@id" : "Person",
  "@inherits" : "Entity" }

{ "@type" : "Class",
  "@id" : "Holder",
  "entity" : "Entity" }
').

test(infer_nested_concrete_subclass_of_abstract_field,
     [setup((setup_temp_store(State),
             test_document_label_descriptor(Desc),
             write_schema(abstract_nested_inference,Desc)
            )),
      cleanup(teardown_temp_store(State))
     ]) :-

    Document =
    json{
        '@type' : 'Holder',
        entity : json{ name : "Aelfred" }
    },
    open_descriptor(Desc,Database),
    infer_type(Database,Document,Type,success(Annotated)),

    Type = 'terminusdb:///schema#Holder',
    get_dict('terminusdb:///schema#entity', Annotated, Entity),
    get_dict('@type', Entity, 'terminusdb:///schema#Person').

test(reify_nested_abstract_class,
     [setup((setup_temp_store(State),
             test_document_label_descriptor(Desc),
             write_schema(abstract_nested_inference,Desc)
            )),
      cleanup(teardown_temp_store(State)),
      error(schema_check_failure(
                [witness{'@type':reifying_abstract_class,
                         class:'terminusdb:///schema#Entity',
                         subject:unknown}]),
            _)
     ]) :-

    Document =
    json{
        '@type' : 'Holder',
        entity : json{ '@type' : 'Entity',
                       name : "Aelfred" }
    },
    open_descriptor(Desc,Database),
    infer_type(Database,Document,_,_).

test(expanded_enum,
     [setup((setup_temp_store(State),
             test_document_label_descriptor(Desc),
             write_schema(multi,Desc)
            )),
      cleanup(teardown_temp_store(State))
     ]) :-
    open_descriptor(Desc,Database),

    Document =
    json{
        rocks : 'terminusdb:///schema#Rocks/big'
    },
    infer_type(Database,Document,Type,success(_)),
    Type = 'terminusdb:///schema#Planet'.

test(planet_choice,
     [setup((setup_temp_store(State),
             test_document_label_descriptor(Desc),
             write_schema(multi,Desc)
            )),
      cleanup(teardown_temp_store(State))
     ]) :-
    open_descriptor(Desc,Database),

    Document =
    json{
        rocks : "big"
    },
    infer_type(Database,Document,Type,success(Annotated0)),

    Type = 'terminusdb:///schema#Planet',
    Annotated0 = json{'@id':_,
                      '@type':'terminusdb:///schema#Planet',
                      'terminusdb:///schema#rocks':
                      json{ '@type' : "@id",
                            '@id' : 'terminusdb:///schema#Rocks/big'
                          }},
    Document1 =
    json{
        gas : "light"
    },
    infer_type(Database,Document1,Type1,success(Annotated1)),
    Type1 = 'terminusdb:///schema#Planet',
    Annotated1 = json{'@id':_,
                      '@type':'terminusdb:///schema#Planet',
                      'terminusdb:///schema#gas':
                      json{'@type' : "@id",
                           '@id' : 'terminusdb:///schema#Gas/light'}},

    Document2 =
    json{
        rocks : "big",
        gas : "light"
    },
    infer_type(Database,Document2,_,Result2),

    Result2 =
    witness(
        json{'@type':no_unique_type_for_document,
             document:json{gas:"light",rocks:"big"},
             reason:
             json{'@type':choice_has_too_many_answers,
                  choice:json{ 'terminusdb:///schema#gas':
                               json{ '@id':'terminusdb:///schema#Gas',
									 '@type':'http://terminusdb.com/schema/sys#Enum',
									 '@values':[ 'terminusdb:///schema#Gas/light',
												 'terminusdb:///schema#Gas/medium',
												 'terminusdb:///schema#Gas/heavy'
											   ]
								   },
							   'terminusdb:///schema#rocks':
                               json{ '@id':'terminusdb:///schema#Rocks',
									 '@type':'http://terminusdb.com/schema/sys#Enum',
									 '@values':[ 'terminusdb:///schema#Rocks/big',
												 'terminusdb:///schema#Rocks/medium',
												 'terminusdb:///schema#Rocks/small'
											   ]
								   }
							 },
                  document:json{'terminusdb:///schema#gas':"light",
                                'terminusdb:///schema#rocks':"big"}}}),

    Document3 =
    json{
        rocks : "not a rock"
    },

    infer_type(Database,Document3,_,Result3),
    Result3 =
    witness(json{'@type':no_unique_type_for_document,
                 document:json{rocks:"not a rock"},
                 reason:json{'terminusdb:///schema#rocks':
                             json{'@type':not_a_valid_enum,
                                  enum:'terminusdb:///schema#Rocks',
                                  value:"not a rock"}}}),

    Document4 =
    json{
        '@type' : "Planet",
        rocks : "not a rock"
    },

    infer_type(Database,Document4,_,Result4),
    Result4 =
    witness(json{'terminusdb:///schema#rocks':
                 json{'@type':not_a_valid_enum,
                      enum:'terminusdb:///schema#Rocks',
                      value:"not a rock"}}).

test(this_or_that,
     [setup((setup_temp_store(State),
             test_document_label_descriptor(Desc),
             write_schema(multi,Desc)
            )),
      cleanup(teardown_temp_store(State))
     ]) :-
    open_descriptor(Desc,Database),

    Document =
    json{
        this : "big"
    },
    infer_type(Database,Document,Type,success(Annotated)),
    Type = 'terminusdb:///schema#ThisOrThat',

    Annotated = json{'@id':_,
                     '@type':'terminusdb:///schema#ThisOrThat',
                     'terminusdb:///schema#this':
                     json{ '@id' : 'terminusdb:///schema#Rocks/big',
                           '@type' : "@id"}}.

test(unit,
     [setup((setup_temp_store(State),
             test_document_label_descriptor(Desc),
             write_schema(multi,Desc)
            )),
      cleanup(teardown_temp_store(State))
     ]) :-
    open_descriptor(Desc,Database),

    Document =
    json{
        unit : []
    },
    infer_type(Database,Document,Type,
               success(json{'@id':_,
                            '@type':'terminusdb:///schema#UnitTest',
                            'terminusdb:///schema#unit':[]})),
    Type = 'terminusdb:///schema#UnitTest'.


test(capture_ref,
     [setup((setup_temp_store(State),
             test_document_label_descriptor(Desc),
             write_schema(multi,Desc)
            )),
      cleanup(teardown_temp_store(State))
     ]) :-
    open_descriptor(Desc,Database),

    Document0 =
    json{
        '@type':"Person",
        '@capture' : "Id_Tom",
        forename : "Tom",
        surname : "Sawyer"
    },

    empty_assoc(In),
    database_prefixes(Database,Prefixes),
    infer_type(Database,Prefixes,Document0,Type0,success(Result0),captures(In,[]-[],[]-[],Out)),
    assoc_to_list(Out,["Id_Tom"-Tom]),

    Type0 = 'terminusdb:///schema#Person',
    Result0 = json{ '@id': Tom1,
                    '@capture':"Id_Tom",
				    '@type':'terminusdb:///schema#Person',
				    'terminusdb:///schema#forename':
                    json{ '@type':'http://www.w3.org/2001/XMLSchema#string',
						  '@value':"Tom"
					    },
				    'terminusdb:///schema#surname':
                    json{ '@type':'http://www.w3.org/2001/XMLSchema#string',
						  '@value':"Sawyer"
					    }
				  },
    Tom1 == Tom,
    Document1 =
    json{ '@type': "Person",
          forename: "Jerry",
          surname: "Lewis",
          rival: json{'@ref': "Id_Tom"} },

    infer_type(Database,Prefixes,Document1,Type1,success(Result1),captures(Out,Dep2H-Dep2T,[]-[],Out)),
    Dep2T = [],
    Dep2H = [Tom2],
    Tom2 == Tom,
    Type1 = 'terminusdb:///schema#Person',
    Result1 = json{ '@id':_,
                    '@type':'terminusdb:///schema#Person',
	                'terminusdb:///schema#forename':
                    json{ '@type':'http://www.w3.org/2001/XMLSchema#string',
						  '@value':"Jerry"
						},
	                'terminusdb:///schema#rival':
                    json{ '@ref':"Id_Tom",
                          '@id' : Tom3,
						  '@type':"@id"
					    },
	                'terminusdb:///schema#surname':
                    json{ '@type':'http://www.w3.org/2001/XMLSchema#string',
						  '@value':"Lewis"
						}
	              },
    Tom3 == Tom.

test(infer_enum_set,
     [setup((setup_temp_store(State),
             test_document_label_descriptor(Desc),
             write_schema(multi,Desc)
            )),
      cleanup(teardown_temp_store(State))
     ]) :-
    open_descriptor(Desc,Database),

    Document1 = json{
        enum : ["big", "medium", "small"]
    },

    infer_type(Database,Document1,Type1,Result),

    Result =
    success(
        json{'@id': _,
             '@type':'terminusdb:///schema#EnumSet',
             'terminusdb:///schema#enum':
             json{'@container':"@set",
                  '@type' : 'terminusdb:///schema#Rocks',
                  '@value':[json{'@id':'terminusdb:///schema#Rocks/big',
                                 '@type':"@id"},
                            json{'@id':'terminusdb:///schema#Rocks/medium',
                                 '@type':"@id"},
                            json{'@id':'terminusdb:///schema#Rocks/small',
                                 '@type':"@id"}]}}),
    Type1 = 'terminusdb:///schema#EnumSet'.

test(system_capability,
     [setup((setup_temp_store(State)
            )),
      cleanup(teardown_temp_store(State))
     ]) :-

    open_descriptor(system_descriptor{},System_Database),
    Document = json{'@id':"Capability/server_access",
                    '@type':"Capability",
                    role:"Role/admin",
                    scope:"Organization/admin"},
    !,
    infer_type(System_Database,Document,Type,Result),
    Type = 'http://terminusdb.com/schema/system#Capability',
    Result = success(
                 json{'@id':'terminusdb://system/data/Capability/server_access',
                      '@type':'http://terminusdb.com/schema/system#Capability',
                      'http://terminusdb.com/schema/system#role':
                      json{'@container':"@set",
                           '@type' : 'http://terminusdb.com/schema/system#Role',
                           '@value':[json{'@id':'terminusdb://system/data/Role/admin',
                                          '@type':"@id"}]},
                 'http://terminusdb.com/schema/system#scope':
                 json{'@id':'terminusdb://system/data/Organization/admin',
                      '@type':"@id"}}).


test(array_of_obj,
     [setup((setup_temp_store(State),
             test_document_label_descriptor(Desc),
             write_schema(multi,Desc)
            )),
      cleanup(teardown_temp_store(State))
     ]) :-
    open_descriptor(Desc,Database),
    Document =
    json{
        array : [
            [ json{ forename: "Jerry",
                    surname: "Lewis"},
              json{ forename: "Jerry",
                    surname: "Lewis"}
            ]
        ]
    },
    infer_type(Database,Document,Type,Result),

    Type = 'terminusdb:///schema#HasArray',
    Result = success(
                 json{'@id':_,
                      '@type':'terminusdb:///schema#HasArray',
                      'terminusdb:///schema#array':
                      json{'@container':"@array",'@dimensions':2,
                           '@type':'terminusdb:///schema#Person',
                           '@value':
                           [[json{'@id':_,
                                  '@type':'terminusdb:///schema#Person',
                                  'terminusdb:///schema#forename':
                                  json{'@type':'http://www.w3.org/2001/XMLSchema#string',
                                       '@value':"Jerry"},
                                  'terminusdb:///schema#surname':
                                  json{'@type':'http://www.w3.org/2001/XMLSchema#string',
                                       '@value':"Lewis"}},
                             json{'@id':_,'@type':'terminusdb:///schema#Person',
                                  'terminusdb:///schema#forename':
                                  json{'@type':'http://www.w3.org/2001/XMLSchema#string',
                                       '@value':"Jerry"},
                                  'terminusdb:///schema#surname':
                                  json{'@type':'http://www.w3.org/2001/XMLSchema#string',
                                       '@value':"Lewis"}}]]}}).


test(array_of_obj_failure,
     [setup((setup_temp_store(State),
             test_document_label_descriptor(Desc),
             write_schema(multi,Desc)
            )),
      cleanup(teardown_temp_store(State))
     ]) :-
    open_descriptor(Desc,Database),
    Document =
    json{
        array : [
            [ json{ forename: "Jerry",
                    surname: "Lewis"},
              json{ rock: "big"}
            ]
        ]
    },
    infer_type(Database,Document,_,Result),

    Result = witness(
                 json{'@type':no_unique_type_for_document,
                      document:
                      json{array:[[json{forename:"Jerry",surname:"Lewis"},
                                   json{rock:"big"}]]},
                      reason:json{'@type':no_unique_type_for_document,
                                  document:json{rock:"big"}}}).

test(obj_captures,
     [setup((setup_temp_store(State),
             test_document_label_descriptor(Desc),
             write_schema(multi,Desc)
            )),
      cleanup(teardown_temp_store(State))
     ]) :-
    open_descriptor(Desc,Database),
    Document =
    json{ forename: "Jerry",
          surname: "Lewis"},
    database_prefixes(Database,Prefixes),
    empty_assoc(In),
    infer_type(Database,Prefixes,Document,_Type,_Result,captures(In,H-T,[]-[],Out)),
    H == T,
    In == Out.

test(obj_captures_has_capture,
     [setup((setup_temp_store(State),
             test_document_label_descriptor(Desc),
             write_schema(multi,Desc)
            )),
      cleanup(teardown_temp_store(State))
     ]) :-
    open_descriptor(Desc,Database),
    Document =
    json{ '@capture' : "Jer-Bear",
          forename: "Jerry",
          surname: "Lewis"},
    database_prefixes(Database,Prefixes),
    empty_assoc(In),
    infer_type(Database,Prefixes,Document,_Type,success(Result),captures(In,H-T,[]-[],Out)),
    T = [],
    H = [],
    assoc_to_list(Out,["Jer-Bear"-Jer]),
    get_dict('@id', Result, Jer1),
    Jer == Jer1.

test(array_of_obj_captures,
     [setup((setup_temp_store(State),
             test_document_label_descriptor(Desc),
             write_schema(multi,Desc)
            )),
      cleanup(teardown_temp_store(State))
     ]) :-
    open_descriptor(Desc,Database),
    Document =
    json{
        array : [
            [ json{ forename: "Jerry",
                    surname: "Lewis"},
              json{ forename: "Jerry",
                    surname: "Lewis"}
            ]
        ]
    },
    database_prefixes(Database,Prefixes),
    empty_assoc(In),
    infer_type(Database,Prefixes,Document,_Type,_Result,captures(In,H-T,[]-[],Out)),
    In == Out,
    H == T.

test(interval_instant_specificity) :-
    % An instant lexical satisfies an interval type only as a degenerate
    % [t,t] range: level 5, below the exact instant-type match at 4.
    cast_specificity('2026-01-01T00:00:00','xdd:dateTimeInterval',5),
    cast_specificity('2026-12-31','xdd:dateTimeInterval',5),
    cast_specificity('2026-01-01T00:00:00','xsd:dateTime',4),
    cast_specificity('2026-12-31','xsd:date',4),
    % A true 'A/B' interval lexical keeps the normal other-typed level.
    cast_specificity('2020-01-01/2021-01-01','xdd:dateTimeInterval',4),
    % The expanded URI behaves identically to the prefixed form.
    cast_specificity('2026-01-01T00:00:00',
                     'http://terminusdb.com/schema/xdd#dateTimeInterval',5).

test(inference_level_accumulator) :-
    inference_level_set(0),
    inference_level_note(3),
    inference_level_note(4),
    inference_level_read(Level),
    Level == 7,
    inference_level_save(Saved),
    Saved == 7,
    inference_level_read(Zeroed),
    Zeroed == 0,
    inference_level_set(Saved),
    inference_level_read(Restored),
    Restored == 7,
    inference_level_set(0).

test(inference_level_thread_isolation) :-
    inference_level_set(0),
    thread_create((   inference_level_set(100),
                      inference_level_note(5),
                      inference_level_read(Worker),
                      thread_exit(Worker)
                  ),
                  Id, []),
    thread_join(Id, exited(Worker_Level)),
    assertion(Worker_Level == 105),
    inference_level_read(Mine),
    assertion(Mine == 0),
    inference_level_set(0).

:- end_tests(infer).
