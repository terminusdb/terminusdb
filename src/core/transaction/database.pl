:- module(database,[
              query_context_transaction_objects/2,
              run_transactions/3,
              run_transactions/4,
              retry_transaction/2,
              with_transaction/3,
              with_transaction/4,
              pre_transaction_tabling/0,
              post_transaction_tabling/0,
              infer_migrations_for_commit/4,
              graph_inserts_deletes/3,
              transaction_object_database_key/2,
              reset_transaction_object_graph_descriptors/1,
              reset_transaction_objects_graph_descriptors/1,
              assert_data_version_at_commit/2,
              assert_options_data_version_guards/1,
              throw_data_version_cas_lost/2
          ]).

/** <module> Implementation of database graph management
 *
 * This module helps other modules with the representation of databases and
 * their associated graphs by bundling them as objects with some convenience
 * operators and accessors.
 *
 * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * */

:- use_module(core(transaction/descriptor)).
:- use_module(core(transaction/validate)).
:- use_module(core(util)).
:- use_module(core(util/utils)).
:- use_module(core(triple), [xrdf_added/4, xrdf_deleted/4,
                            safe_open_named_graph/3, storage/1,
                            organization_database_name/3,
                            system_instance_name/1]).
:- use_module(core(plugins)).
:- use_module(core(document/migration)).
:- use_module(core(document/meta_commit_queue)).

:- use_module(config(terminus_config), [max_transaction_retries/1]).

:- use_module(library(lists)).
:- use_module(library(prolog_stack)).
:- use_module(library(plunit)).
:- use_module(library(apply)).
:- use_module(library(apply_macros)).
:- use_module(library(yall)).
:- use_module(library(random)).
:- use_module(library(terminus_store)).
:- use_module(library(aggregate)).
:- use_module(library(option)).

descriptor_database_name(Descriptor, 'terminusdb:///system/data/_system') :-
    system_descriptor{} = Descriptor,
    !.
% NOTE: Do these two make any sense?
descriptor_database_name(Descriptor, ID) :-
    id_descriptor{ instance : ID } = Descriptor.
descriptor_database_name(Descriptor, Label) :-
    label_descriptor{ instance : Label } = Descriptor.
descriptor_database_name(Descriptor, Name) :-
    database_descriptor{ organization_name : _,
                         database_name : Name } = Descriptor,
    !.
descriptor_database_name(Descriptor, Name) :-
    repository_descriptor{ repository_name : _,
                           database_descriptor : DB_Descriptor} = Descriptor,
    !,
    descriptor_database_name(DB_Descriptor, Name).
descriptor_database_name(Descriptor, Name) :-
    branch_descriptor{ branch_name : _,
                       repository_descriptor : Repo_Descriptor } = Descriptor,
    !,
    descriptor_database_name(Repo_Descriptor, Name).

transaction_database_name(Transaction, Name) :-
    descriptor_database_name(Transaction.descriptor, Name).

same_hierarchy(Transaction1, Transaction2) :-
    transaction_database_name(Transaction1,Name),
    transaction_database_name(Transaction2,Name).

partition_by_root(Transaction_Objects, Partitions) :-
    partition_by_root_(Transaction_Objects, [], Partitions).

partition_by_root_([], Partitions, Partitions).
partition_by_root_([Transaction|Tail], Partitions_So_Far, Final) :-
    select(Partition, Partitions_So_Far, [Transaction|Partition], Partitions),
    Partition = [Partition_Transaction|_],
    \+ memberchk(Transaction, Partition),
    same_hierarchy(Transaction, Partition_Transaction),
    !,
    partition_by_root_(Tail,Partitions,Final).
partition_by_root_([Transaction|Tail], Partitions_So_Far, Final) :-
    % A new partition
    partition_by_root_(Tail, [[Transaction]|Partitions_So_Far], Final).

/**
 * multi_transaction(Query_Context) is semidet.
 *
 * Is true if we more than one database - this makes rollback consistency impossible.
 */
multi_transaction(Query_Context) :-
    Transaction_Objects = Query_Context.transaction_objects,
    partition_by_root(Transaction_Objects, Partitions),
    length(Partitions, N),
    N \= 1.


read_write_obj_already_committed(RW_Obj) :-
    read_write_obj{ descriptor: _Descriptor,
                    write: Layer_Builder } :< RW_Obj,
    nonvar(Layer_Builder),
    builder_committed(Layer_Builder).

already_committed(Transaction_Object) :-
    Instance_Objects = Transaction_Object.instance_objects,
    exists(read_write_obj_already_committed,Instance_Objects).
already_committed(Transaction_Object) :-
    Schema_Objects = Transaction_Object.schema_objects,
    exists(read_write_obj_already_committed,Schema_Objects).
already_committed(Transaction_Object) :-
    Inference_Objects = Transaction_Object.inference_objects,
    exists(read_write_obj_already_committed,Inference_Objects).

/*
 * partial_commits(Query_Context) is semidet
 *
 * Is true if we are a partial commit. i.e. bad.
 */
partial_commits(Query_Context) :-
    exists(already_committed, Query_Context.transaction_objects).

slot_size(2).
slot_coefficient(0.5).
slot_time(0.1).

/*
 * compute_backoff(Count, Time) is det.
 *
 * Computes the number of seconds to back off from a transaction
 */
compute_backoff(Count, Time) :-
    slot_size(Slot),
    slot_coefficient(C),
    % Exponential backoff with jitter. Cap the slot count so that even
    % 10 retries complete within roughly 10 seconds (slot_time=0.1s,
    % so max_slots=10 gives a 1s upper bound per retry).
    MaxSlots is 10,
    Slots0 is floor(C * (Slot ** Count)) + 1,
    Slots is min(Slots0, MaxSlots),
    random(0,Slots,This_Slot),
    slot_time(Slot_Time),
    Time is This_Slot * Slot_Time.

reset_read_write_obj(Read_Write_Obj, Map, New_Map) :-
    Descriptor = (Read_Write_Obj.descriptor),
    nb_set_dict(read, Read_Write_Obj, _),
    nb_set_dict(write, Read_Write_Obj, _),
    nb_set_dict(backlinks, Read_Write_Obj, []),
    nb_set_dict(triple_update, Read_Write_Obj, false),
    (   get_dict(commit_type, Descriptor, _)
    ->  nb_set_dict(commit_type, Descriptor, _)
    ;   true),

    open_read_write_obj(Read_Write_Obj.descriptor,Read_Write_Obj, Map, New_Map).

reset_transaction_object_graph_descriptors(Transaction_Object, Map, New_Map) :-
    transaction_object{
        instance_objects : Instance_Objects,
        schema_objects : Schema_Objects,
        inference_objects : Inference_Objects
    } :< Transaction_Object,

    (   get_dict(parent,Transaction_Object,Parent_Transaction)
    ->  reset_transaction_object_graph_descriptors(Parent_Transaction, Map, Map1)
    ;   Map1 = Map),

    mapm(reset_read_write_obj, Instance_Objects, Map1, Map2),
    mapm(reset_read_write_obj, Schema_Objects, Map2, Map3),
    mapm(reset_read_write_obj, Inference_Objects, Map3, New_Map).

/**
 *
 */
reset_transaction_objects_graph_descriptors(Transaction_Objects) :-
    mapm(reset_transaction_object_graph_descriptors, Transaction_Objects, [], _).

reset_transaction_object_graph_descriptors(Transaction_Object) :-
    reset_transaction_object_graph_descriptors(Transaction_Object, [], _).

/**
 * reset_query_context(Query_Context) is semidet.
 *
 * Attempts to re-open a query context.
 */
reset_query_context(Query_Context) :-
    reset_transaction_objects_graph_descriptors(
        Query_Context.transaction_objects
    ).

/**
 * retry_transaction(Query_Context, Recount_Number) is nondet.
 *
 * Retry transaction sets up some number of choice points for
 * retrying a transaction together with a back-off strategy.
 *
 * If it is impossible to back out of a transaction (partial commits
 * in the case of multi-database transactions), we instead through an error and
 * complain.
 *
 * WARNING: This is a side-effecting operation
 */
retry_transaction(Query_Context, Transaction_Retry_Count) :-
    max_transaction_retries(Max_Transaction_Retries),

    between(0, Max_Transaction_Retries, Transaction_Retry_Count),

    % If we are > 0, we have actually failed at least once.
    (   Transaction_Retry_Count > 0
    ->  (   multi_transaction(Query_Context),
            partial_commits(Query_Context)
        ->  throw(error(multi_transaction_error("We are in a multi transaction which has partially commited"),context(retry_transaction/1,Query_Context)))
        ;   true),
        % This is side-effecting!!!
        reset_query_context(Query_Context),
        compute_backoff(Transaction_Retry_Count,BackOff),
        sleep(BackOff)
    ;   true).


pre_transaction_tabling :-
    true.

post_transaction_tabling :-
    abolish_trampoline,
    abolish_private_tables.

abolish_trampoline :-
    retractall(woql_compile:defined_predicate(_)),
    retractall(woql_compile:trampoline_(_,_)).

/**
 * with_transaction(+Query_Context, +Body, -Meta_Data) is semidet.
 *
 * Performs a transaction after Body is run.
 *
 * The body is assumed semidet.
 */
:- meta_predicate with_transaction(?,0,?,+).
:- meta_predicate with_transaction(?,0,?).
with_transaction(Query_Context,Body,Meta_Data) :-
    with_transaction(Query_Context,Body,Meta_Data, []).

with_transaction(Query_Context,
                 Body,
                 Meta_Data,
                 Options) :-
    setup_call_cleanup(
        pre_transaction_tabling,
        with_transaction_(Query_Context,Body,Meta_Data,Options),
        post_transaction_tabling % Do some cleanup of schema compilation etc.
    ).

with_transaction_(Query_Context,
                  Body,
                  Meta_Data,
                  Options) :-
    retry_transaction(Query_Context, Transaction_Retry_Count),
    (   catch(call(Body), fail_transaction,
              (   nb_setval(transaction_retry_signal, true),
                  fail
              ))
    ->  (   nb_current(transaction_retry_signal, true)
        ->  fail                     % retry on fail_transaction
        ;   query_context_transaction_objects(Query_Context, Transactions),
            run_transactions(Transactions,(Query_Context.all_witnesses),Meta_Data0,Options),
            !, % No going back now!
            Meta_Data = (Meta_Data0.put(_{transaction_retry_count : Transaction_Retry_Count}))
        )
    ;   (   nb_current(transaction_retry_signal, true)
        ->  fail                     % retry on fail_transaction
        ;   !, fail                  % normal body failure: fail immediately
        )
    ).
with_transaction_(_,
                  _,
                  _,
                  Options) :-
    % a versioned write whose retries ran out may simply have lost the race:
    % re-check the precondition so it surfaces as 400, not a spurious 500
    (   option(data_version_guard(Descriptor-Requested), Options),
        Requested \= no_data_version
    ->  open_descriptor(Descriptor, Fresh_Transaction),
        transaction_data_version(Fresh_Transaction, Actual),
        compare_data_versions(Requested, Actual)
    ;   true),
    throw(error(transaction_retry_exceeded, _)).

:- use_module(core(util/test_utils)).
:- use_module(library(json)).
/*
 * run_transactions(Transaction, All_Witnesses, Meta_Data) is det.
 *
 * Run all transactions and throw errors with witnesses.
 */
run_transactions(Transactions, All_Witnesses, Meta_Data) :-
    run_transactions(Transactions, All_Witnesses, Meta_Data,[]).

/*

Options include
* inside_migration: whether we ourselves are a migration transaction
* require_migration: whether we should throw an error if no migration can be established
* allow_destructive_migration: whether we should allow strengthening migrations

 */
transaction_object_database_key(Transaction_Object, Key) :-
    get_dict(descriptor, Transaction_Object, Descriptor),
    (   database_descriptor{organization_name: _,
                          database_name: _} = Descriptor
    ->  meta_commit_queue:database_descriptor_key(Descriptor, Key)
    ;   system_descriptor{} = Descriptor
    ->  meta_commit_queue:system_meta_lock_key(Key)
    ;   get_dict(parent, Transaction_Object, Parent)
    ->  transaction_object_database_key(Parent, Key)
    ;   fail
    ).

/*
 * assert_options_data_version_guards(+Options) is det.
 *
 * Run the commit-time data-version assertion for a data_version_guard(Descriptor-
 * Requested) option, inside the meta-commit lock. Absent option is a no-op.
 */
assert_options_data_version_guards(Options) :-
    (   is_dict(Options)
    ->  (   get_dict(data_version_guard, Options, Descriptor-Requested)
        ->  assert_data_version_at_commit(Descriptor, Requested)
        ;   true)
    ;   option(data_version_guard(Descriptor-Requested), Options)
    ->  assert_data_version_at_commit(Descriptor, Requested)
    ;   true
    ).

/*
 * retract_unconsumed_label_versions(+Options) is det.
 *
 * expected_label_version/4 records are one-shot CAS preconditions: installed
 * by assert_options_data_version_guards/1 and consumed by the label's head
 * update in commit_validation_object/2. A record that survives the locked
 * section — a guard that passed but whose commit then threw, or a label no
 * validation writes — arms a later foreign commit's CAS with a version that
 * commit never requested, surfacing as a phantom data_version_mismatch on an
 * unversioned write. Retraction is scoped to this run's guarded labels: a
 * concurrent commit's pending precondition on another label is untouched.
 */
retract_unconsumed_label_versions(Options) :-
    forall(
        data_version_guard_label(Options, Label),
        retractall(data_version:expected_label_version(Label, _, _, _))
    ).

data_version_guard_label(Options, Label) :-
    (   is_dict(Options)
    ->  get_dict(data_version_guard, Options, Descriptor-_)
    ;   option(data_version_guard(Descriptor-_), Options)
    ),
    root_label_name(Descriptor, Label).

/*
 * assert_data_version_at_commit(+Descriptor, +Requested_Data_Version) is det.
 *
 * The authoritative data-version check. head/3 is captured FIRST as the
 * expected label version for the nb_force_set_head/3 CAS at commit; a fresh
 * descriptor read is verified SECOND; the expectation is recorded only once
 * the compare passes, so a rejected guard never leaves a stale CAS
 * precondition behind. Capture-first keeps the expected version <= the
 * verified state: a foreign commit landing between the two either fails the
 * fresh read (data_version_mismatch, thrown, no retry) or loses the CAS
 * (fail -> retry -> re-assert).
 */
assert_data_version_at_commit(Descriptor, Requested) :-
    Requested \= no_data_version,
    !,
    root_label_name(Descriptor, Composite),
    storage(Store),
    safe_open_named_graph(Store, Composite, Graph),
    head(Graph, _Layer, Expected_Version),
    open_descriptor(Descriptor, Fresh_Transaction),
    transaction_data_version(Fresh_Transaction, Actual),
    compare_data_versions(Requested, Actual),
    record_expected_label_version(Composite, Expected_Version, Descriptor, Requested).
assert_data_version_at_commit(_, _).

/**
 * throw_data_version_cas_lost(+Descriptor, +Requested) is det.
 *
 * Called when a versioned label CAS loses inside the commit lock: the head
 * moved between the locked verify and the head update. Builders are already
 * committed at this point, so a retry cannot help; surface the stale
 * precondition as data_version_mismatch (-> 400) instead. A CAS loss while
 * the data version is still current is a genuine commit failure (-> 500).
 */
throw_data_version_cas_lost(Descriptor, Requested) :-
    (   open_descriptor(Descriptor, Fresh_Transaction),
        transaction_data_version(Fresh_Transaction, Actual),
        Actual \= Requested
    ->  throw(error(data_version_mismatch(Requested, Actual), _))
    ;   throw(error(data_version_cas_lost(Requested), _))
    ).

/*
 * root_label_name(+Descriptor, -Label_Name) is semidet.
 *
 * The named-graph label whose version covers the descriptor's data version.
 */
root_label_name(Descriptor, Composite) :-
    (   database_descriptor{organization_name: Organization,
                          database_name: DB} :< Descriptor
    ->  organization_database_name(Organization, DB, Composite)
    ;   repository_descriptor{database_descriptor: Database_Descriptor} :< Descriptor
    ->  root_label_name(Database_Descriptor, Composite)
    ;   branch_descriptor{repository_descriptor: Repository_Descriptor} :< Descriptor
    ->  root_label_name(Repository_Descriptor, Composite)
    ;   commit_descriptor{repository_descriptor: Repository_Descriptor} :< Descriptor
    ->  root_label_name(Repository_Descriptor, Composite)
    ;   label_descriptor{instance: Instance_Label} :< Descriptor
    ->  Composite = Instance_Label
    ;   system_descriptor{} :< Descriptor
    ->  system_instance_name(Composite)
    ).

run_transactions(Transactions, All_Witnesses, Meta_Data, Options) :-
    transaction_objects_to_validation_objects(Transactions, Validations),
    (   option(inside_migration(true), Options)
    ->  maplist([V, V0]>>put_dict(_{inside_migration:true}, V, V0),
                Validations, Validations0),
        Inference_Metadata=_{}
    ;   infer_migrations_for_commit(Validations,Validations0,Inference_Metadata,Options)
    ),
    validate_validation_objects(Validations0, All_Witnesses, Witnesses),

    (   Witnesses = []
    ->  true
    ;   throw(error(schema_check_failure(Witnesses),_))),

    findall(Witness,
            pre_commit_hook(Validations0, Witness),
            Hook_Witnesses),
    (   Hook_Witnesses = []
    ->  true
    ;   throw(error(schema_check_failure(Hook_Witnesses),_))),

    findall(Key,
            (   member(Transaction, Transactions),
                transaction_object_database_key(Transaction, Key)
            ),
            Keys),
    sort(Keys, Sorted_Keys),

    % Serialize the actual _meta commits and graph head updates. The lock is
    % released before post_commit_hook so that plugins (such as the auto-
    % optimizer) do not deadlock trying to acquire the same lock.
    with_meta_commit_locks(
        Sorted_Keys,
        call_cleanup(
            (   assert_options_data_version_guards(Options),
                commit_validation_objects(Validations0, Committed)
            ),
            retract_unconsumed_label_versions(Options)
        )
    ),
    % Use the original validations before any potential schema migration
    collect_validations_metadata(Validations, Validation_Meta_Data),
    collect_commit_metadata(Committed, Commit_Meta_Data),
    put_dict(Validation_Meta_Data, Commit_Meta_Data, Meta_Data0),
    put_dict(Inference_Metadata, Meta_Data0, Meta_Data),
    ignore(forall(post_commit_hook(Validations0, Meta_Data), true)).

no_schema_changes_for_validation(Validation) :-
    member(Schema_Object,(Validation.schema_objects)),
    (Schema_Object.changed) = false.

no_schema_changes(Validations) :-
    forall(
        member(Validation, Validations),
        no_schema_changes_for_validation(Validation)
    ).

infer_migrations_for_commit(Validations,Validations,_{},Options) :-
    option(skip_migration_inference(true), Options),
    !.
infer_migrations_for_commit(Validations,Validations,_{},_Options) :-
    no_schema_changes(Validations),
    !.
infer_migrations_for_commit(Validations0,Validations1,Meta_Data,Options) :-
    (   option(require_migration(true), Options)
    ->  do_or_die(
            (   option(allow_destructive_migration(true), Options)
            ->  infer_arbitrary_migration(Validations0, Validations1, Meta_Data)
            ;   infer_weakening_migration(Validations0, Validations1, Meta_Data)),
            error(no_inferrable_migration, _))
    ;   option(allow_destructive_migration(true), Options)
    ->  infer_arbitrary_migration(Validations0, Validations1, Meta_Data)
    ;   infer_weakening_migration(Validations0, Validations1, Meta_Data),
        % A migration on record says that it left the documents fitting.
        forall(member(Validation, Validations1),
               get_dict(schema_concerns, Validation, []))
    ->  true
    ;   Validations0 = Validations1,
        Meta_Data = _{}
    ).

/* Note: This should not exist */
graph_inserts_deletes(Graph, I, D) :-
    graph_validation_obj{ changed: Value } :< Graph,
    (   ground(Value),
        Value = true
    ;   var(Value)),
    !,
    layer_addition_count(Graph.read, I),
    layer_removal_count(Graph.read, D).
graph_inserts_deletes(_Graph, 0, 0).

validation_inserts_deletes(Validation, Inserts, Deletes) :-
    % only count if we are in a branch or terminus commit
    validation_object{
        descriptor : Descriptor,
        instance_objects : Instance_Objects,
        schema_objects : Schema_Objects,
        inference_objects : Inference_Objects
    } :< Validation,
    (   Descriptor = branch_descriptor{ branch_name : _,
                                        repository_descriptor : _}
    ->  true
    ;   Descriptor = system_descriptor{}),
    !,
    foldl([Graph,(I0,D0),(I1,D1)]>>(
              graph_inserts_deletes(Graph, I, D),
              I1 is I0 + I,
              D1 is D0 + D
          ),
          Instance_Objects, (0,0), (Insert_0, Delete_0)),
    foldl([Graph,(I0,D0),(I1,D1)]>>(
              graph_inserts_deletes(Graph, I, D),
              I1 is I0 + I,
              D1 is D0 + D
          ),
          Inference_Objects, (Insert_0,Delete_0), (Insert_1, Delete_1)),
    foldl([Graph,(I0,D0),(I1,D1)]>>(
              graph_inserts_deletes(Graph, I, D),
              I1 is I0 + I,
              D1 is D0 + D
          ),
          Schema_Objects, (Insert_1,Delete_1), (Inserts, Deletes)).
validation_inserts_deletes(_Validation, 0, 0).

/*
 * collect_validations_metadata(Validations, Meta_Data) is det.
 */
collect_validations_metadata(Validations, Meta_Data) :-
    foldl([Validation,R0,R1]>>(
              validation_inserts_deletes(Validation, Inserts, Deletes),
              get_dict(inserts,R0,Current_Inserts),
              New_Inserts is Current_Inserts + Inserts,
              get_dict(deletes,R0,Current_Deletes),
              New_Deletes is Current_Deletes + Deletes,
              put_dict(meta_data{inserts : New_Inserts,
                                 deletes : New_Deletes
                                }, R0, R1)
          ),
          Validations,
          meta_data{
              inserts : 0,
              deletes : 0
          },
          Meta_Data).

collect_commit_metadata(Validations, Meta_Data) :-
    convlist({Validations}/[Validation, Descriptor-Data_Version]>>(
                validation_data_version(Validation, Validations, Data_Version),
                get_dict(descriptor, Validation, Descriptor)
             ),
             Validations,
             Pairs),
    Meta_Data = meta_data{data_versions : Pairs}.

/*
 * query_context_transaction_objects(+Query_Object,Transaction_Objects) is det.
 *
 * Marshall commit info into the transaction object and run it.
 */
query_context_transaction_objects(Query_Context,Transaction_Objects) :-
    get_dict(transaction_objects, Query_Context, Original_Transaction_Objects),
    maplist({Query_Context}/[Transaction_Object,New_Transaction_Object]>>(
                get_dict(descriptor, Transaction_Object, Descriptor),
                (   branch_descriptor{} :< Descriptor
                ->  get_dict(commit_info,Query_Context,Commit_Info),
                    put_dict(_{commit_info : Commit_Info},
                             Transaction_Object,
                             New_Transaction_Object)
                ;   New_Transaction_Object = Transaction_Object)
            ),
            Original_Transaction_Objects,
            Transaction_Objects).

:- begin_tests(database_transactions).
:- use_module(core(util/test_utils)).
:- use_module(core(triple)).
:- use_module(core(api)).
:- use_module(core(query)).
:- use_module(library(terminus_store)).

test(test_transaction_partition, [
         setup((setup_temp_store(State),
                create_db_without_schema(admin,testdb1),
                create_db_without_schema(admin,testdb2))),
         cleanup(teardown_temp_store(State))
     ])
:-

    make_branch_descriptor(admin,testdb1,Desc1),
    make_branch_descriptor(admin,testdb2,Desc2),
    open_descriptor(Desc1, Trans1),
    open_descriptor(Desc2, Trans2),
    Transactions = [Trans1,Trans2],
    multi_transaction(query_context{transaction_objects : Transactions}).


test(partial_transaction_commit, [
         setup((setup_temp_store(State),
                create_db_without_schema(admin,testdb1),
                create_db_without_schema(admin,testdb2))),
         cleanup(teardown_temp_store(State))
     ])
:-

    make_branch_descriptor(admin,testdb1,Desc1),
    make_branch_descriptor(admin,testdb2,Desc2),
    create_context(Desc1, Context1),

    open_descriptor(Desc2, Pre_Transaction2),

    Transaction2 = Pre_Transaction2.put(_{commit_info : commit_info{ author : test,
                                                                     message : test}
                                         }),


    Transaction1_List = Context1.transaction_objects,

    Transactions = [Transaction2|Transaction1_List],

    Context = Context1.put(_{ transaction_objects : Transactions,
                              commit_info : commit_info{ author : test,
                                                         message : test}
                            }),

    ask(Context,
        insert(a, b, c)),

    query_context_transaction_objects(Context,Transaction_Objects),
    run_transactions(Transaction_Objects, true, _),

    partial_commits(Context).

test(root_label_name_mapping, [
         setup((setup_temp_store(State),
                create_db_without_schema(admin,testdb3))),
         cleanup(teardown_temp_store(State))
     ])
:-
    make_branch_descriptor(admin,testdb3,Desc),
    root_label_name(Desc, 'admin|testdb3'),
    root_label_name(system_descriptor{}, Sys_Label),
    system_instance_name(Sys_Label).

test(commit_guard_accept_then_reject_after_head_move, [
         setup((setup_temp_store(State),
                create_db_without_schema(admin,testdb3))),
         cleanup(teardown_temp_store(State))
     ])
:-
    make_branch_descriptor(admin,testdb3,Desc),
    open_descriptor(Desc, Trans),
    transaction_data_version(Trans, Req),
    % guard accepts the current head and seals the label version
    assert_data_version_at_commit(Desc, Req),
    % a foreign commit moves the head
    create_context(Desc, Pre_Foreign_Ctx),
    Foreign_Ctx = Pre_Foreign_Ctx.put(_{commit_info : commit_info{ author : test,
                                                                 message : test}}),
    ask(Foreign_Ctx, insert(a,b,c)),
    query_context_transaction_objects(Foreign_Ctx, Foreign_TObjs),
    run_transactions(Foreign_TObjs, true, _),
    % the stale precondition is now rejected
    catch(assert_data_version_at_commit(Desc, Req),
          error(data_version_mismatch(Req,_),_),
          true).

test(commit_guard_rejection_leaves_no_cas_precondition, [
         setup((setup_temp_store(State),
                create_db_without_schema(admin,testdb4))),
         cleanup(teardown_temp_store(State))
     ])
:-
    make_branch_descriptor(admin,testdb4,Desc),
    seed_commit(Desc),
    % A versioned write with a stale precondition is rejected at the guard.
    create_context(Desc, Pre_VCtx),
    VCtx = Pre_VCtx.put(_{commit_info : commit_info{ author : test,
                                                     message : test}}),
    ask(VCtx, insert(x,y,z)),
    query_context_transaction_objects(VCtx, VTObjs),
    catch(run_transactions(VTObjs, true, _,
                           [data_version_guard(Desc-data_version(branch, bogus_stale_commit_id))]),
          error(data_version_mismatch(_, _), _),
          true),
    % The expected-version record must not outlive the rejected guard.
    \+ data_version:expected_label_version(_, _, _, _),
    % An unversioned commit must not inherit the stale CAS precondition.
    create_context(Desc, Pre_Ctx2),
    Ctx2 = Pre_Ctx2.put(_{commit_info : commit_info{ author : test,
                                                     message : test}}),
    ask(Ctx2, insert(p,q,r)),
    query_context_transaction_objects(Ctx2, TObjs2),
    run_transactions(TObjs2, true, _).

test(commit_guard_foreign_bump_then_unversioned_commit, [
         setup((setup_temp_store(State),
                create_db_without_schema(admin,testdb5))),
         cleanup(teardown_temp_store(State))
     ])
:-
    make_branch_descriptor(admin,testdb5,Desc),
    seed_commit(Desc),
    % A versioned write with a stale precondition is rejected at the guard.
    create_context(Desc, Pre_VCtx),
    VCtx = Pre_VCtx.put(_{commit_info : commit_info{ author : test,
                                                     message : test}}),
    ask(VCtx, insert(x,y,z)),
    query_context_transaction_objects(VCtx, VTObjs),
    catch(run_transactions(VTObjs, true, _,
                           [data_version_guard(Desc-data_version(branch, bogus_stale_commit_id))]),
          error(data_version_mismatch(_, _), _),
          true),
    % A head writer that does not consult expected_label_version/4 moves the
    % label anyway — named_graph_optimize/1 bumps _meta labels like this.
    root_label_name(Desc, Composite),
    storage(Store),
    safe_open_named_graph(Store, Composite, Graph),
    head(Graph, Head_Layer, Expected_Version),
    squash(Head_Layer, New_Layer),
    nb_force_set_head(Graph, New_Layer, Expected_Version),
    % The unversioned commit must still succeed: it carries no precondition
    % of its own and must not arm a CAS against a version nobody requested.
    create_context(Desc, Pre_Ctx2),
    Ctx2 = Pre_Ctx2.put(_{commit_info : commit_info{ author : test,
                                                     message : test}}),
    ask(Ctx2, insert(p,q,r)),
    query_context_transaction_objects(Ctx2, TObjs2),
    run_transactions(TObjs2, true, _).

seed_commit(Descriptor) :-
    create_context(Descriptor, Pre_Ctx),
    Ctx = Pre_Ctx.put(_{commit_info : commit_info{ author : test,
                                                   message : test}}),
    ask(Ctx, insert(a,b,c)),
    query_context_transaction_objects(Ctx, TObjs),
    run_transactions(TObjs, true, _).

:- end_tests(database_transactions).
