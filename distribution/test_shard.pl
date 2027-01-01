:- module(test_shard, [
              run_shard/2,
              check_shards/1
          ]).

:- use_module(library(plunit)).
:- use_module(library(lists)).

/** <module> Test suite sharding
 *
 *  Distributes the plunit suites across parallel CI runners. Suites are
 *  enumerated from the live image, sorted, and assigned round-robin, so
 *  every suite lands in exactly one shard by construction — a suite added
 *  anywhere in the tree is picked up without editing the shard definition.
 *  check_shards/1 verifies the invariant independently: shards disjoint,
 *  non-empty, and covering every suite.
 */

%!  test_suites(-Suites) is det.
%
%   All loaded plunit suites, sorted. Sorting makes the enumeration
%   identical in every process, which is what the modulo split relies on.
test_suites(Sorted) :-
    findall(Unit, current_test(Unit, _, _, _, _), Units),
    sort(Units, Sorted).

%!  shard_members(+Shard, +Shards, +Suites, -Members) is det.
%
%   Members are the suites whose position in the sorted list is congruent
%   to Shard modulo Shards.
shard_members(Shard, Shards, Suites, Members) :-
    findall(Suite,
            (nth0(Position, Suites, Suite),
             Position mod Shards =:= Shard),
            Members).

%!  run_shard(+Shard, +Shards) is det.
%
%   Run every suite of the shard in this process, then halt: 0 when all
%   pass, 1 when any suite fails, 2 when the shard is empty — an empty
%   shard must never pass silently, since that is how lost suites hide.
run_shard(Shard, Shards) :-
    test_suites(Suites),
    shard_members(Shard, Shards, Suites, Members),
    length(Members, Count),
    length(Suites, Total),
    format('shard ~w/~w: ~w of ~w suites~n', [Shard, Shards, Count, Total]),
    (   Members == []
    ->  format(user_error, 'shard ~w is empty — refusing to pass vacuously~n', [Shard]),
        halt(2)
    ;   run_suites(Members, Failed),
        (   Failed == []
        ->  halt(0)
        ;   format(user_error, 'shard ~w failing suites: ~w~n', [Shard, Failed]),
            halt(1)
        )
    ).

run_suites([], []).
run_suites([Suite|Rest], Failed) :-
    (   run_tests(Suite)
    ->  run_suites(Rest, Failed)
    ;   run_suites(Rest, RestFailed),
        Failed = [Suite|RestFailed]
    ).

%!  check_shards(+Shards) is det.
%
%   Verify the shard invariant for a shard count: every suite assigned to
%   exactly one shard and no shard empty. Halts nonzero on violation, so
%   it can gate CI.
check_shards(Shards) :-
    test_suites(Suites),
    length(Suites, Total),
    High is Shards - 1,
    findall(Member,
            (   between(0, High, Shard),
                shard_members(Shard, Shards, Suites, Members),
                member(Member, Members)
            ),
            AllMembers),
    length(AllMembers, Assigned),
    sort(AllMembers, UniqueMembers),
    length(UniqueMembers, Unique),
    (   Total =:= Unique, Total =:= Assigned
    ->  format('shard check ok: ~w suites across ~w shards, all covered exactly once~n', [Total, Shards])
    ;   format(user_error, 'shard coverage broken: ~w suites, ~w assignments, ~w unique~n', [Total, Assigned, Unique]),
        halt(1)
    ),
    forall(between(0, High, Shard),
           (   shard_members(Shard, Shards, Suites, Members),
               Members \== []
           ->  true
           ;   format(user_error, 'shard ~w is empty~n', [Shard]),
               halt(1)
           )),
    halt(0).
