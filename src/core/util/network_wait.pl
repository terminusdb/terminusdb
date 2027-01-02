:- module(network_wait, [
              while_waiting_for_a_server/1
          ]).

/** <module> Waiting for another server
 *
 * A request that calls another server does no work while it waits for the
 * answer, but it still occupies a worker of the server that runs it. When
 * every worker waits like this, no request is answered. A server that is its
 * own remote then waits for itself and never ends.
 *
 * Code that calls another server wraps the call in
 * while_waiting_for_a_server/1. The part of the server that owns the workers
 * defines around_wait/1 to put another worker in the place of the one that
 * waits. Without a definition, as on the command line, the goal just runs.
 */

:- meta_predicate while_waiting_for_a_server(0).

%! around_wait(:Goal) is semidet.
%
%  Runs Goal once, and does what is needed while the calling thread waits.
%  Defined by the server; at most one definition.
:- multifile around_wait/1.
:- dynamic around_wait/1.

%! while_waiting_for_a_server(:Goal) is semidet.
%
%  Runs Goal once. Fails and throws as Goal does.
while_waiting_for_a_server(Goal) :-
    (   clause(network_wait:around_wait(_), _)
    ->  once(network_wait:around_wait(Goal))
    ;   once(Goal)
    ).
