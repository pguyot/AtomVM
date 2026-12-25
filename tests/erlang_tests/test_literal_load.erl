%
% This file is part of AtomVM.
%
% Copyright 2026 Paul Guyot <pguyot@kallisys.net>
%
% Licensed under the Apache License, Version 2.0 (the "License");
% you may not use this file except in compliance with the License.
% You may obtain a copy of the License at
%
%    http://www.apache.org/licenses/LICENSE-2.0
%
% Unless required by applicable law or agreed to in writing, software
% distributed under the License is distributed on an "AS IS" BASIS,
% WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
% See the License for the specific language governing permissions and
% limitations under the License.
%
% SPDX-License-Identifier: Apache-2.0 OR LGPL-2.1-or-later
%

%% A literal is built the first time it is used, and native code takes another
%% path then. Every literal here is used for the first time by the test that is
%% about it, and then again.

-module(test_literal_load).

-export([
    start/0,
    id/1,
    literal/1,
    keys_and_values/3,
    update/4,
    tuple/6,
    compare/3,
    call/4,
    raise/1,
    collect/6
]).

%% More literals than the immediate offset of a load instruction can reach.
-define(LITERALS, 1500).

-define(CLAUSE(N), literal(N) -> {literal, N}).
-define(CLAUSES_10(N),
    ?CLAUSE(N);
    ?CLAUSE(N + 1);
    ?CLAUSE(N + 2);
    ?CLAUSE(N + 3);
    ?CLAUSE(N + 4);
    ?CLAUSE(N + 5);
    ?CLAUSE(N + 6);
    ?CLAUSE(N + 7);
    ?CLAUSE(N + 8);
    ?CLAUSE(N + 9)
).
-define(CLAUSES_50(N),
    ?CLAUSES_10(N);
    ?CLAUSES_10(N + 10);
    ?CLAUSES_10(N + 20);
    ?CLAUSES_10(N + 30);
    ?CLAUSES_10(N + 40)
).
-define(CLAUSES_250(N),
    ?CLAUSES_50(N);
    ?CLAUSES_50(N + 50);
    ?CLAUSES_50(N + 100);
    ?CLAUSES_50(N + 150);
    ?CLAUSES_50(N + 200)
).

start() ->
    ok = test_concurrent_first_use(4),
    ok = test_all(0),
    ok = twice(fun test_live_registers/0),
    ok = twice(fun test_collect/0),
    0.

twice(Fun) ->
    ok = Fun(),
    Fun().

%% Processes that go through the literals in the same order, each of them being
%% built by the first that gets there.
test_concurrent_first_use(N) ->
    Self = self(),
    Pids = [spawn_opt(fun() -> Self ! {self(), test_all(0)} end, []) || _ <- lists_seq(N)],
    [
        receive
            {Pid, Result} -> ok = Result
        end
     || Pid <- Pids
    ],
    ok.

lists_seq(0) -> [];
lists_seq(N) -> [N | lists_seq(N - 1)].

test_all(?LITERALS) ->
    undefined = ?MODULE:literal(?LITERALS),
    ok;
test_all(N) ->
    Expected = {?MODULE:id(literal), N},
    Expected = ?MODULE:literal(N),
    test_all(N + 1).

%% The registers in use when a literal is built keep their values. What is
%% expected is not written as literals, that would be the ones under test.
test_live_registers() ->
    Id = fun ?MODULE:id/1,
    A = {Id(a), 1},
    B = {Id(b), 2},
    C = {Id(c), 3},

    Map = ?MODULE:keys_and_values(A, B, C),
    [{A, B, C}, 4] = [maps:get(K, Map) || K <- [{Id(k), 1}, {Id(k), 2}]],
    [{Id(v), 3}, {Id(v), 4}] =:= [maps:get(K, Map) || K <- [{Id(k), 3}, B]] orelse
        error({keys_and_values, Map}),

    Source = #{{Id(u), 1} => old, A => old},
    Updated = ?MODULE:update(Source, A, B, C),
    [{Id(w), 1}, {Id(w), 2}, C] =:=
        [maps:get(K, Updated) || K <- [{Id(u), 1}, A, B]] orelse error({update, Updated}),
    3 = map_size(Updated),

    Tuple = ?MODULE:tuple(A, B, C, 4, 5, 6),
    [{Id(t), 1}, A, {Id(t), 2}, B, {Id(t), 3}, C, {Id(t), 4}, 4, 5, 6] =:=
        tuple_to_list(Tuple) orelse error({tuple, Tuple}),

    {first, B, C} = ?MODULE:compare({Id(cmp), 1}, B, C),
    {second, C, B} = ?MODULE:compare({Id(cmp), 2}, B, C),
    {neither, A, C, B} = ?MODULE:compare(A, B, C),

    [C, {Id(arg), 1}, B, {Id(arg), 2}, A] =:= ?MODULE:call(A, B, C, fun list/5) orelse
        error(call),

    %% Native code jumps to the function that raises, to return to the scheduler
    ok = test_raise(error, 1),
    ok = test_raise(throw, 2),
    ok = test_raise(exit, 3),
    ok.

test_raise(Class, N) ->
    Expected = {?MODULE:id(raised), N},
    try ?MODULE:raise(Class) of
        _ -> error
    catch
        Class:Expected -> ok
    end.

raise(error) -> error({raised, 1});
raise(throw) -> throw({raised, 2});
raise(exit) -> exit({raised, 3}).

keys_and_values(A, B, C) ->
    #{{k, 1} => {A, B, C}, {k, 2} => 4, {k, 3} => {v, 3}, B => {v, 4}}.

update(Map, A, B, C) ->
    Map1 = Map#{{u, 1} := {w, 1}},
    Map2 = Map1#{A := {w, 2}},
    Map2#{B => C}.

tuple(A, B, C, D, E, F) ->
    {{t, 1}, A, {t, 2}, B, {t, 3}, C, {t, 4}, D, E, F}.

compare(A, B, C) ->
    if
        A =:= {cmp, 1} -> {first, B, C};
        A == {cmp, 2} -> {second, C, B};
        true -> {neither, A, C, B}
    end.

call(A, B, C, Fun) ->
    Fun(C, {arg, 1}, B, {arg, 2}, A).

list(A, B, C, D, E) ->
    [A, B, C, D, E].

%% Literals are not on the heap: a collection leaves them where they are.
test_collect() ->
    Expected = {[?MODULE:id(1), 2, 3], {?MODULE:id(nested), [{4, <<"five">>}]}, 6.5},
    Expected = ?MODULE:collect(100, 1, 2, 3, 4, []),
    ok.

collect(0, _A, _B, _C, _D, _Garbage) ->
    {[1, 2, 3], {nested, [{4, <<"five">>}]}, 6.5};
collect(N, A, B, C, D, Garbage) ->
    Before = collect(0, A, B, C, D, Garbage),
    New = garbage(50, []),
    {[1, 2, 3], {nested, [{4, <<"five">>}]}, 6.5} = Before,
    {A, B, C, D} = ?MODULE:id({A, B, C, D}),
    collect(N - 1, A, B, C, D, New).

garbage(0, Acc) -> Acc;
garbage(N, Acc) -> garbage(N - 1, [{N, N} | Acc]).

id(X) -> X.

?CLAUSES_250(0);
?CLAUSES_250(250);
?CLAUSES_250(500);
?CLAUSES_250(750);
?CLAUSES_250(1000);
?CLAUSES_250(1250);
literal(_) -> undefined.
