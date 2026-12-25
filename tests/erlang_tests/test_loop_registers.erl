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

%% Loops of functions that call themselves. The JIT compiler may keep arguments
%% in registers from one iteration to the next, and enter the loop past the
%% instructions that load them. What the loops return is compared to the same
%% steps on a tuple.
-module(test_loop_registers).

-export([start/0, id/1]).

%% Enough to be scheduled out several times: the loop is entered again from the
%% scheduler.
-define(ITERATIONS, 20000).

start() ->
    Other = spawn_opt(fun() -> busy(0) end, [link]),
    ok = check(fun(N, {A, B}) -> three(N, A, B) end, fun step_three/1, {1, 2}),
    Loops = [
        {fun five/5, fun step_five/1},
        {fun fifth_only/5, fun step_fifth_only/1},
        {fun(N, A, B, C, D) -> counter_last(A, B, C, D, N) end, fun step_five/1},
        {fun two_sites/5, fun step_two_sites/1},
        {fun after_call/5, fun step_after_call/1}
    ],
    ok = check_all(Loops),
    ok = check(
        fun(N, {A, B, C, D, E}) -> six(N, A, B, C, D, E) end, fun step_six/1, {1, 2, 3, 4, 5}
    ),
    ok = check(
        fun(N, {A, B, C, D}) -> collected(N, A, B, C, D) end,
        fun step_collected/1,
        {id([]), id({a, 0}), 0, id([z | {b, 0}])}
    ),
    [x] = zip_equal(0, 0, 0, 0, seq(?ITERATIONS, [x]), seq(?ITERATIONS, [y])),
    [y] = zip_equal(0, 0, 0, 0, seq(?ITERATIONS + 1, [x]), seq(?ITERATIONS + 1, [y])),
    ok = overwritten_registers(),
    unlink(Other),
    exit(Other, kill),
    0.

check_all([]) ->
    ok;
check_all([{Loop, Step} | T]) ->
    ok = check(fun(N, {A, B, C, D}) -> Loop(N, A, B, C, D) end, Step, {1, 2, 3, 4}),
    check_all(T).

check(Loop, Step, Args) ->
    check([0, 1, 2, 3, 4, 5, 12, 13, ?ITERATIONS], Loop, Step, Args).

check([], _Loop, _Step, _Args) ->
    ok;
check([N | T], Loop, Step, Args) ->
    Expected = {N, repeat(N, Step, Args)},
    Expected = {N, Loop(N, Args)},
    check(T, Loop, Step, Args).

repeat(0, _Step, Args) -> Args;
repeat(N, Step, Args) -> repeat(N - 1, Step, Step({N, Args})).

%% All the arguments are in the first registers
three(0, A, B) -> {A, B};
three(N, A, B) -> three(N - 1, B, A + 1).

step_three({_N, {A, B}}) -> {B, A + 1}.

%% The fifth argument changes with the others
five(0, A, B, C, D) -> {A, B, C, D};
five(N, A, B, C, D) -> five(N - 1, B, C, D, A + 1).

step_five({_N, {A, B, C, D}}) -> {B, C, D, A + 1}.

%% Only the fifth argument changes, and only it is read
fifth_only(0, A, B, C, D) -> {A, B, C, D};
fifth_only(N, A, B, C, D) -> fifth_only(N - 1, A, B, C, D + D rem 7 + 1).

step_fifth_only({_N, {A, B, C, D}}) -> {A, B, C, D + D rem 7 + 1}.

%% The first instruction reads the fifth argument
counter_last(A, B, C, D, 0) -> {A, B, C, D};
counter_last(A, B, C, D, N) -> counter_last(B, C, D, A + 1, N - 1).

%% Only the last two arguments are needed when the loop starts, and they are
%% exchanged. What is left of the first list is returned.
zip_equal(_, _, _, _, [H | A], [H | B]) -> zip_equal(H, H, H, H, B, A);
zip_equal(_, _, _, _, A, _) -> A.

%% The registers of the last arguments are exchanged and nothing else is done to
%% them: when the loop is entered again, each one is in the register of another,
%% and one of them cannot be copied from a register that was just overwritten.
%% The last clause allocates nothing, or all arguments would count as used there.
exchanged([_ | T], _, _, _, A, B) -> exchanged(T, T, T, T, B, A);
exchanged(_, _, _, _, A, B) -> pair(A, B).

rotated([_ | T], _, _, _, A, B, C) -> rotated(T, T, T, T, B, C, A);
rotated(_, _, _, _, A, B, C) -> triple(A, B, C).

%% The comparison reads the registers: the result alone is read from memory
rotated_back([_ | T], _, _, _, A, B, C) when A =/= B -> rotated_back(T, T, T, T, C, A, B);
rotated_back(_, _, _, _, A, B, C) -> triple(A, B, C).

%% Two calls that leave the arguments in different registers
two_sites(0, A, B, C, D) -> {A, B, C, D};
two_sites(N, A, B, C, D) when N rem 3 =:= 0 -> two_sites(N - 1, D, B, C, A);
two_sites(N, A, B, C, D) when D > A -> two_sites(N - 1, A + 3, B, D, C);
two_sites(N, A, B, C, D) -> two_sites(N - 1, A, C, B, D + 2).

step_two_sites({N, {A, B, C, D}}) when N rem 3 =:= 0 -> {D, B, C, A};
step_two_sites({_N, {A, B, C, D}}) when D > A -> {A + 3, B, D, C};
step_two_sites({_N, {A, B, C, D}}) -> {A, C, B, D + 2}.

%% The arguments are read from the stack
after_call(0, A, B, C, D) ->
    {A, B, C, D};
after_call(N, A, B, C, D) ->
    E = id(D),
    after_call(N - 1, B, A, E, C + 1).

step_after_call({_N, {A, B, C, D}}) -> {B, A, D, C + 1}.

six(0, A, B, C, D, E) -> {A, B, C, D, E};
six(N, A, B, C, D, E) -> six(N - 1, A, B, E, C + 1, D).

step_six({_N, {A, B, C, D, E}}) -> {A, B, E, C + 1, D}.

%% The arguments are on the heap and move when it is collected
collected(0, A, B, C, D) ->
    {A, B, C, D};
collected(N, A, {a, B}, C, [_ | {b, D}]) ->
    collected(N - 1, keep([N | A]), {a, D + 1}, C + B, [{N} | {b, B}]).

step_collected({N, {A, {a, B}, C, [_ | {b, D}]}}) ->
    {keep([N | A]), {a, D + 1}, C + B, [{N} | {b, B}]}.

keep([A, B, C, D | _]) -> [A, B, C, D];
keep(L) -> L.

seq(0, L) -> L;
seq(N, L) -> seq(N - 1, [N | L]).

busy(N) -> busy(id(N + 1) rem 1000).

id(X) -> X.

overwritten_registers() ->
    {a, b} = exchanged(seq(?ITERATIONS, []), 0, 0, 0, a, b),
    {b, a} = exchanged(seq(?ITERATIONS + 1, []), 0, 0, 0, a, b),
    {a, b, c} = rotated(seq(3, []), 0, 0, 0, a, b, c),
    {b, c, a} = rotated(seq(3 * ?ITERATIONS + 1, []), 0, 0, 0, a, b, c),
    {c, a, b} = rotated(seq(3 * ?ITERATIONS + 2, []), 0, 0, 0, a, b, c),
    {a, b, c} = rotated_back(seq(3, []), 0, 0, 0, a, b, c),
    {c, a, b} = rotated_back(seq(3 * ?ITERATIONS + 1, []), 0, 0, 0, a, b, c),
    {b, c, a} = rotated_back(seq(3 * ?ITERATIONS + 2, []), 0, 0, 0, a, b, c),
    ok.

pair(A, B) -> {A, B}.

triple(A, B, C) -> {A, B, C}.
