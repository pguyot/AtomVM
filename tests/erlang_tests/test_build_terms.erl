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

%% Construction of lists, tuples and records. A backend of the JIT can advance the
%% heap pointer with the first word that it stores, and load the operands between
%% the stores: what needs a call of the VM must be loaded before. This is the case
%% of a literal the first time that it is used, so there is one at each position,
%% each of them is only used by a single function, and all functions are called
%% twice.
-module(test_build_terms).

-export([start/0, id/1, collect/1]).

-define(T10(X), X, X, X, X, X, X, X, X, X, X).
-define(T60(X), ?T10(X), ?T10(X), ?T10(X), ?T10(X), ?T10(X), ?T10(X)).

-record(r5, {a, b, c, d, e}).
-record(r6, {a, b, c, d, e, f}).
-record(r12, {f1, f2, f3, f4, f5, f6, f7, f8, f9, f10, f11, f12}).

start() ->
    ok = all_terms(1),
    ok = all_terms(2),
    ok = in_small_heap(),
    0.

all_terms(N) ->
    ok = lists(N),
    ok = tuples(N),
    ok = wide_tuples(N),
    ok = many_literals(N),
    ok = extended_registers(N),
    ok = records(N),
    ok = collections(N),
    ok.

%% The same with collections at other places: the heap only has what is needed.
in_small_heap() ->
    {Pid, Ref} = spawn_opt(
        fun() ->
            ok = repeat(20)
        end,
        [monitor, {min_heap_size, 16}]
    ),
    receive
        {'DOWN', Ref, process, Pid, Reason} ->
            normal = Reason,
            ok
    end.

repeat(0) ->
    ok;
repeat(N) ->
    ok = all_terms(N),
    repeat(N - 1).

lists(N) ->
    X = id(N),
    Y = id({y, N}),
    [N, {y, N}] = id([X, Y]),
    [N | {y, N}] = id([X | Y]),
    [N, <<"tail">>] = id([X | [<<"tail">>]]),
    [<<"head">>, N] = id([<<"head">>, X]),
    [<<"head2">> | "tail2"] = id(literal_cell(X)),
    [16#7FFFFFFFFFFFFFFF | N] = id([16#7FFFFFFFFFFFFFFF | X]),
    [N | 16#FFFFFFFFFFFFFFFFFF] = id([X | 16#FFFFFFFFFFFFFFFFFF]),
    %% The result replaces an operand
    Z0 = id([X]),
    Z1 = [Y | Z0],
    Z2 = [Z1 | Z1],
    [[{y, N}, N], {y, N}, N] = id(Z2),
    ok.

literal_cell(X) when is_integer(X) ->
    L = id(<<"head2">>),
    [L | "tail2"].

tuples(N) ->
    X = id(N),
    Y = id({y, N}),
    {<<"t2_0">>, {y, N}} = id(t2_0(X, Y)),
    {N, <<"t2_1">>} = id(t2_1(X, Y)),
    {<<"t3_0">>, {y, N}, N} = id(t3_0(X, Y)),
    {N, <<"t3_1">>, N} = id(t3_1(X, Y)),
    {N, {y, N}, <<"t3_2">>} = id(t3_2(X, Y)),
    {<<"t4_0">>, {y, N}, N, {y, N}} = id(t4_0(X, Y)),
    {N, <<"t4_1">>, N, {y, N}} = id(t4_1(X, Y)),
    {N, {y, N}, <<"t4_2">>, {y, N}} = id(t4_2(X, Y)),
    {N, {y, N}, N, <<"t4_3">>} = id(t4_3(X, Y)),
    {<<"t5_0">>, {y, N}, N, {y, N}, N} = id(t5_0(X, Y)),
    {N, <<"t5_1">>, N, {y, N}, N} = id(t5_1(X, Y)),
    {N, {y, N}, <<"t5_2">>, {y, N}, N} = id(t5_2(X, Y)),
    {N, {y, N}, N, <<"t5_3">>, N} = id(t5_3(X, Y)),
    {N, {y, N}, N, {y, N}, <<"t5_4">>} = id(t5_4(X, Y)),
    {<<"t6_0">>, {y, N}, N, {y, N}, N, {y, N}} = id(t6_0(X, Y)),
    {N, <<"t6_1">>, N, {y, N}, N, {y, N}} = id(t6_1(X, Y)),
    {N, {y, N}, <<"t6_2">>, {y, N}, N, {y, N}} = id(t6_2(X, Y)),
    {N, {y, N}, N, <<"t6_3">>, N, {y, N}} = id(t6_3(X, Y)),
    {N, {y, N}, N, {y, N}, <<"t6_4">>, {y, N}} = id(t6_4(X, Y)),
    {N, {y, N}, N, {y, N}, N, <<"t6_5">>} = id(t6_5(X, Y)),
    {N} = id({X}),
    {{y, N}} = id({Y}),
    {N, 16#7FFFFFFFFFFFFFFF, {y, N}, 16#FFFFFFFFFFFFFFFFFF} =
        id({X, 16#7FFFFFFFFFFFFFFF, Y, 16#FFFFFFFFFFFFFFFFFF}),
    {N, 1, [], 1000000, not_a_default_atom, true, 1.5} =
        id({X, 1, [], 1000000, not_a_default_atom, true, 1.5}),
    %% The result replaces an operand
    Z0 = {X, Y},
    Z1 = {Z0, X, Z0},
    Z2 = {Y, Z1},
    {{y, N}, {{N, {y, N}}, N, {N, {y, N}}}} = id(Z2),
    ok.

t2_0(_X, Y) ->
    {<<"t2_0">>, Y}.

t2_1(X, _Y) ->
    {X, <<"t2_1">>}.

t3_0(X, Y) ->
    {<<"t3_0">>, Y, X}.

t3_1(X, _Y) ->
    {X, <<"t3_1">>, X}.

t3_2(X, Y) ->
    {X, Y, <<"t3_2">>}.

t4_0(X, Y) ->
    {<<"t4_0">>, Y, X, Y}.

t4_1(X, Y) ->
    {X, <<"t4_1">>, X, Y}.

t4_2(X, Y) ->
    {X, Y, <<"t4_2">>, Y}.

t4_3(X, Y) ->
    {X, Y, X, <<"t4_3">>}.

t5_0(X, Y) ->
    {<<"t5_0">>, Y, X, Y, X}.

t5_1(X, Y) ->
    {X, <<"t5_1">>, X, Y, X}.

t5_2(X, Y) ->
    {X, Y, <<"t5_2">>, Y, X}.

t5_3(X, Y) ->
    {X, Y, X, <<"t5_3">>, X}.

t5_4(X, Y) ->
    {X, Y, X, Y, <<"t5_4">>}.

t6_0(X, Y) ->
    {<<"t6_0">>, Y, X, Y, X, Y}.

t6_1(X, Y) ->
    {X, <<"t6_1">>, X, Y, X, Y}.

t6_2(X, Y) ->
    {X, Y, <<"t6_2">>, Y, X, Y}.

t6_3(X, Y) ->
    {X, Y, X, <<"t6_3">>, X, Y}.

t6_4(X, Y) ->
    {X, Y, X, Y, <<"t6_4">>, Y}.

t6_5(X, Y) ->
    {X, Y, X, Y, X, <<"t6_5">>}.

%% Around the largest term that is built with a single adjustment of the heap
%% pointer, and past the range of immediates.
wide_tuples(N) ->
    X = id({x, N}),
    ok = check(30, X, <<"last30">>, id({?T10(X), ?T10(X), ?T10(X), <<"last30">>})),
    ok = check(31, X, <<"last31">>, id({?T10(X), ?T10(X), ?T10(X), X, <<"last31">>})),
    ok = check(60, X, <<"last60">>, id({?T60(X), <<"last60">>})),
    ok = check(61, X, <<"last61">>, id({?T60(X), X, <<"last61">>})),
    ok = check(62, X, <<"last62">>, id({?T60(X), X, X, <<"last62">>})),
    ok = check(63, X, <<"last63">>, id({?T60(X), X, X, X, <<"last63">>})),
    ok = check(64, X, <<"last64">>, id({?T60(X), X, X, X, X, <<"last64">>})),
    ok = check(120, X, <<"last120">>, id({?T60(X), ?T60(X), <<"last120">>})),
    ok = check(
        540,
        X,
        <<"last540">>,
        id(
            {?T60(X), ?T60(X), ?T60(X), ?T60(X), ?T60(X), ?T60(X), ?T60(X), ?T60(X), ?T60(X), <<
                "last540"
            >>}
        )
    ),
    ok.

check(Count, X, Last, Tuple) ->
    Count = tuple_size(Tuple) - 1,
    Last = element(Count + 1, Tuple),
    check_elements(Count, X, Tuple).

check_elements(0, _X, _Tuple) ->
    ok;
check_elements(Index, X, Tuple) ->
    X = element(Index, Tuple),
    check_elements(Index - 1, X, Tuple).

%% More literals than what is kept in registers
many_literals(N) ->
    X = id(N),
    {<<"a1">>, <<"a2">>, <<"a3">>, <<"a4">>, <<"a5">>, <<"a6">>, <<"a7">>, <<"a8">>, N} =
        id({<<"a1">>, <<"a2">>, <<"a3">>, <<"a4">>, <<"a5">>, <<"a6">>, <<"a7">>, <<"a8">>, X}),
    {<<"b1">>, <<"b2">>, <<"b3">>, <<"b4">>, <<"b5">>, <<"b6">>, <<"b7">>, <<"b8">>, <<"b9">>, N} =
        id(
            {<<"b1">>, <<"b2">>, <<"b3">>, <<"b4">>, <<"b5">>, <<"b6">>, <<"b7">>, <<"b8">>,
                <<"b9">>, X}
        ),
    {N, m1, m2, m3, m4, m5, m6, m7, m8, m9, m10, m11, m12, m13, m14, m15, m16, m17, m18, N} =
        id({X, m1, m2, m3, m4, m5, m6, m7, m8, m9, m10, m11, m12, m13, m14, m15, m16, m17, m18, X}),
    ok.

%% Some of the operands and results are in extended registers
extended_registers(N) ->
    ext(N, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, {a15, N}, {a16, N}, {a17, N}, {a18, N}).

ext(N, A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13, A14, A15, A16, A17, A18) ->
    ext_check(
        N,
        A1,
        A2,
        A3,
        A4,
        A5,
        A6,
        A7,
        A8,
        A9,
        A10,
        A11,
        A12,
        A13,
        A14,
        [A16 | A17],
        {A18, <<"ext">>, A17, A16, A15},
        [<<"ext2">> | A18],
        {A15, A16, A17, A18, <<"ext3">>, A15, A16, A17, A18, A1}
    ).

ext_check(N, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, L1, T1, L2, T2) ->
    [{a16, N} | {a17, N}] = L1,
    {{a18, N}, <<"ext">>, {a17, N}, {a16, N}, {a15, N}} = T1,
    [<<"ext2">> | {a18, N}] = L2,
    {
        {a15, N},
        {a16, N},
        {a17, N},
        {a18, N},
        <<"ext3">>,
        {a15, N},
        {a16, N},
        {a17, N},
        {a18, N},
        1
    } = T2,
    ok.

records(N) ->
    X = id({x, N}),
    R5 = id(#r5{a = X, b = 2, c = 3, d = 4, e = 5}),
    R6 = id(#r6{a = X, b = 2, c = 3, d = 4, e = 5, f = 6}),
    %% One field: at each position, with a value or a literal
    {r5, N, 2, 3, 4, 5} = id(R5#r5{a = N}),
    {r5, {x, N}, N, 3, 4, 5} = id(R5#r5{b = N}),
    {r5, {x, N}, 2, N, 4, 5} = id(R5#r5{c = N}),
    {r5, {x, N}, 2, 3, N, 5} = id(R5#r5{d = N}),
    {r5, {x, N}, 2, 3, 4, N} = id(R5#r5{e = N}),
    {r5, <<"r5a">>, 2, 3, 4, 5} = id(R5#r5{a = <<"r5a">>}),
    {r5, {x, N}, 2, <<"r5c">>, 4, 5} = id(R5#r5{c = <<"r5c">>}),
    {r5, {x, N}, 2, 3, 4, <<"r5e">>} = id(R5#r5{e = <<"r5e">>}),
    {r6, N, 2, 3, 4, 5, 6} = id(R6#r6{a = N}),
    {r6, {x, N}, 2, 3, 4, 5, N} = id(R6#r6{f = N}),
    {r6, {x, N}, 2, 3, 4, <<"r6e">>, 6} = id(R6#r6{e = <<"r6e">>}),
    %% Several fields
    {r5, {x, N}, <<"r5b">>, {x, N}, 4, <<"r5e2">>} =
        id(R5#r5{b = <<"r5b">>, c = X, e = <<"r5e2">>}),
    {r6, <<"r6a">>, <<"r6b">>, <<"r6c">>, <<"r6d">>, <<"r6e2">>, N} =
        id(R6#r6{
            a = <<"r6a">>, b = <<"r6b">>, c = <<"r6c">>, d = <<"r6d">>, e = <<"r6e2">>, f = N
        }),
    R12 = id(#r12{f1 = X, f12 = X}),
    {r12, {x, N}, undefined, undefined, undefined, undefined, undefined, undefined, undefined,
        undefined, undefined, undefined, {x, N}} = R12,
    {r12, <<"f1">>, <<"f2">>, <<"f3">>, <<"f4">>, <<"f5">>, <<"f6">>, <<"f7">>, <<"f8">>, <<"f9">>,
        <<"f10">>, N,
        {x, N}} =
        id(R12#r12{
            f1 = <<"f1">>,
            f2 = <<"f2">>,
            f3 = <<"f3">>,
            f4 = <<"f4">>,
            f5 = <<"f5">>,
            f6 = <<"f6">>,
            f7 = <<"f7">>,
            f8 = <<"f8">>,
            f9 = <<"f9">>,
            f10 = <<"f10">>,
            f11 = N
        }),
    %% The sources did not change
    {r5, {x, N}, 2, 3, 4, 5} = R5,
    {r6, {x, N}, 2, 3, 4, 5, 6} = R6,
    ok.

%% A collection moves a term before the next one is built with it
collections(N) ->
    X = id({x, N}),
    A = {X, <<"c1">>, N},
    ok = ?MODULE:collect(N),
    B = [A | <<"c2">>],
    ok = ?MODULE:collect(N),
    C = {<<"c3">>, B, A, X},
    ok = ?MODULE:collect(N),
    D = [C, B | A],
    {{x, N}, <<"c1">>, N} = A,
    [{{x, N}, <<"c1">>, N} | <<"c2">>] = B,
    {<<"c3">>, B, A, X} = id(C),
    [C, B | A] = id(D),
    collect_while_building(200, X, []).

%% Here it is the reservation of the space of a term that collects
collect_while_building(0, X, Acc) ->
    check_built(1, X, Acc);
collect_while_building(I, X, Acc) ->
    T = {I, X, <<"c4">>},
    collect_while_building(I - 1, X, [{T, <<"c5">>, X, [I | T]} | Acc]).

check_built(201, _X, []) ->
    ok;
check_built(I, X, [H | T]) ->
    {{I, X, <<"c4">>}, <<"c5">>, X, [I | {I, X, <<"c4">>}]} = H,
    check_built(I + 1, X, T).

collect(N) when is_integer(N) ->
    true = erlang:garbage_collect(),
    ok.

id(X) -> X.
