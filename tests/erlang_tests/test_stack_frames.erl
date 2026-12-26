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

%% Values that are saved to the stack at the start of a function and loaded from it
%% before a call or a return. A backend of the JIT can store and load them by pairs,
%% with the address to return to. There are functions of each arity, that give their
%% arguments in several orders to the next function, and frames that are larger than
%% what the instructions for pairs can reach.
%%
%% Each function is also called from a deep recursion, in processes that start with a
%% small heap, so that for each size of frame some allocations have no room and call
%% the garbage collector.
-module(test_stack_frames).

-export([start/0, id/1, collect/0]).

-define(DEPTHS, [0, 1, 2, 3, 5, 10, 25, 100, 400]).

start() ->
    ok = in_process(fun() -> arguments() end),
    ok = in_process(fun() -> large_frames() end),
    ok = in_process(fun() -> not_initialized() end),
    ok = in_process(fun() -> lists_to_stack() end),
    ok = in_process(fun() -> exceptions() end),
    ok = pushes(),
    [ok = in_process(fun() -> recursion(Depth) end) || Depth <- ?DEPTHS],
    0.

in_process(Fun) ->
    {Pid, Ref} = spawn_opt(fun() -> exit({result, Fun()}) end, [monitor, {min_heap_size, 16}]),
    receive
        {'DOWN', Ref, process, Pid, {result, Result}} -> Result;
        {'DOWN', Ref, process, Pid, Reason} -> {error, Reason}
    end.

id(X) -> X.

%% Nothing can be kept in registers across this, and pointers change.
collect() ->
    erlang:garbage_collect(),
    ok.

%% Terms on the heap, so that the garbage collector changes what is on the stack
value(N) -> {N, [N + 1]}.

values(N) -> [value(I) || I <- lists:seq(1, N)].

arguments() ->
    ok = arguments_1(values(1)),
    ok = arguments_2(values(2)),
    ok = arguments_3(values(3)),
    ok = arguments_4(values(4)),
    ok = arguments_5(values(5)),
    ok = arguments_7(values(7)),
    ok = arguments_17(values(17)),
    ok.

arguments_1([A1] = Values) ->
    [A1] = same_1(A1),
    [A1] = reverse_1(A1),
    [A1] = swap_1(A1),
    Values = [A1],
    Values = kept_1(A1),
    ok.

same_1(A1) ->
    collect(),
    list_1(A1).

reverse_1(A1) ->
    collect(),
    list_1(A1).

swap_1(A1) ->
    collect(),
    list_1(A1).

kept_1(A1) ->
    collect(),
    B = id([A1]),
    collect(),
    B.

list_1(A1) -> [A1].

arguments_2([A1, A2] = Values) ->
    [A1, A2] = same_2(A1, A2),
    [A2, A1] = reverse_2(A1, A2),
    [A2, A1] = swap_2(A1, A2),
    Values = [A1, A2],
    Values = kept_2(A1, A2),
    ok.

same_2(A1, A2) ->
    collect(),
    list_2(A1, A2).

reverse_2(A1, A2) ->
    collect(),
    list_2(A2, A1).

swap_2(A1, A2) ->
    collect(),
    list_2(A2, A1).

kept_2(A1, A2) ->
    collect(),
    B = id([A1, A2]),
    collect(),
    B.

list_2(A1, A2) -> [A1, A2].

arguments_3([A1, A2, A3] = Values) ->
    [A1, A2, A3] = same_3(A1, A2, A3),
    [A3, A2, A1] = reverse_3(A1, A2, A3),
    [A2, A1, A3] = swap_3(A1, A2, A3),
    Values = [A1, A2, A3],
    Values = kept_3(A1, A2, A3),
    ok.

same_3(A1, A2, A3) ->
    collect(),
    list_3(A1, A2, A3).

reverse_3(A1, A2, A3) ->
    collect(),
    list_3(A3, A2, A1).

swap_3(A1, A2, A3) ->
    collect(),
    list_3(A2, A1, A3).

kept_3(A1, A2, A3) ->
    collect(),
    B = id([A1, A2, A3]),
    collect(),
    B.

list_3(A1, A2, A3) -> [A1, A2, A3].

arguments_4([A1, A2, A3, A4] = Values) ->
    [A1, A2, A3, A4] = same_4(A1, A2, A3, A4),
    [A4, A3, A2, A1] = reverse_4(A1, A2, A3, A4),
    [A2, A1, A4, A3] = swap_4(A1, A2, A3, A4),
    Values = [A1, A2, A3, A4],
    Values = kept_4(A1, A2, A3, A4),
    ok.

same_4(A1, A2, A3, A4) ->
    collect(),
    list_4(A1, A2, A3, A4).

reverse_4(A1, A2, A3, A4) ->
    collect(),
    list_4(A4, A3, A2, A1).

swap_4(A1, A2, A3, A4) ->
    collect(),
    list_4(A2, A1, A4, A3).

kept_4(A1, A2, A3, A4) ->
    collect(),
    B = id([A1, A2, A3, A4]),
    collect(),
    B.

list_4(A1, A2, A3, A4) -> [A1, A2, A3, A4].

arguments_5([A1, A2, A3, A4, A5] = Values) ->
    [A1, A2, A3, A4, A5] = same_5(A1, A2, A3, A4, A5),
    [A5, A4, A3, A2, A1] = reverse_5(A1, A2, A3, A4, A5),
    [A2, A1, A4, A3, A5] = swap_5(A1, A2, A3, A4, A5),
    Values = [A1, A2, A3, A4, A5],
    Values = kept_5(A1, A2, A3, A4, A5),
    ok.

same_5(A1, A2, A3, A4, A5) ->
    collect(),
    list_5(A1, A2, A3, A4, A5).

reverse_5(A1, A2, A3, A4, A5) ->
    collect(),
    list_5(A5, A4, A3, A2, A1).

swap_5(A1, A2, A3, A4, A5) ->
    collect(),
    list_5(A2, A1, A4, A3, A5).

kept_5(A1, A2, A3, A4, A5) ->
    collect(),
    B = id([A1, A2, A3, A4, A5]),
    collect(),
    B.

list_5(A1, A2, A3, A4, A5) -> [A1, A2, A3, A4, A5].

arguments_7([A1, A2, A3, A4, A5, A6, A7] = Values) ->
    [A1, A2, A3, A4, A5, A6, A7] = same_7(A1, A2, A3, A4, A5, A6, A7),
    [A7, A6, A5, A4, A3, A2, A1] = reverse_7(A1, A2, A3, A4, A5, A6, A7),
    [A2, A1, A4, A3, A6, A5, A7] = swap_7(A1, A2, A3, A4, A5, A6, A7),
    Values = [A1, A2, A3, A4, A5, A6, A7],
    Values = kept_7(A1, A2, A3, A4, A5, A6, A7),
    ok.

same_7(A1, A2, A3, A4, A5, A6, A7) ->
    collect(),
    list_7(A1, A2, A3, A4, A5, A6, A7).

reverse_7(A1, A2, A3, A4, A5, A6, A7) ->
    collect(),
    list_7(A7, A6, A5, A4, A3, A2, A1).

swap_7(A1, A2, A3, A4, A5, A6, A7) ->
    collect(),
    list_7(A2, A1, A4, A3, A6, A5, A7).

kept_7(A1, A2, A3, A4, A5, A6, A7) ->
    collect(),
    B = id([A1, A2, A3, A4, A5, A6, A7]),
    collect(),
    B.

list_7(A1, A2, A3, A4, A5, A6, A7) -> [A1, A2, A3, A4, A5, A6, A7].

arguments_17([A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13, A14, A15, A16, A17] = Values) ->
    [A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13, A14, A15, A16, A17] = same_17(
        A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13, A14, A15, A16, A17
    ),
    [A17, A16, A15, A14, A13, A12, A11, A10, A9, A8, A7, A6, A5, A4, A3, A2, A1] = reverse_17(
        A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13, A14, A15, A16, A17
    ),
    [A2, A1, A4, A3, A6, A5, A8, A7, A10, A9, A12, A11, A14, A13, A16, A15, A17] = swap_17(
        A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13, A14, A15, A16, A17
    ),
    Values = [A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13, A14, A15, A16, A17],
    Values = kept_17(A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13, A14, A15, A16, A17),
    ok.

same_17(A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13, A14, A15, A16, A17) ->
    collect(),
    list_17(A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13, A14, A15, A16, A17).

reverse_17(A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13, A14, A15, A16, A17) ->
    collect(),
    list_17(A17, A16, A15, A14, A13, A12, A11, A10, A9, A8, A7, A6, A5, A4, A3, A2, A1).

swap_17(A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13, A14, A15, A16, A17) ->
    collect(),
    list_17(A2, A1, A4, A3, A6, A5, A8, A7, A10, A9, A12, A11, A14, A13, A16, A15, A17).

kept_17(A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13, A14, A15, A16, A17) ->
    collect(),
    B = id([A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13, A14, A15, A16, A17]),
    collect(),
    B.

list_17(A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13, A14, A15, A16, A17) ->
    [A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13, A14, A15, A16, A17].

large_frames() ->
    Values64 = values(64),
    Values64 = frame_64(),
    Values65 = values(65),
    Values65 = frame_65(),
    ok.

frame_64() ->
    A1 = id(value(1)),
    A2 = id(value(2)),
    A3 = id(value(3)),
    A4 = id(value(4)),
    A5 = id(value(5)),
    A6 = id(value(6)),
    A7 = id(value(7)),
    A8 = id(value(8)),
    A9 = id(value(9)),
    A10 = id(value(10)),
    A11 = id(value(11)),
    A12 = id(value(12)),
    A13 = id(value(13)),
    A14 = id(value(14)),
    A15 = id(value(15)),
    A16 = id(value(16)),
    A17 = id(value(17)),
    A18 = id(value(18)),
    A19 = id(value(19)),
    A20 = id(value(20)),
    A21 = id(value(21)),
    A22 = id(value(22)),
    A23 = id(value(23)),
    A24 = id(value(24)),
    A25 = id(value(25)),
    A26 = id(value(26)),
    A27 = id(value(27)),
    A28 = id(value(28)),
    A29 = id(value(29)),
    A30 = id(value(30)),
    A31 = id(value(31)),
    A32 = id(value(32)),
    A33 = id(value(33)),
    A34 = id(value(34)),
    A35 = id(value(35)),
    A36 = id(value(36)),
    A37 = id(value(37)),
    A38 = id(value(38)),
    A39 = id(value(39)),
    A40 = id(value(40)),
    A41 = id(value(41)),
    A42 = id(value(42)),
    A43 = id(value(43)),
    A44 = id(value(44)),
    A45 = id(value(45)),
    A46 = id(value(46)),
    A47 = id(value(47)),
    A48 = id(value(48)),
    A49 = id(value(49)),
    A50 = id(value(50)),
    A51 = id(value(51)),
    A52 = id(value(52)),
    A53 = id(value(53)),
    A54 = id(value(54)),
    A55 = id(value(55)),
    A56 = id(value(56)),
    A57 = id(value(57)),
    A58 = id(value(58)),
    A59 = id(value(59)),
    A60 = id(value(60)),
    A61 = id(value(61)),
    A62 = id(value(62)),
    A63 = id(value(63)),
    A64 = id(value(64)),
    collect(),
    [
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
        A15,
        A16,
        A17,
        A18,
        A19,
        A20,
        A21,
        A22,
        A23,
        A24,
        A25,
        A26,
        A27,
        A28,
        A29,
        A30,
        A31,
        A32,
        A33,
        A34,
        A35,
        A36,
        A37,
        A38,
        A39,
        A40,
        A41,
        A42,
        A43,
        A44,
        A45,
        A46,
        A47,
        A48,
        A49,
        A50,
        A51,
        A52,
        A53,
        A54,
        A55,
        A56,
        A57,
        A58,
        A59,
        A60,
        A61,
        A62,
        A63,
        A64
    ].

frame_65() ->
    A1 = id(value(1)),
    A2 = id(value(2)),
    A3 = id(value(3)),
    A4 = id(value(4)),
    A5 = id(value(5)),
    A6 = id(value(6)),
    A7 = id(value(7)),
    A8 = id(value(8)),
    A9 = id(value(9)),
    A10 = id(value(10)),
    A11 = id(value(11)),
    A12 = id(value(12)),
    A13 = id(value(13)),
    A14 = id(value(14)),
    A15 = id(value(15)),
    A16 = id(value(16)),
    A17 = id(value(17)),
    A18 = id(value(18)),
    A19 = id(value(19)),
    A20 = id(value(20)),
    A21 = id(value(21)),
    A22 = id(value(22)),
    A23 = id(value(23)),
    A24 = id(value(24)),
    A25 = id(value(25)),
    A26 = id(value(26)),
    A27 = id(value(27)),
    A28 = id(value(28)),
    A29 = id(value(29)),
    A30 = id(value(30)),
    A31 = id(value(31)),
    A32 = id(value(32)),
    A33 = id(value(33)),
    A34 = id(value(34)),
    A35 = id(value(35)),
    A36 = id(value(36)),
    A37 = id(value(37)),
    A38 = id(value(38)),
    A39 = id(value(39)),
    A40 = id(value(40)),
    A41 = id(value(41)),
    A42 = id(value(42)),
    A43 = id(value(43)),
    A44 = id(value(44)),
    A45 = id(value(45)),
    A46 = id(value(46)),
    A47 = id(value(47)),
    A48 = id(value(48)),
    A49 = id(value(49)),
    A50 = id(value(50)),
    A51 = id(value(51)),
    A52 = id(value(52)),
    A53 = id(value(53)),
    A54 = id(value(54)),
    A55 = id(value(55)),
    A56 = id(value(56)),
    A57 = id(value(57)),
    A58 = id(value(58)),
    A59 = id(value(59)),
    A60 = id(value(60)),
    A61 = id(value(61)),
    A62 = id(value(62)),
    A63 = id(value(63)),
    A64 = id(value(64)),
    A65 = id(value(65)),
    collect(),
    [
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
        A15,
        A16,
        A17,
        A18,
        A19,
        A20,
        A21,
        A22,
        A23,
        A24,
        A25,
        A26,
        A27,
        A28,
        A29,
        A30,
        A31,
        A32,
        A33,
        A34,
        A35,
        A36,
        A37,
        A38,
        A39,
        A40,
        A41,
        A42,
        A43,
        A44,
        A45,
        A46,
        A47,
        A48,
        A49,
        A50,
        A51,
        A52,
        A53,
        A54,
        A55,
        A56,
        A57,
        A58,
        A59,
        A60,
        A61,
        A62,
        A63,
        A64,
        A65
    ].

%% Some of the y registers have no value before the first call, and are initialized.
not_initialized() ->
    First = value(1),
    Second = value(2),
    Third = value(3),
    {First, Second, Third, First} = branches(1, First, Second, Third),
    {Second, First} = branches(2, First, Second, Third),
    {Third, Third, Second} = branches(3, First, Second, Third),
    none = branches(4, First, Second, Third),
    ok.

branches(N, A, B, C) ->
    collect(),
    case id(N) of
        1 ->
            D = id(A),
            E = id(B),
            F = id(C),
            G = id(D),
            collect(),
            {D, E, F, G};
        2 ->
            D = id(B),
            collect(),
            {D, A};
        3 ->
            D = id(C),
            E = id(D),
            collect(),
            {D, E, B};
        _ ->
            none
    end.

%% Heads and tails that are written to the stack, next to each other or not.
lists_to_stack() ->
    {[c, d], a, b} = two_cells([a, b, c, d]),
    {[b, c, d], a} = one_cell([a, b, c, d]),
    {[], a} = one_cell([a]),
    [{1, [2, 3]}, {2, [3]}, {3, []}] = cells([1, 2, 3]),
    ok.

one_cell(List) ->
    [Head | Tail] = id(List),
    collect(),
    Kept = id({Tail, Head}),
    {Tail, Head} = Kept,
    Kept.

two_cells(List) ->
    [Head1 | Tail1] = id(List),
    [Head2 | Tail2] = Tail1,
    collect(),
    true = length(id(Tail1)) =:= length(id(Tail2)) + 1,
    {Tail2, Head1, Head2}.

cells([]) ->
    [];
cells([Head | Tail]) ->
    Rest = cells(Tail),
    collect(),
    [{Head, Tail} | Rest].

%% The frame of the function that catches is the one that is used after.
exceptions() ->
    Values = [A, B, C, D, E] = values(5),
    {caught, Values} = catches(A, B, C, D, E, true),
    {returned, Values} = catches(A, B, C, D, E, false),
    ok.

catches(A, B, C, D, E, Raise) ->
    try raises(E, D, C, B, A, Raise) of
        [E, D, C, B, A] ->
            collect(),
            {returned, [A, B, C, D, E]}
    catch
        throw:[E, D, C, B, A] ->
            collect(),
            {caught, [A, B, C, D, E]}
    end.

raises(A, B, C, D, E, Raise) ->
    collect(),
    case id(Raise) of
        true -> throw([A, B, C, D, E]);
        false -> list_5(A, B, C, D, E)
    end.

%% push_N has a frame of N slots, and allocates nothing else until the recursion ends:
%% it is always the allocation of a frame that finds that there is no room and calls
%% the garbage collector.
pushes() ->
    ok = in_process(fun() ->
        [A1] = Values = values(1),
        Values = push_1(1040, A1),
        ok
    end),
    ok = in_process(fun() ->
        [A1, A2] = Values = values(2),
        Values = push_2(540, A1, A2),
        ok
    end),
    ok = in_process(fun() ->
        [A1, A2, A3] = Values = values(3),
        Values = push_3(373, A1, A2, A3),
        ok
    end),
    ok = in_process(fun() ->
        [A1, A2, A3, A4] = Values = values(4),
        Values = push_4(290, A1, A2, A3, A4),
        ok
    end),
    ok = in_process(fun() ->
        [A1, A2, A3, A4, A5] = Values = values(5),
        Values = push_5(240, A1, A2, A3, A4, A5),
        ok
    end),
    ok = in_process(fun() ->
        [A1, A2, A3, A4, A5, A6] = Values = values(6),
        Values = push_6(206, A1, A2, A3, A4, A5, A6),
        ok
    end),
    ok = in_process(fun() ->
        [A1, A2, A3, A4, A5, A6, A7] = Values = values(7),
        Values = push_7(182, A1, A2, A3, A4, A5, A6, A7),
        ok
    end),
    ok = in_process(fun() ->
        [A1, A2, A3, A4, A5, A6, A7, A8] = Values = values(8),
        Values = push_8(165, A1, A2, A3, A4, A5, A6, A7, A8),
        ok
    end),
    ok = in_process(fun() ->
        [A1, A2, A3, A4, A5, A6, A7, A8, A9] = Values = values(9),
        Values = push_9(151, A1, A2, A3, A4, A5, A6, A7, A8, A9),
        ok
    end),
    ok = in_process(fun() ->
        [A1, A2, A3, A4, A5, A6, A7, A8, A9, A10] = Values = values(10),
        Values = push_10(140, A1, A2, A3, A4, A5, A6, A7, A8, A9, A10),
        ok
    end),
    ok = in_process(fun() ->
        [A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11] = Values = values(11),
        Values = push_11(130, A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11),
        ok
    end),
    ok = in_process(fun() ->
        [A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12] = Values = values(12),
        Values = push_12(123, A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12),
        ok
    end),
    ok = in_process(fun() ->
        [A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13] = Values = values(13),
        Values = push_13(116, A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13),
        ok
    end),
    ok = in_process(fun() ->
        [A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13, A14] = Values = values(14),
        Values = push_14(111, A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13, A14),
        ok
    end),
    ok = in_process(fun() ->
        [A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13, A14, A15] = Values = values(15),
        Values = push_15(106, A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13, A14, A15),
        ok
    end),
    ok = in_process(fun() ->
        [A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13, A14, A15, A16] =
            Values = values(16),
        Values = push_16(
            102, A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13, A14, A15, A16
        ),
        ok
    end),
    ok = in_process(fun() ->
        [A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13, A14, A15, A16, A17] =
            Values = values(17),
        Values = push_17(
            98, A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13, A14, A15, A16, A17
        ),
        ok
    end),
    ok = in_process(fun() ->
        [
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
            A15,
            A16,
            A17,
            A18,
            A19,
            A20,
            A21,
            A22,
            A23,
            A24,
            A25,
            A26,
            A27,
            A28,
            A29,
            A30,
            A31,
            A32
        ] = Values = values(32),
        Values = push_32(
            71,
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
            A15,
            A16,
            A17,
            A18,
            A19,
            A20,
            A21,
            A22,
            A23,
            A24,
            A25,
            A26,
            A27,
            A28,
            A29,
            A30,
            A31,
            A32
        ),
        ok
    end),
    ok.

push_1(0, A1) ->
    [A1];
push_1(Depth, A1) ->
    Result = push_1(Depth - 1, A1),
    [A1] = Result,
    Result.

push_2(0, A1, A2) ->
    [A1, A2];
push_2(Depth, A1, A2) ->
    Result = push_2(Depth - 1, A1, A2),
    [A1, A2] = Result,
    Result.

push_3(0, A1, A2, A3) ->
    [A1, A2, A3];
push_3(Depth, A1, A2, A3) ->
    Result = push_3(Depth - 1, A1, A2, A3),
    [A1, A2, A3] = Result,
    Result.

push_4(0, A1, A2, A3, A4) ->
    [A1, A2, A3, A4];
push_4(Depth, A1, A2, A3, A4) ->
    Result = push_4(Depth - 1, A1, A2, A3, A4),
    [A1, A2, A3, A4] = Result,
    Result.

push_5(0, A1, A2, A3, A4, A5) ->
    [A1, A2, A3, A4, A5];
push_5(Depth, A1, A2, A3, A4, A5) ->
    Result = push_5(Depth - 1, A1, A2, A3, A4, A5),
    [A1, A2, A3, A4, A5] = Result,
    Result.

push_6(0, A1, A2, A3, A4, A5, A6) ->
    [A1, A2, A3, A4, A5, A6];
push_6(Depth, A1, A2, A3, A4, A5, A6) ->
    Result = push_6(Depth - 1, A1, A2, A3, A4, A5, A6),
    [A1, A2, A3, A4, A5, A6] = Result,
    Result.

push_7(0, A1, A2, A3, A4, A5, A6, A7) ->
    [A1, A2, A3, A4, A5, A6, A7];
push_7(Depth, A1, A2, A3, A4, A5, A6, A7) ->
    Result = push_7(Depth - 1, A1, A2, A3, A4, A5, A6, A7),
    [A1, A2, A3, A4, A5, A6, A7] = Result,
    Result.

push_8(0, A1, A2, A3, A4, A5, A6, A7, A8) ->
    [A1, A2, A3, A4, A5, A6, A7, A8];
push_8(Depth, A1, A2, A3, A4, A5, A6, A7, A8) ->
    Result = push_8(Depth - 1, A1, A2, A3, A4, A5, A6, A7, A8),
    [A1, A2, A3, A4, A5, A6, A7, A8] = Result,
    Result.

push_9(0, A1, A2, A3, A4, A5, A6, A7, A8, A9) ->
    [A1, A2, A3, A4, A5, A6, A7, A8, A9];
push_9(Depth, A1, A2, A3, A4, A5, A6, A7, A8, A9) ->
    Result = push_9(Depth - 1, A1, A2, A3, A4, A5, A6, A7, A8, A9),
    [A1, A2, A3, A4, A5, A6, A7, A8, A9] = Result,
    Result.

push_10(0, A1, A2, A3, A4, A5, A6, A7, A8, A9, A10) ->
    [A1, A2, A3, A4, A5, A6, A7, A8, A9, A10];
push_10(Depth, A1, A2, A3, A4, A5, A6, A7, A8, A9, A10) ->
    Result = push_10(Depth - 1, A1, A2, A3, A4, A5, A6, A7, A8, A9, A10),
    [A1, A2, A3, A4, A5, A6, A7, A8, A9, A10] = Result,
    Result.

push_11(0, A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11) ->
    [A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11];
push_11(Depth, A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11) ->
    Result = push_11(Depth - 1, A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11),
    [A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11] = Result,
    Result.

push_12(0, A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12) ->
    [A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12];
push_12(Depth, A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12) ->
    Result = push_12(Depth - 1, A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12),
    [A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12] = Result,
    Result.

push_13(0, A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13) ->
    [A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13];
push_13(Depth, A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13) ->
    Result = push_13(Depth - 1, A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13),
    [A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13] = Result,
    Result.

push_14(0, A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13, A14) ->
    [A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13, A14];
push_14(Depth, A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13, A14) ->
    Result = push_14(Depth - 1, A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13, A14),
    [A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13, A14] = Result,
    Result.

push_15(0, A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13, A14, A15) ->
    [A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13, A14, A15];
push_15(Depth, A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13, A14, A15) ->
    Result = push_15(Depth - 1, A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13, A14, A15),
    [A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13, A14, A15] = Result,
    Result.

push_16(0, A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13, A14, A15, A16) ->
    [A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13, A14, A15, A16];
push_16(Depth, A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13, A14, A15, A16) ->
    Result = push_16(
        Depth - 1, A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13, A14, A15, A16
    ),
    [A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13, A14, A15, A16] = Result,
    Result.

push_17(0, A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13, A14, A15, A16, A17) ->
    [A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13, A14, A15, A16, A17];
push_17(Depth, A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13, A14, A15, A16, A17) ->
    Result = push_17(
        Depth - 1, A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13, A14, A15, A16, A17
    ),
    [A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13, A14, A15, A16, A17] = Result,
    Result.

push_32(
    0,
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
    A15,
    A16,
    A17,
    A18,
    A19,
    A20,
    A21,
    A22,
    A23,
    A24,
    A25,
    A26,
    A27,
    A28,
    A29,
    A30,
    A31,
    A32
) ->
    [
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
        A15,
        A16,
        A17,
        A18,
        A19,
        A20,
        A21,
        A22,
        A23,
        A24,
        A25,
        A26,
        A27,
        A28,
        A29,
        A30,
        A31,
        A32
    ];
push_32(
    Depth,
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
    A15,
    A16,
    A17,
    A18,
    A19,
    A20,
    A21,
    A22,
    A23,
    A24,
    A25,
    A26,
    A27,
    A28,
    A29,
    A30,
    A31,
    A32
) ->
    Result = push_32(
        Depth - 1,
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
        A15,
        A16,
        A17,
        A18,
        A19,
        A20,
        A21,
        A22,
        A23,
        A24,
        A25,
        A26,
        A27,
        A28,
        A29,
        A30,
        A31,
        A32
    ),
    [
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
        A15,
        A16,
        A17,
        A18,
        A19,
        A20,
        A21,
        A22,
        A23,
        A24,
        A25,
        A26,
        A27,
        A28,
        A29,
        A30,
        A31,
        A32
    ] = Result,
    Result.

recursion(Depth) ->
    ok = recursion_0(Depth),
    ok = recursion_1(Depth),
    ok = recursion_2(Depth),
    ok = recursion_3(Depth),
    ok = recursion_4(Depth),
    ok = recursion_5(Depth),
    ok = recursion_6(Depth),
    ok = recursion_7(Depth),
    ok = recursion_16(Depth),
    ok.

%% recurse_N has a frame with N values, besides the one that the call of the function
%% itself needs. The depth is also the number of frames that are checked on return.
recursion_0(Depth) ->
    Expected = Depth * 0,
    Expected = recurse_0(Depth),
    ok.

recurse_0(0) ->
    0;
recurse_0(Depth) ->
    Count = recurse_0(Depth - 1),
    id(Count).

recursion_1(Depth) ->
    Expected = Depth * 1,
    Expected = recurse_1(Depth),
    ok.

recurse_1(0) ->
    0;
recurse_1(Depth) ->
    V1 = value(Depth + 1),
    Count = recurse_1(Depth - 1),
    Count +
        check(
            [
                V1
            ],
            1,
            0
        ).

recursion_2(Depth) ->
    Expected = Depth * 2,
    Expected = recurse_2(Depth),
    ok.

recurse_2(0) ->
    0;
recurse_2(Depth) ->
    V1 = value(Depth + 1),
    V2 = value(Depth + 2),
    Count = recurse_2(Depth - 1),
    Count +
        check(
            [
                V1, V2
            ],
            1,
            0
        ).

recursion_3(Depth) ->
    Expected = Depth * 3,
    Expected = recurse_3(Depth),
    ok.

recurse_3(0) ->
    0;
recurse_3(Depth) ->
    V1 = value(Depth + 1),
    V2 = value(Depth + 2),
    V3 = value(Depth + 3),
    Count = recurse_3(Depth - 1),
    Count +
        check(
            [
                V1, V2, V3
            ],
            1,
            0
        ).

recursion_4(Depth) ->
    Expected = Depth * 4,
    Expected = recurse_4(Depth),
    ok.

recurse_4(0) ->
    0;
recurse_4(Depth) ->
    V1 = value(Depth + 1),
    V2 = value(Depth + 2),
    V3 = value(Depth + 3),
    V4 = value(Depth + 4),
    Count = recurse_4(Depth - 1),
    Count +
        check(
            [
                V1, V2, V3, V4
            ],
            1,
            0
        ).

recursion_5(Depth) ->
    Expected = Depth * 5,
    Expected = recurse_5(Depth),
    ok.

recurse_5(0) ->
    0;
recurse_5(Depth) ->
    V1 = value(Depth + 1),
    V2 = value(Depth + 2),
    V3 = value(Depth + 3),
    V4 = value(Depth + 4),
    V5 = value(Depth + 5),
    Count = recurse_5(Depth - 1),
    Count +
        check(
            [
                V1, V2, V3, V4, V5
            ],
            1,
            0
        ).

recursion_6(Depth) ->
    Expected = Depth * 6,
    Expected = recurse_6(Depth),
    ok.

recurse_6(0) ->
    0;
recurse_6(Depth) ->
    V1 = value(Depth + 1),
    V2 = value(Depth + 2),
    V3 = value(Depth + 3),
    V4 = value(Depth + 4),
    V5 = value(Depth + 5),
    V6 = value(Depth + 6),
    Count = recurse_6(Depth - 1),
    Count +
        check(
            [
                V1, V2, V3, V4, V5, V6
            ],
            1,
            0
        ).

recursion_7(Depth) ->
    Expected = Depth * 7,
    Expected = recurse_7(Depth),
    ok.

recurse_7(0) ->
    0;
recurse_7(Depth) ->
    V1 = value(Depth + 1),
    V2 = value(Depth + 2),
    V3 = value(Depth + 3),
    V4 = value(Depth + 4),
    V5 = value(Depth + 5),
    V6 = value(Depth + 6),
    V7 = value(Depth + 7),
    Count = recurse_7(Depth - 1),
    Count +
        check(
            [
                V1, V2, V3, V4, V5, V6, V7
            ],
            1,
            0
        ).

recursion_16(Depth) ->
    Expected = Depth * 16,
    Expected = recurse_16(Depth),
    ok.

recurse_16(0) ->
    0;
recurse_16(Depth) ->
    V1 = value(Depth + 1),
    V2 = value(Depth + 2),
    V3 = value(Depth + 3),
    V4 = value(Depth + 4),
    V5 = value(Depth + 5),
    V6 = value(Depth + 6),
    V7 = value(Depth + 7),
    V8 = value(Depth + 8),
    V9 = value(Depth + 9),
    V10 = value(Depth + 10),
    V11 = value(Depth + 11),
    V12 = value(Depth + 12),
    V13 = value(Depth + 13),
    V14 = value(Depth + 14),
    V15 = value(Depth + 15),
    V16 = value(Depth + 16),
    Count = recurse_16(Depth - 1),
    Count +
        check(
            [
                V1, V2, V3, V4, V5, V6, V7, V8, V9, V10, V11, V12, V13, V14, V15, V16
            ],
            1,
            0
        ).

%% Number of values, that must be the ones of the same call.
check([], _Index, Count) ->
    Count;
check([{N, [M]} | Tail], Index, Count) when M =:= N + 1 ->
    ok = follows(Tail, N + 1),
    check(Tail, Index + 1, Count + 1).

follows([], _N) -> ok;
follows([{N, [_]} | _Tail], N) -> ok.
