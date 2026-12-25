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

%% Instructions that allocate with many live x registers. The registers from x16
%% on are extended registers: those that are not live are freed on the way to a
%% garbage collection, and those that are must survive it.
%%
%% As in test_put_map_gc, a process with a small heap performs every operation in
%% a loop, with a varying amount of garbage allocated right before, so that the
%% heap gets full at the operation itself every few iterations.
-module(test_live_regs_gc).

-export([start/0]).

-define(ITERATIONS, 100).

%% All the arguments of the functions below are still live after the operation,
%% except Op, and the last one of them is a term. With assoc_literal, the map is
%% not in an x register: it is parked after the last live one while the heap is
%% collected.
-define(OPERATION(Op, Map, Bin, Term1, Term2),
    case Op of
        assoc -> Map#{a => Term1, d => Term2};
        assoc_literal -> (literal())#{a => Term1, d => Term2};
        exact -> Map#{a := Term1, b := Term2};
        create_bin -> <<7:16, Bin/binary, 1>>;
        match -> match(Bin)
    end
).

%% Inlined, so that both are part of the functions with the live registers
-compile({inline, [literal/0, match/1]}).

start() ->
    {Pid, Ref} = spawn_opt(fun run/0, [monitor, {min_heap_size, 100}]),
    receive
        {'DOWN', Ref, process, Pid, normal} -> 0;
        {'DOWN', Ref, process, Pid, Reason} -> {error, Reason}
    end.

run() ->
    each(
        fun(Op) ->
            each(
                fun({Live, Fun}) -> ok = loop(?ITERATIONS, Op, Live, Fun) end,
                [
                    {4, fun live_4/5},
                    {14, fun live_14/5},
                    {15, fun live_15/5},
                    {16, fun live_16/5},
                    {17, fun live_17/5},
                    {20, fun live_20/5}
                ]
            )
        end,
        [assoc, assoc_literal, exact, create_bin, match]
    ).

loop(0, _Op, _Live, _Fun) ->
    ok;
loop(I, Op, Live, Fun) ->
    Map = map(I),
    Bin = bin(I),
    garbage(I rem 23),
    {Result, LiveArgs} = Fun(Map, Bin, {c, I}, {d, I}, Op),
    %% Reuse the memory of the previous heap: what was not a root is lost
    garbage(300),
    true = LiveArgs =:= [Map, Bin, {c, I}] ++ lists:seq(4, Live - 1) ++ [{d, I}],
    true = Map =:= map(I),
    true = Bin =:= bin(I),
    true = Result =:= expected(Op, I),
    loop(I - 1, Op, Live, Fun).

map(I) -> maps:from_list([{a, {I}}, {b, [I]}, {c, I}]).

bin(I) -> list_to_binary([I, 2, 3, I]).

expected(assoc, I) ->
    maps:from_list([{a, {c, I}}, {b, [I]}, {c, I}, {d, {d, I}}]);
expected(assoc_literal, I) ->
    maps:from_list([{a, {c, I}}, {b, 2}, {d, {d, I}}]);
expected(exact, I) ->
    maps:from_list([{a, {c, I}}, {b, {d, I}}, {c, I}]);
expected(create_bin, I) ->
    list_to_binary([0, 7, I, 2, 3, I, 1]);
expected(match, I) ->
    {I, list_to_binary([2, 3, I])}.

each(_Fun, []) ->
    ok;
each(Fun, [H | T]) ->
    Fun(H),
    each(Fun, T).

garbage(0) -> [];
garbage(N) -> [N | garbage(N - 1)].

literal() -> #{a => {"literal"}, b => 2}.

match(<<First, Rest/binary>>) -> {First, Rest}.

live_4(A, B, C, D, Op) ->
    live(A, B, C, D, Op).

live(A, B, C, D, Op) ->
    R = ?OPERATION(Op, A, B, C, D),
    {R, [A, B, C, D]}.

live_14(A, B, C, D, Op) ->
    live(A, B, C, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, D, Op).

live(A, B, C, D, E, F, G, H, I, J, K, L, M, N, Op) ->
    R = ?OPERATION(Op, A, B, C, N),
    {R, [A, B, C, D, E, F, G, H, I, J, K, L, M, N]}.

live_15(A, B, C, D, Op) ->
    live(A, B, C, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, D, Op).

live(A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, Op) ->
    R = ?OPERATION(Op, A, B, C, O),
    {R, [A, B, C, D, E, F, G, H, I, J, K, L, M, N, O]}.

live_16(A, B, C, D, Op) ->
    live(A, B, C, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, D, Op).

live(A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Op) ->
    R = ?OPERATION(Op, A, B, C, P),
    {R, [A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P]}.

live_17(A, B, C, D, Op) ->
    live(A, B, C, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, D, Op).

live(A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q, Op) ->
    R = ?OPERATION(Op, A, B, C, Q),
    {R, [A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q]}.

live_20(A, B, C, D, Op) ->
    live(A, B, C, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, 17, 18, 19, D, Op).

live(A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q, S, T, U, Op) ->
    R = ?OPERATION(Op, A, B, C, U),
    {R, [A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q, S, T, U]}.
