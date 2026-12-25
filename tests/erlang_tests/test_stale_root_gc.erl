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

%% Garbage collections with 17 live x registers or more. The first 16 of them and
%% a spare slot are in the same array. The spare slot has another root while the
%% heap is collected for some instructions, and must not be a root for the others:
%% it still has the address of a term that no longer exists.
-module(test_stale_root_gc).

-export([start/0]).

-define(ITERATIONS, 100).
-define(OPERATIONS, 20).
-define(LIVE_LIST, 50).

start() ->
    ok = check(fun assoc/18, fun(Map, I) -> Map#{1 => I, x => I} end),
    ok = check(fun exact/18, fun(Map, I) -> Map#{1 := I, 2 := I} end),
    0.

check(Operation, Expected) ->
    {Pid, Ref} = spawn_opt(
        fun() -> loop(?ITERATIONS, Operation, Expected, lists:seq(1, ?LIVE_LIST)) end,
        [monitor, {min_heap_size, 800}]
    ),
    receive
        {'DOWN', Ref, process, Pid, Reason} -> normal = Reason
    end,
    ok.

loop(0, _Operation, _Expected, _Live) ->
    ok;
loop(I, Operation, Expected, Live) ->
    BigMap = maps:from_list([{K, {K, I}} || K <- lists:seq(1, 25)]),
    %% Leave the address of a map in the spare slot, at an odd or an even offset
    %% in the heap
    Padding = padding(I rem 2),
    Map = #{a => {I}, b => [I]},
    {#{a := 1, b := 2}, Map} = park(1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, Map),
    true = Padding =:= padding(I rem 2),
    %% Collect garbage several times without updating the spare slot. The heap is
    %% alternately in two blocks, so the address is in the heap again.
    garbage(1500 + I * 37 rem 750, []),
    %% The next collection is one of the operation
    ok = repeat(?OPERATIONS, Operation, Expected(BigMap, I), BigMap, I, Live),
    true = Live =:= lists:seq(1, ?LIVE_LIST),
    loop(I - 1, Operation, Expected, Live).

repeat(0, _Operation, _Expected, _Map, _I, _Live) ->
    ok;
repeat(N, Operation, Expected, Map, I, Live) ->
    Result = Operation(Map, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, I, Live),
    {Expected, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, I, Live} = Result,
    repeat(N - 1, Operation, Expected, Map, I, Live).

garbage(0, _Previous) -> ok;
garbage(N, _Previous) -> garbage(N - 1, [N]).

padding(0) -> {even};
padding(1) -> {odd, odd}.

%% The map is in an extended register, and is parked while the heap is collected
park(A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q) ->
    R = Q#{a => A, b => B},
    true = [B, C, D, E, F, G, H, I, J, K, L, M, N, O, P] =:= lists:seq(2, 16),
    {R, Q}.

%% The map is in the first register, so there is no other root
assoc(A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q, S) ->
    R = A#{1 => Q, x => Q},
    {R, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q, S}.

exact(A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q, S) ->
    R = A#{1 := Q, 2 := Q},
    {R, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q, S}.
