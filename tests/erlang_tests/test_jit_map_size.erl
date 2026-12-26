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

-module(test_jit_map_size).

-export([start/0, check/1]).

%% Exercises the JIT inline for erlang:map_size/1 on a value the Type chunk
%% proves is a map (the is_map/1 guard gives the operand a plain t_map type).
%% Covers both the flat (small) and tree (large) map representations, including
%% the empty map, so a wrong header/size read is caught behaviourally.

start() ->
    0 = check(mk(0)),
    1 = check(mk(1)),
    2 = check(mk(2)),
    7 = check(mk(7)),
    32 = check(mk(32)),
    100 = check(mk(100)),
    3 = check(id(#{x => 1, y => 2, z => 3})),
    ok = every_size(0, 200, #{}),
    ok = every_size_down(200, mk(200)),
    1000 = check(mk(1000)),
    ok = size_among_live_values(id(0)),
    ok = size_as_condition(id(0)),
    0.

check(M) when is_map(M) -> map_size(M).

%% A map changes its representation on the way: every size of both is read, and the
%% size of the map built at once must be the same.
every_size(Max, Max, Map) ->
    Max = check(Map),
    ok;
every_size(N, Max, Map) ->
    N = check(Map),
    N = check(mk(N)),
    every_size(N + 1, Max, Map#{N => {N}}).

every_size_down(0, Map) ->
    0 = check(Map),
    ok;
every_size_down(N, Map) ->
    N = check(Map),
    every_size_down(N - 1, maps:remove(N, Map)).

%% The size is a term as any other: it is kept over a garbage collection, and the
%% values around it are not touched.
size_among_live_values(N) when N > 100 ->
    ok;
size_among_live_values(N) ->
    Map = mk(N),
    {a, N, Map, N1, "b"} = around(a, Map, "b"),
    N1 = N + 1,
    size_among_live_values(N + 7).

around(A, Map, B) when is_map(Map) ->
    Size = map_size(Map),
    erlang:garbage_collect(),
    {A, Size, Map, Size + 1, B}.

size_as_condition(N) when N > 100 ->
    ok;
size_as_condition(N) ->
    Map = mk(N),
    Expected =
        if
            N =:= 0 -> empty;
            N < 33 -> small;
            true -> large
        end,
    Expected = condition(Map),
    size_as_condition(N + 1).

condition(Map) when is_map(Map), map_size(Map) =:= 0 -> empty;
condition(Map) when is_map(Map), map_size(Map) < 33 -> small;
condition(Map) when is_map(Map) -> large.

mk(N) -> maps:from_list([{K, K} || K <- lists:seq(1, N)]).

id(X) -> X.
