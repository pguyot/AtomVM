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

%% Single-key map updates that run out of heap, so that the garbage collection
%% happens inside the update, between reading its operands and using them.
%%
%% A process with a small heap performs every shape of update in a loop, with a
%% varying amount of garbage allocated right before each: the heap gets full at
%% the update itself every few iterations. The map, the key, the value and an
%% unrelated term that must survive are allocated by the iteration, so that any
%% of them that is not a root of the collection is left dangling.
-module(test_put_map_gc).

%% Called fully qualified, so that the compiler does not see through the call
-export([id/1, assoc_to_extended/16, exact_to_extended/16]).

-export([start/0]).

-define(ITERATIONS, 60).

%% With and without a generational collection
start() ->
    ok = run_with([{fullsweep_after, 65535}]),
    ok = run_with([{fullsweep_after, 0}]),
    0.

run_with(Opts) ->
    {Pid, Ref} = spawn_opt(fun run/0, [monitor, {min_heap_size, 100} | Opts]),
    receive
        {'DOWN', Ref, process, Pid, normal} -> ok;
        {'DOWN', Ref, process, Pid, Reason} -> {error, Reason}
    end.

%% Up to 48 entries a map that grows stays flat, up to 128 one that is built at
%% once does, and larger ones are hash tries.
run() ->
    ok = run_assoc(0),
    each(
        fun(Size) ->
            ok = run_assoc(Size),
            ok = run_exact(Size),
            ok = run_missing(Size)
        end,
        [1, 7, 48, 100, 200]
    ).

run_assoc(Size) ->
    each(
        fun(Shape) ->
            ok = loop(?ITERATIONS, Shape, new_or_present, Size)
        end,
        [
            fun assoc_x/4,
            fun assoc_src_y/4,
            fun assoc_key_y/4,
            fun assoc_value_y/4,
            fun assoc_all_y/4,
            fun assoc_src_literal/4,
            fun assoc_key_literal/4,
            fun assoc_value_literal/4,
            fun assoc_key_value_literal/4,
            fun assoc_all_literal/4,
            fun assoc_immediates/4,
            fun assoc_bignums/4,
            fun assoc_same/4,
            fun assoc_16/4,
            fun assoc_17/4,
            fun assoc_20/4,
            fun assoc_20_extended/4
            | to_extended(fun assoc_to_extended/4)
        ]
    ).

run_exact(Size) ->
    each(
        fun(Shape) ->
            ok = loop(?ITERATIONS, Shape, present, Size)
        end,
        [
            fun exact_x/4,
            fun exact_src_y/4,
            fun exact_key_y/4,
            fun exact_value_y/4,
            fun exact_all_y/4,
            fun exact_src_literal/4,
            fun exact_key_literal/4,
            fun exact_value_literal/4,
            fun exact_all_literal/4,
            fun exact_bignum/4,
            fun exact_guard/4,
            fun exact_16/4,
            fun exact_20_extended/4
            | to_extended(fun exact_to_extended/4)
        ]
    ).

%% TODO: the interpreter writes the result to an extended register that it has
%% freed, when that register is not live before the update.
to_extended(Shape) ->
    case erlang:system_info(emu_flavor) of
        jit -> [Shape];
        _ -> []
    end.

loop(0, _Shape, _Keys, _Size) ->
    ok;
loop(I, Shape, Keys, Size) ->
    Map = map(Size, I),
    garbage(I rem 23),
    {Result, Src, Key, Value, Live} = Shape(Map, key(Keys, Size, I), value(I), live(I)),
    ok = check_live(Live, I),
    ok = check_update(Result, Src, Key, Value),
    %% The source is left alone
    true = Map =:= map(Size, I),
    loop(I - 1, Shape, Keys, Size).

check_live(Live, I) ->
    true = Live =:= live(I),
    ok.

%% Checked directly, and against maps:merge/2, which is another code path.
check_update(Result, Src, Key, Value) ->
    true = map_get(Key, Result) =:= Value,
    Size =
        case is_map_key(Key, Src) of
            true -> map_size(Src);
            false -> map_size(Src) + 1
        end,
    Size = map_size(Result),
    true = Result =:= put_other(Key, Value, Src),
    ok.

put_other(Key, Value, Src) ->
    maps:merge(Src, maps:from_list([{Key, Value}])).

%% An exact update of a missing key is an error in a body, and fails the guard
%% in a guard, with everything live still there after the collection.
run_missing(Size) ->
    loop_missing(?ITERATIONS, Size).

loop_missing(0, _Size) ->
    ok;
loop_missing(I, Size) ->
    Map = map(Size, I),
    garbage(I rem 23),
    {error, Error, Map1, Key1, Live1} = exact_missing(Map, {missing, I}, value(I), live(I)),
    Error = missing_key_error({missing, I}),
    true = Map1 =:= map(Size, I),
    true = Key1 =:= {missing, I},
    ok = check_live(Live1, I),
    garbage(I rem 19),
    {no_match, Map2, Key2, Value2, Live2} = exact_guard(Map, {missing, I}, value(I), live(I)),
    true = Map2 =:= map(Size, I),
    true = Key2 =:= {missing, I},
    true = Value2 =:= value(I),
    ok = check_live(Live2, I),
    loop_missing(I - 1, Size).

missing_key_error(Key) ->
    case erlang:system_info(machine) of
        "BEAM" -> {badkey, Key};
        _ -> badarg
    end.

map(Size, I) ->
    maps:from_list([{{k, N}, {v, N, I}} || N <- lists:seq(1, Size)]).

key(new_or_present, Size, I) when Size =:= 0 orelse I rem 2 =:= 0 -> {new, I};
key(_, Size, I) -> {k, 1 + (I rem Size)}.

value(I) -> [I, {value, I}].

live(I) -> {live, I, [I, I + 1]}.

each(_Fun, []) ->
    ok;
each(Fun, [H | T]) ->
    Fun(H),
    each(Fun, T).

garbage(0) -> [];
garbage(N) -> [N | garbage(N - 1)].

id(X) -> X.

%%
%% Map#{Key => Value}
%%

assoc_x(M, K, V, L) ->
    {M#{K => V}, M, K, V, L}.

assoc_src_y(M, K0, V0, L) ->
    {K, V} = ?MODULE:id({K0, V0}),
    {M#{K => V}, M, K, V, L}.

assoc_key_y(M0, K, V0, L) ->
    {M, V} = ?MODULE:id({M0, V0}),
    {M#{K => V}, M, K, V, L}.

assoc_value_y(M0, K0, V, L) ->
    {M, K} = ?MODULE:id({M0, K0}),
    {M#{K => V}, M, K, V, L}.

assoc_all_y(M, K, V, L) ->
    ?MODULE:id([]),
    R = M#{K => V},
    ?MODULE:id([]),
    {R, M, K, V, L}.

assoc_src_literal(_M, K, V, L) ->
    {
        #{{k, 1} => one, b => "two", {c} => <<"three">>}#{K => V},
        #{{k, 1} => one, b => "two", {c} => <<"three">>},
        K,
        V,
        L
    }.

assoc_key_literal(M, _K, V, L) ->
    {M#{{k, 1} => V}, M, {k, 1}, V, L}.

assoc_value_literal(M, K, _V, L) ->
    {M#{K => {"a", literal}}, M, K, {"a", literal}, L}.

assoc_key_value_literal(M, _K, _V, L) ->
    {M#{{new, "key"} => {"a", literal}}, M, {new, "key"}, {"a", literal}, L}.

%% Nothing here is a constant for the compiler to fold, but every operand is a
%% literal: the source is matched against one.
assoc_all_literal(_M, K, _V, L) ->
    M = #{{k, 1} => one, b => "two"},
    R = M#{{k, 1} => K},
    {R#{{"other", key} => {"a", literal}}, R, {"other", key}, {"a", literal}, L}.

assoc_immediates(M, _K, _V, L) ->
    {M#{an_atom => 42}, M, an_atom, 42, L}.

%% Bignums are allocated in a fragment when they are loaded
assoc_bignums(M, _K, _V, L) ->
    {
        M#{16#123456789ABCDEF0123456789 => -16#FEDCBA9876543210FEDCBA98},
        M,
        16#123456789ABCDEF0123456789,
        -16#FEDCBA9876543210FEDCBA98,
        L
    }.

%% The same term for all the operands
assoc_same(M, _K, _V, L) ->
    {M#{M => M}, M, M, M, L}.

%% As many live registers as there are in the context
assoc_16(M, K, V, L) ->
    assoc_live16(M, K, V, L, [L], 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, {L}).

assoc_live16(M, K, V, A, B, C, D, E, F, G, H, I, J, N, O, P) ->
    R = M#{K => V},
    {R, M, K, V, live16([A, B, C, D, E, F, G, H, I, J, N, O, P])}.

live16([L, [L], 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, {L}]) -> L.

%% The registers from x16 on are extended registers, allocated one by one. Here
%% the result goes to one that is not live before.
assoc_to_extended(M, K, V, L) ->
    {R, M1, K1, V1, A, B, C, D, E, F, G, H, I, J, N, O, P} =
        ?MODULE:assoc_to_extended(M, K, V, L, [L], 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, {L}),
    {R, M1, K1, V1, live16([A, B, C, D, E, F, G, H, I, J, N, O, P])}.

assoc_to_extended(M, K, V, A, B, C, D, E, F, G, H, I, J, N, O, P) ->
    {M#{K => V}, M, K, V, A, B, C, D, E, F, G, H, I, J, N, O, P}.

%% The value is an extended register
assoc_17(M, K, V, L) ->
    assoc_live17(L, [L], 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, {L}, M, K, V).

assoc_live17(A, B, C, D, E, F, G, H, I, J, N, O, P, Q, M, K, V) ->
    R = M#{K => V},
    {R, M, K, V, live17([A, B, C, D, E, F, G, H, I, J, N, O, P, Q])}.

live17([L, [L], 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, {L}]) -> L.

%% Four that are not operands
assoc_20(M, K, V, L) ->
    assoc_live20(M, K, V, L, [L], 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, [15 | L], 16, {L}).

assoc_live20(M, K, V, A, B, C, D, E, F, G, H, I, J, N, O, P, Q, S, T, U) ->
    R = M#{K => V},
    {R, M, K, V, live20([A, B, C, D, E, F, G, H, I, J, N, O, P, Q, S, T, U])}.

%% One that is not an operand, and the three operands
assoc_20_extended(M, K, V, L) ->
    assoc_live20_extended(
        L, [L], 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, [15 | L], 16, {L}, M, K, V
    ).

assoc_live20_extended(A, B, C, D, E, F, G, H, I, J, N, O, P, Q, S, T, U, M, K, V) ->
    R = M#{K => V},
    {R, M, K, V, live20([A, B, C, D, E, F, G, H, I, J, N, O, P, Q, S, T, U])}.

live20([L, [L], 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, [15 | L], 16, {L}]) -> L.

%%
%% Map#{Key := Value}
%%

exact_x(M, K, V, L) ->
    {M#{K := V}, M, K, V, L}.

exact_src_y(M, K0, V0, L) ->
    {K, V} = ?MODULE:id({K0, V0}),
    {M#{K := V}, M, K, V, L}.

exact_key_y(M0, K, V0, L) ->
    {M, V} = ?MODULE:id({M0, V0}),
    {M#{K := V}, M, K, V, L}.

exact_value_y(M0, K0, V, L) ->
    {M, K} = ?MODULE:id({M0, K0}),
    {M#{K := V}, M, K, V, L}.

exact_all_y(M, K, V, L) ->
    ?MODULE:id([]),
    R = M#{K := V},
    ?MODULE:id([]),
    {R, M, K, V, L}.

exact_src_literal(_M, _K, V, L) ->
    K = ?MODULE:id({k, 1}),
    {#{{k, 1} => one, b => "two"}#{K := V}, #{{k, 1} => one, b => "two"}, K, V, L}.

exact_key_literal(M, _K, V, L) ->
    {M#{{k, 1} := V}, M, {k, 1}, V, L}.

exact_value_literal(M, K, _V, L) ->
    {M#{K := {"a", literal}}, M, K, {"a", literal}, L}.

exact_all_literal(M, _K, _V, L) ->
    {M#{{k, 1} := {"a", literal}}, M, {k, 1}, {"a", literal}, L}.

exact_bignum(M, K, _V, L) ->
    {M#{K := 16#123456789ABCDEF0123456789}, M, K, 16#123456789ABCDEF0123456789, L}.

exact_16(M, K, V, L) ->
    exact_live16(M, K, V, L, [L], 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, {L}).

exact_live16(M, K, V, A, B, C, D, E, F, G, H, I, J, N, O, P) ->
    R = M#{K := V},
    {R, M, K, V, live16([A, B, C, D, E, F, G, H, I, J, N, O, P])}.

exact_to_extended(M, K, V, L) ->
    {R, M1, K1, V1, A, B, C, D, E, F, G, H, I, J, N, O, P} =
        ?MODULE:exact_to_extended(M, K, V, L, [L], 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, {L}),
    {R, M1, K1, V1, live16([A, B, C, D, E, F, G, H, I, J, N, O, P])}.

exact_to_extended(M, K, V, A, B, C, D, E, F, G, H, I, J, N, O, P) ->
    {M#{K := V}, M, K, V, A, B, C, D, E, F, G, H, I, J, N, O, P}.

exact_20_extended(M, K, V, L) ->
    exact_live20_extended(
        L, [L], 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, [15 | L], 16, {L}, M, K, V
    ).

exact_live20_extended(A, B, C, D, E, F, G, H, I, J, N, O, P, Q, S, T, U, M, K, V) ->
    R = M#{K := V},
    {R, M, K, V, live20([A, B, C, D, E, F, G, H, I, J, N, O, P, Q, S, T, U])}.

exact_missing(M, K, V, L) ->
    try M#{K := V} of
        R -> {ok, R}
    catch
        error:Error -> {error, Error, M, K, L}
    end.

exact_guard(M, K, V, L) when map_get(K, M#{K := V}) =:= V ->
    {put_other(K, V, M), M, K, V, L};
exact_guard(M, K, V, L) ->
    {no_match, M, K, V, L}.
