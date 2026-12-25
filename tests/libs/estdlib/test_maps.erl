%
% This file is part of AtomVM.
%
% Copyright 2021 Fred Dushin <fred@dushin.net>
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

-module(test_maps).

-export([test/0, id/1]).

-include("etest.hrl").

%% Map comprehensions (`#{K => V || K := V <- M}') were introduced in OTP 26.
-if(?OTP_RELEASE >= 26).
-define(HAS_MAP_COMPREHENSION, true).
-endif.

test() ->
    ok = test_intersect_with(),
    ok = test_ordered_iterator_fold(),
    ok = test_without_take_update_groups(),
    ok = test_get(),
    ok = test_is_key(),
    ok = test_put(),
    ok = test_large_map_lookup(),
    ok = test_large_flat_map_conversion(),
    ok = test_large_map_as_key(),
    ok = test_large_map_exact_update(),
    ok = test_iterator(),
    ok = test_next(),
    ok = test_used_iterators(),
    ok = test_invalid_iterators(),
    ok = test_iteration_error_in_fun(),
    ok = test_iteration_gc(),
    HasIterator2 =
        case erlang:system_info(machine) of
            "BEAM" ->
                erlang:system_info(version) >= "14.";
            "ATOM" ->
                true
        end,
    case HasIterator2 of
        true ->
            ok = test_iterator_2_undefined(),
            ok = test_iterator_2_ordered(),
            ok = test_iterator_2_reversed(),
            ok = test_iterator_2_f(),
            ok = test_iterator_2_large(),
            ok = test_iterator_2_badarg();
        false ->
            ok
    end,
    ok = test_keys(),
    ok = test_values(),
    ok = test_large_projections(),
    ok = test_to_list(),
    ok = test_from_list(),
    ok = test_size(),
    ok = test_find(),
    ok = test_filter(),
    ok = test_fold(),
    ok = test_foreach(),
    ok = test_map(),
    ok = test_merge(),
    ok = test_loose_equality(),
    HasMergeWith =
        case erlang:system_info(machine) of
            "BEAM" ->
                erlang:system_info(version) >= "12.3";
            "ATOM" ->
                true
        end,
    case HasMergeWith of
        true ->
            ok = test_merge_with();
        false ->
            ok
    end,
    ok = test_remove(),
    ok = test_update(),
    ok = test_comprehension(),
    ok.

test_get() ->
    ?ASSERT_MATCH(maps:get(foo, id(#{foo => bar})), bar),
    ok = check_bad_map(fun() -> maps:get(bar, id(not_a_map)) end),
    ok = check_bad_key(fun() -> maps:get(bar, id(#{foo => bar})) end, bar),

    ?ASSERT_MATCH(maps:get(gnu, id(#{foo => bar}), gnat), gnat),
    ?ASSERT_ERROR(maps:get({hello}, id(#{foo => bar})), {badkey, {hello}}),
    ?ASSERT_ERROR(maps:get(gnu, id({hello})), {badmap, {hello}}),
    ok.

test_is_key() ->
    ?ASSERT_MATCH(maps:is_key(foo, id(#{foo => bar})), true),
    ok = check_bad_map(fun() -> maps:is_key(bar, id(not_a_map)) end),
    ?ASSERT_MATCH(maps:is_key(bar, id(#{foo => bar})), false),
    ?ASSERT_ERROR(maps:is_key(gnu, id({hello})), {badmap, {hello}}),
    ok.

test_put() ->
    ?ASSERT_MATCH(maps:put(foo, bar, id(#{})), #{foo => bar}),
    ?ASSERT_MATCH(maps:put(foo, bar, id(#{foo => bar})), #{foo => bar}),
    ?ASSERT_MATCH(maps:put(foo, tapas, id(#{foo => bar})), #{foo => tapas}),
    ?ASSERT_MATCH(maps:put(gnu, gnat, id(#{foo => bar})), #{foo => bar, gnu => gnat}),
    ok = check_bad_map(fun() -> maps:put(bar, tapas, id(not_a_map)) end),
    ok.

%% Exercise the large-map (binary-search) lookup path in term_find_map_pos:
%% build maps well over the linear-scan threshold by several construction
%% paths and key types, then check that every present key is found with its
%% value and that absent keys are reported missing.
test_large_map_lookup() ->
    N = 300,
    AtomKeys = [list_to_atom("key_" ++ integer_to_list(I)) || I <- lists:seq(1, N)],
    IntKeys = [I * 3 || I <- lists:seq(1, N)],
    ok = check_large_map(AtomKeys, [not_a_key, key_0, zzz]),
    ok = check_large_map(IntKeys, [-1, 2, 1000000]),
    ok = check_large_map(AtomKeys ++ IntKeys, [other, 7]),
    ok.

%% A map built entirely by maps:from_keys/2 stays in the flat representation
%% however large it grows, so its first insert has to convert a flat map far
%% bigger than the flat/hash threshold. That conversion reads the whole key
%% array at once, and sizing its scratch for the threshold rather than for the
%% map crashed the VM here (sets:from_list/1 + sets:add_element/2 is the shape
%% that found it).
test_large_flat_map_conversion() ->
    lists:foreach(
        fun(N) ->
            Flat = maps:from_keys(lists:seq(1, N), v),
            N = map_size(Flat),
            Grown = maps:put(extra, other, id(Flat)),
            true = (N + 1) =:= map_size(Grown),
            other = maps:get(extra, Grown),
            lists:foreach(fun(K) -> v = maps:get(K, Grown) end, lists:seq(1, N)),
            %% The original is untouched: the conversion must not alias it.
            N = map_size(Flat),
            error = maps:find(extra, Flat),
            %% And the converted map still behaves under further churn.
            Removed = maps:remove(1, Grown),
            true = N =:= map_size(Removed),
            error = maps:find(1, Removed)
        end,
        [129, 200, 1000]
    ),
    ok.

%% `Map#{K := V}' on a hash-backed map. The trie's put reports whether the key
%% was already there, so the update no longer navigates every key a second time
%% to check it first -- which means a missing key is now detected part-way
%% through the updates rather than before any of them. All of it still has to
%% raise, leave the source untouched, and apply every update when the keys are
%% present.
test_large_map_exact_update() ->
    N = 300,
    Big = lists:foldl(fun(K, A) -> A#{K => K} end, id(#{}), lists:seq(1, N)),
    N = map_size(Big),
    %% single key, present
    One = (id(Big))#{7 := seven},
    seven = maps:get(7, One),
    7 = maps:get(7, Big),
    N = map_size(One),
    %% several keys at once, all present
    Many = (id(Big))#{1 := a, 150 := b, 300 := c},
    [a, b, c] = [maps:get(K, Many) || K <- [1, 150, 300]],
    N = map_size(Many),
    %% a missing key raises, whether it is the only one or the last of several
    ok = expect_badarg(fun() -> (id(Big))#{absent := 1} end),
    ok = expect_badarg(fun() -> (id(Big))#{1 := a, absent := 1} end),
    %% and the source survives the attempt intact
    N = map_size(Big),
    1 = maps:get(1, Big),
    %% `=>' on the same map: several keys, a mix of updates and inserts
    Assoc = (id(Big))#{1 => x, {new, 1} => y, {new, 2} => z},
    x = maps:get(1, Assoc),
    y = maps:get({new, 1}, Assoc),
    true = (N + 2) =:= map_size(Assoc),
    N = map_size(Big),
    ok.

expect_badarg(Fun) ->
    try Fun() of
        Other -> {unexpected, Other}
    catch
        error:{badkey, _} -> ok;
        error:badarg -> ok
    end.

%% The same entries can sit in either map representation depending on how the
%% map was built, and the two enumerate them in different orders. A map is
%% itself a valid map key, so equal maps have to hash equally whichever
%% representation holds them -- otherwise a lookup finds the key or not
%% depending on the history of the term.
test_large_map_as_key() ->
    N = 200,
    %% maps:from_keys/2 stays flat at any size; folding puts converts.
    Flat = maps:from_keys(lists:seq(1, N), v),
    Grown = lists:foldl(fun(K, A) -> A#{K => v} end, id(#{}), lists:seq(1, N)),
    true = Flat =:= Grown,
    %% An outer map large enough that its lookups hash the key rather than
    %% scanning or comparing it.
    Outer0 = lists:foldl(fun(I, A) -> A#{{filler, I} => I} end, id(#{}), lists:seq(1, 300)),
    Outer = Outer0#{Flat => found},
    found = maps:get(Flat, Outer),
    found = maps:get(Grown, Outer),
    true = maps:is_key(Grown, Outer),
    Outer2 = Outer0#{Grown => found2},
    found2 = maps:get(Flat, Outer2),
    found2 = maps:get(Grown, Outer2),
    ok.

check_large_map(Keys, AbsentKeys) ->
    Pairs = [{K, {val, K}} || K <- Keys],
    %% from_list with shuffled input, then the same via incremental puts. The
    %% index-based reorder guarantees the input is not already in key order, so
    %% the map's sorted-keys invariant is built, not inherited.
    Len = length(Pairs),
    Shuffled = [
        P
     || {_, P} <- lists:sort([{(I * 7) rem Len, P} || {I, P} <- lists:zip(lists:seq(1, Len), Pairs)])
    ],
    M1 = maps:from_list(Shuffled),
    M2 = lists:foldl(fun({K, V}, Acc) -> Acc#{K => V} end, id(#{}), Shuffled),
    lists:foreach(
        fun(M) ->
            true = (map_size(M) >= 300),
            lists:foreach(
                fun({K, V}) ->
                    V = maps:get(K, M),
                    {ok, V} = maps:find(K, M),
                    true = maps:is_key(K, M)
                end,
                Pairs
            ),
            lists:foreach(
                fun(K) ->
                    error = maps:find(K, M),
                    false = maps:is_key(K, M)
                end,
                AbsentKeys
            )
        end,
        [M1, M2]
    ),
    ok.

test_iterator() ->
    Map = #{c => 3, a => 1, b => 2},
    Iterator0 = maps:iterator(Map),
    {XK, XV, Iterator1} = maps:next(Iterator0),
    {YK, YV, Iterator2} = maps:next(Iterator1),
    {ZK, ZV, Iterator3} = maps:next(Iterator2),
    [{a, 1}, {b, 2}, {c, 3}] = lists:sort([{XK, XV}, {YK, YV}, {ZK, ZV}]),
    none = maps:next(Iterator3),
    none = maps:next(none),

    EmptyMap = maps:new(),
    EmptyIterator = maps:iterator(EmptyMap),
    none = maps:next(EmptyIterator),

    ok.

%% maps:next/1 returns several associations at once, and the number of
%% associations depends on the map: use sizes around what it may be, as well as
%% flat and hash maps, on AtomVM and on BEAM.
iteration_sizes() ->
    [0, 1, 2, 3, 7, 8, 9, 30, 32, 33, 39, 40, 41, 128, 129, 1000].

iteration_map(N) ->
    maps:from_list([{I, {value, [I]}} || I <- lists:seq(1, N)]).

walk(Iterator) ->
    case maps:next(Iterator) of
        {K, V, Next} -> [{K, V} | walk(Next)];
        none -> []
    end.

%% The associations that remain after having taken the first ones
skip(0, Iterator) ->
    Iterator;
skip(N, Iterator) ->
    case maps:next(Iterator) of
        {_K, _V, Next} -> skip(N - 1, Next);
        none -> none
    end.

test_next() ->
    lists:foreach(
        fun(N) ->
            Map = iteration_map(N),
            Iterator = maps:iterator(Map),
            [_Path | Map] = Iterator,
            Entries = walk(Iterator),
            ?ASSERT_EQUALS(length(Entries), N),
            ?ASSERT_EQUALS(lists:sort(Entries), lists:sort(maps:to_list(Map))),
            ?ASSERT_EQUALS(Entries, maps:to_list(Iterator)),
            check_next(Iterator, Entries)
        end,
        iteration_sizes()
    ),
    none = maps:next(id(none)),
    {a, b, none} = maps:next(id({a, b, none})),
    lists:foreach(
        fun(Garbage) ->
            ?ASSERT_ERROR(maps:next(Garbage), badarg)
        end,
        [
            foo,
            0,
            [],
            {},
            {a, b},
            {a, b, c, d},
            #{a => 1},
            <<>>,
            self(),
            [0],
            [0 | foo],
            [foo | #{a => 1}],
            [{a} | #{a => 1}],
            [{[]} | iteration_map(1000)],
            [[missing] | #{a => 1}],
            [[missing] | iteration_map(1000)],
            [2 | #{a => 1}],
            [-1 | #{a => 1}]
        ]
    ),
    ok.

%% Every iterator met on the way gives the same associations when used again,
%% including when it was kept in the meantime, or copied. How many associations
%% are returned at once may vary.
check_next(Iterator, Entries) ->
    Iterators = check_next_1(Iterator, Entries, []),
    put(iterators, Iterators),
    self() ! {iterators, get(iterators)},
    receive
        {iterators, Received} -> ok
    end,
    lists:foreach(
        fun({Kept, First}) -> ?ASSERT_EQUALS(first(Kept), First) end,
        erase(iterators) ++ Received
    ).

check_next_1(Iterator, Entries, Acc) ->
    First = first(Iterator),
    ?ASSERT_EQUALS(first(Iterator), First),
    Next = maps:next(Iterator),
    %% What is returned is an iterator as well
    Next = maps:next(Next),
    case {Next, Entries} of
        {none, []} ->
            [{Iterator, First} | Acc];
        {{K, V, NextIterator}, [{K, V} | T]} when length(Acc) < 100 ->
            check_next_1(NextIterator, T, [{Iterator, First} | Acc]);
        {{K, V, NextIterator}, [{K, V} | T]} ->
            check_next_1(NextIterator, T, Acc)
    end.

first(Iterator) ->
    case maps:next(Iterator) of
        {K, V, _Next} -> {K, V};
        none -> none
    end.

%% Functions that accept an iterator go on with the associations that remain.
test_used_iterators() ->
    lists:foreach(
        fun({N, Steps}) ->
            lists:foreach(
                fun(Step) ->
                    Iterator = skip(Step, maps:iterator(iteration_map(N))),
                    check_remaining(Iterator, N - Step),
                    check_remaining(maps:next(Iterator), N - Step)
                end,
                Steps
            )
        end,
        [
            {0, [0]},
            {1, [0, 1]},
            {9, [0, 1, 7, 8, 9]},
            {100, [0, 1, 7, 8, 9, 31, 32, 33, 40, 41, 99, 100]},
            {1000, [0, 1, 7, 8, 9, 31, 32, 33, 40, 41, 500, 999, 1000]}
        ]
    ).

check_remaining(Iterator, Expected) ->
    Entries = maps:to_list(Iterator),
    ?ASSERT_EQUALS(length(Entries), Expected),
    ?ASSERT_EQUALS(Entries, walk(Iterator)),
    ?ASSERT_EQUALS(
        maps:fold(fun(K, V, Acc) -> [{K, V} | Acc] end, [], Iterator), lists:reverse(Entries)
    ),
    ?ASSERT_EQUALS(
        maps:map(fun(K, _V) -> K + 1 end, Iterator),
        maps:from_list([{K, K + 1} || {K, _V} <- Entries])
    ),
    ?ASSERT_EQUALS(
        maps:filter(fun(K, _V) -> K rem 3 =:= 0 end, Iterator),
        maps:from_list([{K, V} || {K, V} <- Entries, K rem 3 =:= 0])
    ),
    ok = maps:foreach(fun(K, V) -> self() ! {foreach, K, V} end, Iterator),
    lists:foreach(
        fun({K, V}) ->
            receive
                {foreach, K1, V1} -> ?ASSERT_EQUALS({K1, V1}, {K, V})
            after 0 -> error({missing, K})
            end
        end,
        Entries
    ),
    receive
        {foreach, _, _} = Unexpected -> error(Unexpected)
    after 0 -> ok
    end.

test_invalid_iterators() ->
    Fold = fun(K, _V, Acc) -> [K | Acc] end,
    True = fun(_K, _V) -> true end,
    lists:foreach(
        fun(Invalid) ->
            ?ASSERT_ERROR(maps:fold(Fold, [], Invalid), {badmap, Invalid}),
            ?ASSERT_ERROR(maps:map(True, Invalid), {badmap, Invalid}),
            ?ASSERT_ERROR(maps:filter(True, Invalid), {badmap, Invalid}),
            ?ASSERT_ERROR(maps:foreach(True, Invalid), {badmap, Invalid}),
            ?ASSERT_ERROR(maps:to_list(Invalid), {badmap, Invalid})
        end,
        [
            foo,
            [],
            {a, b},
            [0 | foo],
            [foo | #{a => 1}],
            [2 | #{a => 1}],
            [[missing] | #{a => 1}],
            %% Only the iterator that follows is invalid
            {a, b, foo},
            {a, b, {c, d, [foo | #{a => 1}]}}
        ]
    ).

%% An error raised by the function is not taken for an invalid iterator.
test_iteration_error_in_fun() ->
    lists:foreach(
        fun(MapOrIterator) ->
            Badarg = fun(_K, _V) -> error(badarg) end,
            ?ASSERT_ERROR(
                maps:fold(fun(_K, _V, _A) -> error(badarg) end, 0, MapOrIterator), badarg
            ),
            ?ASSERT_ERROR(maps:map(Badarg, MapOrIterator), badarg),
            ?ASSERT_ERROR(maps:filter(Badarg, MapOrIterator), badarg),
            ?ASSERT_ERROR(maps:foreach(Badarg, MapOrIterator), badarg)
        end,
        [#{a => 1}, maps:iterator(#{a => 1}), maps:next(maps:iterator(#{a => 1, b => 2}))]
    ).

%% Iterate in processes whose heap is always nearly full, so that getting the
%% next associations collects garbage. Other terms must not be affected.
test_iteration_gc() ->
    HeapOptions =
        case erlang:system_info(machine) of
            "BEAM" -> [{fullsweep_after, 0}];
            "ATOM" -> [{fullsweep_after, 0}, {atomvm_heap_growth, minimum}]
        end,
    lists:foreach(
        fun(N) ->
            {Pid, Ref} = spawn_opt(fun() -> iteration_gc(N) end, [monitor | HeapOptions]),
            receive
                {'DOWN', Ref, process, Pid, Reason} -> ?ASSERT_EQUALS(Reason, normal)
            end
        end,
        [3, 30, 1000]
    ).

iteration_gc(N) ->
    Map = iteration_map(N),
    Live = {live, [N, <<N:32>>], #{N => {N}}},
    Entries = lists:sort(maps:to_list(Map)),
    ?ASSERT_EQUALS(lists:sort(walk(maps:iterator(Map))), Entries),
    ?ASSERT_EQUALS(walk(maps:iterator(Map, ordered)), Entries),
    ?ASSERT_EQUALS(
        lists:sort(
            maps:fold(
                fun(K, V, Acc) ->
                    %% Some garbage
                    K = length(lists:seq(1, K rem 50)) + (K div 50) * 50,
                    [{K, V} | Acc]
                end,
                [],
                Map
            )
        ),
        Entries
    ),
    ?ASSERT_EQUALS(maps:map(fun(_K, V) -> V end, Map), Map),
    ?ASSERT_EQUALS(maps:filter(fun(_K, _V) -> true end, maps:iterator(Map)), Map),
    ?ASSERT_EQUALS(Map, iteration_map(N)),
    ?ASSERT_EQUALS(Live, {live, [N, <<N:32>>], #{N => {N}}}).

test_iterator_2_large() ->
    lists:foreach(
        fun(N) ->
            Map = iteration_map(N),
            Ordered = lists:sort(maps:to_list(Map)),
            Reversed = lists:reverse(Ordered),
            ?ASSERT_EQUALS(walk(maps:iterator(Map, ordered)), Ordered),
            ?ASSERT_EQUALS(walk(maps:iterator(Map, reversed)), Reversed),
            ?ASSERT_EQUALS(walk(maps:iterator(Map, fun(A, B) -> A >= B end)), Reversed),
            ?ASSERT_EQUALS(maps:to_list(maps:iterator(Map, ordered)), Ordered),
            ?ASSERT_EQUALS(lists:sort(walk(maps:iterator(Map, undefined))), Ordered),
            check_next(maps:iterator(Map, ordered), Ordered),
            check_remaining(skip(N div 2, maps:iterator(Map, reversed)), N - N div 2)
        end,
        iteration_sizes()
    ).

test_iterator_2_badarg() ->
    ?ASSERT_ERROR(maps:iterator(#{a => 1}, id(foo)), badarg),
    ?ASSERT_ERROR(maps:iterator(#{a => 1}, fun(_) -> true end), badarg),
    ok.

test_iterator_2_undefined() ->
    Map = #{c => 3, a => 1, b => 2},
    Iterator0 = maps:iterator(Map, undefined),
    {XK, XV, Iterator1} = maps:next(Iterator0),
    {YK, YV, Iterator2} = maps:next(Iterator1),
    {ZK, ZV, Iterator3} = maps:next(Iterator2),
    [{a, 1}, {b, 2}, {c, 3}] = lists:sort([{XK, XV}, {YK, YV}, {ZK, ZV}]),
    none = maps:next(Iterator3),
    none = maps:next(none),

    EmptyMap = maps:new(),
    EmptyIterator = maps:iterator(EmptyMap),
    none = maps:next(EmptyIterator),

    ok.

test_iterator_2_ordered() ->
    Map = #{c => 3, a => 1, b => 2},
    Iterator0 = maps:iterator(Map, ordered),
    {a, 1, Iterator1} = maps:next(Iterator0),
    {b, 2, Iterator2} = maps:next(Iterator1),
    {c, 3, Iterator3} = maps:next(Iterator2),
    none = maps:next(Iterator3),
    none = maps:next(none),

    EmptyMap = maps:new(),
    EmptyIterator = maps:iterator(EmptyMap),
    none = maps:next(EmptyIterator),

    ok.

test_iterator_2_reversed() ->
    Map = #{c => 3, a => 1, b => 2},
    Iterator0 = maps:iterator(Map, reversed),
    {c, 3, Iterator1} = maps:next(Iterator0),
    {b, 2, Iterator2} = maps:next(Iterator1),
    {a, 1, Iterator3} = maps:next(Iterator2),
    none = maps:next(Iterator3),
    none = maps:next(none),

    EmptyMap = maps:new(),
    EmptyIterator = maps:iterator(EmptyMap),
    none = maps:next(EmptyIterator),

    ok.

test_iterator_2_f_order(c, _) -> true;
test_iterator_2_f_order(a, b) -> true;
test_iterator_2_f_order(_, _) -> false.

test_iterator_2_f() ->
    Map = #{c => 3, a => 1, b => 2},
    Iterator0 = maps:iterator(Map, fun test_iterator_2_f_order/2),
    {c, 3, Iterator1} = maps:next(Iterator0),
    {a, 1, Iterator2} = maps:next(Iterator1),
    {b, 2, Iterator3} = maps:next(Iterator2),
    none = maps:next(Iterator3),
    none = maps:next(none),

    EmptyMap = maps:new(),
    EmptyIterator = maps:iterator(EmptyMap),
    none = maps:next(EmptyIterator),

    ok.

test_keys() ->
    ?ASSERT_MATCH(maps:keys(maps:new()), []),
    ?ASSERT_MATCH(lists:sort(maps:keys(#{a => 1, b => 2, c => 3})), [a, b, c]),
    ok = check_bad_map(fun() -> maps:keys(id(not_a_map)) end),
    ok.

test_values() ->
    ?ASSERT_MATCH(maps:values(maps:new()), []),
    ?ASSERT_MATCH(lists:sort(maps:values(#{a => 1, b => 2, c => 3})), [1, 2, 3]),
    ok = check_bad_map(fun() -> maps:values(id(not_a_map)) end),
    ok.

%% Compound keys and values exercise rooting when the result reservation
%% collects. Repeat after explicit collections and check the original map too.
test_large_projections() ->
    lists:foreach(
        fun(N) ->
            M = maps:from_list([{{key, I}, {value, [I, I + 1]}} || I <- lists:seq(1, N)]),
            lists:foreach(
                fun(_) ->
                    erlang:garbage_collect(),
                    assert_map_projections(M)
                end,
                lists:seq(1, 3)
            )
        end,
        [128, 129, 512, 2048]
    ),
    ok.

test_to_list() ->
    ?ASSERT_MATCH(maps:to_list(maps:new()), []),
    ?ASSERT_MATCH(lists:sort(maps:to_list(#{a => 1, b => 2, c => 3})), [{a, 1}, {b, 2}, {c, 3}]),
    ok = check_bad_map(fun() -> maps:to_list(id(not_a_map)) end),
    ok.

test_from_list() ->
    ?ASSERT_EQUALS(maps:from_list([]), #{}),
    ?ASSERT_EQUALS(maps:from_list([{a, 1}, {b, 2}, {c, 3}]), #{a => 1, b => 2, c => 3}),
    ?ASSERT_ERROR(maps:from_list(id(foo)), badarg),
    ?ASSERT_ERROR(maps:from_list(id([improper | list])), badarg),
    %% Single element.
    check_from_list([{x, 1}]),
    %% Later duplicates override earlier ones.
    ?ASSERT_EQUALS(maps:from_list([{a, 1}, {a, 2}, {a, 3}]), #{a => 3}),
    check_from_list([{a, 1}, {b, 2}, {a, 3}, {c, 4}, {b, 5}]),
    %% Unsorted input.
    check_from_list([{3, c}, {1, a}, {2, b}, {0, z}]),
    %% Small and large input lists, including the flat/hash boundary.
    check_from_list([{I, I * 2} || I <- lists:seq(1, 40)]),
    check_from_list([{I, I} || I <- lists:seq(40, 1, -1)]),
    check_from_list([{{b_var, I}, I} || I <- lists:seq(1, 100)]),
    %% Large list with duplicates (last wins).
    check_from_list([{I rem 30, I} || I <- lists:seq(1, 200)]),
    lists:foreach(
        fun(N) ->
            check_from_list([{{b_var, I}, {value, [I]}} || I <- lists:seq(N, 1, -1)]),
            %% Many input entries can collapse to either representation.
            check_from_list([{{b_var, I rem N}, I} || I <- lists:seq(1, 3 * N)])
        end,
        [127, 128, 129, 512, 2048]
    ),
    %% Distinguish exact numeric keys; structurally equal keys keep the last value.
    Mixed = [1, 1.0, 0.0, -0.0, a, {key, [1, 2]}, <<"key">>, self(), make_ref()],
    check_from_list([{K, I} || I <- lists:seq(1, 30), K <- Mixed]),
    %% These integer keys have the same internal 32-bit hash. Neither may
    %% disappear when duplicate runs are grouped by hash before term order.
    CollisionKeys = [46834102, 7327637],
    check_from_list(
        [{I, I} || I <- lists:seq(1, 200)] ++
            [{K, V} || V <- lists:seq(1, 10), K <- CollisionKeys]
    ),
    check_from_list([{K, V} || V <- lists:seq(1, 100), K <- CollisionKeys]),
    ?ASSERT_ERROR(maps:from_list(lists:duplicate(200, {a, 1}) ++ [bad]), badarg),
    %% Mixed immediate / tuple keys.
    check_from_list([{a, 1}, {1, b}, {{t, 2}, c}, {-5, d}, {<<"k">>, e}]),
    ok.

%% maps:from_list/1 must agree with a left-fold of inserts (later entries win).
check_from_list(KVs) ->
    Got = maps:from_list(KVs),
    Expected = lists:foldl(fun({K, V}, A) -> A#{K => V} end, #{}, KVs),
    ?ASSERT_EQUALS(Got, Expected),
    ?ASSERT_EQUALS(maps:size(Got), maps:size(Expected)),
    assert_map_projections(Got),
    Got.

test_size() ->
    ?ASSERT_MATCH(maps:size(maps:new()), 0),
    ?ASSERT_MATCH(maps:size(#{a => 1, b => 2, c => 3}), 3),
    ?ASSERT_ERROR(maps:size({hello}), {badmap, {hello}}),
    ok = check_bad_map(fun() -> maps:size(id(not_a_map)) end),
    ok.

test_find() ->
    ?ASSERT_MATCH(maps:find(foo, maps:new()), error),
    ?ASSERT_MATCH(maps:find(a, #{a => 1, b => 2, c => 3}), {ok, 1}),
    ?ASSERT_MATCH(maps:find(b, #{a => 1, b => 2, c => 3}), {ok, 2}),
    ?ASSERT_MATCH(maps:find(c, #{a => 1, b => 2, c => 3}), {ok, 3}),
    ?ASSERT_MATCH(maps:find(foo, #{a => 1, b => 2, c => 3}), error),
    ok = check_bad_map(fun() -> maps:find(foo, id(not_a_map)) end),
    ok.

test_filter() ->
    Filter = fun(_Key, Value) -> Value rem 2 == 0 end,
    ?ASSERT_EQUALS(maps:filter(Filter, maps:new()), #{}),
    ?ASSERT_EQUALS(maps:filter(Filter, #{a => 1, b => 2, c => 3}), #{b => 2}),
    ok = check_bad_map(fun() -> maps:filter(Filter, id(not_a_map)) end),
    ok = check_bad_map_or_badarg(fun() -> maps:filter(not_a_function, id(not_a_map)) end),
    ?ASSERT_ERROR(maps:filter(not_a_function, maps:new()), badarg),
    ok.

test_fold() ->
    Fun = fun(_Key, Value, Sum) -> Sum + Value end,
    ?ASSERT_EQUALS(maps:fold(Fun, 0, maps:new()), 0),
    ?ASSERT_EQUALS(maps:fold(Fun, 0, #{a => 1, b => 2, c => 3}), 6),
    ok = check_bad_map(fun() -> maps:fold(Fun, any, id(not_a_map)) end),
    ok = check_bad_map_or_badarg(fun() -> maps:fold(not_a_function, any, id(not_a_map)) end),
    ?ASSERT_ERROR(maps:fold(not_a_function, any, maps:new()), badarg),
    ok.

collect_foreach(Acc) ->
    Self = self(),
    receive
        {Self, Key, Value} ->
            collect_foreach([{Key, Value} | Acc])
    after 0 -> Acc
    end.

test_foreach() ->
    % maps:foreach/2 was introduced with OTP 24.
    HasForeach =
        case erlang:system_info(machine) of
            "BEAM" -> erlang:function_exported(maps, foreach, 2);
            "ATOM" -> true
        end,
    if
        HasForeach ->
            Self = self(),
            Fun = fun(Key, Value) -> Self ! {self(), Key, Value} end,
            ok = maps:foreach(Fun, maps:new()),
            ?ASSERT_EQUALS(collect_foreach([]), []),
            ok =
                receive
                    {Self, _, _} -> fail
                after 0 -> ok
                end,
            ok = maps:foreach(Fun, #{a => 1, b => 2, c => 3}),
            ?ASSERT_EQUALS(lists:sort(collect_foreach([])), [{a, 1}, {b, 2}, {c, 3}]),
            ok = check_bad_map(fun() -> maps:foreach(Fun, id(not_a_map)) end),
            ok = check_bad_map_or_badarg(fun() -> maps:foreach(not_a_function, id(not_a_map)) end),
            ?ASSERT_ERROR(maps:foreach(not_a_function, maps:new()), badarg),
            ok;
        true ->
            ok
    end.

test_map() ->
    Fun = fun(_Key, Value) -> 2 * Value end,
    ?ASSERT_EQUALS(maps:map(Fun, maps:new()), #{}),
    ?ASSERT_EQUALS(maps:map(Fun, #{a => 1, b => 2, c => 3}), #{a => 2, b => 4, c => 6}),
    ok = check_bad_map(fun() -> maps:map(Fun, id(not_a_map)) end),
    ok = check_bad_map_or_badarg(fun() -> maps:map(not_a_function, id(not_a_map)) end),
    ?ASSERT_ERROR(maps:map(not_a_function, maps:new()), badarg),
    ok.

%% `==' must treat values that are equal without being identical (1 and 1.0)
%% as equal inside maps, for tree-backed maps as well as flat ones. The
%% structural-equality fast path decides "differs" with `=:=' semantics, which
%% only settles an exact comparison; a regression there made `==' report two
%% equal tree maps as different.
test_loose_equality() ->
    ?ASSERT_EQUALS(true, #{a => 1} == #{a => 1.0}),
    ?ASSERT_EQUALS(false, #{a => 1} =:= #{a => 1.0}),
    %% Large enough to be tree-backed whatever the flat/tree threshold is, and
    %% built so the two trees have the same shape (which is what lets the
    %% structural fast path reach a verdict at all).
    Base = [{I, I} || I <- lists:seq(1, 300)],
    T1 = maps:from_list(Base),
    T2 = maps:from_list([{1, 1.0} | tl(Base)]),
    ?ASSERT_EQUALS(true, T1 == T2),
    ?ASSERT_EQUALS(false, T1 =:= T2),
    %% Same, for a tree produced by path-copying puts rather than from_list.
    P1 = lists:foldl(fun({K, V}, A) -> A#{K => V} end, #{}, Base),
    P2 = P1#{1 := 1.0},
    ?ASSERT_EQUALS(true, P1 == P2),
    ?ASSERT_EQUALS(false, P1 =:= P2),
    ok.

test_merge() ->
    ?ASSERT_EQUALS(maps:merge(maps:new(), maps:new()), #{}),
    ?ASSERT_EQUALS(maps:merge(#{a => 1, b => 2, c => 3}, maps:new()), #{a => 1, b => 2, c => 3}),
    ?ASSERT_EQUALS(maps:merge(maps:new(), #{a => 1, b => 2, c => 3}), #{a => 1, b => 2, c => 3}),
    ?ASSERT_EQUALS(maps:merge(#{a => 1, b => 2, c => 3}, #{b => z, d => 4}), #{
        a => 1,
        b => z,
        c => 3,
        d => 4
    }),
    ok = check_bad_map(fun() -> maps:merge(maps:new(), id(not_a_map)) end),
    ok = check_bad_map(fun() -> maps:merge(id(not_a_map), maps:new()) end),
    %% Empty operands.
    check_merge(#{}, #{}),
    check_merge(rmap(1, 10, fun(I) -> I end), #{}),
    check_merge(#{}, rmap(1, 10, fun(I) -> I end)),
    %% Small flat, disjoint and overlapping (right wins).
    check_merge(#{a => 1, b => 2}, #{c => 3, d => 4}),
    check_merge(#{a => 1, b => 2, c => 3}, #{b => z, c => y, e => 5}),
    %% Two small flat maps whose union crosses the flat->tree threshold (32).
    check_merge(rmap(1, 20, fun(I) -> I end), rmap(21, 50, fun(I) -> I * 10 end)),
    %% Flat + tree and tree + flat (mixed representations).
    check_merge(rmap(1, 5, fun(I) -> I end), rmap(1, 60, fun(I) -> I * 100 end)),
    check_merge(rmap(1, 60, fun(I) -> I end), rmap(50, 80, fun(I) -> -I end)),
    %% Tree + tree: disjoint, heavy overlap (right wins), and full overlap.
    check_merge(rmap(1, 60, fun(I) -> I end), rmap(100, 160, fun(I) -> I end)),
    check_merge(rmap(1, 80, fun(I) -> I end), rmap(40, 120, fun(I) -> I * 7 end)),
    LargeL = rmap(1, 80, fun(I) -> {left, I} end),
    LargeR = rmap(1, 80, fun(I) -> {right, I} end),
    check_merge(LargeL, LargeR),
    %% Self-merge is idempotent.
    ?ASSERT_EQUALS(maps:merge(LargeL, LargeL), LargeL),
    %% Tuple keys (the compiler's #b_var{}-style keys) and mixed key types.
    check_merge(
        maps:from_list([{{b_var, I}, I} || I <- lists:seq(1, 50)]),
        maps:from_list([{{b_var, I}, -I} || I <- lists:seq(25, 75)])
    ),
    check_merge(
        #{a => 1, 1 => x, {t, 1} => u, -3 => n},
        #{b => 2, 1 => y, {t, 2} => v, <<"k">> => w}
    ),
    ok.

%% maps:merge/2 must agree with folding the right map's entries into the left
%% (right values win on key collisions), regardless of internal representation.
check_merge(M1, M2) ->
    Merged = maps:merge(M1, M2),
    Expected = lists:foldl(fun({K, V}, A) -> A#{K => V} end, M1, maps:to_list(M2)),
    ?ASSERT_EQUALS(Merged, Expected),
    ?ASSERT_EQUALS(maps:size(Merged), maps:size(Expected)),
    lists:foreach(
        fun(K) ->
            Want =
                case maps:is_key(K, M2) of
                    true -> maps:get(K, M2);
                    false -> maps:get(K, M1)
                end,
            ?ASSERT_EQUALS(maps:get(K, Merged), Want)
        end,
        lists:usort(maps:keys(M1) ++ maps:keys(M2))
    ),
    assert_map_projections(Merged),
    Merged.

%% Build #{KeyFun(I) => I} for I in Lo..Hi.
rmap(Lo, Hi, KeyFun) ->
    lists:foldl(fun(I, A) -> A#{KeyFun(I) => I} end, #{}, lists:seq(Lo, Hi)).

%% Projection order is unspecified, but keys and values must remain paired
%% (maps:to_list/1 uses the two projections on AtomVM).
assert_map_projections(M) ->
    Ks = maps:keys(M),
    Vs = maps:values(M),
    ?ASSERT_EQUALS(length(Ks), map_size(M)),
    %% lists:usort/1 merges numerically equal keys such as 1 and 1.0.
    Unique = lists:foldl(fun(K, Acc) -> Acc#{K => true} end, #{}, Ks),
    ?ASSERT_EQUALS(map_size(Unique), map_size(M)),
    ?ASSERT_EQUALS(length(Vs), map_size(M)),
    ?ASSERT_EQUALS(lists:sort(Vs), lists:sort([maps:get(K, M) || K <- Ks])),
    ?ASSERT_EQUALS(maps:from_list(maps:to_list(M)), M).

test_merge_with() ->
    ?ASSERT_EQUALS(maps:merge_with(fun(_K, V1, V2) -> V1 + V2 end, maps:new(), maps:new()), #{}),
    ?ASSERT_EQUALS(
        maps:merge_with(fun(_K, V1, V2) -> V1 + V2 end, #{a => 1, b => 2, c => 3}, maps:new()), #{
            a => 1, b => 2, c => 3
        }
    ),
    ?ASSERT_EQUALS(
        maps:merge_with(fun(_K, V1, V2) -> V1 + V2 end, maps:new(), #{a => 1, b => 2, c => 3}), #{
            a => 1, b => 2, c => 3
        }
    ),
    ?ASSERT_EQUALS(
        maps:merge_with(fun(_K, V1, V2) -> V1 + V2 end, #{a => 1, b => 2, d => 4}, #{
            a => 1, b => 2, c => 3
        }),
        #{a => 2, b => 4, c => 3, d => 4}
    ),
    ?ASSERT_EQUALS(
        maps:merge_with(fun(_K, V1, V2) -> {V1, V2} end, #{a => 1, b => 2, c => 3}, #{
            b => z, d => 4
        }),
        #{
            a => 1,
            b => {2, z},
            c => 3,
            d => 4
        }
    ),
    ok = check_bad_map(fun() ->
        maps:merge_with(fun(_K, V1, V2) -> V1 + V2 end, maps:new(), id(not_a_map))
    end),
    ok = check_bad_map(fun() ->
        maps:merge_with(fun(_K, V1, V2) -> V1 + V2 end, id(not_a_map), maps:new())
    end),
    ok.

test_remove() ->
    ?ASSERT_EQUALS(maps:remove(foo, maps:new()), #{}),
    ?ASSERT_EQUALS(maps:remove(a, #{a => 1, b => 2, c => 3}), #{b => 2, c => 3}),
    ?ASSERT_EQUALS(maps:remove(b, #{a => 1, b => 2, c => 3}), #{a => 1, c => 3}),
    ?ASSERT_EQUALS(maps:remove(c, #{a => 1, b => 2, c => 3}), #{a => 1, b => 2}),
    ?ASSERT_EQUALS(maps:remove(d, #{a => 1, b => 2, c => 3}), #{a => 1, b => 2, c => 3}),
    ok = check_bad_map(fun() -> maps:remove(foo, id(not_a_map)) end),
    %% Removing an absent key returns the map unchanged.
    check_remove(missing, #{a => 1, b => 2}),
    check_remove(99, rmap(1, 20, fun(I) -> I end)),
    %% Remove from a large tree-backed map (>32): first/last/middle/absent keys.
    Big = rmap(1, 80, fun(I) -> I * 3 end),
    check_remove(1, Big),
    check_remove(80, Big),
    check_remove(40, Big),
    check_remove(1000, Big),
    %% Remove that brings a tree back below the flat threshold.
    Edge = rmap(1, 33, fun(I) -> I end),
    check_remove(17, Edge),
    %% Tuple keys (compiler #b_var{}-style) and mixed key types.
    check_remove({b_var, 25}, maps:from_list([{{b_var, I}, I} || I <- lists:seq(1, 60)])),
    Mixed = #{a => 1, 1 => x, {t, 2} => u, -5 => n, <<"k">> => e},
    check_remove(1, Mixed),
    check_remove({t, 2}, Mixed),
    check_remove(<<"k">>, Mixed),
    %% Remove every key, in order and in reverse, down to the empty map.
    Ten = rmap(1, 10, fun(I) -> I end),
    ?ASSERT_EQUALS(lists:foldl(fun maps:remove/2, Ten, lists:seq(1, 10)), #{}),
    ?ASSERT_EQUALS(lists:foldl(fun maps:remove/2, Ten, lists:seq(10, 1, -1)), #{}),
    %% Removing the sole key yields the empty map.
    check_remove(only, #{only => 1}),
    ok.

%% maps:remove/2 must equal the map with that one key filtered out.
check_remove(Key, Map) ->
    Got = maps:remove(Key, Map),
    Expected = maps:filter(fun(K, _V) -> K =/= Key end, Map),
    ?ASSERT_EQUALS(Got, Expected),
    ?ASSERT_EQUALS(maps:is_key(Key, Got), false),
    ?ASSERT_EQUALS(
        maps:size(Got),
        maps:size(Map) -
            (case maps:is_key(Key, Map) of
                true -> 1;
                false -> 0
            end)
    ),
    assert_map_projections(Got),
    Got.

test_update() ->
    ?ASSERT_ERROR(maps:update(foo, bar, maps:new()), {badkey, foo}),
    ?ASSERT_EQUALS(maps:update(a, 10, #{a => 1, b => 2, c => 3}), #{a => 10, b => 2, c => 3}),
    ?ASSERT_EQUALS(maps:update(b, 20, #{a => 1, b => 2, c => 3}), #{a => 1, b => 20, c => 3}),
    ?ASSERT_EQUALS(maps:update(c, 30, #{a => 1, b => 2, c => 3}), #{a => 1, b => 2, c => 30}),
    ?ASSERT_ERROR(maps:update(d, 40, #{a => 1, b => 2, c => 3}), {badkey, d}),
    ?ASSERT_ERROR(maps:update({hello}, 40, #{a => 1, b => 2, c => 3}), {badkey, {hello}}),
    ?ASSERT_ERROR(maps:update(a, 40, {hello}), {badmap, {hello}}),
    ok = check_bad_map(fun() -> maps:update(foo, bar, id(not_a_map)) end),
    ok.

-ifdef(HAS_MAP_COMPREHENSION).
%% Map comprehensions rely on the compiler-generated calls to
%% erts_internal:mc_iterator/1 and erts_internal:mc_refill/1.
test_comprehension() ->
    %% Empty map yields an empty map.
    EmptyResult = #{K => V * 10 || K := V <- id(#{})},
    ?ASSERT_MATCH(map_size(EmptyResult), 0),

    %% Single and multiple associations, with a value transform.
    ?ASSERT_MATCH(#{K => V * 10 || K := V <- id(#{a => 1})}, #{a => 10}),
    ?ASSERT_MATCH(
        #{K => V * 10 || K := V <- id(#{a => 1, b => 2, c => 3})},
        #{a => 10, b => 20, c => 30}
    ),

    %% A filter drops associations.
    ?ASSERT_MATCH(
        #{K => V || K := V <- id(#{a => 1, b => 2, c => 3, d => 4}), V rem 2 =:= 0},
        #{b => 2, d => 4}
    ),

    %% Both key and value can be transformed.
    ?ASSERT_MATCH(
        #{{key, K} => V + 1 || K := V <- id(#{1 => 10, 2 => 20})},
        #{{key, 1} => 11, {key, 2} => 21}
    ),

    %% A map comprehension may iterate over a map iterator, not only a map.
    Iter = maps:iterator(id(#{x => 1, y => 2})),
    ?ASSERT_MATCH(#{K => V * 2 || K := V <- Iter}, #{x => 2, y => 4}),

    %% A map generator may also feed a list comprehension.
    ?ASSERT_MATCH(
        lists:sort([{K, V} || K := V <- id(#{a => 1, b => 2})]),
        [{a, 1}, {b, 2}]
    ),

    lists:foreach(
        fun(N) ->
            Map = iteration_map(N),
            check_comprehension(Map, maps:to_list(maps:iterator(Map))),
            check_comprehension(maps:iterator(Map, ordered), lists:sort(maps:to_list(Map))),
            %% Iterators that were already used, whatever is left
            lists:foreach(
                fun(Step) ->
                    Iterator = skip(Step, maps:iterator(Map)),
                    check_comprehension(Iterator, maps:to_list(Iterator)),
                    check_comprehension(maps:next(Iterator), maps:to_list(Iterator))
                end,
                [Step || Step <- [0, 1, 7, 8, 9, 40, 41, 100, N], Step =< N]
            )
        end,
        iteration_sizes()
    ),

    %% Nested generators, the inner one being started again each time
    ?ASSERT_EQUALS(
        lists:sort([{A, B} || A := _ <- iteration_map(10), B := _ <- iteration_map(10)]),
        [{A, B} || A <- lists:seq(1, 10), B <- lists:seq(1, 10)]
    ),

    %% These are not generators
    lists:foreach(
        fun(Garbage) ->
            ?ASSERT_ERROR([K || K := _ <- Garbage], {bad_generator, Garbage})
        end,
        [
            id(foo),
            id([]),
            id([0 | foo]),
            id([foo | #{a => 1}]),
            id([2 | #{a => 1}]),
            id({a, b}),
            id({a, b, foo}),
            id({a, b, {c, d, [foo | #{a => 1}]}})
        ]
    ),
    ok.

check_comprehension(Generator, Entries) ->
    ?ASSERT_EQUALS([{K, V} || K := V <- Generator], Entries),
    ?ASSERT_EQUALS([K || K := _ <- Generator, K rem 2 =:= 0], [
        K
     || {K, _} <- Entries, K rem 2 =:= 0
    ]),
    ?ASSERT_EQUALS(#{K => V || K := V <- Generator}, maps:from_list(Entries)).
-else.
test_comprehension() ->
    ok.
-endif.

id(X) -> X.

check_bad_map(F) ->
    try
        F(),
        fail
    catch
        error:{badmap, _} -> ok
    end.

check_bad_map_or_badarg(F) ->
    BadargFirst =
        case erlang:system_info(machine) of
            "BEAM" -> erlang:system_info(version) >= "12.";
            "ATOM" -> false
        end,
    try
        F(),
        fail
    catch
        error:{badmap, _} when not BadargFirst -> ok;
        error:badarg when BadargFirst -> ok
    end.

check_bad_key(F, _Key) ->
    try
        F(),
        fail
    catch
        error:{badkey, _} ->
            ok
    end.

test_without_take_update_groups() ->
    #{b := 2} = M1 = maps:without([a, c], #{a => 1, b => 2, c => 3}),
    1 = maps:size(M1),
    {2, #{a := 1}} = maps:take(b, #{a => 1, b => 2}),
    error = maps:take(z, #{a => 1}),
    #{a := 2} = maps:update_with(a, fun(V) -> V + 1 end, #{a => 1}),
    #{a := 99} = maps:update_with(a, fun(V) -> V + 1 end, 99, #{}),
    #{a := 2} = maps:update_with(a, fun(V) -> V + 1 end, 99, #{a => 1}),
    #{0 := [2, 4], 1 := [1, 3]} = maps:groups_from_list(fun(X) -> X rem 2 end, [1, 2, 3, 4]),
    ok.

test_intersect_with() ->
    #{b := 20} = M1 = maps:intersect(#{a => 1, b => 2}, #{b => 20, c => 30}),
    1 = maps:size(M1),
    M2 = maps:with([a, c, x], #{a => 1, b => 2, c => 3}),
    #{a := 1, c := 3} = M2,
    2 = maps:size(M2),
    #{} = maps:intersect(#{a => 1}, #{b => 2}),
    #{} = maps:with([], #{a => 1}),
    ok.

test_ordered_iterator_fold() ->
    M = #{b => 2, a => 1, c => 3},
    I = maps:iterator(M, ordered),
    % fold/map/filter/foreach accept iterators, including ordered ones
    % (beam_ssa_recv folds over an ordered iterator)
    [{c, 3}, {b, 2}, {a, 1}] = maps:fold(fun(K, V, A) -> [{K, V} | A] end, [], I),
    #{a := 2, b := 4, c := 6} = maps:map(fun(_K, V) -> V * 2 end, maps:iterator(M, ordered)),
    #{b := 2, c := 3} = maps:filter(fun(_K, V) -> V > 1 end, maps:iterator(M, ordered)),
    ok = maps:foreach(fun(_K, _V) -> ok end, maps:iterator(M, ordered)),
    ok.
