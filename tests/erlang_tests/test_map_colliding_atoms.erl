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

% On 64-bit systems, AtomVM hashes the text of atoms, and different atoms can
% have the same hash. These have, and they are the keys of maps that are backed
% by a trie, of ETS tables and of persistent terms.
-module(test_map_colliding_atoms).

-export([start/0, id/1, run/1]).

start() ->
    % Two atoms of OTP
    Pair = [ktree_get, activate_connection],
    % The hash is linear: any sequence of these two words has the same hash as
    % the other sequences of the same length.
    Atoms = [list_to_atom(L) || L <- sequences(5, [""])],
    32 = length(Atoms),
    Tuples = [{A, 1} || A <- Atoms],
    Minimum =
        case erlang:system_info(machine) of
            "ATOM" -> [{atomvm_heap_growth, minimum}];
            "BEAM" -> []
        end,
    foreach(
        fun({Keys, Options}) ->
            {Pid, Ref} = spawn_opt(?MODULE, run, [Keys], [monitor | Options]),
            receive
                {'DOWN', Ref, process, Pid, Reason} -> normal = Reason
            end
        end,
        [{Pair, []}, {Atoms, Minimum}, {Tuples, [{fullsweep_after, 0}]}]
    ),
    ok = test_several_at_once(),
    0.

id(X) -> X.

sequences(0, Acc) ->
    Acc;
sequences(N, Acc) ->
    sequences(N - 1, ["axjgjz" ++ L || L <- Acc] ++ ["ziieqj" ++ L || L <- Acc]).

run(Keys) ->
    Length = length(Keys),
    foreach(
        fun(N) ->
            ok = test_build(Keys, N),
            ok = test_update(Keys, N),
            ok = test_not_equal(Keys, N)
        end,
        % With the keys, a map that grows is backed by a trie from 49 associations,
        % and one that is made from a list from 129.
        [0, 49 - Length, 129 - Length]
    ),
    % The time is quadratic: 8 of the keys are enough to remove the first ones and
    % the last ones of those that have the same hash.
    Some = first(8, Keys),
    ok = test_remove(Some, 49),
    ok = test_remove(lists:reverse(Some), 49),
    ok = test_ets(Keys),
    ok = test_persistent_term(Keys).

% All the ways to build a map give the same one.
test_build(Keys, N) ->
    KVs = [{K, {value, K}} || K <- Keys],
    Others = others(N),
    Colliding = put_all(KVs, #{}),
    Base = put_all(Others, #{}),
    {KVs1, KVs2} = split(KVs, [], []),
    Map = put_all(KVs, Base),
    foreach(
        fun(Other) ->
            ok = check_equal(Map, Other),
            ok = check_entries(KVs ++ Others, Other)
        end,
        [
            Map,
            put_all(lists:reverse(KVs), Base),
            put_all(Others, Colliding),
            put_all(KVs2, put_all(Others, put_all(KVs1, #{}))),
            maps:from_list(KVs ++ Others),
            maps:from_list(lists:reverse(KVs) ++ Others),
            maps:from_list(KVs1 ++ Others ++ KVs2),
            % The last one of the entries with the same key is kept
            maps:from_list([{K, old} || K <- Keys] ++ KVs ++ Others),
            maps:merge(Base, Colliding),
            maps:merge(Colliding, Base),
            maps:merge(put_all(KVs1, Base), put_all(KVs2, #{})),
            maps:merge(put_all(KVs2, #{}), put_all(KVs1, Base)),
            maps:merge(put_all([{K, old} || K <- Keys], Base), Map),
            binary_to_term(term_to_binary(Map))
        ]
    ),
    Keys1 = Keys ++ seq(1, N),
    ok = check_equal(maps:from_keys(Keys1, v), maps:from_keys(lists:reverse(Keys1), v)),
    ok = check_equal(maps:from_keys(Keys1, v), put_all([{K, v} || K <- Keys1], #{})),
    ok.

test_update(Keys, N) ->
    Map = put_all([{K, {value, K}} || K <- Keys], put_all(others(N), #{})),
    New = [{K, {new, K}} || K <- Keys],
    Updated = update_all(New, Map),
    ok = check_entries(New ++ others(N), Updated),
    ok = check_equal(Updated, put_all(lists:reverse(New), Map)),
    % The first map is unchanged
    ok = check_entries([{K, {value, K}} || K <- Keys] ++ others(N), Map),
    % A key that is not in the map, with the hash of others that are
    [Key | Tail] = Keys,
    Without = maps:remove(Key, Map),
    raised =
        try
            update_all([{Key, new}], Without)
        catch
            % The reason isn't the same on AtomVM and on BEAM
            error:_ -> raised
        end,
    ok = check_missing(Key, Without),
    [Key2 | _] = Tail,
    {value, Key2} = map_get(Key2, Without),
    ok.

test_remove(Keys, N) ->
    Base = put_all(others(N), #{}),
    Map = put_all([{K, {value, K}} || K <- Keys], Base),
    ok = check_equal(Base, remove_all(Keys, Map, others(N))),
    % Remove the other entries first
    Colliding = put_all([{K, {value, K}} || K <- Keys], #{}),
    ok = check_equal(Colliding, remove_all(seq(1, N), Map)),
    ok.

% Check the map after each removal
remove_all([], Map, _Others) ->
    Map;
remove_all([Key | Tail], Map, Others) ->
    Without = maps:remove(Key, Map),
    ok = check_missing(Key, Without),
    KVs = [{K, {value, K}} || K <- Tail],
    ok = check_entries(KVs ++ Others, Without),
    ok = check_equal(Without, put_all(Others, put_all(KVs, #{}))),
    % Removing it again does nothing
    ok = check_equal(Without, maps:remove(Key, Without)),
    % It can be added back
    ok = check_equal(Map, Without#{Key => {value, Key}}),
    remove_all(Tail, Without, Others).

test_not_equal([Key | Tail] = Keys, N) ->
    Map = put_all([{K, {value, K}} || K <- Keys], put_all(others(N), #{})),
    [Key2 | _] = lists:reverse(Tail),
    foreach(
        fun(Other) ->
            false = ?MODULE:id(Map) =:= ?MODULE:id(Other),
            false = ?MODULE:id(Map) == ?MODULE:id(Other),
            true = ?MODULE:id(Map) =/= ?MODULE:id(Other),
            true = (Map < Other) xor (Map > Other),
            true = (Map < Other) =:= (Other > Map)
        end,
        [
            Map#{Key => other},
            Map#{Key2 => other},
            Map#{Key => {value, Key2}, Key2 => {value, Key}},
            maps:remove(Key, Map),
            (maps:remove(Key, Map))#{another_key => {value, Key}},
            (maps:remove(Key2, Map))#{another_key => {value, Key2}}
        ]
    ),
    ok.

% A single instruction adds or updates several of them.
test_several_at_once() ->
    foreach(
        fun(N) ->
            Base = put_all(others(N), #{}),
            Map = add_several(Base, a),
            ok = check_entries([{K, a} || K <- several()] ++ others(N), Map),
            ok = check_equal(Map, put_all([{K, a} || K <- several()], Base)),
            Updated = update_several(Map, b),
            ok = check_entries([{K, b} || K <- several()] ++ others(N), Updated),
            ok = check_equal(Updated, add_several(Map, b)),
            ok = get_several(Updated, b)
        end,
        % 40 + 8 associations is the largest flat map
        [0, 40, 41, 49]
    ).

several() ->
    [list_to_atom(L) || L <- sequences(3, [""])].

add_several(Map, V) ->
    Map#{
        axjgjzaxjgjzaxjgjz => V,
        axjgjzaxjgjzziieqj => V,
        axjgjzziieqjaxjgjz => V,
        axjgjzziieqjziieqj => V,
        ziieqjaxjgjzaxjgjz => V,
        ziieqjaxjgjzziieqj => V,
        ziieqjziieqjaxjgjz => V,
        ziieqjziieqjziieqj => V
    }.

update_several(Map, V) ->
    Map#{
        axjgjzaxjgjzaxjgjz := V,
        axjgjzaxjgjzziieqj := V,
        axjgjzziieqjaxjgjz := V,
        axjgjzziieqjziieqj := V,
        ziieqjaxjgjzaxjgjz := V,
        ziieqjaxjgjzziieqj := V,
        ziieqjziieqjaxjgjz := V,
        ziieqjziieqjziieqj := V
    }.

get_several(
    #{
        axjgjzaxjgjzaxjgjz := V,
        axjgjzaxjgjzziieqj := V,
        axjgjzziieqjaxjgjz := V,
        axjgjzziieqjziieqj := V,
        ziieqjaxjgjzaxjgjz := V,
        ziieqjaxjgjzziieqj := V,
        ziieqjziieqjaxjgjz := V,
        ziieqjziieqjziieqj := V
    },
    V
) ->
    ok.

test_ets(Keys) ->
    foreach(
        fun(Type) ->
            Table = ets:new(test_map_colliding_atoms, [Type]),
            foreach(fun(K) -> true = ets:insert(Table, {K, {value, K}}) end, Keys),
            Objects = ets:tab2list(Table),
            true = length(Objects) =:= length(Keys),
            true = maps:from_list(Objects) =:= maps:from_list([{K, {value, K}} || K <- Keys]),
            foreach(fun(K) -> [{K, {value, K}}] = ets:lookup(Table, K) end, Keys),
            foreach(
                fun(K) ->
                    true = ets:delete(Table, K),
                    [] = ets:lookup(Table, K),
                    true = ets:insert(Table, {K, {new, K}})
                end,
                Keys
            ),
            foreach(fun(K) -> [{K, {new, K}}] = ets:lookup(Table, K) end, Keys),
            % A key that isn't there, with the hash of the others
            [Key | Tail] = Keys,
            true = ets:delete(Table, Key),
            [] = ets:lookup(Table, Key),
            false = ets:member(Table, Key),
            foreach(fun(K) -> true = ets:member(Table, K) end, Tail),
            true = ets:delete(Table)
        end,
        [set, bag, duplicate_bag]
    ).

test_persistent_term(Keys) ->
    foreach(fun(K) -> ok = persistent_term:put(K, {value, K}) end, Keys),
    foreach(fun(K) -> {value, K} = persistent_term:get(K) end, Keys),
    [Key | Tail] = Keys,
    true = persistent_term:erase(Key),
    false = persistent_term:erase(Key),
    missing = persistent_term:get(Key, missing),
    foreach(fun(K) -> {value, K} = persistent_term:get(K) end, Tail),
    foreach(fun(K) -> true = persistent_term:erase(K) end, lists:reverse(Tail)),
    foreach(fun(K) -> missing = persistent_term:get(K, missing) end, Keys),
    ok.

check_equal(A, B) ->
    true = ?MODULE:id(A) =:= ?MODULE:id(B),
    true = ?MODULE:id(B) =:= ?MODULE:id(A),
    true = ?MODULE:id(A) == ?MODULE:id(B),
    false = ?MODULE:id(A) =/= ?MODULE:id(B),
    false = ?MODULE:id(A) < ?MODULE:id(B),
    false = ?MODULE:id(A) > ?MODULE:id(B),
    % Equal maps have the same hash
    #{B := found} = ?MODULE:id(#{A => found}),
    Large = put_all(others(60), #{A => found}),
    #{B := found} = Large,
    ok.

check_entries(KVs, Map) ->
    Size = length(KVs),
    Size = map_size(Map),
    foreach(
        fun({K, V}) ->
            #{K := V} = Map,
            V = map_get(K, Map),
            true = is_map_key(K, Map)
        end,
        KVs
    ),
    ok = check_missing(not_there, Map),
    % Iterate
    Walked = walk([0 | Map]),
    Size = length(Walked),
    true = maps:from_list(Walked) =:= Map,
    foreach(fun({K, V}) -> V = map_get(K, Map) end, Walked),
    Size = length(maps:keys(Map)),
    true = maps:from_keys(maps:keys(Map), []) =:= maps:from_keys([K || {K, _} <- KVs], []),
    Size = length(maps:values(Map)),
    ok.

% See test_map_next
walk([Path | Map]) ->
    walk(erts_internal:map_next(Path, Map, iterator));
walk({K, V, Next}) ->
    [{K, V} | walk(Next)];
walk(none) ->
    [].

check_missing(Key, Map) ->
    false = is_map_key(Key, Map),
    case Map of
        #{Key := _} -> found;
        #{} -> ok
    end.

others(N) ->
    [{I, {other, I}} || I <- seq(1, N)].

seq(From, To) when From > To ->
    [];
seq(From, To) ->
    [From | seq(From + 1, To)].

put_all([], Map) ->
    Map;
put_all([{K, V} | Tail], Map) ->
    put_all(Tail, Map#{K => V}).

update_all([], Map) ->
    Map;
update_all([{K, V} | Tail], Map) ->
    update_all(Tail, Map#{K := V}).

remove_all([], Map) ->
    Map;
remove_all([Key | Tail], Map) ->
    remove_all(Tail, maps:remove(Key, Map)).

first(N, [H | T]) when N > 0 ->
    [H | first(N - 1, T)];
first(_N, _) ->
    [].

split([], A, B) ->
    {A, B};
split([X], A, B) ->
    {[X | A], B};
split([X, Y | Tail], A, B) ->
    split(Tail, [X | A], [Y | B]).

foreach(_Fun, []) ->
    ok;
foreach(Fun, [H | T]) ->
    Fun(H),
    foreach(Fun, T).
