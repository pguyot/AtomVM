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

% Compares lookups, updates and removals with a list of associations that is
% searched with =:=, for pseudo-random maps of every type of key.
-module(test_map_match_values).

%% Match maps whose values are at the limits of what a word can hold.
%%
%% Native code gets from a single function the value of a key, or one of two words
%% that are not terms if the key is missing or if memory is. These words are 0 and
%% 1: the values below include the terms with the smallest and the largest words,
%% and those with small numbers in them.

-export([
    start/0,
    id/1,
    atom_key/1,
    integer_key/1,
    tuple_key/1,
    binary_key/1,
    value_only/1,
    two_keys/1,
    three_keys/1,
    any_key/2,
    among_live_values/4
]).

start() ->
    Values = values(),
    %% Flat maps, the empty ones included, and maps backed by a trie
    [
        ok = check(Value, Others)
     || Value <- Values, Others <- [others(N) || N <- [0, 1, 5, 29, 40, 200]]
    ],
    ok = check_together(Values),
    0.

id(X) -> X.

values() ->
    [
        %% The atom of index 0 on AtomVM, and the next one
        false,
        true,
        [],
        0,
        1,
        -1,
        2,
        -2,
        %% The limits of small integers: 28 bits in a word of 32, 60 in one of 64
        (1 bsl 27) - 1,
        -(1 bsl 27),
        1 bsl 27,
        -(1 bsl 27) - 1,
        (1 bsl 59) - 1,
        -(1 bsl 59),
        1 bsl 59,
        -(1 bsl 59) - 1,
        %% The smallest word of an immediate, on AtomVM
        local_pid(0),
        self(),
        {},
        <<>>,
        #{},
        [[]],
        [0],
        {0},
        {1},
        0.0,
        make_ref()
    ].

local_pid(Id) ->
    Pid = binary_to_term(<<131, 88, 119, 13, "nonode@nohost", Id:32, 0:32, 0:32>>),
    true = is_pid(Pid),
    Pid.

others(N) ->
    maps:from_list([{{other, I}, I} || I <- seq(1, N)]).

check(Value, Others) ->
    missing = ?MODULE:atom_key(Others),
    missing = ?MODULE:integer_key(Others),
    missing = ?MODULE:tuple_key(Others),
    missing = ?MODULE:binary_key(Others),
    missing = ?MODULE:value_only(Others),
    missing = ?MODULE:two_keys(Others),
    missing = ?MODULE:three_keys(Others),

    WithAtom = Others#{key => Value},
    {found, Value} = ?MODULE:atom_key(WithAtom),
    missing = ?MODULE:integer_key(WithAtom),
    missing = ?MODULE:tuple_key(WithAtom),
    missing = ?MODULE:binary_key(WithAtom),
    Value = ?MODULE:value_only(WithAtom),
    %% The first key is there, and not the second one
    missing = ?MODULE:two_keys(WithAtom),

    {found, Value} = ?MODULE:integer_key(Others#{7 => Value}),
    {found, Value} = ?MODULE:tuple_key(Others#{{key, 7} => Value}),
    {found, Value} = ?MODULE:binary_key(Others#{<<"key">> => Value}),

    {Value, other} = ?MODULE:two_keys(WithAtom#{7 => other}),
    {other, Value} = ?MODULE:two_keys(Others#{key => other, 7 => Value}),
    {Value, Value} = ?MODULE:two_keys(WithAtom#{7 => Value}),
    missing = ?MODULE:three_keys(WithAtom#{7 => Value}),
    {Value, Value, Value} = ?MODULE:three_keys(WithAtom#{7 => Value, {key, 7} => Value}),

    {a, Value, WithAtom, "b", 3} = ?MODULE:among_live_values(a, WithAtom, "b", 3),
    {a, missing, Others, "b", 3} = ?MODULE:among_live_values(a, Others, "b", 3),
    ok.

%% Every value is also a key of the same map, but 0.0 which is not a good key.
check_together(Values0) ->
    Values = [V || V <- Values0, not is_float(V)],
    Map = maps:from_list([{V, V} || V <- Values]),
    [{found, V} = ?MODULE:any_key(id(V), Map) || V <- Values],
    [missing = ?MODULE:any_key({V, V}, Map) || V <- Values],
    {First, Rest} = split(8, Values, []),
    Small = maps:from_list([{V, V} || V <- First]),
    [{found, V} = ?MODULE:any_key(id(V), Small) || V <- First],
    [missing = ?MODULE:any_key(id(V), Small) || V <- Rest],
    ok.

%% This test runs without the lists module.
seq(From, To) when From > To -> [];
seq(From, To) -> [From | seq(From + 1, To)].

split(0, Rest, Acc) -> {Acc, Rest};
split(N, [H | T], Acc) -> split(N - 1, T, [H | Acc]).

atom_key(#{key := V}) -> {found, V};
atom_key(#{}) -> missing.

integer_key(#{7 := V}) -> {found, V};
integer_key(#{}) -> missing.

tuple_key(#{{key, 7} := V}) -> {found, V};
tuple_key(#{}) -> missing.

binary_key(#{<<"key">> := V}) -> {found, V};
binary_key(#{}) -> missing.

%% The value goes to the register where the map was.
value_only(#{key := V}) -> V;
value_only(#{}) -> missing.

two_keys(#{key := V1, 7 := V2}) -> {V1, V2};
two_keys(#{}) -> missing.

three_keys(#{key := V1, 7 := V2, {key, 7} := V3}) -> {V1, V2, V3};
three_keys(#{}) -> missing.

any_key(Key, Map) ->
    case Map of
        #{Key := V} -> {found, V};
        #{} -> missing
    end.

among_live_values(A, Map, B, C) ->
    case Map of
        #{key := V} -> {A, V, Map, B, C};
        #{} -> {A, missing, Map, B, C}
    end.
