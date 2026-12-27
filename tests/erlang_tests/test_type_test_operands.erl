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

%% Type tests and the reads that follow them, of a value that is in an x register, in
%% one that was just written, in a y register or in an extended register, one from x16
%% on: a JIT compiler can do them in memory, or in a native register that it knows to
%% have the value.
-module(test_type_test_operands).

-export([start/0, id/1]).

%% Match the value that is in this place with Pattern when Guard, and return Result, or
%% no. The function has 18 arguments: X1 is the second one, and X17 the last one.
-define(MATCH(Place, X1, X17, Pattern, Guard, Result),
    case Place of
        x ->
            case X1 of
                Pattern when Guard -> Result;
                _ -> no
            end;
        written ->
            {Written} = X1,
            case Written of
                Pattern when Guard -> Result;
                _ -> no
            end;
        y ->
            ok = ?MODULE:id(ok),
            Matched =
                case X1 of
                    Pattern when Guard -> Result;
                    _ -> no
                end,
            {Matched, X1} = ?MODULE:id({Matched, X1}),
            Matched;
        extended ->
            case X17 of
                Pattern when Guard -> Result;
                _ -> no
            end
    end
).

%% A small integer that does not fit in 32 bits, on a 64-bit system
-define(LARGE, 16#123456789AB).

start() ->
    Values = values(),
    ok = check(tests(), Values),
    0.

values() ->
    Binary = id(list_to_binary([id(<<"0123456789012345678901234567890123456789">>), <<"abcdef">>])),
    <<_:2/binary, SubBinary/binary>> = Binary,
    [
        {nil, id([])},
        {list, id([h | [t]])},
        {improper, id([h | t])},
        {tuple0, id({})},
        {tuple1, id({a})},
        {tuple2, id({a, 2})},
        {other_tuple2, id({b, 2})},
        {tuple3, id({1, 2, 3})},
        {tuple20,
            id(
                list_to_tuple(
                    id([a, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, 17, 18, 19, 20])
                )
            )},
        {map0, id(#{})},
        {map1, id(#{a => 1})},
        {a, id(a)},
        {b, id(b)},
        {zero, id(0)},
        {seven, id(7)},
        {minus, id(-1)},
        {large, id(?LARGE)},
        {boxed, id(1 bsl 62)},
        {minus_boxed, id(-(1 bsl 62) - 1)},
        {float, id(1.5)},
        {binary, id(<<"b">>)},
        {refc_binary, Binary},
        {sub_binary, SubBinary},
        {pid, self()},
        {ref, make_ref()},
        {function, fun ?MODULE:id/1}
    ].

%% The values that each test matches, and what it returns for them.
tests() ->
    Tuples = [tuple0, tuple1, tuple2, other_tuple2, tuple3, tuple20],
    Integers = [zero, seven, minus, large, boxed, minus_boxed],
    [
        {fun nil/18, all([nil], yes)},
        {fun nonempty_list/18, [{list, {h, [t]}}, {improper, {h, t}}]},
        {fun list/18, all([nil, list, improper], yes)},
        {fun atom_a/18, all([a], yes)},
        {fun not_atom_a/18, all(all_but([a]), yes)},
        {fun seven/18, all([seven], yes)},
        {fun large/18, all([large], yes)},
        {fun not_large/18, all(all_but([large]), yes)},
        {fun atom/18, all([a, b], yes)},
        {fun integer/18, all(Integers, yes)},
        {fun number/18, all([float | Integers], yes)},
        {fun float/18, all([float], yes)},
        {fun tuple/18, all(Tuples, yes)},
        {fun tuple2/18, [{tuple2, {a, 2}}, {other_tuple2, {b, 2}}]},
        {fun tagged_tuple2/18, [{tuple2, 2}]},
        {fun tagged_tuple20/18, [{tuple20, {2, 15, 16, 17, 20}}]},
        {fun arity/18, [
            {tuple1, {1, a}}, {tuple2, {2, 2}}, {other_tuple2, {2, 2}}, {tuple3, {3, 3}}
        ]},
        {fun map/18, all([map0, map1], yes)},
        {fun map_value/18, [{map1, 1}]},
        {fun binary/18, all([binary, refc_binary, sub_binary], yes)},
        {fun bitstring/18, all([binary, refc_binary, sub_binary], yes)},
        {fun pid/18, all([pid], yes)},
        {fun reference/18, all([ref], yes)},
        {fun function/18, all([function], yes)},
        {fun several/18, [
            {tuple2, tuple}, {other_tuple2, tuple}, {map1, 1}, {list, h}, {improper, h}
        ]}
    ].

nil(P, X1, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, X17) ->
    ?MATCH(P, X1, X17, [], true, yes).

nonempty_list(P, X1, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, X17) ->
    ?MATCH(P, X1, X17, [H | T], true, {H, T}).

list(P, X1, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, X17) ->
    ?MATCH(P, X1, X17, L, is_list(L), yes).

atom_a(P, X1, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, X17) ->
    ?MATCH(P, X1, X17, A, A =:= a, yes).

not_atom_a(P, X1, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, X17) ->
    ?MATCH(P, X1, X17, A, A =/= a, yes).

seven(P, X1, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, X17) ->
    ?MATCH(P, X1, X17, 7, true, yes).

large(P, X1, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, X17) ->
    ?MATCH(P, X1, X17, I, I =:= ?LARGE, yes).

not_large(P, X1, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, X17) ->
    ?MATCH(P, X1, X17, I, I =/= ?LARGE, yes).

atom(P, X1, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, X17) ->
    ?MATCH(P, X1, X17, A, is_atom(A), yes).

integer(P, X1, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, X17) ->
    ?MATCH(P, X1, X17, I, is_integer(I), yes).

number(P, X1, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, X17) ->
    ?MATCH(P, X1, X17, N, is_number(N), yes).

float(P, X1, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, X17) ->
    ?MATCH(P, X1, X17, F, is_float(F), yes).

tuple(P, X1, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, X17) ->
    ?MATCH(P, X1, X17, T, is_tuple(T), yes).

tuple2(P, X1, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, X17) ->
    ?MATCH(P, X1, X17, {E1, E2}, true, {E1, E2}).

tagged_tuple2(P, X1, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, X17) ->
    ?MATCH(P, X1, X17, {a, E}, true, E).

tagged_tuple20(P, X1, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, X17) ->
    ?MATCH(
        P,
        X1,
        X17,
        {a, E2, _, _, _, _, _, _, _, _, _, _, _, _, E15, E16, E17, _, _, E20},
        true,
        {E2, E15, E16, E17, E20}
    ).

map(P, X1, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, X17) ->
    ?MATCH(P, X1, X17, M, is_map(M), yes).

map_value(P, X1, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, X17) ->
    ?MATCH(P, X1, X17, #{a := E}, true, E).

binary(P, X1, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, X17) ->
    ?MATCH(P, X1, X17, B, is_binary(B), yes).

bitstring(P, X1, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, X17) ->
    ?MATCH(P, X1, X17, B, is_bitstring(B), yes).

pid(P, X1, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, X17) ->
    ?MATCH(P, X1, X17, Pid, is_pid(Pid), yes).

reference(P, X1, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, X17) ->
    ?MATCH(P, X1, X17, R, is_reference(R), yes).

function(P, X1, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, X17) ->
    ?MATCH(P, X1, X17, F, is_function(F), yes).

%% The arity is selected
arity(P, X1, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, X17) ->
    case P of
        x ->
            element_of(X1);
        written ->
            {V} = X1,
            element_of(V);
        y ->
            ok = ?MODULE:id(ok),
            {Element, X1} = ?MODULE:id({element_of(X1), X1}),
            Element;
        extended ->
            case X17 of
                {E} -> {1, E};
                {_, E} -> {2, E};
                {_, _, E} -> {3, E};
                _ -> no
            end
    end.

element_of({E}) -> {1, E};
element_of({_, E}) -> {2, E};
element_of({_, _, E}) -> {3, E};
element_of(_) -> no.

%% Tests of the same value that follow each other
several(P, X1, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, X17) ->
    case P of
        x ->
            several(X1);
        written ->
            {V} = X1,
            several(V);
        y ->
            ok = ?MODULE:id(ok),
            R =
                if
                    is_map(X1), is_map_key(a, X1) -> map_get(a, X1);
                    is_tuple(X1), tuple_size(X1) =:= 2 -> tuple;
                    X1 =:= [] -> no;
                    X1 =/= a, is_list(X1) -> hd(X1);
                    true -> no
                end,
            {R, X1} = ?MODULE:id({R, X1}),
            R;
        extended ->
            if
                is_map(X17), is_map_key(a, X17) -> map_get(a, X17);
                is_tuple(X17), tuple_size(X17) =:= 2 -> tuple;
                X17 =:= [] -> no;
                X17 =/= a, is_list(X17) -> hd(X17);
                true -> no
            end
    end.

several(V) when is_map(V), is_map_key(a, V) -> map_get(a, V);
several(V) when is_tuple(V), tuple_size(V) =:= 2 -> tuple;
several([]) -> no;
several(V) when V =/= a, is_list(V) -> hd(V);
several(_) -> no.

all(Names, Result) ->
    [{Name, Result} || Name <- Names].

all_but(Excluded) ->
    [Name || {Name, _} <- values(), not member(Name, Excluded)].

member(_, []) -> false;
member(X, [X | _]) -> true;
member(X, [_ | T]) -> member(X, T).

check([], _) ->
    ok;
check([{Test, Expected} | Tests], Values) ->
    ok = check(Test, Expected, Values),
    check(Tests, Values).

check(_, _, []) ->
    ok;
check(Test, Expected, [{Name, Value} | Values]) ->
    Result = expected(Name, Expected),
    ok = check(Test, Name, x, Value, Result),
    ok = check(Test, Name, written, id({Value}), Result),
    ok = check(Test, Name, y, Value, Result),
    ok = check(Test, Name, extended, Value, Result),
    check(Test, Expected, Values).

check(Test, Name, Place, V, Result) ->
    {Test, Name, Place, Result} =
        {Test, Name, Place, Test(Place, V, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, V)},
    ok.

expected(_, []) -> no;
expected(Name, [{Name, Result} | _]) -> Result;
expected(Name, [_ | T]) -> expected(Name, T).

id(X) -> X.
