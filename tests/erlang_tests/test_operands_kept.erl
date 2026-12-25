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

%% Comparisons, type tests and map lookups only read their operands. The JIT
%% compiler may read them where they are rather than copy them first: they are used
%% again after every test here, and results are written over them.
-module(test_operands_kept).

-export([start/0, id/1]).

start() ->
    Values = [
        id(0),
        id(1),
        id(-1),
        id(3),
        id(16#7FFFFFF),
        id(16#8000000),
        id(16#7FFFFFFFFFFFFFF),
        id(16#800000000000000),
        id(-16#800000000000001),
        id(16#8000000000000000),
        id(-16#8000000000000000),
        id(1 bsl 100),
        id(1.0),
        id(-2.5),
        id(a),
        id(b),
        id([]),
        id([1]),
        id([1, 2]),
        id([a | b]),
        id({}),
        id({a, 1}),
        id({a, 2}),
        id({a, 1, 2}),
        id({b, [1]}),
        id(#{a => 1}),
        id(#{a => 2}),
        id(<<"ab">>),
        id(<<"b">>),
        id(<<1:3>>),
        id(self()),
        id(make_ref()),
        id(fun ?MODULE:id/1)
    ],
    ok = pairs(Values, Values),
    ok = literals(Values),
    ok = types(),
    ok = maps(),
    0.

%% What is expected is the result of the functions of the module erlang, called
%% with names that are not known when this is compiled.
pairs([], _) ->
    ok;
pairs([A | T], Values) ->
    ok = pair(A, Values),
    pairs(T, Values).

pair(_, []) ->
    ok;
pair(A, [B | T]) ->
    ok = compared('>=', A, B, ge(A, B)),
    ok = compared('<', A, B, lt(A, B)),
    ok = compared('==', A, B, eq(A, B)),
    ok = compared('/=', A, B, ne(A, B)),
    ok = compared('=:=', A, B, eqx(A, B)),
    ok = compared('=/=', A, B, nex(A, B)),
    ok = compared('<', A, B, lt_last(1, 2, 3, A, B)),
    ok = compared('>=', A, B, ge_integers(A, B)),
    ok = compared('<', A, B, lt_integers(A, B)),
    ok = compared('=:=', A, B, eqx_integers(A, B)),
    pair(A, T).

compared(Op, A, B, Result) ->
    Expected = {(id(erlang)):Op(A, B), A, B},
    case Result =:= Expected of
        true -> ok;
        false -> {error, Op, Expected, Result}
    end.

ge(A, B) when A >= B -> {true, A, B};
ge(A, B) -> {false, A, B}.

lt(A, B) when A < B -> {true, A, B};
lt(A, B) -> {false, A, B}.

eq(A, B) when A == B -> {true, A, B};
eq(A, B) -> {false, A, B}.

ne(A, B) when A /= B -> {true, A, B};
ne(A, B) -> {false, A, B}.

eqx(A, B) when A =:= B -> {true, A, B};
eqx(A, B) -> {false, A, B}.

nex(A, B) when A =/= B -> {true, A, B};
nex(A, B) -> {false, A, B}.

%% One operand is in one of the first registers and the other is not
lt_last(_, _, _, A, B) when A < B -> {true, A, B};
lt_last(_, _, _, A, B) -> {false, A, B}.

%% The operands are known to be integers, small ones in the second clause
ge_integers(A, B) when is_integer(A), is_integer(B) ->
    if
        A >= B -> {true, A, B};
        true -> {false, A, B}
    end;
ge_integers(A, B) ->
    {A >= B, A, B}.

lt_integers(A, B) when is_integer(A), A >= 0, A < 1000, is_integer(B), B >= 0, B < 1000 ->
    if
        A < B -> {true, A, B};
        true -> {false, A, B}
    end;
lt_integers(A, B) ->
    {A < B, A, B}.

eqx_integers(A, B) when is_integer(A), A >= 0, A < 1000, is_integer(B), B >= 0, B < 1000 ->
    if
        A =:= B -> {true, A, B};
        true -> {false, A, B}
    end;
eqx_integers(A, B) ->
    {A =:= B, A, B}.

literals([]) ->
    ok;
literals([X | T]) ->
    ok = compared('>=', X, 3, from_three(X)),
    ok = compared('=<', X, 3, to_three(X)),
    ok = compared('>=', X, 3, integer_from_three(X)),
    ok = compared('=<', X, 3, integer_to_three(X)),
    Expected = {selected(X), X},
    Expected = select_atom(X),
    Expected = select_integer(X),
    Expected = select_sparse(X),
    literals(T).

from_three(X) when X >= 3 -> {true, X, 3};
from_three(X) -> {false, X, 3}.

to_three(X) when X =< 3 -> {true, X, 3};
to_three(X) -> {false, X, 3}.

integer_from_three(X) when is_integer(X) ->
    if
        X >= 3 -> {true, X, 3};
        true -> {false, X, 3}
    end;
integer_from_three(X) ->
    {X >= 3, X, 3}.

integer_to_three(X) when is_integer(X) ->
    if
        X =< 3 -> {true, X, 3};
        true -> {false, X, 3}
    end;
integer_to_three(X) ->
    {X =< 3, X, 3}.

selected(X) ->
    selected(X, [a, b, 0, 1, 3, -1]).

selected(_, []) ->
    none;
selected(X, [H | T]) ->
    case (id(erlang)):'=:='(X, H) of
        true -> H;
        false -> selected(X, T)
    end.

select_atom(a = X) -> {a, X};
select_atom(b = X) -> {b, X};
select_atom(0 = X) -> {0, X};
select_atom(1 = X) -> {1, X};
select_atom(3 = X) -> {3, X};
select_atom(-1 = X) -> {-1, X};
select_atom(X) -> {none, X}.

%% Consecutive values
select_integer(X) ->
    case X of
        0 -> {0, X};
        1 -> {1, X};
        2 -> {none, X};
        3 -> {3, X};
        4 -> {none, X};
        5 -> {none, X};
        6 -> {none, X};
        7 -> {none, X};
        8 -> {none, X};
        _ -> select_atom(X)
    end.

%% Values that are not
select_sparse(X) ->
    case X of
        -1 -> {-1, X};
        0 -> {0, X};
        1 -> {1, X};
        3 -> {3, X};
        1000 -> {none, X};
        20000 -> {none, X};
        300000 -> {none, X};
        4000000 -> {none, X};
        _ -> select_atom(X)
    end.

types() ->
    ok = types([
        {[integer, number], id(3)},
        {[integer, number], id(16#8000000000000000)},
        {[integer, number], id(-16#8000000000000000)},
        {[float, number], id(1.5)},
        {[atom], id(a)},
        {[atom, boolean], id(true)},
        {[list], id([])},
        {[list], id([a])},
        {[tuple], id({})},
        {[tuple, record], id({r, 1})},
        {[tuple], id({r, 1, 2})},
        {[tuple], id({q, 1})},
        {[map], id(#{})},
        {[binary, bitstring], id(<<"b">>)},
        {[bitstring], id(<<1:7>>)},
        {[pid], id(self())},
        {[reference], id(make_ref())},
        {[function], id(fun ?MODULE:id/1)}
    ]).

types([]) ->
    ok;
types([{Types, X} | T]) ->
    {Types, X} = {is_types(X), X},
    types(T).

is_types(X) ->
    L0 = add(function, is_function_kept(X), []),
    L1 = add(reference, is_reference_kept(X), L0),
    L2 = add(pid, is_pid_kept(X), L1),
    L3 = add(bitstring, is_bitstring_kept(X), L2),
    L4 = add(binary, is_binary_kept(X), L3),
    L5 = add(map, is_map_kept(X), L4),
    L6 = add(record, is_record_kept(X), L5),
    L7 = add(tuple, is_tuple_kept(X), L6),
    L8 = add(list, is_list_kept(X), L7),
    L9 = add(boolean, is_boolean_kept(X), L8),
    L10 = add(atom, is_atom_kept(X), L9),
    L11 = add(number, is_number_kept(X), L10),
    L12 = add(float, is_float_kept(X), L11),
    add(integer, is_integer_kept(X), L12).

add(Type, {true, _}, L) -> [Type | L];
add(_, {false, _}, L) -> L.

is_function_kept(X) when is_function(X) -> {true, X};
is_function_kept(X) -> {false, X}.
is_reference_kept(X) when is_reference(X) -> {true, X};
is_reference_kept(X) -> {false, X}.
is_pid_kept(X) when is_pid(X) -> {true, X};
is_pid_kept(X) -> {false, X}.
is_bitstring_kept(X) when is_bitstring(X) -> {true, X};
is_bitstring_kept(X) -> {false, X}.
is_binary_kept(X) when is_binary(X) -> {true, X};
is_binary_kept(X) -> {false, X}.
is_map_kept(X) when is_map(X) -> {true, X};
is_map_kept(X) -> {false, X}.
is_record_kept({r, _} = X) -> {true, X};
is_record_kept(X) -> {false, X}.
is_tuple_kept(X) when is_tuple(X) -> {true, X};
is_tuple_kept(X) -> {false, X}.
is_list_kept(X) when is_list(X) -> {true, X};
is_list_kept(X) -> {false, X}.
is_boolean_kept(X) when is_boolean(X) -> {true, X};
is_boolean_kept(X) -> {false, X}.
is_atom_kept(X) when is_atom(X) -> {true, X};
is_atom_kept(X) -> {false, X}.
is_number_kept(X) when is_number(X) -> {true, X};
is_number_kept(X) -> {false, X}.
is_float_kept(X) when is_float(X) -> {true, X};
is_float_kept(X) -> {false, X}.
is_integer_kept(X) when is_integer(X) -> {true, X};
is_integer_kept(X) -> {false, X}.

maps() ->
    Keys = [
        id(k),
        id(17),
        id({k, 1}),
        id({k, {1, [2]}}),
        id([k, 2]),
        id(<<"k">>),
        id(1 bsl 70),
        id(1.5)
    ],
    ok = lookups(Keys, pairs_of(Keys, []), id(#{})),
    ok = lookups(Keys, pairs_of(Keys, numbers(100, [])), id(#{})),
    ok.

pairs_of([], L) -> L;
pairs_of([K | T], L) -> pairs_of(T, [{K, {v, K}} | L]).

numbers(0, L) -> L;
numbers(N, L) -> numbers(N - 1, [{{n, N}, N} | L]).

lookups(Keys, [{K, V} | T], M) ->
    lookups(Keys, T, M#{K => V});
lookups(Keys, [], M) ->
    ok = lookup(Keys, M),
    ok = lookup_none(Keys, id(#{x => 1})),
    {k, {v, k}, {v, {k, 1}}} = two_keys(M),
    {v, k} = atom_over_map(M),
    {v, {k, {1, [2]}}} = tuple_over_map(M),
    {v, [k, 2]} = list_over_map(M),
    {{v, [k, 2]}, {v, {k, {1, [2]}}}} = both_over_map(M),
    none = atom_over_map(id(#{})),
    none = tuple_over_map(id(#{y => 1})),
    none = list_over_map(id(#{y => 1})),
    none = both_over_map(id(#{[k, 2] => 1})),
    ok.

lookup([], _) ->
    ok;
lookup([K | T], M) ->
    {V, M, K} = value_apart(M, K),
    V = value_over_map(M, K),
    V = value_over_key(K, M),
    V = value_in_stack(M, K),
    {v, K1} = V,
    true = K1 =:= K,
    lookup(T, M).

lookup_none([], _) ->
    ok;
lookup_none([K | T], M) ->
    {none, M, K} = value_apart(M, K),
    {none, M} = value_over_map(M, K),
    {none, M} = value_over_key(K, M),
    {none, M} = value_in_stack(M, K),
    lookup_none(T, M).

value_apart(M, K) ->
    case M of
        #{K := V} -> {V, M, K};
        _ -> {none, M, K}
    end.

value_over_map(#{} = M, K) ->
    case M of
        #{K := V} -> V;
        _ -> {none, M}
    end.

value_over_key(K, #{} = M) ->
    case M of
        #{K := V} -> V;
        _ -> {none, M}
    end.

value_in_stack(M, K) ->
    case M of
        #{K := V} ->
            _ = id(K),
            V;
        _ ->
            {none, id(M)}
    end.

two_keys(#{k := V, {k, 1} := W}) -> {k, V, W}.

%% The value is written where the map is
atom_over_map(#{k := V}) -> V;
atom_over_map(_) -> none.

tuple_over_map(#{{k, {1, [2]}} := V}) -> V;
tuple_over_map(_) -> none.

list_over_map(#{[k, 2] := V}) -> V;
list_over_map(_) -> none.

both_over_map(#{[k, 2] := V, {k, {1, [2]}} := W}) -> {V, W};
both_over_map(_) -> none.

id(X) -> X.
