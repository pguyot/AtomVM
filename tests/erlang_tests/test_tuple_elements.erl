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

%% Elements of tuples and of records are read with their type tests and without
%% them, from and to every kind of register. The first ones can be read through the
%% tagged pointer: on 64-bit platforms, an offset is at most 255 there, so tuples
%% are larger than that. The tuple is used again after it was read.
-module(test_tuple_elements).

-export([start/0, id/1]).

start() ->
    T = list_to_tuple(id([tag | seq(2, 40)])),
    40 = tuple_size(T),
    {tag, 2, 31, T} = first_ones(T),
    {32, T} = last_in_range(T),
    {33, T} = first_out_of_range(T),
    {34, T} = next(T),
    {40, T} = last(T),
    {tag, 32, 33, 40, T} = across(T),
    32 = over_itself(T),
    33 = far_over_itself(T),
    {32, 33, T} = in_stack(T),
    {31, 33, T, 1} =
        extended(1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, 17, T),
    ok = no_match(),
    ok = records(),
    ok = type_tests(),
    0.

-define(TUPLE(E1, E2, E31, E32, E33, E34, E40),
    {E1, E2, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _,
        E31, E32, E33, E34, _, _, _, _, _, E40}
).

first_ones(?TUPLE(A, B, C, _, _, _, _) = T) -> {A, B, C, T};
first_ones(T) -> {none, T}.

last_in_range(?TUPLE(_, _, _, A, _, _, _) = T) -> {A, T};
last_in_range(T) -> {none, T}.

first_out_of_range(?TUPLE(_, _, _, _, A, _, _) = T) -> {A, T};
first_out_of_range(T) -> {none, T}.

next(?TUPLE(_, _, _, _, _, A, _) = T) -> {A, T};
next(T) -> {none, T}.

last(?TUPLE(_, _, _, _, _, _, A) = T) -> {A, T};
last(T) -> {none, T}.

across(?TUPLE(A, _, _, B, C, _, D) = T) -> {A, B, C, D, T};
across(T) -> {none, T}.

over_itself(?TUPLE(_, _, _, A, _, _, _)) -> A;
over_itself(_) -> none.

far_over_itself(?TUPLE(_, _, _, _, A, _, _)) -> A;
far_over_itself(_) -> none.

%% The tuple is read from the stack
in_stack(T) ->
    A = id(T),
    _ = id([]),
    B = element(32, A),
    _ = id([]),
    C = element(33, A),
    {id(B), C, A}.

%% The tuple is in an extended register
extended(X, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, ?TUPLE(_, _, A, _, B, _, _) = T) ->
    {A, B, T, X}.

no_match() ->
    Others = [
        id({}),
        id({tag}),
        id(list_to_tuple(seq(1, 39))),
        id(list_to_tuple(seq(1, 41))),
        id([tag]),
        id([]),
        id(tag),
        id(40),
        id(16#8000000000000000),
        id(1.0),
        id(#{tag => 1}),
        id(<<"tag">>),
        id(self()),
        id(make_ref())
    ],
    no_match(Others).

no_match([]) ->
    ok;
no_match([T | Others]) ->
    {none, T} = first_ones(T),
    {none, T} = last_in_range(T),
    {none, T} = first_out_of_range(T),
    {none, T} = across(T),
    none = over_itself(T),
    none = far_over_itself(T),
    {none, T} = record(T),
    none = field(T),
    no_match(Others).

%% Records are matched with their tag, that is an atom of the module or a default one
records() ->
    {1, {point, 1, 2, 3}} = record(id({point, 1, 2, 3})),
    {none, {pixel, 1, 2, 3}} = record(id({pixel, 1, 2, 3})),
    {none, {point, 1, 2}} = record(id({point, 1, 2})),
    {4, {error, 4}} = record(id({error, 4})),
    {none, {error, 4, 5}} = record(id({error, 4, 5})),
    {tag_only, {empty}} = record(id({empty})),
    {none, {full}} = record(id({full})),
    3 = field(id({point, 1, 2, 3})),
    [4 | 4] = field(id({error, 4})),
    none = field(id({points, 1, 2, 3})),
    ok.

record({point, A, _, _} = T) -> {A, T};
record({error, A} = T) -> {A, T};
record({empty} = T) -> {tag_only, T};
record(T) -> {none, T}.

field({point, _, _, A}) -> A;
field({error, A}) -> [A | A];
field(_) -> none.

%% The header alone is read
type_tests() ->
    [tuple, tuple, map, float, float, function, none, none, none, none] = [
        type(X)
     || X <- [
            id({}),
            id({a, 1}),
            id(#{}),
            id(1.5),
            id(-0.0),
            id(fun ?MODULE:id/1),
            id([]),
            id([1]),
            id(<<"a">>),
            id(16#8000000000000000)
        ]
    ],
    [one, two, other, one, other] = [
        arity(X)
     || X <- [id({1}), id({1, 2}), id({}), id({[]}), id({1, 2, 3})]
    ],
    ok.

type(X) when is_tuple(X) -> tuple;
type(X) when is_map(X) -> map;
type(X) when is_float(X) -> float;
type(X) when is_function(X) -> function;
type(_) -> none.

arity(X) when is_tuple(X) ->
    case X of
        {_} -> one;
        {_, _} -> two;
        _ -> other
    end.

seq(N, N) -> [N];
seq(N, M) -> [N | seq(N + 1, M)].

id(X) -> X.
