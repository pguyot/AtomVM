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

%% Exact comparisons with atoms and small integers that are in the code, in guards
%% and as values, of terms of every type.
-module(test_exact_compare_constant).

-export([start/0, id/1]).

start() ->
    ok = each(terms()),
    ok = each_integer([
        id(7),
        id(-7),
        id(7.0),
        id(0),
        id(16#80000007),
        id(16#8000000000000007),
        id(seven),
        id([7]),
        id(<<7>>)
    ]),
    {foo, foo, 3} = id(guard_uses_operand(foo, 3)),
    {other, bar, 3} = id(guard_uses_operand(bar, 3)),
    0.

%% `foo' and `bar' are atoms of this module, and `undefined' and `true' are known
%% by the VM
terms() ->
    [
        id(foo),
        id(bar),
        id(undefined),
        id(true),
        id(false),
        id(list_to_atom("fo" ++ id("o"))),
        id(baz),
        id([]),
        id(0),
        id(11),
        id(-1),
        id(16#8000000000000000),
        id(1.5),
        id({}),
        id({foo}),
        id({foo, bar}),
        id([foo]),
        id([foo | bar]),
        id(#{foo => bar}),
        id(<<"foo">>),
        id(<<1:3>>),
        id(self()),
        id(make_ref()),
        id(fun ?MODULE:id/1),
        id(fun() -> foo end)
    ].

each([]) ->
    ok;
each([X | T]) ->
    %% The name of an atom, compared as a list, and the type tell what to expect
    Foo = is_named(X, "foo"),
    Undefined = is_named(X, "undefined"),
    Expected = {Foo, not Foo, Undefined, not Undefined},
    Expected = {eq_foo(X), ne_foo(X), eq_undefined(X), ne_undefined(X)},
    Expected = values(X),
    Expected = values_last(1, 2, 3, 4, 5, X),
    {Expected, X} = in_stack(X),
    Expected = extended(1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, 17, X),
    Expected = element_of({x, X}),
    Expected = result_in_operand(X),
    More = {
        yes(not Foo, X, 2),
        yes(not Undefined, X, 2),
        yes(not Foo andalso not Undefined, X, 2),
        yes(Foo orelse Undefined, X, X)
    },
    More = {ne_foo_and(X, 2), ne_undefined_and(X, 2), ne_both_and(X, 2), eq_foo_or(X, X)},
    {no, no, no} = {ne_foo_and(X, 1), ne_undefined_and(X, 1), ne_both_and(X, 1)},
    ok = each_copy(X),
    each(T).

is_named(X, Name) when is_atom(X) ->
    case {atom_to_list(X), Name} of
        {Same, Same} -> true;
        _ -> false
    end;
is_named(_, _) ->
    false.

eq_foo(X) when X =:= foo -> true;
eq_foo(_) -> false.

ne_foo(X) when X =/= foo -> true;
ne_foo(_) -> false.

eq_undefined(X) when X =:= undefined -> true;
eq_undefined(_) -> false.

ne_undefined(X) when X =/= undefined -> true;
ne_undefined(_) -> false.

%% The jump is taken if the terms are equal when more has to be tested if they are
%% not, or when they are alternatives. The operands are used afterwards.
ne_foo_and(X, Y) when X =/= foo, Y > 1 -> {X, Y};
ne_foo_and(_, _) -> no.

ne_undefined_and(X, Y) when X =/= undefined, Y > 1 -> {X, Y};
ne_undefined_and(_, _) -> no.

ne_both_and(X, Y) when X =/= foo, X =/= undefined, Y > 1 -> {X, Y};
ne_both_and(_, _) -> no.

eq_foo_or(X, Y) when X =:= foo; Y =:= undefined -> {X, Y};
eq_foo_or(_, _) -> no.

yes(true, X, Y) -> {X, Y};
yes(false, _, _) -> no.

%% Terms that are not immediate can be equal and not be the same word
each_copy(X) when is_float(X); is_integer(X); is_atom(X); is_binary(X); is_map(X) ->
    copy_is_equal(X, binary_to_term(term_to_binary(X)));
each_copy(X) when is_list(X); is_tuple(X) ->
    copy_is_equal(X, binary_to_term(term_to_binary(X)));
each_copy(_) ->
    ok.

copy_is_equal(X, Copy) ->
    {true, false} = {X =:= Copy, X =/= Copy},
    {true, false} = {same(X, Copy), differs(X, Copy)},
    {false, true} = {same(X, {Copy}), differs(X, {Copy})},
    {true, false} = {same_and(X, Copy, 2), differs_and(X, Copy, 2)},
    {false, true} = {same_and(X, {Copy}, 2), differs_and(X, {Copy}, 2)},
    ok.

same(X, Y) when X =:= Y -> true;
same(_, _) -> false.

differs(X, Y) when X =/= Y -> true;
differs(_, _) -> false.

same_and(X, Y, Z) when X =:= Y, Z > 1 -> true;
same_and(_, _, _) -> false.

differs_and(X, Y, Z) when X =/= Y, Z > 1 -> true;
differs_and(_, _, _) -> false.

values(X) ->
    {X =:= foo, X =/= foo, X =:= undefined, X =/= undefined}.

values_last(_, _, _, _, _, X) ->
    {X =:= foo, X =/= foo, X =:= undefined, X =/= undefined}.

in_stack(X) ->
    _ = id(X),
    A = id(X =:= foo),
    B = id(X =/= foo),
    C = id(X =:= undefined),
    D = X =/= undefined,
    {{A, B, C, D}, X}.

extended(_, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, X) ->
    {
        if
            X =:= foo -> true;
            true -> false
        end,
        X =/= foo,
        if
            X =/= undefined -> false;
            true -> true
        end,
        X =/= undefined
    }.

element_of({_, X}) when X =:= foo -> {true, false, false, true};
element_of({_, X}) when X =:= undefined -> {false, true, true, false};
element_of({_, X}) when X =/= foo, X =/= undefined -> {false, true, false, true}.

%% The result is written where the operand is
result_in_operand(X) ->
    {
        first(X =:= foo, X),
        first(X =/= foo, X),
        first(X =:= undefined, X),
        first(X =/= undefined, X)
    }.

first(X, _) -> id(X).

each_integer([]) ->
    ok;
each_integer([X | T]) ->
    Seven = term_to_binary(X) =:= term_to_binary(id(7)),
    Seven = eq_seven(X),
    {Seven, Expected} = {X =:= 7, id(not Seven)},
    Expected = X =/= 7,
    each_integer(T).

eq_seven(X) when X =:= 7 -> true;
eq_seven(_) -> false.

guard_uses_operand(X, Y) when X =:= foo -> {foo, X, Y};
guard_uses_operand(X, Y) -> {other, X, Y}.

id(X) -> X.
