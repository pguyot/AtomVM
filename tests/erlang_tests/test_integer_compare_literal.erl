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

%% Comparisons with literals of terms that the compiler knows are integers. Their
%% value can be too large to be compared as a word: the sign tells the result.
-module(test_integer_compare_literal).

-export([start/0, id/1]).

start() ->
    ok = each([
        id(0),
        id(1),
        id(2),
        id(3),
        id(4),
        id(-1),
        id(-4),
        id(-5),
        id(-6),
        id(16#7FFFFFF),
        id(16#8000000),
        id(-16#8000000),
        id(-16#8000001),
        id(16#7FFFFFFFFFFFFFF),
        id(16#800000000000000),
        id(-16#800000000000000),
        id(-16#800000000000001),
        id(16#7FFFFFFFFFFFFFFF),
        id(16#8000000000000000),
        id(-16#8000000000000000),
        id(-16#8000000000000001),
        id(1 bsl 200),
        id(-(1 bsl 200))
    ]),
    0.

each([]) ->
    ok;
each([X | T]) ->
    Expected = {[expected(X, 3), expected(X, 0), expected(X, -5)], X},
    Expected = first(X),
    Expected = last(1, 2, 3, 4, 5, X),
    Expected = extended(1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, 17, X),
    Expected = in_stack(X),
    each(T).

%% Called with names that are not known when this is compiled
expected(X, Y) ->
    M = id(erlang),
    {M:'>='(X, Y), M:'=<'(X, Y), M:'<'(X, Y), M:'>'(X, Y)}.

first(X) when is_integer(X) ->
    {
        [
            {from_three(X), to_three(X), less_than_three(X), more_than_three(X)},
            {from_zero(X), to_zero(X), less_than_zero(X), more_than_zero(X)},
            {from_minus_five(X), to_minus_five(X), less_than_minus_five(X), more_than_minus_five(X)}
        ],
        X
    }.

from_three(X) when is_integer(X), X >= 3 -> true;
from_three(X) when is_integer(X) -> false.

to_three(X) when is_integer(X), X =< 3 -> true;
to_three(X) when is_integer(X) -> false.

less_than_three(X) when is_integer(X), X < 3 -> true;
less_than_three(X) when is_integer(X) -> false.

more_than_three(X) when is_integer(X), X > 3 -> true;
more_than_three(X) when is_integer(X) -> false.

from_zero(X) when is_integer(X), X >= 0 -> true;
from_zero(X) when is_integer(X) -> false.

to_zero(X) when is_integer(X), X =< 0 -> true;
to_zero(X) when is_integer(X) -> false.

less_than_zero(X) when is_integer(X), X < 0 -> true;
less_than_zero(X) when is_integer(X) -> false.

more_than_zero(X) when is_integer(X), X > 0 -> true;
more_than_zero(X) when is_integer(X) -> false.

from_minus_five(X) when is_integer(X), X >= -5 -> true;
from_minus_five(X) when is_integer(X) -> false.

to_minus_five(X) when is_integer(X), X =< -5 -> true;
to_minus_five(X) when is_integer(X) -> false.

less_than_minus_five(X) when is_integer(X), X < -5 -> true;
less_than_minus_five(X) when is_integer(X) -> false.

more_than_minus_five(X) when is_integer(X), X > -5 -> true;
more_than_minus_five(X) when is_integer(X) -> false.

%% The integer is not in one of the first registers, and is used after every test
last(_, _, _, _, _, X) when is_integer(X) ->
    A =
        if
            X >= 3 -> {true, X =< 3, false, X > 3};
            true -> {false, true, true, false}
        end,
    B =
        if
            X =< 0 -> {X >= 0, true, X < 0, false};
            true -> {true, false, false, true}
        end,
    C =
        if
            X < -5 -> {false, true, true, false};
            X > -5 -> {true, false, false, true};
            true -> {true, true, false, false}
        end,
    {[A, B, C], X}.

extended(_, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, X) when is_integer(X) ->
    A =
        if
            X >= 3 -> {true, X =< 3, false, X > 3};
            true -> {false, true, true, false}
        end,
    B =
        if
            X =< 0 -> {X >= 0, true, X < 0, false};
            true -> {true, false, false, true}
        end,
    C =
        if
            X < -5 -> {false, true, true, false};
            X > -5 -> {true, false, false, true};
            true -> {true, true, false, false}
        end,
    {[A, B, C], X}.

in_stack(X) when is_integer(X) ->
    A =
        if
            X >= 3 -> id({true, id(X) =< 3, false, X > 3});
            true -> id({false, true, true, false})
        end,
    B =
        if
            X =< 0 -> id({id(X) >= 0, true, X < 0, false});
            true -> id({true, false, false, true})
        end,
    C =
        if
            X < -5 -> id({false, true, true, false});
            X > -5 -> id({true, false, false, true});
            true -> id({true, true, false, false})
        end,
    {[A, B, C], X}.

id(X) -> X.
