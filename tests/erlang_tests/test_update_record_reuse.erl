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

%% Updates of a field of a record with a value that is, or that is not, the one
%% that the field already has. The compiler allows the result to be the original
%% record in the first case (this is the `reuse' hint of update_record).
-module(test_update_record_reuse).

-export([start/0, id/1]).

-record(r, {a, b, c, d, e}).

%% Copying these takes more code than a short branch can skip on some backends
-record(large, {
    l1,
    l2,
    l3,
    l4,
    l5,
    l6,
    l7,
    l8,
    l9,
    l10,
    l11,
    l12,
    l13,
    l14,
    l15,
    l16,
    l17,
    l18,
    l19,
    l20,
    l21,
    l22,
    l23,
    l24,
    l25,
    l26,
    l27,
    l28,
    l29,
    l30,
    l31,
    l32,
    l33,
    l34,
    l35,
    l36,
    l37,
    l38,
    l39,
    l40,
    l41,
    l42,
    l43,
    l44,
    l45,
    l46,
    l47,
    l48,
    l49,
    l50,
    l51,
    l52,
    l53,
    l54,
    l55,
    l56,
    l57,
    l58,
    l59,
    l60,
    l61,
    l62,
    l63,
    l64,
    l65,
    l66,
    l67,
    l68,
    l69,
    l70,
    l71,
    l72,
    l73,
    l74,
    l75,
    l76,
    l77,
    l78,
    l79,
    l80,
    l81,
    l82,
    l83,
    l84,
    l85,
    l86,
    l87,
    l88,
    l89,
    l90,
    l91,
    l92,
    l93,
    l94,
    l95,
    l96,
    l97,
    l98,
    l99,
    l100,
    l101,
    l102,
    l103,
    l104,
    l105,
    l106,
    l107,
    l108,
    l109,
    l110,
    l111,
    l112,
    l113,
    l114,
    l115,
    l116,
    l117,
    l118,
    l119,
    l120
}).
-record(larger, {
    m1,
    m2,
    m3,
    m4,
    m5,
    m6,
    m7,
    m8,
    m9,
    m10,
    m11,
    m12,
    m13,
    m14,
    m15,
    m16,
    m17,
    m18,
    m19,
    m20,
    m21,
    m22,
    m23,
    m24,
    m25,
    m26,
    m27,
    m28,
    m29,
    m30,
    m31,
    m32,
    m33,
    m34,
    m35,
    m36,
    m37,
    m38,
    m39,
    m40,
    m41,
    m42,
    m43,
    m44,
    m45,
    m46,
    m47,
    m48,
    m49,
    m50,
    m51,
    m52,
    m53,
    m54,
    m55,
    m56,
    m57,
    m58,
    m59,
    m60,
    m61,
    m62,
    m63,
    m64,
    m65,
    m66,
    m67,
    m68,
    m69,
    m70,
    m71,
    m72,
    m73,
    m74,
    m75,
    m76,
    m77,
    m78,
    m79,
    m80,
    m81,
    m82,
    m83,
    m84,
    m85,
    m86,
    m87,
    m88,
    m89,
    m90,
    m91,
    m92,
    m93,
    m94,
    m95,
    m96,
    m97,
    m98,
    m99,
    m100,
    m101,
    m102,
    m103,
    m104,
    m105,
    m106,
    m107,
    m108,
    m109,
    m110,
    m111,
    m112,
    m113,
    m114,
    m115,
    m116,
    m117,
    m118,
    m119,
    m120,
    m121,
    m122,
    m123,
    m124,
    m125,
    m126,
    m127,
    m128,
    m129,
    m130,
    m131,
    m132,
    m133,
    m134,
    m135,
    m136,
    m137,
    m138,
    m139,
    m140,
    m141,
    m142,
    m143,
    m144,
    m145,
    m146,
    m147,
    m148,
    m149,
    m150
}).

start() ->
    Values = [
        id(1),
        id(1.0),
        id(-0.0),
        id(0.0),
        id(16#7FFFFFFFFFFFFFFF),
        id(16#8000000000000000),
        id(a),
        id([]),
        id({}),
        id({a, [1, {b}]}),
        id([1 | 2]),
        id(#{k => v}),
        id(<<"bin">>),
        id(<<1:1>>),
        id(self()),
        id(make_ref()),
        id(fun ?MODULE:id/1)
    ],
    ok = pairs(Values, Values),
    ok = constants(),
    ok = other_register(),
    ok = stack(),
    ok = extended_registers(),
    ok = large_records(),
    0.

%% Every value over every other one, itself, and a copy of itself
pairs([], _) ->
    ok;
pairs([Old | T], Values) ->
    ok = values(Old, Values),
    ok = values(Old, [copy(Old)]),
    pairs(T, Values).

values(_, []) ->
    ok;
values(Old, [New | T]) ->
    R = id(#r{a = 1, b = Old, c = {3}, d = Old, e = [5]}),
    ok = expect({r, 1, New, {3}, Old, [5]}, set_b(R, New)),
    ok = expect({r, New, Old, {3}, Old, [5]}, set_a(R, New)),
    ok = expect({r, 1, Old, {3}, Old, New}, set_e(R, New)),
    ok = expect({r, 1, New, {3}, New, [5]}, set_b_d(R, New, New)),
    ok = expect({r, 1, Old, {3}, New, [5]}, set_b_d(R, Old, New)),
    ok = expect({r, 1, New, {3}, Old, [5]}, set_b_d(R, New, Old)),
    ok = expect({r, 1, Old, {3}, Old, [5]}, R),
    values(Old, T).

%% The external format tells 0.0 from -0.0, which are equal before OTP 27
expect(Expected, Result) when Expected =:= Result ->
    case term_to_binary(Expected) =:= term_to_binary(Result) of
        true -> ok;
        false -> {error, Expected, Result}
    end.

copy(X) -> binary_to_term(term_to_binary(X)).

set_a(R, V) when is_record(R, r) -> R#r{a = V}.
set_b(R, V) when is_record(R, r) -> R#r{b = V}.
set_e(R, V) when is_record(R, r) -> R#r{e = V}.
set_b_d(R, V, W) when is_record(R, r) -> R#r{b = V, d = W}.

%% The new value is a constant
constants() ->
    R = id(#r{a = undefined, b = [], c = 7, d = {lit, [1]}, e = 0}),
    {r, undefined, [], 7, {lit, [1]}, 0} = unset(R),
    {r, undefined, [], 7, {lit, [1]}, 0} = nil(R),
    {r, undefined, [], 7, {lit, [1]}, 0} = seven(R),
    {r, undefined, [], 7, {lit, [1]}, 0} = literal(R),
    S = id(#r{a = 1, b = 2, c = 3, d = 4, e = 5}),
    {r, undefined, 2, 3, 4, 5} = unset(S),
    {r, 1, [], 3, 4, 5} = nil(S),
    {r, 1, 2, 7, 4, 5} = seven(S),
    {r, 1, 2, 3, {lit, [1]}, 5} = literal(S),
    ok.

unset(R) when is_record(R, r) -> R#r{a = undefined}.
nil(R) when is_record(R, r) -> R#r{b = []}.
seven(R) when is_record(R, r) -> R#r{c = 7}.
literal(R) when is_record(R, r) -> R#r{d = {lit, [1]}}.

%% The result does not go where the original record is, which is used after
other_register() ->
    R = id(#r{a = 1, b = 2, c = 3, d = 4, e = 5}),
    {{r, 1, 2, 3, 4, 5}, 3, {r, 1, 2, 3, 4, 5}} = both(3, x, R),
    {{r, 1, 2, z, 4, 5}, z, {r, 1, 2, 3, 4, 5}} = both(z, x, R),
    ok.

both(V, _, R) when is_record(R, r) ->
    S = R#r{c = V},
    {S, V, R}.

%% The record, the value and the result are in the stack
stack() ->
    R = id(#r{a = 1, b = 2, c = 3, d = 4, e = 5}),
    {{r, 1, 2, 3, 4, 5}, {r, 1, 2, 3, 4, 5}, 4} = in_stack(R, 4),
    {{r, 1, 2, 3, y, 5}, {r, 1, 2, 3, 4, 5}, y} = in_stack(R, y),
    ok.

in_stack(R, V) when is_record(R, r) ->
    _ = id(V),
    S = R#r{d = V},
    _ = id([S]),
    {S, id(R), V}.

%% The operands are in extended registers, those from x16 on
extended_registers() ->
    R = id(#r{a = 1, b = 2, c = 3, d = 4, e = 5}),
    F = fun extended/19,
    {{r, 1, 2, 3, 4, 5}, R, 2, 1} = call(F, R, 2),
    {{r, 1, x, 3, 4, 5}, R, x, 1} = call(F, R, x),
    ok.

call(F, R, V) ->
    F(1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, 17, R, V).

extended(A, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, R, V) when is_record(R, r) ->
    S = R#r{b = V},
    {S, R, V, A}.

large_records() ->
    Large = list_to_tuple([large | seq(1, 120)]),
    Larger = list_to_tuple([larger | seq(1, 150)]),
    Large = set_large(Large, id(119)),
    Larger = set_larger(Larger, id(149)),
    [large | L] = tuple_to_list(set_large(Large, id(x))),
    [larger | M] = tuple_to_list(set_larger(Larger, id(x))),
    L = seq(1, 118) ++ [x, 120],
    M = seq(1, 148) ++ [x, 150],
    ok.

set_large(R, V) when is_record(R, large) -> R#large{l119 = V}.
set_larger(R, V) when is_record(R, larger) -> R#larger{m149 = V}.

seq(N, N) -> [N];
seq(N, M) -> [N | seq(N + 1, M)].

id(X) -> X.
