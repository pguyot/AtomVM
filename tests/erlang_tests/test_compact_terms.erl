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

%% Operands of instructions, in all the forms that they have in the code: integers
%% and indexes of 4 bits, of 11 bits, and of more bytes, and registers from x16 and
%% y16 on, with a type and without.
%%
%% The compiler numbers literals and types, and places strings, in the order of the
%% functions. The functions whose name starts with small, medium and large are the
%% same, with functions between them that have enough literals, types and characters
%% for the indexes to be less than 16, less than 2048, and more.
-module(test_compact_terms).

-export([start/0, id/1]).

%% Functions that have a string, a literal, and an integer of a known range, 0..Mask,
%% in x0, in y0, in x17 and in y0..y17
-define(STRING(Name, String),
    Name(A) ->
        <<String, A>>
).
-define(LITERAL(Name, Mask),
    Name() ->
        id([Mask, {Mask}])
).
-define(X0(Name, Mask),
    Name(A) ->
        (A band Mask) * 3
).
-define(Y0(Name, Mask),
    Name(A) ->
        B = A band Mask,
        id(A),
        B * 3
).
-define(X17(Name, Mask),
    Name(A0, A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13, A14, A15, A16, A17) ->
        B = A17 band Mask,
        [B * 3, A0, A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13, A14, A15, A16, B]
).
-define(Y17(Name, Mask),
    Name(A0, A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13, A14, A15, A16, A17) ->
        B0 = A0 band Mask,
        B1 = A1 band Mask,
        B2 = A2 band Mask,
        B3 = A3 band Mask,
        B4 = A4 band Mask,
        B5 = A5 band Mask,
        B6 = A6 band Mask,
        B7 = A7 band Mask,
        B8 = A8 band Mask,
        B9 = A9 band Mask,
        B10 = A10 band Mask,
        B11 = A11 band Mask,
        B12 = A12 band Mask,
        B13 = A13 band Mask,
        B14 = A14 band Mask,
        B15 = A15 band Mask,
        B16 = A16 band Mask,
        B17 = A17 band Mask,
        id(A0),
        L = [B9 * 3, B10 * 3, B11 * 3, B12 * 3, B13 * 3, B14 * 3, B15 * 3, B16 * 3, B17 * 3],
        [B0 * 3, B1 * 3, B2 * 3, B3 * 3, B4 * 3, B5 * 3, B6 * 3, B7 * 3, B8 * 3 | L]
).

%% Shorter strings are compiled as integers
-define(STRING48(Char), Char "123456789abcdef0123456789abcdef0123456789abcdef").
-define(SEGMENTS16(S), S, S, S, S, S, S, S, S, S, S, S, S, S, S, S, S).

%% Clauses that have two literals and two types each
-define(FILL1(F, N), F(N, A) -> keep([N], {N}, ((A band (3 * (N) + 5000)) + 1) * 3)).
-define(FILL2(F, N), ?FILL1(F, N); ?FILL1(F, N + 1)).
-define(FILL4(F, N), ?FILL2(F, N); ?FILL2(F, N + 2)).
-define(FILL8(F, N), ?FILL4(F, N); ?FILL4(F, N + 4)).
-define(FILL16(F, N), ?FILL8(F, N); ?FILL8(F, N + 8)).
-define(FILL32(F, N), ?FILL16(F, N); ?FILL16(F, N + 16)).
-define(FILL64(F, N), ?FILL32(F, N); ?FILL32(F, N + 32)).
-define(FILL128(F, N), ?FILL64(F, N); ?FILL64(F, N + 64)).
-define(FILL256(F, N), ?FILL128(F, N); ?FILL128(F, N + 128)).
-define(FILL512(F, N), ?FILL256(F, N); ?FILL256(F, N + 256)).
-define(FILL1024(F, N), ?FILL512(F, N); ?FILL512(F, N + 512)).

%% The integers around a power of 2, and their opposites
-define(POWER(P),
    ok = check(P, 1, -1, (1 bsl P) - 1),
    ok = check(P, 1, 0, 1 bsl P),
    ok = check(P, 1, 1, (1 bsl P) + 1),
    ok = check(P, -1, -1, -(1 bsl P) - 1),
    ok = check(P, -1, 0, -(1 bsl P)),
    ok = check(P, -1, 1, -(1 bsl P) + 1)
).

?STRING(small_string, ?STRING48("0")).
?LITERAL(small_literal, 7).
?X0(small_x0, 7).
?Y0(small_y0, 7).
?X17(small_x17, 7).
?Y17(small_y17, 7).

?FILL16(fill_medium, 0).

?STRING(medium_string, ?STRING48("A")).
?LITERAL(medium_literal, 511).
?X0(medium_x0, 511).
?Y0(medium_y0, 511).
?X17(medium_x17, 511).
?Y17(medium_y17, 511).

?FILL1024(fill_large, 16).

string_2304(A) ->
    <<
        ?SEGMENTS16(?STRING48("B")),
        ?SEGMENTS16(?STRING48("C")),
        ?SEGMENTS16(?STRING48("D")),
        A
    >>.
?STRING(large_string, ?STRING48("E")).
?LITERAL(large_literal, 1023).
?X0(large_x0, 1023).
?Y0(large_y0, 1023).
?X17(large_x17, 1023).
?Y17(large_y17, 1023).

start() ->
    ok = test_functions(
        7, fun small_literal/0, fun small_x0/1, fun small_y0/1, fun small_x17/18, fun small_y17/18
    ),
    ok = test_functions(
        511,
        fun medium_literal/0,
        fun medium_x0/1,
        fun medium_y0/1,
        fun medium_x17/18,
        fun medium_y17/18
    ),
    ok = test_functions(
        1023,
        fun large_literal/0,
        fun large_x0/1,
        fun large_y0/1,
        fun large_x17/18,
        fun large_y17/18
    ),
    ok = test_fill(fun fill_medium/2, 0, 16),
    ok = test_fill(fun fill_medium/2, 15, 16),
    ok = test_fill(fun fill_large/2, 16, 16 + 1024),
    ok = test_fill(fun fill_large/2, 16 + 1023, 16 + 1024),
    ok = test_strings(),
    ok = test_y(),
    ok = test_integers(),
    0.

test_functions(Mask, Literal, X0, Y0, X17, Y17) ->
    Expected = [id(Mask), {id(Mask)}],
    Expected = Literal(),
    A = id(1234567),
    B = A band id(Mask),
    B3 = B * id(3),
    B3 = X0(A),
    B3 = Y0(A),
    [B3, 0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, B] =
        X17(0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, A),
    L = Y17(
        A,
        A + 1,
        A + 2,
        A + 3,
        A + 4,
        A + 5,
        A + 6,
        A + 7,
        A + 8,
        A + 9,
        A + 10,
        A + 11,
        A + 12,
        A + 13,
        A + 14,
        A + 15,
        A + 16,
        A + 17
    ),
    test_y17(L, A, Mask).

test_y17([], _A, _Mask) ->
    ok;
test_y17([H | T], A, Mask) ->
    H = (A band Mask) * 3,
    test_y17(T, A + 1, Mask).

%% Not all the clauses: emulated code tries them one after the other
test_fill(_Fun, N, End) when N >= End ->
    ok;
test_fill(Fun, N, End) ->
    Integer = ((-1 band (3 * N + 5000)) + 1) * 3,
    {[N], {N}, Integer} = Fun(N, -1),
    test_fill(Fun, N + 31, End).

test_strings() ->
    A = id($!),
    ok = test_string(small_string(A), $0, 1),
    ok = test_string(medium_string(A), $A, 1),
    <<B:768/binary, C:768/binary, D:769/binary>> = string_2304(A),
    ok = test_string(<<B/binary, A>>, $B, 16),
    ok = test_string(<<C/binary, A>>, $C, 16),
    ok = test_string(D, $D, 16),
    ok = test_string(large_string(A), $E, 1),
    ok.

test_string(<<"!">>, _Char, 0) ->
    ok;
test_string(<<Char, "123456789abcdef0123456789abcdef0123456789abcdef", Tail/binary>>, Char, N) ->
    test_string(Tail, Char, N - 1).

%% Registers that have no type
test_y() ->
    A = id(0),
    {0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, 17} =
        y17(
            A,
            id(1),
            id(2),
            id(3),
            id(4),
            id(5),
            id(6),
            id(7),
            id(8),
            id(9),
            id(10),
            id(11),
            id(12),
            id(13),
            id(14),
            id(15),
            id(16),
            id(17)
        ),
    ok.

y17(A0, A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13, A14, A15, A16, A17) ->
    id(A0),
    {A0, A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13, A14, A15, A16, A17}.

test_integers() ->
    ?POWER(3),
    ?POWER(4),
    ?POWER(10),
    ?POWER(11),
    ?POWER(15),
    ?POWER(16),
    ?POWER(23),
    ?POWER(24),
    ?POWER(27),
    ?POWER(28),
    ?POWER(31),
    ?POWER(32),
    ?POWER(39),
    ?POWER(40),
    ?POWER(47),
    ?POWER(48),
    ?POWER(55),
    ?POWER(56),
    ?POWER(59),
    ?POWER(60),
    ?POWER(63),
    ?POWER(64),
    ?POWER(71),
    ?POWER(72),
    ?POWER(127),
    ?POWER(128),
    ?POWER(200),
    ?POWER(254),
    ok.

check(Power, Sign, Add, Integer) ->
    Integer = (power(Power, 1) * Sign) + Add,
    ok.

power(0, Acc) -> Acc;
power(N, Acc) -> power(N - 1, Acc * 2).

keep(A, B, C) -> {A, B, C}.

id(X) -> X.
