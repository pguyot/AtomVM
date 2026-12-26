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

%% Instructions whose destination is an extended register, one from x16 on, that
%% is not live before them (see test_extended_dest_asm).
%%
%% As in test_put_map_gc, a process with a small heap performs every operation in
%% a loop, with a varying amount of garbage allocated right before, so that the
%% heap gets full at the operation itself every few iterations.
-module(test_extended_dest).

-export([start/0, id/1]).

-define(ITERATIONS, 60).

-define(ASM, test_extended_dest_asm).

start() ->
    {Pid, Ref} = spawn_opt(fun run/0, [monitor, {min_heap_size, 100}]),
    receive
        {'DOWN', Ref, process, Pid, normal} -> 0;
        {'DOWN', Ref, process, Pid, Reason} -> {error, Reason}
    end.

run() ->
    each(
        fun({Live3, Live18, Args, Expected}) ->
            ok = loop(?ITERATIONS, Live3, Live18, Args, Expected)
        end,
        [
            {fun ?ASM:abs_3/3, fun ?ASM:abs_18/18, fun integers/1, fun(A, _, _) -> abs(A) end},
            {fun ?ASM:add_3/3, fun ?ASM:add_18/18, fun integers/1, fun(A, B, _) -> A + B end},
            {fun ?ASM:binary_part_3/3, fun ?ASM:binary_part_18/18, fun binary_and_part/1, fun(
                A, B, C
            ) ->
                binary_part(A, B, C)
            end},
            {fun ?ASM:assoc_3/3, fun ?ASM:assoc_18/18, fun map/1, fun(A, B, C) ->
                A#{a => C, new => B}
            end},
            {fun ?ASM:exact_3/3, fun ?ASM:exact_18/18, fun map/1, fun(A, B, C) ->
                A#{a := C, b := B}
            end},
            {fun ?ASM:start_match3_3/3, fun ?ASM:start_match3_18/18, fun binary/1, fun whole/3},
            {fun ?ASM:start_match4_3/3, fun ?ASM:start_match4_18/18, fun binary/1, fun whole/3},
            {fun ?ASM:restart_match_3/3, fun ?ASM:restart_match_18/18, fun binary/1, fun whole/3},
            {fun ?ASM:get_tail_3/3, fun ?ASM:get_tail_18/18, fun binary/1, fun tail/3},
            {fun ?ASM:get_integer_3/3, fun ?ASM:get_integer_18/18, fun binary/1, fun integer/3},
            {fun ?ASM:get_float_3/3, fun ?ASM:get_float_18/18, fun float_binary/1, fun float/3},
            {fun ?ASM:get_binary_3/3, fun ?ASM:get_binary_18/18, fun binary/1, fun prefix/3},
            {fun ?ASM:get_utf8_3/3, fun ?ASM:get_utf8_18/18, fun utf8_binary/1, fun utf8/3},
            {fun ?ASM:match_integer_3/3, fun ?ASM:match_integer_18/18, fun binary/1, fun integer/3},
            {fun ?ASM:match_binary_3/3, fun ?ASM:match_binary_18/18, fun binary/1, fun prefix/3},
            {fun ?ASM:match_tail_3/3, fun ?ASM:match_tail_18/18, fun binary/1, fun tail/3},
            {fun ?ASM:create_bin_3/3, fun ?ASM:create_bin_18/18, fun binary/1, fun(A, _, _) ->
                <<A/binary, 7:16>>
            end}
        ]
    ),
    each(
        fun({Live16, Args, Expected}) ->
            ok = typed_loop(?ITERATIONS, Live16, Args, Expected)
        end,
        [
            {fun typed_add/16, fun small_integers/1, fun(A, B, _) -> A + B end},
            {fun typed_div/16, fun small_integers/1, fun(A, B, _) -> A div B end},
            {fun typed_byte_size/16, fun binary/1, fun(A, _, _) -> byte_size(A) end}
        ]
    ).

loop(0, _Live3, _Live18, _Args, _Expected) ->
    ok;
loop(I, Live3, Live18, Args, Expected) ->
    {A, B, C} = Args(I),
    garbage(I rem 23),
    Result3 = Live3(A, B, C),
    %% Reuse the memory of the previous heap: what was not a root is lost
    garbage(300),
    true = Result3 =:= {Expected(A, B, C), A, B, C},
    {A, B, C} = Args(I),
    X15 = {live, [I]},
    garbage(I rem 23),
    Result18 = Live18(A, B, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, X15, C, A),
    garbage(300),
    true = Result18 =:= {Expected(A, B, C), A, B, C, X15},
    {A, B, C} = Args(I),
    loop(I - 1, Live3, Live18, Args, Expected).

typed_loop(0, _Live16, _Args, _Expected) ->
    ok;
typed_loop(I, Live16, Args, Expected) ->
    {A, B, C} = Args(I),
    garbage(I rem 23),
    Result = Live16(A, B, C, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15),
    garbage(300),
    true = Result =:= {Expected(A, B, C), A, B, C, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15},
    {A, B, C} = Args(I),
    typed_loop(I - 1, Live16, Args, Expected).

%% The compiler knows the types of the operands from the guards. As all 16 arguments
%% are still needed after the operation, its result is written to x16.
typed_add(A, B, C, X3, X4, X5, X6, X7, X8, X9, X10, X11, X12, X13, X14, X15) when
    is_integer(A), -1000 =< A, A =< 1000, is_integer(B), -1000 =< B, B =< 1000
->
    R = A + B,
    {R, A, B, C, X3, X4, X5, X6, X7, X8, X9, X10, X11, X12, X13, X14, X15}.

typed_div(A, B, C, X3, X4, X5, X6, X7, X8, X9, X10, X11, X12, X13, X14, X15) when
    is_integer(A), -1000 =< A, A =< 1000, is_integer(B), -1000 =< B, B =< 1000
->
    R = A div B,
    {R, A, B, C, X3, X4, X5, X6, X7, X8, X9, X10, X11, X12, X13, X14, X15}.

typed_byte_size(A, B, C, X3, X4, X5, X6, X7, X8, X9, X10, X11, X12, X13, X14, X15) when
    is_binary(A)
->
    R = byte_size(A),
    {R, A, B, C, X3, X4, X5, X6, X7, X8, X9, X10, X11, X12, X13, X14, X15}.

%% Small integers as well as others that do not fit in a term
integers(I) -> {integer(I), integer(I + 1), {c, I}}.

integer(I) when I rem 3 =:= 0 -> I + 7;
integer(I) when I rem 3 =:= 1 -> -(1 bsl 62) - I;
integer(I) -> (1 bsl 70) + I.

small_integers(I) -> {I - 10, I + 1, {c, I}}.

map(I) ->
    {maps:from_list([{a, {I}}, {b, [I]} | [{K, K} || K <- lists:seq(1, I)]]), {b, I}, {c, I}}.

%% ctx is the atom that replaces the match context in the result
binary(I) -> {list_to_binary([100 + I | lists:seq(1, 9 + I)]), ctx, {c, I}}.

binary_and_part(I) ->
    {Bin, _, _} = binary(I),
    {Bin, 1, 5}.

float_binary(I) -> {<<(id(I) * 1.5):64/float, 1, 2, 3>>, ctx, {c, I}}.

utf8_binary(I) -> {<<(1000 + id(I))/utf8, 1, 2, 3>>, ctx, {c, I}}.

whole(A, _, _) -> A.

tail(<<_, Tail/binary>>, _, _) -> Tail.

integer(<<Integer:64, _/binary>>, _, _) -> Integer.

float(<<Float:64/float, _/binary>>, _, _) -> Float.

prefix(<<Prefix:5/binary, _/binary>>, _, _) -> Prefix.

utf8(<<Char/utf8, _/binary>>, _, _) -> Char.

id(X) -> X.

each(_Fun, []) ->
    ok;
each(Fun, [H | T]) ->
    Fun(H),
    each(Fun, T).

garbage(0) -> [];
garbage(N) -> [N | garbage(N - 1)].
