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

%% Stack frames of up to 1023 y registers: native code may not be able to add their
%% size to the stack pointer with one instruction.
-module(test_large_frames).

-export([start/0, check/2, next/0]).

%% Larger frames need y64 and above, that the JIT compiler does not support on armv6m
-ifdef(AVM_JIT_TARGET_ARCH).
-if(?AVM_JIT_TARGET_ARCH =:= 'armv6m' orelse ?AVM_JIT_TARGET_ARCH =:= 'armv6m+thumb2').
-define(ONLY_63_Y_REGISTERS, true).
-endif.
-endif.

%% Every result is in a y register during the calls that follow
-define(NEXT_4, next(), next(), next(), next()).
-define(NEXT_16, ?NEXT_4, ?NEXT_4, ?NEXT_4, ?NEXT_4).
-define(NEXT_64, ?NEXT_16, ?NEXT_16, ?NEXT_16, ?NEXT_16).
-define(NEXT_256, ?NEXT_64, ?NEXT_64, ?NEXT_64, ?NEXT_64).

start() ->
    ok = count(fun last_63/0),
    ok = larger_frames(),
    0.

count(Fun) ->
    put(count, 0),
    Fun().

next() ->
    N = get(count) + 1,
    put(count, N),
    N.

%% Whether List is [1, 2, ..., N]
check(N, List) ->
    N = length(List),
    ok = check_from(1, List).

check_from(N, [N | Tail]) -> check_from(N + 1, Tail);
check_from(_N, []) -> ok.

last_63() ->
    check(64, [?NEXT_64]).

-ifdef(ONLY_63_Y_REGISTERS).
larger_frames() ->
    ok.
-else.
larger_frames() ->
    ok = check(301, count(fun frame_300/0)),
    ok = check(1024, count(fun frame_1023/0)),
    ok = count(fun last_64/0),
    ok = count(fun last_255/0),
    ok = count(fun last_256/0),
    ok = count(fun last_511/0),
    ok = count(fun last_1023/0),
    ok = count(fun ext_last_256/0),
    {1, 260} = count(fun trim_258/0),
    {1, 1024} = count(fun trim_1022/0),
    ok.

frame_300() ->
    [?NEXT_256, ?NEXT_16, ?NEXT_16, ?NEXT_4, ?NEXT_4, ?NEXT_4, next()].

frame_1023() ->
    [?NEXT_256, ?NEXT_256, ?NEXT_256, ?NEXT_256].

last_64() ->
    check(65, [?NEXT_64, next()]).

last_255() ->
    check(256, [?NEXT_256]).

last_256() ->
    check(257, [?NEXT_256, next()]).

last_511() ->
    check(512, [?NEXT_256, ?NEXT_256]).

last_1023() ->
    check(1024, [?NEXT_256, ?NEXT_256, ?NEXT_256, ?NEXT_256]).

ext_last_256() ->
    ?MODULE:check(257, [?NEXT_256, next()]).

%% Only First is needed after the list is made: the other y registers are removed
trim_258() ->
    First = next(),
    ok = check_from(2, [?NEXT_256, next(), next()]),
    {First, next()}.

trim_1022() ->
    First = next(),
    ok = check_from(2, [
        ?NEXT_256,
        ?NEXT_256,
        ?NEXT_256,
        ?NEXT_64,
        ?NEXT_64,
        ?NEXT_64,
        ?NEXT_16,
        ?NEXT_16,
        ?NEXT_16,
        ?NEXT_4,
        ?NEXT_4,
        ?NEXT_4,
        next(),
        next()
    ]),
    {First, next()}.
-endif.
