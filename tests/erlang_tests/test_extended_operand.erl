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

%% Operands in extended registers, those from x16 on, that are used again after
%% they are read (see test_extended_operand_asm)
-module(test_extended_operand).

-export([start/0]).

-define(ITERATIONS, 60).

-define(ASM, test_extended_operand_asm).

start() ->
    ok = check_swap(fun ?ASM:swap_x_ext/18, {a, [q], c, [b], r}),
    ok = check_swap(fun ?ASM:swap_ext_x/18, {a, [q], c, [b], r}),
    ok = check_swap(fun ?ASM:swap_ext_ext/18, {a, [b], c, r, [q]}),
    ok = check_swap(fun ?ASM:swap_ext_ext_reversed/18, {a, [b], c, r, [q]}),
    ok = check_swap(fun ?ASM:swap_same/18, {a, [b], c, [q], r}),
    ok = check_swap(fun ?ASM:swap_y_ext/18, {a, [b], c, [q], c, r}),
    ok = check_swap(fun ?ASM:swap_ext_y/18, {a, [b], c, [q], c, r}),
    %% With a small heap, so that the operation itself collects garbage
    {Pid, Ref} = spawn_opt(fun() -> check_get_tail(?ITERATIONS) end, [
        monitor, {min_heap_size, 100}
    ]),
    receive
        {'DOWN', Ref, process, Pid, normal} -> 0;
        {'DOWN', Ref, process, Pid, Reason} -> {error, Reason}
    end.

check_swap(Fun, Expected) ->
    Result = Fun(a, [b], c, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, [q], r),
    Expected = changed(Result),
    ok.

%% The registers that a function may change, after checking the others
changed({X0, X1, X2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, X16, X17}) ->
    {X0, X1, X2, X16, X17};
changed({X0, X1, X2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, X16, X17, Y0}) ->
    {X0, X1, X2, X16, X17, Y0}.

check_get_tail(0) ->
    ok;
check_get_tail(I) ->
    ok = check_get_tail(fun ?ASM:get_tail/16, I),
    ok = check_get_tail(fun ?ASM:get_tail_same/16, I),
    check_get_tail(I - 1).

check_get_tail(Fun, I) ->
    Tail = lists:seq(1, 20),
    Bin = list_to_binary([I | Tail]),
    Term = {live, [I]},
    garbage(I rem 23),
    Result = Fun(Bin, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, Term),
    %% Reuse the memory of the previous heap: what was not a root is lost
    garbage(300),
    {TailBin, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, Term} = Result,
    Tail = binary_to_list(TailBin),
    ok.

garbage(0) -> [];
garbage(N) -> [N | garbage(N - 1)].
