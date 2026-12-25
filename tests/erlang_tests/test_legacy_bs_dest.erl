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

%% bs_init_bits and bs_append with an extended register that is not live as their
%% destination (see test_legacy_bs_dest_asm, and test_extended_dest for the other
%% instructions).
-module(test_legacy_bs_dest).

-export([start/0]).

-define(ITERATIONS, 60).

-define(ASM, test_legacy_bs_dest_asm).

start() ->
    {Pid, Ref} = spawn_opt(fun() -> loop(?ITERATIONS) end, [monitor, {min_heap_size, 100}]),
    receive
        {'DOWN', Ref, process, Pid, normal} -> 0;
        {'DOWN', Ref, process, Pid, Reason} -> {error, Reason}
    end.

loop(0) ->
    ok;
loop(I) ->
    Bin = list_to_binary([I, 2, 3]),
    Term = {live, [I]},
    Init = list_to_binary([0, 0, 0, 0, I]),
    Append = list_to_binary([I, 2, 3, 0, 0, 0, 0, I]),
    ok = check(fun ?ASM:init/3, Init, I, Bin, Term),
    ok = check(fun ?ASM:append/3, Append, I, Bin, Term),
    loop(I - 1).

check(Fun, Expected, I, Bin, Term) ->
    garbage(I rem 23),
    Result = Fun(I, Bin, Term),
    garbage(300),
    true = Result =:= {Expected, I, Bin, Term},
    ok.

garbage(0) -> [];
garbage(N) -> [N | garbage(N - 1)].
