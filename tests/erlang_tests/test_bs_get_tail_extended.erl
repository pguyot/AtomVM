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

%% bs_get_tail with its match context in x16, an extended register (see
%% test_bs_get_tail_extended_asm). The context is read again after a collection.
-module(test_bs_get_tail_extended).

-export([start/0]).

-define(ITERATIONS, 60).

start() ->
    %% With a small heap, so that the operation itself collects garbage
    {Pid, Ref} = spawn_opt(fun() -> check(?ITERATIONS) end, [
        monitor, {min_heap_size, 100}
    ]),
    receive
        {'DOWN', Ref, process, Pid, normal} -> 0;
        {'DOWN', Ref, process, Pid, Reason} -> {error, Reason}
    end.

check(0) ->
    ok;
check(I) ->
    Tail = seq(1, 20),
    Bin = list_to_binary([I | Tail]),
    Term = {live, [I]},
    garbage(I rem 23),
    Result = test_bs_get_tail_extended_asm:get_tail(Bin, Term),
    %% Reuse the memory of the previous heap: what was not a root is lost
    garbage(300),
    {TailBin, Term} = Result,
    Tail = binary_to_list(TailBin),
    check(I - 1).

seq(N, Max) when N > Max -> [];
seq(N, Max) -> [N | seq(N + 1, Max)].

garbage(0) -> [];
garbage(N) -> [N | garbage(N - 1)].
