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

-module(test_first_calls).

-export([test/0]).

test() ->
    ok = test_simultaneous_first_calls().

% The first native call of a function whose module was compiled after the import was
% resolved changes the import. Several schedulers can do it at the same time: this
% crashed the VM. With a single scheduler, or if the modules are emulated or were
% precompiled, nothing is changed at the same time and this only tests the results.
test_simultaneous_first_calls() ->
    Imports = lists:seq(1, test_first_calls_imports:count()),
    % Resolve the imports: the module of the functions has no native code yet
    ok = run_together([
        fun() -> {N, first} = test_first_calls_imports:call(N, first) end
     || N <- Imports
    ]),
    % A process that is late finds imports that were changed, which takes less time,
    % so that these processes get to the same import together
    ok = run_together([
        fun() -> [{N, P} = test_first_calls_imports:call(N, P) || N <- Imports] end
     || P <- lists:seq(1, 8)
    ]).

% Run each function in its process. They wait for a time and not for a message, as
% the first process could be done before the message to the last one is sent.
run_together(Funs) ->
    Start = erlang:monotonic_time(millisecond) + 10,
    Processes = [
        spawn_opt(
            fun() ->
                ok = wait_until(Start),
                Fun()
            end,
            [monitor]
        )
     || Fun <- Funs
    ],
    [
        receive
            {'DOWN', Monitor, process, Pid, Reason} -> normal = Reason
        end
     || {Pid, Monitor} <- Processes
    ],
    ok.

wait_until(Time) ->
    case erlang:monotonic_time(millisecond) < Time of
        true -> wait_until(Time);
        false -> ok
    end.
