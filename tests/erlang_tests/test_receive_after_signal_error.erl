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

%% A receive is over when a signal that it processes raises an error. The next
%% receive looks at all messages, and has its own timeout.
%%
%% The error is out_of_memory: another process asks one that waits, and that
%% exceeds max_heap_size with a message that was not merged into its heap yet, to
%% collect garbage.
-module(test_receive_after_signal_error).

-export([start/0, wait/4, id/1]).

%% In words: a list and a message do not fit both.
-define(MAX_HEAP_SIZE, 1000).

start() ->
    case erlang:system_info(machine) of
        "BEAM" ->
            %% Processes are killed when they exceed max_heap_size
            0;
        _ ->
            ok = loop(5, skipped, 60000),
            ok = loop(5, skipped, infinity),
            ok = loop(5, timeout, 60000),
            ok = loop(5, timeout, infinity),
            ok = loop(5, other_wait, 60000),
            ok = loop(5, other_wait, infinity),
            0
    end.

loop(0, _Next, _Timeout) ->
    ok;
loop(N, Next, Timeout) ->
    Self = self(),
    Pid = spawn_opt(
        fun() -> ?MODULE:wait(Self, Next, Timeout, seq(1, 350)) end,
        [{max_heap_size, ?MAX_HEAP_SIZE}]
    ),
    Pid ! skipped,
    Pid ! {large, seq(1, 180)},
    ok = wait_for(ready),
    %% The signal is for a process that waits
    ok = sleep(5),
    true = erlang:garbage_collect(Pid),
    ok = wait_for(caught),
    ok = sleep(5),
    Pid ! go,
    ok = wait_for(done),
    loop(N - 1, Next, Timeout).

wait_for(Message) ->
    receive
        Message -> ok;
        Other -> {error, Other}
    after 10000 -> timeout
    end.

wait(Parent, Next, Timeout, Live) ->
    receive
        {large, Large} ->
            Parent ! ready,
            try
                receive
                    never -> ?MODULE:id([Live | Large])
                after Timeout -> ?MODULE:id([Live | Large])
                end
            catch
                error:out_of_memory ->
                    %% There is no memory yet, so this does not need any, nor
                    %% calls a function.
                    Parent ! caught,
                    case Next of
                        skipped ->
                            receive
                                skipped -> Parent ! done
                            after 0 -> Parent ! message_lost
                            end;
                        timeout ->
                            receive
                                never -> ok
                            after 1 -> Parent ! done
                            end;
                        other_wait ->
                            receive
                                go -> Parent ! done
                            end
                    end,
                    %% This process stays until the end of the test
                    receive
                        never -> ok
                    end
            end
    end.

sleep(Timeout) ->
    receive
    after Timeout -> ok
    end.

seq(N, Max) when N > Max ->
    [];
seq(N, Max) ->
    [N | seq(N + 1, Max)].

id(X) ->
    X.
