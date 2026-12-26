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
%% A receive that raises an error is over: the next one looks at all messages,
%% and does not depend on its timeout.
-module(test_receive_after_error).

-export([start/0, receive_after/1, wait_large/3, tag/1]).

%% In words: a list and a message do not fit both.
-define(MAX_HEAP_SIZE, 1000).

start() ->
    Bad = [bad, -1, 1.5, [], self()],
    ok = foreach(fun without_message/1, Bad),
    ok = foreach(fun with_messages/1, Bad),
    ok = foreach(fun with_boxed_messages/1, Bad),
    ok = foreach(fun in_receive/1, Bad),
    ok = process_exits(),
    ok =
        case erlang:system_info(machine) of
            "BEAM" -> ok;
            _ -> signal_errors(10)
        end,
    0.

without_message(Bad) ->
    caught = receive_after(Bad),
    timeout = receive_after(1),
    self() ! never,
    ok = receive_after(infinity).

%% Messages that the receive skipped are not lost.
with_messages(Bad) ->
    self() ! a,
    self() ! b,
    caught = receive_after(Bad),
    a = next(),
    caught = receive_after(Bad),
    b = next(),
    none = next(),
    ok.

with_boxed_messages(Bad) ->
    self() ! {a, [Bad]},
    self() ! {b, [Bad]},
    caught = receive_after(Bad),
    caught = receive_after(Bad),
    timeout = receive_after(1),
    {a, [Bad]} = next(),
    caught = receive_after(Bad),
    self() ! never,
    ok = receive_after(infinity),
    {b, [Bad]} = next(),
    none = next(),
    ok.

%% The error is raised by a receive in the clause of another one.
in_receive(Bad) ->
    self() ! a,
    self() ! {nested, Bad},
    self() ! b,
    {Bad, caught} =
        receive
            {nested, T} -> {T, receive_after(T)}
        end,
    a = next(),
    b = next(),
    none = next(),
    ok.

%% The error is not caught.
process_exits() ->
    {Pid, Monitor} = spawn_opt(
        fun() ->
            self() ! a,
            self() ! {b, [c]},
            receive
                never -> ok
            after tag(bad) -> ok
            end
        end,
        [monitor]
    ),
    receive
        {'DOWN', Monitor, process, Pid, {timeout_value, _}} -> ok
    end.

%% The error is raised by a signal, while the process waits with a timeout: it
%% has no memory to collect garbage. BEAM kills such a process.
signal_errors(0) ->
    ok;
signal_errors(N) ->
    Self = self(),
    Pid = spawn_opt(
        fun() -> ?MODULE:wait_large(Self, 60000, lists:seq(1, 350)) end,
        [{max_heap_size, ?MAX_HEAP_SIZE}]
    ),
    Pid ! {skipped, N},
    Pid ! {large, lists:seq(1, 180)},
    ok = wait_for(ready),
    ok = sleep(5),
    true = erlang:garbage_collect(Pid),
    ok = wait_for(caught),
    ok = sleep(5),
    Pid ! go,
    ok = wait_for(done),
    exit(Pid, kill),
    signal_errors(N - 1).

wait_for(Message) ->
    receive
        Message -> ok;
        Other -> {error, Other}
    after 10000 -> timeout
    end.

wait_large(Parent, Timeout, Live) ->
    receive
        {large, Large} ->
            Parent ! ready,
            try
                receive
                    never -> tag([Live | Large])
                after Timeout -> tag([Live | Large])
                end
            catch
                error:out_of_memory ->
                    %% There is no memory yet, so this does not need any,
                    %% nor calls a function.
                    Parent ! caught,
                    receive
                        go -> ok
                    end,
                    receive
                        never -> ok
                    after 1 -> ok
                    end,
                    receive
                        {skipped, _} -> Parent ! done
                    after 0 -> Parent ! skipped_message_lost
                    end,
                    %% The parent kills this process
                    receive
                        never -> ok
                    end
            end
    end.

sleep(Timeout) ->
    receive
    after Timeout -> ok
    end.

receive_after(Timeout) ->
    try
        receive
            never -> ok
        after Timeout -> timeout
        end
    catch
        error:timeout_value -> caught
    end.

next() ->
    receive
        Message -> Message
    after 0 -> none
    end.

tag(X) -> X.

foreach(_Fun, []) ->
    ok;
foreach(Fun, [H | T]) ->
    ok = Fun(H),
    foreach(Fun, T).
