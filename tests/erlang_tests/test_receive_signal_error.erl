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

%% An error that is raised by a signal that a receive processes has to be caught.
%%
%% The error is out_of_memory: a process exceeds max_heap_size with a message
%% that was not merged into its heap yet, and another process asks it to collect
%% garbage. The signal only gets to the receive if it is sent while the process
%% runs, so this requires several schedulers. With a single one, the scheduler
%% processes the signal, and the error has to be caught as well.
%%
%% Another process can also change the group leader of this one, but this never
%% raises an error here, whatever the memory it has.
-module(test_receive_signal_error).

-export([start/0, id/1]).

-define(MAX_HEAP_SIZE, 1000).

start() ->
    case erlang:system_info(machine) of
        "BEAM" ->
            %% Processes are killed when they exceed max_heap_size
            0;
        _ ->
            Bin = binary:copy(<<"abcdefgh">>, 1 bsl 19),
            Copy = binary:copy(<<"abcdefghabcdefgh">>, 1 bsl 18),
            ok = loop(10, gc, caught, Bin, Copy),
            ok = loop(10, group_leader, received, Bin, Copy),
            0
    end.

loop(0, _Signal, _Expected, _Bin, _Copy) ->
    ok;
loop(N, Signal, Expected, Bin, Copy) ->
    Parent = self(),
    Pid = spawn_opt(fun() -> receiver(Parent, Bin, Copy) end, [{max_heap_size, ?MAX_HEAP_SIZE}]),
    {Sender, Ref} = spawn_opt(fun() -> sender(Signal, Pid) end, [monitor]),
    Pid ! {large, Sender, seq(1, 180)},
    ok =
        receive
            Expected -> ok;
            caught -> unexpected_error;
            received -> error_lost
        after 10000 -> timeout
        end,
    receive
        {'DOWN', Ref, process, Sender, normal} -> ok
    end,
    exit(Pid, kill),
    loop(N - 1, Signal, Expected, Bin, Copy).

sender(Signal, Pid) ->
    receive
        go -> ok
    end,
    true =
        case Signal of
            gc -> erlang:garbage_collect(Pid);
            group_leader -> erlang:group_leader(self(), Pid)
        end,
    Pid ! done,
    ok.

receiver(Parent, Bin, Copy) ->
    Live = seq(1, 350),
    try
        receive_large(Parent, Bin, Copy)
    catch
        error:out_of_memory -> Parent ! caught
    end,
    %% The parent kills this process
    receive
        never -> ?MODULE:id(Live)
    end.

receive_large(Parent, Bin, Copy) ->
    receive
        {large, Sender, Large} ->
            Sender ! go,
            busy(10, Bin, Copy),
            receive
                done -> Parent ! received
            end,
            receive
                never -> ?MODULE:id(Large)
            end
    end.

%% Run while the signal is sent. This must not allocate memory nor call a nif, or
%% the message would be merged into the heap here.
busy(0, _Bin, _Copy) ->
    ok;
busy(N, Bin, Copy) when Bin =:= Copy ->
    busy(N - 1, Bin, Copy).

seq(N, Max) when N > Max ->
    [];
seq(N, Max) ->
    [N | seq(N + 1, Max)].

id(X) ->
    X.
