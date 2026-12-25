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

%% @doc Processes that receive messages in a loop and allocate nothing else
%% must not keep the messages they are done with.
%%
%% A received message is attached to the heap of the process as a fragment, that
%% is merged into the heap later. These loops never return from a function nor
%% build a term, which are other occasions to merge fragments. For the same
%% reason, they only reply with atoms and integers.
%%
%% The size of a loop is asked for by the process that feeds it, once the loop
%% has replied that it handled every message, so it does not depend on timing.
-module(test_receive_loop_heap).

-export([start/0]).

-define(ROUNDS, 100).
-define(MESSAGES_PER_ROUND, 20).

%% In words. The 2000 messages of a loop take 100 words each.
-define(MAX_HEAP_SIZE, 20000).

start() ->
    ok = for_each(fun test_strategy/1, strategies()),
    0.

strategies() ->
    case erlang:system_info(machine) of
        "BEAM" ->
            [[]];
        _ ->
            [
                [{atomvm_heap_growth, bounded_free}],
                [{atomvm_heap_growth, minimum}],
                [{atomvm_heap_growth, fibonacci}]
            ]
    end.

test_strategy(Opts) ->
    Payload = make_list(50, []),
    Message = {m, Payload},
    ok = test_loop(fun() -> loop(0) end, Opts, [], Message, 2000),
    ok = test_loop(fun() -> loop(0) end, Opts, [], {m, 1}, 2000),
    %% A message that is never matched stays first in the mailbox.
    ok = test_loop(fun() -> loop(0) end, Opts, [unexpected], Message, 2000),
    ok = test_loop(fun() -> poll_loop(0) end, Opts, [], Message, 2000),
    %% Terms the loop still uses are on its heap, or in the last message.
    ok = test_loop(
        fun() -> state_loop(0, {make_list(50, []), Payload}) end, Opts, [], Message, 2000
    ),
    ok = test_loop(fun() -> last_loop(0, []) end, Opts, [], Message, 50),
    ok = test_large_message(Opts, Payload).

test_loop(Fun, Opts, FirstMessages, Message, Expected) ->
    {Pid, Ref} = spawn_opt(Fun, [monitor | Opts]),
    ok = for_each(fun(M) -> Pid ! M end, FirstMessages),
    Max = feed(Pid, Message, ?ROUNDS, 0),
    ok = check_size(Max),
    Expected = sync(Pid, result),
    ok = stop(Pid, Ref).

%% The heap must not be left sized for a large message either.
test_large_message(Opts, Payload) ->
    {Pid, Ref} = spawn_opt(fun() -> loop(0) end, [monitor | Opts]),
    Pid ! {m, make_list(10000, [])},
    1 = sync(Pid, result),
    Pid ! {m, Payload},
    2 = sync(Pid, result),
    ok = check_size(total_heap_size(Pid)),
    ok = stop(Pid, Ref).

feed(_Pid, _Message, 0, Max) ->
    Max;
feed(Pid, Message, Rounds, Max) ->
    ok = send(Pid, Message, ?MESSAGES_PER_ROUND),
    ok = sync(Pid, sync),
    Size = total_heap_size(Pid),
    NewMax =
        if
            Size > Max -> Size;
            true -> Max
        end,
    feed(Pid, Message, Rounds - 1, NewMax).

send(_Pid, _Message, 0) ->
    ok;
send(Pid, Message, N) ->
    Pid ! Message,
    send(Pid, Message, N - 1).

sync(Pid, Request) ->
    Pid ! {Request, self()},
    receive
        {'DOWN', _Ref, process, Pid, Reason} -> {down, Reason};
        Reply -> Reply
    end.

total_heap_size(Pid) ->
    {total_heap_size, Size} = process_info(Pid, total_heap_size),
    Size.

check_size(Size) when Size =< ?MAX_HEAP_SIZE -> ok;
check_size(Size) -> {heap_too_large, Size}.

stop(Pid, Ref) ->
    Pid ! stop,
    receive
        {'DOWN', Ref, process, Pid, normal} -> ok
    end.

loop(N) ->
    receive
        {m, _} ->
            loop(N + 1);
        {sync, From} ->
            From ! ok,
            loop(N);
        {result, From} ->
            From ! N,
            loop(N);
        stop ->
            ok
    end.

%% Receives with and without match clauses that time out.
poll_loop(N) ->
    receive
        {unexpected, _} -> ok
    after 0 -> ok
    end,
    receive
    after 0 -> ok
    end,
    receive
        {m, _} ->
            poll_loop(N + 1);
        {sync, From} ->
            From ! ok,
            poll_loop(N);
        {result, From} ->
            From ! N,
            poll_loop(N);
        stop ->
            ok
    end.

state_loop(N, {List, Other} = State) ->
    receive
        {m, _} ->
            state_loop(N + 1, State);
        {sync, From} ->
            From ! ok,
            state_loop(N, State);
        {result, From} when List =:= Other ->
            From ! N,
            state_loop(N, State);
        stop ->
            ok
    end.

last_loop(N, Last) ->
    receive
        {m, List} ->
            last_loop(N + 1, List);
        {sync, From} ->
            From ! ok,
            last_loop(N, Last);
        {result, From} ->
            From ! length(Last),
            last_loop(N, Last);
        stop ->
            ok
    end.

make_list(0, Acc) -> Acc;
make_list(N, Acc) -> make_list(N - 1, [N | Acc]).

for_each(_Fun, []) ->
    ok;
for_each(Fun, [H | T]) ->
    Fun(H),
    for_each(Fun, T).
