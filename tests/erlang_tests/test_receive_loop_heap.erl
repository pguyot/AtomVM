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

%% In words. The 2000 messages of a loop take 100 or 1000 words each.
-define(MAX_HEAP_SIZE, 20000).

%% Largest heaps of the loops, in words, with bounded_free or minimum, with
%% fibonacci, and for BEAM, a tenth of what the loop receives.
%%
%% With bounded_free and minimum, messages are not copied to the heap when a
%% receive looks at them, as the heap would be larger: up to 1045 words for a
%% loop that keeps nothing and receives messages of 1000 words, 2292 with a state
%% of 200 words and 3015 if it keeps the last message, instead of 42, 1289 and
%% 2082.
%%
%% With fibonacci, they are copied if there is room. The heap is larger but
%% bounded: 4185 words with messages of 100 words, and 28690 with messages of
%% 1000 words. The next sizes of this strategy are 6772 and 46420.
-define(MAX_SIZES, {500, 5000, 20000}).
-define(MAX_SIZES_STATE, {1000, 5000, 20000}).
-define(MAX_SIZES_LARGE, {500, 40000, 200000}).
-define(MAX_SIZES_LARGE_STATE, {1700, 40000, 200000}).
-define(MAX_SIZES_LARGE_LAST, {2500, 40000, 200000}).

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
    ok = test_loop(fun() -> loop(0) end, Opts, [], Message, 2000, ?MAX_SIZES),
    ok = test_loop(fun() -> loop(0) end, Opts, [], {m, 1}, 2000, ?MAX_SIZES),
    %% A message that is never matched stays first in the mailbox.
    ok = test_loop(fun() -> loop(0) end, Opts, [unexpected], Message, 2000, ?MAX_SIZES),
    ok = test_loop(fun() -> poll_loop(0) end, Opts, [], Message, 2000, ?MAX_SIZES),
    %% Terms the loop still uses are on its heap, or in the last message.
    StateLoop = fun() -> state_loop(0, {make_list(50, []), Payload}) end,
    ok = test_loop(StateLoop, Opts, [], Message, 2000, ?MAX_SIZES_STATE),
    ok = test_loop(fun() -> last_loop(0, []) end, Opts, [], Message, 50, ?MAX_SIZES_STATE),
    Large = {m, make_list(500, [])},
    ok = test_loop(fun() -> loop(0) end, Opts, [], Large, 2000, ?MAX_SIZES_LARGE),
    ok = test_loop(StateLoop, Opts, [], Large, 2000, ?MAX_SIZES_LARGE_STATE),
    ok = test_loop(fun() -> last_loop(0, []) end, Opts, [], Large, 500, ?MAX_SIZES_LARGE_LAST),
    ok = test_large_message(Opts, Payload).

test_loop(Fun, Opts, FirstMessages, Message, Expected, MaxSizes) ->
    {Pid, Ref} = spawn_opt(Fun, [monitor | Opts]),
    ok = for_each(fun(M) -> Pid ! M end, FirstMessages),
    Max = feed(Pid, Message, ?ROUNDS, 0),
    ok = check_loop_size(Opts, MaxSizes, Max),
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

check_loop_size([], {_, _, MaxSize}, Size) when Size =< MaxSize ->
    ok;
check_loop_size([{atomvm_heap_growth, fibonacci}], {_, MaxSize, _}, Size) when Size =< MaxSize ->
    ok;
check_loop_size([{atomvm_heap_growth, Strategy}], {MaxSize, _, _}, Size) when
    Strategy =/= fibonacci, Size =< MaxSize
->
    ok;
check_loop_size(Opts, _MaxSizes, Size) ->
    {loop_heap_too_large, Opts, Size}.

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
