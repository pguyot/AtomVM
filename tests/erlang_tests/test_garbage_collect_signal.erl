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

%% A process can ask another one to collect garbage, or change its group leader,
%% at any time. The other one processes these signals where its registers may be
%% live, and cannot lose the terms they have.
-module(test_garbage_collect_signal).

-export([start/0, yields/4, receives/4, traps/2, waits/2, id/1]).

-define(SIGNALS, 200).

start() ->
    foreach(
        fun(Signal) ->
            ok = with_signals(Signal, fun(Sender) ->
                yields(100, [], make_list(200, []), Sender)
            end),
            ok = with_signals(Signal, fun(Sender) -> traps(make_list(50, []), Sender) end),
            ok = with_signals(Signal, fun(Sender) -> receives_all(Sender) end)
        end,
        [fun(Pid) -> erlang:garbage_collect(Pid) end, fun set_group_leader/1]
    ),
    ok = test_waiting(),
    ok = test_running_then_waiting(),
    0.

%% Run Fun in a process, that goes on until another one has sent it signals.
with_signals(Signal, Fun) ->
    Parent = self(),
    {Pid, Monitor} = spawn_opt(
        fun() ->
            Self = self(),
            Sender = spawn_opt(fun() -> send_signals(Signal, Self, ?SIGNALS, 0) end, []),
            Parent ! {self(), Fun(Sender)}
        end,
        [monitor]
    ),
    receive
        {Pid, Result} ->
            receive
                {'DOWN', Monitor, process, Pid, normal} -> Result
            end;
        {'DOWN', Monitor, process, Pid, Reason} ->
            {died, Reason}
    end.

%% Leave time to the process between two signals.
send_signals(_Signal, _Pid, 0, _) ->
    ok;
send_signals(Signal, Pid, Count, 0) ->
    Signal(Pid),
    send_signals(Signal, Pid, Count - 1, 2000);
send_signals(Signal, Pid, Count, N) ->
    send_signals(Signal, Pid, Count, N - 1).

set_group_leader(Pid) ->
    erlang:group_leader(external_pid(), Pid).

%% <8387.5.0>, of a node that does not exist. It is not an immediate term.
external_pid() ->
    Node = <<"test_garbage_collect@nohost">>,
    binary_to_term(<<131, 88, 119, (byte_size(Node)), Node/binary, 5:32, 0:32, 1:32>>).

%% The lists are only in x registers when this process yields.
yields(0, Short, Long, Sender) ->
    ok = check(Short, 1),
    case erlang:is_process_alive(Sender) of
        true -> ?MODULE:yields(100, [], Long, Sender);
        false -> check(Long, 1)
    end;
yields(N, Short, Long, Sender) ->
    ?MODULE:yields(N - 1, [{N, {N}} | Short], Long, Sender).

%% The answer to a function that traps is not lost if a signal follows it.
traps(Long, Sender) ->
    Pid = spawn_opt(
        fun() ->
            receive
                stop -> ok
            end
        end,
        []
    ),
    [{memory, Memory}, {message_queue_len, 0}, {total_heap_size, HeapSize}] =
        erlang:process_info(Pid, [memory, message_queue_len, total_heap_size]),
    true = is_integer(Memory) andalso is_integer(HeapSize),
    Pid ! stop,
    case erlang:is_process_alive(Sender) of
        true -> ?MODULE:traps(Long, Sender);
        false -> check(Long, 1)
    end.

%% Signals that arrive when the clause compares binaries are processed when the
%% message is removed. The heap that the answer needs was reserved just before.
receives_all(Sender) ->
    Self = self(),
    Bin = binary:copy(<<"abcdefgh">>, 1 bsl 17),
    Copy = binary:copy(<<"abcdefghabcdefgh">>, 1 bsl 16),
    Producer = spawn_opt(fun() -> send_messages(Self, Copy, 1) end, []),
    %% There is always a message in the mailbox
    Producer ! next,
    Result = ?MODULE:receives(Producer, Sender, Bin, make_list(20, [])),
    Producer ! stop,
    Result.

send_messages(Pid, Copy, N) ->
    receive
        next ->
            Pid ! {message, N, Copy},
            send_messages(Pid, Copy, N + 1);
        stop ->
            ok
    end.

receives(Producer, Sender, Bin, Long) ->
    Producer ! next,
    {N, Answer} = receive_one(Bin),
    ok = check_answer(Answer, N, 1),
    case erlang:is_process_alive(Sender) of
        true -> ?MODULE:receives(Producer, Sender, Bin, Long);
        false -> check(Long, 1)
    end.

-define(TUPLES(I),
    {N, I},
    {N, I + 1},
    {N, I + 2},
    {N, I + 3},
    {N, I + 4},
    {N, I + 5},
    {N, I + 6},
    {N, I + 7},
    {N, I + 8},
    {N, I + 9}
).

receive_one(Bin) ->
    receive
        {message, N, Copy} when Copy =:= Bin ->
            {N, [
                ?TUPLES(1),
                ?TUPLES(11),
                ?TUPLES(21),
                ?TUPLES(31),
                ?TUPLES(41),
                ?TUPLES(51),
                ?TUPLES(61),
                ?TUPLES(71),
                ?TUPLES(81),
                ?TUPLES(91)
            ]}
    end.

check_answer([], _N, 101) -> ok;
check_answer([{N, I} | Tail], N, I) -> check_answer(Tail, N, I + 1).

%% A process that waits collects at once: signals are processed in order.
test_waiting() ->
    Pid = spawn_opt(?MODULE, waits, [self(), 0], []),
    receive
        {Pid, runs} -> ok
    end,
    {total_heap_size, Before} = heap_size_when_waiting(Pid),
    true = Before > 3000,
    true = erlang:garbage_collect(Pid),
    {total_heap_size, After} = erlang:process_info(Pid, total_heap_size),
    true = After < 1000,
    stop_waiting(Pid).

%% A process that runs collects when it waits, at the latest.
test_running_then_waiting() ->
    Pid = spawn_opt(?MODULE, waits, [self(), 1000000], []),
    receive
        {Pid, runs} -> ok
    end,
    true = erlang:garbage_collect(Pid),
    {total_heap_size, After} = heap_size_when_waiting(Pid),
    true = After < 1000,
    stop_waiting(Pid).

heap_size_when_waiting(Pid) ->
    receive
        {Pid, ready} -> ok
    end,
    receive
    after 100 -> ok
    end,
    erlang:process_info(Pid, total_heap_size).

stop_waiting(Pid) ->
    Pid ! {self(), stop},
    receive
        {Pid, Result} -> Result
    end.

waits(Parent, Loops) ->
    Long = make_list(20, []),
    ok = check(make_list(3000, []), 1),
    Parent ! {self(), runs},
    ok = spin(Loops),
    Parent ! {self(), ready},
    receive
        {Parent, stop} -> Parent ! {self(), check(Long, 1)}
    end.

spin(0) -> ok;
spin(N) -> spin(N - 1).

make_list(0, Acc) -> Acc;
make_list(N, Acc) -> make_list(N - 1, [{N, {id(N)}} | Acc]).

check([], _) -> ok;
check([{N, {N}} | Tail], N) -> check(Tail, N + 1);
check(_Other, N) -> {error, N}.

foreach(_Fun, []) ->
    ok;
foreach(Fun, [Head | Tail]) ->
    Fun(Head),
    foreach(Fun, Tail).

id(X) -> X.
