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

-export([start/0, yields/5, receives/5, traps/3, waits/2, leader_loop/2, id/1]).

-define(SIGNALS, 50).

%% The process that gets the signals is busy while they are sent, for this number of
%% rounds at most. It then waits for the sender, that may hardly run as long as
%% this process is busy: valgrind runs one thread at a time and may not be fair.
%% Without valgrind, this is at least twice the number of rounds that it takes.
-define(MAX_YIELDS, 2000).
-define(MAX_TRAPS, 1500).
-define(MAX_RECEIVES, 150).

start() ->
    foreach(
        fun(Signal) ->
            ok = with_signals(Signal, fun(Sender) ->
                yields(100, [], make_list(200, []), Sender, ?MAX_YIELDS)
            end),
            ok = with_signals(Signal, fun(Sender) ->
                traps(make_list(50, []), Sender, ?MAX_TRAPS)
            end),
            ok = with_signals(Signal, fun(Sender) -> receives_all(Sender) end)
        end,
        [fun(Pid) -> erlang:garbage_collect(Pid) end, fun set_group_leader/1]
    ),
    ok = test_waiting(),
    ok = test_running_then_waiting(),
    ok = test_group_leader(0),
    ok = test_group_leader(10000),
    0.

%% Run Fun in a process, that goes on until another one has sent it signals. There is
%% no limit in time: it would depend on how the threads are scheduled.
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
    erlang:group_leader(external_pid(5), Pid).

%% <8387.Id.0>, of a node that does not exist. It is not an immediate term.
external_pid(Id) ->
    Node = <<"test_garbage_collect@nohost">>,
    binary_to_term(<<131, 88, 119, (byte_size(Node)), Node/binary, Id:32, 0:32, 1:32>>).

%% Tell if signals may still come. When there are no rounds left, wait until they were
%% all sent.
is_sending(Sender, 0) ->
    Monitor = monitor(process, Sender),
    receive
        {'DOWN', Monitor, process, Sender, _Reason} -> false
    end;
is_sending(Sender, _Rounds) ->
    erlang:is_process_alive(Sender).

%% The lists are only in x registers when this process yields.
yields(0, Short, Long, Sender, Rounds) ->
    ok = check(Short, 100),
    case is_sending(Sender, Rounds) of
        true -> ?MODULE:yields(100, [], Long, Sender, Rounds - 1);
        false -> check(Long, 200)
    end;
yields(N, Short, Long, Sender, Rounds) ->
    ?MODULE:yields(N - 1, [{N, {N}} | Short], Long, Sender, Rounds).

%% The answer to a function that traps is not lost if a signal follows it.
traps(Long, Sender, Rounds) ->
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
    case is_sending(Sender, Rounds) of
        true -> ?MODULE:traps(Long, Sender, Rounds - 1);
        false -> check(Long, 50)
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
    Result = ?MODULE:receives(Producer, Sender, Bin, make_list(20, []), ?MAX_RECEIVES),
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

receives(Producer, Sender, Bin, Long, Rounds) ->
    Producer ! next,
    {N, Answer} = receive_one(Bin),
    ok = check_answer(Answer, N, 1),
    case is_sending(Sender, Rounds) of
        true -> ?MODULE:receives(Producer, Sender, Bin, Long, Rounds - 1);
        false -> check(Long, 20)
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

%% The group leader is the one that was set last, before and after collections of
%% the process. The process waits, or runs for Spin calls between two receives.
test_group_leader(Spin) ->
    {Pid, Monitor} = spawn_opt(?MODULE, leader_loop, [Spin, make_list(50, [])], [monitor]),
    ok = foreach(
        fun({N, _}) ->
            Leader = external_pid(N),
            true = erlang:group_leader(external_pid(N + 1000), Pid),
            true = N rem 3 =/= 0 orelse erlang:garbage_collect(Pid),
            true = erlang:group_leader(Leader, Pid),
            true = N rem 2 =/= 0 orelse erlang:garbage_collect(Pid),
            Pid ! {self(), Leader},
            receive
                {Pid, Result} -> Result;
                {'DOWN', Monitor, process, Pid, Reason} -> {died, Reason}
            end
        end,
        make_list(30, [])
    ),
    Pid ! stop,
    receive
        {'DOWN', Monitor, process, Pid, normal} -> ok
    end.

leader_loop(Spin, Long) ->
    ok = spin(Spin),
    Timeout =
        case Spin of
            0 -> infinity;
            _ -> 0
        end,
    receive
        {Pid, Leader} ->
            Leader = group_leader(),
            true = erlang:garbage_collect(),
            %% Write to the memory that was freed
            ok = check(make_list(1000, []), 1000),
            Leader = group_leader(),
            Pid ! {self(), check(Long, 50)},
            ?MODULE:leader_loop(Spin, Long);
        stop ->
            check(Long, 50)
    after Timeout -> ?MODULE:leader_loop(Spin, Long)
    end.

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
    ok = check(make_list(3000, []), 3000),
    Parent ! {self(), runs},
    ok = spin(Loops),
    Parent ! {self(), ready},
    receive
        {Parent, stop} -> Parent ! {self(), check(Long, 20)}
    end.

spin(0) -> ok;
spin(N) -> spin(N - 1).

make_list(0, Acc) -> Acc;
make_list(N, Acc) -> make_list(N - 1, [{N, {id(N)}} | Acc]).

%% Check every element, and that none is missing: a list that became empty is not
%% the one that the process had.
check(List, Length) -> check(List, 1, Length).

check([], N, Length) when N =:= Length + 1 -> ok;
check([{N, {N}} | Tail], N, Length) -> check(Tail, N + 1, Length);
check(_Other, N, Length) -> {error, N, Length}.

foreach(_Fun, []) ->
    ok;
foreach(Fun, [Head | Tail]) ->
    ok = Fun(Head),
    foreach(Fun, Tail).

id(X) -> X.
