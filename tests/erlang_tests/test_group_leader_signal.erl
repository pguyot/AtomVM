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

%% A process can change the group leader of another one at any time. The other one
%% gets a signal, that it processes where its registers may be live, and it cannot
%% lose the terms they have.
-module(test_group_leader_signal).

-export([start/0, yields/5, traps/3, receives/5, id/1]).

-define(SIGNALS, 50).

%% The process that gets the signals is busy while they are sent, for this number of
%% rounds at most. It then waits for the sender, that may hardly run as long as
%% this process is busy: valgrind runs one thread at a time and may not be fair.
-define(MAX_YIELDS, 100).
-define(MAX_TRAPS, 2000).
-define(MAX_RECEIVES, 300).

start() ->
    ok = test_signals(self()),
    %% This one is not an immediate term
    ok = test_signals(external_pid(1)),
    ok = test_leader(),
    0.

test_signals(Leader) ->
    ok = with_signals(Leader, fun(Sender) ->
        yields(100, [], make_list(200), Sender, ?MAX_YIELDS)
    end),
    ok = with_signals(Leader, fun(Sender) -> traps(make_list(50), Sender, ?MAX_TRAPS) end),
    ok = with_signals(Leader, fun(Sender) -> receives_all(Sender) end),
    ok.

%% Run Fun in a process, that goes on until another one has sent it signals. There is
%% no limit in time: it would depend on how the threads are scheduled.
with_signals(Leader, Fun) ->
    Parent = self(),
    {Pid, Monitor} = spawn_opt(
        fun() ->
            Self = self(),
            Sender = spawn_opt(fun() -> send_signals(Leader, Self, ?SIGNALS, 0) end, []),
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
send_signals(_Leader, _Pid, 0, _) ->
    ok;
send_signals(Leader, Pid, Count, 0) ->
    true = erlang:group_leader(Leader, Pid),
    send_signals(Leader, Pid, Count - 1, 2000);
send_signals(Leader, Pid, Count, N) ->
    send_signals(Leader, Pid, Count, N - 1).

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
    true = Short =:= make_list(100),
    case is_sending(Sender, Rounds) of
        true ->
            ?MODULE:yields(100, [], Long, Sender, Rounds - 1);
        false ->
            true = Long =:= make_list(200),
            ok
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
        true ->
            ?MODULE:traps(Long, Sender, Rounds - 1);
        false ->
            true = Long =:= make_list(50),
            ok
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
    Result = ?MODULE:receives(Producer, Sender, Bin, make_list(20), ?MAX_RECEIVES),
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
    true = Answer =:= make_answer(N, 200, []),
    case is_sending(Sender, Rounds) of
        true ->
            ?MODULE:receives(Producer, Sender, Bin, Long, Rounds - 1);
        false ->
            true = Long =:= make_list(20),
            ok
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

%% The numbers start at 101 because armv6m has the smaller ones in its instructions:
%% the code of so many of them would be too long to reach the literals before it.
receive_one(Bin) ->
    receive
        {message, N, Copy} when Copy =:= Bin ->
            {N, [
                ?TUPLES(101),
                ?TUPLES(111),
                ?TUPLES(121),
                ?TUPLES(131),
                ?TUPLES(141),
                ?TUPLES(151),
                ?TUPLES(161),
                ?TUPLES(171),
                ?TUPLES(181),
                ?TUPLES(191)
            ]}
    end.

make_answer(_N, 100, Acc) -> Acc;
make_answer(N, I, Acc) -> make_answer(N, I - 1, [{N, I} | Acc]).

%% The group leader is the one that was set last. It is not lost, nor the previous
%% one if it is still used, when the process collects garbage.
test_leader() ->
    Parent = self(),
    {Pid, Monitor} = spawn_opt(fun() -> leader(Parent, undefined, undefined) end, [monitor]),
    ok = set_leaders(Pid, 1),
    true = erlang:group_leader(Parent, Pid),
    ok = call(Pid, {is, Parent}),
    Pid ! stop,
    receive
        {'DOWN', Monitor, process, Pid, Reason} -> normal = Reason
    end,
    ok.

set_leaders(_Pid, 20) ->
    ok;
set_leaders(Pid, N) ->
    true = erlang:group_leader(external_pid(1000 + N), Pid),
    true = erlang:group_leader(external_pid(N), Pid),
    ok = call(Pid, {is_external, N}),
    set_leaders(Pid, N + 1).

call(Pid, Request) ->
    Pid ! Request,
    receive
        {Pid, Result} -> Result
    after 60000 -> timeout
    end.

leader(Parent, Previous, PreviousN) ->
    receive
        {is_external, N} ->
            Leader = erlang:group_leader(),
            true = Leader =:= external_pid(N),
            true = erlang:garbage_collect(),
            _ = make_list(300),
            true = Leader =:= external_pid(N),
            true = erlang:group_leader() =:= external_pid(N),
            true = PreviousN =:= undefined orelse Previous =:= external_pid(PreviousN),
            Parent ! {self(), ok},
            leader(Parent, Leader, N);
        {is, Pid} ->
            true = erlang:garbage_collect(),
            true = erlang:group_leader() =:= Pid,
            Parent ! {self(), ok},
            leader(Parent, undefined, undefined);
        stop ->
            ok
    end.

%% A process of a node that does not exist.
external_pid(Id) ->
    Node = <<"test_group_leader@nohost">>,
    binary_to_term(<<131, 88, 119, (byte_size(Node)), Node/binary, Id:32, 0:32, 1:32>>).

make_list(N) -> make_list(N, []).

make_list(0, Acc) -> Acc;
make_list(N, Acc) -> make_list(N - 1, [{N, {id(N)}} | Acc]).

id(X) -> X.
