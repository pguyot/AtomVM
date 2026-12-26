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
%% A received message is copied to the heap when a receive looks at it, if there
%% is room, or stays in the memory block it came in, that is attached to the heap
%% when the receive takes it. This makes no difference for the process, whatever
%% happens in the receive.
-module(test_receive_copy).

-export([start/0, id/1, collect/3, call/2, relay/1]).

-define(QUEUED, 2000).

start() ->
    ok = foreach(fun test_strategy/1, strategies()),
    0.

%% With some strategies, messages are never copied.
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
    ok = foreach(
        fun(Large) -> in_process(fun() -> all_terms(Large) end, Opts) end, [0, 10, 100, 1000]
    ),
    ok = in_process(fun guards_that_allocate/0, Opts),
    ok = in_process(fun clause_that_allocates/0, Opts),
    ok = in_process(fun long_queue/0, Opts),
    ok = in_process(fun oldest_never_received/0, Opts),
    ok = in_process(fun timeouts/0, Opts),
    ok = in_process(fun aliases/0, Opts),
    ok = in_process(fun relays/0, Opts),
    ok = in_process(fun shared_binaries/0, Opts),
    ok = killed_in_receive(100, Opts).

in_process(Fun, Opts) ->
    {Pid, Monitor} = spawn_opt(Fun, [monitor | Opts]),
    receive
        {'DOWN', Monitor, process, Pid, normal} -> ok;
        {'DOWN', Monitor, process, Pid, Reason} -> {error, Reason}
    end.

%% The heap of the process that receives grows, so it has room for some messages
%% and not for others.
all_terms(Large) ->
    Self = self(),
    Terms = [{N, term(N, Large, Self)} || N <- seq(0, 13)],
    Sender = spawn_opt(fun() -> send_terms(Self, 20, Large) end, []),
    true = is_pid(Sender),
    ok = ?MODULE:collect(20 * 14, Terms, []).

send_terms(_Pid, 0, _Large) ->
    ok;
send_terms(Pid, Count, Large) ->
    foreach(
        fun(N) ->
            Pid ! {term, N, term(N, Large, Pid)},
            ok
        end,
        seq(0, 13)
    ),
    send_terms(Pid, Count - 1, Large).

collect(0, Terms, Acc) ->
    280 = length(Acc),
    foreach(
        fun({N, Term}) ->
            {N, Term} = {N, find(N, Terms)},
            ok
        end,
        Acc
    );
collect(Count, Terms, Acc) ->
    receive
        {term, N, Term} -> ?MODULE:collect(Count - 1, Terms, [{N, Term} | Acc])
    end.

term(0, _Large, Pid) -> Pid;
term(1, _Large, _Pid) -> 1 bsl 62;
term(2, _Large, _Pid) -> -(1 bsl 200);
term(3, _Large, _Pid) -> 1.5;
term(4, Large, _Pid) -> seq(0, Large);
term(5, Large, _Pid) -> list_to_tuple(seq(0, Large));
term(6, Large, _Pid) -> binary:copy(<<"ab">>, Large);
term(7, Large, _Pid) -> binary:part(binary:copy(<<"abc">>, Large + 40), 7, 100);
term(8, Large, _Pid) -> maps:from_list([{N, {N}} || N <- seq(0, Large)]);
term(9, _Large, _Pid) -> #{a => #{b => [c]}, <<"d">> => {}};
term(10, _Large, _Pid) -> [];
term(11, _Large, _Pid) -> {};
term(12, _Large, _Pid) -> [improper | list];
term(13, _Large, _Pid) -> {"a literal", <<"another literal">>, [{1, 2.5}]}.

%% The tests and guards of the clauses can collect garbage while they use the
%% message.
guards_that_allocate() ->
    Self = self(),
    guards_that_allocate(500, Self, []).

guards_that_allocate(0, _Self, Acc) ->
    Acc = seq(1, 500),
    ok;
guards_that_allocate(N, Self, Acc) ->
    Big = id(1 bsl 100),
    Self ! {number, N, Big, 2.0, #{key => {N, [N]}}, <<"suffix">>},
    Received =
        receive
            {number, _, A, _, _, _} when A * A * A < A ->
                wrong;
            {number, _, A, _, #{key := {B, _}}, _} when A * B + A * (B + 1) =:= A ->
                wrong;
            {number, _, _, F, _, _} when F * 1.5 + F * 2.5 < F ->
                wrong;
            {number, _, _, _, M, _} when map_size(M) * (1 bsl 70) < 1 bsl 69 ->
                wrong;
            {number, B, A, F, #{key := {B, [B]} = Key}, <<"suf", Fix/binary>>} when
                A * A + B > A, F * F > F
            ->
                {B, A, Key, Fix}
        end,
    {N, Big, {N, [N]}, <<"fix">>} = Received,
    guards_that_allocate(N - 1, Self, [N | Acc]).

%% The heap that the clause needs is reserved before the message is removed.
clause_that_allocates() ->
    clause_that_allocates(500, self(), []).

clause_that_allocates(0, _Self, Acc) ->
    500 = length(Acc),
    foreach(
        fun({{N, L}, [{N, L} | {L, N}]}) ->
            [N, {N}, [N]] = L,
            ok
        end,
        Acc
    );
clause_that_allocates(N, Self, Acc) ->
    Self ! {N, [N, {N}, [N]]},
    Element =
        receive
            {A, B} = C when is_integer(A) -> {C, [{A, B} | {B, A}]}
        end,
    clause_that_allocates(N - 1, Self, [Element | Acc]).

%% As gen_server:call/2 does with a long queue. The messages of the queue are
%% looked at by each call unless the compiler and the VM optimize this.
long_queue() ->
    Self = self(),
    Server = spawn_opt(fun() -> server([]) end, []),
    ok = foreach(
        fun(N) ->
            Self ! {queued, N, [N, {N}]},
            ok
        end,
        seq(1, ?QUEUED)
    ),
    ok = foreach(
        fun(N) ->
            {reply, N, [N]} = ?MODULE:call(Server, {N, [N]}),
            ok
        end,
        seq(1, 50)
    ),
    ok = foreach(
        fun(N) ->
            {reply, N, [N]} = call_with_id(Server, {N, [N]}),
            ok
        end,
        seq(1, 50)
    ),
    ok = queue_is(1),
    Server ! stop,
    ok.

queue_is(N) when N > ?QUEUED ->
    receive
        Message -> {unexpected, Message}
    after 0 -> ok
    end;
queue_is(N) ->
    receive
        {queued, N, [N, {N}]} -> queue_is(N + 1);
        Other -> {expected, N, Other}
    end.

call(Server, Request) ->
    Ref = make_ref(),
    Server ! {call, self(), Ref, Request},
    receive
        {Ref, Reply} -> Reply
    end.

%% The compiler cannot tell that queued messages do not match.
call_with_id(Server, {N, _} = Request) ->
    Server ! {call, self(), {id, N}, Request},
    receive
        {{id, N}, Reply} -> Reply
    end.

server(State) ->
    receive
        {call, From, Tag, {N, L}} ->
            From ! {Tag, {reply, N, L}},
            server([{N, L} | State]);
        stop ->
            ok
    end.

oldest_never_received() ->
    Self = self(),
    Self ! {oldest, [oldest]},
    ok = foreach(
        fun(N) ->
            Self ! {next, N, [N]},
            Self ! {other, N, {N}},
            {N, [N]} =
                receive
                    {next, A, B} -> {A, B}
                end,
            ok
        end,
        seq(1, 200)
    ),
    ok = foreach(
        fun(N) ->
            receive
                {other, N, {N}} -> ok
            end
        end,
        seq(1, 200)
    ),
    receive
        {oldest, [oldest]} -> ok
    end.

%% Receives that look at a message, do not take it and time out.
timeouts() ->
    self() ! {first, [1, 2, 3]},
    self() ! {second, {1, 2, 3}},
    ok = foreach(
        fun(N) ->
            L = [N, {N}],
            timeout =
                receive
                    {third, _} -> received
                after N rem 2 -> timeout
                end,
            [N, {N}] = id(L),
            ok
        end,
        seq(1, 100)
    ),
    receive
        {second, {1, 2, 3}} -> ok
    end,
    receive
        Message -> {first, [1, 2, 3]} = Message
    end,
    ok.

%% The message of an alias is a signal until the process handles it.
aliases() ->
    Alias = alias(),
    Self = self(),
    ok = foreach(
        fun(N) ->
            Self ! {before, [N]},
            spawn_opt(fun() -> Alias ! {alias, N, [N]} end, []),
            receive
                {alias, N, [N]} -> ok
            end
        end,
        seq(1, 50)
    ),
    true = unalias(Alias),
    foreach(
        fun(N) ->
            receive
                {before, [N]} -> ok
            end
        end,
        seq(1, 50)
    ).

%% A message that a process looked at and then sends on as it came is a new
%% message for the other process.
relays() ->
    Self = self(),
    Last = spawn_opt(fun() -> relay(Self) end, []),
    First = spawn_opt(fun() -> skip_and_relay(Last) end, []),
    foreach(
        fun(N) ->
            First ! {Self, {message, [N, {N}]}},
            First ! {relay, N},
            receive
                {Last, {message, [N, {N}]}} -> ok
            end
        end,
        seq(1, 100)
    ),
    First ! stop,
    receive
        stop -> ok
    end.

skip_and_relay(Pid) ->
    receive
        {relay, _N} ->
            receive
                {_From, {message, X}} ->
                    Pid ! {self(), {message, X}},
                    skip_and_relay(Pid)
            end;
        stop ->
            Pid ! stop
    end.

relay(Pid) ->
    receive
        {_From, {message, X}} ->
            Pid ! {self(), {message, X}},
            ?MODULE:relay(Pid);
        stop ->
            Pid ! stop
    end.

%% Binaries that are not on the heap are kept as long as they are used.
shared_binaries() ->
    Self = self(),
    Pid = spawn_opt(
        fun() ->
            foreach(
                fun(N) ->
                    Self ! {bin, N, binary:copy(<<N>>, 1000)},
                    ok
                end,
                seq(1, 100)
            )
        end,
        []
    ),
    true = is_pid(Pid),
    %% From the last to the first
    Bins = foldl(
        fun(N, Acc) ->
            receive
                {bin, M, Bin} when M =:= 101 - N -> [{M, Bin} | Acc]
            end
        end,
        [],
        seq(1, 100)
    ),
    true = erlang:garbage_collect(),
    100 = length(Bins),
    foreach(
        fun({N, Bin}) ->
            Bin = binary:copy(<<N>>, 1000),
            ok
        end,
        Bins
    ).

%% The process dies in a receive that looked at messages.
killed_in_receive(0, _Opts) ->
    ok;
killed_in_receive(N, Opts) ->
    Self = self(),
    {Pid, Monitor} = spawn_opt(
        fun() ->
            _ = id(seq(1, 100)),
            Self ! ready,
            receive
                {never, X} -> X
            end
        end,
        [monitor | Opts]
    ),
    receive
        ready -> ok
    end,
    Pid ! {message, binary:copy(<<"a">>, 100), [N]},
    Pid ! {message, binary:copy(<<"b">>, 100), [N]},
    exit(Pid, kill),
    receive
        {'DOWN', Monitor, process, Pid, killed} -> ok
    end,
    killed_in_receive(N - 1, Opts).

find(N, [{N, Term} | _]) -> Term;
find(N, [_ | Tail]) -> find(N, Tail).

seq(From, To) when From > To -> [];
seq(From, To) -> [From | seq(From + 1, To)].

foldl(_Fun, Acc, []) -> Acc;
foldl(Fun, Acc, [H | T]) -> foldl(Fun, Fun(H, Acc), T).

foreach(_Fun, []) ->
    ok;
foreach(Fun, [H | T]) ->
    ok = Fun(H),
    foreach(Fun, T).

id(X) -> X.
