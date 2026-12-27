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

%% @doc A small allocation shrinks a heap that has much more room than it needs,
%% and merges the fragments of messages.
%%
%% The size of a process is asked for by another one, as asking for one's own
%% allocates memory.
-module(test_heap_shrink).

-export([start/0, id/1]).

start() ->
    ok = test_strategy(bounded_free),
    ok = test_strategy(minimum),
    ok = test_strategy(fibonacci),
    ok = test_shrunk_once(),
    0.

test_strategy(Strategy) ->
    Depth = depth(Strategy),
    ok = test_stack(Strategy, 500),
    ok = test_stack(Strategy, Depth),
    ok = test_stack_and_heap(Strategy, 500),
    ok = test_stack_and_heap(Strategy, Depth),
    ok = test_fragments(Strategy).

%% With fibonacci, heaps of more than 10000 words are shrunk in another case too: the
%% deepest stack takes more. The other strategies have no such size, and the time that the
%% stack takes to grow is quadratic with them.
depth(fibonacci) -> 5000;
depth(_) -> 1500.

%% The stack grows without the process allocating anything on its heap, and the
%% room it takes is only free once the functions have returned.
test_stack(Strategy, N) ->
    Size = heap_size_after(Strategy, fun() -> sum(N) end),
    check(Size < 400, {test_stack, Strategy, N, Size}).

%% The process allocates terms while its stack is deep, so its heap is checked
%% when it has little free space, and must be checked again.
test_stack_and_heap(fibonacci, _N) ->
    % Three quarters of the heap must be free with this strategy
    ok;
test_stack_and_heap(Strategy, N) ->
    Size = heap_size_after(Strategy, fun() -> sum_tuples(N) end),
    check(Size < 400, {test_stack_and_heap, Strategy, N, Size}).

%% The fragments are too small to be merged when receiving, and the heap never
%% has to grow.
test_fragments(Strategy) ->
    Pid = spawn_opt(fun length_loop/0, [
        {min_heap_size, 1000}, {fullsweep_after, 0}, {atomvm_heap_growth, Strategy}
    ]),
    ok = test_fragments(Pid, make_list(50, []), 10),
    exit(Pid, kill),
    ok.

test_fragments(_Pid, _List, 0) ->
    ok;
test_fragments(Pid, List, N) ->
    Pid ! {length, self(), List},
    50 = reply(Pid),
    Size = heap_size(Pid),
    ok = check(Size =< 1000, {test_fragments, N, Size}),
    test_fragments(Pid, List, N - 1).

%% The heap is checked once after a collection. With the minimum strategy, it
%% would otherwise be shrunk again for a smaller tuple.
test_shrunk_once() ->
    Size = heap_size_after(minimum, fun() ->
        _ = sum(1500),
        tuple_size(tuple20(id(1)))
    end),
    check(Size > 600 andalso Size < 1000, {test_shrunk_once, Size}).

check(true, _Info) -> ok;
check(false, Info) -> Info.

%% Size of the heap of a process that evaluates Fun, then builds a small tuple.
heap_size_after(Strategy, Fun) ->
    Parent = self(),
    Pid = spawn_opt(
        fun() ->
            Result = Fun(),
            Tuple = {id(Result), id(Result)},
            Parent ! {self(), tuple_size(Tuple)},
            length_loop()
        end,
        [{atomvm_heap_growth, Strategy}]
    ),
    2 = reply(Pid),
    Size = heap_size(Pid),
    exit(Pid, kill),
    Size.

heap_size(Pid) ->
    {total_heap_size, Size} = process_info(Pid, total_heap_size),
    Size.

reply(Pid) ->
    receive
        {Pid, Reply} -> Reply
    end.

length_loop() ->
    receive
        {length, From, List} ->
            From ! {self(), length(List)},
            length_loop()
    end.

make_list(0, Acc) -> Acc;
make_list(N, Acc) -> make_list(N - 1, [N | Acc]).

sum(0) -> 0;
sum(N) -> N + sum(N - 1).

sum_tuples(0) ->
    0;
sum_tuples(N) ->
    A = id(N),
    Tuple = id({A, N}),
    Other =
        case N rem 3 of
            0 -> sum(3);
            _ -> 0
        end,
    element(1, Tuple) + Other + sum_tuples(N - 1).

tuple20(X) ->
    {X, X, X, X, X, X, X, X, X, X, X, X, X, X, X, X, X, X, X, X}.

id(X) -> X.
