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

%% @doc Loops that read large integers from a binary, and allocate nothing else.
%%
%% Each integer is a heap fragment, merged into the heap later. These loops do not
%% receive nor build terms, which are occasions to merge fragments, and some have
%% no stack frame either: what they all have is that a process that runs out of
%% reductions is in one of their calls. Registers are roots there, including the
%% arguments of the call that a loop does not use.
%%
%% The compiler does not generate loops that only have jumps, nor some others: they
%% are in test_yield_fragments_asm.
-module(test_yield_fragments).

-export([start/0, use/1, tail_ext/3, apply_loop/4]).

%% 5 * 1024 + 984: loops with a call for each integer end shortly before they run
%% out of reductions again, with the fragments of nearly 1024 integers.
-define(INTEGERS, 6104).

%% The stack of some loops grows with the number of integers, and is copied by
%% every collection: the time they take is quadratic. The process runs out of
%% reductions at least once.
-define(STACK_INTEGERS, 1300).

%% Limits of the size of the heap, in words, for loops where fragments are merged.
%%
%% A process runs out of reductions after 1024 calls at most. Fragments are merged
%% then if they have more than 256 words, and more than the rest of the heap, that
%% is smaller in these loops. An integer is a fragment of 2 to 4 words, depending
%% on the platform: at any time, there are at most 256 + 1024 * 4 = 4352 words of
%% fragments, and less than 5000 words with the rest of the heap. How many there are
%% at the end of a loop depends on where it last ran out of reductions, so that all
%% the sizes below can happen.
%%
%% Merging where a process runs out of reductions shrinks the heap, and leaves no
%% old generation. The size is read after another collection, at the end of the
%% loop, that makes room for all of these words to survive in both generations. With
%% bounded_free and minimum, this is less than 2 * 5000 words.
%%
%% With fibonacci, sizes are numbers of a sequence. The old generation has the first
%% one above 3 * 5000 at most, i.e. 17731. A quarter of the young generation is to be
%% free: it has the first number above 5000 * 4 / 3 at most, i.e. 6772.
%%
%% When fragments are not merged, there are 15260 words of integers at the end on
%% 64-bit platforms and 21364 on 32-bit ones. This is above the limit with fibonacci
%% too: more than 17731 * 3 / 4 = 13298 words need a size of 28690.
%%
%% When merging them does not shrink the heap, there is an old generation of 10958 words
%% before the last collection, that counts them as used: with fibonacci, the size is
%% 28690.
-define(MAX_HEAP_SIZE, 10000).
-define(MAX_FIBONACCI_HEAP_SIZE, (17731 + 6772)).

%% Live words of processes that must not run out of memory in such a loop when they
%% have a max_heap_size.
%%
%% A collection is refused if the size it asks for is larger. It counts the live words
%% and all the fragments, as if they were to survive. Fragments are merged before they
%% have more words than the rest of the heap if a collection would be refused with twice
%% as many of them. So a collection counts the fragments of two time slices at most:
%% 2 * 1024 * 3.5 = 7168 words on 32-bit platforms, where integers of 63 and 64 bits have
%% 3 and 4 words, and 5120 words on 64-bit ones.
%%
%% With bounded_free, it asks for 64 more words: there can be 16000 - 7168 - 64 = 8768
%% live words. With minimum, it asks for 16 more words.
%%
%% There must be more live words than fragments: fragments are merged anyway when they
%% have more words than the rest of the heap. There are not many more, as they are copied
%% every few integers with minimum.
%%
%% With fibonacci and 40000 words, the largest size is 28690, and a quarter of it is to be
%% free, i.e. 21517 words can be used: there can be 21517 - 7168 - 16 = 14333 live words.
%% This strategy cannot get nearer to the maximum.
%%
%% The stack and the other terms of the process have less than 300 words.
-define(MAX_HEAP_SIZE_OPT, 16000).
-define(LIVE_SIZE, 8400).
-define(FIBONACCI_MAX_HEAP_SIZE_OPT, 40000).
-define(FIBONACCI_LIVE_SIZE, 14000).

start() ->
    Bin = make_binary(?INTEGERS div 2, <<>>),
    StackBin = make_binary(?STACK_INTEGERS div 2, <<>>),
    ok = for_each(
        fun(Opts) ->
            ok = test_strategy(Opts, Bin),
            ok = test_stack(Opts, StackBin),
            ok = test_max_heap_size(Opts, Bin)
        end,
        strategies()
    ),
    ok = test_preemption(Bin, erlang:system_info(machine)),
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

%% Positive integers of 63 and 64 bits.
make_binary(0, Acc) ->
    Acc;
make_binary(N, Acc) ->
    make_binary(
        N - 1, <<Acc/binary, (16#7123456789ABCDEF - N):64, (16#F123456789ABCDEF - N):64>>
    ).

test_strategy(Opts, Bin) ->
    N = ?INTEGERS,
    ok = test_loop(fun(T) -> {tail(Bin, T, 0), N, T} end, Opts),
    ok = test_loop(fun(T) -> {?MODULE:tail_ext(Bin, T, 0), N, T} end, Opts),
    ok = test_loop(fun(T) -> {frame(Bin, T, 0), N, T} end, Opts),
    ok = test_loop(fun(T) -> {callee(Bin, T, 0), N, T} end, Opts),
    ok = test_loop(fun(T) -> {apply_loop(Bin, id(?MODULE), T, 0), N, T} end, Opts),
    ok = test_loop(fun(T) -> {apply_frame(Bin, id(?MODULE), T, 0), N, T} end, Opts),
    %% The last argument is not used, and native code may not store it. What the
    %% register had before is garbage once the heap has moved.
    ok = test_loop(
        fun(T) ->
            {test_yield_fragments_asm:unused_argument(Bin, T, 0, 0, make_tuple(T)), {N, T}, T}
        end,
        Opts
    ),
    %% A jump and a call for each integer: the process always runs out of
    %% reductions in the same one of both, that depends on the calls before.
    ok = test_loop(fun(T) -> {jump(Bin, T, 0), N * 2, T} end, Opts),
    ok = test_loop(fun(T) -> {jump_after_call(Bin, T, 0), N * 2, T} end, Opts),
    ok = test_loop(
        fun(T) ->
            {many(Bin, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, T, 0), {N, 135}, T}
        end,
        Opts
    ),
    %% The first loop only has jumps: nothing merges the fragments before the end.
    Last = 16#F123456789ABCDEF - 1,
    ok = test_result(
        fun(T) -> {test_yield_fragments_asm:jump_loop(Bin, T), {Last, T}, T} end, Opts
    ),
    ok = test_loop(
        fun(T) -> {test_yield_fragments_asm:test_heap_loop(Bin, T), {Last, T}, T} end, Opts
    ),
    ok.

%% The stack grows with the number of integers, and the heap with it.
test_stack(Opts, Bin) ->
    N = ?STACK_INTEGERS,
    ok = test_result(fun(T) -> {fun_loop(Bin, fun fun_loop/4, T, 0), N, T} end, Opts),
    ok = test_result(fun(T) -> {body(Bin, T), N, T} end, Opts),
    ok.

%% None of the integers is kept. All of them do not fit: there is room for 16000 - 8400
%% = 7600 words besides the live ones, and with fibonacci for 21517 - 14000 = 7517.
test_max_heap_size(Opts, Bin) ->
    N = ?INTEGERS,
    LiveSize = live_size(Opts),
    ok = test_result(
        fun(T) ->
            %% A tuple has one more word than elements
            Live = erlang:make_tuple(LiveSize - 1, T),
            {keep(Bin, Live, 0), {N, LiveSize - 1}, T}
        end,
        max_heap_size_opt(Opts) ++ Opts
    ),
    ok.

live_size([{atomvm_heap_growth, fibonacci}]) -> ?FIBONACCI_LIVE_SIZE;
live_size(_) -> ?LIVE_SIZE.

%% BEAM sizes the heap differently, and counts both heaps during a collection.
max_heap_size_opt([]) ->
    [];
max_heap_size_opt([{atomvm_heap_growth, fibonacci}]) ->
    [{max_heap_size, ?FIBONACCI_MAX_HEAP_SIZE_OPT}];
max_heap_size_opt(_) ->
    [{max_heap_size, ?MAX_HEAP_SIZE_OPT}].

test_loop(Fun, Opts) ->
    case run(Fun, Opts) of
        Size when is_integer(Size) ->
            case Size =< max_heap_size(Opts) of
                true -> ok;
                false -> {error, Size, Opts}
            end;
        Other ->
            {error, Other, Opts}
    end.

max_heap_size([{atomvm_heap_growth, fibonacci}]) -> ?MAX_FIBONACCI_HEAP_SIZE;
max_heap_size(_) -> ?MAX_HEAP_SIZE.

test_result(Fun, Opts) ->
    case run(Fun, Opts) of
        Size when is_integer(Size) -> ok;
        Other -> {error, Other, Opts}
    end.

%% Fun gets a term that is on the heap, that the loop has to preserve.
run(Fun, Opts) ->
    Self = self(),
    {Pid, Ref} = spawn_opt(
        fun() ->
            T = make_tuple(id(1)),
            {Result, Expected, T1} = Fun(T),
            {total_heap_size, Size} = process_info(self(), total_heap_size),
            {Result, {2, [1]}} = {Expected, T1},
            Self ! {self(), Size}
        end,
        [monitor | Opts]
    ),
    receive
        {'DOWN', Ref, process, Pid, normal} ->
            receive
                {Pid, Size} -> Size
            end;
        {'DOWN', Ref, process, Pid, Reason} ->
            Reason
    end.

%% Other processes run when one only has jumps. With BEAM, jumps do not use
%% reductions.
test_preemption(_Bin, "BEAM") ->
    ok;
test_preemption(Bin, _) ->
    Echo = spawn_opt(fun echo/0, []),
    {Pid, Ref} = spawn_opt(fun() -> test_yield_fragments_asm:jump_forever(Bin) end, [monitor]),
    ok = ping(Echo, 20),
    exit(Pid, kill),
    receive
        {'DOWN', Ref, process, Pid, killed} -> ok
    end,
    Echo ! stop,
    ok.

echo() ->
    receive
        {ping, From} ->
            From ! pong,
            echo();
        stop ->
            ok
    end.

ping(_Pid, 0) ->
    ok;
ping(Pid, N) ->
    Pid ! {ping, self()},
    receive
        pong -> ping(Pid, N - 1)
    end.

keep(<<I:64, Rest/binary>>, Live, N) when I =/= N ->
    keep(Rest, Live, N + 1);
keep(<<>>, Live, N) ->
    {N, tuple_size(Live)}.

tail(<<I:64, Rest/binary>>, T, N) when I =/= N ->
    tail(Rest, T, N + 1);
tail(<<>>, {2, [1]}, N) ->
    N.

tail_ext(<<I:64, Rest/binary>>, T, N) when I =/= N ->
    ?MODULE:tail_ext(Rest, T, N + 1);
tail_ext(<<>>, {2, [1]}, N) ->
    N.

frame(<<I:64, Rest/binary>>, T, N) ->
    ?MODULE:use(I),
    frame(Rest, T, N + 1);
frame(<<>>, {2, [1]}, N) ->
    N.

callee(<<I:64, Rest/binary>>, T, N) ->
    use_twice(I),
    callee(Rest, T, N + 1);
callee(<<>>, {2, [1]}, N) ->
    N.

use_twice(I) ->
    ?MODULE:use(I),
    ?MODULE:use(I),
    ok.

apply_loop(<<I:64, Rest/binary>>, Module, T, N) when I =/= N ->
    Module:apply_loop(Rest, Module, T, N + 1);
apply_loop(<<>>, _Module, {2, [1]}, N) ->
    N.

apply_frame(<<I:64, Rest/binary>>, Module, T, N) ->
    Module:use(I),
    apply_frame(Rest, Module, T, N + 1);
apply_frame(<<>>, _Module, {2, [1]}, N) ->
    N.

jump_after_call(Bin, T, N) ->
    jump(Bin, T, N).

jump(<<I:64, Rest/binary>>, T, N) ->
    M =
        if
            I > 1000 -> N + 2;
            true -> N + 1
        end,
    jump(Rest, T, M);
jump(<<>>, {2, [1]}, N) ->
    N.

many(<<I:64, Rest/binary>>, A, B, C, D, E, F, G, H, J, K, L, M, O, P, Q, T, N) when I =/= N ->
    many(Rest, B, C, D, E, F, G, H, J, K, L, M, O, P, Q, A, T, N + 1);
many(<<>>, A, B, C, D, E, F, G, H, J, K, L, M, O, P, Q, {2, [1]}, N) ->
    {N, A + B + C + D + E + F + G + H + J + K + L + M + O + P + Q}.

fun_loop(<<I:64, Rest/binary>>, Fun, T, N) when I =/= N ->
    Fun(Rest, Fun, T, N + 1);
fun_loop(<<>>, _Fun, {2, [1]}, N) ->
    N.

body(<<I:64, Rest/binary>>, T) ->
    ?MODULE:use(I),
    1 + body(Rest, T);
body(<<>>, {2, [1]}) ->
    0.

use(_) -> ok.

make_tuple(1) -> {2, [id(1)]};
make_tuple({A, B}) -> {A, B, id(1)}.

for_each(_Fun, []) ->
    ok;
for_each(Fun, [H | T]) ->
    ok = Fun(H),
    for_each(Fun, T).

id(X) -> X.
