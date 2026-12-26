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

%% @doc Terms built with integers that the compiler has as operands.
%%
%% The compiler reserves the words of the tuple or of the list, not those of the
%% integer: memory for it has to come from elsewhere. If it is taken from what is
%% reserved, the terms built next are written over the stack. This only shows when
%% the words that are free and not reserved are fewer than those of the integers,
%% hence the growth strategy, and the many sizes of the heap and of the stack.
%%
%% One tuple cannot show it, on any platform: its words are taken before its
%% elements are read, and nothing is built next. Every function here builds several
%% terms with a single reservation. An integer takes 3 words on 64-bit platforms and
%% 4 on 32-bit ones, or 5 if it has more than 64 bits. several/1 has eight of them,
%% and shows it whenever fewer than 24 words, or 32, are free and not reserved.
-module(test_large_integer_operands).

-export([start/0, id/1, nested/1, list/1, several/1]).

%% More than 64 bits with the sign, that native code does not allocate as others.
-define(A, 16#F123456789ABCDEF).
-define(B, -16#F123456789ABCDEF0123).
-define(C, 16#123456789ABCDEF0123456789ABCDEF).
%% Boxed, on 32-bit platforms at least.
-define(D, 16#7123456789ABCDEF).
-define(E, -16#7FFFFFFF).

start() ->
    ok = for_each(fun(Opts) -> test_strategy(Opts) end, strategies()),
    0.

strategies() ->
    case erlang:system_info(machine) of
        "BEAM" ->
            [[]];
        _ ->
            [
                [{atomvm_heap_growth, minimum}],
                [{atomvm_heap_growth, bounded_free}],
                [{atomvm_heap_growth, fibonacci}]
            ]
    end.

test_strategy(Opts) ->
    for_each(
        fun(Name) ->
            for_each(fun(Depth) -> ok = run(Name, Depth, Opts) end, [0, 1, 2, 3, 4, 5, 6, 7, 20])
        end,
        [nested, list, several]
    ).

run(Name, Depth, Opts) ->
    {Pid, Ref} = spawn_opt(fun() -> ok = deep(Name, Depth) end, [monitor | Opts]),
    receive
        {'DOWN', Ref, process, Pid, normal} -> ok;
        {'DOWN', Ref, process, Pid, Reason} -> {error, Name, Depth, Opts, Reason}
    end.

%% What is in the stack frames is checked too.
deep(Name, 0) ->
    build(Name, 30, {a, [id(1)]});
deep(Name, Depth) ->
    X = {Depth, id(Depth)},
    ok = deep(Name, Depth - 1),
    {Depth, Depth} = X,
    ok.

%% Every term has the previous one, or none, so that some of the memory is garbage.
build(_Name, 0, {a, [1]}) ->
    ok;
build(Name, N, T) ->
    R1 = ?MODULE:Name(T),
    R2 = ?MODULE:Name(R1),
    R3 = ?MODULE:Name(id(N)),
    R1 = expected(Name, T),
    R2 = expected(Name, R1),
    R3 = expected(Name, N),
    build(Name, N - 1, T).

nested(T) -> {?C, {?D, T}, [T | ?A], ?E, {T, ?B}}.

list(T) -> [?A, T, ?B, ?D | T].

several(T) ->
    {
        {?A, T},
        {?A + 1, T},
        {?A + 2, T},
        {?A + 3, T},
        {?A + 4, T},
        {?A + 5, T},
        {?A + 6, T},
        {?A + 7, T}
    }.

%% The same terms, with integers that are not operands of what builds them.
expected(nested, T) ->
    {id(?C), {id(?D), T}, [T | id(?A)], id(?E), {T, id(?B)}};
expected(list, T) ->
    [id(?A), T, id(?B), id(?D) | T];
expected(several, T) ->
    {
        {id(?A), T},
        {id(?A + 1), T},
        {id(?A + 2), T},
        {id(?A + 3), T},
        {id(?A + 4), T},
        {id(?A + 5), T},
        {id(?A + 6), T},
        {id(?A + 7), T}
    }.

for_each(_Fun, []) ->
    ok;
for_each(Fun, [H | T]) ->
    ok = Fun(H),
    for_each(Fun, T).

id(X) -> X.
