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
% Where functions return to, in all the ways they can be called and left: native
% code may use the return address of its call instructions for functions of the
% same module, which has to be found again after a function is scheduled out,
% collects garbage, raises, waits or calls another module.

-module(test_return_address).

-export([start/0, id/1, frameless/1, framed/1, long/1, raise/1, stack/1]).

-define(OTHER, test_return_address_other).

start() ->
    ok = test_all(),
    % With processes in other modules and places
    Self = self(),
    Pids = [
        spawn_opt(
            fun() ->
                ok = test_all(),
                Self ! {self(), done}
            end,
            [link]
        )
     || _ <- lists_seq(4)
    ],
    [
        receive
            {Pid, done} -> ok
        end
     || Pid <- Pids
    ],
    0.

test_all() ->
    ok = test_scheduled_out(),
    ok = test_garbage_collection(),
    ok = test_raise(),
    ok = test_wait(),
    ok = test_other_module(),
    ok = test_waiting_nif(),
    ok = test_fun(),
    ok = test_apply(),
    ok = test_stacktrace(),
    ok.

%% More calls than there are reductions in a time slice (1024), in leaf functions
%% and in functions that call others. The number of calls varies, so that the
%% process is scheduled out in all places.
test_scheduled_out() ->
    ok = scheduled_out(700),
    ok.

scheduled_out(0) ->
    ok;
scheduled_out(N) ->
    {N, a} = pair(N, ?MODULE:id(a)),
    N = depth(N),
    {N, N} = {frameless(N), framed(N)},
    scheduled_out(N - 7).

pair(A, B) -> {A, B}.

frameless(X) -> X.

framed(X) ->
    Y = frameless(X),
    X = frameless(Y),
    Y.

%% One frame and one return address per level
depth(0) -> 0;
depth(N) -> 1 + depth(N - 1).

long(N) -> long(N, 0).

long(0, Acc) -> Acc;
long(N, Acc) -> long(N - 1, Acc + 1).

%% The stack moves, with the return addresses it has
test_garbage_collection() ->
    5000 = depth(5000),
    L = build(1000),
    1000 = len(L, 0),
    ok = check(L, 1000),
    {gc, x} = collect(?MODULE:id(x)),
    M = grow(2000, []),
    2000 = len(M, 0),
    1000 = len(?OTHER:build(1000), 0),
    ok = tail_allocating_nif(200, build(100)),
    ok = tail_collecting_nif(20, build(100)),
    ok.

% The NIFs collect garbage while the stack has the terms of the callers, and
% those of the function that calls the NIF last
tail_allocating_nif(0, _L) ->
    ok;
tail_allocating_nif(N, L) ->
    X = {N, [N]},
    Binary = allocating_nif(L, X),
    L2 = binary_to_term(Binary),
    ok = check(L2, 100),
    List = allocating_nif(Binary, X, build(3)),
    Binary = list_to_binary(List),
    {N, [N]} = X,
    ok = check(L, 100),
    tail_allocating_nif(N - 1, L2).

allocating_nif(L, X) ->
    X = framed(X),
    term_to_binary(L).

allocating_nif(Binary, X, Y) ->
    X = framed(X),
    ok = check(Y, 3),
    binary_to_list(Binary).

% erlang:garbage_collect/0,1 are NIFs that always collect, and leave no room in the
% heap. The frame of the function that calls the second one last has a list, that
% is compared after the other call for the compiler not to trim the frame.
tail_collecting_nif(0, _L) ->
    ok;
tail_collecting_nif(N, L) ->
    X = {N, build(50)},
    true = collecting_nif(self(), build(60)),
    ok = check(element(2, X), 50),
    true = collecting_nif(),
    {N, Built} = X,
    ok = check(Built, 50),
    ok = check(L, 100),
    tail_collecting_nif(N - 1, L).

collecting_nif(Pid, L) ->
    L = framed(L),
    erlang:garbage_collect(Pid).

collecting_nif() ->
    erlang:garbage_collect().

build(0) -> [];
build(N) -> [{N, integer_to_list(N)} | build(N - 1)].

check([], 0) ->
    ok;
check([{N, S} | T], N) ->
    N = list_to_integer(S),
    check(T, N - 1).

len([], N) -> N;
len([_ | T], N) -> len(T, N + 1).

collect(X) ->
    Y = {gc, X},
    true = do_collect(),
    Y.

do_collect() ->
    true = erlang:garbage_collect(),
    true = tail_collect().

tail_collect() -> erlang:garbage_collect().

%% wrap/2 allocates, and has no stack frame
grow(0, Acc) ->
    Acc;
grow(N, Acc) ->
    W = wrap(N, Acc),
    {N, Acc, _} = hd(W),
    grow(N - 1, W).

wrap(N, Acc) -> [{N, Acc, [N, N | N]} | Acc].

%% Caught in the caller, in the caller of the caller and in another module
test_raise() ->
    X = ?MODULE:id({kept}),
    {error, {badarith, a}} = catch_here(a),
    {ok, 3} = catch_here(2),
    {error, function_clause, b} = catch_through(?MODULE:id(b)),
    {error, function_clause, 1} = catch_through(?MODULE:id(1)),
    {thrown, c} = catch_rethrow(c),
    {after_raise, {error, d}} = with_after(d),
    {error, e} = ?OTHER:caught(fun raise/1, e),
    {error, f} = catch_other(f),
    {kept} = X,
    ok = raise_many(1500),
    ok.

catch_here(A) ->
    try add(A) of
        R -> {ok, R}
    catch
        error:badarith -> {error, {badarith, A}}
    end.

add(A) -> A + 1.

catch_through(A) ->
    R =
        try
            through(A)
        catch
            error:function_clause -> {error, function_clause}
        end,
    {error, function_clause} = R,
    {error, function_clause, frameless(A)}.

through(A) ->
    B = only_zero(A),
    {through, B}.

only_zero(0) -> 0.

catch_rethrow(A) ->
    try
        rethrow(A)
    catch
        throw:Thrown -> Thrown
    end.

rethrow(A) ->
    try
        throw({thrown, A})
    catch
        throw:{thrown, B} -> throw({thrown, frameless(B)})
    end.

with_after(A) ->
    put(after_raise, undefined),
    R =
        try
            try
                raise(A)
            after
                put(after_raise, frameless(done))
            end
        catch
            error:E -> {error, E}
        end,
    done = erase(after_raise),
    {after_raise, R}.

raise(Reason) -> error(Reason).

catch_other(A) ->
    try
        ?OTHER:raise(A)
    catch
        error:E -> {error, frameless(E)}
    end.

raise_many(0) ->
    ok;
raise_many(N) ->
    {error, {badarith, a}} = catch_here(a),
    raise_many(N - 1).

%% Functions that wait for a message, a timeout or a signal
test_wait() ->
    Self = self(),
    Pid = spawn_opt(fun echo/0, [link]),
    {got, hello} = call_echo(Pid, hello),
    {got, {long, 3000}} = call_echo(Pid, {long, 3000}),
    timeout = wait(1),
    {waited, timeout} = wait_framed(1),
    timeout = ?OTHER:wait(1),
    timeout = tail_wait_other(1),
    timeout = wait(0),
    {message_queue_len, 0} = queue_len(Pid),
    {framed, {message_queue_len, 0}} = queue_len_framed(Pid),
    Pid ! {self(), stop},
    {Pid, stopped} = next_message(),
    Self = self(),
    ok.

echo() ->
    receive
        {From, stop} ->
            From ! {self(), stopped};
        {From, {long, N}} ->
            N = long(N),
            From ! {self(), {long, N}},
            echo();
        {From, Message} ->
            From ! {self(), Message},
            echo()
    end.

call_echo(Pid, Message) ->
    Pid ! {self(), Message},
    {Pid, Answer} = next_message(),
    {got, Answer}.

next_message() ->
    receive
        Message -> Message
    end.

wait(Timeout) ->
    receive
        {never, Message} -> Message
    after Timeout -> timeout
    end.

wait_framed(Timeout) ->
    R = wait(Timeout),
    {waited, R}.

tail_wait_other(Timeout) -> ?OTHER:wait(Timeout).

queue_len(Pid) -> erlang:process_info(Pid, message_queue_len).

queue_len_framed(Pid) ->
    R = erlang:process_info(Pid, message_queue_len),
    {framed, R}.

%% The last call of a function that was called in this module is to another one,
%% which returns here
test_other_module() ->
    a = tail_id(a),
    {b, b} = {tail_id_framed(b), tail_id(b)},
    3000 = tail_loop(3000),
    {back, c} = tail_call_back(c),
    d = tail_tail_call_back(d),
    3000 = tail_tail_call_back_long(3000),
    {error, e} = catch_tail_raise(e),
    {back, {back, f}} = back_and_forth(f),
    <<"17">> = tail_nif(17),
    <<"18">> = tail_nif_framed(18),
    100 = many_tail_id(100, 0),
    ok.

tail_id(X) -> ?OTHER:id(X).

tail_id_framed(X) ->
    X = frameless(X),
    ?OTHER:id(X).

tail_loop(N) -> ?OTHER:loop(N, 0).

tail_call_back(X) -> ?OTHER:call_back(?MODULE, framed, X).

tail_tail_call_back(X) -> ?OTHER:tail_call_back(?MODULE, framed, X).

tail_tail_call_back_long(X) -> ?OTHER:tail_call_back(?MODULE, long, X).

catch_tail_raise(X) ->
    try
        tail_raise(X)
    catch
        error:E -> {error, frameless(E)}
    end.

tail_raise(X) -> ?OTHER:raise(X).

back_and_forth(X) ->
    {back, Y} = tail_call_back(X),
    {back, {back, framed(Y)}}.

tail_nif(X) -> integer_to_binary(X).

tail_nif_framed(X) ->
    X = framed(X),
    integer_to_binary(X).

many_tail_id(0, Acc) ->
    Acc;
many_tail_id(N, Acc) ->
    N = tail_id(N),
    many_tail_id(N - 1, tail_id(Acc + 1)).

%% A function of another module calls last a NIF that waits: the process is
%% scheduled out when this function has returned, before anything runs here
test_waiting_nif() ->
    Pid = spawn_opt(fun echo/0, [link]),
    ok = waiting_nif(Pid, 100),
    Pid ! {self(), stop},
    receive
        {Pid, stopped} -> ok
    end,
    ok = test_raise_while_waiting(erlang:system_info(machine)),
    ok.

waiting_nif(_Pid, 0) ->
    ok;
waiting_nif(Pid, N) ->
    {N, {message_queue_len, 0}, "literal"} = framed_queue_len(Pid, N),
    {message_queue_len, 0} = tail_queue_len(Pid),
    <<"17">> = nif_after_queue_len(Pid),
    {true, N} = {?OTHER:demonitor_flush(make_ref()), framed(N)},
    {called, {message_queue_len, 0}} = ?OTHER:call_fun(fun ?OTHER:queue_len/1, Pid),
    {message_queue_len, 0} = ?OTHER:tail_call_back(?OTHER, queue_len, Pid),
    waiting_nif(Pid, N - 1).

framed_queue_len(Pid, N) ->
    Result = ?OTHER:queue_len(Pid),
    {N, Result, ?MODULE:id("literal")}.

tail_queue_len(Pid) -> ?OTHER:queue_len(Pid).

nif_after_queue_len(Pid) ->
    {message_queue_len, N} = ?OTHER:queue_len_framed(Pid),
    integer_to_binary(N + 17).

%% The error is raised where the function returns to. If the time slice ends
%% between the signal and the wait, it is raised there: this depends on the number
%% of calls before.
test_raise_while_waiting("BEAM") ->
    ok;
test_raise_while_waiting(_) ->
    Places = [place_of_raise(N) || N <- lists_seq(12)],
    true = has(here, Places),
    ok.

place_of_raise(N) ->
    N = depth(N),
    Stacktrace =
        try stack(waiting) of
            _ -> error(not_raised)
        catch
            error:raised_while_waiting:S -> S
        end,
    Here = [{?MODULE, raise_while_waiting}, {?MODULE, stack}, {?MODULE, place_of_raise}],
    case Stacktrace of
        undefined ->
            % AtomVM without stack traces
            here;
        [{?MODULE, raise_while_waiting, _, _} | _] ->
            ok = same_functions(Here, Stacktrace),
            here;
        [{?OTHER, raise_while_waiting, _, _} | _] ->
            ok = same_functions([{?OTHER, raise_while_waiting} | Here], Stacktrace),
            there
    end.

raise_while_waiting(Ref) ->
    Result = ?OTHER:raise_while_waiting(Ref, raised_while_waiting),
    {not_raised, Result}.

has(X, [X | _]) -> true;
has(X, [_ | T]) -> has(X, T);
has(_, []) -> false.

test_fun() ->
    K = ?MODULE:id(k),
    Local = fun(X) -> {K, framed(X)} end,
    Leaf = fun(X) -> {K, X} end,
    Named = fun framed/1,
    External = fun ?OTHER:id/1,
    Back = fun ?MODULE:long/1,
    Nif = fun erlang:integer_to_binary/1,
    ok = each_position(Local, 1, {k, 1}),
    ok = each_position(Leaf, 2, {k, 2}),
    ok = each_position(Named, 3, 3),
    ok = each_position(External, 4, 4),
    ok = each_position(Back, 1500, 1500),
    ok = each_position(Nif, 6, <<"6">>),
    {error, g} = ?OTHER:caught(fun(X) -> tail_raise(X) end, g),
    ok.

each_position(F, X, R) ->
    R = F(X),
    R = tail_fun(F, X),
    {fun_result, R} = fun_result(F, X),
    {called, R} = ?OTHER:call_fun(F, X),
    R = ?OTHER:tail_call_fun(F, X),
    {called, R} = tail_other_call_fun(F, X),
    R = tail_other_tail_call_fun(F, X),
    R = nested_fun(fun(Y) -> tail_fun(F, Y) end, X),
    ok.

tail_fun(F, X) -> F(X).

fun_result(F, X) ->
    R = F(X),
    {fun_result, R}.

tail_other_call_fun(F, X) -> ?OTHER:call_fun(F, X).

tail_other_tail_call_fun(F, X) -> ?OTHER:tail_call_fun(F, X).

nested_fun(F, X) ->
    G = fun(Y) -> F(Y) end,
    R = G(X),
    R.

test_apply() ->
    ok = apply_each_position(?MODULE, frameless, 1, 1),
    ok = apply_each_position(?MODULE, framed, 2, 2),
    ok = apply_each_position(?MODULE, long, 1500, 1500),
    ok = apply_each_position(?OTHER, id, 4, 4),
    ok = apply_each_position(erlang, integer_to_binary, 5, <<"5">>),
    {error, h} =
        try
            tail_apply(?MODULE, raise, h)
        catch
            error:h -> {error, h}
        end,
    ok.

apply_each_position(M, F, X, R) ->
    R = M:F(X),
    R = apply(M, F, [X]),
    R = tail_apply(M, F, X),
    R = tail_apply_framed(M, F, X),
    {applied, R} = apply_result(M, F, X),
    {back, R} = ?OTHER:call_back(M, F, X),
    R = ?OTHER:tail_call_back(M, F, X),
    ok.

tail_apply(M, F, X) -> M:F(X).

tail_apply_framed(M, F, X) ->
    X = framed(X),
    M:F(X).

apply_result(M, F, X) ->
    R = M:F(X),
    {applied, R}.

%% The functions of the stack trace are found from the return addresses
test_stacktrace() ->
    Leaf = stacktrace(fun stack/1, leaf),
    ok = same_functions([{?MODULE, stack}, {?MODULE, stacktrace}], Leaf),
    Calls = stacktrace(fun stack/1, calls),
    ok = same_functions(
        [{?MODULE, only_zero}, {?MODULE, through}, {?MODULE, stack}, {?MODULE, stacktrace}], Calls
    ),
    Other = stacktrace(fun stack/1, other),
    ok = same_functions(
        [
            {?MODULE, only_zero},
            {?MODULE, through},
            {?MODULE, stack},
            {?OTHER, call_back},
            {?MODULE, stack},
            {?MODULE, stacktrace}
        ],
        Other
    ),
    ok.

stacktrace(F, X) ->
    try F(X) of
        _ -> error(not_raised)
    catch
        error:_:Stacktrace -> Stacktrace
    end.

stack(leaf) ->
    error(leaf);
stack(calls) ->
    X = through(?MODULE:id(1)),
    {stack, X};
stack(other) ->
    X = ?OTHER:call_back(?MODULE, stack, calls),
    {stack, X};
stack(waiting) ->
    X = raise_while_waiting(make_ref()),
    {stack, X}.

%% Emulated code, and native code of most platforms, omit the functions called by
%% one that has no stack frame, and repeat those that catch exceptions.
same_functions(Expected, Stacktrace) when is_list(Stacktrace) ->
    Functions = [{M, F} || {M, F, _, _} <- Stacktrace],
    case is_exact() of
        true -> prefix(Expected, Functions);
        false -> in_order(Functions, Expected)
    end;
same_functions(_Expected, undefined) ->
    % AtomVM without stack traces
    ok.

prefix([], _) -> ok;
prefix([H | T1], [H | T2]) -> prefix(T1, T2).

in_order(_, []) -> ok;
in_order([H | T1], [H | T2]) -> in_order(T1, [H | T2]);
in_order([{?MODULE, F} | _], _) when F =:= test_stacktrace; F =:= test_all; F =:= start -> ok;
in_order(L, [_ | T2]) -> in_order(L, T2).

is_exact() ->
    case erlang:system_info(machine) of
        "BEAM" ->
            true;
        _ ->
            uses_return_addresses(erlang:system_info(system_architecture)) andalso
                erlang:system_info(emu_flavor) =:= jit andalso
                not atomvm:module_set_emulated(?MODULE)
    end.

uses_return_addresses(<<"aarch64", _/binary>>) -> true;
uses_return_addresses(<<"arm64", _/binary>>) -> true;
uses_return_addresses(_) -> false.

lists_seq(0) -> [];
lists_seq(N) -> [N | lists_seq(N - 1)].

id(X) -> X.
