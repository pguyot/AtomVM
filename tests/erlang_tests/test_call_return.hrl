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

% Calls and returns between functions with and without a stack frame, of the
% same module, of another module (PEER), of native functions and of funs. The
% peer has the same functions in the other direction, see call_return_peer.hrl.

% Everything is exported so that the compiler does not infer from the callers
% what functions are called with and return.
-compile([export_all, nowarn_export_all]).

test() ->
    Pid = spawn_opt(fun() -> loop() end, []),
    Pid ! first,
    Pid ! second,
    ok = test_deep_recursion(),
    ok = test_deep_recursion_peer(Pid),
    ok = test_tail_call_peer(),
    ok = test_bounce(),
    ok = test_long_callee(),
    ok = test_funs(),
    ok = test_apply(),
    ok = test_trap(Pid),
    ok = test_trap_peer(Pid),
    ok = test_trap_funs(Pid),
    ok = test_trap_apply(Pid),
    ok = test_catch(),
    ok = test_catch_peer(),
    ok = test_stacktrace(),
    ok = test_stacktrace_peer(),
    ok = test_stacktrace_nif(),
    Pid ! stop,
    0.

loop() ->
    receive
        stop -> ok
    end.

id(X) -> X.

wrap(X) -> {ok, id(X)}.

add(X, Y) -> X + Y.

add_framed(X, Y) ->
    {ok, Z} = wrap(Y),
    X + Z.

%%-----------------------------------------------------------------------------
%% Deep recursion
%%-----------------------------------------------------------------------------

test_deep_recursion() ->
    N = 5000,
    Expected = sum(N, 0),
    {Expected, N} = deep_local(N, fun() -> erlang:garbage_collect() end),
    {Expected, N} = deep_local(N, fun() -> busy_done = ?PEER:busy(5000) end),
    ok.

sum(0, Acc) -> Acc;
sum(N, Acc) -> sum(N - 1, Acc + N).

deep_local(0, Bottom) ->
    Bottom(),
    {0, 0};
deep_local(N, Bottom) ->
    Data = {id(N), [N]},
    {Sum, Count} = deep_local(N - 1, Bottom),
    % Collect garbage a few times on the way back as well
    maybe_collect(N rem 1000),
    {M, [M]} = Data,
    {Sum + M, Count + 1}.

maybe_collect(0) -> erlang:garbage_collect();
maybe_collect(_) -> ok.

% Frames of both modules
test_deep_recursion_peer(Pid) ->
    2000 = ?PEER:deep(1000, fun(Acc) -> id(Acc) end, 0),
    2001 = deep(1001, fun(Acc) -> collect(Acc) end, 0) - 1,
    2002 = deep(1001, fun(Acc) -> trap(Pid, Acc) end, 0),
    ok.

collect(Acc) ->
    erlang:garbage_collect(),
    Acc.

trap(Pid, Acc) ->
    {message_queue_len, 2} = erlang:process_info(Pid, message_queue_len),
    Acc.

deep(0, Bottom, Acc) ->
    Bottom(Acc);
deep(N, Bottom, Acc) ->
    Data = [N, {N}],
    Result = ?PEER:deep(N - 1, Bottom, Acc + 1),
    [N, {N}] = Data,
    Result + 1.

%%-----------------------------------------------------------------------------
%% Last calls to the other module, returning to this one
%%-----------------------------------------------------------------------------

test_tail_call_peer() ->
    A = id({a}),
    3 = tail_to_peer(1, 2),
    7 = tail_to_peer_framed(3, 4),
    {a} = A,
    {3, 3, 1} = ?PEER:local_then_main(1, 2),
    {main, 11, 5} = ?PEER:main_then_return(5, 6),
    {a} = A,
    ok.

tail_to_peer(X, Y) ->
    ?PEER:add(X, Y).

tail_to_peer_framed(X, Y) ->
    {ok, Z} = wrap(Y),
    ?PEER:add_framed(X, Z).

test_bounce() ->
    Data = id([1, 2]),
    even = bounce(10, even),
    odd = bounce(11, odd),
    many = bounce(3001, many),
    from_peer = ?PEER:bounce(3000, from_peer),
    [1, 2] = Data,
    ok.

bounce(0, Result) ->
    Result;
bounce(N, Result) ->
    ?PEER:bounce(N - 1, Result).

% The process is scheduled out in the callee
test_long_callee() ->
    Data = id([1, 2]),
    busy_done = busy_peer(3000),
    [1, 2] = Data,
    ok.

busy_peer(N) ->
    ?PEER:busy(N).

%%-----------------------------------------------------------------------------
%% Funs
%%-----------------------------------------------------------------------------

double(X) -> 2 * X.

double_framed(X) ->
    {ok, Y} = wrap(X),
    2 * Y.

test_funs() ->
    Ten = id(10),
    Local = fun(X) -> X + Ten end,
    LocalFramed = fun(X) -> add_framed(id(X), Ten) end,
    ToPeer = fun(X) -> ?PEER:add(X, Ten) end,
    [15, 15, 15, 15, 10, 10, 10, "ok"] = [
        call_fun(F, A)
     || {F, A} <- [
            {Local, 5},
            {LocalFramed, 5},
            {ToPeer, 5},
            {?PEER:make_fun(10), 5},
            {fun double/1, 5},
            {fun ?MODULE:double/1, 5},
            {fun ?MODULE:double_framed/1, 5},
            {fun erlang:atom_to_list/1, ok}
        ]
    ],
    [15, 15, 15, 15, 10, 10, 10, "ok"] = [
        call_fun_last(F, A)
     || {F, A} <- [
            {Local, 5},
            {LocalFramed, 5},
            {ToPeer, 5},
            {?PEER:make_fun(10), 5},
            {fun double/1, 5},
            {fun ?MODULE:double/1, 5},
            {fun ?MODULE:double_framed/1, 5},
            {fun erlang:atom_to_list/1, ok}
        ]
    ],
    {called, 15, 5} = ?PEER:call_fun(Local, 5),
    {called, 15, 5} = ?PEER:call_fun(LocalFramed, 5),
    {called, 15, 5} = ?PEER:call_fun(ToPeer, 5),
    {called, 15, 5} = ?PEER:call_fun(?PEER:make_fun(10), 5),
    {called, 10, 5} = ?PEER:call_fun(fun ?MODULE:double_framed/1, 5),
    {called, "ok", ok} = ?PEER:call_fun(fun erlang:atom_to_list/1, ok),
    15 = ?PEER:call_fun_last(Local, 5),
    15 = ?PEER:call_fun_last(LocalFramed, 5),
    15 = ?PEER:call_fun_last(ToPeer, 5),
    15 = ?PEER:call_fun_last(?PEER:make_fun(10), 5),
    10 = ?PEER:call_fun_last(fun ?MODULE:double_framed/1, 5),
    "ok" = ?PEER:call_fun_last(fun erlang:atom_to_list/1, ok),
    10 = Ten,
    ok.

call_fun(Fun, X) ->
    {ok, Fun2} = wrap(Fun),
    Result = Fun2(X),
    id(Result).

call_fun_last(Fun, X) ->
    Fun(X).

%%-----------------------------------------------------------------------------
%% apply
%%-----------------------------------------------------------------------------

test_apply() ->
    Main = id(?MODULE),
    Peer = id(?PEER),
    Erlang = id(erlang),
    [10, 10] = [apply_middle(Main, F, 5) || F <- [double, double_framed]],
    [10, 10] = [apply_tail(Main, F, 5) || F <- [double, double_framed]],
    [10, 10] = [apply_tail_framed(Main, F, 5) || F <- [double, double_framed]],
    [10, 10] = [?PEER:apply_tail(Main, F, 5) || F <- [double, double_framed]],
    [10, 10] = [?PEER:apply_tail_framed(Main, F, 5) || F <- [double, double_framed]],
    busy_done = apply_middle(Peer, busy, 2),
    busy_done = apply_tail(Peer, busy, 2),
    busy_done = apply_tail_framed(Peer, busy, 2),
    "ok" = apply_middle(Erlang, atom_to_list, ok),
    "ok" = apply_tail(Erlang, atom_to_list, ok),
    "ok" = apply_tail_framed(Erlang, atom_to_list, ok),
    "ok" = ?PEER:apply_tail(Erlang, atom_to_list, ok),
    "ok" = ?PEER:apply_tail_framed(Erlang, atom_to_list, ok),
    ok.

apply_middle(M, F, X) ->
    Y = id(X),
    Result = M:F(Y),
    id(Result).

apply_tail(M, F, X) ->
    M:F(X).

apply_tail_framed(M, F, X) ->
    {ok, Y} = wrap(X),
    M:F(Y).

%%-----------------------------------------------------------------------------
%% Native functions that wait for a signal: process_info/2 on another process
%%-----------------------------------------------------------------------------

test_trap(Pid) ->
    A = id({a, Pid}),
    {message_queue_len, 2} = queue_len(Pid),
    {message_queue_len, 2} = queue_len_framed(Pid),
    {{message_queue_len, 2}, Pid} = queue_len_middle(Pid),
    {a, Pid} = A,
    ok.

queue_len(Pid) ->
    erlang:process_info(Pid, message_queue_len).

queue_len_framed(Pid) ->
    {ok, P} = wrap(Pid),
    erlang:process_info(P, message_queue_len).

queue_len_middle(Pid) ->
    Result = erlang:process_info(Pid, message_queue_len),
    {Result, id(Pid)}.

test_trap_peer(Pid) ->
    A = id({a, Pid}),
    {message_queue_len, 2} = ?PEER:queue_len(Pid),
    {message_queue_len, 2} = ?PEER:queue_len_framed(Pid),
    {message_queue_len, 2} = queue_len_of_peer(Pid),
    {message_queue_len, 2} = queue_len_of_peer_framed(Pid),
    {of_main, {message_queue_len, 2}} = ?PEER:queue_len_of_main(Pid),
    {of_main, {message_queue_len, 2}} = ?PEER:queue_len_of_main_framed(Pid),
    {a, Pid} = A,
    ok.

queue_len_of_peer(Pid) ->
    ?PEER:queue_len(Pid).

queue_len_of_peer_framed(Pid) ->
    {ok, P} = wrap(Pid),
    ?PEER:queue_len_framed(P).

test_trap_funs(Pid) ->
    A = id({a, Pid}),
    Funs = [
        fun(P) -> erlang:process_info(P, message_queue_len) end,
        fun ?MODULE:queue_len_framed/1,
        fun ?PEER:queue_len_framed/1,
        ?PEER:make_trapping_fun()
    ],
    Expected = [{message_queue_len, 2} || _ <- Funs],
    Expected = [call_fun(F, Pid) || F <- Funs],
    Expected = [call_fun_last(F, Pid) || F <- Funs],
    Expected = [?PEER:call_fun_last(F, Pid) || F <- Funs],
    Expected = [
        begin
            {called, Result, Pid} = ?PEER:call_fun(F, Pid),
            Result
        end
     || F <- Funs
    ],
    ProcessInfo = fun erlang:process_info/2,
    {message_queue_len, 2} = ProcessInfo(Pid, message_queue_len),
    {message_queue_len, 2} = call_fun_last(ProcessInfo, Pid, message_queue_len),
    {a, Pid} = A,
    ok.

call_fun_last(Fun, X, Y) ->
    Fun(X, Y).

test_trap_apply(Pid) ->
    A = id({a, Pid}),
    Erlang = id(erlang),
    ProcessInfo = id(process_info),
    {{message_queue_len, 2}, Pid} = apply_trap(Erlang, ProcessInfo, Pid),
    {message_queue_len, 2} = apply_trap_tail(Erlang, ProcessInfo, Pid),
    {message_queue_len, 2} = apply_trap_tail_framed(Erlang, ProcessInfo, Pid),
    [{message_queue_len, 2}, {message_queue_len, 2}] =
        [apply_tail_framed(id(?PEER), F, Pid) || F <- [queue_len, queue_len_framed]],
    [{message_queue_len, 2}, {message_queue_len, 2}] =
        [?PEER:apply_tail_framed(id(?MODULE), F, Pid) || F <- [queue_len, queue_len_framed]],
    {a, Pid} = A,
    ok.

apply_trap(M, F, Pid) ->
    Result = M:F(Pid, message_queue_len),
    {Result, id(Pid)}.

apply_trap_tail(M, F, Pid) ->
    M:F(Pid, message_queue_len).

apply_trap_tail_framed(M, F, Pid) ->
    {ok, P} = wrap(Pid),
    M:F(P, message_queue_len).

%%-----------------------------------------------------------------------------
%% Exceptions
%%-----------------------------------------------------------------------------

raise_framed(Class, Reason) ->
    raise_local(Class, id(Reason)),
    not_raised.

raise_tail(Class, Reason) ->
    raise_local(Class, Reason).

raise_local(throw, Reason) -> throw(Reason);
raise_local(error, Reason) -> error(Reason);
raise_local(exit, Reason) -> exit(Reason);
raise_local(none, Reason) -> Reason.

raise_at_depth(0, Class, Reason) ->
    raise_local(Class, Reason);
raise_at_depth(N, Class, Reason) ->
    raise_at_depth(N - 1, Class, Reason),
    N.

test_catch() ->
    A = id({a}),
    lists_foreach(
        fun(Class) ->
            {caught, reason} = catch_class(Class, fun() -> raise_framed(Class, reason) end),
            {caught, reason} = catch_class(Class, fun() -> raise_tail(Class, reason) end),
            {caught, reason} = catch_class(Class, fun() -> raise_at_depth(500, Class, reason) end)
        end,
        [throw, error, exit]
    ),
    {a} = A,
    ok.

catch_class(Class, Fun) ->
    X = id([Class]),
    Result =
        try
            Fun()
        catch
            Class:Reason -> {caught, Reason}
        end,
    [Class] = X,
    3 = add_framed(1, 2),
    Result.

lists_foreach(_Fun, []) ->
    ok;
lists_foreach(Fun, [H | T]) ->
    Fun(H),
    lists_foreach(Fun, T).

test_catch_peer() ->
    A = id({a}),
    lists_foreach(
        fun(Class) ->
            {caught, reason} = catch_class(Class, fun() -> ?PEER:raise(Class, reason) end),
            {caught, reason} = catch_class(Class, fun() -> ?PEER:raise_framed(Class, reason) end),
            {caught, reason} = catch_class(Class, fun() ->
                [?PEER:raise_from_main(Class, reason)]
            end),
            {{caught, Class, reason}, reason, 3} = ?PEER:catch_main(Class, reason),
            {caught, reason} = catch_class(Class, fun() ->
                id(deep(101, fun(_) -> raise_framed(Class, reason) end, 0))
            end)
        end,
        [throw, error, exit]
    ),
    {a} = A,
    ok.

%%-----------------------------------------------------------------------------
%% Stack traces
%%
%% All the functions that raise have a stack frame.
%%-----------------------------------------------------------------------------

test_stacktrace() ->
    ok = expect_trace(fun() -> id(frame1(fun ?MODULE:raise_here/1)) end, [
        {?MODULE, raise_here, 1},
        {?MODULE, frame2, 1},
        {?MODULE, frame1, 1}
    ]),
    % The last call of a function is not in the trace, with a frame or without
    ok = expect_trace(fun() -> id(frame1(fun ?MODULE:raise_last/1)) end, [
        {?MODULE, raise_here, 1},
        {?MODULE, frame2, 1},
        {?MODULE, frame1, 1}
    ]),
    ok = expect_trace(fun() -> id(frame1(fun ?MODULE:raise_last_framed/1)) end, [
        {?MODULE, raise_here, 1},
        {?MODULE, frame2, 1},
        {?MODULE, frame1, 1}
    ]),
    ok = expect_trace(fun() -> id(recurse(3)) end, [
        {?MODULE, raise_here, 1},
        {?MODULE, recurse, 1}
    ]),
    ok = expect_trace(fun() -> id(apply_middle(id(?MODULE), id(raise_here), reason)) end, [
        {?MODULE, raise_here, 1},
        {?MODULE, apply_middle, 3}
    ]),
    ok = expect_trace(fun() -> id(apply_tail_framed(id(?MODULE), id(recurse), 1)) end, [
        {?MODULE, raise_here, 1},
        {?MODULE, recurse, 1}
    ]),
    ok.

% The first clause is there so that the compiler does not know that this
% function always raises: it would make all calls to it last calls. It has to be
% called with something the compiler does not know either.
raise_here(none) ->
    none;
raise_here(Reason) ->
    X = id(Reason),
    error(X).

raise_last(Reason) ->
    raise_here(Reason).

raise_last_framed(Reason) ->
    {ok, X} = wrap(Reason),
    raise_here(X).

frame1(Fun) ->
    Result = frame2(Fun),
    {frame1, Result}.

frame2(Fun) ->
    Result = Fun(reason),
    {frame2, Result}.

recurse(0) ->
    Result = raise_here(?MODULE:id(reason)),
    {0, Result};
recurse(N) ->
    Result = recurse(N - 1),
    {N, Result}.

test_stacktrace_peer() ->
    ok = expect_trace(fun() -> id(frame1(fun ?PEER:raise_here/1)) end, [
        {?PEER, raise_here, 1},
        {?MODULE, frame2, 1},
        {?MODULE, frame1, 1}
    ]),
    % The last call of a function to the other module
    ok = expect_trace(fun() -> id(frame1(fun ?MODULE:raise_peer/1)) end, [
        {?PEER, raise_here, 1},
        {?MODULE, frame2, 1},
        {?MODULE, frame1, 1}
    ]),
    ok = expect_trace(fun() -> id(frame1(fun ?MODULE:raise_peer_framed/1)) end, [
        {?PEER, raise_here, 1},
        {?MODULE, frame2, 1},
        {?MODULE, frame1, 1}
    ]),
    % Raised here, through a function of the other module
    ok = expect_trace(fun() -> id(?PEER:call_fun(fun ?MODULE:raise_here/1, reason)) end, [
        {?MODULE, raise_here, 1},
        {?PEER, call_fun, 2}
    ]),
    ok = expect_trace(fun() -> id(frame1(fun ?MODULE:raise_through_peer/1)) end, [
        {?MODULE, raise_here, 1},
        {?PEER, call_fun, 2},
        {?MODULE, raise_through_peer, 1},
        {?MODULE, frame2, 1},
        {?MODULE, frame1, 1}
    ]),
    ok.

raise_peer(Reason) ->
    ?PEER:raise_here(Reason).

raise_peer_framed(Reason) ->
    {ok, X} = wrap(Reason),
    ?PEER:raise_here(X).

raise_through_peer(Reason) ->
    Result = ?PEER:call_fun(fun ?MODULE:raise_here/1, Reason),
    {through_peer, Result}.

% The callers of the function that calls the native function. That function
% itself is in the trace on BEAM, but not with AtomVM.
test_stacktrace_nif() ->
    ok = expect_trace(
        fun() -> id(frame1(fun ?MODULE:badarg_framed/1)) end,
        [
            {erlang, atom_to_list, 1},
            {?MODULE, frame2, 1},
            {?MODULE, frame1, 1}
        ],
        [{?MODULE, badarg_framed, 1}]
    ),
    ok = expect_trace(
        fun() -> id(frame1(fun ?PEER:badarg_framed/1)) end,
        [
            {erlang, atom_to_list, 1},
            {?MODULE, frame2, 1},
            {?MODULE, frame1, 1}
        ],
        [{?PEER, badarg_framed, 1}]
    ),
    ok.

badarg_framed(_Reason) ->
    L = erlang:atom_to_list(id(1)),
    {L, []}.

%% The trace starts with the expected functions. A function that called itself
%% is there once, as on BEAM.
expect_trace(Fun, Expected) ->
    expect_trace(Fun, Expected, []).

expect_trace(Fun, Expected, Ignored) ->
    try
        Fun(),
        error(not_raised)
    catch
        error:Reason:Stacktrace when Reason =:= reason; Reason =:= badarg ->
            check_trace(Stacktrace, Expected, Ignored)
    end.

%% AtomVM built without stack traces
check_trace(undefined, _Expected, _Ignored) ->
    ok;
check_trace(Stacktrace, Expected, Ignored) ->
    MFAs = [{M, F, arity(A)} || {M, F, A, _} <- Stacktrace],
    Trace = remove_duplicates([MFA || MFA <- MFAs, [MFA] =/= Ignored]),
    case starts_with(Trace, Expected) of
        true ->
            ok;
        false ->
            erlang:display({expected, Expected, got, Trace}),
            error(unexpected_trace)
    end.

arity(Args) when is_list(Args) -> length(Args);
arity(Arity) -> Arity.

remove_duplicates([H, H | T]) -> remove_duplicates([H | T]);
remove_duplicates([H | T]) -> [H | remove_duplicates(T)];
remove_duplicates([]) -> [].

starts_with(_, []) -> true;
starts_with([H | T1], [H | T2]) -> starts_with(T1, T2);
starts_with(_, _) -> false.
