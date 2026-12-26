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
% Calls of NIFs that collect garbage, raise, wait, get terms that are in heap
% fragments, or kill the process: native code may do these calls by itself. Each
% is done where the function continues after the NIF ("called"), and where the NIF
% is the last call of a function that has no stack frame ("only") or that has one
% ("last").

-module(test_nif_call).

-export([start/0, id/1, integer_only/1, integer_last/1, kill_only/1, kill_last/1]).

start() ->
    ok = test_all(),
    Self = self(),
    Pids = [
        spawn_opt(
            fun() ->
                ok = test_all(),
                Self ! {self(), done}
            end,
            [link | Options]
        )
     || Options <- [
            [],
            [{fullsweep_after, 0}],
            [{min_heap_size, 10}],
            [{min_heap_size, 5000}]
            | no_room_options(erlang:system_info(machine))
        ]
    ],
    [
        receive
            {Pid, done} -> ok
        end
     || Pid <- Pids
    ],
    0.

%% erlang:garbage_collect/0 leaves no room in the heap with this strategy, so any
%% NIF that is called after it and needs some collects. It leaves some with others.
no_room_options("BEAM") -> [];
no_room_options(_) -> [[{atomvm_heap_growth, minimum}]].

test_all() ->
    ok = test_collect(60),
    ok = test_result(1500),
    ok = test_raise(),
    ok = test_raise_after_collect(30),
    ok = test_wait(40),
    ok = test_fragment(30),
    ok = test_first_function(),
    ok = test_killed(),
    ok = test_out_of_memory(erlang:system_info(machine)),
    ok.

%% The NIF has four arguments, which are terms of the heap, and the function has
%% terms on the stack. There is little room left in the heap after
%% erlang:garbage_collect/0, or none (see no_room_options/1), so the NIF collects.
test_collect(0) ->
    ok;
test_collect(N) ->
    Tuple = {N, [N]},
    String = integer_to_list(N),
    Map = #{N => Tuple},
    Float = N / 4,
    Subject = subject(N),
    Pattern = <<",", (N rem 7)>>,
    Replacement = list_to_binary([$; | String]),
    Options = [global || _ <- [Tuple]],
    Expected = expected(N, Replacement),
    true = erlang:garbage_collect(),
    Expected = binary:replace(Subject, Pattern, Replacement, Options),
    Expected = replace_only(Subject, Pattern, Replacement, Options),
    Expected = replace_last(Subject, Pattern, Replacement, Options),
    [Expected, Expected, Expected] = [
        F(Subject, Pattern, Replacement, Options)
     || F <- [fun binary:replace/4, fun replace_only/4, fun replace_last/4]
    ],
    {N, [N]} = Tuple,
    N = list_to_integer(String),
    #{N := {N, [N]}} = Map,
    true = Float * 4 == N,
    [global] = Options,
    test_collect(N - 1).

subject(N) ->
    list_to_binary([[integer_to_list(I), $,, N rem 7] || I <- lists_seq(N)]).

expected(N, Replacement) ->
    list_to_binary([[integer_to_list(I), Replacement] || I <- lists_seq(N)]).

replace_only(Subject, Pattern, Replacement, Options) ->
    binary:replace(Subject, Pattern, Replacement, Options).

% The frame has more terms than the arguments of the last call
replace_last(Subject, Pattern, Replacement, Options) ->
    Copy = ?MODULE:id({Subject, Pattern}),
    true = erlang:garbage_collect(),
    {Subject, Pattern} = Copy,
    binary:replace(Subject, Pattern, Replacement, Options).

%% What the NIF returns is used at once. There are more calls than a time slice has
%% reductions, so the process is scheduled out in all places.
test_result(0) ->
    ok;
test_result(N) ->
    N = list_to_integer(binary_to_list(integer_to_binary(N))),
    N = list_to_integer(binary_to_list(integer_only(N))),
    N = list_to_integer(binary_to_list(integer_last(N))),
    {N, Binary, N} = {N, integer_to_binary(N), N},
    Binary = integer_last(N),
    test_result(N - 1).

integer_only(N) -> integer_to_binary(N).

integer_last(N) ->
    N = ?MODULE:id(N),
    integer_to_binary(N).

%% An error has the function that calls the NIF, and the line of the call, whatever
%% the kind of call
test_raise() ->
    Kept = {kept, [?MODULE:id(1)]},
    ok = raised(raise_called, fun raise_called/1),
    ok = raised(raise_only, fun raise_only/1),
    ok = raised(raise_last, fun raise_last/1),
    {kept, [1]} = Kept,
    % More errors than a time slice has reductions
    ok = raise_many(1100),
    ok.

raise_called(X) ->
    Kept = [X],
    List = binary_to_list(X),
    {Kept, List}.

raise_only(X) -> binary_to_list(X).

raise_last(X) ->
    X = ?MODULE:id(X),
    binary_to_list(X).

line_of(raise_only) -> ?LINE - 6;
line_of(raise_last) -> ?LINE - 3;
line_of(raise_called) -> ?LINE - 11.

raised(Function, Fun) ->
    NotBinary = ?MODULE:id([Function]),
    Stacktrace =
        try Fun(NotBinary) of
            _ -> error(not_raised)
        catch
            error:badarg:S -> S
        end,
    [Function] = NotBinary,
    ok = check_stacktrace(Function, Stacktrace).

% The first one may be the NIF
check_stacktrace(Function, [{erlang, binary_to_list, _, _} | T]) ->
    check_stacktrace(Function, T);
check_stacktrace(Function, [{?MODULE, Function, 1, Location} | T]) ->
    Line = line_of(Function),
    Line = location_line(Location),
    ok = has_function(raised, T);
check_stacktrace(raise_called, [_ | _] = Stacktrace) ->
    % Except on aarch64, AtomVM only has the NIF and the functions that called the
    % one that calls it
    false = is_exact(),
    ok = has_function(raised, Stacktrace);
check_stacktrace(_Function, undefined) ->
    % AtomVM without stack traces
    ok.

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

location_line([{line, Line} | _]) -> Line;
location_line([_ | T]) -> location_line(T).

has_function(Function, [{?MODULE, Function, _, _} | _]) -> ok;
has_function(Function, [_ | T]) -> has_function(Function, T).

raise_many(0) ->
    ok;
raise_many(N) ->
    X = [N],
    caught = catch_raise(fun raise_only/1, X),
    caught = catch_raise(fun raise_last/1, X),
    caught = catch_raise(fun raise_called/1, X),
    [N] = X,
    raise_many(N - 1).

catch_raise(Fun, X) ->
    try
        Fun(X)
    catch
        error:badarg -> caught
    end.

%% The error comes from a NIF that is called after another one has collected, with
%% the handler in the function that calls it, below terms that have moved
test_raise_after_collect(0) ->
    ok;
test_raise_after_collect(N) ->
    Tuple = {N, [N]},
    Reason = {reason, integer_to_list(N)},
    Caught =
        try
            true = erlang:garbage_collect(),
            raise_reason(Reason, Tuple)
        catch
            throw:R -> {thrown, R}
        end,
    {thrown, Reason} = Caught,
    {N, [N]} = Tuple,
    test_raise_after_collect(N - 1).

% Unlike throw/1, the compiler does not know that this NIF never returns
raise_reason(Reason, Tuple) ->
    Copy = ?MODULE:id([Tuple]),
    true = erlang:garbage_collect(),
    [Tuple] = Copy,
    erlang:raise(throw, Reason, []).

%% The NIF waits for the answer of another process
test_wait(N) ->
    Pid = spawn_opt(fun wait_stop/0, [link]),
    ok = test_wait(Pid, N),
    Pid ! {self(), stop},
    receive
        {Pid, stopped} -> ok
    end.

wait_stop() ->
    receive
        {From, stop} -> From ! {self(), stopped}
    end.

test_wait(_Pid, 0) ->
    ok;
test_wait(Pid, N) ->
    Tuple = {N, [N]},
    {message_queue_len, 0} = erlang:process_info(Pid, message_queue_len),
    {message_queue_len, 0} = queue_len_only(Pid),
    {message_queue_len, 0} = queue_len_last(Pid),
    {N, [N]} = Tuple,
    test_wait(Pid, N - 1).

queue_len_only(Pid) -> erlang:process_info(Pid, message_queue_len).

queue_len_last(Pid) ->
    Copy = ?MODULE:id([Pid]),
    true = erlang:garbage_collect(),
    [Pid] = Copy,
    erlang:process_info(Pid, message_queue_len).

%% With native code, these integers are in heap fragments when the NIF is called.
%% lists:reverse/2 returns its second argument if the first one is empty.
test_fragment(0) ->
    ok;
test_fragment(N) ->
    Tuple = {N, [N]},
    Empty = ?MODULE:id([]),
    Integer = lists:reverse(Empty, 16#0FFFFFFFFFFFFFFF),
    Integer2 = fragment_only(Empty),
    Integer3 = fragment_last(Empty),
    true = erlang:garbage_collect(),
    [1152921504606846975, 2305843009213693952, -4611686018427387904] = [
        ?MODULE:id(I)
     || I <- [Integer, Integer2, Integer3]
    ],
    <<"1152921504606846974">> = integer_to_binary(16#0FFFFFFFFFFFFFFE),
    {error, badarg} =
        try
            {ok, lists:reverse(Tuple, 16#0FFFFFFFFFFFFFFD)}
        catch
            error:badarg -> {error, badarg}
        end,
    {N, [N]} = Tuple,
    test_fragment(N - 1).

fragment_only(Empty) -> lists:reverse(Empty, 16#2000000000000000).

fragment_last(Empty) ->
    Copy = ?MODULE:id({Empty}),
    true = erlang:garbage_collect(),
    {Empty} = Copy,
    lists:reverse(Empty, -16#4000000000000000).

%% The function that calls the NIF last is the first one of a process, or is
%% called with apply: it does not return to an instruction that follows a call.
test_first_function() ->
    [
        begin
            {Pid, Monitor} = spawn_opt(?MODULE, Function, [17], [monitor]),
            normal =
                receive
                    {'DOWN', Monitor, process, Pid, Reason} -> Reason
                end,
            <<"17">> = apply(?MODULE, Function, [17]),
            {applied, <<"17">>} = {applied, ?MODULE:Function(17)}
        end
     || Function <- [integer_only, integer_last]
    ],
    ok.

%% The NIF kills the process that calls it
test_killed() ->
    Self = self(),
    ok = killed(fun() ->
        exit(self(), kill),
        Self ! still_alive
    end),
    ok = killed(fun() ->
        ?MODULE:kill_only(self()),
        Self ! still_alive
    end),
    ok = killed(fun() ->
        ?MODULE:kill_last(self()),
        Self ! still_alive
    end),
    % As the last call of the first function of the process
    ok = killed(fun() -> exit(self(), kill) end),
    receive
        still_alive -> error(still_alive)
    after 0 -> ok
    end.

killed(Fun) ->
    {Pid, Monitor} = spawn_opt(Fun, [monitor]),
    receive
        {'DOWN', Monitor, process, Pid, killed} -> ok
    end.

kill_only(Pid) -> exit(Pid, kill).

kill_last(Pid) ->
    Copy = ?MODULE:id({Pid}),
    true = erlang:garbage_collect(),
    {Pid} = Copy,
    exit(Pid, kill).

%% The heap of the process cannot have what the NIF returns. This is an error with
%% AtomVM, and BEAM kills the process.
test_out_of_memory("BEAM") ->
    ok;
test_out_of_memory(_) ->
    Binary = list_to_binary([$a || _ <- lists_seq(5000)]),
    Self = self(),
    {Pid, Monitor} = spawn_opt(
        fun() ->
            Kept = {self(), [Self]},
            {error, out_of_memory} = to_list(fun(B) -> [first | binary_to_list(B)] end, Binary),
            {error, out_of_memory} = to_list(fun raise_only/1, Binary),
            {error, out_of_memory} = to_list(fun raise_last/1, Binary),
            {ok, "abc"} = to_list(fun raise_last/1, <<"abc">>),
            Self ! Kept
        end,
        [monitor, {max_heap_size, 1000}]
    ),
    receive
        {Pid, [Self]} -> ok;
        {'DOWN', Monitor, process, Pid, Reason} -> error(Reason)
    end,
    true = demonitor(Monitor, [flush]),
    ok.

to_list(Fun, Binary) ->
    try
        {ok, Fun(Binary)}
    catch
        error:out_of_memory -> {error, out_of_memory}
    end.

lists_seq(0) -> [];
lists_seq(N) -> [N | lists_seq(N - 1)].

id(X) -> X.
