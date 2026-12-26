%
% This file is part of AtomVM.
%
% Copyright 2022 Fred Dushin <fred@dushin.net>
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
-module(test_stacktrace).

-export([start/0, maybe_crash/1, maybe_badmatch/1, call_nif/1, call_call_nif/1]).
-export([consecutive_calls/2, crash/0, crash/1, id/1]).
-export([add/2, add_in_first_function/1, add_in_last_function/1]).
-export([
    throw_with_file_and_line/0,
    throw_with_other_file_and_line/0,
    throw_with_other_file_and_line_large_value/0
]).

-include("test_stacktrace.hrl").

%% First function of the module, see maybe_test_line_of_errors/0
add_in_first_function(line) -> ?LINE + 1;
add_in_first_function(X) -> X + 1.

start() ->
    ok = test_local_throw(),
    ok = test_local_error(),
    ok = test_badmatch(),
    ok = test_apply(),
    ok = test_fun(),
    ok = test_remote_throw(),
    ok = test_tail_recursive_throw(),
    ok = test_body_recursive_throw(),
    ok = test_spawned_throw(),
    ok = test_catch(),
    ok = test_nif(),
    ok = test_nif_in_try(),
    ok = test_nif_in_callee_of_callee(),
    ok = test_nif_in_nested_try(),
    ok = test_error_in_try(),
    ok = test_error_in_callee(),
    ok = maybe_test_filelineno(),
    ok = maybe_test_filelineno_other_file(),
    ok = maybe_test_filelineno_large(),
    ok = maybe_test_line_of_calls(),
    ok = maybe_test_line_of_errors(),
    0.

test_local_throw() ->
    ok =
        try
            maybe_crash(throw_me),
            fail
        catch
            throw:throw_me:Stacktrace ->
                expect_stacktrace(
                    Stacktrace,
                    [
                        {?MODULE, maybe_crash, 1},
                        {?MODULE, test_local_throw, 0},
                        {?MODULE, start, 0}
                    ]
                )
        end.

test_local_error() ->
    ok =
        try
            maybe_crash(error_me),
            fail
        catch
            error:error_me:Stacktrace ->
                expect_stacktrace(
                    Stacktrace,
                    [
                        {?MODULE, maybe_crash, 1},
                        {?MODULE, test_local_error, 0},
                        {?MODULE, start, 0}
                    ]
                )
        end.

test_badmatch() ->
    ok =
        try
            maybe_badmatch(crash_me),
            fail
        catch
            error:{badmatch, crash_me}:Stacktrace ->
                expect_stacktrace(
                    Stacktrace,
                    [
                        {?MODULE, maybe_badmatch, 1},
                        {?MODULE, test_badmatch, 0},
                        {?MODULE, start, 0}
                    ]
                )
        end.

test_remote_throw() ->
    ok =
        try
            ?MODULE:maybe_crash(throw_me),
            fail
        catch
            throw:throw_me:Stacktrace ->
                expect_stacktrace(
                    Stacktrace,
                    [
                        {?MODULE, maybe_crash, 1},
                        {?MODULE, test_remote_throw, 0},
                        {?MODULE, start, 0}
                    ]
                )
        end.

test_apply() ->
    ok =
        try
            erlang:apply(?MODULE, maybe_crash, [throw_me]),
            fail
        catch
            throw:throw_me:Stacktrace ->
                expect_stacktrace(
                    Stacktrace,
                    [
                        {?MODULE, maybe_crash, 1},
                        {?MODULE, test_apply, 0},
                        {?MODULE, start, 0}
                    ]
                )
        end.

test_fun() ->
    ok =
        try
            F = fun() -> maybe_crash(throw_me) end,
            F(),
            fail
        catch
            throw:throw_me:Stacktrace ->
                expect_stacktrace(
                    Stacktrace,
                    [
                        {?MODULE, maybe_crash, 1},
                        {?MODULE, test_fun, 0},
                        {?MODULE, start, 0}
                    ]
                )
        end.

a_tail_recursive_function(0, Msg) ->
    maybe_crash(Msg);
a_tail_recursive_function(I, Msg) ->
    a_tail_recursive_function(I - 1, Msg).

test_tail_recursive_throw() ->
    ok =
        try
            a_tail_recursive_function(5, throw_me),
            fail
        catch
            throw:throw_me:Stacktrace ->
                expect_stacktrace(
                    Stacktrace,
                    [
                        {?MODULE, maybe_crash, 1},
                        {?MODULE, test_tail_recursive_throw, 0},
                        {?MODULE, start, 0}
                    ]
                )
        end.

a_body_recursive_function(0, _Msg) ->
    ok;
a_body_recursive_function(I, Msg) ->
    case a_body_recursive_function(I - 1, Msg) of
        ok ->
            maybe_crash(Msg);
        _ ->
            error
    end.

test_body_recursive_throw() ->
    ok =
        try
            a_body_recursive_function(5, throw_me),
            fail
        catch
            throw:throw_me:Stacktrace ->
                expect_stacktrace(
                    Stacktrace,
                    [
                        {?MODULE, maybe_crash, 1},
                        {?MODULE, a_body_recursive_function, 2},
                        {?MODULE, test_body_recursive_throw, 0},
                        {?MODULE, start, 0}
                    ]
                )
        end.

test_spawned_throw() ->
    Self = self(),
    spawn_opt(
        fun() ->
            try
                do_some_stuff(blah),
                a_tail_recursive_function(5, throw_me),
                do_some_stuff(blah),
                Self ! fail
            catch
                throw:throw_me:Stacktrace ->
                    Result = expect_stacktrace(
                        Stacktrace,
                        [
                            {?MODULE, maybe_crash, 1},
                            {?MODULE, '-test_spawned_throw/0-fun-0-', 1}
                        ]
                    ),
                    Self ! Result
            end
        end,
        []
    ),
    receive
        Result ->
            erlang:display(Result),
            Result
    end.

test_catch() ->
    {'EXIT', {error_me, Stacktrace}} = (catch maybe_crash(error_me)),
    Result = expect_stacktrace(
        Stacktrace,
        [
            {?MODULE, maybe_crash, 1},
            {?MODULE, test_catch, 0},
            {?MODULE, start, 0}
        ]
    ),
    do_some_stuff(Result),
    Result.

%% A NIF is followed by the function that called it, and each function is there once,
%% also those that catch exceptions.
test_nif() ->
    Stacktrace =
        try
            ?MODULE:call_nif(not_a_binary),
            fail
        catch
            error:badarg:S -> S
        end,
    expect_start_of_stacktrace(Stacktrace, [
        {erlang, binary_to_list, 1},
        {?MODULE, call_nif, 1},
        {?MODULE, test_nif, 0},
        {?MODULE, start, 0}
    ]).

test_nif_in_try() ->
    NotABinary = ?MODULE:maybe_crash(ok),
    Stacktrace =
        try
            [binary_to_list(NotABinary) | fail]
        catch
            error:badarg:S -> S
        end,
    expect_start_of_stacktrace(Stacktrace, [
        {erlang, binary_to_list, 1},
        {?MODULE, test_nif_in_try, 0},
        {?MODULE, start, 0}
    ]).

test_nif_in_callee_of_callee() ->
    Stacktrace =
        try
            ?MODULE:call_call_nif(not_a_binary),
            fail
        catch
            error:badarg:S -> S
        end,
    expect_start_of_stacktrace(Stacktrace, [
        {erlang, binary_to_list, 1},
        {?MODULE, call_nif, 1},
        {?MODULE, call_call_nif, 1},
        {?MODULE, test_nif_in_callee_of_callee, 0},
        {?MODULE, start, 0}
    ]).

test_nif_in_nested_try() ->
    Stacktrace =
        try
            try
                ?MODULE:call_nif(not_a_binary),
                fail
            catch
                throw:_ -> fail
            end
        catch
            error:badarg:S -> S
        end,
    expect_start_of_stacktrace(Stacktrace, [
        {erlang, binary_to_list, 1},
        {?MODULE, call_nif, 1},
        {?MODULE, test_nif_in_nested_try, 0},
        {?MODULE, start, 0}
    ]).

test_error_in_try() ->
    Stacktrace =
        try
            crash_me = ?MODULE:maybe_crash(ok),
            fail
        catch
            error:{badmatch, ok}:S -> S
        end,
    expect_start_of_stacktrace(Stacktrace, [
        {?MODULE, test_error_in_try, 0},
        {?MODULE, start, 0}
    ]).

%% The function that raises has no stack frame
test_error_in_callee() ->
    Stacktrace =
        try
            ?MODULE:maybe_badmatch(crash_me),
            fail
        catch
            error:{badmatch, crash_me}:S -> S
        end,
    expect_start_of_stacktrace(Stacktrace, [
        {?MODULE, maybe_badmatch, 1},
        {?MODULE, test_error_in_callee, 0},
        {?MODULE, start, 0}
    ]).

call_nif(Term) ->
    [binary_to_list(Term) | Term].

call_call_nif(Term) ->
    [?MODULE:call_nif(Term) | Term].

maybe_test_filelineno(Fun) ->
    ok =
        try
            ?MODULE:Fun(),
            fail
        catch
            throw:{File, Line}:Stacktrace ->
                [Frame | _] = Stacktrace,
                {?MODULE, Fun, 0, AuxData} = Frame,
                case {get_value(file, AuxData), get_value(line, AuxData)} of
                    {undefined, undefined} ->
                        ok;
                    {F, L} ->
                        Ef =
                            case is_binary(F) of
                                true ->
                                    erlang:binary_to_list(F);
                                _ ->
                                    F
                            end,
                        case File == Ef andalso Line == L of
                            true ->
                                ok;
                            _ ->
                                {unexpected_file_line, F, L}
                        end
                end
        end.

maybe_test_filelineno() ->
    maybe_test_filelineno(throw_with_file_and_line).

maybe_test_filelineno_other_file() ->
    maybe_test_filelineno(throw_with_other_file_and_line).

% This test actually succeeds even if large line numbers are not supported
% because all line numbers are then disabled.
maybe_test_filelineno_large() ->
    maybe_test_filelineno(throw_with_other_file_and_line_large_value).

%% The line of a function that called another one is the one of the call, also when the
%% code of the next line starts where the call returns. The place where an error is
%% raised is exact, also at the start of a line that follows a call.
maybe_test_line_of_calls() ->
    ok = maybe_test_line_of_calls(local),
    ok = maybe_test_line_of_calls(external),
    ok = maybe_test_line_of_calls(external_with_argument),
    ok = maybe_test_line_of_calls(a_fun),
    ok = maybe_test_line_of_calls(badmatch_after_call),
    ok = maybe_test_line_of_calls(badarith_after_call),
    ok = maybe_test_line_of_calls(if_after_call),
    ok.

maybe_test_line_of_calls(Kind) ->
    ExpectedLine = ?MODULE:consecutive_calls(Kind, line),
    try
        ?MODULE:consecutive_calls(Kind, run),
        fail
    catch
        error:_:Stacktrace ->
            [AuxData] = [A || {?MODULE, consecutive_calls, 2, A} <- Stacktrace],
            case get_value(line, AuxData) of
                ExpectedLine -> ok;
                Line -> {unexpected_line, Kind, Line, ExpectedLine}
            end
    end.

consecutive_calls(local, line) ->
    ?LINE + 3;
consecutive_calls(local, run) ->
    nop(),
    crash(),
    nop(),
    nop();
consecutive_calls(external, line) ->
    ?LINE + 3;
consecutive_calls(external, run) ->
    nop(),
    ?MODULE:crash(),
    nop(),
    nop();
consecutive_calls(external_with_argument, line) ->
    ?LINE + 3;
consecutive_calls(external_with_argument, run) ->
    nop(),
    ?MODULE:crash(error_me),
    ?MODULE:crash(error_me),
    nop();
consecutive_calls(a_fun, line) ->
    ?LINE + 3;
consecutive_calls(a_fun, run) ->
    Fun = ?MODULE:id(fun crash/0),
    Fun(),
    nop(),
    nop();
consecutive_calls(badmatch_after_call, line) ->
    ?LINE + 3;
consecutive_calls(badmatch_after_call, run) ->
    Result = ?MODULE:id(error_me),
    crash_me = Result,
    nop();
consecutive_calls(badarith_after_call, line) ->
    ?LINE + 3;
consecutive_calls(badarith_after_call, run) ->
    Result = ?MODULE:id(error_me),
    Result + 1;
consecutive_calls(if_after_call, line) ->
    ?LINE + 3;
consecutive_calls(if_after_call, run) ->
    Result = ?MODULE:id(error_me),
    if
        Result =:= crash_me -> nop()
    end.

nop() ->
    ok.

id(Term) ->
    Term.

%% These have a stack frame: the function that called them is there
crash() ->
    [?MODULE:maybe_crash(error_me)].

crash(Reason) ->
    [?MODULE:maybe_crash(Reason)].

%% Many errors of the same kind, that can share code: in the first function of the
%% module, in the last one, and one after the other
maybe_test_line_of_errors() ->
    ok = maybe_test_line_of_error(
        add_in_first_function, [error_me], ?MODULE:add_in_first_function(line)
    ),
    ok = maybe_test_line_of_error(
        add_in_last_function, [error_me], ?MODULE:add_in_last_function(line)
    ),
    maybe_test_line_of_errors(40).

maybe_test_line_of_errors(0) ->
    ok;
maybe_test_line_of_errors(N) ->
    ok = maybe_test_line_of_error(add, [N, error_me], ?MODULE:add(line, 0) + N),
    maybe_test_line_of_errors(N - 1).

maybe_test_line_of_error(Function, Args, ExpectedLine) ->
    try
        {unexpected, call_function(Function, Args)}
    catch
        error:badarith:Stacktrace ->
            {?MODULE, Function, _Arity, AuxData} =
                case Stacktrace of
                    % BEAM
                    [{erlang, '+', _, _}, Frame | _] -> Frame;
                    [Frame | _] -> Frame
                end,
            case get_value(line, AuxData) of
                ExpectedLine -> ok;
                Line -> {unexpected_line, Function, Args, Line, ExpectedLine}
            end
    end.

call_function(Function, [X]) -> ?MODULE:Function(X);
call_function(Function, [X, Y]) -> ?MODULE:Function(X, Y).

add(line, _) -> ?LINE;
add(1, X) -> X + 1;
add(2, X) -> X + 2;
add(3, X) -> X + 3;
add(4, X) -> X + 4;
add(5, X) -> X + 5;
add(6, X) -> X + 6;
add(7, X) -> X + 7;
add(8, X) -> X + 8;
add(9, X) -> X + 9;
add(10, X) -> X + 10;
add(11, X) -> X + 11;
add(12, X) -> X + 12;
add(13, X) -> X + 13;
add(14, X) -> X + 14;
add(15, X) -> X + 15;
add(16, X) -> X + 16;
add(17, X) -> X + 17;
add(18, X) -> X + 18;
add(19, X) -> X + 19;
add(20, X) -> X + 20;
add(21, X) -> X + 21;
add(22, X) -> X + 22;
add(23, X) -> X + 23;
add(24, X) -> X + 24;
add(25, X) -> X + 25;
add(26, X) -> X + 26;
add(27, X) -> X + 27;
add(28, X) -> X + 28;
add(29, X) -> X + 29;
add(30, X) -> X + 30;
add(31, X) -> X + 31;
add(32, X) -> X + 32;
add(33, X) -> X + 33;
add(34, X) -> X + 34;
add(35, X) -> X + 35;
add(36, X) -> X + 36;
add(37, X) -> X + 37;
add(38, X) -> X + 38;
add(39, X) -> X + 39;
add(40, X) -> X + 40.

get_value(_Key, []) ->
    undefined;
get_value(Key, [{Key, Value} | _]) ->
    Value;
get_value(Key, [_ | T]) ->
    get_value(Key, T).

throw_with_file_and_line() ->
    throw({?FILE, ?LINE}).

maybe_crash(Term) ->
    case Term of
        ok ->
            ok;
        throw_me ->
            throw(Term);
        error_me ->
            error(Term)
    end.

maybe_badmatch(Term) ->
    ok = Term.

do_some_stuff(_) ->
    ok.

expect_stacktrace(Stacktrace, Expect) ->
    % erlang:display({stacktrace, [{M, F, A} || {M, F, A, _} <- Stacktrace]}),
    % erlang:display({stacktrace, Stacktrace}),
    % erlang:display({expect, Expect}),
    MFAStacktrace = [{M, F, A} || {M, F, A, _} <- Stacktrace],
    case contains_in_order(Expect, remove_duplicates(MFAStacktrace, [])) of
        true ->
            ok;
        _ ->
            error(shit)
    end.

%% Unlike expect_stacktrace/2, there cannot be other functions. BEAM has the functions
%% that called start/0 at the end.
expect_start_of_stacktrace([{M, F, Args, _} | T], Expect) when is_list(Args) ->
    expect_start_of_stacktrace([{M, F, length(Args), []} | T], Expect);
expect_start_of_stacktrace([{M, F, A, _} | T], [{M, F, A} | Expect]) ->
    expect_start_of_stacktrace(T, Expect);
expect_start_of_stacktrace(_, []) ->
    ok;
expect_start_of_stacktrace(Stacktrace, Expect) ->
    {unexpected_stacktrace, Stacktrace, Expect}.

remove_duplicates([], Accum) ->
    reverse(Accum, []);
remove_duplicates([H, H | T], Accum) ->
    remove_duplicates([H | T], Accum);
remove_duplicates([H | T], Accum) ->
    remove_duplicates(T, [H | Accum]).

reverse([], Accum) -> Accum;
reverse([H | T], Accum) -> reverse(T, [H | Accum]).

contains_in_order([], _) ->
    true;
contains_in_order([H | T], E) ->
    case find(H, E) of
        not_found ->
            false;
        E2 ->
            contains_in_order(T, E2)
    end.

find(_H, []) ->
    not_found;
find(H, [H | T]) ->
    T;
find(H, [_ | T]) ->
    find(H, T).

%% Last function of the module, see maybe_test_line_of_errors/0
add_in_last_function(line) -> ?LINE + 1;
add_in_last_function(X) -> X + 1.
