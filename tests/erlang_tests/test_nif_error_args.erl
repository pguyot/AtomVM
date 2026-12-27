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

-module(test_nif_error_args).

-export([start/0, call/4, tail_call/4]).

%% test_nifs:collect_and_fail/4 is in tests/test_nifs.c. It collects garbage, replaces
%% each of its arguments by a new tuple with one more in the first element, that is not
%% where the argument was before the call, and raises an error with its arguments in
%% the stacktrace. They must be the new ones, not what the caller had in its registers
%% before the call.
start() ->
    % The first call of an imported function can be different from the next ones
    ok = test_args(3),
    ok = test_errors(
        [
            fun ?MODULE:call/4,
            fun ?MODULE:tail_call/4,
            fun test_nifs:collect_and_fail/4,
            fun(A, B, C, D) -> apply(test_nifs, id(collect_and_fail), [A, B, C, D]) end,
            fun(A, B, C, D) ->
                M = id(test_nifs),
                M:collect_and_fail(A, B, C, D)
            end
        ],
        3
    ),
    0.

test_args(0) ->
    ok;
test_args(N) ->
    ok = check_args(stacktrace(fun ?MODULE:call/4, N), N),
    test_args(N - 1).

check_args([{test_nifs, collect_and_fail, Args, _Location} | _], N) ->
    [{N1, a}, {21, [b, N]}, {31, <<"c">>}, {41, {d, N}}] = Args,
    N1 = N + 1,
    ok;
check_args(undefined, _N) ->
    % AVM_CREATE_STACKTRACES is off
    ok.

%% With other calls the function is not in the stacktrace
test_errors(_Calls, 0) ->
    ok;
test_errors(Calls, N) ->
    [true = is_stacktrace(stacktrace(Call, N)) || Call <- Calls],
    test_errors(Calls, N - 1).

is_stacktrace([{_, _, _, _} | _]) -> true;
is_stacktrace(Stacktrace) -> Stacktrace =:= undefined.

stacktrace(Call, N) ->
    try Call({N, a}, {id(20), [b, N]}, {id(30), <<"c">>}, {id(40), {d, N}}) of
        Result -> {unexpected, Result}
    catch
        error:badarg:Stacktrace -> Stacktrace
    end.

call(A, B, C, D) ->
    {returned, test_nifs:collect_and_fail(A, B, C, D)}.

tail_call(A, B, C, D) ->
    test_nifs:collect_and_fail(A, B, C, D).

id(X) -> X.
