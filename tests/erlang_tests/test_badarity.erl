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

%% Calls of funs with a wrong number of arguments
-module(test_badarity).

-export([start/0, call/2, external/2, id/1]).

start() ->
    Free = id({free}),
    ok = test_badarity([
        fun() -> a end,
        fun(_, _) -> a end,
        fun() -> Free end,
        fun(_, _) -> Free end,
        fun ?MODULE:external/2
    ]),
    0.

test_badarity([]) ->
    ok;
test_badarity([Fun | T]) ->
    ok = test_badarity(Fun, []),
    ok = test_badarity(Fun, [{a}]),
    ok = test_badarity(Fun, [{a}, {b}]),
    ok = test_badarity(Fun, [{a}, {b}, {c}, {d}, {e}, {f}]),
    test_badarity(T).

test_badarity(Fun, Args) ->
    % id/1 hides the arity from the compiler. If it knows its range, it tests
    % is_function/2 with an instruction that has a register for the arity, and the JIT
    % does not support this.
    case is_function(Fun, id(length(Args))) of
        true -> ok;
        false -> test_wrong_number(Fun, Args)
    end.

test_wrong_number(Fun, Args) ->
    try call(Fun, Args) of
        Result -> {unexpected, Result}
    catch
        % BEAM
        error:{badarity, {Fun, Args}}:Stacktrace -> first_is_call(Stacktrace);
        error:badarity:Stacktrace -> first_is_call(Stacktrace)
    end.

%% There can be no stack trace, or no lines
first_is_call([{?MODULE, call, 2, []} | _]) -> ok;
first_is_call([{?MODULE, call, 2, [{file, _}, {line, _}]} | _]) -> ok;
first_is_call(undefined) -> ok;
first_is_call(Stacktrace) -> {unexpected, Stacktrace}.

call(Fun, []) ->
    {ok, Fun()};
call(Fun, [A]) ->
    {ok, Fun(A)};
call(Fun, [A, B]) ->
    {ok, Fun(A, B)};
call(Fun, [A, B, C, D, E, F]) ->
    {ok, Fun(A, B, C, D, E, F)}.

external(A, B) -> {A, B}.

id(X) -> X.
