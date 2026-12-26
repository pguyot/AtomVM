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
% Load a module again while its functions are running: they must return to the
% code that called them, which is no longer the current one.
%
% This is for AtomVM only, which keeps all the versions of a module. BEAM keeps
% two and kills the processes that run an older one.

-module(test_code_load_running).

-export([start/0, id/1, tail_id/1, tail_id_framed/1, raise/1]).

-include("code_load/running_module_data.hrl").

start() ->
    ok = load(),
    ok = test_return(),
    ok = test_raise(),
    ok = test_other_process(),
    ok = test_first_calls(20),
    0.

load() ->
    {module, running_module} = code:load_binary(
        running_module, "running_module.beam", ?RUNNING_MODULE_DATA
    ),
    ok.

test_return() ->
    Result = running_module:outer(fun() ->
        ok = load(),
        % Within the call of the version that was just loaded
        Inner = running_module:outer(fun() ->
            ok = load(),
            true = erlang:garbage_collect(),
            a
        end),
        true = erlang:garbage_collect(),
        {b, Inner}
    end),
    {outer, {middle, {inner, {b, {outer, {middle, {inner, a}}}}}}} = Result,
    ok.

test_raise() ->
    ok =
        try
            running_module:outer(fun() ->
                ok = load(),
                error(raised)
            end)
        catch
            error:raised:Stacktrace -> check_stacktrace(Stacktrace)
        end.

check_stacktrace(undefined) ->
    % AtomVM without stack traces
    ok;
check_stacktrace(Stacktrace) ->
    [inner, middle, outer] = [F || {running_module, F, 1, _} <- Stacktrace],
    ok.

test_other_process() ->
    Self = self(),
    Pid = spawn_opt(
        fun() ->
            Result = running_module:outer(fun() ->
                Self ! {self(), waiting},
                receive
                    {Self, Message} -> Message
                end
            end),
            Self ! {self(), Result}
        end,
        [link]
    ),
    receive
        {Pid, waiting} -> ok
    end,
    ok = load(),
    ok = load(),
    Pid ! {Self, continue},
    receive
        {Pid, {outer, {middle, {inner, continue}}}} -> ok
    end.

% Processes that call at the same time the imported functions of a module that
% has just been loaded: the first calls find out what these functions are. It is
% for schedulers that run in parallel.
test_first_calls(0) ->
    ok;
test_first_calls(N) ->
    ok = load(),
    Parent = self(),
    Pids = [
        spawn_opt(fun() -> first_calls(Parent, I) end, [link])
     || I <- [1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16]
    ],
    [ok = wait_ready(Pid) || Pid <- Pids],
    [Pid ! {Parent, go} || Pid <- Pids],
    [ok = wait_done(Pid) || Pid <- Pids],
    test_first_calls(N - 1).

wait_ready(Pid) ->
    receive
        {Pid, ready} -> ok
    end.

wait_done(Pid) ->
    receive
        {Pid, done} -> ok
    end.

first_calls(Parent, I) ->
    % The module is a variable for the last version to be called
    Module = ?MODULE:id(running_module),
    X = ?MODULE:id({I, [I, Parent]}),
    Parent ! {self(), ready},
    receive
        {Parent, go} -> ok
    end,
    % Half of them raise first
    case I rem 2 of
        0 ->
            ok = first_calls_values(Module, X),
            ok = first_calls_raise(Module, X);
        1 ->
            ok = first_calls_raise(Module, X),
            ok = first_calls_values(Module, X)
    end,
    Parent ! {self(), done}.

first_calls_values(Module, X) ->
    {imports, X, X, X} = Module:imports(X),
    ok.

first_calls_raise(Module, X) ->
    try
        {unexpected, Module:import_raise(X)}
    catch
        error:X:Stacktrace -> check_first_calls_stacktrace(Stacktrace)
    end.

check_first_calls_stacktrace(undefined) ->
    % AtomVM without stack traces
    ok;
check_first_calls_stacktrace(Stacktrace) ->
    [
        {?MODULE, raise, 1, _},
        {running_module, import_raise, 1, _},
        {?MODULE, first_calls_raise, 2, _}
        | _
    ] = Stacktrace,
    ok.

id(X) -> X.

tail_id(X) -> X.

tail_id_framed(X) ->
    Y = ?MODULE:id(X),
    ?MODULE:id(Y).

% It has a stack frame, as the function that calls one without a frame is not in
% the stack trace on all platforms
raise(X) ->
    Y = ?MODULE:id(X),
    error(Y).
