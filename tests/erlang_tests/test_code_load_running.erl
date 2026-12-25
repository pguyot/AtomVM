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

-export([start/0]).

-include("code_load/running_module_data.hrl").

start() ->
    ok = load(),
    ok = test_return(),
    ok = test_raise(),
    ok = test_other_process(),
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
