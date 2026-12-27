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

% Requests of processes that wait for a module to the code server

-module(test_load_requests).

-export([test/0]).

test() ->
    case erlang:system_info(machine) of
        "BEAM" ->
            ok;
        "ATOM" ->
            ok = test_resume(),
            ok = test_killed_compiler(erlang:system_info(emu_flavor)),
            ok = test_load_for_dead_process()
    end.

test_resume() ->
    Dead = dead_process(),
    true = code_server:resume(Dead, ok),
    true = code_server:resume(Dead, undef),
    ok =
        try
            {unexpected, code_server:resume(not_a_pid, ok)}
        catch
            error:badarg -> ok
        end.

% The process that waits for the module gets undef if the process that compiles it is
% killed. This needs a module that nothing called before.
test_killed_compiler(emu) ->
    ok;
test_killed_compiler(jit) ->
    Self = self(),
    Server = whereis(code_server),
    true = unregister(code_server),
    % The process that compiles prints first, and has the group leader of the one that
    % does the work of the code server: it sends us a request, so we know its pid.
    {StandIn, StandInMonitor} = spawn_opt(
        fun() ->
            true = group_leader(Self, self()),
            true = register(code_server, self()),
            Self ! ready,
            receive
                {load, test_load_requests_callee, _Pid} = Request ->
                    {noreply, []} = code_server:handle_info(Request, [])
            end
        end,
        [monitor]
    ),
    receive
        ready -> ok
    end,
    {Pid, Monitor} = spawn_opt(
        fun() ->
            Result =
                try
                    test_load_requests_callee:id(called)
                catch
                    error:undef -> undef
                end,
            exit({result, Result})
        end,
        [monitor]
    ),
    receive
        {io_request, Compiler, _Ref, _Request} -> true = exit(Compiler, kill)
    end,
    receive
        {'DOWN', StandInMonitor, process, StandIn, Reason} -> normal = Reason
    end,
    receive
        {'DOWN', Monitor, process, Pid, Result} -> {result, undef} = Result
    end,
    true = register(code_server, Server),
    ok.

% A process can be killed while it waits for the code server. If the server crashed,
% the processes with the next requests would wait for ever.
test_load_for_dead_process() ->
    Server = whereis(code_server),
    ServerMonitor = monitor(process, Server),
    Server ! {load, ?MODULE, dead_process()},
    % If ?MODULE is native code, this call is a request to the code server too
    {Pid, Monitor} = spawn_opt(
        fun() -> exit({result, test_load_requests_callee:id(called)}) end, [monitor]
    ),
    called =
        receive
            {'DOWN', Monitor, process, Pid, {result, Result}} -> Result;
            {'DOWN', ServerMonitor, process, Server, Reason} -> {code_server_exited, Reason}
        end,
    % Otherwise the first request may still be in the mailbox
    [] = sys:get_state(Server, infinity),
    true = demonitor(ServerMonitor, [flush]),
    Server = whereis(code_server),
    ok.

dead_process() ->
    {Pid, Monitor} = spawn_opt(fun() -> ok end, [monitor]),
    receive
        {'DOWN', Monitor, process, Pid, normal} -> Pid
    end.
