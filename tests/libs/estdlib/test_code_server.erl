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

-module(test_code_server).

-export([test/0]).

test() ->
    case erlang:system_info(machine) of
        "BEAM" ->
            ok;
        "ATOM" ->
            Flavor = erlang:system_info(emu_flavor),
            ok = test_code_chunk(Flavor),
            ok = test_resume(),
            ok = test_killed_compiler(Flavor),
            ok = test_load_for_dead_process()
    end.

test_code_chunk(emu) ->
    ok;
test_code_chunk(jit) ->
    % The compiler is precompiled, as nothing else could compile it
    true = code_server:is_loaded(jit),
    ok = expect_no_code_chunk(jit),
    ok = expect_no_code_chunk(not_a_module).

expect_no_code_chunk(Module) ->
    try
        {unexpected, code_server:code_chunk(Module)}
    catch
        error:badarg -> ok
    end.

test_resume() ->
    Dead = dead_process(),
    true = code_server:resume(Dead, ?MODULE, ok),
    true = code_server:resume(Dead, ?MODULE, undef),
    ok = expect_badarg(fun() -> code_server:resume(not_a_pid, ?MODULE, ok) end),
    ok = expect_badarg(fun() -> code_server:resume(Dead, "not an atom", ok) end).

% The process that waits for the module gets undef if the process that compiles it
% is killed. This needs a module that nothing called before.
test_killed_compiler(emu) ->
    ok;
test_killed_compiler(jit) ->
    Server = whereis(code_server),
    {Pid, Monitor} = spawn_opt(
        fun() ->
            Result =
                try
                    test_code_server_callee:id(called)
                catch
                    error:undef -> undef
                end,
            exit({result, Result})
        end,
        [monitor]
    ),
    % called, if the compilation was over before we found the process
    true = lists:member(kill_compiler(Server, Pid, Monitor), [undef, called]),
    Server = whereis(code_server),
    ok.

% The code server monitors the process that compiles
kill_compiler(Server, Pid, Monitor) ->
    [
        exit(P, kill)
     || P <- processes(), {monitored_by, [Server]} =:= process_info(P, monitored_by)
    ],
    receive
        {'DOWN', Monitor, process, Pid, {result, Result}} -> Result
    after 0 -> kill_compiler(Server, Pid, Monitor)
    end.

% A process can be killed while it waits for the code server. If the server
% crashed, the processes with the next requests would wait for ever.
test_load_for_dead_process() ->
    Server = whereis(code_server),
    ServerMonitor = monitor(process, Server),
    Server ! {load, ?MODULE, dead_process()},
    % If ?MODULE is native code, this call is a request to the code server too
    {Pid, Monitor} = spawn_opt(
        fun() -> exit({result, test_code_server_callee:id(called)}) end, [monitor]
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

expect_badarg(Fun) ->
    try
        {unexpected, Fun()}
    catch
        error:badarg -> ok
    end.
