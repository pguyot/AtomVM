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

-module(test_replaced_module).

-export([test/0]).

test() ->
    case erlang:system_info(machine) of
        "BEAM" -> ok;
        _ -> test_replaced_module(erlang:system_info(emu_flavor))
    end.

% A module can be replaced while processes wait for its native code. Nothing compiles
% the version they wait for any more: they get undef, this crashed the VM. This only
% tests something if modules are compiled at run time.
test_replaced_module(emu) ->
    ok;
test_replaced_module(jit) ->
    {_, Binary, _} = code:get_object_code(test_replaced_callee),
    case code_server:is_loaded(test_replaced_callee) of
        % It was precompiled
        true -> ok;
        false -> test_replaced_module(whereis(code_server), Binary)
    end.

test_replaced_module(Server, Binary) ->
    % The compiler does not know this name: it would change apply to the call of an
    % import
    {module, Module} = load_replaced(Binary),
    EncodedFun = term_to_binary(Module:local_fun()),
    {module, Module} = load_replaced(Binary),
    % A fun of the version that was just loaded, that has no native code
    LocalFun = binary_to_term(EncodedFun),
    ExternalFun = fun Module:id/1,

    % Processes wait for as long as the code server is suspended
    ok = sys:suspend(Server),
    Calls = [
        spawn_call(fun call_import/0),
        spawn_call(fun() -> Module:id(called) end),
        spawn_call(fun() -> ExternalFun(called) end)
    ],
    Spawned = [
        spawn_opt(Module, id, [called], [monitor]),
        spawn_opt(LocalFun, [monitor])
    ],
    ok = wait_for_requests(Server, length(Calls) + length(Spawned)),
    {module, Module} = load_replaced(Binary),
    ok = sys:resume(Server),
    [{result, undef} = down(Process) || Process <- Calls],
    [{undef, _} = down(Process) || Process <- Spawned],

    % The new version has native code. Unlike what BEAM does, an import that was
    % resolved remains the one of the version that was replaced.
    true = code_server:is_loaded(Module),
    {result, undef} = down(spawn_call(fun call_import/0)),
    {undef, _} = down(spawn_opt(LocalFun, [monitor])),
    {result, called} = down(spawn_call(fun() -> Module:id(called) end)),
    {result, called} = down(spawn_call(fun() -> ExternalFun(called) end)),
    normal = down(spawn_opt(Module, id, [called], [monitor])),
    ok.

load_replaced(Binary) ->
    code:load_binary(test_replaced_callee, "test_replaced_callee.beam", Binary).

call_import() ->
    test_replaced_callee:id(called).

spawn_call(Fun) ->
    spawn_opt(
        fun() ->
            Result =
                try
                    Fun()
                catch
                    error:undef -> undef
                end,
            exit({result, Result})
        end,
        [monitor]
    ).

down({Pid, Monitor}) ->
    receive
        {'DOWN', Monitor, process, Pid, Reason} -> Reason
    end.

wait_for_requests(Server, Count) ->
    case process_info(Server, message_queue_len) of
        {message_queue_len, Count} -> ok;
        {message_queue_len, _} -> wait_for_requests(Server, Count)
    end.
