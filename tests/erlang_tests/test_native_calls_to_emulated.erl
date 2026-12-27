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

% Calls to modules without native code that nothing has called before. This only
% differs from calls between native modules when AtomVM is built with both the
% emulator and native code support (AVM_DISABLE_JIT=On and AVM_ENABLE_PRECOMPILED=On)
% and this module is native code: the calls do not need the code server then.

-module(test_native_calls_to_emulated).

-export([start/0, same/1]).

-include("emulated_callee_data.hrl").

% One module for each kind of call
-define(CALLS(ForCall, ForTailCall, ForApply, ForFun), begin
    1 = ForCall:id(1),
    2 = (fun(X) -> ForTailCall:id(X) end)(2),
    Module = ?MODULE:same(ForApply),
    3 = Module:id(3),
    Fun = ?MODULE:same(fun ForFun:id/1),
    4 = Fun(4),
    ok
end).

start() ->
    case can_load_emulated(erlang:system_info(machine)) of
        true ->
            [load(N) || N <- "12345678"],
            ok = test_without_code_server(erlang:system_info(machine)),
            ok = test_with_code_server(erlang:system_info(machine)),
            0;
        false ->
            0
    end.

can_load_emulated("BEAM") -> true;
can_load_emulated("ATOM") -> erlang:system_info(emu_flavor) =:= emu.

load(N) ->
    [Before, After] = binary:split(?EMULATED_CALLEE_DATA, <<"emulated_callee_1">>),
    Module = list_to_atom("emulated_callee_" ++ [N]),
    {module, Module} = code:load_binary(
        Module, "emulated_callee.beam", <<Before/binary, "emulated_callee_", N, After/binary>>
    ),
    ok.

test_without_code_server("ATOM") ->
    undefined = whereis(code_server),
    test_without_code_server("BEAM");
test_without_code_server("BEAM") ->
    ?CALLS(emulated_callee_1, emulated_callee_2, emulated_callee_3, emulated_callee_4).

test_with_code_server("BEAM") ->
    ok;
test_with_code_server("ATOM") ->
    Self = self(),
    {Pid, Monitor} = spawn_opt(fun() -> code_server([]) end, [monitor]),
    true = register(code_server, Pid),
    ok = ?CALLS(emulated_callee_5, emulated_callee_6, emulated_callee_7, emulated_callee_8),
    % A request of this process would be in the mailbox before this message
    Pid ! {stop, Self},
    receive
        {requested, Modules} -> [] = Modules
    end,
    receive
        {'DOWN', Monitor, process, Pid, normal} -> ok
    end.

% Answers as the real one does, and remembers the modules it was asked for
code_server(Modules) ->
    receive
        {load, Module, Pid} ->
            true = code_server:resume(Pid, Module, ok),
            code_server([Module | Modules]);
        {stop, Pid} ->
            Pid ! {requested, Modules}
    end.

same(X) -> X.
