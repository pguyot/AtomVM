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

% Call, from another module, functions that end with a call to a native function
% that waits for a signal, erlang:process_info/2 on another process.
%
% If AtomVM executes both emulated and precompiled code (AVM_DISABLE_JIT=On,
% AVM_ENABLE_PRECOMPILED=On, and AVM_JIT_TARGET_ARCH set), native_caller is
% native while this module is emulated.

-module(test_trap_native_caller).

-export([start/0, queue_len/1, queue_len_not_last/1]).

-include("code_load/native_caller_data.hrl").

start() ->
    ok = start_code_server(erlang:system_info(machine)),
    {module, native_caller} = code:load_binary(
        native_caller, "native_caller.beam", ?NATIVE_CALLER_DATA
    ),
    Pid = spawn_opt(fun() -> loop() end, []),
    Pid ! first,
    Pid ! second,
    {result, {len, 2}} = native_caller:call(?MODULE, queue_len_not_last, Pid),
    {result, {message_queue_len, 2}} = native_caller:call(?MODULE, queue_len, Pid),
    Pid ! stop,
    0.

loop() ->
    receive
        stop -> ok
    end.

queue_len_not_last(Pid) ->
    {message_queue_len, N} = erlang:process_info(Pid, message_queue_len),
    {len, N}.

queue_len(Pid) ->
    erlang:process_info(Pid, message_queue_len).

% Native code asks the code server before it calls an emulated function
start_code_server("BEAM") ->
    ok;
start_code_server("ATOM") ->
    Parent = self(),
    Pid = spawn_opt(
        fun() ->
            true = register(code_server, self()),
            Parent ! {self(), ready},
            code_server()
        end,
        []
    ),
    receive
        {Pid, ready} -> ok
    end.

code_server() ->
    receive
        {load, _Module, Pid} ->
            code_server:resume(Pid, ok),
            code_server()
    end.
