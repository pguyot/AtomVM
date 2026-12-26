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

% Functions that wait for a signal before they return, such as
% erlang:process_info/2 on another process, called through a fun or with a
% module and a function that are only known at runtime.

-module(test_trap_fun_apply).

-export([start/0, id/1]).

start() ->
    Pid = spawn_opt(fun() -> loop() end, []),
    Pid ! first,
    Pid ! second,
    ok = test_fun(Pid),
    ok = test_apply(Pid),
    ok = test_demonitor_flush(),
    ok = test_error(Pid),
    Pid ! stop,
    0.

loop() ->
    receive
        stop -> ok
    end.

test_fun(Pid) ->
    A = ?MODULE:id({a, Pid}),
    ProcessInfo = ?MODULE:id(fun erlang:process_info/2),
    {{message_queue_len, 2}, Pid} = call_fun(ProcessInfo, Pid),
    {message_queue_len, 2} = call_fun_last(ProcessInfo, Pid),
    {a, Pid} = A,
    ok.

call_fun(Fun, Pid) ->
    Result = Fun(Pid, message_queue_len),
    {Result, ?MODULE:id(Pid)}.

call_fun_last(Fun, Pid) ->
    Fun(Pid, message_queue_len).

test_apply(Pid) ->
    A = ?MODULE:id({a, Pid}),
    Module = ?MODULE:id(erlang),
    Function = ?MODULE:id(process_info),
    {{message_queue_len, 2}, Pid} = apply_middle(Module, Function, Pid),
    {message_queue_len, 2} = apply_last(Module, Function, Pid),
    {message_queue_len, 2} = apply_last(Module, Function, ?MODULE:id(1), Pid),
    {a, Pid} = A,
    ok.

apply_middle(Module, Function, Pid) ->
    Result = Module:Function(Pid, message_queue_len),
    {Result, ?MODULE:id(Pid)}.

apply_last(Module, Function, Pid) ->
    Module:Function(Pid, message_queue_len).

apply_last(Module, Function, X, Pid) ->
    X = ?MODULE:id(X),
    Module:Function(Pid, message_queue_len).

test_demonitor_flush() ->
    Demonitor = ?MODULE:id(fun erlang:demonitor/2),
    {Pid, MonitorRef} = spawn_opt(fun() -> ok end, [monitor]),
    true = Demonitor(MonitorRef, [flush]),
    receive
        {'DOWN', MonitorRef, process, Pid, _} -> error(not_flushed)
    after 0 -> ok
    end.

% An error does not wait
test_error(Pid) ->
    ProcessInfo = ?MODULE:id(fun erlang:process_info/2),
    ok =
        try
            {unexpected, ProcessInfo(Pid, not_an_item)}
        catch
            error:badarg -> ok
        end,
    {{message_queue_len, 2}, Pid} = call_fun(ProcessInfo, Pid),
    ok.

id(X) -> X.
