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
% erlang:process_info/2 on another process, called as the last call of a
% function that has a stack frame (call_ext_last): the result is for the caller
% of this function, whose frame is gone.

-module(test_trap_call_ext_last).

-export([start/0, id/1]).

start() ->
    Pid = spawn_opt(fun() -> loop() end, []),
    Pid ! first,
    Pid ! second,
    ok = test_process_info(Pid),
    ok = test_process_info_y_registers(Pid),
    ok = test_nested(Pid),
    ok = test_repeated(Pid, 100),
    ok = test_error(Pid),
    ok = test_demonitor_flush(),
    Pid ! stop,
    0.

loop() ->
    receive
        stop -> ok
    end.

test_process_info(Pid) ->
    {message_queue_len, 2} = message_queue_len(Pid),
    ok.

% The frame only holds the return address
message_queue_len(Pid) ->
    erlang:process_info(?MODULE:id(Pid), message_queue_len).

test_process_info_y_registers(Pid) ->
    A = ?MODULE:id({a, Pid}),
    B = ?MODULE:id([b, Pid]),
    {message_queue_len, 2} = message_queue_len(
        Pid, ?MODULE:id(1), ?MODULE:id({2}), ?MODULE:id([3])
    ),
    {a, Pid} = A,
    [b, Pid] = B,
    ok.

message_queue_len(Pid, X, Y, Z) ->
    Y = ?MODULE:id(Y),
    Z = ?MODULE:id(Z),
    X = ?MODULE:id(X),
    Y = ?MODULE:id(Y),
    erlang:process_info(Pid, message_queue_len).

% Both functions have a frame, and the first one still has things to do
test_nested(Pid) ->
    {nested, {message_queue_len, 2}, Pid} = nested(Pid),
    ok.

nested(Pid) ->
    Result = message_queue_len(Pid),
    {nested, Result, ?MODULE:id(Pid)}.

test_repeated(_Pid, 0) ->
    ok;
test_repeated(Pid, N) ->
    {message_queue_len, 2} = message_queue_len(Pid),
    test_repeated(Pid, N - 1).

% An error does not wait, and is raised with the frame still there
test_error(Pid) ->
    ok =
        try
            {unexpected, process_info(Pid, ?MODULE:id(not_an_item), ?MODULE:id(1))}
        catch
            error:badarg -> ok
        end,
    {message_queue_len, 2} = message_queue_len(Pid),
    ok.

process_info(Pid, Item, X) ->
    X = ?MODULE:id(X),
    erlang:process_info(Pid, Item).

test_demonitor_flush() ->
    Ref = make_ref(),
    true = demonitor_flush(Ref),
    {Pid, MonitorRef} = spawn_opt(fun() -> ok end, [monitor]),
    true = demonitor_flush(MonitorRef),
    receive
        {'DOWN', MonitorRef, process, Pid, _} -> error(not_flushed)
    after 0 -> ok
    end.

demonitor_flush(Ref) ->
    erlang:demonitor(?MODULE:id(Ref), [flush]).

id(X) -> X.
