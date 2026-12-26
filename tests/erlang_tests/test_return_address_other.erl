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
% Functions of another module, for test_return_address

-module(test_return_address_other).

-export([
    id/1,
    loop/2,
    build/1,
    raise/1,
    call_back/3,
    tail_call_back/3,
    call_fun/2,
    tail_call_fun/2,
    wait/1,
    caught/2,
    queue_len/1,
    queue_len_framed/1,
    demonitor_flush/1,
    raise_while_waiting/2
]).

id(X) -> X.

loop(0, Acc) -> Acc;
loop(N, Acc) -> loop(N - 1, Acc + 1).

build(0) -> [];
build(N) -> [{N, integer_to_list(N)} | build(N - 1)].

raise(Reason) -> error(Reason).

call_back(Module, Function, Arg) ->
    {back, Module:Function(Arg)}.

tail_call_back(Module, Function, Arg) ->
    Module:Function(Arg).

call_fun(Fun, Arg) ->
    {called, Fun(Arg)}.

tail_call_fun(Fun, Arg) ->
    Fun(Arg).

wait(Timeout) ->
    receive
        {never, Message} -> Message
    after Timeout -> timeout
    end.

caught(Fun, Arg) ->
    try
        {ok, Fun(Arg)}
    catch
        Class:Reason -> {Class, Reason}
    end.

% The NIFs that these functions call last wait for a signal

queue_len(Pid) -> erlang:process_info(Pid, message_queue_len).

queue_len_framed(Pid) ->
    Pid = ?MODULE:id(Pid),
    erlang:process_info(Pid, message_queue_len).

demonitor_flush(Ref) -> erlang:demonitor(Ref, [flush]).

% The process sends itself the signal of an error, that it processes when it waits
% for the one of erlang:demonitor/2.
raise_while_waiting(Ref, Reason) ->
    true = code_server:resume(self(), ?MODULE, Reason),
    erlang:demonitor(Ref, [flush]).
