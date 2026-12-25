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

% Functions of the peer module of test_call_return.hrl. MAIN is the module that
% runs the tests.

% Everything is exported so that the compiler does not infer from the callers
% what functions are called with and return.
-compile([export_all, nowarn_export_all]).

add(X, Y) -> X + Y.

add_framed(X, Y) ->
    {ok, Z} = wrap(X),
    Z + Y.

wrap(X) -> {ok, id(X)}.

id(X) -> X.

deep(0, Bottom, Acc) ->
    Bottom(Acc);
deep(N, Bottom, Acc) ->
    Data = {N, [N]},
    Result = ?MAIN:deep(N - 1, Bottom, Acc + 1),
    {N, [N]} = Data,
    Result + 1.

% Returns here from a function of the main module that is the last call of a
% function of this module
local_then_main(X, Y) ->
    Z = tail_to_main(X, Y),
    T = tail_to_main_framed(X, Y),
    {Z, T, X}.

tail_to_main(X, Y) ->
    ?MAIN:add(X, Y).

tail_to_main_framed(X, Y) ->
    {ok, Z} = wrap(Y),
    ?MAIN:add_framed(X, Z).

main_then_return(X, Y) ->
    Z = ?MAIN:add(X, Y),
    {main, Z, X}.

bounce(0, Result) ->
    Result;
bounce(N, Result) ->
    ?MAIN:bounce(N - 1, Result).

% Uses more than one time slice and collects garbage
busy(0) ->
    erlang:garbage_collect(),
    busy_done;
busy(N) ->
    busy(N - 1).

make_fun(X) ->
    fun(Y) -> ?MAIN:add_framed(X, Y) end.

make_trapping_fun() ->
    fun(Pid) -> erlang:process_info(Pid, message_queue_len) end.

call_fun(Fun, X) ->
    Result = Fun(X),
    {called, Result, X}.

call_fun_last(Fun, X) ->
    Fun(X).

apply_tail(M, F, X) ->
    M:F(X).

apply_tail_framed(M, F, X) ->
    {ok, Y} = wrap(X),
    M:F(Y).

queue_len(Pid) ->
    erlang:process_info(Pid, message_queue_len).

queue_len_framed(Pid) ->
    {ok, P} = wrap(Pid),
    erlang:process_info(P, message_queue_len).

queue_len_of_main(Pid) ->
    A = ?MAIN:queue_len(Pid),
    B = queue_len(Pid),
    A = B,
    {of_main, A}.

queue_len_of_main_framed(Pid) ->
    A = ?MAIN:queue_len_framed(Pid),
    B = queue_len_framed(Pid),
    A = B,
    {of_main, A}.

raise(Class, Reason) ->
    raise_local(Class, Reason).

raise_framed(Class, Reason) ->
    raise_local(Class, id(Reason)),
    not_raised.

raise_local(throw, Reason) -> throw(Reason);
raise_local(error, Reason) -> error(Reason);
raise_local(exit, Reason) -> exit(Reason);
raise_local(none, Reason) -> Reason.

% The first clause is there so that the compiler does not know that this
% function always raises: it would make all calls to it last calls. It has to be
% called with something the compiler does not know either.
raise_here(none) ->
    none;
raise_here(Reason) ->
    X = id(Reason),
    error(X).

raise_from_main(Class, Reason) ->
    ?MAIN:raise_framed(Class, Reason),
    not_raised.

catch_main(Class, Reason) ->
    X = id(Reason),
    Caught =
        try
            ?MAIN:raise_framed(Class, Reason)
        catch
            Class:Reason -> {caught, Class, Reason}
        end,
    {Caught, X, add_framed(1, 2)}.

badarg_framed(_Reason) ->
    L = erlang:atom_to_list(id(1)),
    {L, []}.
