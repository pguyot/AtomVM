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

% Operands that no compiler generates, and that the loader does not refuse: emulated
% code raises an error when it decodes them, with the stacktrace of the instruction.
% Here, the index of an x register is said to have more than 11 bits.

-module(test_malformed_operand).

-export([start/0]).

-include("malformed_operand_peer_data.hrl").

-define(PEER, malformed_operand_peer).

start() ->
    case erlang:system_info(emu_flavor) of
        emu ->
            ok = atomvm:set_load_binary_emulated(true),
            % move x16 to x0
            Beam0 = replace(
                ?MALFORMED_OPERAND_PEER_DATA, <<64, 16#0B, 16, 3>>, <<64, 16#1B, 16, 3>>
            ),
            % x16 with a type
            Beam1 = replace(Beam0, <<16#57, 16#0B, 16>>, <<16#57, 16#1B, 16>>),
            {module, ?PEER} = code:load_binary(?PEER, "malformed_operand_peer.beam", Beam1),
            ok = test_error(xreg),
            ok = test_error(typed_xreg),
            0;
        jit ->
            0
    end.

% There is exactly one
replace(Binary, Pattern, Replacement) ->
    [Before, After] = binary:split(Binary, Pattern, [global]),
    <<Before/binary, Replacement/binary, After/binary>>.

test_error(Function) ->
    Args = [0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16],
    try apply(?PEER, Function, Args) of
        Result -> {unexpected, Result}
    catch
        error:vm_abort:Stacktrace ->
            check_stacktrace(Function, Stacktrace)
    end.

check_stacktrace(_Function, undefined) ->
    % AVM_CREATE_STACKTRACES is off
    ok;
check_stacktrace(Function, [{?PEER, Function, 17, _} | _]) ->
    ok.
