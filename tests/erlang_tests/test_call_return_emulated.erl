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

% test_call_return with a peer without native code, that is emulated. This only
% differs from test_call_return when AtomVM is built with both the emulator and
% native code support (AVM_DISABLE_JIT=On and AVM_ENABLE_PRECOMPILED=On): calls
% and returns are then between native and emulated code.

-module(test_call_return_emulated).

-define(PEER, call_return_peer_emulated).

-include("test_call_return.hrl").
-include("call_return_peer_emulated_data.hrl").

start() ->
    case enable_emulated_modules(erlang:system_info(machine)) of
        ok ->
            {module, ?PEER} = code:load_binary(
                ?PEER, "call_return_peer_emulated.beam", ?CALL_RETURN_PEER_EMULATED_DATA
            ),
            test();
        no_emulator ->
            0
    end.

enable_emulated_modules("BEAM") ->
    ok;
enable_emulated_modules("ATOM") ->
    case erlang:system_info(emu_flavor) of
        emu -> atomvm:set_load_binary_emulated(true);
        jit -> no_emulator
    end.
