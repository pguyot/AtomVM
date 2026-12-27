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
        "BEAM" -> ok;
        "ATOM" -> test_code_chunk(erlang:system_info(emu_flavor))
    end.

test_code_chunk(emu) ->
    ok;
test_code_chunk(jit) ->
    % The compiler is precompiled, as nothing else could compile it
    true = code_server:is_loaded(jit),
    ok = expect_no_code_chunk(jit),
    % With emscripten, the VM tries to download a module that it does not have, and
    % this crashes it under Node.js. Test this there too once it no longer does.
    case atomvm:platform() of
        emscripten -> ok;
        _ -> ok = expect_no_code_chunk(not_a_module)
    end.

expect_no_code_chunk(Module) ->
    try
        {unexpected, code_server:code_chunk(Module)}
    catch
        error:badarg -> ok
    end.
