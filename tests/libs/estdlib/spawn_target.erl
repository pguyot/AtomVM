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

%% Functions that test_spawn spawns processes with. Nothing else may use this module
%% before, see test_spawn:test_spawn_before_compile/0.
-module(spawn_target).

-export([return/0, call/0, tail_call/0]).

return() ->
    ok.

call() ->
    called = spawn_target_callee:called(),
    ok.

tail_call() ->
    spawn_target_callee:called().
