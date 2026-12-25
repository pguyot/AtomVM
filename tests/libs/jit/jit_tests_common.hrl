%% This file is part of AtomVM.
%%
%% Copyright 2026 Paul Guyot <pguyot@kallisys.net>
%%
%% Licensed under the Apache License, Version 2.0 (the "License");
%% you may not use this file except in compliance with the License.
%% You may obtain a copy of the License at
%%
%%    http://www.apache.org/licenses/LICENSE-2.0
%%
%% Unless required by applicable law or agreed to in writing, software
%% distributed under the License is distributed on an "AS IS" BASIS,
%% WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
%% See the License for the specific language governing permissions and
%% limitations under the License.
%%
%% SPDX-License-Identifier: Apache-2.0 OR LGPL-2.1-or-later

-define(assertStream(Arch, Dump, Stream),
    jit_tests_common:assert_stream(Arch, Dump, Stream, ?FILE, ?LINE)
).

%% Opcodes for jit_tests_common:compile_opcodes/2, in the encoding of the "Code"
%% chunk: single-key map updates, {y, 0} = {x, 0}#{{x, 1} => {x, 2}} with three
%% live registers, and the same with := in a body ({f, 0}) and in a guard, here
%% with a fail label that is the function itself ({f, 1}).
-define(PUT_MAP_ASSOC_ONE_OPCODES,
    <<154, 16#05, 16#03, 16#04, 16#30, 16#17, 16#20, 16#13, 16#23>>
).
-define(PUT_MAP_EXACT_ONE_OPCODES,
    <<155, 16#05, 16#03, 16#04, 16#30, 16#17, 16#20, 16#13, 16#23>>
).
-define(PUT_MAP_EXACT_ONE_GUARD_OPCODES,
    <<155, 16#15, 16#03, 16#04, 16#30, 16#17, 16#20, 16#13, 16#23>>
).
