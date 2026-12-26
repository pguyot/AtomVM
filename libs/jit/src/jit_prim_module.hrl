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

%% @private
%% Arguments of a primitive, for the backends that define JIT_NATIVE_CP in jit.h.
%% Primitives read ctx and jit_state from registers and do not take them as
%% parameters. Nothing says which module the code that calls them is in: those that
%% need it get it as the first one, or get the address of the site, for the offset
%% argument (see jit_site_t in jit.h).
primitive_args(Primitive, Args) ->
    Args1 = [A || A <- Args, A =/= ctx, A =/= jit_state],
    case prim_needs_module(Primitive) of
        true -> [module | Args1];
        false -> Args1
    end.

prim_needs_module(?PRIM_CALL_EXT) -> true;
prim_needs_module(?PRIM_CALL_EXT_DIRECT) -> true;
prim_needs_module(?PRIM_GET_IMPORTED_BIF) -> true;
prim_needs_module(?PRIM_GET_IMPORTED_GCBIF) -> true;
prim_needs_module(?PRIM_MODULE_LOAD_LITERAL) -> true;
prim_needs_module(?PRIM_MODULE_GET_ATOM_TERM_BY_ID) -> true;
prim_needs_module(?PRIM_TERM_ALLOC_FUN) -> true;
prim_needs_module(?PRIM_PROCESS_SIGNAL_MESSAGES) -> true;
prim_needs_module(?PRIM_WAIT_TIMEOUT) -> true;
prim_needs_module(?PRIM_WAIT_TIMEOUT_TRAP_HANDLER) -> true;
prim_needs_module(?PRIM_RAISE) -> true;
prim_needs_module(?PRIM_RAW_RAISE) -> true;
prim_needs_module(?PRIM_BITSTRING_COPY_MODULE_STR) -> true;
prim_needs_module(?PRIM_BITSTRING_MATCH_MODULE_STR) -> true;
prim_needs_module(?PRIM_RECORD_DEF_ARITY) -> true;
prim_needs_module(?PRIM_IS_RECORD_ACCESSIBLE) -> true;
prim_needs_module(?PRIM_PUT_RECORD) -> true;
prim_needs_module(?PRIM_PUT_RECORD_RESOLVED) -> true;
prim_needs_module(?PRIM_CALL_IMPORT) -> true;
prim_needs_module(_) -> false.
