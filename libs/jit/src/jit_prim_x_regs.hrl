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
%% What primitives do with the x registers that the native code of a backend with
%% ?JIT_VARIANT_X_REGS_IN_CPU keeps in CPU registers.
%%
%% The rule: while native code runs, these x registers are in CPU registers and
%% ctx->x has old values for them, that can be terms that were collected. C code
%% can only read those that were stored for it, and native code only sees what C
%% code writes to those that it loads back. Anything that makes a primitive read
%% or write other registers of ctx->x has to change this table, which is the only
%% place that says it. There is the same rule in context.h, for C code.
%%
%% prim_x_regs(Primitive) is {Stored, Loaded}: the registers that are stored before
%% the call, that the primitive reads or that are roots if it collects garbage, and
%% those that are loaded after it, that it writes or that the collection moves:
%% <ul>
%% <li>`none';</li>
%% <li>`{regs, N}': x0 to x(N - 1);</li>
%% <li>`{live, Pos}': same, N being the argument at this position in the list that is
%% given to call_primitive, where `ctx' is the first one;</li>
%% <li>`{mask, Pos}': a bit for each, or JIT_LIVE_UNKNOWN for all of them;</li>
%% <li>`all';</li>
%% <li>`stored', for the first set: the code before the call has done it.</li>
%% </ul>
%%
%% Nothing is loaded after a primitive that does not return to its caller: the
%% scheduler loop loads all of them when it enters native code. The second set is
%% not used then, and is `none' here. It has to be `all' for a primitive that can
%% return another context (prim_returns_context/1): native code cannot be compiled
%% if it is not.
%%
%% A primitive that is not in the table has all of them stored and loaded, so one
%% that is missing costs instructions, but the code is right. AVM_JIT_POISON_X_REGS
%% finds what is wrong in the table, for what is called: the primitives that the
%% backend does not call for the code that current compilers generate are not here.
-type x_regs() :: none | stored | all | {regs | live | mask, pos_integer()}.
-spec prim_x_regs(non_neg_integer()) -> {x_regs(), x_regs()}.

% Roots of a collection
prim_x_regs(?PRIM_ALLOCATE) -> {{live, 5}, {live, 5}};
prim_x_regs(?PRIM_TEST_HEAP) -> {{live, 4}, {live, 4}};
prim_x_regs(?PRIM_MEMORY_ENSURE_FREE_WITH_ROOTS) -> {{live, 4}, {live, 4}};
prim_x_regs(?PRIM_BITSTRING_EXTRACT_FLOAT) -> {{live, 6}, {live, 6}};
prim_x_regs(?PRIM_PUT_MAP_ASSOC_ONE_GC) -> {{live, 6}, {live, 6}};
prim_x_regs(?PRIM_PUT_MAP_EXACT_ONE_GC) -> {{live, 6}, {live, 6}};
prim_x_regs(?PRIM_STACKTRACE_BUILD) -> {{regs, 1}, {regs, 1}};
% Operands, and result in x0
prim_x_regs(?PRIM_SEND) -> {{regs, 2}, {regs, 1}};
prim_x_regs(?PRIM_FORWARD_MESSAGE) -> {{regs, 2}, {regs, 1}};
prim_x_regs(?PRIM_CATCH_END) -> {{regs, 3}, {regs, 3}};
% Signals can schedule the process out, and the answer to a trap goes to x0
prim_x_regs(?PRIM_PROCESS_SIGNAL_MESSAGES) -> {all, all};
% Arguments. What is called can be a function that gets others in x registers, for
% example the values that a fun has, or a NIF, which has its arguments in ctx->x.
prim_x_regs(?PRIM_CALL_FUN_DIRECT) -> {{live, 5}, all};
% import_stubs/1 stores them, except after a NIF, that was called with them
prim_x_regs(?PRIM_CALL_IMPORT) -> {stored, all};
prim_x_regs(?PRIM_APPLY) -> {{live, 6}, none};
% Result of the function, or of the process: what runs the first process of the VM
% reads x0 when it has ended
prim_x_regs(?PRIM_RETURN_DIRECT) -> {{regs, 1}, all};
prim_x_regs(?PRIM_TERMINATE_CONTEXT) -> {{regs, 1}, none};
% The process is scheduled out
prim_x_regs(?PRIM_SCHEDULE_NEXT_CP) -> {{mask, 3}, none};
prim_x_regs(?PRIM_SCHEDULE_WAIT_CP) -> {all, none};
prim_x_regs(?PRIM_WAIT_TIMEOUT) -> {all, none};
prim_x_regs(?PRIM_WAIT_TIMEOUT_TRAP_HANDLER) -> {all, none};
% Errors. Only that of a function without a matching clause has arguments, which go
% to the stacktrace. The others write what a catch needs to x0, x1 and x2.
prim_x_regs(?PRIM_RAISE_ERROR_MFA) -> {all, none};
prim_x_regs(?PRIM_RAW_RAISE) -> {{regs, 3}, none};
prim_x_regs(?PRIM_RAISE_ERROR) -> {none, none};
prim_x_regs(?PRIM_RAISE_ERROR_TUPLE) -> {none, none};
prim_x_regs(?PRIM_RAISE) -> {none, none};
prim_x_regs(?PRIM_HANDLE_ERROR) -> {none, none};
% These do not read nor write x registers, and do not collect garbage, except for an
% error that native code raises when they return.
prim_x_regs(?PRIM_MODULE_GET_ATOM_TERM_BY_ID) -> {none, none};
% Extended registers only, that are not in ctx->x
prim_x_regs(?PRIM_TRIM_LIVE_REGS) -> {none, none};
prim_x_regs(?PRIM_EXTENDED_REGISTER_PTR) -> {none, none};
prim_x_regs(?PRIM_TERM_COMPARE) -> {none, none};
prim_x_regs(?PRIM_MODULE_LOAD_LITERAL) -> {none, none};
prim_x_regs(?PRIM_ALLOC_BOXED_INTEGER_FRAGMENT) -> {none, none};
prim_x_regs(?PRIM_ALLOC_BIG_INTEGER_FRAGMENT) -> {none, none};
prim_x_regs(?PRIM_TERM_ALLOC_FUN) -> {none, none};
prim_x_regs(?PRIM_MAILBOX_PEEK) -> {none, none};
prim_x_regs(?PRIM_MAILBOX_REMOVE_MESSAGE) -> {none, none};
prim_x_regs(?PRIM_REMOVE_MESSAGE_KEEP) -> {none, none};
prim_x_regs(?PRIM_MAILBOX_NEXT) -> {none, none};
prim_x_regs(?PRIM_TIMEOUT) -> {none, none};
prim_x_regs(?PRIM_CANCEL_TIMEOUT) -> {none, none};
prim_x_regs(?PRIM_RECV_MARKER_RESERVE) -> {none, none};
prim_x_regs(?PRIM_RECV_MARKER_USE) -> {none, none};
prim_x_regs(?PRIM_RECV_MARKER_CLEAR) -> {none, none};
prim_x_regs(?PRIM_CONTEXT_GET_FLAGS) -> {none, none};
prim_x_regs(?PRIM_TRY_CASE) -> {none, none};
prim_x_regs(?PRIM_ENSURE_FPREGS) -> {none, none};
prim_x_regs(?PRIM_TERM_IS_NUMBER) -> {none, none};
prim_x_regs(?PRIM_TERM_CONV_TO_FLOAT) -> {none, none};
prim_x_regs(?PRIM_FNEGATE) -> {none, none};
prim_x_regs(?PRIM_TERM_ALLOC_BIN_MATCH_STATE) -> {none, none};
prim_x_regs(?PRIM_BITSTRING_EXTRACT_INTEGER) -> {none, none};
prim_x_regs(?PRIM_TERM_CREATE_EMPTY_BINARY) -> {none, none};
prim_x_regs(?PRIM_TERM_REUSE_BINARY) -> {none, none};
prim_x_regs(?PRIM_DECODE_FLAGS_LIST) -> {none, none};
prim_x_regs(?PRIM_BITSTRING_UTF8_SIZE) -> {none, none};
prim_x_regs(?PRIM_BITSTRING_UTF16_SIZE) -> {none, none};
prim_x_regs(?PRIM_BITSTRING_INSERT_UTF8) -> {none, none};
prim_x_regs(?PRIM_BITSTRING_INSERT_UTF16) -> {none, none};
prim_x_regs(?PRIM_BITSTRING_INSERT_UTF32) -> {none, none};
prim_x_regs(?PRIM_BITSTRING_INSERT_INTEGER) -> {none, none};
prim_x_regs(?PRIM_BITSTRING_INSERT_FLOAT) -> {none, none};
prim_x_regs(?PRIM_BITSTRING_COPY_MODULE_STR) -> {none, none};
prim_x_regs(?PRIM_BITSTRING_COPY_BINARY) -> {none, none};
prim_x_regs(?PRIM_BITSTRING_MATCH_MODULE_STR) -> {none, none};
prim_x_regs(?PRIM_BITSTRING_GET_UTF8) -> {none, none};
prim_x_regs(?PRIM_BITSTRING_GET_UTF16) -> {none, none};
prim_x_regs(?PRIM_BITSTRING_GET_UTF32) -> {none, none};
prim_x_regs(?PRIM_BITSTRING_GET_TAIL_HEAP_SIZE) -> {none, none};
prim_x_regs(?PRIM_BITSTRING_CREATE_TAIL) -> {none, none};
prim_x_regs(?PRIM_BITSTRING_SLICE_HEAP_SIZE) -> {none, none};
prim_x_regs(?PRIM_BITSTRING_SLICE) -> {none, none};
prim_x_regs(?PRIM_BITSTRING_IS_MULTIPLE_OF) -> {none, none};
prim_x_regs(?PRIM_BS_CREATE_BIN_WRAP) -> {none, none};
prim_x_regs(?PRIM_MALLOC) -> {none, none};
prim_x_regs(?PRIM_FREE) -> {none, none};
prim_x_regs(?PRIM_MODULE_GET_FUN_ARITY) -> {none, none};
prim_x_regs(?PRIM_TERM_FIND_MAP_POS) -> {none, none};
prim_x_regs(?PRIM_TERM_GET_MAP_ASSOC) -> {none, none};
prim_x_regs(?PRIM_PUT_MAP_HEAP_NEED) -> {none, none};
prim_x_regs(?PRIM_PUT_MAP_ASSOC) -> {none, none};
prim_x_regs(?PRIM_SET_TUPLE_ELEMENT) -> {none, none};
prim_x_regs(?PRIM_RECORD_DEF_ARITY) -> {none, none};
prim_x_regs(?PRIM_RECORD_FIELD_POS) -> {none, none};
prim_x_regs(?PRIM_PUT_RECORD) -> {none, none};
prim_x_regs(?PRIM_PUT_RECORD_RESOLVED) -> {none, none};
prim_x_regs(?PRIM_IS_RECORD_OF) -> {none, none};
prim_x_regs(?PRIM_IS_RECORD_ACCESSIBLE) -> {none, none};
prim_x_regs(?PRIM_GET_RECORD_FIELD) -> {none, none};
prim_x_regs(_) -> {all, all}.

%% @private
%% Same as prim_x_regs/1 for the functions that are called with call_func_ptr/3, which
%% are BIFs, from their arguments. Those that can collect garbage have the number of
%% live registers where the others have their first operand, that is to be freed.
-spec bif_x_regs([term()]) -> {x_regs(), x_regs()}.
bif_x_regs([ctx]) -> {none, none};
bif_x_regs([ctx, _FailLabel, {free, _} | _]) -> {none, none};
bif_x_regs([ctx, _FailLabel, Live | _]) when is_integer(Live) -> {{live, 3}, {live, 3}};
bif_x_regs(_Args) -> {all, all}.
