%
% This file is part of AtomVM.
%
% Copyright 2025 Paul Guyot <pguyot@kallisys.net>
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

-module(jit_aarch64).

-export([
    word_size/0,
    pending_flush_mask/2,
    new/3,
    stream/1,
    offset/1,
    site_offset/1,
    enter_site/2,
    move_site_to_native_register/2,
    set_frame_state/2,
    relocations/1,
    flush/1,
    debugger/1,
    used_regs/1,
    available_regs/1,
    free_native_registers/2,
    assert_all_native_free/1,
    jump_table/2,
    update_branches/1,
    call_primitive/3,
    call_primitive_last/3,
    add_deferred_raise/5,
    take_deferred_raises/1,
    take_deferred_stubs/1,
    add_deferred_stub/2,
    jump_to_label_if_terms/3,
    reset_regs_fresh/1,
    jump_to_label_cond/3,
    set_branch_hints/2,
    take_overflows/1,
    rewind_stream/2,
    call_primitive_with_cp/3,
    import_stubs/1,
    call_import/2,
    call_import_last/3,
    supports_inline_tuple2_eq/0,
    supports_select_val_binary_search/0,
    supports_select_val_ranges/0,
    and_to_native_register/3,
    can_test_in_place/1,
    or_to_vm_register/4,
    supports_boxed_base/1,
    move_array_elements_pair/5,
    move_to_vm_registers_pair/4,
    move_to_array_elements_pair/5,
    get_array_elements_pair/3,
    copy_array_elements/5,
    call_fun_with_cp_direct/3,
    call_primitive_direct/3,
    return_if_not_equal_to_ctx/2,
    jump_to_label/2,
    return_to_caller/1,
    jump_to_offset/2,
    if_block/3,
    if_else_block/4,
    shift_right/3,
    shift_left/3,
    move_to_vm_register/3,
    move_to_native_register/2,
    move_to_native_register/3,
    move_to_cp/2,
    move_array_element/4,
    move_to_array_element/4,
    move_to_array_element/5,
    load_be_unsigned/3,
    store_be/4,
    set_bs/2,
    get_bs/1,
    get_bs_offset/1,
    set_bs_offset/2,
    copy_to_native_register/2,
    get_array_element/3,
    get_list_head_tail/4,
    increment_sp/2,
    set_continuation_to_label/2,
    set_continuation_to_offset/1,
    continuation_entry_point/1,
    get_module_catch_labels_base/1,
    set_constants_counts/2,
    get_module_atom_term/2,
    get_module_literal/2,
    move_imported_bif_to_native_register/2,
    move_imported_gcbif_to_native_register/3,
    and_/3,
    or_/3,
    add/3,
    add_overflow/3,
    addsub_smallint_fused/4,
    sub/3,
    sub_overflow/3,
    mul/3,
    mul_overflow/3,
    div_/3,
    rem_/3,
    supports_div/1,
    supports_fp/1,
    float_op/5,
    float_conv_int/3,
    float_conv_float/3,
    move_float_to_fp_reg/3,
    read_fp_regs_ptr/1,
    set_live_masks/2,
    supports_loop_residency/0,
    heap_bump_alloc/2,
    build_term/4,
    build_term_max_words/0,
    term_from_float_inline/2,
    jump_table_range_check/4,
    jump_table_dispatch/1,
    shift_right_arith_reg/3,
    shift_left_reg/3,
    read_avail_heap_memory/1,
    allocate_frame_fast/2,
    push_frame/2,
    try_push_frame/3,
    undo_push_frame/2,
    store_continuation/2,
    store_y_registers/3,
    load_y_registers/3,
    shift_right_arith/3,
    decrement_reductions_and_maybe_schedule_next/2,
    call_or_schedule_next/3,
    call_only_or_schedule_next/3,
    call_func_ptr/3,
    return_labels_and_lines/2,
    add_label/2,
    add_label/3,
    xor_/3,
    set_vm_record_type/3,
    get_vm_record_type/2
]).

-export([dwarf_x_reg_offset/0]).

-ifdef(JIT_DWARF).
-export([
    dwarf_opcode/2,
    dwarf_label/2,
    dwarf_function/3,
    dwarf_line/2,
    dwarf_variables/2,
    dwarf_ctx_register/0,
    dwarf_register_number/1,
    dwarf_x_reg_homes/0
]).
-endif.

-ifdef(JIT_LINE_PROFILING).
-export([
    track_line/2
]).
-endif.

-compile([warnings_as_errors]).

-include("jit.hrl").

-include("primitives.hrl").
-include("term.hrl").

-ifdef(JIT_DWARF).
-include("jit_dwarf.hrl").
-endif.

%-define(ASSERT(Expr), true = Expr).
-define(ASSERT(_Expr), ok).

%% AArch64 ABI: r0-r7 are used for argument passing and return value.
%% r8 is the indirect result location register (platform-specific),
%% r9-r15 are caller-saved scratch registers (used by JIT),
%% r16-r17 are intra-procedure-call scratch registers,
%% r18 is platform register (reserved),
%% r19-r28 are callee-saved,
%% r29 is frame pointer, r30 is link register, r31 is stack pointer/zero.
%% d0-d7 are used for FP argument passing and return value.
%% d8-d15 are callee-saved FP registers.
%%
%% https://github.com/ARM-software/abi-aa/blob/main/aapcs64/aapcs64.rst
%%
%% Registers used by the JIT backend:
%%   - Scratch GPRs: r9-r15
%%   - Argument/return: r0-r7, d0-d7
%%   - Stack pointer: r31 (sp)
%%   - Frame pointer: r29
%%   - Link register: r30
%%   - Indirect result: r8
%%
%% Note: r18 is reserved for platform use and must not be used.

-type aarch64_register() ::
    r0
    | r1
    | r2
    | r3
    | r4
    | r5
    | r6
    | r7
    | r8
    | r9
    | r10
    | r11
    | r12
    | r13
    | r14
    | r15
    | r19
    | r20
    | r21
    | r22
    | r23.

-define(IS_GPR(Reg),
    (Reg =:= r0 orelse Reg =:= r1 orelse Reg =:= r2 orelse Reg =:= r3 orelse Reg =:= r4 orelse
        Reg =:= r5 orelse Reg =:= r6 orelse Reg =:= r7 orelse Reg =:= r8 orelse Reg =:= r9 orelse
        Reg =:= r10 orelse Reg =:= r11 orelse Reg =:= r12 orelse Reg =:= r13 orelse Reg =:= r14 orelse
        Reg =:= r15 orelse Reg =:= r25 orelse Reg =:= r26 orelse Reg =:= r27 orelse Reg =:= r28)
).

-type stream() :: any().

-record(state, {
    stream_module :: module(),
    stream :: stream(),
    offset :: non_neg_integer(),
    branches :: #{integer() | reference() => [{non_neg_integer(), non_neg_integer()}]},
    jump_table_start :: non_neg_integer(),
    labels :: #{integer() | reference() => integer()},
    variant :: non_neg_integer(),
    regs :: jit_regs:regs(),
    %% Primitive-call relocations recorded in JIT_VARIANT_RELOC mode: a list of
    %% {ByteOffset, PrimitiveIndex}. The loader patches the b/bl imm26 at each
    %% ByteOffset to reach module_native_interface[PrimitiveIndex] at run time.
    relocations = [] :: [{non_neg_integer(), non_neg_integer()}],
    %% Deferred x-register store elision (pass B of jit_liveness): per-label
    %% live-in masks, pending stores (x index -> {stream offset of the str,
    %% store width in bytes, cond depth}), and the current conditional-emission
    %% depth. The pending machinery lives in jit_backend_pending_impl.hrl.
    live_masks = undefined :: undefined | #{non_neg_integer() => non_neg_integer()},
    pending_x = #{} ::
        #{non_neg_integer() => {non_neg_integer(), non_neg_integer(), non_neg_integer()}},
    cond_depth = 0 :: non_neg_integer(),
    %% Loop-header register residency: labels that are direct call targets
    %% (from jit_liveness pass A) get a cold-entry preload of their live-in
    %% x registers; loop_entries records Label => {HotOffset, [{X, Reg}]}
    %% so backward call_only sites can reconcile and enter past the loads.
    call_targets = #{} :: #{integer() => true},
    loop_entries = #{} :: #{integer() => {non_neg_integer(), [{non_neg_integer(), atom()}]}},
    %% Hot-capable call_only blocks are shared across sites by jit.erl's
    %% tail cache; the block entry offset maps to {Label, SharedOffset}
    %% (start of the register-state-independent part) so jump_to_offset
    %% can emit a site-specific reconciliation before entering the block.
    recon_blocks = #{} :: #{non_neg_integer() => {integer(), non_neg_integer()}},
    %% call_only blocks emitted before their target label existed branch to
    %% the cold entry; when a later site would reuse one and the label has
    %% since gained a hot entry, a fresh block is emitted instead.
    cold_call_blocks = #{} :: #{non_neg_integer() => {integer(), non_neg_integer()}},
    %% Whether the function has a stack frame at this point: set by jit.erl with
    %% set_frame_state/2. It goes with every offset given to a primitive (see
    %% site_offset/1).
    frame = framed :: framed | frameless,
    %% What lr has (see ?LR_REG): `dead' is nothing useful; `live' is the address
    %% to continue at, only there; `saved' is the same, and ctx->cp has it too on
    %% every path to this point. `live' is right wherever `saved' is.
    lr = dead :: dead | live | saved,
    %% Offset of the last branch to the code that returns to an address that is
    %% not that of an instruction, for the returns that follow (see
    %% return_to_caller/1).
    return_branch = undefined :: undefined | non_neg_integer(),
    %% Shared per-module callable stubs (see stub_ref/3): Key => label ref,
    %% and the not-yet-emitted bodies flushed by jit:flush_deferred_stubs/2.
    stubs = #{} :: #{term() => reference()},
    deferred_stubs = [] :: [{reference(), fun((state()) -> state())}],
    %% Numbers of atoms, imported functions and literals of the module, that give
    %% the offsets of its constants (see jit_constants.erl).
    constants_counts = undefined :: undefined | jit_constants:counts(),
    %% Deferred (outlined) raise blocks: {StubRef, SiteOffset, Prim, ExtraArgs}.
    %% The raise site branches to StubRef (happy path falls through); the actual
    %% tail-calling raise is emitted at the module tail by flush_deferred_raises,
    %% deduped per {Prim, ExtraArgs} since ctx/jit_state are pinned (x0/x19) and
    %% the per-site offset is reloaded from a fresh register at each stub.
    deferred_raises = [] :: [{reference(), non_neg_integer(), non_neg_integer(), [arg()]}],
    %% Forward fused guard branches (jump_to_label_cond on a backtrackable
    %% stream): emitted optimistically at the size from branch_hints (default
    %% 4), resolved at finalize, and any that overflow their reservation are
    %% reported in overflows so jit:compile can re-emit them pinned larger.
    %% branch_counter gives each a stable id across re-emits.
    branch_hints = #{} :: #{non_neg_integer() => pos_integer()},
    branch_counter = 0 :: non_neg_integer(),
    fused_branches = [] :: [tuple()],
    overflows = #{} :: #{non_neg_integer() => pos_integer()}
}).

-type state() :: #state{}.
-type immediate() :: non_neg_integer().
-type vm_register() ::
    {x_reg, non_neg_integer()} | {y_reg, non_neg_integer()} | {ptr, aarch64_register()}.
-type value() :: immediate() | vm_register() | aarch64_register() | {ptr, aarch64_register()}.
-type arg() ::
    ctx
    | jit_state
    | offset
    | module
    | {site, non_neg_integer()}
    | value()
    | {free, value()}
    | {avm_int64_t, integer()}.
-type set_arg_code() ::
    iodata()
    | {module, aarch64_register()}
    | {site, non_neg_integer(), aarch64_register()}.

-type maybe_free_aarch64_register() ::
    {free, aarch64_register()} | aarch64_register().

%% What the elements of an array are read from: the register that points to it or,
%% for a boxed term, the term itself. See supports_boxed_base/1.
-type element_base() :: aarch64_register() | {boxed, aarch64_register() | vm_register()}.
-define(IS_BASE(Base), (is_atom(Base) orelse element(1, Base) =:= boxed)).

-type condition() ::
    {aarch64_register(), '<', integer()}
    | {maybe_free_aarch64_register(), '<', aarch64_register()}
    | {integer(), '<', maybe_free_aarch64_register()}
    | {maybe_free_aarch64_register(), '==', aarch64_register() | integer()}
    | {maybe_free_aarch64_register(), '!=', aarch64_register() | integer()}
    | {'(int)', maybe_free_aarch64_register(), '==', integer()}
    | {'(int)', maybe_free_aarch64_register(), '!=', aarch64_register() | integer()}
    | {'(bool)', maybe_free_aarch64_register(), '==', false}
    | {'(bool)', maybe_free_aarch64_register(), '!=', false}
    | {'(unsigned)', maybe_free_aarch64_register(), '<', aarch64_register()}
    | {{free, aarch64_register()}, '(uint)>=', heap_slack_limit}
    | frame_overlaps_heap
    | {maybe_free_aarch64_register(), '&', non_neg_integer(), '!=', integer()}
    | {{free, aarch64_register()}, '==', {free, aarch64_register()}}.

%% A word of a term built by build_term/4: a value that a move or a load gives,
%% or a word of another term, whose untagged pointer is in a native register.
-type term_word() ::
    integer()
    | aarch64_register()
    | {ptr, aarch64_register()}
    | {x_reg | y_reg, non_neg_integer()}
    | {element, aarch64_register(), non_neg_integer()}.

% ctx->e is 0x50
% ctx->x is 0x58
-define(WORD_SIZE, 8).
%% ctx is pinned in a callee-saved register like jit_state/the table below:
%% invariant for a whole C->native invocation (a primitive returning a
%% different Context* makes generated code return to the scheduler, which
%% re-seeds). Primitives read it via their entry shims; BIFs still take ctx
%% as an explicit argument (materialized with a mov from r21).
-define(CTX_REG, r21).
%% ctx->heap.heap_ptr and ctx->e live in callee-saved registers too. Unlike
%% ctx/jit_state they MUTATE (inline allocs bump hp, allocate/deallocate move
%% e, and C primitives GC): generated code writes them back to ctx before
%% every C call (GC must see a coherent heap) and reloads them after calls
%% that return. Every exit to the scheduler goes through a C call, so the ctx
%% fields are always authoritative when C runs; the dispatch loop only seeds.
-define(HP_REG, r22).
-define(E_REG, r23).
%% Live remaining-reductions count, seeded once per C->native crossing from
%% jit_state->remaining_reductions (opcodesswitch.h inline asm), decremented
%% in-register on every call/call_only with no memory traffic on the hot
%% path. Memory is NOT kept authoritative here (unlike x25-x28): it is only
%% flushed at the specific points that can expose it to C — the
%% call_primitive_last tail (any primitive that may trap/reschedule) and the
%% four *_direct wrappers' fallthrough-to-C branch (their C primitive reads
%% jit_state->remaining_reductions via jit_direct_continuation). Prototyped
%% and benchmarked against the load/subs/store pattern first: see
%% w30-reductions-register-pin memory for the isolated-mechanism measurement
%% that motivated pinning instead of just skipping the store.
-define(REDUCTIONS_REG, r24).
%% jit_state and the primitives table live in callee-saved registers, seeded
%% once per C->native crossing by the scheduler loop (opcodesswitch.h inline
%% asm). C primitives preserve them per the AAPCS64, so generated code never
%% saves, restores or reloads them around calls; r1/r2 become scratch.
-define(JITSTATE_REG, r19).
-define(NATIVE_INTERFACE_REG, r20).
%% Upper bound, in bytes, on the distance between a set_cp site and its
%% return point (the whole call sequence: pending stores, inline fast paths,
%% argument marshalling, the call and its dispatch tail). Used to decide when
%% adding the return offset needs a two-instruction slot; rewrite_cp_offset
%% enforces it with a hard size check.
-define(SET_CP_MAX_SEQUENCE, 2048).
-define(Y_REGS, {?CTX_REG, 16#50}).
-define(HEAP_PTR, {?CTX_REG, 16#18}).
-define(X_REG(N), {?CTX_REG, 16#58 + ((N) * ?WORD_SIZE)}).
-define(CP, {?CTX_REG, 16#E0}).
-define(HEAP_SLACK_LIMIT, {?CTX_REG, 16#1A0}).
-define(FP_REGS, {?JITSTATE_REG, 16#18}).
-define(FP_REG_OFFSET(State, F),
    (F *
        case (State)#state.variant band ?JIT_VARIANT_FLOAT32 of
            0 -> 8;
            _ -> 4
        end)
).
-define(BS, {?CTX_REG, 16#E8}).
-define(BS_OFFSET, {?CTX_REG, 16#F0}).
-define(JITSTATE_CONTINUATION, {?JITSTATE_REG, 16#8}).
-define(JITSTATE_REDUCTIONCOUNT, {?JITSTATE_REG, 16#10}).
%% Dispatcher return address, stored by the scheduler loop's native-entry
%% asm block once per crossing. What leaves generated code for good loads lr
%% from here first (see ?LR_REG).
-define(JITSTATE_DISPATCHER_RET, {?JITSTATE_REG, 16#30}).
-define(PRIMITIVE(N), {?NATIVE_INTERFACE_REG, N * ?WORD_SIZE}).
% module->native_code (see _Static_assert in jit.c); used by the inline
% cross-module return fast path.
-define(MODULE_NATIVE_CODE, 16#78).
% module->fun_table (see _Static_assert in jit.c); used by the inline
% call_fun fast path.
-define(MODULE_FUN_TABLE, 16#30).
% global->atom_table, atom_table->index_to_node, HNode->sort_key (see
% _Static_assert in jit.c); used by the inline atom-vs-atom compare-stub
% fast path. atom_table is the second field of GlobalContext on purpose, so
% this offset holds in every build configuration.
-define(GLOBAL_ATOM_TABLE, 16#8).
-define(ATOM_TABLE_INDEX_TO_NODE, 16#20).
-define(HNODE_SORT_KEY, 16#10).
% Offsets for inlining the imported-BIF pointer resolution at gc_bif call sites.
% Kept in sync with src/libAtomVM/jit.c via _Static_assert.
-define(CTX_EXTENDED_X_REGS, 16#F8).
% ctx->heap.root, whose first field is the next heap fragment, and
% ctx->nif_call_arity (see _Static_assert in jit.c); used by the code that calls
% NIFs, see import_stubs/1.
-define(HEAP_ROOT, {?CTX_REG, 16#8}).
-define(HEAP_FRAGMENT_NEXT, 16#0).
-define(NIF_CALL_ARITY, {?CTX_REG, 16#12C}).
% ctx->current_line (see _Static_assert in jit.c); written by track_line/2,
% only emitted when this jit app is built with -DJIT_LINE_PROFILING
% (AVM_ENABLE_JIT_LINE_PROFILING in CMakeLists.txt). Last field of Context on
% purpose (see the comment there): its offset depends on how many of the
% earlier conditionally-compiled bitfield members are present, so it must be
% measured for the exact build this jit.beam targets, not assumed portable.
-define(CTX_CURRENT_LINE, 16#270).
% struct Bif { struct ExportedFunction base; union { BifImpl0 bif0_ptr; ... }; }
% base is at offset 0, so EXPORTED_FUNCTION_TO_BIF(f) == f and bif0_ptr is here.

%% lr has the address a function continues at when it is done, in the format of
%% ctx->cp, as long as the function has no stack frame. The opcodes that push a
%% frame store lr in it, the ones that pop it load lr back, and in between lr is
%% free: nothing restores it after a call.
%%
%% C code does not see lr. In a function with no frame, lr is stored to ctx->cp
%% before a call and loaded back after it; in a function with a frame, ctx->cp
%% has no meaning, and the offset the primitives get says which case it is (see
%% site_offset/1). The scheduler loop loads lr from ctx->cp when it enters
%% generated code, and so does generated code when it branches to an address that
%% a primitive returned.
-define(LR_REG, r30).
-define(IP0_REG, r16).
-define(IP1_REG, r17).

-define(IS_SINT8_T(X), is_integer(X) andalso X >= -128 andalso X =< 127).
-define(IS_SINT32_T(X), is_integer(X) andalso X >= -16#80000000 andalso X < 16#80000000).
-define(IS_UINT8_T(X), is_integer(X) andalso X >= 0 andalso X =< 255).
-define(IS_UINT32_T(X), is_integer(X) andalso X >= 0 andalso X < 16#100000000).

-define(PARAMETER_REGS, [r0, r1, r2, r3, r4, r5]).

-define(REG_BIT_R0, (1 bsl 0)).
-define(REG_BIT_R1, (1 bsl 1)).
-define(REG_BIT_R2, (1 bsl 2)).
-define(REG_BIT_R3, (1 bsl 3)).
-define(REG_BIT_R4, (1 bsl 4)).
-define(REG_BIT_R5, (1 bsl 5)).
-define(REG_BIT_R6, (1 bsl 6)).
-define(REG_BIT_R7, (1 bsl 7)).
-define(REG_BIT_R8, (1 bsl 8)).
-define(REG_BIT_R9, (1 bsl 9)).
-define(REG_BIT_R10, (1 bsl 10)).
-define(REG_BIT_R11, (1 bsl 11)).
-define(REG_BIT_R12, (1 bsl 12)).
-define(REG_BIT_R13, (1 bsl 13)).
-define(REG_BIT_R14, (1 bsl 14)).
-define(REG_BIT_R15, (1 bsl 15)).
-define(REG_BIT_R16, (1 bsl 16)).
-define(REG_BIT_R17, (1 bsl 17)).
%% r19/r20 never enter the available/used masks (callee-saved, pinned); the
%% bits exist so args_regs/regs_to_mask can pass over them.
-define(REG_BIT_R19, (1 bsl 19)).
-define(REG_BIT_R20, (1 bsl 20)).
-define(REG_BIT_R21, (1 bsl 21)).
%% x25-x28: pinned HOME registers for VM x0-x3 (?JIT_VARIANT_X_REGS_IN_CPU).
%% While native code runs, x0-x3 are there and nowhere else: ctx->x[0..3] has
%% old values, that can be terms that were collected. The dispatch loop
%% declares them clobbered and loads them from ctx->x[0..3] at every
%% C->native crossing. C functions preserve them per the AAPCS64. What a C
%% function reads is stored before the call and what it writes, or moves by
%% collecting garbage, is loaded back after it: see jit_prim_x_regs.hrl.
-define(REG_BIT_R25, (1 bsl 25)).
-define(REG_BIT_R26, (1 bsl 26)).
-define(REG_BIT_R27, (1 bsl 27)).
-define(REG_BIT_R28, (1 bsl 28)).
-define(CALLEE_SAVED_CACHE_MASK,
    (?REG_BIT_R25 bor ?REG_BIT_R26 bor ?REG_BIT_R27 bor ?REG_BIT_R28)
).
-define(X_HOME_COUNT, 4).
-define(ALL_X_HOMES, ((1 bsl ?X_HOME_COUNT) - 1)).
%% What the memory of an x register has in a VM that is built with
%% AVM_JIT_POISON_X_REGS, when it is not the value of the register: a boxed term at
%% an address that is never mapped. It is in opcodesswitch.h too.
-define(X_POISON, 16#00BAD0BAD0BAD002).
-define(X_POISON_BIF, 16#FFF).
%% Registers that hold the preloaded x registers of a loop, in order. They are
%% not the first ones that an instruction takes as scratch registers, so what is
%% preloaded is not lost with the first instruction of the loop.
-define(LOOP_PRELOAD_REGS, [r11, r12, r13, r14, r15]).
%% Largest array index an ldp can reach: its offset is a scaled 7-bit signed
%% immediate, so 504 bytes, so 63 words.
-define(LDP_MAX_INDEX, 63).
%% Largest number of words of a term built by build_term/4: the first stp
%% advances the heap pointer by the size of the term, and the post-index of an
%% stp has the same range.
-define(BUILD_TERM_MAX_WORDS, 63).

-define(AVAILABLE_REGS_MASK,
    (?REG_BIT_R7 bor ?REG_BIT_R8 bor ?REG_BIT_R9 bor ?REG_BIT_R10 bor ?REG_BIT_R11 bor
        ?REG_BIT_R12 bor ?REG_BIT_R13 bor ?REG_BIT_R14 bor ?REG_BIT_R15 bor
        ?REG_BIT_R3 bor ?REG_BIT_R4 bor ?REG_BIT_R5 bor ?REG_BIT_R6 bor
        ?REG_BIT_R2 bor ?REG_BIT_R1 bor ?REG_BIT_R0)
).
-define(SCRATCH_REGS_MASK,
    (?REG_BIT_R7 bor ?REG_BIT_R8 bor ?REG_BIT_R9 bor ?REG_BIT_R10 bor ?REG_BIT_R11 bor
        ?REG_BIT_R12 bor ?REG_BIT_R13 bor ?REG_BIT_R14 bor ?REG_BIT_R15 bor
        ?REG_BIT_R3 bor ?REG_BIT_R4 bor ?REG_BIT_R5 bor ?REG_BIT_R6 bor ?REG_BIT_R17 bor
        ?REG_BIT_R2 bor ?REG_BIT_R1 bor ?REG_BIT_R0)
).

-include("jit_backend_dwarf_impl.hrl").

%%-----------------------------------------------------------------------------
%% @doc Return the word size in bytes, i.e. the sizeof(term) i.e.
%% sizeof(uintptr_t)
%%
%% C code equivalent is:
%% #if UINTPTR_MAX == UINT32_MAX
%%    #define TERM_BYTES 4
%% #elif UINTPTR_MAX == UINT64_MAX
%%    #define TERM_BYTES 8
%% #else
%%    #error "Term size must be either 32 bit or 64 bit."
%% #endif
%%
%% @end
%% @return Word size in bytes
%%-----------------------------------------------------------------------------
-spec word_size() -> 4 | 8.
word_size() -> ?WORD_SIZE.

%%-----------------------------------------------------------------------------
%% @doc Create a new backend state for provided variant, module and stream.
%% @end
%% @param Variant JIT variant to use, ?JIT_VARIANT_PIC with
%% ?JIT_VARIANT_X_REGS_IN_CPU, that is not optional: this is how the VM knows
%% that it can run the code
%% @param StreamModule module to stream instructions
%% @param Stream stream state
%% @return New backend state
%%-----------------------------------------------------------------------------
-spec new(any(), module(), stream()) -> state().
new(Variant, _StreamModule, _Stream) when Variant band ?JIT_VARIANT_X_REGS_IN_CPU =:= 0 ->
    error({unsupported_variant, Variant});
new(Variant, StreamModule, Stream) ->
    #state{
        stream_module = StreamModule,
        stream = Stream,
        branches = #{},
        jump_table_start = 0,
        offset = StreamModule:offset(Stream),
        labels = #{},
        variant = Variant,
        relocations = [],
        regs = jit_regs:new(avail_mask_for_variant(Variant), 0)
    }.

%%-----------------------------------------------------------------------------
%% @doc Access the stream object.
%% @end
%% @param State current backend state
%% @return The stream object
%%-----------------------------------------------------------------------------
-spec stream(state()) -> stream().
stream(#state{stream = Stream}) ->
    Stream.

%%-----------------------------------------------------------------------------
%% @doc Get the current offset in the stream
%% @end
%% @param State current backend state
%% @return The current offset
%%-----------------------------------------------------------------------------
-spec offset(state()) -> non_neg_integer().
offset(#state{stream_module = StreamModule, stream = Stream}) ->
    StreamModule:offset(Stream).

%%-----------------------------------------------------------------------------
%% @doc Get the current offset in the format the primitives expect: it is
%% relative to the start of the code, as the offset in a continuation, and its
%% lowest bit is set if the function has no stack frame (see
%% JIT_OFFSET_FRAMELESS in jit.h).
%% @end
%% @param State current backend state
%% @return The offset to give to a primitive
%%-----------------------------------------------------------------------------
-spec site_offset(state()) -> non_neg_integer().
site_offset(#state{offset = CodeOffset, frame = Frame} = State) ->
    set_site_frame(offset(State) - CodeOffset, Frame).

%%-----------------------------------------------------------------------------
%% @doc Get what primitives expect for a site in a register, for code that several
%% sites share.
%% @end
%% @param State current backend state
%% @param SiteOffset what site_offset/1 returned at the site
%%-----------------------------------------------------------------------------
-spec move_site_to_native_register(state(), non_neg_integer()) -> {state(), aarch64_register()}.
move_site_to_native_register(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State, SiteOffset
) ->
    Reg = first_avail(jit_regs:available_regs(Regs0)),
    Code = site_address_code(State, StreamModule:offset(Stream0), Reg, SiteOffset),
    Regs1 = jit_regs:alloc_reg(jit_regs:invalidate_reg(Regs0, Reg), reg_bit(Reg)),
    {State#state{stream = StreamModule:append(Stream0, Code), regs = Regs1}, Reg}.

%% @private
set_site_frame(SiteOffset, framed) -> SiteOffset band (bnot 1);
set_site_frame(SiteOffset, frameless) -> SiteOffset bor 1.

%%-----------------------------------------------------------------------------
%% @doc Start the code of a site that is emitted out of line.
%% @end
%% @param State current backend state
%% @param SiteOffset what site_offset/1 returned at the site
%% @return Updated backend state, and whether the function has a stack frame
%%-----------------------------------------------------------------------------
-spec enter_site(state(), non_neg_integer()) -> {state(), framed | frameless}.
enter_site(State, SiteOffset) when SiteOffset band 1 =:= 1 ->
    {set_frame_state(State, frameless), frameless};
enter_site(State, _SiteOffset) ->
    {set_frame_state(State, framed), framed}.

%%-----------------------------------------------------------------------------
%% @doc Tell whether the function has a stack frame from this point, which is
%% to be done at every label and after the opcodes that push or pop a frame.
%% @end
%% @param State current backend state
%% @param Frame whether the function has a stack frame
%% @return Updated backend state
%%-----------------------------------------------------------------------------
-spec set_frame_state(state(), framed | frameless) -> state().
set_frame_state(State, framed) -> State#state{frame = framed, lr = dead};
set_frame_state(State, frameless) -> State#state{frame = frameless, lr = live}.

%% @private
%% What goes before and after an instruction that changes lr, other than in the
%% opcodes that make a new continuation. After it, lr is as after_call_lr/1 says.
save_lr_code(live) -> jit_aarch64_asm:str(?LR_REG, ?CP);
save_lr_code(_) -> <<>>.

%% @private
restore_lr_code(dead) -> <<>>;
restore_lr_code(_) -> jit_aarch64_asm:ldr(?LR_REG, ?CP).

%% @private
after_call_lr(dead) -> dead;
after_call_lr(_) -> saved.

%% @private
%% What is known of lr where several paths meet, or in code that several sites
%% share.
forget_saved_lr(#state{lr = saved} = State) -> State#state{lr = live};
forget_saved_lr(State) -> State.

%% @private
%% What is known of lr after a block that is not always executed.
merge_lr(LR, LR) -> LR;
merge_lr(saved, live) -> live;
merge_lr(live, saved) -> live.

%% @private
%% Code that is emitted later for the current site.
at_site(#state{frame = Frame, lr = LR}, BodyFun) ->
    fun(State) -> BodyFun(State#state{frame = Frame, lr = LR}) end.

%%-----------------------------------------------------------------------------
%% @doc Primitive-call relocations recorded in JIT_VARIANT_RELOC mode, as a list
%% of {ByteOffset, PrimitiveIndex} (ByteOffset relative to the stream start,
%% i.e. including the chunk info header). Empty in non-reloc mode.
%% @end
%%-----------------------------------------------------------------------------
-spec relocations(state()) -> [{non_neg_integer(), non_neg_integer()}].
relocations(#state{relocations = Relocations}) ->
    Relocations.

%% Registers the allocator may use. With jit_state/native_interface pinned in
%% r19/r20, the parameter registers r1/r2 are plain scratch in both variants.
-spec avail_mask(state()) -> non_neg_integer().
avail_mask(#state{variant = Variant}) ->
    avail_mask_for_variant(Variant).

avail_mask_for_variant(_Variant) ->
    ?AVAILABLE_REGS_MASK.

%%-----------------------------------------------------------------------------
%% @doc Flush the current state (unused on aarch64)
%% @end
%% @param State current backend state
%% @return The flushed state
%%-----------------------------------------------------------------------------
-spec flush(state()) -> state().
flush(#state{} = State) ->
    State.

%%-----------------------------------------------------------------------------
%% @doc Emit a debugger of breakpoint instruction. This is used for debugging
%% and not in production.
%% @end
%% @param State current backend state
%% @return The updated backend state
%%-----------------------------------------------------------------------------
-spec debugger(state()) -> state().
debugger(#state{stream_module = StreamModule, stream = Stream0} = State) ->
    Stream1 = StreamModule:append(Stream0, jit_aarch64_asm:brk(0)),
    State#state{stream = Stream1}.

%% Native-register allocation bookkeeping (used_regs/1, available_regs/1,
%% free_native_registers/2, free_native_register/2, assert_all_native_free/1,
%% first_avail/1, mask_to_list/1, args_regs/1, prepare_call_scratch/1) is shared
%% across the register-based backends and flows through jit_regs.
-define(FIRST_AVAIL_REGS, [r7, r8, r9, r10, r11, r12, r13, r14, r15, r3, r4, r5, r6, r2, r1, r0]).

%% Pinned home register of VM x register X (X < ?X_HOME_COUNT).
x_home(0) -> r25;
x_home(1) -> r26;
x_home(2) -> r27;
x_home(3) -> r28.

%% Load VM x register X into Dst: homed registers use a reg-reg mov.
x_read(Dst, X) when is_integer(X), X < ?X_HOME_COUNT ->
    jit_aarch64_asm:mov(Dst, x_home(X));
x_read(Dst, X) ->
    jit_aarch64_asm:ldr(Dst, ?X_REG(X)).

%% Copy Src to VM x register X if it has a home. The others are stored to memory:
%% see x_store_code/2.
%%
%% Every copy of a register to a home is done here, with what the home was known
%% to have being forgotten: a load to an x register is done in its home, that is
%% then known to have, for example, the value of a y register, and this is no
%% longer the case once the x register is written with something else. The other
%% writes to a home are loads that record what they load, and calls, after which
%% nothing is known.
x_home_update(Src, X, Regs) when is_integer(X), X < ?X_HOME_COUNT ->
    case x_home(X) of
        Src -> {<<>>, Regs};
        Home -> {jit_aarch64_asm:mov(Home, Src), jit_regs:invalidate_reg(Regs, Home)}
    end;
x_home_update(_Src, _X, Regs) ->
    {<<>>, Regs}.

%% @private
%% Store Src to VM x register X, except if it has a home, which is then what is to
%% be written.
x_store_code(_Src, X) when is_integer(X), X < ?X_HOME_COUNT -> <<>>;
x_store_code(Src, X) -> jit_aarch64_asm:str(Src, ?X_REG(X)).

%% @private
%% The registers of a set of prim_x_regs/1 that have a home, one bit for each.
x_homes_mask(none, _Args) ->
    0;
x_homes_mask(stored, _Args) ->
    0;
x_homes_mask(all, _Args) ->
    ?ALL_X_HOMES;
x_homes_mask({regs, N}, _Args) ->
    first_x_homes(N);
x_homes_mask({live, Pos}, Args) ->
    case lists:nth(Pos, Args) of
        Live when is_integer(Live), Live >= 0 -> first_x_homes(Live);
        _ -> ?ALL_X_HOMES
    end;
x_homes_mask({mask, Pos}, Args) ->
    case lists:nth(Pos, Args) of
        Mask when is_integer(Mask), Mask >= 0, Mask < ?LIVE_UNKNOWN -> Mask band ?ALL_X_HOMES;
        _ -> ?ALL_X_HOMES
    end.

%% @private
first_x_homes(N) when N < ?X_HOME_COUNT -> (1 bsl N) - 1;
first_x_homes(_N) -> ?ALL_X_HOMES.

%% @private
%% What goes before a call to a C function that reads the x registers of Mask, and
%% what goes after it if they are to be loaded back.
store_x_homes_code(Mask) ->
    x_homes_code(Mask, fun jit_aarch64_asm:stp/3, fun jit_aarch64_asm:str/2).

%% @private
load_x_homes_code(Mask) ->
    x_homes_code(Mask, fun jit_aarch64_asm:ldp/3, fun jit_aarch64_asm:ldr/2).

%% @private
x_homes_code(Mask, Pair, Single) ->
    <<
        <<
            (case (Mask bsr X) band 3 of
                0 -> <<>>;
                1 -> Single(x_home(X), ?X_REG(X));
                2 -> Single(x_home(X + 1), ?X_REG(X + 1));
                3 -> Pair(x_home(X), x_home(X + 1), ?X_REG(X))
            end)/binary
        >>
     || X <- [0, 2]
    >>.

%% @private
%% With ?JIT_VARIANT_POISON_X_REGS, every x register that has a home and that is not
%% stored before a call to a C function has ?X_POISON in memory during the call: a
%% function that reads it does not get an old value that may happen to be right.
%% After the call, those that are not loaded back must have the same as before: if
%% not, the function wrote to them, and native code does not see it. In both cases
%% prim_x_regs/1 is wrong. The brk instruction has the number of the primitive, or
%% ?X_POISON_BIF.
poison_before_call(#state{variant = Variant}, _Stored) when
    Variant band ?JIT_VARIANT_POISON_X_REGS =:= 0
->
    <<>>;
poison_before_call(_State, already_stored) ->
    <<>>;
poison_before_call(_State, Stored) ->
    Stores = <<
        <<(jit_aarch64_asm:str(r17, ?X_REG(X)))/binary>>
     || X <- lists:seq(0, ?X_HOME_COUNT - 1), Stored band (1 bsl X) =:= 0
    >>,
    case Stores of
        <<>> -> <<>>;
        _ -> <<(jit_aarch64_asm:mov(r17, ?X_POISON))/binary, Stores/binary>>
    end.

%% @private
%% ip0 and r17 are free after a call. Written has the registers that the function
%% may write to, because they are loaded back or because they are not live.
check_after_call(#state{variant = Variant}, _Stored, _Written, _Who) when
    Variant band ?JIT_VARIANT_POISON_X_REGS =:= 0
->
    <<>>;
check_after_call(_State, already_stored, _Written, _Who) ->
    <<>>;
check_after_call(_State, Stored, Written, Who) ->
    Checks = <<
        <<
            (jit_aarch64_asm:ldr(r17, ?X_REG(X)))/binary,
            (case Stored band (1 bsl X) of
                0 -> jit_aarch64_asm:cmp(r17, ?IP0_REG);
                _ -> jit_aarch64_asm:cmp(r17, x_home(X))
            end)/binary,
            (jit_aarch64_asm:bcc(eq, 8))/binary,
            (jit_aarch64_asm:brk(Who))/binary
        >>
     || X <- lists:seq(0, ?X_HOME_COUNT - 1), Written band (1 bsl X) =:= 0
    >>,
    case Checks of
        <<>> -> <<>>;
        _ -> <<(jit_aarch64_asm:mov(?IP0_REG, ?X_POISON))/binary, Checks/binary>>
    end.
-define(MASK_TO_LIST_REGS, ?FIRST_AVAIL_REGS).
-define(JITSTATE_ARG_REG, ?JITSTATE_REG).
-include("jit_backend_regs_impl.hrl").

%%-----------------------------------------------------------------------------
%% @doc Emit the jump table at the beginning of the module. Branches will be
%% updated afterwards with update_branches/2. Emit branches for labels from
%% 0 (special entry for lines and labels information) to LabelsCount included
%% (special entry for OP_INT_CALL_END).
%% @end
%% @param State current backend state
%% @param LabelsCount number of labels in the module.
%% @return Updated backend state
%%-----------------------------------------------------------------------------
-spec jump_table(state(), pos_integer()) -> state().
jump_table(#state{} = StateP, LabelsCount) ->
    #state{stream_module = StreamModule, stream = Stream0} = State = pending_clear_all(StateP),
    JumpTableStart = StreamModule:offset(Stream0),
    jump_table0(State#state{jump_table_start = JumpTableStart}, 0, LabelsCount).

-spec jump_table0(state(), non_neg_integer(), pos_integer()) -> state().
jump_table0(State, N, LabelsCount) when N > LabelsCount ->
    State;
jump_table0(
    #state{stream_module = StreamModule, stream = Stream0} = State,
    N,
    LabelsCount
) ->
    % Placeholder jumps to next entry
    BranchInstr = jit_aarch64_asm:b(4),
    Stream1 = StreamModule:append(Stream0, BranchInstr),
    jump_table0(State#state{stream = Stream1}, N + 1, LabelsCount).

%%-----------------------------------------------------------------------------
%% @doc Patch a single branch in the stream
%% @end
%% @param StreamModule stream module
%% @param Stream stream state
%% @param Offset offset of the branch to patch
%% @param Type type of the branch
%% @param LabelOffset target label offset
%% @return Updated stream
%%-----------------------------------------------------------------------------
-spec patch_branch(module(), stream(), non_neg_integer(), any(), non_neg_integer()) -> stream().
patch_branch(StreamModule, Stream, Offset, Type, LabelOffset) ->
    Rel = LabelOffset - Offset,
    NewInstr =
        case Type of
            {bcc, CC} -> jit_aarch64_asm:bcc(CC, Rel);
            {adr, Reg} -> adr_far(Reg, Rel);
            b -> jit_aarch64_asm:b(Rel);
            bl -> jit_aarch64_asm:bl(Rel)
        end,
    StreamModule:replace(Stream, Offset, NewInstr).

%% @private
%% Load PC + Rel, which is known, in Reg.
adr_near(Reg, Rel) when Rel >= -1048576 andalso Rel =< 1048572 -> jit_aarch64_asm:adr(Reg, Rel);
adr_near(Reg, Rel) -> adr_far(Reg, Rel).

%% @private
%% @doc Materialize PC + Rel into Reg with a fixed-size two-instruction
%% sequence (adr + add/sub lsl #12), covering ±16MB. Placeholder sites that
%% are patched later must always emit this form so the patch fits in place.
-spec adr_far(jit_aarch64_asm:aarch64_gpr_register(), integer()) -> binary().
adr_far(Reg, Rel) ->
    AdrImm = Rel rem 4096,
    Hi = Rel div 4096,
    Adr = jit_aarch64_asm:adr(Reg, AdrImm),
    Adj =
        if
            Hi >= 0 -> jit_aarch64_asm:add(Reg, Reg, Hi, {lsl, 12});
            true -> jit_aarch64_asm:sub(Reg, Reg, -Hi, {lsl, 12})
        end,
    <<Adr/binary, Adj/binary>>.

%%-----------------------------------------------------------------------------
%% @doc Patch all branches targeting a specific label and return remaining branches
%% @end
%% @param StreamModule stream module
%% @param Stream stream state
%% @param TargetLabel label to patch branches for
%% @param LabelOffset offset of the target label
%% @param Branches list of pending branches
%% @return {UpdatedStream, RemainingBranches}
%%-----------------------------------------------------------------------------
-spec patch_branches_for_label(
    module(),
    stream(),
    integer() | reference(),
    non_neg_integer(),
    #{integer() | reference() => [{non_neg_integer(), non_neg_integer()}]}
) ->
    {stream(), #{integer() | reference() => [{non_neg_integer(), non_neg_integer()}]}}.
patch_branches_for_label(StreamModule, Stream, TargetLabel, LabelOffset, Branches) ->
    case Branches of
        #{TargetLabel := BrList} ->
            Stream1 = lists:foldl(
                fun({Offset, Type}, AccStream) ->
                    patch_branch(StreamModule, AccStream, Offset, Type, LabelOffset)
                end,
                Stream,
                BrList
            ),
            {Stream1, maps:remove(TargetLabel, Branches)};
        _ ->
            {Stream, Branches}
    end.

%%-----------------------------------------------------------------------------
%% @doc Rewrite stream to update all branches for labels.
%% @end
%% @param State current backend state
%% @return Updated backend state
%%-----------------------------------------------------------------------------
-spec update_branches(state()) -> state().
update_branches(
    #state{
        stream_module = StreamModule,
        stream = Stream0,
        branches = Branches,
        labels = Labels,
        fused_branches = Fused
    } = State
) ->
    Stream1 = maps:fold(
        fun(Label, BrList, AccStream) ->
            #{Label := LabelOffset} = Labels,
            lists:foldl(
                fun({Offset, Type}, AccStream2) ->
                    patch_branch(StreamModule, AccStream2, Offset, Type, LabelOffset)
                end,
                AccStream,
                BrList
            )
        end,
        Stream0,
        Branches
    ),
    %% Resolve forward fused guard branches now that every label offset is
    %% known; oversized ones are collected in overflows for the backtrack loop.
    {Stream2, Overflows} = resolve_fused_branches(StreamModule, Stream1, Fused, Labels, #{}),
    State#state{stream = Stream2, branches = #{}, fused_branches = [], overflows = Overflows}.

%%-----------------------------------------------------------------------------
%% @doc Emit a call (call with return) to a primitive with arguments. This
%% function converts arguments and pass them following the backend ABI
%% convention. It also saves scratch registers we need to preserve.
%% @end
%% @param State current backend state
%% @param Primitive index to the primitive to call
%% @param Args arguments to pass to the primitive
%% @return Updated backend state
%%-----------------------------------------------------------------------------
-spec call_primitive(state(), non_neg_integer(), [arg()]) -> {state(), aarch64_register()}.
call_primitive(
    #state{
        stream_module = StreamModule,
        stream = Stream0
    } = State,
    Primitive,
    Args0
) ->
    %% Pinned-register convention: primitives read ctx and jit_state from
    %% x21/x19 and do not take them as parameters. (BIF/computed-pointer
    %% calls go through call_func_ptr directly and keep their ctx argument.)
    Args = primitive_args(Primitive, Args0),
    Pure = prim_pure(Primitive),
    %% A primitive that may return a different Context can have terminated
    %% this one: its call sites reload hp/e themselves, past the untagged
    %% early-out, where the context is known to be alive.
    Reload =
        case {Pure, prim_returns_context(Primitive)} of
            {true, _} -> none;
            {_, true} -> deferred;
            _ -> here
        end,
    %% What the homes of x0-x3 are known to have, in addition to the x registers,
    %% survives the call when the primitive does not collect: pure (this includes
    %% ?PRIM_TRIM_LIVE_REGS, that only frees extended registers), or allocating
    %% strictly within the caller's reservation (prim_no_gc). Pure alone still
    %% gates the hp/e sync.
    CacheSafe = Pure orelse prim_no_gc(Primitive),
    {StoredSet, LoadedSet} = prim_x_regs(Primitive),
    Loaded =
        case Reload of
            %% The code that checks the result loads all of them: the function that
            %% it goes to reads its arguments there
            deferred ->
                all = LoadedSet,
                ?ALL_X_HOMES;
            _ ->
                x_homes_mask(LoadedSet, Args0)
        end,
    Stored =
        case StoredSet of
            stored -> already_stored;
            _ -> x_homes_mask(StoredSet, Args0)
        end,
    XRegs = {Stored, Loaded, Loaded, Primitive},
    case (State#state.variant band ?JIT_VARIANT_RELOC) =/= 0 of
        true ->
            %% Direct, loader-relocated call: no table load, emit the branch in
            %% call_func_ptr from the {primitive, _} form.
            call_func_ptr0(State, {primitive, Primitive}, Args, {Pure, Reload, CacheSafe, XRegs});
        false ->
            PrepCall =
                case Primitive of
                    0 ->
                        jit_aarch64_asm:ldr(?IP0_REG, {?NATIVE_INTERFACE_REG, 0});
                    N ->
                        jit_aarch64_asm:ldr(?IP0_REG, {?NATIVE_INTERFACE_REG, N * ?WORD_SIZE})
                end,
            Stream1 = StreamModule:append(Stream0, PrepCall),
            StateCall = State#state{stream = Stream1},
            call_func_ptr0(StateCall, {free, ?IP0_REG}, Args, {Pure, Reload, CacheSafe, XRegs})
    end.

%%-----------------------------------------------------------------------------
%% @doc Emit a jump (call without return) to a primitive with arguments. This
%% function converts arguments and pass them following the backend ABI
%% convention.
%% @end
%% @param State current backend state
%% @param Primitive index to the primitive to call
%% @param Args arguments to pass to the primitive
%% @return Updated backend state
%%-----------------------------------------------------------------------------
-spec call_primitive_last(state(), non_neg_integer(), [arg()]) -> state().
call_primitive_last(
    #state{} = StateP,
    Primitive,
    Args0
) ->
    %% Pinned-register convention: primitives read ctx and jit_state from
    %% x21/x19 and do not take them as parameters.
    Args = primitive_args(Primitive, Args0),
    %% Tail call into C: argument setup below reads x registers from the
    %% context (set_args), so pending stores must persist.
    #state{
        stream_module = StreamModule,
        stream = Stream0
    } = State0 = pending_clear_all(StateP),
    % We need a register for the function pointer that should not be used as a parameter
    % Since we're not returning, we can use all scratch registers except
    % registers used for parameters
    Reloc = (State0#state.variant band ?JIT_VARIANT_RELOC) =/= 0,
    #{temp := Temp, available_mask := AvailableRegs1, used_mask := UsedRegs} =
        prepare_call_scratch(Args),
    Stream1 =
        case Reloc of
            true ->
                %% No table load: the tail branch below is loader-relocated.
                Stream0;
            false ->
                PrepCall =
                    case Primitive of
                        0 ->
                            jit_aarch64_asm:ldr(Temp, {?NATIVE_INTERFACE_REG, 0});
                        N ->
                            jit_aarch64_asm:ldr(Temp, {?NATIVE_INTERFACE_REG, N * ?WORD_SIZE})
                    end,
                StreamModule:append(Stream0, PrepCall)
        end,
    State1 = set_args(
        State0#state{
            stream = Stream1,
            regs = jit_regs:set_masks(
                jit_regs:invalidate_reg(State0#state.regs, Temp), AvailableRegs1, UsedRegs
            )
        },
        Args
    ),
    #state{stream = Stream2a} = State1,
    %% Write hp/e back to ctx before tail-calling into C (see call_func_ptr).
    %% Also flush the pinned reduction count: this primitive is one that may
    %% not return directly (trap/reschedule), the only class of call visible
    %% to jit_direct_continuation / jit_schedule_next_cp, so every call
    %% through here needs the register's current value in memory.
    %% Nothing is loaded back: the scheduler loop does it.
    {StoredSet, _LoadedSet} = prim_x_regs(Primitive),
    Stored = x_homes_mask(StoredSet, Args0),
    WB = <<
        (store_x_homes_code(Stored))/binary,
        (poison_before_call(State0, Stored))/binary,
        (jit_aarch64_asm:str(?HP_REG, ?HEAP_PTR))/binary,
        (jit_aarch64_asm:str(?E_REG, ?Y_REGS))/binary,
        (jit_aarch64_asm:str_w(?REDUCTIONS_REG, ?JITSTATE_REDUCTIONCOUNT))/binary
    >>,
    %% The primitive returns to the scheduler loop.
    LRCode = <<
        (save_lr_code(State1#state.lr))/binary,
        (jit_aarch64_asm:ldr(?LR_REG, ?JITSTATE_DISPATCHER_RET))/binary
    >>,
    Stream2 = StreamModule:append(Stream2a, <<WB/binary, LRCode/binary>>),
    {Stream3, Relocations1} =
        case Reloc of
            true ->
                %% Tail call: single direct branch, loader-bound to the primitive
                %% or its in-module veneer.
                BOffset = StreamModule:offset(Stream2),
                {StreamModule:append(Stream2, jit_aarch64_asm:b(0)), [
                    {BOffset, Primitive} | State1#state.relocations
                ]};
            false ->
                {StreamModule:append(Stream2, jit_aarch64_asm:br(Temp)), State1#state.relocations}
        end,
    State1#state{
        stream = Stream3,
        relocations = Relocations1,
        regs = jit_regs:set_masks(
            jit_regs:unreachable(State1#state.regs), avail_mask(State1), 0
        )
    }.

%%-----------------------------------------------------------------------------
%% @doc Record a deferred (outlined) raise. The raise site has already branched
%% to `StubRef' when the error condition holds; the tail-calling raise itself is
%% emitted at the module tail by `jit:flush_deferred_raises/2'. `SiteOffset' is
%% the site's offset (see site_offset/1), used to make the stack trace. Whether
%% there is a stack frame is what is true now: it may have changed since the
%% offset was taken, as the opcode that pops the frame may fail after it did.
%% @end
%%-----------------------------------------------------------------------------
-spec add_deferred_raise(state(), reference(), non_neg_integer(), non_neg_integer(), [arg()]) ->
    state().
add_deferred_raise(
    #state{deferred_raises = DR, frame = Frame} = State, StubRef, SiteOffset, Prim, ExtraArgs
) ->
    Raise = {StubRef, set_site_frame(SiteOffset, Frame), Prim, ExtraArgs},
    State#state{deferred_raises = [Raise | DR]}.

%%-----------------------------------------------------------------------------
%% @doc Return the recorded deferred raises (in emission order) and clear them.
%% @end
%%-----------------------------------------------------------------------------
-spec take_deferred_raises(state()) ->
    {[{reference(), non_neg_integer(), non_neg_integer(), [arg()]}], state()}.
take_deferred_raises(#state{deferred_raises = DR} = State) ->
    {lists:reverse(DR), State#state{deferred_raises = []}}.

%%-----------------------------------------------------------------------------
%% @doc Get-or-register the per-module callable stub for Key. The body is
%% emitted once at the module tail (jit:flush_deferred_stubs/2); every site
%% reaches it with `bl' (bl_to_label/2) and saves lr if it needs it, as for any
%% primitive call.
%% @end
%%-----------------------------------------------------------------------------
-spec stub_ref(state(), term(), fun((state()) -> state())) -> {state(), reference()}.
stub_ref(#state{stubs = Stubs, deferred_stubs = DS} = State, Key, BodyFun) ->
    case Stubs of
        #{Key := Ref} ->
            {State, Ref};
        _ ->
            Ref = make_ref(),
            {
                State#state{
                    stubs = Stubs#{Key => Ref},
                    deferred_stubs = [{Ref, BodyFun} | DS]
                },
                Ref
            }
    end.

%%-----------------------------------------------------------------------------
%% @doc Register a block to be emitted at the module tail, and return the label
%% that reaches it. Unlike stub_ref/3 the block is never shared: it is the cold
%% arm of one specific site, which branches to it and which the block branches
%% back to. Keeping it out of line leaves the hot path contiguous.
%% @end
%%-----------------------------------------------------------------------------
-spec add_deferred_stub(state(), fun((state()) -> state())) -> {state(), reference()}.
add_deferred_stub(#state{deferred_stubs = DS} = State, BodyFun) ->
    Ref = make_ref(),
    {State#state{deferred_stubs = [{Ref, at_site(State, BodyFun)} | DS]}, Ref}.

-spec take_deferred_stubs(state()) -> {[{reference(), fun((state()) -> state())}], state()}.
take_deferred_stubs(#state{deferred_stubs = DS} = State) ->
    {lists:reverse(DS), State#state{deferred_stubs = []}}.

%% @private Emit a bl to a known offset or to a (possibly not yet emitted) label;
%% patched like any other branch when the label is added.
-spec bl_to_label(state(), integer() | reference() | {offset, non_neg_integer()}) -> state().
bl_to_label(
    #state{stream_module = StreamModule, stream = Stream0} = State, {offset, TargetOffset}
) ->
    I = jit_aarch64_asm:bl(TargetOffset - StreamModule:offset(Stream0)),
    State#state{stream = StreamModule:append(Stream0, I)};
bl_to_label(#state{labels = Labels} = State, Label) when is_map_key(Label, Labels) ->
    bl_to_label(State, {offset, map_get(Label, Labels)});
bl_to_label(
    #state{stream_module = StreamModule, stream = Stream0, branches = Branches} = State, Label
) ->
    Offset = StreamModule:offset(Stream0),
    Stream1 = StreamModule:append(Stream0, jit_aarch64_asm:bl(0)),
    Branches1 = maps:update_with(Label, fun(L) -> [{Offset, bl} | L] end, [{Offset, bl}], Branches),
    State#state{stream = Stream1, branches = Branches1}.

%%-----------------------------------------------------------------------------
%% @doc Compare two terms of any type, as term_compare() does, and jump to a label
%% depending on the result.
%%
%% Two small integers are compared here: both have the same tag, in the lowest bits, so
%% the order of the words is the one of the integers. One test is for both tags. For all
%% other terms, this calls the code of term_comparison_stub/2, that gives its result in
%% the flags as cmp does. So the same branch is after both.
%%
%% The call only changes x0 to x6, x16 and x17: other registers still have the VM
%% registers they had. None of these is the home of a VM register, and terms are read from
%% the homes, so nothing has to be stored for the call.
%% @end
%% @param StateP current backend state
%% @param Comparison the two terms and the comparison that jumps when it holds
%% @param Label label to jump to
%% @return Updated backend state, where the native registers of the operands are free
%%-----------------------------------------------------------------------------
-spec jump_to_label_if_terms(
    state(), {value(), '<' | '>=' | '==' | '!=', value()}, integer() | reference()
) -> state().
jump_to_label_if_terms(StateP, {Left, Op, Right}, Label) ->
    {CC, Key, StubFun} =
        case Op of
            '<' -> {lt, term_order, fun term_order_stub/1};
            '>=' -> {ge, term_order, fun term_order_stub/1};
            '==' -> {eq, term_equality, fun term_equality_stub/1};
            '!=' -> {ne, term_equality, fun term_equality_stub/1}
        end,
    %% An integer is the second operand of cmp
    {First, Second, JumpCC} =
        case is_integer(Left) andalso not is_integer(Right) of
            true -> {Right, Left, opposite_order_cc(CC)};
            false -> {Left, Right, CC}
        end,
    %% The comparison can fail: the exception finds the stores to VM registers
    State0 = pending_clear_all(StateP),
    {State1, FirstReg, FirstUsed} = comparison_operand(State0, First),
    {State2, SecondOperand, SecondUsed} =
        case is_integer(Second) of
            true -> {State1, Second, []};
            false -> comparison_operand(State1, Second)
        end,
    State3 = free_native_registers(State2, FirstUsed ++ SecondUsed),
    %% Nothing else than the operands is in use: the call would change it
    ok = assert_all_native_free(State3),
    #state{lr = LR} = State3,
    {State4, Stub} = stub_ref(State3, Key, StubFun),
    BeforeCall = <<
        (comparison_arguments(FirstReg, SecondOperand))/binary, (save_lr_code(LR))/binary
    >>,
    AfterCall = restore_lr_code(LR),
    {State5, LR1} =
        case compare_small_integers(FirstReg, SecondOperand) of
            none ->
                StateA = bl_to_label(append_code(State4, BeforeCall), Stub),
                {append_code(StateA, AfterCall), after_call_lr(LR)};
            {Test, Compare} ->
                SkipCompare = jit_aarch64_asm:b(4 + byte_size(Compare)),
                CallSize = 4,
                SkipCall = jit_aarch64_asm:bcc(
                    eq,
                    4 + byte_size(BeforeCall) + CallSize + byte_size(AfterCall) +
                        byte_size(SkipCompare)
                ),
                StateA = append_code(
                    State4, <<Test/binary, SkipCall/binary, BeforeCall/binary>>
                ),
                StateB = bl_to_label(StateA, Stub),
                %% lr is as it was, but it may not have been stored
                {
                    append_code(
                        StateB, <<AfterCall/binary, SkipCompare/binary, Compare/binary>>
                    ),
                    LR
                }
        end,
    Regs = lists:foldl(
        fun(Reg, Acc) -> jit_regs:invalidate_reg(Acc, Reg) end,
        State5#state.regs,
        [r0, r1, r2, r3, r4, r5, r6]
    ),
    BranchOffset = offset(State5),
    SkipCC = invert_cc(JumpCC),
    State6 = append_code(State5#state{regs = Regs, lr = LR1}, jit_aarch64_asm:bcc(SkipCC, 0)),
    complete_cond_branch(State6, SkipCC, Label, BranchOffset).

%% @private
%% The register that has the operand of a comparison, and what is to be freed
comparison_operand(State, {x_reg, X}) when is_integer(X), X < ?X_HOME_COUNT ->
    {State, x_home(X), []};
comparison_operand(State0, Value) ->
    {State1, Reg} = move_to_native_register(State0, Value),
    {State1, Reg, [Reg]}.

%% @private
%% The condition that A op B needs, when the flags are those of the comparison of B
%% with A
opposite_order_cc(lt) -> gt;
opposite_order_cc(ge) -> le;
opposite_order_cc(CC) when CC =:= eq; CC =:= ne -> CC.

%% @private
%% Move the operands of a comparison to x0 and x1
comparison_arguments(r1, r0) ->
    <<
        (jit_aarch64_asm:mov(r17, r0))/binary,
        (jit_aarch64_asm:mov(r0, r1))/binary,
        (jit_aarch64_asm:mov(r1, r17))/binary
    >>;
comparison_arguments(First, r0) ->
    <<(jit_aarch64_asm:mov(r1, r0))/binary, (move_reg_if_different(First, r0))/binary>>;
comparison_arguments(First, Second) when is_integer(Second) ->
    <<(move_reg_if_different(First, r0))/binary, (jit_aarch64_asm:mov(r1, Second))/binary>>;
comparison_arguments(First, Second) ->
    <<(move_reg_if_different(First, r0))/binary, (move_reg_if_different(Second, r1))/binary>>.

%% @private
move_reg_if_different(Reg, Reg) -> <<>>;
move_reg_if_different(From, To) -> jit_aarch64_asm:mov(To, From).

%% @private
%% The test of the tags, after which the condition is eq if both terms are small
%% integers, and their comparison. All bits of this tag are set, so they are in the
%% conjunction of two terms if both are small integers, and only then. There is none if
%% the second term is known not to be one.
compare_small_integers(_Reg, Imm) when
    is_integer(Imm), Imm band ?TERM_IMMED_TAG_MASK =/= ?TERM_INTEGER_TAG
->
    none;
compare_small_integers(Reg, Second) ->
    ?TERM_IMMED_TAG_MASK = ?TERM_INTEGER_TAG,
    Both =
        case is_integer(Second) of
            true ->
                jit_aarch64_asm:and_(r17, Reg, ?TERM_IMMED_TAG_MASK);
            false ->
                <<
                    (jit_aarch64_asm:and_(r17, Reg, Second))/binary,
                    (jit_aarch64_asm:and_(r17, r17, ?TERM_IMMED_TAG_MASK))/binary
                >>
        end,
    {
        <<Both/binary, (jit_aarch64_asm:cmp(r17, ?TERM_INTEGER_TAG))/binary>>,
        jit_aarch64_asm:cmp(Reg, Second)
    }.

%% @private
term_order_stub(State) -> term_comparison_stub(State, ?TERM_COMPARE_NO_OPTS).

%% @private
term_equality_stub(State) -> term_comparison_stub(State, ?TERM_COMPARE_EQUAL_ONLY).

%% @private
%% Compare the terms in x0 and x1 and return with the flags of cmp, for signed integers,
%% whatever the terms are: "less" if the term in x0 is before the other one in the order
%% of terms. If Opts is ?TERM_COMPARE_EQUAL_ONLY, only the zero flag matters.
%%
%% This calls term_compare(), that knows the order of terms, but for these pairs:
%% <ul>
%% <li>the same word twice: the terms are equal, whatever they are, as this is also what
%% term_compare() looks at first;</li>
%% <li>two small integers;</li>
%% <li>a small integer and another immediate term, as numbers are before all other terms
%% and no other immediate term is a number;</li>
%% <li>two atoms, that are different ones since the words are. Their order is the one of
%% the first 8 bytes of their names, that the atom table has as an integer. If they are
%% the same, term_compare() compares the names. The atom table can grow meanwhile, but
%% this needs no lock, as atom_table_cmp_using_atom_index() that does the same: what
%% it has about an atom is written before any term can have this atom, and does not
%% change or move, and the arrays of pointers that were replaced are not freed. The
%% address of each load is what the previous one read, so they are done in this order,
%% and an atom in a term cannot be newer than what gave this term to the scheduler;</li>
%% <li>two tuples of the same arity, if the first elements that are not the same word are
%% one of these pairs: all elements before them are equal, so the order of these two is
%% the order of the tuples.</li>
%% </ul>
%% For all other pairs, term_compare() gets the two terms as they were, and not elements
%% of them. The order of types is not the one of their tags, and an integer can be equal
%% to a float, so nothing else is decided here from two different tags.
%%
%% For ==, two immediate terms that are not the same word are never equal.
%%
%% Nothing changes the flags between the instruction that sets them and ret. Only x0 to
%% x6, x16 and x17 change: the homes of VM registers do not.
term_comparison_stub(#state{lr = LR} = State0, Opts) ->
    %% The code relies on these values
    {0, 0} = {?TERM_BOXED_TUPLE, ?TERM_COMPARE_MEMORY_ALLOC_FAIL},
    {1, 2, 4} = {?TERM_EQUALS, ?TERM_LESS_THAN, ?TERM_GREATER_THAN},
    Header = -?TERM_PRIMARY_BOXED,
    State1 = append_code(
        State0,
        stub_assemble(
            lists:flatten([
                jit_aarch64_asm:cmp(r0, r1),
                {branch, eq, return},
                %% Bit 0 is only clear for boxed terms
                jit_aarch64_asm:orr(r2, r0, r1),
                {branch, {tbnz, r2, 0}, not_boxed},
                %% Two tuples of the same arity, that have the same header
                jit_aarch64_asm:ldur(r2, {r0, Header}),
                jit_aarch64_asm:tst(r2, ?TERM_BOXED_TAG_MASK),
                {branch, ne, term_compare},
                jit_aarch64_asm:ldur(r3, {r1, Header}),
                jit_aarch64_asm:cmp(r2, r3),
                {branch, ne, term_compare},
                %% The arity is from bit 6. The condition is still eq for two empty tuples
                jit_aarch64_asm:lsr(r2, r2, 6),
                {branch, {cbz, r2}, return},
                jit_aarch64_asm:add(r3, r0, Header + ?WORD_SIZE),
                jit_aarch64_asm:add(r4, r1, Header + ?WORD_SIZE),
                {label, next_element},
                jit_aarch64_asm:ldr(r5, {r3}, ?WORD_SIZE),
                jit_aarch64_asm:ldr(r6, {r4}, ?WORD_SIZE),
                jit_aarch64_asm:cmp(r5, r6),
                {branch, ne, elements},
                jit_aarch64_asm:subs(r2, r2, 1),
                {branch, ne, next_element},
                {label, return},
                jit_aarch64_asm:ret(),
                {label, elements},
                compare_immediates(Opts),
                {label, term_compare}
            ])
        )
    ),
    %% The registers that the call has to keep are saved by call_primitive/3 as they are in
    %% use, and lr, that has the address to return to, is not the one of the function
    Kept = jit_regs:regs_to_mask([r7, r8, r9, r10, r11, r12, r13, r14, r15], fun reg_bit/1),
    State2 = append_code(State1, jit_aarch64_asm:str(?LR_REG, {sp, -16}, '!')),
    {State3, r0} = call_primitive(
        State2#state{
            lr = dead,
            regs = jit_regs:set_masks(
                State2#state.regs, avail_mask(State2) band (bnot Kept), Kept
            )
        },
        ?PRIM_TERM_COMPARE,
        [ctx, jit_state, r0, r1, Opts]
    ),
    Result = <<
        %% ?TERM_LESS_THAN, ?TERM_EQUALS, ?TERM_GREATER_THAN to 1, 2, 7
        (jit_aarch64_asm:eor(r0, r0, 3))/binary,
        (jit_aarch64_asm:cmp_w(r0, 2))/binary,
        (jit_aarch64_asm:ret())/binary
    >>,
    %% If term_compare() failed, this does not return: the address that ret would go to is
    %% the site of the error, for the first frame of the stack trace. It needs to tell if the
    %% function has no stack frame, see jit_site_t in jit.h: it has none if lr is loaded
    %% again just after the call. The highest bit of ldr is set, and it is clear in both b
    %% and b.cond, that are there otherwise. In both cases what the caller has in lr is
    %% stored, in its frame or in ctx->cp.
    %%
    %% term_compare() only fails if malloc() does, when terms are nested so deep that its
    %% stack has to grow. No Erlang code can be sure to cause this, so no test of the VM
    %% comes here. Unit tests check this code and what is after the calls.
    State4 = append_code(State3, <<
        (jit_aarch64_asm:ldr(?LR_REG, {sp}, 16))/binary,
        (jit_aarch64_asm:cbz_w(r0, 4 + byte_size(Result)))/binary,
        Result/binary,
        (jit_aarch64_asm:ldr_w(r0, {?LR_REG, 0}))/binary,
        (jit_aarch64_asm:lsr(r0, r0, 31))/binary,
        (jit_aarch64_asm:orr(r0, ?LR_REG, r0))/binary
    >>),
    State5 = call_primitive_last(
        free_native_registers(State4, [r7, r8, r9, r10, r11, r12, r13, r14, r15]),
        ?PRIM_HANDLE_ERROR,
        [ctx, jit_state, {free, r0}]
    ),
    State5#state{lr = LR}.

%% @private
%% The part of term_comparison_stub/2 for two terms that are not the same word: elements,
%% in x5 and x6, from the start, and those in x0 and x1 from label not_boxed. It does not
%% go on after its end
compare_immediates(?TERM_COMPARE_EQUAL_ONLY) ->
    [
        jit_aarch64_asm:and_(r2, r5, r6),
        {branch, b, both_tags},
        {label, not_boxed},
        jit_aarch64_asm:and_(r2, r0, r1),
        {label, both_tags},
        %% Both bits are set in the conjunction if both terms are immediate
        jit_aarch64_asm:and_(r2, r2, ?TERM_PRIMARY_MASK),
        jit_aarch64_asm:cmp(r2, ?TERM_PRIMARY_IMMED),
        {branch, ne, term_compare},
        less(),
        jit_aarch64_asm:ret()
    ];
compare_immediates(?TERM_COMPARE_NO_OPTS) ->
    IsNot = fun(Reg, Mask, Tag) ->
        [jit_aarch64_asm:and_(r2, Reg, Mask), jit_aarch64_asm:cmp(r2, Tag)]
    end,
    [
        jit_aarch64_asm:and_(r2, r5, r6),
        IsNot(r2, ?TERM_IMMED_TAG_MASK, ?TERM_INTEGER_TAG),
        {branch, ne, not_integers},
        jit_aarch64_asm:cmp(r5, r6),
        jit_aarch64_asm:ret(),
        {label, not_boxed},
        jit_aarch64_asm:mov(r5, r0),
        jit_aarch64_asm:mov(r6, r1),
        {label, not_integers},
        jit_aarch64_asm:and_(r2, r5, ?TERM_IMMED2_TAG_MASK),
        jit_aarch64_asm:and_(r3, r6, ?TERM_IMMED2_TAG_MASK),
        jit_aarch64_asm:cmp(r2, ?TERM_IMMED2_ATOM),
        jit_aarch64_asm:ccmp(r3, ?TERM_IMMED2_ATOM, 0, eq),
        {branch, ne, not_atoms},
        jit_aarch64_asm:ldr(r2, {?CTX_REG, 0}),
        jit_aarch64_asm:ldr(r2, {r2, ?GLOBAL_ATOM_TABLE}),
        jit_aarch64_asm:ldr(r2, {r2, ?ATOM_TABLE_INDEX_TO_NODE}),
        jit_aarch64_asm:lsr(r5, r5, ?TERM_IMMED2_TAG_SIZE),
        jit_aarch64_asm:lsr(r6, r6, ?TERM_IMMED2_TAG_SIZE),
        jit_aarch64_asm:ldr(r5, {r2, r5, lsl, 3}),
        jit_aarch64_asm:ldr(r6, {r2, r6, lsl, 3}),
        jit_aarch64_asm:ldr(r5, {r5, ?HNODE_SORT_KEY}),
        jit_aarch64_asm:ldr(r6, {r6, ?HNODE_SORT_KEY}),
        jit_aarch64_asm:cmp(r5, r6),
        {branch, eq, term_compare},
        %% These integers are unsigned: compare 0 with 1 if the first one is lower, and
        %% clear all flags, for "greater", if not
        jit_aarch64_asm:ccmp(xzr, 1, 0, cc),
        jit_aarch64_asm:ret(),
        {label, not_atoms},
        IsNot(r5, ?TERM_IMMED_TAG_MASK, ?TERM_INTEGER_TAG),
        {branch, ne, first_not_integer},
        %% A small integer and an immediate term, that is not one too
        IsNot(r6, ?TERM_IMMED_TAG_MASK, ?TERM_INTEGER_TAG),
        {branch, eq, term_compare},
        IsNot(r6, ?TERM_PRIMARY_MASK, ?TERM_PRIMARY_IMMED),
        {branch, ne, term_compare},
        less(),
        jit_aarch64_asm:ret(),
        {label, first_not_integer},
        IsNot(r6, ?TERM_IMMED_TAG_MASK, ?TERM_INTEGER_TAG),
        {branch, ne, term_compare},
        IsNot(r5, ?TERM_PRIMARY_MASK, ?TERM_PRIMARY_IMMED),
        {branch, ne, term_compare},
        %% ctx is neither null nor negative
        jit_aarch64_asm:cmp(?CTX_REG, xzr),
        jit_aarch64_asm:ret()
    ].

%% @private
%% Set the flags of a comparison with a greater term
less() -> jit_aarch64_asm:cmp(xzr, ?CTX_REG).

%% @private
%% Assemble code with local labels, from a list of binaries, {label, Name} and
%% {branch, Branch, Name}, where Branch is b or what rewrite_branch_instruction/2 takes.
stub_assemble(Items) ->
    {_, Labels} = lists:foldl(
        fun
            ({label, Name}, {Offset, Acc}) -> {Offset, Acc#{Name => Offset}};
            ({branch, _, _}, {Offset, Acc}) -> {Offset + 4, Acc};
            (Code, {Offset, Acc}) -> {Offset + byte_size(Code), Acc}
        end,
        {0, #{}},
        Items
    ),
    lists:foldl(
        fun
            ({label, _}, Acc) ->
                Acc;
            ({branch, Branch, Name}, Acc) ->
                Distance = map_get(Name, Labels) - byte_size(Acc),
                <<Acc/binary, (stub_branch(Branch, Distance))/binary>>;
            (Code, Acc) ->
                <<Acc/binary, Code/binary>>
        end,
        <<>>,
        Items
    ).

%% @private
stub_branch(b, Distance) -> jit_aarch64_asm:b(Distance);
stub_branch(Branch, Distance) -> rewrite_branch_instruction(Branch, Distance).

%%-----------------------------------------------------------------------------
%% @doc Reset the tracked register state to fresh (all scratch available, no
%% contents), used at the head of each outlined raise stub: the stub is entered
%% only by its site's branch and does nothing but reload its offset and
%% tail-call, so it may clobber freely -- and a deterministic fresh state makes
%% the offset register identical across stubs, so same-shape stubs dedup.
%% @end
%%-----------------------------------------------------------------------------
-spec reset_regs_fresh(state()) -> state().
reset_regs_fresh(#state{regs = Regs} = State) ->
    State#state{regs = jit_regs:set_masks(jit_regs:invalidate_all(Regs), avail_mask(State), 0)}.

%%-----------------------------------------------------------------------------
%% @doc Emit a return of a value if it's not equal to ctx.
%% This logic is used to break out to the scheduler, typically after signal
%% messages have been processed.
%% @end
%% @param State current backend state
%% @param Reg register to compare to (should be {free, Reg} as it's always freed)
%% @return Updated backend state
%%-----------------------------------------------------------------------------
%% @private
%% Refresh the pinned hp/e registers from the (live) context.
reload_hp_e_code() ->
    <<
        (jit_aarch64_asm:ldr(?HP_REG, ?HEAP_PTR))/binary,
        (jit_aarch64_asm:ldr(?E_REG, ?Y_REGS))/binary
    >>.

%% @private
%% Everything re-read out of ctx after a call: hp/e unless the primitive is
%% pure, plus the homes of the x registers of Loaded.
post_call_reload_code(Reload, Loaded) ->
    HPE =
        case Reload of
            none -> <<>>;
            _ -> reload_hp_e_code()
        end,
    <<HPE/binary, (load_x_homes_code(Loaded))/binary>>.

%% @private
%% Return to the scheduler loop with the Context that Reg has.
return_to_dispatcher_code(Reg) ->
    Move =
        case Reg of
            % Return value is already in r0
            r0 -> <<>>;
            _ -> jit_aarch64_asm:mov(r0, Reg)
        end,
    <<
        Move/binary,
        (jit_aarch64_asm:ldr(?LR_REG, ?JITSTATE_DISPATCHER_RET))/binary,
        (jit_aarch64_asm:ret())/binary
    >>.

-spec return_if_not_equal_to_ctx(state(), {free, aarch64_register()}) -> state().
return_if_not_equal_to_ctx(
    #state{
        stream_module = StreamModule,
        stream = Stream0,
        regs = Regs0,
        lr = LR
    } = State,
    {free, Reg}
) ->
    I1 = jit_aarch64_asm:cmp(Reg, ?CTX_REG),
    %% No reduction-count flush here: PRIM_PROCESS_SIGNAL_MESSAGES (the only
    %% caller) never reads ?REDUCTIONS_REG and may itself have already
    %% written jit_state->remaining_reductions=0 to force a reschedule
    %% (e.g. jit_schedule_wait_cp on a trapped exit signal); flushing our
    %% stale register value here would stomp that write. See
    %% ?REDUCTIONS_REG and call_primitive_last (which flushes BEFORE
    %% calling, not after, for exactly this reason).
    I3 = return_to_dispatcher_code(Reg),
    I2 = jit_aarch64_asm:bcc(eq, 4 + byte_size(I3)),
    %% Falling through means the primitive stayed with this context, so it is
    %% still alive and hp/e can be reloaded from it -- which the call itself
    %% deferred, precisely because the other edge may have freed it. So is lr.
    %% The full post-call reload, deferred by the call itself: the primitive
    %% can have written x registers, all of which were stored before the call.
    RL = post_call_reload_code(here, ?ALL_X_HOMES),
    Stream1 = StreamModule:append(
        Stream0,
        <<I1/binary, I2/binary, I3/binary, RL/binary, (restore_lr_code(LR))/binary>>
    ),
    Bit = reg_bit(Reg),
    State#state{
        stream = Stream1,
        regs = jit_regs:free_reg(Regs0, Bit)
    }.

%%-----------------------------------------------------------------------------
%% @doc Emit a jump to a label. The offset of the relocation is saved and will
%% be updated with `update_branches/2`.
%% @end
%% @param State current backend state
%% @param Label to jump to
%% @return Updated backend state
%%-----------------------------------------------------------------------------
-spec jump_to_label(state(), integer() | reference()) -> state().
jump_to_label(
    #state{} = StateP,
    Label
) ->
    #state{stream_module = StreamModule, stream = Stream0, branches = AccBranches, labels = Labels} =
        State = pending_filter_label(StateP, Label),
    Offset = StreamModule:offset(Stream0),
    case Labels of
        #{Label := LabelOffset} ->
            % Label is already known, emit direct branch without relocation
            Rel = LabelOffset - Offset,
            I1 = jit_aarch64_asm:b(Rel),
            Stream1 = StreamModule:append(Stream0, I1),
            State#state{stream = Stream1, regs = jit_regs:unreachable(State#state.regs)};
        _ ->
            % Label not yet known, emit placeholder and add relocation
            I1 = jit_aarch64_asm:b(0),
            BrEntry = {Offset, b},
            ExistingBrs = maps:get(Label, AccBranches, []),
            Stream1 = StreamModule:append(Stream0, I1),
            State#state{
                stream = Stream1,
                branches = AccBranches#{Label => [BrEntry | ExistingBrs]},
                regs = jit_regs:unreachable(State#state.regs)
            }
    end.

%%-----------------------------------------------------------------------------
%% @doc Emit a single conditional branch to `Label' when `Cond' holds; the happy
%% path falls through. This is the branch-if-true dual of `if_block' (which
%% branches over its body when the condition is false), so a guard's fail-jump
%% costs one taken-only branch instead of a skip + unconditional jump, and the
%% not-taken fall-through is the common, well-predicted path.
%%
%% For a *backward* label the distance is known exactly, so the minimal correct
%% form is emitted directly (a single inverted bcc/cbz/tbz when in reach, else
%% the skip + `b' pair). A *forward* label's distance is unknown at emit time:
%% on a backtrackable (buffered) stream we emit optimistically at a size taken
%% from branch_hints (default 4 = one branch instruction), record it, and let
%% update_branches resolve it at finalize once every label offset is known; a
%% branch that overflows its reservation is reported in overflows so
%% jit:compile re-emits pinned larger (see the backtrack loop). On a
%% non-backtrackable stream we keep the safe two-branch form. `{'and', _}'
%% keeps if_block. Pending x-register stores the label needs are committed
%% first, exactly as `jump_to_label' does, so both edges see a consistent heap.
%% @end
%%-----------------------------------------------------------------------------
-spec jump_to_label_cond(state(), tuple(), integer() | reference()) -> state().
jump_to_label_cond(StateP, {'and', _} = Cond, Label) ->
    %% Compound AND: a single conditional branch cannot express "all hold", so
    %% fall back to the block form (each sub-condition skips past the branch),
    %% which if_block already handles.
    if_block(StateP, Cond, fun(BSt) -> jump_to_label(BSt, Label) end);
jump_to_label_cond(StateP, Cond, Label) ->
    State = pending_filter_label(StateP, Label),
    Offset0 = offset(State),
    {State1, CC, BranchInstrOffset} = if_block_cond(State, resolve_test_operands(Cond)),
    complete_cond_branch(State1, CC, Label, Offset0 + BranchInstrOffset).

%% @private
%% Make the branch that was just emitted at BranchOffset, which is the one that skips a
%% block when the condition is false, jump to Label when it is true.
complete_cond_branch(
    #state{stream_module = SM, labels = Labels} = State1, CC, Label, BranchOffset
) ->
    case Labels of
        #{Label := LabelOffset} ->
            %% Backward label: the exact distance is known, emit the minimal
            %% correct form (a single inverted branch when the distance fits
            %% its reach, else the inverted-skip + `b' pair).
            Code = fused_branch_bytes(CC, LabelOffset - BranchOffset),
            grow_reservation_and_replace(State1, BranchOffset, Code, 4);
        _ ->
            case backtrack_enabled(State1) of
                true ->
                    fuse_cond_branch_forward(State1, CC, Label, BranchOffset);
                false ->
                    %% Non-backtrackable stream: keep the always-fits two-branch
                    %% form (cond skip over an unconditional `b' relocation).
                    #state{stream = Stream1, branches = Branches} = State1,
                    BOffset = SM:offset(Stream1),
                    Stream2 = SM:append(Stream1, jit_aarch64_asm:b(0)),
                    AfterOffset = SM:offset(Stream2),
                    CondSkip = rewrite_branch_instruction(CC, AfterOffset - BranchOffset),
                    Stream3 = SM:replace(Stream2, BranchOffset, CondSkip),
                    Existing = maps:get(Label, Branches, []),
                    State1#state{
                        stream = Stream3,
                        branches = Branches#{Label => [{BOffset, b} | Existing]}
                    }
            end
    end.

%% @private
%% The compile-time backtrack loop can re-emit forward fused branches only on a
%% stream that exposes its commit horizon (see committed_offset/1); otherwise we
%% cannot recover from an under-sized optimistic reservation, so we stay safe.
backtrack_enabled(#state{stream_module = StreamModule}) ->
    erlang:function_exported(StreamModule, committed_offset, 1).

%% @private
%% Emit a forward fused branch optimistically: reserve branch_hints size
%% (default 4, one branch instruction; if_block_cond already appended it) and
%% record the branch for finalize resolution in update_branches.
fuse_cond_branch_forward(State0, CC, Label, BranchOffset) ->
    #state{stream_module = StreamModule, branch_counter = BId, branch_hints = Hints} = State0,
    AssumedSize = maps:get(BId, Hints, 4),
    Stream1 =
        case AssumedSize > 4 of
            true ->
                StreamModule:append(State0#state.stream, binary:copy(<<16#FF>>, AssumedSize - 4));
            false ->
                State0#state.stream
        end,
    Fused = {BId, BranchOffset, Label, CC, AssumedSize},
    State0#state{
        stream = Stream1,
        branch_counter = BId + 1,
        fused_branches = [Fused | State0#state.fused_branches]
    }.

%% @private
%% Set the forward-branch size hints used by the next emission pass (backtrack
%% loop). Also resets the per-pass accumulators so re-emits start clean.
set_branch_hints(#state{} = State, Hints) ->
    State#state{branch_hints = Hints, branch_counter = 0, fused_branches = [], overflows = #{}}.

%% @private
%% Return the forward fused branches that overflowed their reservation in the
%% last pass, as #{branch_id => needed_size}.
take_overflows(#state{overflows = Overflows}) ->
    Overflows.

%% @private
%% Rewind an externally stateful stream (mmap) to the checkpoint offset before
%% a backtrack re-emit. Buffered streams (no reset/2) need nothing: the
%% checkpoint state term is the stream.
rewind_stream(#state{stream_module = StreamModule, stream = Stream} = State, Offset) ->
    case erlang:function_exported(StreamModule, reset, 2) of
        true -> State#state{stream = StreamModule:reset(Stream, Offset)};
        false -> State
    end.

%% @private
%% Resolve the recorded forward fused branches at finalize (all label offsets
%% known). A branch that fits its reservation is written (padded with nops);
%% one that does not is reported in overflows and left as its placeholder.
resolve_fused_branches(_StreamModule, Stream, [], _Labels, Overflows) ->
    {Stream, Overflows};
resolve_fused_branches(
    StreamModule,
    Stream,
    [{BId, BranchOffset, Label, CC, AssumedSize} | Rest],
    Labels,
    Overflows
) ->
    #{Label := LabelOffset} = Labels,
    Code = fused_branch_bytes(CC, LabelOffset - BranchOffset),
    case byte_size(Code) =< AssumedSize of
        true ->
            Padded = pad_reservation(Code, AssumedSize),
            Stream1 = StreamModule:replace(Stream, BranchOffset, Padded),
            resolve_fused_branches(StreamModule, Stream1, Rest, Labels, Overflows);
        false ->
            resolve_fused_branches(
                StreamModule, Stream, Rest, Labels, Overflows#{BId => byte_size(Code)}
            )
    end.

%% @private
%% Pad Code to Size with nops on the fall-through side of the branch.
pad_reservation(Code, Size) when byte_size(Code) =:= Size ->
    Code;
pad_reservation(Code, Size) ->
    Nops = binary:copy(jit_aarch64_asm:nop(), (Size - byte_size(Code)) div 4),
    <<Code/binary, Nops/binary>>.

%% @private
%% Overwrite the reserved placeholder at BranchOffset with Code, growing the
%% reservation (0xFF filler) when Code exceeds Reserved.
grow_reservation_and_replace(
    #state{stream_module = StreamModule, stream = Stream0} = State, BranchOffset, Code, Reserved
) ->
    Stream1 =
        case byte_size(Code) - Reserved of
            Extra when Extra > 0 -> StreamModule:append(Stream0, binary:copy(<<16#FF>>, Extra));
            _ -> Stream0
        end,
    Stream2 = StreamModule:replace(Stream1, BranchOffset, Code),
    State#state{stream = Stream2}.

%% @private
%% Minimal branch-to-label byte sequence for the exact distance Rel: a single
%% inverted branch when Rel fits its reach (bcc/cbz imm19 +/-1MB, tbz imm14
%% +/-32KB), else the original (branch-if-false) instruction skipping over an
%% unconditional `b' (+/-128MB, always fits). Sizes: 4 or 8.
fused_branch_bytes(CC, Rel) when
    is_atom(CC) andalso Rel >= -16#100000 andalso Rel =< 16#FFFFC
->
    jit_aarch64_asm:bcc(invert_cc(CC), Rel);
fused_branch_bytes({CbOp, Reg}, Rel) when Rel >= -16#100000 andalso Rel =< 16#FFFFC ->
    rewrite_branch_instruction({invert_cb(CbOp), Reg}, Rel);
fused_branch_bytes({TbOp, Reg, Bit}, Rel) when Rel >= -16#8000 andalso Rel =< 16#7FFC ->
    rewrite_branch_instruction({invert_tb(TbOp), Reg, Bit}, Rel);
fused_branch_bytes(CC, Rel) ->
    %% The `b' sits 4 bytes after the skip branch.
    <<(rewrite_branch_instruction(CC, 8))/binary, (jit_aarch64_asm:b(Rel - 4))/binary>>.

%% @private
%% Invert the register-test branch ops (branch-if-false -> branch-if-true).
invert_cb(cbz) -> cbnz;
invert_cb(cbnz) -> cbz;
invert_cb(cbz_w) -> cbnz_w;
invert_cb(cbnz_w) -> cbz_w.

invert_tb(tbz) -> tbnz;
invert_tb(tbnz) -> tbz.

%%-----------------------------------------------------------------------------
%% @doc Whether a condition can name this value directly, with nothing emitted.
%%
%% True for x0-x3, whose value always sits in a home register: a test can read
%% it there instead of the caller copying it into a scratch first. Everything
%% else has to be materialized, which is what the frontend does when this says
%% no.
%% @end
%%-----------------------------------------------------------------------------
-spec can_test_in_place(value()) -> boolean().
can_test_in_place({x_reg, X}) when is_integer(X), X < ?X_HOME_COUNT -> true;
can_test_in_place(_Value) -> false.

%% @private
%% Resolve the VM registers a condition may name (see can_test_in_place/1) to
%% the register the value already lives in, before the if_block_cond/2 clauses
%% match. Only operand positions can hold an {x_reg, _}: everything else a
%% condition carries is an integer or an atom.
resolve_test_operands({'and', Conds}) ->
    {'and', [resolve_test_operands(C) || C <- Conds]};
resolve_test_operands(Cond) when is_tuple(Cond) ->
    list_to_tuple([resolve_test_operand(E) || E <- tuple_to_list(Cond)]);
resolve_test_operands(Cond) ->
    Cond.

resolve_test_operand({x_reg, X}) when is_integer(X), X < ?X_HOME_COUNT -> x_home(X);
resolve_test_operand(E) -> E.

%% @private
%% The single bit that separates a primary tag from the other two a term can
%% carry (see the tag-test clauses of if_block_cond/2).
primary_tag_bit(?TERM_PRIMARY_BOXED) -> 0;
primary_tag_bit(?TERM_PRIMARY_LIST) -> 1.

%% @private
%% if_block_cond returns the branch that SKIPS the block, i.e. the one taken
%% when the condition is false. For `!= Tag' the block runs when the tag
%% differs, so the skip is taken when it matches -- when the bit is clear.
emit_primary_tag_test(
    #state{stream_module = StreamModule, stream = Stream0} = State0, RegOrTuple, Reg, Cmp, Tag
) ->
    Bit = primary_tag_bit(Tag),
    {Instr, Branch} =
        case Cmp of
            '!=' -> {jit_aarch64_asm:tbz(Reg, Bit, 0), {tbz, Reg, Bit}};
            '==' -> {jit_aarch64_asm:tbnz(Reg, Bit, 0), {tbnz, Reg, Bit}}
        end,
    Stream1 = StreamModule:append(Stream0, Instr),
    State1 = if_block_free_reg(RegOrTuple, State0),
    {State1#state{stream = Stream1}, Branch, 0}.

%% Invert an aarch64 condition code (if_block_cond returns the branch-if-false
%% code; jump_to_label_cond needs branch-if-true).
invert_cc(eq) -> ne;
invert_cc(ne) -> eq;
invert_cc(ge) -> lt;
invert_cc(lt) -> ge;
invert_cc(le) -> gt;
invert_cc(gt) -> le;
invert_cc(ls) -> hi;
invert_cc(hi) -> ls;
invert_cc(lo) -> hs;
invert_cc(hs) -> lo;
invert_cc(cc) -> cs;
invert_cc(cs) -> cc;
invert_cc(mi) -> pl;
invert_cc(pl) -> mi;
invert_cc(vs) -> vc;
invert_cc(vc) -> vs.

jump_to_offset(#state{cold_call_blocks = CB, loop_entries = LE} = StateP, TargetOffset) when
    is_map_key(TargetOffset, CB) andalso is_map_key(element(1, map_get(TargetOffset, CB)), LE)
->
    %% The shared block branches to the target label's cold entry, but the
    %% label has a hot entry now: emit a fresh call_only block (site
    %% reconciliation + reduction + hot branch) instead of reusing it.
    #{TargetOffset := {Label, Live}} = CB,
    call_only_or_schedule_next(StateP, Label, Live);
jump_to_offset(#state{recon_blocks = RB} = StateP, TargetOffset) when
    is_map_key(TargetOffset, RB)
->
    %% Entering a shared hot-capable call_only block: its register-state-
    %% independent part starts at SharedOffset; emit this site's own
    %% reconciliation of the loop-entry bindings first.
    #{TargetOffset := {Label, SharedOffset}} = RB,
    State0 = pending_filter_label(StateP, Label),
    #state{loop_entries = #{Label := {_HotOffset, Bindings}}} = State0,
    State1 = emit_backedge_recon(State0, Bindings),
    #state{stream_module = StreamModule, stream = Stream1} = State1,
    Rel = SharedOffset - StreamModule:offset(Stream1),
    Stream2 = StreamModule:append(Stream1, jit_aarch64_asm:b(Rel)),
    State1#state{stream = Stream2, regs = jit_regs:unreachable(State1#state.regs)};
jump_to_offset(#state{} = StateP, TargetOffset) ->
    #state{stream_module = StreamModule, stream = Stream0} = State = pending_clear_all(StateP),
    Offset = StreamModule:offset(Stream0),
    Rel = TargetOffset - Offset,
    I1 = jit_aarch64_asm:b(Rel),
    Stream1 = StreamModule:append(Stream0, I1),
    State#state{stream = Stream1, regs = jit_regs:unreachable(State#state.regs)}.

%% Emit loads/moves so each loop-entry binding register holds its x value,
%% using the current contents cache to elide loads that are already in
%% place. Bindings are materialized in order; a register already consumed
%% as a reconciliation target is not trusted as a move source.
emit_backedge_recon(#state{stream_module = StreamModule, regs = Regs} = State, Bindings) ->
    {Stream1, _Done} = lists:foldl(
        fun({X, Reg}, {StAcc, Done}) ->
            I =
                case jit_regs:find_reg_with_contents(Regs, {x_reg, X}) of
                    {ok, Reg} ->
                        <<>>;
                    {ok, Other} ->
                        case lists:member(Other, Done) of
                            false -> jit_aarch64_asm:mov(Reg, Other);
                            true -> x_read(Reg, X)
                        end;
                    _ ->
                        x_read(Reg, X)
                end,
            {StreamModule:append(StAcc, I), [Reg | Done]}
        end,
        {State#state.stream, []},
        Bindings
    ),
    State#state{stream = Stream1}.

%%-----------------------------------------------------------------------------
%% @doc Return from the function. In general lr has the address of an instruction,
%% because the function was called by a call instruction, from this module or not.
%% Otherwise it has a module and an offset, with bit 63 set: see CP_ENCODED in
%% module.h.
%%
%% The code for this other case is shared by all functions, at the end of the
%% module, which can be out of the range of tbnz (32 KiB). A tbnz to a branch to
%% it, after a return that comes before, is as small as can be.
%% @end
%% @param State current backend state
%% @return Updated backend state
%%-----------------------------------------------------------------------------
-spec return_to_caller(state()) -> state().
return_to_caller(#state{} = StateP) ->
    #state{stream_module = StreamModule, stream = Stream0, return_branch = ReturnBranch} =
        State0 = pending_clear_all(StateP),
    Offset = StreamModule:offset(Stream0),
    Ret = jit_aarch64_asm:ret(),
    case ReturnBranch of
        _ when is_integer(ReturnBranch) andalso ReturnBranch - Offset >= -32768 ->
            Test = jit_aarch64_asm:tbnz(?LR_REG, 63, ReturnBranch - Offset),
            Stream1 = StreamModule:append(Stream0, <<Test/binary, Ret/binary>>),
            State0#state{stream = Stream1, regs = jit_regs:unreachable(State0#state.regs)};
        _ ->
            Test = jit_aarch64_asm:tbnz(?LR_REG, 63, 8),
            Stream1 = StreamModule:append(Stream0, <<Test/binary, Ret/binary>>),
            {State1, StubRef} = stub_ref(
                State0#state{stream = Stream1, return_branch = Offset + 8},
                return_to_encoded,
                fun emit_return_to_encoded_stub/1
            ),
            jump_to_label(State1, StubRef)
    end.

%% @private
%% Return to the module and offset that lr has: find the module
%% (ctx->global->modules_by_index[index], offsets pinned by _Static_asserts in
%% jit.c), and when it has native code, branch to it. That is what the primitive
%% does, which is left with the modules that are emulated.
emit_return_to_encoded_stub(State) ->
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} =
        State0 = set_frame_state(State, frameless),
    [Reg, ModReg, TargetReg | _] = mask_to_list(jit_regs:available_regs(Regs0)),
    Switch = <<
        (jit_aarch64_asm:ubfx(Reg, ?LR_REG, 2, 22))/binary,
        (jit_aarch64_asm:add(TargetReg, TargetReg, Reg))/binary,
        (jit_aarch64_asm:br(TargetReg))/binary
    >>,
    Code = <<
        % the module index is between the offset and bit 63
        (jit_aarch64_asm:ubfx(Reg, ?LR_REG, 24, 39))/binary,
        (jit_aarch64_asm:ldr(ModReg, {?CTX_REG, 0}))/binary,
        (jit_aarch64_asm:ldr(ModReg, {ModReg, 0}))/binary,
        (jit_aarch64_asm:ldr(ModReg, {ModReg, Reg, lsl, 3}))/binary,
        (jit_aarch64_asm:ldr(TargetReg, {ModReg, ?MODULE_NATIVE_CODE}))/binary,
        (jit_aarch64_asm:cbz(TargetReg, 4 + byte_size(Switch)))/binary,
        Switch/binary
    >>,
    State1 = State0#state{stream = StreamModule:append(Stream0, Code)},
    call_primitive_direct(State1, ?PRIM_RETURN_DIRECT, [ctx, jit_state]).

%% @private
-spec rewrite_branch_instruction(
    jit_aarch64_asm:cc() | {tbz | tbnz, atom(), 0..63} | {cbz, atom()}, integer()
) -> binary().
rewrite_branch_instruction({cbnz, Reg}, Offset) ->
    jit_aarch64_asm:cbnz(Reg, Offset);
rewrite_branch_instruction({cbnz_w, Reg}, Offset) ->
    jit_aarch64_asm:cbnz_w(Reg, Offset);
rewrite_branch_instruction({cbz, Reg}, Offset) ->
    jit_aarch64_asm:cbz(Reg, Offset);
rewrite_branch_instruction({cbz_w, Reg}, Offset) ->
    jit_aarch64_asm:cbz_w(Reg, Offset);
rewrite_branch_instruction({tbz, Reg, Bit}, Offset) ->
    jit_aarch64_asm:tbz(Reg, Bit, Offset);
rewrite_branch_instruction({tbnz, Reg, Bit}, Offset) ->
    jit_aarch64_asm:tbnz(Reg, Bit, Offset);
rewrite_branch_instruction(CC, Offset) when is_atom(CC) ->
    jit_aarch64_asm:bcc(CC, Offset).

%%-----------------------------------------------------------------------------
%% @doc Emit an if block, i.e. emit a test of a condition and conditionnally
%% execute a block.
%% @end
%% @param State current backend state
%% @param Cond condition to test
%% @param BlockFn function to emit the block that may be executed
%% @return Updated backend state
%%-----------------------------------------------------------------------------
-spec if_block(state(), condition() | {'and', [condition()]}, fun((state()) -> state())) -> state().
if_block(
    #state{stream_module = StreamModule} = State0,
    {'and', CondList},
    BlockFn
) ->
    {Replacements, State1} = lists:foldl(
        fun(Cond, {AccReplacements, AccState}) ->
            Offset = StreamModule:offset(AccState#state.stream),
            {NewAccState, CC, ReplaceDelta} = if_block_cond(AccState, resolve_test_operands(Cond)),
            {[{Offset + ReplaceDelta, CC} | AccReplacements], NewAccState}
        end,
        {[], State0},
        CondList
    ),
    State2 = pending_exit_cond(BlockFn(pending_enter_cond(State1))),
    Stream2 = State2#state.stream,
    OffsetAfter = StreamModule:offset(Stream2),
    Stream3 = lists:foldl(
        fun({ReplacementOffset, CC}, AccStream) ->
            BranchOffset = OffsetAfter - ReplacementOffset,
            %% rewrite_branch_instruction, not bcc: a sub-condition can be a
            %% register or bit test (cbz/tbz), not only a condition code.
            NewBranchInstr = rewrite_branch_instruction(CC, BranchOffset),
            StreamModule:replace(AccStream, ReplacementOffset, NewBranchInstr)
        end,
        Stream2,
        Replacements
    ),
    MergedRegs = jit_regs:merge(
        State1#state.regs, State2#state.regs, avail_mask(State2)
    ),
    State2#state{
        stream = Stream3, regs = MergedRegs, lr = merge_lr(State1#state.lr, State2#state.lr)
    };
if_block(
    #state{stream_module = StreamModule, stream = Stream0} = State0,
    Cond,
    BlockFn
) ->
    Offset = StreamModule:offset(Stream0),
    {State1, CC, BranchInstrOffset} = if_block_cond(State0, resolve_test_operands(Cond)),
    State2 = pending_exit_cond(BlockFn(pending_enter_cond(State1))),
    Stream2 = State2#state.stream,
    OffsetAfter = StreamModule:offset(Stream2),
    %% Patch the conditional branch instruction to jump to the end of the block
    BranchOffset = OffsetAfter - (Offset + BranchInstrOffset),
    NewBranchInstr = rewrite_branch_instruction(CC, BranchOffset),
    Stream3 = StreamModule:replace(Stream2, Offset + BranchInstrOffset, NewBranchInstr),
    MergedRegs = jit_regs:merge(
        State1#state.regs, State2#state.regs, avail_mask(State2)
    ),
    State2#state{
        stream = Stream3, regs = MergedRegs, lr = merge_lr(State1#state.lr, State2#state.lr)
    }.

%%-----------------------------------------------------------------------------
%% @doc Emit an if else block, i.e. emit a test of a condition and
%% conditionnally execute a block or another block.
%% @end
%% @param State current backend state
%% @param Cond condition to test
%% @param BlockTrueFn function to emit the block that is executed if condition is true
%% @param BlockFalseFn function to emit the block that is executed if condition is false
%% @return Updated backend state
%%-----------------------------------------------------------------------------
-spec if_else_block(state(), condition(), fun((state()) -> state()), fun((state()) -> state())) ->
    state().
if_else_block(
    #state{stream_module = StreamModule, stream = Stream0} = State0,
    Cond,
    BlockTrueFn,
    BlockFalseFn
) ->
    Offset = StreamModule:offset(Stream0),
    {State1, CC, BranchInstrOffset} = if_block_cond(State0, resolve_test_operands(Cond)),
    State2 = pending_exit_cond(BlockTrueFn(pending_enter_cond(State1))),
    Stream2 = State2#state.stream,
    BranchAt = Offset + BranchInstrOffset,
    case StreamModule:offset(Stream2) =:= BranchAt + 4 of
        true ->
            %% The true arm emitted nothing, so the whole construct is
            %% `if not Cond -> ElseArm end' and the unconditional branch that
            %% would jump over the else arm is the true arm's only content.
            %% One inverted conditional branch over the else arm says the same
            %% thing in one instruction instead of two.
            if_else_block_empty_true(State2, State1, CC, BranchAt, BlockFalseFn);
        false ->
            if_else_block_general(
                State2, State1, CC, Offset, BranchInstrOffset, BlockFalseFn
            )
    end.

%% @private
%% The true arm emitted nothing. Whether one branch can reach past the else arm
%% is not known until the else arm has been emitted, and by then it is too late
%% to insert the pair -- so this takes a reservation from branch_hints exactly
%% like a forward fused branch: try one instruction, and on overflow record the
%% branch id so the next pass reserves two and takes the general path.
%% emit_finalize_loop already re-emits while overflows is non-empty.
%%
%% fused_branch_bytes/2 does the rest: it inverts the condition (CC is the
%% jump-to-else test, and we want to jump past the else arm instead) and
%% returns four bytes when the displacement fits the branch form, eight when it
%% does not.
if_else_block_empty_true(
    #state{stream_module = StreamModule, branch_counter = BId, branch_hints = Hints} = State2,
    State1,
    CC,
    BranchAt,
    BlockFalseFn
) ->
    State2a = State2#state{branch_counter = BId + 1},
    case maps:get(BId, Hints, 4) of
        4 ->
            StateElse = State2a#state{regs = State1#state.regs, lr = State1#state.lr},
            State3 = pending_exit_cond(BlockFalseFn(pending_enter_cond(StateElse))),
            #state{stream = Stream5} = State3,
            Code = fused_branch_bytes(CC, StreamModule:offset(Stream5) - BranchAt),
            MergedRegs = jit_regs:merge(
                State2#state.regs, State3#state.regs, avail_mask(State3)
            ),
            MergedLR = merge_lr(State2#state.lr, State3#state.lr),
            case byte_size(Code) of
                4 ->
                    State3#state{
                        stream = StreamModule:replace(Stream5, BranchAt, Code),
                        regs = MergedRegs,
                        lr = MergedLR
                    };
                _ ->
                    %% Too far for one branch. This pass is discarded and
                    %% re-emitted with a two-instruction reservation; leave an
                    %% in-range placeholder so nothing raises meanwhile.
                    Safe = rewrite_branch_instruction(CC, 4),
                    State3#state{
                        stream = StreamModule:replace(Stream5, BranchAt, Safe),
                        regs = MergedRegs,
                        lr = MergedLR,
                        overflows = (State3#state.overflows)#{BId => 8}
                    }
            end;
        _ ->
            %% Reserved two instructions on a previous pass: take the general
            %% path, which emits exactly that.
            if_else_block_general(State2a, State1, CC, BranchAt, 0, BlockFalseFn)
    end.

%% @private
if_else_block_general(
    #state{stream_module = StreamModule, stream = Stream2} = State2,
    State1,
    CC,
    Offset,
    BranchInstrOffset,
    BlockFalseFn
) ->
    %% Emit unconditional branch to skip the else block (will be replaced)
    ElseJumpOffset = StreamModule:offset(Stream2),
    ElseJumpInstr = jit_aarch64_asm:b(0),
    Stream3 = StreamModule:append(Stream2, ElseJumpInstr),
    %% Else block starts here.
    OffsetAfter = StreamModule:offset(Stream3),
    %% Patch the conditional branch to jump to the else block
    ElseBranchOffset = OffsetAfter - (Offset + BranchInstrOffset),
    NewBranchInstr = rewrite_branch_instruction(CC, ElseBranchOffset),
    Stream4 = StreamModule:replace(Stream3, Offset + BranchInstrOffset, NewBranchInstr),
    %% Build the else block
    StateElse = State2#state{
        stream = Stream4,
        regs = State1#state.regs,
        lr = State1#state.lr
    },
    State3 = pending_exit_cond(BlockFalseFn(pending_enter_cond(StateElse))),
    Stream5 = State3#state.stream,
    OffsetFinal = StreamModule:offset(Stream5),
    %% Patch the unconditional branch to jump to the end
    FinalJumpOffset = OffsetFinal - ElseJumpOffset,
    NewElseJumpInstr = jit_aarch64_asm:b(FinalJumpOffset),
    Stream6 = StreamModule:replace(Stream5, ElseJumpOffset, NewElseJumpInstr),
    MergedRegs = jit_regs:merge(
        State2#state.regs, State3#state.regs, avail_mask(State3)
    ),
    State3#state{
        stream = Stream6, regs = MergedRegs, lr = merge_lr(State2#state.lr, State3#state.lr)
    }.

%% @private
-spec if_block_cond(state(), condition()) ->
    {
        state(),
        jit_aarch64_asm:cc() | {tbz | tbnz, atom(), 0..63} | {cbz, atom()},
        non_neg_integer()
    }.
if_block_cond(
    #state{stream_module = StreamModule, stream = Stream0} = State0, frame_overlaps_heap
) ->
    %% See try_push_frame/3. Both registers are pinned: there is none to free.
    I1 = jit_aarch64_asm:cmp(?E_REG, ?HP_REG),
    % cs (aka hs) = carry set = greater than or equal, unsigned
    I2 = jit_aarch64_asm:bcc(cs, 0),
    Stream1 = StreamModule:append(Stream0, <<I1/binary, I2/binary>>),
    {State0#state{stream = Stream1}, cs, byte_size(I1)};
if_block_cond(
    #state{stream_module = StreamModule, stream = Stream0} = State0, {RegOrTuple, '<', 0}
) ->
    Reg =
        case RegOrTuple of
            {free, Reg0} -> Reg0;
            RegOrTuple -> RegOrTuple
        end,
    I = jit_aarch64_asm:tbz(Reg, 63, 0),
    Stream1 = StreamModule:append(Stream0, I),
    State1 = if_block_free_reg(RegOrTuple, State0),
    State2 = State1#state{stream = Stream1},
    {State2, {tbz, Reg, 63}, 0};
% Handle {Val, '<', Reg} - means Val < Reg, jump if false (i.e., if Val >= Reg or Reg <= Val)
if_block_cond(
    #state{stream_module = StreamModule, stream = Stream0} = State0,
    {Val, '<', RegOrTuple}
) when is_integer(Val) ->
    Reg =
        case RegOrTuple of
            {free, Reg0} -> Reg0;
            RegOrTuple -> RegOrTuple
        end,
    I1 = jit_aarch64_asm:cmp(Reg, Val),
    % le = less than or equal
    I2 = jit_aarch64_asm:bcc(le, 0),
    Code = <<
        I1/binary,
        I2/binary
    >>,
    Stream1 = StreamModule:append(Stream0, Code),
    State1 = if_block_free_reg(RegOrTuple, State0),
    State2 = State1#state{stream = Stream1},
    {State2, le, byte_size(I1)};
%% Unsigned above zero is just "not zero", and the skip is "is zero": `cbz'
%% says that in one instruction where the general clause below needs a `cmp'
%% and a `b.ls'.
if_block_cond(
    #state{stream_module = StreamModule, stream = Stream0} = State0,
    {RegOrTuple, '(uint)>', 0}
) ->
    Reg =
        case RegOrTuple of
            {free, Reg0} -> Reg0;
            RegOrTuple -> RegOrTuple
        end,
    I = jit_aarch64_asm:cbz(Reg, 0),
    Stream1 = StreamModule:append(Stream0, I),
    State1 = if_block_free_reg(RegOrTuple, State0),
    {State1#state{stream = Stream1}, {cbz, Reg}, 0};
%% Unsigned above: jump over the block when Reg <= Val (unsigned). Used for
%% two-sided corridor checks folded into one compare via unsigned wrap.
if_block_cond(
    #state{stream_module = StreamModule, stream = Stream0} = State0,
    {RegOrTuple, '(uint)>', Val}
) when is_integer(Val) ->
    Reg =
        case RegOrTuple of
            {free, Reg0} -> Reg0;
            RegOrTuple -> RegOrTuple
        end,
    I1 = jit_aarch64_asm:cmp(Reg, Val),
    I2 = jit_aarch64_asm:bcc(ls, 0),
    Code = <<
        I1/binary,
        I2/binary
    >>,
    Stream1 = StreamModule:append(Stream0, Code),
    State1 = if_block_free_reg(RegOrTuple, State0),
    State2 = State1#state{stream = Stream1},
    {State2, ls, byte_size(I1)};
if_block_cond(
    #state{stream_module = StreamModule, stream = Stream0} = State0,
    {RegOrTuple, '<', Val}
) when is_integer(Val), Val =/= 0 ->
    Reg =
        case RegOrTuple of
            {free, Reg0} -> Reg0;
            RegOrTuple -> RegOrTuple
        end,
    I1 = jit_aarch64_asm:cmp(Reg, Val),
    % ge = greater than or equal
    I2 = jit_aarch64_asm:bcc(ge, 0),
    Code = <<
        I1/binary,
        I2/binary
    >>,
    Stream1 = StreamModule:append(Stream0, Code),
    State1 = if_block_free_reg(RegOrTuple, State0),
    State2 = State1#state{stream = Stream1},
    {State2, ge, byte_size(I1)};
% See jit:op_test_heap/4
if_block_cond(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State0,
    {{free, Reg} = RegTuple, '(uint)>=', heap_slack_limit}
) ->
    Temp = first_avail(jit_regs:available_regs(Regs0)),
    I1 = jit_aarch64_asm:ldr(Temp, ?HEAP_SLACK_LIMIT),
    I2 = jit_aarch64_asm:cmp(Reg, Temp),
    I3 = jit_aarch64_asm:bcc(cc, 0),
    Stream1 = StreamModule:append(Stream0, <<I1/binary, I2/binary, I3/binary>>),
    State1 = State0#state{stream = Stream1, regs = jit_regs:invalidate_reg(Regs0, Temp)},
    {if_block_free_reg(RegTuple, State1), cc, byte_size(I1) + byte_size(I2)};
if_block_cond(
    #state{stream_module = StreamModule, stream = Stream0} = State0,
    {'(unsigned)', RegOrTuple, '<', RegB}
) when is_atom(RegB) ->
    Reg =
        case RegOrTuple of
            {free, Reg0} -> Reg0;
            RegOrTuple -> RegOrTuple
        end,
    I1 = jit_aarch64_asm:cmp(Reg, RegB),
    % cs (aka hs) = carry set = greater than or equal, unsigned
    I2 = jit_aarch64_asm:bcc(cs, 0),
    Code = <<
        I1/binary,
        I2/binary
    >>,
    Stream1 = StreamModule:append(Stream0, Code),
    State1 = if_block_free_reg(RegOrTuple, State0),
    State2 = State1#state{stream = Stream1},
    {State2, cs, byte_size(I1)};
if_block_cond(
    #state{stream_module = StreamModule, stream = Stream0} = State0,
    {RegOrTuple, '<', RegB}
) when is_atom(RegB) ->
    Reg =
        case RegOrTuple of
            {free, Reg0} -> Reg0;
            RegOrTuple -> RegOrTuple
        end,
    I1 = jit_aarch64_asm:cmp(Reg, RegB),
    % ge = greater than or equal
    I2 = jit_aarch64_asm:bcc(ge, 0),
    Code = <<
        I1/binary,
        I2/binary
    >>,
    Stream1 = StreamModule:append(Stream0, Code),
    State1 = if_block_free_reg(RegOrTuple, State0),
    State2 = State1#state{stream = Stream1},
    {State2, ge, byte_size(I1)};
if_block_cond(
    #state{stream_module = StreamModule, stream = Stream0} = State0, {RegOrTuple, '==', 0}
) ->
    Reg =
        case RegOrTuple of
            {free, Reg0} -> Reg0;
            RegOrTuple -> RegOrTuple
        end,
    I = jit_aarch64_asm:cbnz(Reg, 0),
    Stream1 = StreamModule:append(Stream0, I),
    State1 = if_block_free_reg(RegOrTuple, State0),
    State2 = State1#state{stream = Stream1},
    {State2, {cbnz, Reg}, 0};
if_block_cond(
    #state{stream_module = StreamModule, stream = Stream0} = State0, {'(int)', RegOrTuple, '==', 0}
) ->
    Reg =
        case RegOrTuple of
            {free, Reg0} -> Reg0;
            RegOrTuple -> RegOrTuple
        end,
    I = jit_aarch64_asm:cbnz_w(Reg, 0),
    Stream1 = StreamModule:append(Stream0, I),
    State1 = if_block_free_reg(RegOrTuple, State0),
    State2 = State1#state{stream = Stream1},
    {State2, {cbnz_w, Reg}, 0};
if_block_cond(
    #state{stream_module = StreamModule, stream = Stream0} = State0,
    {'(int)', RegOrTuple, '==', Val}
) when is_integer(Val) ->
    Reg =
        case RegOrTuple of
            {free, Reg0} -> Reg0;
            RegOrTuple -> RegOrTuple
        end,
    I1 = jit_aarch64_asm:cmp_w(Reg, Val),
    I2 = jit_aarch64_asm:bcc(ne, 0),
    Code = <<
        I1/binary,
        I2/binary
    >>,
    Stream1 = StreamModule:append(Stream0, Code),
    State1 = if_block_free_reg(RegOrTuple, State0),
    State2 = State1#state{stream = Stream1},
    {State2, ne, byte_size(I1)};
if_block_cond(
    #state{stream_module = StreamModule, stream = Stream0} = State0,
    {RegOrTuple, '!=', 0}
) ->
    Reg =
        case RegOrTuple of
            {free, Reg0} -> Reg0;
            RegOrTuple -> RegOrTuple
        end,
    I = jit_aarch64_asm:cbz(Reg, 0),
    Stream1 = StreamModule:append(Stream0, I),
    State1 = if_block_free_reg(RegOrTuple, State0),
    State2 = State1#state{stream = Stream1},
    {State2, {cbz, Reg}, 0};
if_block_cond(
    #state{stream_module = StreamModule, stream = Stream0} = State0,
    {RegOrTuple, '!=', Val}
) when is_integer(Val) orelse ?IS_GPR(Val) ->
    Reg =
        case RegOrTuple of
            {free, Reg0} -> Reg0;
            RegOrTuple -> RegOrTuple
        end,
    I1 = jit_aarch64_asm:cmp(Reg, Val),
    I2 = jit_aarch64_asm:bcc(eq, 0),
    Code = <<
        I1/binary,
        I2/binary
    >>,
    Stream1 = StreamModule:append(Stream0, Code),
    State1 = if_block_free_reg(RegOrTuple, State0),
    State2 = State1#state{stream = Stream1},
    {State2, eq, byte_size(I1)};
if_block_cond(
    #state{stream_module = StreamModule, stream = Stream0} = State0,
    {'(int)', RegOrTuple, '!=', 0}
) ->
    Reg =
        case RegOrTuple of
            {free, Reg0} -> Reg0;
            RegOrTuple -> RegOrTuple
        end,
    I = jit_aarch64_asm:cbz_w(Reg, 0),
    Stream1 = StreamModule:append(Stream0, I),
    State1 = if_block_free_reg(RegOrTuple, State0),
    State2 = State1#state{stream = Stream1},
    {State2, {cbz_w, Reg}, 0};
if_block_cond(
    #state{stream_module = StreamModule, stream = Stream0} = State0,
    {'(int)', RegOrTuple, '!=', Val}
) when is_integer(Val) orelse ?IS_GPR(Val) ->
    Reg =
        case RegOrTuple of
            {free, Reg0} -> Reg0;
            RegOrTuple -> RegOrTuple
        end,
    I1 = jit_aarch64_asm:cmp_w(Reg, Val),
    I2 = jit_aarch64_asm:bcc(eq, 0),
    Code = <<
        I1/binary,
        I2/binary
    >>,
    Stream1 = StreamModule:append(Stream0, Code),
    State1 = if_block_free_reg(RegOrTuple, State0),
    State2 = State1#state{stream = Stream1},
    {State2, eq, byte_size(I1)};
if_block_cond(
    #state{stream_module = StreamModule, stream = Stream0} = State0,
    {RegOrTuple, '==', Val}
) when is_integer(Val) orelse ?IS_GPR(Val) ->
    Reg =
        case RegOrTuple of
            {free, Reg0} -> Reg0;
            RegOrTuple -> RegOrTuple
        end,
    I1 = jit_aarch64_asm:cmp(Reg, Val),
    I2 = jit_aarch64_asm:bcc(ne, 0),
    Code = <<
        I1/binary,
        I2/binary
    >>,
    Stream1 = StreamModule:append(Stream0, Code),
    State1 = if_block_free_reg(RegOrTuple, State0),
    State2 = State1#state{stream = Stream1},
    {State2, ne, byte_size(I1)};
if_block_cond(
    #state{stream_module = StreamModule, stream = Stream0} = State0,
    {{free, Reg1}, '==', {free, Reg2}}
) ->
    % Compare two free registers
    I1 = jit_aarch64_asm:cmp(Reg1, Reg2),
    I2 = jit_aarch64_asm:bcc(ne, 0),
    Code = <<I1/binary, I2/binary>>,
    Stream1 = StreamModule:append(Stream0, Code),
    % Free both registers
    State1 = if_block_free_reg({free, Reg1}, State0),
    State2 = if_block_free_reg({free, Reg2}, State1),
    State3 = State2#state{stream = Stream1},
    {State3, ne, byte_size(I1)};
if_block_cond(
    #state{stream_module = StreamModule, stream = Stream0} = State0,
    {'(bool)', RegOrTuple, '==', false}
) ->
    Reg =
        case RegOrTuple of
            {free, Reg0} -> Reg0;
            RegOrTuple -> RegOrTuple
        end,
    % Test lowest bit
    I = jit_aarch64_asm:tbnz(Reg, 0, 0),
    Stream1 = StreamModule:append(Stream0, I),
    State1 = if_block_free_reg(RegOrTuple, State0),
    State2 = State1#state{stream = Stream1},
    {State2, {tbnz, Reg, 0}, 0};
if_block_cond(
    #state{stream_module = StreamModule, stream = Stream0} = State0,
    {'(bool)', RegOrTuple, '!=', false}
) ->
    Reg =
        case RegOrTuple of
            {free, Reg0} -> Reg0;
            RegOrTuple -> RegOrTuple
        end,
    % Test lowest bit
    I = jit_aarch64_asm:tbz(Reg, 0, 0),
    Stream1 = StreamModule:append(Stream0, I),
    State1 = if_block_free_reg(RegOrTuple, State0),
    State2 = State1#state{stream = Stream1},
    {State2, {tbz, Reg, 0}, 0};
if_block_cond(
    #state{stream_module = StreamModule, stream = Stream0} = State0,
    smallint_fused_fail
) ->
    %% Flags set by a preceding addsub_smallint_fused: Z is set iff both
    %% operands were small integers and the result is in range. Execute the
    %% block (the cold arm) when they were not; branch over it (skip) when the
    %% fast path holds.
    I = jit_aarch64_asm:bcc(eq, 0),
    Stream1 = StreamModule:append(Stream0, I),
    {State0#state{stream = Stream1}, eq, 0};
if_block_cond(
    #state{stream_module = StreamModule, stream = Stream0} = State0,
    overflow_set
) ->
    %% Flags set by a preceding adds/subs. Execute the block when V (signed
    %% overflow) is set; branch over it (skip) when overflow is clear.
    I = jit_aarch64_asm:bcc(vc, 0),
    Stream1 = StreamModule:append(Stream0, I),
    {State0#state{stream = Stream1}, vc, 0};
if_block_cond(
    #state{stream_module = StreamModule, stream = Stream0} = State0,
    mul_overflow_set
) ->
    %% Flags set by a preceding mul_overflow (cmp hi, sign): Z=1 iff the product
    %% fits in a small integer. Execute the block (bignum fallback) when it does
    %% NOT fit; branch over it (skip, eq) when it fits.
    I = jit_aarch64_asm:bcc(eq, 0),
    Stream1 = StreamModule:append(Stream0, I),
    {State0#state{stream = Stream1}, eq, 0};
if_block_cond(
    #state{
        stream_module = StreamModule,
        stream = Stream0,
        regs = Regs0
    } = State0,
    {RegOrTuple, '&', Val, '!=', 0}
) ->
    Available = jit_regs:available_regs(Regs0),
    Reg =
        case RegOrTuple of
            {free, Reg0} -> Reg0;
            RegOrTuple -> RegOrTuple
        end,
    Temp = first_avail(Available),
    % Test bits
    TestCode =
        try
            jit_aarch64_asm:tst(Reg, Val)
        catch
            error:{unencodable_immediate, Val} ->
                TestCode0 = jit_aarch64_asm:mov(Temp, Val),
                TestCode1 = jit_aarch64_asm:tst(Reg, Temp),
                <<TestCode0/binary, TestCode1/binary>>
        end,
    I2 = jit_aarch64_asm:bcc(eq, 0),
    Code = <<
        TestCode/binary,
        I2/binary
    >>,
    Stream1 = StreamModule:append(Stream0, Code),
    State1 = if_block_free_reg(RegOrTuple, State0),
    Regs1 = jit_regs:invalidate_reg(State1#state.regs, Temp),
    State2 = State1#state{stream = Stream1, regs = Regs1},
    {State2, eq, byte_size(TestCode)};
%% A primary tag test is one bit test.
%%
%% The four primary tags are CP 0b00, LIST 0b01, BOXED 0b10 and IMMED 0b11. Of
%% the three a term can carry, BOXED is the only one with bit 0 clear and LIST
%% the only one with bit 1 clear, so either test is a single tbz/tbnz instead
%% of and + cmp + branch. IMMED has no such bit and keeps the general form.
%%
%% This is only true because a CP never reaches a type test. CPs live in
%% ctx->cp and in the stack slots the GC skips by recognising this very tag,
%% and the compiler never reads one as a term -- BEAM's own JIT assumes exactly
%% the same thing (its is_nonempty_list is a bare tbnz). It is an assumption,
%% not a free win: if it were broken, a CP would now pass the boxed test and
%% the load that follows would dereference it, where the two-bit compare would
%% have rejected it.
if_block_cond(State0, {{free, Reg} = RegTuple, '&', ?TERM_PRIMARY_MASK, Cmp, Tag}) when
    ?IS_GPR(Reg) andalso
        (Cmp =:= '!=' orelse Cmp =:= '==') andalso
        (Tag =:= ?TERM_PRIMARY_BOXED orelse Tag =:= ?TERM_PRIMARY_LIST)
->
    emit_primary_tag_test(State0, RegTuple, Reg, Cmp, Tag);
if_block_cond(State0, {Reg, '&', ?TERM_PRIMARY_MASK, Cmp, Tag}) when
    ?IS_GPR(Reg) andalso
        (Cmp =:= '!=' orelse Cmp =:= '==') andalso
        (Tag =:= ?TERM_PRIMARY_BOXED orelse Tag =:= ?TERM_PRIMARY_LIST)
->
    emit_primary_tag_test(State0, Reg, Reg, Cmp, Tag);
if_block_cond(
    #state{
        stream_module = StreamModule,
        stream = Stream0,
        regs = Regs0
    } = State0,
    {Reg, '&', Mask, '!=', Val}
) when ?IS_GPR(Reg) ->
    Available = jit_regs:available_regs(Regs0),
    Temp = first_avail(Available),
    % AND with mask
    OffsetBefore = StreamModule:offset(Stream0),
    State1 = op_imm(State0, and_, Temp, Reg, Mask),
    Stream1 = State1#state.stream,
    % Compare with value
    I2 = jit_aarch64_asm:cmp(Temp, Val),
    Stream2 = StreamModule:append(Stream1, I2),
    OffsetAfter = StreamModule:offset(Stream2),
    I3 = jit_aarch64_asm:bcc(eq, 0),
    Stream3 = StreamModule:append(Stream2, I3),
    Regs1b = jit_regs:invalidate_reg(State1#state.regs, Temp),
    State2 = State1#state{stream = Stream3, regs = Regs1b},
    {State2, eq, OffsetAfter - OffsetBefore};
if_block_cond(
    #state{
        stream_module = StreamModule,
        stream = Stream0
    } = State0,
    {{free, Reg} = RegTuple, '&', Mask, '!=', Val}
) when ?IS_GPR(Reg) ->
    %% Mask into the scratch register rather than clobbering Reg in place:
    %% Reg frequently caches a VM register's value (tag tests right after a
    %% load), and keeping it intact lets the next read of that VM register
    %% hit the jit_regs contents cache instead of reloading from the
    %% context. Freeing below retains the contents.
    OffsetBefore = StreamModule:offset(Stream0),
    State1 = op_imm(State0, and_, ?IP0_REG, Reg, Mask),
    Stream1 = State1#state.stream,
    % Compare with value
    I2 = jit_aarch64_asm:cmp(?IP0_REG, Val),
    Stream2 = StreamModule:append(Stream1, I2),
    OffsetAfter = StreamModule:offset(Stream2),
    I3 = jit_aarch64_asm:bcc(eq, 0),
    Stream3 = StreamModule:append(Stream2, I3),
    State3 = State1#state{stream = Stream3},
    State4 = if_block_free_reg(RegTuple, State3),
    {State4, eq, OffsetAfter - OffsetBefore}.

%% @private
-spec if_block_free_reg(aarch64_register() | {free, aarch64_register()}, state()) -> state().
if_block_free_reg({free, Reg}, State0) ->
    #state{regs = Regs0} = State0,
    Bit = reg_bit(Reg),
    State0#state{
        regs = jit_regs:free_reg(Regs0, Bit)
    };
if_block_free_reg(Reg, State0) when ?IS_GPR(Reg) ->
    State0.

%% @private

%%-----------------------------------------------------------------------------
%% @doc Emit a shift register right by a fixed number of bits, effectively
%% dividing it by 2^Shift
%% @param State current state
%% @param Reg register to shift
%% @param Shift number of bits to shift
%% @return new state
%%-----------------------------------------------------------------------------
-spec shift_right(#state{}, maybe_free_aarch64_register(), non_neg_integer()) ->
    {#state{}, aarch64_register()}.
shift_right(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State, {free, Reg}, Shift
) when
    ?IS_GPR(Reg) andalso is_integer(Shift)
->
    I = jit_aarch64_asm:lsr(Reg, Reg, Shift),
    Stream1 = StreamModule:append(Stream0, I),
    Regs1 = jit_regs:invalidate_reg(Regs0, Reg),
    {State#state{stream = Stream1, regs = Regs1}, Reg};
shift_right(
    #state{
        stream_module = StreamModule,
        stream = Stream0,
        regs = Regs0
    } = State,
    Reg,
    Shift
) when
    ?IS_GPR(Reg) andalso is_integer(Shift)
->
    Available = jit_regs:available_regs(Regs0),
    ResultReg = first_avail(Available),
    Bit = reg_bit(ResultReg),
    I = jit_aarch64_asm:lsr(ResultReg, Reg, Shift),
    Stream1 = StreamModule:append(Stream0, I),
    Regs1 = jit_regs:invalidate_reg(Regs0, ResultReg),
    {
        State#state{
            stream = Stream1,
            regs = jit_regs:alloc_reg(Regs1, Bit)
        },
        ResultReg
    }.

%% Load NumBits (8, 16 or 32) bits big-endian, zero-extended, from the address
%% in AddrReg into AddrReg itself. AArch64 loads are little-endian, so the 16-
%% and 32-bit cases byte-reverse after loading.
-spec load_be_unsigned(#state{}, aarch64_register(), 8 | 16 | 32) -> #state{}.
%%-----------------------------------------------------------------------------
%% @doc Store the low NumBits of ValReg big-endian at [AddrReg]. ValReg is
%% byte-reversed in place (and invalidated); AddrReg is left untouched.
%% Mirror of load_be_unsigned, used by the bs_create_bin integer inline path.
%% @end
%%-----------------------------------------------------------------------------
-spec store_be(#state{}, aarch64_register(), aarch64_register(), 8 | 16 | 32) -> #state{}.
store_be(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State,
    AddrReg,
    ValReg,
    NumBits
) when
    ?IS_GPR(AddrReg) andalso ?IS_GPR(ValReg)
->
    Code =
        case NumBits of
            8 ->
                jit_aarch64_asm:strb(ValReg, {AddrReg, 0});
            16 ->
                I1 = jit_aarch64_asm:rev16(ValReg, ValReg),
                I2 = jit_aarch64_asm:strh(ValReg, {AddrReg, 0}),
                <<I1/binary, I2/binary>>;
            32 ->
                I1 = jit_aarch64_asm:rev32_w(ValReg, ValReg),
                I2 = jit_aarch64_asm:str_w(ValReg, {AddrReg, 0}),
                <<I1/binary, I2/binary>>
        end,
    Stream1 = StreamModule:append(Stream0, Code),
    Regs1 = jit_regs:invalidate_reg(Regs0, ValReg),
    State#state{stream = Stream1, regs = Regs1}.

load_be_unsigned(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State, AddrReg, NumBits
) when
    ?IS_GPR(AddrReg)
->
    Code =
        case NumBits of
            8 ->
                jit_aarch64_asm:ldrb(AddrReg, {AddrReg, 0});
            16 ->
                I1 = jit_aarch64_asm:ldrh(AddrReg, {AddrReg, 0}),
                I2 = jit_aarch64_asm:rev16(AddrReg, AddrReg),
                <<I1/binary, I2/binary>>;
            32 ->
                I1 = jit_aarch64_asm:ldr_w(AddrReg, {AddrReg, 0}),
                I2 = jit_aarch64_asm:rev32_w(AddrReg, AddrReg),
                <<I1/binary, I2/binary>>
        end,
    Stream1 = StreamModule:append(Stream0, Code),
    Regs1 = jit_regs:invalidate_reg(Regs0, AddrReg),
    State#state{stream = Stream1, regs = Regs1}.

-spec shift_right_arith(#state{}, maybe_free_aarch64_register(), non_neg_integer()) ->
    {#state{}, aarch64_register()}.
shift_right_arith(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State, {free, Reg}, Shift
) when
    ?IS_GPR(Reg) andalso is_integer(Shift)
->
    I = jit_aarch64_asm:asr(Reg, Reg, Shift),
    Stream1 = StreamModule:append(Stream0, I),
    Regs1 = jit_regs:invalidate_reg(Regs0, Reg),
    {State#state{stream = Stream1, regs = Regs1}, Reg};
shift_right_arith(
    #state{
        stream_module = StreamModule,
        stream = Stream0,
        regs = Regs0
    } = State,
    Reg,
    Shift
) when
    ?IS_GPR(Reg) andalso is_integer(Shift)
->
    Available = jit_regs:available_regs(Regs0),
    ResultReg = first_avail(Available),
    Bit = reg_bit(ResultReg),
    I = jit_aarch64_asm:asr(ResultReg, Reg, Shift),
    Stream1 = StreamModule:append(Stream0, I),
    Regs1 = jit_regs:invalidate_reg(Regs0, ResultReg),
    {
        State#state{
            stream = Stream1,
            regs = jit_regs:alloc_reg(Regs1, Bit)
        },
        ResultReg
    }.

%%-----------------------------------------------------------------------------
%% @doc Emit a shift register left by a fixed number of bits, effectively
%% multiplying it by 2^Shift
%% @param State current state
%% @param Reg register to shift
%% @param Shift number of bits to shift
%% @return new state
%%-----------------------------------------------------------------------------
-spec shift_left(state(), aarch64_register(), non_neg_integer()) -> state().
shift_left(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State, Reg, Shift
) when
    is_atom(Reg)
->
    I = jit_aarch64_asm:lsl(Reg, Reg, Shift),
    Stream1 = StreamModule:append(Stream0, I),
    Regs1 = jit_regs:invalidate_reg(Regs0, Reg),
    State#state{stream = Stream1, regs = Regs1}.

%%-----------------------------------------------------------------------------
%% @doc Emit a call to a function pointer with arguments. This function converts
%% arguments and passes them following the backend ABI convention.
%% @end
%% @param State current backend state
%% @param FuncPtrTuple either {free, Reg} or {primitive, PrimitiveIndex}
%% @param Args arguments to pass to the function
%% @return Updated backend state and return register
%%-----------------------------------------------------------------------------
-spec call_func_ptr(state(), {free, aarch64_register()} | {primitive, non_neg_integer()}, [arg()]) ->
    {state(), aarch64_register()}.
call_func_ptr(#state{} = StateP, FuncPtrTuple, Args) ->
    {StoredSet, LoadedSet} = bif_x_regs(Args),
    Loaded = x_homes_mask(LoadedSet, Args),
    XRegs = {
        x_homes_mask(StoredSet, Args), Loaded, Loaded bor bif_scratch_x_reg(Args), ?X_POISON_BIF
    },
    call_func_ptr0(StateP, FuncPtrTuple, Args, {false, here, false, XRegs}).

%% @private
%% GC BIFs use the x register that follows the live ones, which is not live, to have
%% one more root.
bif_scratch_x_reg([ctx, _FailLabel, Live | _]) when is_integer(Live) -> 1 bsl Live;
bif_scratch_x_reg(_Args) -> 0.

-spec call_func_ptr0(
    state(),
    {free, aarch64_register()} | {primitive, non_neg_integer()},
    [arg()],
    {
        Pure :: boolean(),
        Reload :: none | here | deferred,
        CacheSafe :: boolean(),
        XRegs :: {
            Stored :: non_neg_integer() | already_stored,
            Loaded :: non_neg_integer(),
            Written :: non_neg_integer(),
            Who :: non_neg_integer()
        }
    }
) ->
    {state(), aarch64_register()}.
call_func_ptr0(
    #state{} = StateP,
    FuncPtrTuple,
    Args,
    {Pure, Reload, CacheSafe, XRegs}
) ->
    {Stored, Loaded, Written, Who} = XRegs,
    %% The callee can read any x register from ctx (and clobbers the
    %% register cache): all pending stores must persist. ctx/jit_state args
    %% are NOT filtered here: BIFs and computed function pointers take ctx
    %% explicitly (set_args materializes it from x21); primitive calls are
    %% filtered in call_primitive/call_primitive_last.
    #state{
        stream_module = StreamModule,
        stream = Stream0,
        regs = Regs0
    } = State0 = pending_clear_all(StateP),
    AvailableRegs0 = jit_regs:available_regs(Regs0),
    UsedRegs0 = jit_regs:used_regs(Regs0),
    FreeRegs = lists:flatmap(
        fun
            ({free, ?IP0_REG}) -> [];
            ({free, {ptr, Reg}}) -> [Reg];
            ({free, Reg}) when is_atom(Reg) -> [Reg];
            (_) -> []
        end,
        [FuncPtrTuple | Args]
    ),
    FreeMask = jit_regs:regs_to_mask(FreeRegs, fun reg_bit/1),
    UsedRegs1 = UsedRegs0 band (bnot FreeMask),
    %% ctx (r21), jit_state (r19) and the native-interface table (r20) are
    %% callee-saved: the callee preserves them, so only live scratch regs
    %% need saving around the call.
    Reloc = (State0#state.variant band ?JIT_VARIANT_RELOC) =/= 0,
    %% x25-x28 are callee-saved: live values survive the call with no
    %% push/pop pair.
    SavedRegs = mask_to_list(UsedRegs1 band (bnot ?CALLEE_SAVED_CACHE_MASK)),
    %% If the function pointer lives in a parameter register (r0 is
    %% allocatable and call results may stay there), argument setup below
    %% would overwrite it: park it in IP0 first.
    ParamMask0 = jit_regs:regs_to_mask(parameter_regs(Args), fun reg_bit/1),
    {FuncPtrTuple1, Stream0b} =
        case FuncPtrTuple of
            {free, FPReg} when is_atom(FPReg) ->
                case reg_bit(FPReg) band ParamMask0 of
                    0 ->
                        {FuncPtrTuple, Stream0};
                    _ ->
                        {
                            {free, ?IP0_REG},
                            StreamModule:append(
                                Stream0, jit_aarch64_asm:mov(?IP0_REG, FPReg)
                            )
                        }
                end;
            _ ->
                {FuncPtrTuple, Stream0}
        end,
    {SavedRegsOdd, Stream1} = push_registers(SavedRegs, StreamModule, Stream0b),

    % Set up arguments following AArch64 calling convention
    State1 = set_args(State0#state{stream = Stream1}, Args),
    #state{stream = Stream2} = State1,

    {FuncPtrReg, Stream3} =
        case FuncPtrTuple1 of
            {free, Reg} ->
                {Reg, Stream2};
            {primitive, Primitive} when Reloc ->
                %% No table load: the call below is a direct, loader-relocated
                %% branch to the primitive.
                {{reloc, Primitive}, Stream2};
            {primitive, Primitive} ->
                % We use r16 for the address.
                PrepCall =
                    case Primitive of
                        0 ->
                            jit_aarch64_asm:ldr(?IP0_REG, {?NATIVE_INTERFACE_REG, 0});
                        N ->
                            jit_aarch64_asm:ldr(?IP0_REG, {?NATIVE_INTERFACE_REG, N * ?WORD_SIZE})
                    end,
                {?IP0_REG, StreamModule:append(Stream2, PrepCall)}
        end,

    XStore =
        case Stored of
            already_stored -> <<>>;
            _ -> store_x_homes_code(Stored)
        end,
    Stream3a = StreamModule:append(
        Stream3, <<XStore/binary, (poison_before_call(State0, Stored))/binary>>
    ),
    %% Write hp/e back to ctx: the callee — and any GC it triggers — must
    %% see a coherent heap/stack state. Skipped for pure primitives, which
    %% neither observe nor move hp/e (see prim_pure/1).
    Stream3b =
        case Pure of
            Skip when Skip =:= true orelse Skip =:= none ->
                Stream3a;
            _ ->
                WB = <<
                    (jit_aarch64_asm:str(?HP_REG, ?HEAP_PTR))/binary,
                    (jit_aarch64_asm:str(?E_REG, ?Y_REGS))/binary
                >>,
                StreamModule:append(Stream3a, WB)
        end,

    % Call the function pointer: a direct BL (loader-relocated) in reloc mode,
    % otherwise BLR through the loaded pointer. The call clobbers lr, which is
    % loaded back from ctx, hence later if ctx may have been freed.
    LR = State0#state.lr,
    LrSave = save_lr_code(LR),
    LrReload =
        case Reload of
            deferred -> <<>>;
            _ -> restore_lr_code(LR)
        end,
    {Stream4, Relocations1} =
        case FuncPtrReg of
            {reloc, PrimIdx} ->
                %% Single direct call. The loader binds it to the primitive when
                %% in branch range, otherwise to a per-primitive in-module veneer.
                BlOffset = StreamModule:offset(Stream3b) + byte_size(LrSave),
                {
                    StreamModule:append(
                        Stream3b,
                        <<LrSave/binary, (jit_aarch64_asm:bl(0))/binary, LrReload/binary>>
                    ),
                    [{BlOffset, PrimIdx} | State1#state.relocations]
                };
            _ ->
                {
                    StreamModule:append(
                        Stream3b,
                        <<
                            LrSave/binary,
                            (jit_aarch64_asm:blr(FuncPtrReg))/binary,
                            LrReload/binary
                        >>
                    ),
                    State1#state.relocations
                }
        end,

    % If r0 is in used regs, save it to another temporary register
    FreeGPMask = FreeMask band avail_mask(State0),
    AvailableRegs1 = AvailableRegs0 bor FreeGPMask,
    {Stream5, ResultReg} =
        case lists:member(r0, SavedRegs) of
            true ->
                Temp = first_avail(AvailableRegs1),
                {StreamModule:append(Stream4, jit_aarch64_asm:mov(Temp, r0)), Temp};
            false ->
                {Stream4, r0}
        end,

    Stream6a = pop_registers(SavedRegsOdd, lists:reverse(SavedRegs), StreamModule, Stream5),
    %% Everything that has to be re-read out of ctx after the call: hp/e, and
    %% the homes of the x registers that the callee may have written or moved. A
    %% primitive that can terminate the process leaves ctx freed, so for those
    %% this whole block is deferred to the dispatch, on the edges where the
    %% context is still ours, and has all the homes.
    PostCall = <<
        (check_after_call(State0, Stored, Written, Who))/binary,
        (post_call_reload_code(Reload, Loaded))/binary
    >>,
    Stream6 =
        case Reload of
            deferred -> Stream6a;
            _ -> StreamModule:append(Stream6a, PostCall)
        end,

    ResultBit = reg_bit(ResultReg),
    AvailableRegs2 = AvailableRegs1 band (bnot ResultBit),
    AvailableRegs3 = AvailableRegs2 band avail_mask(State0),
    %% Cache-safe primitives (pure, no VM x-register writes) cannot move
    %% terms or change VM registers: contents cached in callee-saved
    %% registers stay valid across the call. Everything else invalidates.
    Regs1 =
        case CacheSafe of
            true -> jit_regs:invalidate_except(Regs0, ?CALLEE_SAVED_CACHE_MASK, fun reg_bit/1);
            false -> jit_regs:invalidate_all(Regs0)
        end,
    UsedRegs2 = UsedRegs1 bor ResultBit,
    {
        State1#state{
            stream = Stream6,
            relocations = Relocations1,
            regs = jit_regs:set_masks(Regs1, AvailableRegs3, UsedRegs2),
            lr = after_call_lr(LR)
        },
        ResultReg
    }.

%% @private
-spec push_registers([aarch64_register()], module(), stream()) -> {boolean(), stream()}.
push_registers([RegA, RegB | Tail], StreamModule, Stream0) ->
    Stream1 = StreamModule:append(Stream0, jit_aarch64_asm:stp(RegA, RegB, {sp, -16}, '!')),
    push_registers(Tail, StreamModule, Stream1);
push_registers([], _StreamModule, Stream0) ->
    {false, Stream0};
push_registers([RegA], StreamModule, Stream0) ->
    Stream1 = StreamModule:append(Stream0, jit_aarch64_asm:str(RegA, {sp, -16}, '!')),
    {true, Stream1}.

%% @private
-spec pop_registers(boolean(), [aarch64_register()], module(), stream()) -> stream().
pop_registers(true, [Reg | Tail], StreamModule, Stream0) ->
    % Odd number of registers, pop the last one first
    Stream1 = StreamModule:append(Stream0, jit_aarch64_asm:ldr(Reg, {sp}, 16)),
    pop_registers(false, Tail, StreamModule, Stream1);
pop_registers(false, [], _StreamModule, Stream0) ->
    Stream0;
pop_registers(false, [RegB, RegA | Tail], StreamModule, Stream0) ->
    Stream1 = StreamModule:append(Stream0, jit_aarch64_asm:ldp(RegA, RegB, {sp}, 16)),
    pop_registers(false, Tail, StreamModule, Stream1).

%% @private
-spec set_args(state(), [arg()]) -> state().
set_args(
    #state{stream = Stream0, stream_module = StreamModule, regs = Regs0} = State0, Args
) ->
    UsedRegs = jit_regs:used_regs(Regs0),
    ParamRegs = parameter_regs(Args),
    ArgsRegs = args_regs(Args),
    ParamMask = jit_regs:regs_to_mask(ParamRegs, fun reg_bit/1),
    ArgsMask = jit_regs:regs_to_mask(ArgsRegs, fun reg_bit/1),
    AvailableScratchMask =
        ?SCRATCH_REGS_MASK band (bnot (ParamMask bor ArgsMask bor UsedRegs)),
    AvailableScratchGP = mask_to_list(AvailableScratchMask),
    Site = {site, site_offset(State0)},
    Args1 = [
        case Arg of
            offset -> Site;
            _ -> Arg
        end
     || Arg <- Args
    ],
    SetArgsCode = position_dependent_code(
        State0,
        StreamModule:offset(Stream0),
        set_args0(Args1, ArgsRegs, ParamRegs, AvailableScratchGP, #{}, []),
        <<>>
    ),
    Stream1 = StreamModule:append(Stream0, SetArgsCode),
    NewUsedMask = lists:foldl(
        fun
            ({free, {ptr, Reg}}, AccUsed) -> AccUsed band (bnot reg_bit(Reg));
            ({free, Reg}, AccUsed) when is_atom(Reg) -> AccUsed band (bnot reg_bit(Reg));
            (_, AccUsed) -> AccUsed
        end,
        UsedRegs,
        Args
    ),
    State0#state{
        stream = Stream1,
        regs = jit_regs:set_masks(
            Regs0,
            avail_mask(State0) band (bnot (ParamMask bor NewUsedMask)),
            ParamMask bor NewUsedMask
        )
    }.

%% @private
%% Code of arguments, some of which are addresses relative to the instruction that
%% computes them, to be at StreamOffset.
position_dependent_code(_State, _StreamOffset, [], Acc) ->
    Acc;
position_dependent_code(State, StreamOffset, [Code0 | T], Acc) ->
    Code =
        case Code0 of
            {module, Reg} ->
                load_module_constant_code(State, StreamOffset, ldr, Reg, module);
            {site, SiteOffset, Reg} ->
                site_address_code(State, StreamOffset, Reg, SiteOffset);
            _ ->
                iolist_to_binary(Code0)
        end,
    position_dependent_code(
        State, StreamOffset + byte_size(Code), T, <<Acc/binary, Code/binary>>
    ).

%% @private
%% Code that computes the address of what site_offset/1 returned, whose lowest bit
%% is set in functions without a stack frame. This code must be at StreamOffset.
site_address_code(#state{offset = CodeOffset}, StreamOffset, Reg, SiteOffset) ->
    address_code(StreamOffset - CodeOffset, Reg, SiteOffset).

%% @private
-spec parameter_regs([arg()]) -> [aarch64_register()].
parameter_regs(Args) ->
    parameter_regs0(Args, ?PARAMETER_REGS, []).

%% @private
-spec parameter_regs0([arg()], [aarch64_register()], [aarch64_register()]) -> [aarch64_register()].
parameter_regs0([], _, Acc) ->
    lists:reverse(Acc);
parameter_regs0([Special | T], [GPReg | GPRegsT], Acc) when
    Special =:= ctx orelse Special =:= jit_state orelse Special =:= offset orelse
        Special =:= module
->
    parameter_regs0(T, GPRegsT, [GPReg | Acc]);
parameter_regs0([{free, Free} | T], GPRegs, Acc) ->
    parameter_regs0([Free | T], GPRegs, Acc);
parameter_regs0([{ptr, Reg} | T], [GPReg | GPRegsT], Acc) when ?IS_GPR(Reg) ->
    parameter_regs0(T, GPRegsT, [GPReg | Acc]);
parameter_regs0([Reg | T], [GPReg | GPRegsT], Acc) when ?IS_GPR(Reg) ->
    parameter_regs0(T, GPRegsT, [GPReg | Acc]);
parameter_regs0([{x_reg, _} | T], [GPReg | GPRegsT], Acc) ->
    parameter_regs0(T, GPRegsT, [GPReg | Acc]);
parameter_regs0([{y_reg, _} | T], [GPReg | GPRegsT], Acc) ->
    parameter_regs0(T, GPRegsT, [GPReg | Acc]);
parameter_regs0([Int | T], [GPReg | GPRegsT], Acc) when is_integer(Int) ->
    parameter_regs0(T, GPRegsT, [GPReg | Acc]);
parameter_regs0([{avm_int64_t, _} | T], [GPReg | GPRegsT], Acc) ->
    parameter_regs0(T, GPRegsT, [GPReg | Acc]).

%% @private
-spec replace_reg([arg()], aarch64_register(), aarch64_register()) -> [arg()].
replace_reg(Args, Reg1, Reg2) ->
    replace_reg0(Args, Reg1, Reg2, []).

%% @private
-spec replace_reg0([arg()], aarch64_register(), aarch64_register(), [arg()]) -> [arg()].
replace_reg0([Reg | T], Reg, Replacement, Acc) ->
    lists:reverse(Acc, [Replacement | T]);
replace_reg0([{free, Reg} | T], Reg, Replacement, Acc) ->
    lists:reverse(Acc, [Replacement | T]);
%% Pointer arguments reference the parked register too: the parked copy holds
%% the pointer, so the dereference happens off the replacement register.
replace_reg0([{ptr, Reg} | T], Reg, Replacement, Acc) ->
    lists:reverse(Acc, [{ptr, Replacement} | T]);
replace_reg0([{free, {ptr, Reg}} | T], Reg, Replacement, Acc) ->
    lists:reverse(Acc, [{free, {ptr, Replacement}} | T]);
replace_reg0([Other | T], Reg, Replacement, Acc) ->
    replace_reg0(T, Reg, Replacement, [Other | Acc]).

%% @private
-spec set_args0(
    [arg()], [aarch64_register() | imm], [aarch64_register()], [aarch64_register()], map(), [
        set_arg_code()
    ]
) -> [set_arg_code()].
set_args0([], [], [], _AvailGP, _LoadedImm, Acc) ->
    lists:reverse(Acc);
set_args0([{free, FreeVal} | ArgsT], ArgsRegs, ParamRegs, AvailGP, LoadedImm, Acc) ->
    set_args0([FreeVal | ArgsT], ArgsRegs, ParamRegs, AvailGP, LoadedImm, Acc);
set_args0(
    [Arg | ArgsT],
    [_ArgReg | ArgsRegs],
    [ParamReg | ParamRegs],
    [Avail | AvailGPT] = AvailGP,
    LoadedImm,
    Acc
) ->
    case is_integer(Arg) andalso maps:find(Arg, LoadedImm) of
        {ok, CachedReg} ->
            J = jit_aarch64_asm:mov(ParamReg, CachedReg),
            set_args0(ArgsT, ArgsRegs, ParamRegs, AvailGP, LoadedImm, [J | Acc]);
        _ ->
            J = set_args1(Arg, ParamReg),
            NewLoadedImm =
                case is_integer(Arg) of
                    true -> LoadedImm#{Arg => ParamReg};
                    false -> LoadedImm
                end,
            case lists:member(ParamReg, ArgsRegs) of
                false ->
                    set_args0(ArgsT, ArgsRegs, ParamRegs, AvailGP, NewLoadedImm, [J | Acc]);
                true ->
                    I = jit_aarch64_asm:mov(Avail, ParamReg),
                    NewArgsT = replace_reg(ArgsT, ParamReg, Avail),
                    set_args0(NewArgsT, ArgsRegs, ParamRegs, AvailGPT, NewLoadedImm, [J, I | Acc])
            end
    end.

%% @private
-spec set_args1(arg(), aarch64_register()) -> set_arg_code().
set_args1(module, Reg) ->
    {module, Reg};
set_args1({site, SiteOffset}, Reg) ->
    {site, SiteOffset, Reg};
set_args1(Reg, Reg) ->
    [];
set_args1({x_reg, extra}, Reg) ->
    jit_aarch64_asm:ldr(Reg, ?X_REG(?MAX_REG));
set_args1({x_reg, X}, Reg) ->
    x_read(Reg, X);
set_args1({ptr, Source}, Reg) ->
    jit_aarch64_asm:ldr(Reg, {Source, 0});
%% ctx/jit_state as explicit arguments (BIFs, computed function pointers):
%% materialize from the pinned registers.
set_args1(ctx, Reg) ->
    jit_aarch64_asm:mov(Reg, ?CTX_REG);
set_args1(jit_state, Reg) ->
    jit_aarch64_asm:mov(Reg, ?JITSTATE_REG);
set_args1({y_reg, X}, Reg) ->
    jit_aarch64_asm:ldr(Reg, {?E_REG, X * ?WORD_SIZE});
set_args1(ArgReg, Reg) when ?IS_GPR(ArgReg) ->
    jit_aarch64_asm:mov(Reg, ArgReg);
set_args1(Arg, Reg) when is_integer(Arg) ->
    jit_aarch64_asm:mov(Reg, Arg);
set_args1({avm_int64_t, Value}, Reg) when is_integer(Value) ->
    jit_aarch64_asm:mov(Reg, Value).

%%-----------------------------------------------------------------------------
%% @doc Emit a move to a vm register (x_reg, y_reg, fpreg or a pointer on x_reg)
%% from an immediate, a native register or another vm register.
%% @end
%% @param State current backend state
%% @param Src value to move to vm register
%% @param Dest vm register to move to
%% @return Updated backend state
%%-----------------------------------------------------------------------------
-spec move_to_vm_register
    (state(), Src :: value() | vm_register(), Dest :: vm_register()) -> state();
    (state(), Src :: {free, {ptr, aarch64_register(), 1}}, Dest :: {fp_reg, non_neg_integer()}) ->
        state().
move_to_vm_register(#state{regs = Regs0} = State0, Src, Dest) ->
    %% Pending-store bookkeeping: an x-register source may be re-read from
    %% memory by the emit below (cache misses are decided there), so its
    %% pending store must persist; an x-register destination supersedes a
    %% same-depth pending store to the same slot.
    StateA =
        case Src of
            {x_reg, SrcX} when is_integer(SrcX) -> pending_clear_x(State0, SrcX);
            _ -> State0
        end,
    State =
        case Dest of
            {x_reg, DestX} when is_integer(DestX) -> pending_elide_prev(StateA, DestX);
            _ -> StateA
        end,
    VmLoc = jit_regs:vm_dest_to_contents(Dest, ?MAX_REG),
    Regs1 =
        case VmLoc of
            unknown -> Regs0;
            _ -> jit_regs:invalidate_vm_loc(Regs0, VmLoc)
        end,
    State1 = move_to_vm_register_emit(State#state{regs = Regs1}, Src, Dest),
    State2 =
        case Dest of
            {x_reg, DestX2} when is_integer(DestX2) -> pending_note_store(State1, DestX2);
            _ -> State1
        end,
    case {Src, VmLoc} of
        {Reg, Contents} when is_atom(Reg), Contents =/= unknown ->
            #state{regs = Regs2} = State2,
            State2#state{regs = jit_regs:set_contents(Regs2, Reg, Contents)};
        _ ->
            State2
    end.

% Native register to VM register
move_to_vm_register_emit(State0, Src, {x_reg, extra}) when is_atom(Src) ->
    I1 = jit_aarch64_asm:str(Src, ?X_REG(?MAX_REG)),
    Stream1 = (State0#state.stream_module):append(State0#state.stream, I1),
    State0#state{stream = Stream1};
move_to_vm_register_emit(State0, Src, {x_reg, X}) when is_atom(Src) ->
    {I1, Regs1} = x_home_update(Src, X, State0#state.regs),
    I2 = x_store_code(Src, X),
    Stream1 = (State0#state.stream_module):append(State0#state.stream, <<I1/binary, I2/binary>>),
    State0#state{stream = Stream1, regs = Regs1};
move_to_vm_register_emit(State0, Src, {ptr, Reg}) when is_atom(Src) ->
    I1 = jit_aarch64_asm:str(Src, {Reg, 0}),
    Stream1 = (State0#state.stream_module):append(State0#state.stream, I1),
    State0#state{stream = Stream1};
move_to_vm_register_emit(
    #state{} = State0, Src, {y_reg, Y}
) when
    is_atom(Src)
->
    I1 = jit_aarch64_asm:str(Src, {?E_REG, Y * ?WORD_SIZE}),
    Stream1 = (State0#state.stream_module):append(State0#state.stream, I1),
    State0#state{stream = Stream1};
% Source is an integer
move_to_vm_register_emit(State, 0, Dest) ->
    move_to_vm_register_emit(State, xzr, Dest);
move_to_vm_register_emit(#state{regs = Regs0} = State0, N, Dest) when
    is_integer(N)
->
    with_temp(State0, Dest, fun(Temp) ->
        {jit_aarch64_asm:mov(Temp, N), jit_regs:set_contents(Regs0, Temp, {imm, N})}
    end);
% Source is a VM register
move_to_vm_register_emit(#state{regs = Regs0} = State0, {x_reg, extra}, Dest) ->
    with_temp(State0, Dest, fun(Temp) ->
        {
            jit_aarch64_asm:ldr(Temp, ?X_REG(?MAX_REG)),
            jit_regs:set_contents(Regs0, Temp, {x_reg, ?MAX_REG})
        }
    end);
%% x0-x3 live in a home register, and a store only reads its source: store
%% straight from the home rather than copying it to a scratch first. Same
%% reason as move_to_array_element; this is the x-to-y and x-to-ptr case.
move_to_vm_register_emit(#state{} = StateP, {x_reg, X}, {y_reg, _} = Dest) when
    is_integer(X), X < ?X_HOME_COUNT
->
    move_to_vm_register_emit(pending_clear_x(StateP, X), x_home(X), Dest);
move_to_vm_register_emit(#state{} = StateP, {x_reg, X}, {ptr, _} = Dest) when
    is_integer(X), X < ?X_HOME_COUNT
->
    move_to_vm_register_emit(pending_clear_x(StateP, X), x_home(X), Dest);
move_to_vm_register_emit(#state{} = StateP, {x_reg, X}, Dest) ->
    #state{regs = Regs0} = State0 = pending_clear_x(StateP, X),
    with_temp(State0, Dest, fun(Temp) ->
        {x_read(Temp, X), jit_regs:set_contents(Regs0, Temp, {x_reg, X})}
    end);
move_to_vm_register_emit(#state{regs = Regs0} = State0, {ptr, Reg}, Dest) ->
    with_temp(State0, Dest, fun(Temp) ->
        {jit_aarch64_asm:ldr(Temp, {Reg, 0}), jit_regs:invalidate_reg(Regs0, Temp)}
    end);
move_to_vm_register_emit(#state{regs = Regs0} = State0, {y_reg, Y}, Dest) ->
    with_temp(State0, Dest, fun(Temp) ->
        I1 = jit_aarch64_asm:ldr(Temp, {?E_REG, Y * ?WORD_SIZE}),
        {I1, jit_regs:set_contents(Regs0, Temp, {y_reg, Y})}
    end);
% see or_to_vm_register/4
move_to_vm_register_emit(#state{regs = Regs0} = State0, {'or', Reg, Val}, Dest) ->
    with_temp(State0, Dest, fun(Temp) ->
        {jit_aarch64_asm:orr(Temp, Reg, Val), jit_regs:invalidate_reg(Regs0, Temp)}
    end);
% term_to_float
move_to_vm_register_emit(
    #state{stream_module = StreamModule, regs = Regs0, stream = Stream0} = State0,
    {free, {ptr, Reg, 1}},
    {fp_reg, F}
) ->
    Available = jit_regs:available_regs(Regs0),
    Temp = first_avail(Available),
    I1 = jit_aarch64_asm:ldr(Reg, {Reg, ?WORD_SIZE}),
    I2 = jit_aarch64_asm:ldr(Temp, ?FP_REGS),
    I3 = jit_aarch64_asm:str(Reg, {Temp, ?FP_REG_OFFSET(State0, F)}),
    Code = <<I1/binary, I2/binary, I3/binary>>,
    Stream1 = StreamModule:append(Stream0, Code),
    State1 = free_native_register(State0, Reg),
    Regs1 = jit_regs:invalidate_reg(State1#state.regs, Temp),
    State1#state{stream = Stream1, regs = Regs1}.

-spec with_temp(
    state(),
    vm_register(),
    fun((aarch64_register()) -> {binary(), jit_regs:regs()})
) -> state().
with_temp(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State0, Dest, EmitFn
) ->
    AR0 = jit_regs:available_regs(Regs0),
    %% When the destination is an x register with a home, compute into the home
    %% itself: otherwise the value lands in a scratch and is copied there, which
    %% is a mov per load into x0-x3. Every EmitFn here emits a single
    %% instruction whose source does not depend on the temp, so writing the home
    %% early cannot disturb it, and x_home_update/3 notices it has nothing left
    %% to do.
    Temp =
        case Dest of
            {x_reg, X} when is_integer(X), X < ?X_HOME_COUNT -> x_home(X);
            _ -> first_avail(AR0)
        end,
    TempBit = reg_bit(Temp),
    {Code, Regs1} = EmitFn(Temp),
    Stream1 = StreamModule:append(Stream0, Code),
    State1 = move_to_vm_register_emit(
        State0#state{
            stream = Stream1,
            regs = jit_regs:set_available_regs(Regs1, AR0 band (bnot TempBit))
        },
        Temp,
        Dest
    ),
    State1#state{regs = jit_regs:set_available_regs(State1#state.regs, AR0)}.

%%-----------------------------------------------------------------------------
%% @doc Emit a move of an array element (reg[x]) to a vm or a native register.
%% @end
%% @param State current backend state
%% @param Reg base register of the array
%% @param Index index in the array, as an integer or a native register
%% @param Dest vm or native register to move to
%% @return Updated backend state
%%-----------------------------------------------------------------------------
-spec move_array_element(
    state(),
    element_base(),
    non_neg_integer() | aarch64_register(),
    vm_register() | aarch64_register()
) -> state().
%% OP_GET_LIST: fetch both cells of a cons with one paired load (a cons cell is
%% [tail@0, head@1], adjacent) and leave head and tail in DISTINCT registers,
%% each tracked as its destination VM register, so an immediately-following read
%% of either is served from the register instead of reloading from memory (the
%% pervasive tail-recursive list loop reads head/tail right after the match).
%% ListReg (the already-unboxed cons pointer) is consumed. Both x-reg fast form
%% and a fallback for y_reg / {ptr,_} destinations.
-spec get_list_head_tail(state(), {free, aarch64_register()}, vm_register(), vm_register()) ->
    state().
get_list_head_tail(State0, {free, ListReg}, {x_reg, H}, {x_reg, T}) when
    H < ?MAX_REG, T < ?MAX_REG, H =/= T
->
    #state{stream_module = SM, regs = Regs0} =
        State1 = pending_elide_prev(pending_elide_prev(State0, H), T),
    %% Load each cell straight into its destination register. For x0-3 the
    %% destination IS the pinned home register (r25-r28), so the paired load
    %% writes the home directly and no mov-to-home is needed afterwards --
    %% BeamAsm loads get_list cells into its XREG machine registers the same
    %% way. x4+ has no home register: use a scratch and rely on the memory
    %% store below.
    %% Targets are distinct: H =/= T, home regs are outside available_regs
    %% (so a scratch target never collides with a home), and ListReg is
    %% already allocated (excluded from available_regs).
    Avail0 = jit_regs:available_regs(Regs0),
    {TailReg, Avail1} = get_list_dest_reg(T, Avail0),
    {HeadReg, _Avail2} = get_list_dest_reg(H, Avail1),
    %% ldp TailReg, HeadReg, [ListReg]  -> TailReg=cell[0]=tail, HeadReg=cell[1]=head
    Ldp = jit_aarch64_asm:ldp(TailReg, HeadReg, {ListReg, 0}),
    StreamA = SM:append(State1#state.stream, Ldp),
    %% Note each store while its str is the last instruction so
    %% pending_note_store records the correct offset.
    StH = x_store_code(HeadReg, H),
    StreamB = SM:append(StreamA, StH),
    StateB = pending_note_store(State1#state{stream = StreamB}, H),
    StT = x_store_code(TailReg, T),
    StreamC = SM:append(StateB#state.stream, StT),
    StateC = pending_note_store(StateB#state{stream = StreamC}, T),
    %% ListReg freed; track head/tail in their destination registers.
    Regs1 = jit_regs:free_reg(StateC#state.regs, reg_bit(ListReg)),
    Regs2 = jit_regs:invalidate_vm_loc(Regs1, {x_reg, H}),
    Regs3 = jit_regs:invalidate_vm_loc(Regs2, {x_reg, T}),
    Regs4 = jit_regs:set_contents(Regs3, HeadReg, {x_reg, H}),
    Regs5 = jit_regs:set_contents(Regs4, TailReg, {x_reg, T}),
    StateC#state{regs = Regs5};
get_list_head_tail(State0, {free, ListReg}, HeadDest, TailDest) when HeadDest =/= TailDest ->
    %% Same with a y register or an extended one: these are only stored to.
    Avail0 = jit_regs:available_regs(State0#state.regs),
    {TailReg, Avail1} = load_dest_reg(TailDest, Avail0),
    {HeadReg, _Avail2} = load_dest_reg(HeadDest, Avail1),
    #state{regs = Regs0} =
        State1 = append_code(State0, jit_aarch64_asm:ldp(TailReg, HeadReg, {ListReg, 0})),
    Regs1 = jit_regs:invalidate_reg(jit_regs:invalidate_reg(Regs0, TailReg), HeadReg),
    State2 = free_native_register(State1#state{regs = Regs1}, ListReg),
    State3 =
        case {HeadDest, TailDest} of
            {{y_reg, H}, {y_reg, T}} when T =:= H + 1, H =< ?LDP_MAX_INDEX ->
                store_list_cells(State2, HeadReg, H, TailReg, T);
            {{y_reg, H}, {y_reg, T}} when H =:= T + 1, T =< ?LDP_MAX_INDEX ->
                store_list_cells(State2, TailReg, T, HeadReg, H);
            _ ->
                StateH = move_to_vm_register(State2, HeadReg, HeadDest),
                move_to_vm_register(StateH, TailReg, TailDest)
        end,
    free_native_registers(State3, [HeadDest, TailDest]);
get_list_head_tail(State0, {free, ListReg}, HeadDest, TailDest) ->
    %% An ldp cannot load twice to the same register.
    State1 = move_array_element(State0, ListReg, ?LIST_HEAD_INDEX, HeadDest),
    State2 = free_native_register(State1, HeadDest),
    State3 = move_array_element(State2, ListReg, ?LIST_TAIL_INDEX, TailDest),
    State4 = free_native_register(State3, ListReg),
    free_native_register(State4, TailDest).

%% @private Store two registers to two adjacent y registers, that they then cache.
store_list_cells(State0, Reg0, Y0, Reg1, Y1) ->
    I = jit_aarch64_asm:stp(Reg0, Reg1, {?E_REG, Y0 * ?WORD_SIZE}),
    #state{regs = Regs0} = State1 = stored_y(stored_y(append_code(State0, I), Y0), Y1),
    Regs1 = jit_regs:set_contents(Regs0, Reg0, {y_reg, Y0}),
    State1#state{regs = jit_regs:set_contents(Regs1, Reg1, {y_reg, Y1})}.

%% @private Same as get_list_dest_reg/2 for any destination, including lr.
load_dest_reg(?LR_REG, Avail) -> {?LR_REG, Avail};
load_dest_reg({x_reg, X}, Avail) when is_integer(X) -> get_list_dest_reg(X, Avail);
load_dest_reg(_Dest, Avail) -> get_list_dest_reg(?X_HOME_COUNT, Avail).

%% @private Destination register for a get_list cell going to VM x register X:
%% the pinned home register for x0-3 (so the paired load writes it directly,
%% eliding the mov-to-home), otherwise a fresh scratch taken from Avail. The
%% returned Avail excludes a scratch so the second cell picks a distinct one;
%% home registers are outside Avail already, so they need no exclusion.
get_list_dest_reg(X, Avail) when X < ?X_HOME_COUNT ->
    {x_home(X), Avail};
get_list_dest_reg(_X, Avail) ->
    R = first_avail(Avail),
    {R, Avail band (bnot reg_bit(R))}.

move_array_element(
    #state{} =
        State0,
    Reg,
    Index,
    {x_reg, X}
) when X < ?MAX_REG andalso ?IS_BASE(Reg) andalso is_integer(Index) ->
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} =
        State =
        pending_elide_prev(State0, X),
    %% Load straight into the home register when the destination has one:
    %% going through a scratch costs a mov per element, which a run of
    %% get_tuple_element pays for every field.
    Dest =
        case X < ?X_HOME_COUNT of
            true -> x_home(X);
            false -> first_avail(jit_regs:available_regs(Regs0))
        end,
    I1 = load_element(Dest, Reg, Index),
    I2 = x_store_code(Dest, X),
    Stream1 = StreamModule:append(Stream0, <<I1/binary, I2/binary>>),
    Regs1 = jit_regs:invalidate_vm_loc(Regs0, {x_reg, X}),
    Regs2 = jit_regs:set_contents(Regs1, Dest, {x_reg, X}),
    pending_note_store(State#state{stream = Stream1, regs = Regs2}, X);
move_array_element(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} =
        State,
    Reg,
    Index,
    {ptr, Dest}
) when ?IS_BASE(Reg) andalso is_integer(Index) ->
    Available = jit_regs:available_regs(Regs0),
    Temp = first_avail(Available),
    I1 = load_element(Temp, Reg, Index),
    I2 = jit_aarch64_asm:str(Temp, {Dest, 0}),
    Stream1 = StreamModule:append(Stream0, <<I1/binary, I2/binary>>),
    Regs1 = jit_regs:invalidate_reg(Regs0, Temp),
    State#state{stream = Stream1, regs = Regs1};
move_array_element(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} =
        State,
    Reg,
    Index,
    {y_reg, Y}
) when ?IS_BASE(Reg) andalso is_integer(Index) ->
    Available = jit_regs:available_regs(Regs0),
    Temp2 = first_avail(Available),
    I2 = load_element(Temp2, Reg, Index),
    I3 = jit_aarch64_asm:str(Temp2, {?E_REG, Y * ?WORD_SIZE}),
    Code = <<I2/binary, I3/binary>>,
    Stream1 = StreamModule:append(Stream0, Code),
    Regs1 = jit_regs:invalidate_vm_loc(Regs0, {y_reg, Y}),
    Regs3 = jit_regs:invalidate_reg(Regs1, Temp2),
    State#state{stream = Stream1, regs = Regs3};
move_array_element(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} =
        State,
    {free, Reg},
    Index,
    {y_reg, Y}
) when is_integer(Index) ->
    I2 = jit_aarch64_asm:ldr(Reg, {Reg, Index * ?WORD_SIZE}),
    I3 = jit_aarch64_asm:str(Reg, {?E_REG, Y * ?WORD_SIZE}),
    Code = <<I2/binary, I3/binary>>,
    Stream1 = StreamModule:append(Stream0, Code),
    Regs1 = jit_regs:invalidate_vm_loc(Regs0, {y_reg, Y}),
    Regs3 = jit_regs:invalidate_reg(Regs1, Reg),
    State#state{stream = Stream1, regs = Regs3};
move_array_element(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State, Reg, Index, Dest
) when is_atom(Dest) andalso is_integer(Index) ->
    I1 = jit_aarch64_asm:ldr(Dest, {Reg, Index * ?WORD_SIZE}),
    Stream1 = StreamModule:append(Stream0, I1),
    Regs1 = jit_regs:invalidate_reg(Regs0, Dest),
    State#state{stream = Stream1, regs = Regs1};
move_array_element(
    #state{} = State0,
    Reg,
    {free, IndexReg},
    {x_reg, X}
) when X < ?MAX_REG andalso is_atom(IndexReg) ->
    #state{
        stream_module = StreamModule,
        stream = Stream0,
        regs = Regs0
    } = State = pending_elide_prev(State0, X),
    I1 = jit_aarch64_asm:ldr(IndexReg, {Reg, IndexReg, lsl, 3}),
    {I2, Regs1} = x_home_update(IndexReg, X, jit_regs:invalidate_vm_loc(Regs0, {x_reg, X})),
    I3 = x_store_code(IndexReg, X),
    Bit = reg_bit(IndexReg),
    Stream1 = StreamModule:append(Stream0, <<I1/binary, I2/binary, I3/binary>>),
    Regs2 = jit_regs:invalidate_reg(Regs1, IndexReg),
    pending_note_store(
        State#state{
            stream = Stream1,
            regs = jit_regs:free_reg(Regs2, Bit)
        },
        X
    );
move_array_element(
    #state{
        stream_module = StreamModule,
        stream = Stream0,
        regs = Regs0
    } = State,
    Reg,
    {free, IndexReg},
    {ptr, PtrReg}
) when is_atom(IndexReg) ->
    I1 = jit_aarch64_asm:ldr(IndexReg, {Reg, IndexReg, lsl, 3}),
    I2 = jit_aarch64_asm:str(IndexReg, {PtrReg, 0}),
    Bit = reg_bit(IndexReg),
    Stream1 = StreamModule:append(Stream0, <<I1/binary, I2/binary>>),
    Regs1 = jit_regs:invalidate_reg(Regs0, IndexReg),
    State#state{
        stream = Stream1,
        regs = jit_regs:free_reg(Regs1, Bit)
    };
move_array_element(
    #state{
        stream_module = StreamModule,
        stream = Stream0,
        regs = Regs0
    } = State,
    Reg,
    {free, IndexReg},
    {y_reg, Y}
) when ?IS_GPR(IndexReg) ->
    I2 = jit_aarch64_asm:ldr(IndexReg, {Reg, IndexReg, lsl, 3}),
    I3 = jit_aarch64_asm:str(IndexReg, {?E_REG, Y * ?WORD_SIZE}),
    Bit = reg_bit(IndexReg),
    Stream1 = StreamModule:append(
        Stream0, <<I2/binary, I3/binary>>
    ),
    Regs1 = jit_regs:invalidate_vm_loc(Regs0, {y_reg, Y}),
    Regs3 = jit_regs:invalidate_reg(Regs1, IndexReg),
    State#state{
        stream = Stream1,
        regs = jit_regs:free_reg(Regs3, Bit)
    }.

%%-----------------------------------------------------------------------------
%% @doc Emit a move of an array element (reg[x]) to a new native register.
%% @end
%% @param State current backend state
%% @param Reg base register of the array
%% @param Index index in the array, as an integer or a native register
%% @return Updated backend state
%%-----------------------------------------------------------------------------
-spec get_array_element(
    state(), element_base() | {free, element_base()}, non_neg_integer()
) ->
    {state(), aarch64_register()}.
get_array_element(
    #state{
        stream_module = StreamModule,
        stream = Stream0,
        regs = Regs0
    } = State,
    {free, Reg},
    Index
) when is_atom(Reg) ->
    I1 = jit_aarch64_asm:ldr(Reg, {Reg, Index * ?WORD_SIZE}),
    Stream1 = StreamModule:append(Stream0, <<I1/binary>>),
    Regs1 = jit_regs:invalidate_reg(Regs0, Reg),
    {State#state{stream = Stream1, regs = Regs1}, Reg};
get_array_element(State0, {free, {boxed, Op} = Base}, Index) ->
    {State1, ElemReg} = get_array_element(State0, Base, Index),
    {free_native_register(State1, Op), ElemReg};
get_array_element(
    #state{
        stream_module = StreamModule,
        stream = Stream0,
        regs = Regs0
    } = State,
    Base,
    Index
) ->
    Available = jit_regs:available_regs(Regs0),
    ElemReg = first_avail(Available),
    Bit = reg_bit(ElemReg),
    I1 = load_element(ElemReg, Base, Index),
    Stream1 = StreamModule:append(Stream0, <<I1/binary>>),
    Regs1 = jit_regs:invalidate_reg(Regs0, ElemReg),
    {
        State#state{
            stream = Stream1,
            regs = jit_regs:alloc_reg(Regs1, Bit)
        },
        ElemReg
    }.

%% @private
%% Whether the words of a boxed term, up to MaxIndex, can be read through its tagged
%% pointer: the offsets are then not multiples of 8, and have to fit in 9 bits.
-spec supports_boxed_base(non_neg_integer()) -> boolean().
supports_boxed_base(MaxIndex) ->
    MaxIndex * ?WORD_SIZE - ?TERM_PRIMARY_BOXED < 256.

%% @private
%% Load a word of an array, or of a boxed term when the base is {boxed, Op}, where Op
%% is a native register or an x register that has a home.
load_element(Dest, {boxed, Op}, Index) ->
    jit_aarch64_asm:ldur(
        Dest, {resolve_test_operand(Op), Index * ?WORD_SIZE - ?TERM_PRIMARY_BOXED}
    );
load_element(Dest, Reg, Index) ->
    jit_aarch64_asm:ldr(Dest, {Reg, Index * ?WORD_SIZE}).

%%-----------------------------------------------------------------------------
%% @doc Emit a move of a value (integer, vm register or native register) to an
%% array element (reg[x])
%% @end
%% @param State current backend state
%% @param Value value to move
%% @param Reg base register of the array
%% @param Index index in the array, as an integer or a native register
%% @return Updated backend state
%%-----------------------------------------------------------------------------
-spec move_to_array_element(
    state(), integer() | vm_register() | aarch64_register(), aarch64_register(), non_neg_integer()
) -> state().
move_to_array_element(
    #state{stream_module = StreamModule, stream = Stream0} = State0,
    ValueReg,
    Reg,
    Index
) when ?IS_GPR(ValueReg) andalso ?IS_GPR(Reg) andalso is_integer(Index) ->
    I1 = jit_aarch64_asm:str(ValueReg, {Reg, Index * ?WORD_SIZE}),
    Stream1 = StreamModule:append(Stream0, I1),
    State0#state{stream = Stream1};
move_to_array_element(
    #state{stream_module = StreamModule, stream = Stream0} = State0,
    ValueReg,
    Reg,
    IndexReg
) when ?IS_GPR(ValueReg) andalso ?IS_GPR(Reg) andalso ?IS_GPR(IndexReg) ->
    I1 = jit_aarch64_asm:str(ValueReg, {Reg, IndexReg, lsl, 3}),
    Stream1 = StreamModule:append(Stream0, I1),
    State0#state{stream = Stream1};
move_to_array_element(
    State0,
    Value,
    Reg,
    Index
) ->
    %% A store only reads its source, so when the value already sits in a
    %% register -- an x0-x3 home, or one the cache is holding -- store straight
    %% from it. Copying it to a scratch first cost a mov per element, which
    %% put_tuple2 and put_list paid for every field.
    case value_in_register(State0, Value) of
        {ok, SrcReg} ->
            move_to_array_element(State0, SrcReg, Reg, Index);
        false ->
            {State1, Temp} = copy_to_native_register(State0, Value),
            State2 = move_to_array_element(State1, Temp, Reg, Index),
            free_native_register(State2, Temp)
    end.

%%-----------------------------------------------------------------------------
%% @doc Emit a move of a value (integer, vm register or native register) to an
%% array element (reg[x+offset])
%% @end
%% @param State current backend state
%% @param Value value to move
%% @param Reg base register of the array
%% @param Index index in the array, as an integer or a native register
%% @param Offset additional offset
%% @return Updated backend state
%%-----------------------------------------------------------------------------
-spec move_to_array_element(
    state(), value(), aarch64_register(), aarch64_register() | non_neg_integer(), integer()
) -> state().
move_to_array_element(
    State,
    Value,
    BaseReg,
    IndexVal,
    Offset
) when is_integer(IndexVal) andalso is_integer(Offset) ->
    move_to_array_element(State, Value, BaseReg, IndexVal + Offset);
move_to_array_element(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} =
        State,
    ValueReg,
    BaseReg,
    IndexReg,
    Offset
) when ?IS_GPR(ValueReg) andalso ?IS_GPR(IndexReg) andalso is_integer(Offset) ->
    Available = jit_regs:available_regs(Regs0),
    Temp = first_avail(Available),
    I1 = jit_aarch64_asm:add(Temp, IndexReg, Offset),
    I2 = jit_aarch64_asm:str(ValueReg, {BaseReg, Temp, lsl, 3}),
    Stream1 = StreamModule:append(Stream0, <<I1/binary, I2/binary>>),
    Regs1 = jit_regs:invalidate_reg(Regs0, Temp),
    State#state{stream = Stream1, regs = Regs1};
move_to_array_element(
    State0,
    Value,
    BaseReg,
    IndexReg,
    Offset
) ->
    {State1, ValueReg} = copy_to_native_register(State0, Value),
    Temp = first_avail(jit_regs:available_regs(State1#state.regs)),
    I1 = jit_aarch64_asm:add(Temp, IndexReg, Offset),
    I2 = jit_aarch64_asm:str(ValueReg, {BaseReg, Temp, lsl, 3}),
    Stream1 = (State1#state.stream_module):append(State1#state.stream, <<I1/binary, I2/binary>>),
    Regs1 = jit_regs:invalidate_reg(State1#state.regs, Temp),
    State2 = State1#state{stream = Stream1, regs = Regs1},
    free_native_register(State2, ValueReg).

-ifdef(JIT_LINE_PROFILING).
%%-----------------------------------------------------------------------------
%% @doc Store the current source line into ctx->current_line, for
%% atomvm:profile_stop/0's reduction-sampled hotness (see msacc.h). Emitted
%% at every OP_EXECUTABLE_LINE boundary only when this jit app is built with
%% -DJIT_LINE_PROFILING (AVM_ENABLE_JIT_LINE_PROFILING): a real per-line cost
%% (one immediate load, one store) paid by every JIT-compiled module built
%% this way, not gated at runtime, hence the separate build-time-only flag.
%% @end
%%-----------------------------------------------------------------------------
-spec track_line(state(), non_neg_integer()) -> state().
track_line(#state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State0, LineNum) ->
    Temp = first_avail(jit_regs:available_regs(Regs0)),
    I1 = jit_aarch64_asm:mov(Temp, LineNum),
    I2 = jit_aarch64_asm:str_w(Temp, {?CTX_REG, ?CTX_CURRENT_LINE}),
    Stream1 = StreamModule:append(Stream0, <<I1/binary, I2/binary>>),
    Regs1 = jit_regs:invalidate_reg(Regs0, Temp),
    State0#state{stream = Stream1, regs = Regs1}.
-endif.

%%-----------------------------------------------------------------------------
%% @doc Move a value (integer, vm register, pointer or native register) to a
%% native register. This allocates a new native register from the available
%% pool if needed.
%% @end
%% @param State current backend state
%% @param Value value to move (can be an immediate, vm register, pointer, or native register)
%% @return Tuple of {Updated backend state, Native register containing the value}
%%-----------------------------------------------------------------------------
-spec move_to_native_register(state(), value()) -> {state(), aarch64_register()}.
move_to_native_register(State, Reg) when ?IS_GPR(Reg) ->
    {State, Reg};
move_to_native_register(#state{regs = Regs} = State, Value) ->
    Contents = jit_regs:value_to_contents(Value, ?MAX_REG),
    case Contents =/= unknown andalso jit_regs:find_reg_with_contents(Regs, Contents) of
        {ok, CachedReg} ->
            Bit = reg_bit(CachedReg),
            CurUsed = jit_regs:used_regs(Regs),
            CurAvail = jit_regs:available_regs(Regs),
            case CurUsed band Bit of
                0 ->
                    case CurAvail band Bit of
                        0 ->
                            move_to_native_register_emit(State, Value, Contents);
                        _ ->
                            {
                                State#state{
                                    regs = jit_regs:alloc_reg(Regs, Bit)
                                },
                                CachedReg
                            }
                    end;
                _ ->
                    {State, CachedReg}
            end;
        _ ->
            move_to_native_register_emit(State, Value, Contents)
    end.

move_to_native_register_emit(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State,
    {ptr, Reg},
    _Contents
) when is_atom(Reg) ->
    I1 = jit_aarch64_asm:ldr(Reg, {Reg, 0}),
    Stream1 = StreamModule:append(Stream0, I1),
    Regs1 = jit_regs:invalidate_reg(Regs0, Reg),
    {State#state{stream = Stream1, regs = Regs1}, Reg};
move_to_native_register_emit(
    #state{
        stream_module = StreamModule,
        stream = Stream0,
        regs = Regs0
    } = State,
    Imm,
    Contents
) when
    is_integer(Imm)
->
    Available = jit_regs:available_regs(Regs0),
    Reg = first_avail(Available),
    Bit = reg_bit(Reg),
    I1 = jit_aarch64_asm:mov(Reg, Imm),
    Stream1 = StreamModule:append(Stream0, I1),
    Regs1 = jit_regs:set_contents(Regs0, Reg, Contents),
    {
        State#state{
            stream = Stream1,
            regs = jit_regs:alloc_reg(Regs1, Bit)
        },
        Reg
    };
move_to_native_register_emit(
    #state{
        stream_module = StreamModule,
        stream = Stream0,
        regs = Regs0
    } = State,
    {x_reg, extra},
    Contents
) ->
    Available = jit_regs:available_regs(Regs0),
    Reg = first_avail(Available),
    Bit = reg_bit(Reg),
    I1 = jit_aarch64_asm:ldr(Reg, ?X_REG(?MAX_REG)),
    Stream1 = StreamModule:append(Stream0, I1),
    Regs1 = jit_regs:set_contents(Regs0, Reg, Contents),
    {
        State#state{
            stream = Stream1,
            regs = jit_regs:alloc_reg(Regs1, Bit)
        },
        Reg
    };
move_to_native_register_emit(
    #state{} = StateP,
    {x_reg, X},
    Contents
) when
    X < ?MAX_REG
->
    #state{
        stream_module = StreamModule,
        stream = Stream0,
        regs = Regs0
    } = State = pending_clear_x(StateP, X),
    Available = jit_regs:available_regs(Regs0),
    Reg = first_avail(Available),
    Bit = reg_bit(Reg),
    I1 = x_read(Reg, X),
    Stream1 = StreamModule:append(Stream0, I1),
    Regs1 = jit_regs:set_contents(Regs0, Reg, Contents),
    {
        State#state{
            stream = Stream1,
            regs = jit_regs:alloc_reg(Regs1, Bit)
        },
        Reg
    };
move_to_native_register_emit(
    #state{
        stream_module = StreamModule,
        stream = Stream0,
        regs = Regs0
    } = State,
    {y_reg, Y},
    Contents
) ->
    Available = jit_regs:available_regs(Regs0),
    Reg = first_avail(Available),
    Bit = reg_bit(Reg),
    Code = jit_aarch64_asm:ldr(Reg, {?E_REG, Y * ?WORD_SIZE}),
    Stream1 = StreamModule:append(Stream0, Code),
    Regs1 = jit_regs:set_contents(Regs0, Reg, Contents),
    {
        State#state{
            stream = Stream1,
            regs = jit_regs:alloc_reg(Regs1, Bit)
        },
        Reg
    }.

%%-----------------------------------------------------------------------------
%% @doc Move a value (integer, vm register, pointer or native register) to a
%% specific native register.
%% @end
%% @param State current backend state
%% @param Value value to move (can be an immediate, vm register, pointer, or native register)
%% @param TargetReg the specific native register to move the value to
%% @return Updated backend state
%%-----------------------------------------------------------------------------
-spec move_to_native_register(state(), value(), aarch64_register()) -> state().
move_to_native_register(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State, RegSrc, RegDst
) when is_atom(RegSrc) ->
    I = jit_aarch64_asm:mov(RegDst, RegSrc),
    Stream1 = StreamModule:append(Stream0, I),
    SrcContents = jit_regs:get_contents(Regs0, RegSrc),
    Regs1 = jit_regs:set_contents(Regs0, RegDst, SrcContents),
    State#state{stream = Stream1, regs = Regs1};
move_to_native_register(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State, RegSrc, RegDst
) when is_integer(RegSrc) ->
    I = jit_aarch64_asm:mov(RegDst, RegSrc),
    Stream1 = StreamModule:append(Stream0, I),
    Regs1 = jit_regs:set_contents(Regs0, RegDst, {imm, RegSrc}),
    State#state{stream = Stream1, regs = Regs1};
move_to_native_register(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State, {ptr, Reg}, RegDst
) when ?IS_GPR(Reg) ->
    I1 = jit_aarch64_asm:ldr(RegDst, {Reg, 0}),
    Stream1 = StreamModule:append(Stream0, I1),
    Regs1 = jit_regs:invalidate_reg(Regs0, RegDst),
    State#state{stream = Stream1, regs = Regs1};
move_to_native_register(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State,
    {x_reg, extra},
    RegDst
) ->
    I1 = jit_aarch64_asm:ldr(RegDst, ?X_REG(?MAX_REG)),
    Stream1 = StreamModule:append(Stream0, I1),
    Regs1 = jit_regs:set_contents(Regs0, RegDst, {x_reg, extra}),
    State#state{stream = Stream1, regs = Regs1};
move_to_native_register(
    #state{} = StateP, {x_reg, X}, RegDst
) when
    X < ?MAX_REG
->
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} =
        State =
        pending_clear_x(StateP, X),
    I1 = x_read(RegDst, X),
    Stream1 = StreamModule:append(Stream0, I1),
    Regs1 = jit_regs:set_contents(Regs0, RegDst, {x_reg, X}),
    State#state{stream = Stream1, regs = Regs1};
move_to_native_register(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State, {y_reg, Y}, RegDst
) ->
    Code = jit_aarch64_asm:ldr(RegDst, {?E_REG, Y * ?WORD_SIZE}),
    Stream1 = StreamModule:append(Stream0, Code),
    Regs1 = jit_regs:set_contents(Regs0, RegDst, {y_reg, Y}),
    State#state{stream = Stream1, regs = Regs1}.

%%-----------------------------------------------------------------------------
%% @doc Copy a value to a native register, allocating a new register from the
%% available pool. Unlike move_to_native_register, this always allocates a new
%% register and copies the value (preserving the source if it's a register).
%% @end
%% @param State current backend state
%% @param Value value to copy (can be an immediate, vm register, pointer, or native register)
%% @return Tuple of {Updated backend state, Native register containing the copied value}
%%-----------------------------------------------------------------------------
-spec copy_to_native_register(state(), value()) -> {state(), aarch64_register()}.
copy_to_native_register(
    #state{
        stream_module = StreamModule,
        stream = Stream0,
        regs = Regs0
    } = State,
    Reg
) when is_atom(Reg) ->
    Available = jit_regs:available_regs(Regs0),
    SaveReg = first_avail(Available),
    Bit = reg_bit(SaveReg),
    I1 = jit_aarch64_asm:mov(SaveReg, Reg),
    Stream1 = StreamModule:append(Stream0, I1),
    SrcContents = jit_regs:get_contents(Regs0, Reg),
    Regs1 = jit_regs:set_contents(Regs0, SaveReg, SrcContents),
    {
        State#state{
            stream = Stream1,
            regs = jit_regs:alloc_reg(Regs1, Bit)
        },
        SaveReg
    };
copy_to_native_register(
    #state{
        stream_module = StreamModule,
        stream = Stream0,
        regs = Regs0
    } = State,
    {ptr, Reg}
) when is_atom(Reg) ->
    Available = jit_regs:available_regs(Regs0),
    SaveReg = first_avail(Available),
    Bit = reg_bit(SaveReg),
    I1 = jit_aarch64_asm:ldr(SaveReg, {Reg, 0}),
    Stream1 = StreamModule:append(Stream0, I1),
    Regs1 = jit_regs:invalidate_reg(Regs0, SaveReg),
    {
        State#state{
            stream = Stream1,
            regs = jit_regs:alloc_reg(Regs1, Bit)
        },
        SaveReg
    };
copy_to_native_register(State, Reg) ->
    move_to_native_register(State, Reg).

%%-----------------------------------------------------------------------------
%% @doc Load the address to continue at from the stack frame, which is about to
%% be popped, to lr.
%% @end
%% @param State current backend state
%% @param VMReg where it is in the frame
%% @return Updated backend state
%%-----------------------------------------------------------------------------
-spec move_to_cp(state(), vm_register()) -> state().
move_to_cp(#state{stream_module = StreamModule, stream = Stream0} = State, {y_reg, Y}) ->
    Code = jit_aarch64_asm:ldr(?LR_REG, {?E_REG, Y * ?WORD_SIZE}),
    set_frame_state(State#state{stream = StreamModule:append(Stream0, Code)}, frameless).

%%-----------------------------------------------------------------------------
%% @doc Increment the stack pointer (SP) by a given offset.
%% @end
%% @param State current backend state
%% @param Offset offset to add to SP (in words, will be multiplied by 8)
%% @return Updated backend state
%%-----------------------------------------------------------------------------
-spec increment_sp(state(), integer()) -> state().
increment_sp(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State,
    Offset
) ->
    %% e is pinned: bump the register directly.
    Code = jit_aarch64_asm:add(?E_REG, ?E_REG, Offset * ?WORD_SIZE),
    Stream1 = StreamModule:append(Stream0, Code),
    State#state{stream = Stream1, regs = jit_regs:invalidate_y_regs(Regs0)}.

%%-----------------------------------------------------------------------------
%% @doc Set the continuation address to point to a specific label. The actual
%% address will be resolved during branch update.
%% @end
%% @param State current backend state
%% @param Label label to set as continuation target
%% @return Updated backend state
%%-----------------------------------------------------------------------------
-spec set_continuation_to_label(state(), integer() | reference()) -> state().
set_continuation_to_label(
    #state{} = StateP,
    Label
) ->
    #state{
        stream_module = StreamModule,
        stream = Stream0,
        branches = Branches,
        labels = Labels,
        regs = Regs0
    } = State = pending_clear_all(StateP),
    Avail = jit_regs:available_regs(Regs0),
    Temp = first_avail(Avail),
    Offset = StreamModule:offset(Stream0),
    Regs1 = jit_regs:invalidate_reg(Regs0, Temp),
    case Labels of
        #{Label := LabelOffset} ->
            Rel = LabelOffset - Offset,
            I1 = adr_near(Temp, Rel),
            I2 = jit_aarch64_asm:str(Temp, ?JITSTATE_CONTINUATION),
            Code = <<I1/binary, I2/binary>>,
            Stream1 = StreamModule:append(Stream0, Code),
            State#state{stream = Stream1, regs = Regs1};
        _ ->
            % Placeholder must have the same size as any later patch
            I1 = adr_far(Temp, 0),
            BrEntry = {Offset, {adr, Temp}},
            I2 = jit_aarch64_asm:str(Temp, ?JITSTATE_CONTINUATION),
            Code = <<I1/binary, I2/binary>>,
            Stream1 = StreamModule:append(Stream0, Code),
            ExistingBrs = maps:get(Label, Branches, []),
            State#state{
                stream = Stream1,
                branches = Branches#{Label => [BrEntry | ExistingBrs]},
                regs = Regs1
            }
    end.

%%-----------------------------------------------------------------------------
%% @doc Set the continuation address to the current offset, creating a
%% reference for later resolution. Returns a reference that can be used
%% to add the label at the target location.
%% @end
%% @param State current backend state
%% @return Tuple of {Updated backend state, Reference for the continuation offset}
%%-----------------------------------------------------------------------------
-spec set_continuation_to_offset(state()) -> {state(), reference()}.
set_continuation_to_offset(
    #state{} = StateP
) ->
    #state{
        stream_module = StreamModule,
        stream = Stream0,
        branches = Branches,
        regs = Regs0
    } = State = pending_clear_all(StateP),
    Avail = jit_regs:available_regs(Regs0),
    Temp = first_avail(Avail),
    OffsetRef = make_ref(),
    Offset = StreamModule:offset(Stream0),
    % Placeholder must have the same size as any later patch
    I1 = adr_far(Temp, 0),
    BrEntry = {Offset, {adr, Temp}},
    I2 = jit_aarch64_asm:str(Temp, ?JITSTATE_CONTINUATION),
    Code = <<I1/binary, I2/binary>>,
    Stream1 = StreamModule:append(Stream0, Code),
    Regs1 = jit_regs:invalidate_reg(Regs0, Temp),
    {
        State#state{
            stream = Stream1,
            branches = Branches#{OffsetRef => [BrEntry]},
            regs = Regs1
        },
        OffsetRef
    }.

%%-----------------------------------------------------------------------------
%% @doc Implement a continuation entry point. On AArch64 this is a nop
%% as we don't need to save any register.
%% @end
%% @param State current backend state
%% @return Updated backend state (unchanged on AArch64)
%%-----------------------------------------------------------------------------
-spec continuation_entry_point(#state{}) -> #state{}.
continuation_entry_point(State) ->
    %% Execution can resume here from the scheduler loop: pending stores
    %% made before this point must persist, and native registers are dead
    %% on the resume path — cached contents must not be trusted past this
    %% point (loop back-edge reconciliation reads the cache).
    State1 = pending_clear_all(State),
    State1#state{regs = jit_regs:invalidate_all(State1#state.regs)}.

%%-----------------------------------------------------------------------------
%% @doc Resolve the imported BIF function pointer for a gc_bif call site inline,
%% instead of through the PRIM_GET_IMPORTED_GCBIF primitive call. Equivalent to
%% jit_get_imported_gcbif in jit.c: first drop dead extended registers (only if
%% any exist — the common case has none, so the cleanup call is skipped), then
%% load module->imported_funcs[Bif]->bif0_ptr. Returns the pointer register.
%% @end
-spec move_imported_gcbif_to_native_register(state(), integer(), non_neg_integer()) ->
    {state(), aarch64_register()}.
%%-----------------------------------------------------------------------------
%% @doc Resolve a plain BIF's function pointer inline, for OP_BIF0/1/2:
%% exported is a constant of the module; bif0_ptr = [exported + BIF0_PTR]. The pointer is
%% a load-time constant, so two loads replace the PRIM_GET_IMPORTED_BIF round
%% trip at every call site. Same chain as the gc_bif variant below, without the
%% live-register trim that one has to do first.
%% @end
%%-----------------------------------------------------------------------------
-spec move_imported_bif_to_native_register(state(), non_neg_integer()) ->
    {state(), aarch64_register()}.
move_imported_bif_to_native_register(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State0,
    Bif
) ->
    PtrReg = first_avail(jit_regs:available_regs(Regs0)),
    Stream1 = StreamModule:append(Stream0, load_imported_bif_code(State0, PtrReg, Bif)),
    Regs1 = jit_regs:alloc_reg(jit_regs:invalidate_reg(Regs0, PtrReg), reg_bit(PtrReg)),
    {State0#state{stream = Stream1, regs = Regs1}, PtrReg}.

move_imported_gcbif_to_native_register(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State0,
    Live,
    Bif
) ->
    %% Inline extended-register cleanup: skip the call when the list is empty
    %% (ListHead.next == &list, i.e. equals the list address). list address is
    %% ctx + ?CTX_EXTENDED_X_REGS.
    Avail = jit_regs:available_regs(Regs0),
    AddrReg = first_avail(Avail),
    NextReg = first_avail(Avail band (bnot reg_bit(AddrReg))),
    I1 = jit_aarch64_asm:add(AddrReg, ?CTX_REG, ?CTX_EXTENDED_X_REGS),
    I2 = jit_aarch64_asm:ldr(NextReg, {AddrReg, 0}),
    Stream1 = StreamModule:append(Stream0, <<I1/binary, I2/binary>>),
    Regs1 = jit_regs:invalidate_reg(
        jit_regs:invalidate_reg(Regs0, AddrReg), NextReg
    ),
    State1 = State0#state{stream = Stream1, regs = Regs1},
    State2 = if_block(State1, {{free, NextReg}, '!=', AddrReg}, fun(BSt0) ->
        {BSt1, R} = call_primitive(BSt0, ?PRIM_TRIM_LIVE_REGS, [ctx, Live]),
        free_native_registers(BSt1, [R])
    end),
    Stream2 = State2#state.stream,
    Avail2 = jit_regs:available_regs(State2#state.regs),
    PtrReg = first_avail(Avail2),
    Stream3 = StreamModule:append(Stream2, load_imported_bif_code(State2, PtrReg, Bif)),
    Bit = reg_bit(PtrReg),
    Regs2 = jit_regs:alloc_reg(jit_regs:invalidate_reg(State2#state.regs, PtrReg), Bit),
    {
        State2#state{stream = Stream3, regs = Regs2},
        PtrReg
    }.

%% @doc Load the catch id of the current module's label 0 into a native register.
-spec get_module_catch_labels_base(state()) -> {state(), aarch64_register()}.
get_module_catch_labels_base(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State
) ->
    Reg = first_avail(jit_regs:available_regs(Regs0)),
    Code = load_module_constant_code(
        State, StreamModule:offset(Stream0), ldr_w, Reg, catch_labels_base
    ),
    Stream1 = StreamModule:append(Stream0, Code),
    Regs1 = jit_regs:set_contents(Regs0, Reg, catch_labels_base),
    {State#state{stream = Stream1, regs = jit_regs:alloc_reg(Regs1, reg_bit(Reg))}, Reg}.

%% @private Code that loads a constant of the module to Reg. This code must be
%% appended to the stream as it is in State. Load is ldr, or ldr_w for the 32 bits
%% of an atom. Target is relative to the start of the code (see jit_constants).
load_constant_code(
    #state{stream_module = StreamModule, stream = Stream} = State, Load, Reg, Target
) ->
    load_before_code_code(State, StreamModule:offset(Stream), Load, Reg, Target).

%% @private Code that loads what the loader knows of the module (see
%% jit_constants:code_module_offset/2) to Reg. This code must be at StreamOffset.
load_module_constant_code(State, StreamOffset, Load, Reg, Constant) ->
    load_before_code_code(
        State, StreamOffset, Load, Reg, jit_constants:code_module_offset(Constant, word_size())
    ).

%% @private Target is relative to the start of the code
load_before_code_code(#state{offset = CodeOffset}, StreamOffset, Load, Reg, Target) ->
    PC = StreamOffset - CodeOffset,
    case Target - PC of
        Rel when Rel >= -1048576, Load =:= ldr ->
            jit_aarch64_asm:ldr_literal(Reg, Rel);
        Rel when Rel >= -1048576, Load =:= ldr_w ->
            jit_aarch64_asm:ldr_w_literal(Reg, Rel);
        _ ->
            %% The start of the code is on a 4 KiB page, whatever the size of
            %% the pages of the system is, so the distance in such pages is
            %% known.
            <<
                (jit_aarch64_asm:adrp(Reg, (Target bsr 12) - (PC bsr 12)))/binary,
                (jit_aarch64_asm:Load(Reg, {Reg, Target band 16#FFF}))/binary
            >>
    end.

%% @private Code that loads the C function of an imported BIF, to be appended to
%% the stream as it is in State
load_imported_bif_code(#state{constants_counts = Counts} = State, Reg, Index) ->
    load_constant_code(State, ldr, Reg, import_field_target(Counts, Index, function)).

%% @private Offset from the start of the code of a field of the slot of an imported
%% function
import_field_target(Counts, Index, Field) ->
    jit_constants:code_import_offset(Counts, word_size(), Index) +
        jit_constants:import_field_offset(Field).

%% @private Code that computes the address of a field of the slot of an imported
%% function. This code must be at StreamOffset.
import_address_code(
    #state{offset = CodeOffset, constants_counts = Counts}, StreamOffset, Reg, Index, Field
) ->
    Target = import_field_target(Counts, Index, Field),
    address_code(StreamOffset - CodeOffset, Reg, Target).

%% @private Code that computes the address of Target. It must be at PC: both are
%% relative to the start of the code.
address_code(PC, Reg, Target) ->
    case Target - PC of
        Rel when Rel >= -1048576 ->
            jit_aarch64_asm:adr(Reg, Rel);
        _ ->
            <<
                (jit_aarch64_asm:adrp(Reg, (Target bsr 12) - (PC bsr 12)))/binary,
                (jit_aarch64_asm:add(Reg, Reg, Target band 16#FFF))/binary
            >>
    end.

%% @doc Load the term of an atom of the module into a fresh register. This is hot
%% (every use of an atom that is not a default one).
-spec get_module_atom_term(state(), non_neg_integer()) -> {state(), aarch64_register()}.
get_module_atom_term(
    #state{
        stream_module = StreamModule,
        stream = Stream0,
        regs = Regs0,
        constants_counts = Counts
    } = State,
    AtomIndex
) ->
    Reg = first_avail(jit_regs:available_regs(Regs0)),
    Code = load_constant_code(
        State, ldr_w, Reg, jit_constants:code_atom_offset(Counts, word_size(), AtomIndex)
    ),
    Regs1 = jit_regs:alloc_reg(jit_regs:invalidate_reg(Regs0, Reg), reg_bit(Reg)),
    {State#state{stream = StreamModule:append(Stream0, Code), regs = Regs1}, Reg}.

%% @doc Load a literal of the module into a fresh register. It is one of its
%% constants, that is built the first time it is used and is 0 until then: this
%% is the cold arm, at the module tail, where the primitive is called. Neither
%% arm changes any other register, so what is cached in registers remains so.
%%
%% module_load_literal reads it with an acquire load; a plain one is
%% enough here. The term is published with a release store, once the literal it
%% points to is written, never to be changed nor moved. Generated code only gets
%% to the literal through the pointer it has just loaded, and the architecture
%% orders a load after the one its address depends on. A load that misses the
%% store reads 0, and the primitive takes a lock.
-spec get_module_literal(state(), non_neg_integer()) -> {state(), aarch64_register()}.
get_module_literal(
    #state{
        stream_module = StreamModule,
        stream = Stream0,
        regs = Regs0,
        constants_counts = Counts
    } = State0,
    Index
) ->
    Reg = first_avail(jit_regs:available_regs(Regs0)),
    Offset = jit_constants:code_literal_offset(Counts, word_size(), Index),
    Code = load_constant_code(State0, ldr, Reg, Offset),
    Regs1 = jit_regs:alloc_reg(jit_regs:invalidate_reg(Regs0, Reg), reg_bit(Reg)),
    {State1, StubRef} = stub_ref(
        State0#state{stream = StreamModule:append(Stream0, Code), regs = Regs1},
        {module_literal, Reg},
        fun(BSt) -> emit_module_literal_stub_body(BSt, Reg) end
    ),
    ColdRef = make_ref(),
    #state{stream = Stream2, deferred_stubs = DS} =
        State2 = jump_to_label_cond(State1, {Reg, '==', 0}, ColdRef),
    JoinOffset = StreamModule:offset(Stream2),
    ColdArm = fun(BSt) ->
        emit_module_literal_cold_arm(BSt, Index, Reg, StubRef, JoinOffset)
    end,
    {State2#state{deferred_stubs = [{ColdRef, at_site(State2, ColdArm)} | DS]}, Reg}.

%% @private The cold arm of a site: Reg = index in, literal out. Like any call,
%% the one to the stub changes lr, but the site does not know about it.
emit_module_literal_cold_arm(
    #state{stream_module = StreamModule, stream = Stream0, lr = LR} = State0,
    Index,
    Reg,
    StubRef,
    JoinOffset
) ->
    Stream1 = StreamModule:append(
        Stream0, <<(jit_aarch64_asm:mov(Reg, Index))/binary, (save_lr_code(LR))/binary>>
    ),
    #state{stream = Stream2} = State1 = bl_to_label(State0#state{stream = Stream1}, StubRef),
    Stream3 = StreamModule:append(Stream2, restore_lr_code(LR)),
    Rel = JoinOffset - StreamModule:offset(Stream3),
    State1#state{stream = StreamModule:append(Stream3, jit_aarch64_asm:b(Rel))}.

%% @private What the cold arms of a module that load to Reg share: a call to the
%% primitive that preserves every other register. All of them count as used, so
%% that call_primitive/3 saves them, except the one saved here with lr, which it
%% can use to set the arguments. lr is the address in the cold arm here, not the
%% continuation of the function.
emit_module_literal_stub_body(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State0, Reg
) ->
    Scratch =
        case Reg of
            r15 -> r14;
            _ -> r15
        end,
    Stream1 = StreamModule:append(
        Stream0, jit_aarch64_asm:stp(Scratch, ?LR_REG, {sp, -16}, '!')
    ),
    Regs1 = jit_regs:set_masks(Regs0, 0, avail_mask(State0) band (bnot reg_bit(Scratch))),
    {#state{stream = Stream2} = State1, Reg} = call_primitive(
        State0#state{stream = Stream1, regs = Regs1, lr = dead},
        ?PRIM_MODULE_LOAD_LITERAL,
        [ctx, jit_state, {free, Reg}]
    ),
    Return = <<
        (jit_aarch64_asm:ldp(Scratch, ?LR_REG, {sp}, 16))/binary,
        (jit_aarch64_asm:ret())/binary
    >>,
    State1#state{stream = StreamModule:append(Stream2, Return)}.

%% @private
-spec op_imm(state(), atom(), aarch64_register(), aarch64_register(), integer()) -> state().
op_imm(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State, Op, Reg, Reg, Val
) ->
    Result =
        try
            I = jit_aarch64_asm:Op(Reg, Reg, Val),
            {ok, StreamModule:append(Stream0, I), Regs0}
        catch
            error:{unencodable_immediate, Val} ->
                Temp = first_avail(jit_regs:available_regs(State#state.regs)),
                I1 = jit_aarch64_asm:mov(Temp, Val),
                I2 = jit_aarch64_asm:Op(Reg, Reg, Temp),
                NewStream = StreamModule:append(Stream0, <<I1/binary, I2/binary>>),
                %% Temp was reused as scratch — invalidate any cached contents.
                {ok, NewStream, jit_regs:invalidate_reg(Regs0, Temp)}
        end,
    {ok, Stream1, Regs1} = Result,
    State#state{stream = Stream1, regs = Regs1};
op_imm(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State,
    Op,
    RegA,
    RegB,
    Val
) ->
    Result =
        try
            I = jit_aarch64_asm:Op(RegA, RegB, Val),
            {ok, StreamModule:append(Stream0, I), Regs0}
        catch
            error:{unencodable_immediate, Val} ->
                MoveI = jit_aarch64_asm:mov(RegA, Val),
                AndI = jit_aarch64_asm:Op(RegA, RegB, RegA),
                NewStream = StreamModule:append(Stream0, <<MoveI/binary, AndI/binary>>),
                %% RegA was used as scratch for the immediate before the op overwrote it.
                {ok, NewStream, jit_regs:invalidate_reg(Regs0, RegA)}
        end,
    {ok, Stream1, Regs1} = Result,
    State#state{stream = Stream1, regs = Regs1}.

%%-----------------------------------------------------------------------------
%% @doc Perform bitwise AND of a register with an immediate value.
%% @end
%% @param State current backend state
%% @param Reg register to AND with value
%% @param Val immediate value to AND
%% @return Updated backend state
%%-----------------------------------------------------------------------------
%%-----------------------------------------------------------------------------
%% @doc Read two adjacent array words into two x registers with one ldp.
%%
%% The same trick as get_list_head_tail, for the consecutive fields of a tuple:
%% BEAM calls it get_two_tuple_elements. For x0-x3 the destination IS the home
%% register, so the paired load writes it directly.
%% @end
%%-----------------------------------------------------------------------------
-spec move_array_elements_pair(
    state(), aarch64_register(), non_neg_integer(), vm_register(), vm_register()
) -> state().
move_array_elements_pair(State0, Reg, Index, Dest1, Dest2) when
    not (is_integer(Index) andalso Index >= 0 andalso Index =< ?LDP_MAX_INDEX)
->
    %% ldp's offset is a scaled 7-bit signed immediate, so it only reaches
    %% index 63. Past that, two separate loads say the same thing.
    State1 = move_array_element(State0, Reg, Index, Dest1),
    State2 = free_native_register(State1, Dest1),
    State3 = move_array_element(State2, Reg, Index + 1, Dest2),
    free_native_register(State3, Dest2);
move_array_elements_pair(State0, Reg, Index, {x_reg, X1}, {x_reg, X2}) when
    is_integer(X1), is_integer(X2), X1 < ?MAX_REG, X2 < ?MAX_REG, X1 =/= X2
->
    #state{stream_module = SM, regs = Regs0} =
        State1 = pending_elide_prev(pending_elide_prev(State0, X1), X2),
    Avail0 = jit_regs:available_regs(Regs0),
    {Reg1, Avail1} = get_list_dest_reg(X1, Avail0),
    {Reg2, _Avail2} = get_list_dest_reg(X2, Avail1),
    %% The {Base, Imm} form: ldp/4 takes {Base} and is POST-INDEXED, which
    %% writes the bumped address back to the base register.
    Ldp = jit_aarch64_asm:ldp(Reg1, Reg2, {Reg, Index * ?WORD_SIZE}),
    StreamA = SM:append(State1#state.stream, Ldp),
    %% Each store is noted while it is the last instruction emitted, so
    %% pending_note_store records the right offset.
    St1 = x_store_code(Reg1, X1),
    StateB = pending_note_store(State1#state{stream = SM:append(StreamA, St1)}, X1),
    St2 = x_store_code(Reg2, X2),
    StateC = pending_note_store(StateB#state{stream = SM:append(StateB#state.stream, St2)}, X2),
    Regs1 = jit_regs:invalidate_vm_loc(StateC#state.regs, {x_reg, X1}),
    Regs2 = jit_regs:invalidate_vm_loc(Regs1, {x_reg, X2}),
    Regs3 = jit_regs:set_contents(Regs2, Reg1, {x_reg, X1}),
    Regs4 = jit_regs:set_contents(Regs3, Reg2, {x_reg, X2}),
    StateC#state{regs = Regs4}.

%%-----------------------------------------------------------------------------
%% @doc Load two consecutive array elements into two fresh registers with one
%% `ldp'.
%%
%% `ldp' needs distinct destinations, which two fresh allocations always are,
%% and reaches element 63 with its scaled 7-bit offset. A destination may alias
%% the base: that is only unpredictable for the writeback form, which this is
%% not.
%% @end
%%-----------------------------------------------------------------------------
-spec get_array_elements_pair(state(), aarch64_register(), non_neg_integer()) ->
    {state(), aarch64_register(), aarch64_register()}.
get_array_elements_pair(#state{regs = Regs0} = State0, Reg, Index) when
    is_integer(Index), Index >= 0, Index =< ?LDP_MAX_INDEX
->
    case mask_to_list(jit_regs:available_regs(Regs0)) of
        [Reg1, Reg2 | _] ->
            #state{stream_module = SM, stream = Stream0} = State0,
            I = jit_aarch64_asm:ldp(Reg1, Reg2, {Reg, Index * ?WORD_SIZE}),
            Regs1 = jit_regs:alloc_reg(jit_regs:invalidate_reg(Regs0, Reg1), reg_bit(Reg1)),
            Regs2 = jit_regs:alloc_reg(jit_regs:invalidate_reg(Regs1, Reg2), reg_bit(Reg2)),
            {State0#state{stream = SM:append(Stream0, I), regs = Regs2}, Reg1, Reg2};
        _ ->
            get_array_elements_pair_slow(State0, Reg, Index)
    end;
get_array_elements_pair(State0, Reg, Index) ->
    get_array_elements_pair_slow(State0, Reg, Index).

get_array_elements_pair_slow(State0, Reg, Index) ->
    {State1, R1} = get_array_element(State0, Reg, Index),
    {State2, R2} = get_array_element(State1, Reg, Index + 1),
    {State2, R1, R2}.

%%-----------------------------------------------------------------------------
%% @doc Store two values into consecutive array slots with a single `stp'.
%%
%% This is how a tuple or a cons cell gets built two words per instruction,
%% which is what BEAM's emit_put_tuple2 does. Either value may already be in a
%% register -- an x0-x3 home, or one the cache is holding -- in which case it is
%% stored straight from there; otherwise it is materialised into a scratch that
%% is released again once the store is out. `stp' allows the same register
%% twice, so repeated values need no special case.
%% @end
%%-----------------------------------------------------------------------------
-spec move_to_array_elements_pair(
    state(), value(), value(), aarch64_register(), non_neg_integer()
) -> state().
move_to_array_elements_pair(State0, Value1, Value2, Reg, Index) when
    is_integer(Index), Index >= 0, Index =< ?LDP_MAX_INDEX
->
    {State2, Reg1, Own1, Reg2, Own2} = store_operands(State0, Value1, Value2),
    #state{stream_module = SM, stream = Stream0} = State2,
    I = jit_aarch64_asm:stp(Reg1, Reg2, {Reg, Index * ?WORD_SIZE}),
    State3 = State2#state{stream = SM:append(Stream0, I)},
    release_operand(release_operand(State3, Reg1, Own1), Reg2, Own2);
move_to_array_elements_pair(State0, Value1, Value2, Reg, Index) ->
    %% stp reaches slot 63 with its scaled 7-bit offset; past that, two stores
    %% say the same thing.
    State1 = move_to_array_element(State0, Value1, Reg, Index),
    move_to_array_element(State1, Value2, Reg, Index + 1).

%% @private The registers to store two values from, for an stp.
store_operands(State0, {element, Reg, Index}, {element, Reg, Index1}) when
    Index1 =:= Index + 1
->
    {State1, Reg1, Reg2} = get_array_elements_pair(State0, Reg, Index),
    {State1, Reg1, owned, Reg2, owned};
store_operands(State0, Value1, Value2) ->
    {State1, Reg1, Own1} = store_operand(State0, Value1),
    {State2, Reg2, Own2} = store_operand(State1, Value2),
    {State2, Reg1, Own1, Reg2, Own2}.

store_operand(State, ?LR_REG) ->
    {State, ?LR_REG, borrowed};
store_operand(State0, {element, Base, Index}) ->
    {State1, Reg} = get_array_element(State0, Base, Index),
    {State1, Reg, owned};
store_operand(#state{regs = Regs} = State0, Value) ->
    case value_in_register(State0, Value) of
        {ok, Reg} ->
            %% A register found this way may only be *caching* the value, in
            %% which case it is still in the available pool -- and
            %% materialising the other half of the pair would then allocate
            %% straight over it. Hold it for the duration. (This is why the
            %% one-at-a-time store path can use value_in_register directly: it
            %% never keeps a register across an allocation.)
            Bit = reg_bit(Reg),
            case jit_regs:available_regs(Regs) band Bit of
                0 -> {State0, Reg, borrowed};
                _ -> {State0#state{regs = jit_regs:alloc_reg(Regs, Bit)}, Reg, reserved}
            end;
        false ->
            {State1, Reg} = move_to_native_register(State0, Value),
            {State1, Reg, owned}
    end.

release_operand(State, _Reg, borrowed) ->
    State;
release_operand(#state{regs = Regs} = State, Reg, reserved) ->
    State#state{regs = jit_regs:free_reg(Regs, reg_bit(Reg))};
release_operand(State, Reg, owned) ->
    free_native_register(State, Reg).

%%-----------------------------------------------------------------------------
%% @doc Copy `Count' consecutive words from one boxed term to another, moving a
%% register pair per `ldp'/`stp' where the offsets reach.
%%
%% This is update_record's rebuild copy. `ldp'/`stp' take a scaled 7-bit signed
%% offset, so they reach word 63; past that, and for a trailing odd word, the
%% one-at-a-time form says the same thing.
%%
%% The two scratch registers are picked straight out of the available mask and
%% not allocated, because nothing between the `ldp' and the `stp' can allocate.
%% `SrcReg' and `DestReg' are already marked used, so they cannot be picked.
%% @end
%%-----------------------------------------------------------------------------
-spec copy_array_elements(
    state(), aarch64_register(), aarch64_register(), non_neg_integer(), integer()
) -> state().
copy_array_elements(State0, SrcReg, DestReg, From, Count) ->
    copy_array_elements_run(State0, SrcReg, DestReg, From, Count).

copy_array_elements_run(State, _SrcReg, _DestReg, _Index, Count) when Count =< 0 ->
    State;
copy_array_elements_run(
    #state{stream_module = SM, stream = Stream0, regs = Regs0} = State0,
    SrcReg,
    DestReg,
    Index,
    Count
) when Count >= 2, Index >= 0, Index =< ?LDP_MAX_INDEX ->
    case mask_to_list(jit_regs:available_regs(Regs0)) of
        [Reg1, Reg2 | _] ->
            Ldp = jit_aarch64_asm:ldp(Reg1, Reg2, {SrcReg, Index * ?WORD_SIZE}),
            Stp = jit_aarch64_asm:stp(Reg1, Reg2, {DestReg, Index * ?WORD_SIZE}),
            Stream1 = SM:append(Stream0, <<Ldp/binary, Stp/binary>>),
            Regs1 = jit_regs:invalidate_reg(jit_regs:invalidate_reg(Regs0, Reg1), Reg2),
            State1 = State0#state{stream = Stream1, regs = Regs1},
            copy_array_elements_run(State1, SrcReg, DestReg, Index + 2, Count - 2);
        _ ->
            copy_array_element_single(State0, SrcReg, DestReg, Index, Count)
    end;
copy_array_elements_run(State0, SrcReg, DestReg, Index, Count) ->
    copy_array_element_single(State0, SrcReg, DestReg, Index, Count).

copy_array_element_single(State0, SrcReg, DestReg, Index, Count) ->
    {State1, Value} = get_array_element(State0, SrcReg, Index),
    State2 = move_to_array_element(State1, Value, DestReg, Index),
    State3 = free_native_register(State2, Value),
    copy_array_elements_run(State3, SrcReg, DestReg, Index + 1, Count - 1).

%%-----------------------------------------------------------------------------
%% @doc Store one register into two consecutive y slots with a single `stp'.
%%
%% Used by init_yregs, where the same NIL sits in both slots, so the two source
%% operands of the `stp' are the same register.
%% @end
%%-----------------------------------------------------------------------------
-spec move_to_vm_registers_pair(state(), aarch64_register(), vm_register(), vm_register()) ->
    state().
move_to_vm_registers_pair(
    #state{stream_module = SM, stream = Stream0, regs = Regs0} = State0,
    Reg,
    {y_reg, Y1},
    {y_reg, Y2}
) when
    is_atom(Reg),
    is_integer(Y1),
    Y2 =:= Y1 + 1,
    Y1 >= 0,
    Y1 =< ?LDP_MAX_INDEX
->
    I = jit_aarch64_asm:stp(Reg, Reg, {?E_REG, Y1 * ?WORD_SIZE}),
    Regs1 = jit_regs:invalidate_vm_loc(Regs0, {y_reg, Y1}),
    Regs2 = jit_regs:invalidate_vm_loc(Regs1, {y_reg, Y2}),
    Regs3 = jit_regs:set_contents(Regs2, Reg, {y_reg, Y2}),
    State0#state{stream = SM:append(Stream0, I), regs = Regs3};
move_to_vm_registers_pair(State0, Reg, Dest1, Dest2) ->
    %% stp's offset is a scaled 7-bit signed immediate, so it only reaches
    %% slot 63; past that two stores say the same thing.
    State1 = move_to_vm_register(State0, Reg, Dest1),
    State2 = free_native_registers(State1, [Dest1]),
    State3 = move_to_vm_register(State2, Reg, Dest2),
    free_native_registers(State3, [Dest2]).

%%-----------------------------------------------------------------------------
%% @doc Fresh register holding `Value band Mask', leaving Value's own register
%% alone.
%%
%% `and_/3' is in-place, so the frontend's "load then mask" idiom has to copy
%% the value out first. When the value lives in an x0-x3 home register that
%% copy is a whole instruction, and it also throws away the home's cached
%% contents; the three-operand form does both in one `and' and keeps the cache.
%% This is what lets BeamAsm write `and x0, x25, -8' where we wrote
%% `mov x7, x25' then `and x7, x7, -8'.
%% @end
%%-----------------------------------------------------------------------------
-spec and_to_native_register(state(), value(), integer()) -> {state(), aarch64_register()}.
and_to_native_register(#state{regs = Regs0} = State0, Value, Mask) when is_integer(Mask) ->
    case value_in_register(State0, Value) of
        {ok, SrcReg} ->
            Dest = first_avail(jit_regs:available_regs(Regs0)),
            State1 = op_imm(State0, and_, Dest, SrcReg, Mask),
            Regs1 = jit_regs:invalidate_reg(State1#state.regs, Dest),
            {State1#state{regs = jit_regs:alloc_reg(Regs1, reg_bit(Dest))}, Dest};
        false ->
            {State1, Reg} = move_to_native_register(State0, Value),
            and_(State1, {free, Reg}, Mask)
    end.

%% @private
%% The register a value can be read from without emitting anything: an x0-x3
%% home, or a register the cache says already holds it. Anything else has to be
%% materialized first.
value_in_register(_State, Reg) when ?IS_GPR(Reg) ->
    {ok, Reg};
value_in_register(_State, {x_reg, X}) when is_integer(X), X < ?X_HOME_COUNT ->
    {ok, x_home(X)};
value_in_register(#state{regs = Regs}, Value) ->
    case jit_regs:value_to_contents(Value, ?MAX_REG) of
        unknown ->
            false;
        Contents ->
            case jit_regs:find_reg_with_contents(Regs, Contents) of
                {ok, CachedReg} -> {ok, CachedReg};
                _ -> false
            end
    end.

and_(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State,
    {free, Reg},
    SrcReg
) when
    is_atom(SrcReg)
->
    I1 = jit_aarch64_asm:and_(Reg, Reg, SrcReg),
    Stream1 = StreamModule:append(Stream0, I1),
    Regs1 = jit_regs:invalidate_reg(Regs0, Reg),
    {State#state{stream = Stream1, regs = Regs1}, Reg};
and_(#state{} = State, {free, Reg}, Val) ->
    #state{regs = Regs0} = NewState = op_imm(State, and_, Reg, Reg, Val),
    Regs1 = jit_regs:invalidate_reg(Regs0, Reg),
    {NewState#state{regs = Regs1}, Reg};
and_(
    #state{regs = Regs0} = State,
    Reg,
    Val
) ->
    Avail = jit_regs:available_regs(Regs0),
    ResultReg = first_avail(Avail),
    Bit = reg_bit(ResultReg),
    NewState = op_imm(
        State#state{
            regs = jit_regs:alloc_reg(Regs0, Bit)
        },
        and_,
        ResultReg,
        Reg,
        Val
    ),
    Regs1 = jit_regs:invalidate_reg(Regs0, ResultReg),
    NewRegs = jit_regs:set_masks(
        Regs1,
        jit_regs:available_regs(NewState#state.regs),
        jit_regs:used_regs(NewState#state.regs)
    ),
    {NewState#state{regs = NewRegs}, ResultReg}.

%%-----------------------------------------------------------------------------
%% @doc Perform bitwise OR of a register with an immediate value.
%% @end
%% @param State current backend state
%% @param Reg register to OR with value
%% @param Val immediate value to OR
%% @return Updated backend state
%%-----------------------------------------------------------------------------
or_(#state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State, Reg, SrcReg) when
    is_atom(SrcReg)
->
    I1 = jit_aarch64_asm:orr(Reg, Reg, SrcReg),
    Stream1 = StreamModule:append(Stream0, I1),
    Regs1 = jit_regs:invalidate_reg(Regs0, Reg),
    State#state{stream = Stream1, regs = Regs1};
or_(#state{} = State, Reg, Val) ->
    #state{regs = Regs0} = NewState = op_imm(State, orr, Reg, Reg, Val),
    Regs1 = jit_regs:invalidate_reg(Regs0, Reg),
    NewState#state{regs = Regs1}.

%%-----------------------------------------------------------------------------
%% @doc Set bits of a native register, which is freed, and store the result to a
%% vm register. The result is computed in the home register of x0-x3 rather than
%% in the native register and copied.
%% @end
%% @param State current backend state
%% @param Reg native register, freed
%% @param Val bits to set, that an instruction can encode
%% @param Dest vm register to store to
%% @return Updated backend state
%%-----------------------------------------------------------------------------
-spec or_to_vm_register(state(), {free, aarch64_register()}, integer(), vm_register()) -> state().
or_to_vm_register(State0, {free, Reg}, Val, {x_reg, X} = Dest) when
    is_integer(X), X < ?X_HOME_COUNT
->
    State1 = move_to_vm_register(State0, {'or', Reg, Val}, Dest),
    free_native_register(State1, Reg);
or_to_vm_register(State0, {free, Reg}, Val, Dest) ->
    State1 = or_(State0, Reg, Val),
    State2 = move_to_vm_register(State1, Reg, Dest),
    free_native_register(State2, Reg).

xor_(#state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State, Reg, SrcReg) when
    is_atom(SrcReg)
->
    I1 = jit_aarch64_asm:eor(Reg, Reg, SrcReg),
    Stream1 = StreamModule:append(Stream0, I1),
    Regs1 = jit_regs:invalidate_reg(Regs0, Reg),
    State#state{stream = Stream1, regs = Regs1};
xor_(#state{} = State, Reg, Val) ->
    #state{regs = Regs0} = NewState = op_imm(State, eor, Reg, Reg, Val),
    Regs1 = jit_regs:invalidate_reg(Regs0, Reg),
    NewState#state{regs = Regs1}.

%%-----------------------------------------------------------------------------
%% @doc Add an immediate value to a register.
%% @end
%% @param State current backend state
%% @param Reg register to add to
%% @param Val immediate value to add
%% @return Updated backend state
%%-----------------------------------------------------------------------------
-spec add(state(), aarch64_register(), integer()) -> state().
add(#state{} = State, Reg, Val) ->
    #state{regs = Regs0} = NewState = op_imm(State, add, Reg, Reg, Val),
    Regs1 = jit_regs:invalidate_reg(Regs0, Reg),
    NewState#state{regs = Regs1}.

%%-----------------------------------------------------------------------------
%% @doc Subtract an immediate value from a register.
%% @end
%% @param State current backend state
%% @param Reg register to subtract from
%% @param Val immediate value to subtract
%% @return Updated backend state
%%-----------------------------------------------------------------------------
-spec sub(state(), aarch64_register(), integer() | aarch64_register()) -> state().
sub(#state{} = State, Reg, Val) when is_integer(Val) ->
    #state{regs = Regs0} = NewState = op_imm(State, sub, Reg, Reg, Val),
    Regs1 = jit_regs:invalidate_reg(Regs0, Reg),
    NewState#state{regs = Regs1};
sub(#state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State, Reg, Val) when
    is_atom(Val)
->
    I1 = jit_aarch64_asm:sub(Reg, Reg, Val),
    Stream1 = StreamModule:append(Stream0, I1),
    Regs1 = jit_regs:invalidate_reg(Regs0, Reg),
    State#state{stream = Stream1, regs = Regs1}.

%%-----------------------------------------------------------------------------
%% @doc Compute `Reg1 Op Reg2\' for two tagged terms, and set the flags so that
%% the `smallint_fused_fail\' condition is false exactly when both operands were
%% small integers and the result did not overflow.
%%
%% @details The two tests fold into one branch. TERM_INTEGER_TAG is all ones in
%% the tag field, so `Reg1 band Reg2\' has a full tag field exactly when both
%% operands do, and no other term type has one. The arithmetic runs first, on
%% the tagged first operand and the untagged second, which keeps the result
%% correctly tagged and makes signed overflow of the tagged operation coincide
%% with leaving the small-integer range. `ccmp\' then compares the folded tag
%% only when the overflow flag is clear, and forces a mismatch otherwise.
%%
%% Reg1 and Reg2 are only read, so they may be the same register (`B + B\'), and
%% the caller can still re-read the originals on the cold path.
%% @end
%% @param State current backend state
%% @param Op `+\' or `-\'
%% @param Reg1 first operand, tagged
%% @param Reg2 second operand, tagged
%% @return the new state and the register holding the tagged result
%%-----------------------------------------------------------------------------
-spec addsub_smallint_fused(state(), '+' | '-', aarch64_register(), aarch64_register()) ->
    {state(), aarch64_register()}.
addsub_smallint_fused(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State, Op, Reg1, Reg2
) ->
    Available0 = jit_regs:available_regs(Regs0),
    ResultReg = first_avail(Available0),
    Tmp = first_avail(Available0 band bnot reg_bit(ResultReg)),
    I0 = jit_aarch64_asm:and_(Tmp, Reg2, bnot ?TERM_IMMED_TAG_MASK),
    I1 =
        case Op of
            '+' -> jit_aarch64_asm:adds(ResultReg, Reg1, Tmp);
            '-' -> jit_aarch64_asm:subs(ResultReg, Reg1, Tmp)
        end,
    I2 = jit_aarch64_asm:and_(Tmp, Reg1, Reg2),
    I3 = jit_aarch64_asm:and_(Tmp, Tmp, ?TERM_IMMED_TAG_MASK),
    I4 = jit_aarch64_asm:ccmp(Tmp, ?TERM_INTEGER_TAG, 0, vc),
    Code = <<I0/binary, I1/binary, I2/binary, I3/binary, I4/binary>>,
    Regs1 = jit_regs:invalidate_reg(jit_regs:invalidate_reg(Regs0, Tmp), ResultReg),
    Regs2 = jit_regs:alloc_reg(Regs1, reg_bit(ResultReg)),
    {State#state{stream = StreamModule:append(Stream0, Code), regs = Regs2}, ResultReg}.

%%-----------------------------------------------------------------------------
%% @doc Add Val to Reg in place, setting condition flags (V on signed
%% overflow), testable with the `overflow_set' if-condition.
%% @end
%%-----------------------------------------------------------------------------
-spec add_overflow(state(), aarch64_register(), aarch64_register() | 0..4095) -> state().
add_overflow(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State, Reg, Val
) when is_atom(Val) ->
    I1 = jit_aarch64_asm:adds(Reg, Reg, Val),
    Stream1 = StreamModule:append(Stream0, I1),
    Regs1 = jit_regs:invalidate_reg(Regs0, Reg),
    State#state{stream = Stream1, regs = Regs1};
add_overflow(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State, Reg, Val
) when is_integer(Val), Val >= 0, Val =< 4095 ->
    I1 = jit_aarch64_asm:adds(Reg, Reg, Val),
    Stream1 = StreamModule:append(Stream0, I1),
    Regs1 = jit_regs:invalidate_reg(Regs0, Reg),
    State#state{stream = Stream1, regs = Regs1}.

%%-----------------------------------------------------------------------------
%% @doc Subtract Val from Reg in place, setting condition flags. See
%% add_overflow/3.
%% @end
%%-----------------------------------------------------------------------------
-spec sub_overflow(state(), aarch64_register(), aarch64_register() | 0..4095) -> state().
sub_overflow(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State, Reg, Val
) when is_atom(Val) ->
    I1 = jit_aarch64_asm:subs(Reg, Reg, Val),
    Stream1 = StreamModule:append(Stream0, I1),
    Regs1 = jit_regs:invalidate_reg(Regs0, Reg),
    State#state{stream = Stream1, regs = Regs1};
sub_overflow(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State, Reg, Val
) when is_integer(Val), Val >= 0, Val =< 4095 ->
    I1 = jit_aarch64_asm:subs(Reg, Reg, Val),
    Stream1 = StreamModule:append(Stream0, I1),
    Regs1 = jit_regs:invalidate_reg(Regs0, Reg),
    State#state{stream = Stream1, regs = Regs1}.

%%-----------------------------------------------------------------------------
%% @doc Multiply two tagged small integers Reg and Val, leaving the product
%% shifted into the value field of Reg but WITHOUT the small-integer tag (low
%% bits zero); the caller re-tags on the no-overflow path. Condition flags are
%% set so the `mul_overflow_set' if-condition is true iff the result does NOT
%% fit in a small integer (and the bignum fallback must run).
%%
%% Both operands are (v << 4) | TERM_INTEGER_TAG. We untag both (arithmetic
%% shift right by 4), compute the low 64 bits (mul) and high 64 bits (smulh) of
%% the signed product, shift the low word back into the value field (Reg =
%% lo << 4), then test that it fits: the high word must equal the sign-extension
%% of the low word beyond the small-integer value range (asr by 59 on a 64-bit
%% build, i.e. SMALL value bits - 1). The final cmp sets Z=1 when it fits; the
%% shift happens before the cmp so it does not clobber the flags.
%% @end
%%-----------------------------------------------------------------------------
-spec mul_overflow(state(), aarch64_register(), aarch64_register()) -> state().
mul_overflow(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State,
    Reg,
    Val
) when is_atom(Val) ->
    %% Scratch registers for a, b/lo, hi, sign. first_avail does not consume
    %% Reg/Val (they are marked used), so these are distinct.
    Avail = jit_regs:available_regs(Regs0),
    A = first_avail(Avail),
    Avail1 = Avail band (bnot reg_bit(A)),
    Lo = first_avail(Avail1),
    Avail2 = Avail1 band (bnot reg_bit(Lo)),
    Hi = first_avail(Avail2),
    Avail3 = Avail2 band (bnot reg_bit(Hi)),
    Sign = first_avail(Avail3),
    Code = <<
        %% a = Reg >> 4 ; b = Val >> 4 (Lo temporarily holds b)
        (jit_aarch64_asm:asr(A, Reg, 4))/binary,
        (jit_aarch64_asm:asr(Lo, Val, 4))/binary,
        %% hi = smulh(a, b) ; lo = a * b
        (jit_aarch64_asm:smulh(Hi, A, Lo))/binary,
        (jit_aarch64_asm:mul(Lo, A, Lo))/binary,
        %% shift low word into the value field: Reg = lo << 4 (tag added later)
        (jit_aarch64_asm:lsl(Reg, Lo, 4))/binary,
        %% fits-in-small test: sign = asr(lo, 59); cmp hi, sign (Z=1 iff fits)
        (jit_aarch64_asm:asr(Sign, Lo, 59))/binary,
        (jit_aarch64_asm:cmp(Hi, Sign))/binary
    >>,
    Stream1 = StreamModule:append(Stream0, Code),
    Regs1 = jit_regs:invalidate_reg(Regs0, Reg),
    State#state{stream = Stream1, regs = Regs1}.

%%-----------------------------------------------------------------------------
%% @doc Multiply a register by a constant value. Uses optimized instruction
%% sequences for common multipliers (powers of 2, small values).
%% @end
%% @param State current backend state
%% @param Reg register to multiply
%% @param Val multiplier (an integer constant or a register)
%% @return Updated backend state
%%-----------------------------------------------------------------------------
-spec mul(state(), aarch64_register(), integer() | aarch64_register()) -> state().
mul(State, _Reg, 1) ->
    State;
mul(State, Reg, 2) ->
    shift_left(State, Reg, 1);
mul(#state{regs = Regs0} = State, Reg, 3) ->
    Avail = jit_regs:available_regs(Regs0),
    Temp = first_avail(Avail),
    I1 = jit_aarch64_asm:lsl(Temp, Reg, 1),
    I2 = jit_aarch64_asm:add(Reg, Temp, Reg),
    Stream1 = (State#state.stream_module):append(State#state.stream, <<I1/binary, I2/binary>>),
    Regs1 = jit_regs:invalidate_reg(jit_regs:invalidate_reg(Regs0, Temp), Reg),
    State#state{stream = Stream1, regs = Regs1};
mul(State, Reg, 4) ->
    shift_left(State, Reg, 2);
mul(#state{regs = Regs0} = State, Reg, 5) ->
    Avail = jit_regs:available_regs(Regs0),
    Temp = first_avail(Avail),
    I1 = jit_aarch64_asm:lsl(Temp, Reg, 2),
    I2 = jit_aarch64_asm:add(Reg, Temp, Reg),
    Stream1 = (State#state.stream_module):append(State#state.stream, <<I1/binary, I2/binary>>),
    Regs1 = jit_regs:invalidate_reg(jit_regs:invalidate_reg(Regs0, Temp), Reg),
    State#state{stream = Stream1, regs = Regs1};
mul(State0, Reg, 6) ->
    State1 = mul(State0, Reg, 3),
    mul(State1, Reg, 2);
mul(#state{regs = Regs0} = State, Reg, 7) ->
    Avail = jit_regs:available_regs(Regs0),
    Temp = first_avail(Avail),
    I1 = jit_aarch64_asm:lsl(Temp, Reg, 3),
    I2 = jit_aarch64_asm:sub(Reg, Temp, Reg),
    Stream1 = (State#state.stream_module):append(State#state.stream, <<I1/binary, I2/binary>>),
    Regs1 = jit_regs:invalidate_reg(jit_regs:invalidate_reg(Regs0, Temp), Reg),
    State#state{stream = Stream1, regs = Regs1};
mul(State, Reg, 8) ->
    shift_left(State, Reg, 3);
mul(#state{regs = Regs0} = State, Reg, 9) ->
    Avail = jit_regs:available_regs(Regs0),
    Temp = first_avail(Avail),
    I1 = jit_aarch64_asm:lsl(Temp, Reg, 3),
    I2 = jit_aarch64_asm:add(Reg, Temp, Reg),
    Stream1 = (State#state.stream_module):append(State#state.stream, <<I1/binary, I2/binary>>),
    Regs1 = jit_regs:invalidate_reg(jit_regs:invalidate_reg(Regs0, Temp), Reg),
    State#state{stream = Stream1, regs = Regs1};
mul(State0, Reg, 10) ->
    State1 = mul(State0, Reg, 5),
    mul(State1, Reg, 2);
mul(#state{regs = Regs0} = State, Reg, 15) ->
    Avail = jit_regs:available_regs(Regs0),
    Temp = first_avail(Avail),
    I1 = jit_aarch64_asm:lsl(Temp, Reg, 4),
    I2 = jit_aarch64_asm:sub(Reg, Temp, Reg),
    Stream1 = (State#state.stream_module):append(State#state.stream, <<I1/binary, I2/binary>>),
    Regs1 = jit_regs:invalidate_reg(jit_regs:invalidate_reg(Regs0, Temp), Reg),
    State#state{stream = Stream1, regs = Regs1};
mul(State, Reg, 16) ->
    shift_left(State, Reg, 4);
mul(State, Reg, 32) ->
    shift_left(State, Reg, 5);
mul(State, Reg, 64) ->
    shift_left(State, Reg, 6);
mul(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} =
        State,
    Reg,
    Val
) when is_integer(Val) ->
    Avail = jit_regs:available_regs(Regs0),
    Temp = first_avail(Avail),
    I1 = jit_aarch64_asm:mov(Temp, Val),
    I2 = jit_aarch64_asm:mul(Reg, Reg, Temp),
    Stream1 = StreamModule:append(Stream0, <<I1/binary, I2/binary>>),
    Regs1 = jit_regs:invalidate_reg(jit_regs:invalidate_reg(Regs0, Temp), Reg),
    State#state{stream = Stream1, regs = Regs1};
mul(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State, DestReg, SrcReg
) when is_atom(SrcReg) ->
    I1 = jit_aarch64_asm:mul(DestReg, DestReg, SrcReg),
    Stream1 = StreamModule:append(Stream0, I1),
    Regs1 = jit_regs:invalidate_reg(Regs0, DestReg),
    State#state{stream = Stream1, regs = Regs1}.

-spec div_(state(), aarch64_register(), aarch64_register()) -> {state(), aarch64_register()}.
div_(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State,
    DividendReg,
    DivisorReg
) ->
    I1 = jit_aarch64_asm:sdiv(DividendReg, DividendReg, DivisorReg),
    Stream1 = StreamModule:append(Stream0, I1),
    Regs1 = jit_regs:invalidate_reg(Regs0, DividendReg),
    {State#state{stream = Stream1, regs = Regs1}, DividendReg}.

-spec rem_(state(), aarch64_register(), aarch64_register()) -> {state(), aarch64_register()}.
rem_(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} =
        State,
    DividendReg,
    DivisorReg
) ->
    Avail = jit_regs:available_regs(Regs0),
    %% rem = dividend - (dividend / divisor) * divisor
    %% Use msub: Rd = Ra - (Rn * Rm)
    %% First sdiv into a temp, then msub
    TempReg = first_avail(Avail band (bnot reg_bit(DividendReg)) band (bnot reg_bit(DivisorReg))),
    I1 = jit_aarch64_asm:sdiv(TempReg, DividendReg, DivisorReg),
    I2 = jit_aarch64_asm:msub(DividendReg, TempReg, DivisorReg, DividendReg),
    Stream1 = StreamModule:append(Stream0, <<I1/binary, I2/binary>>),
    Regs1 = jit_regs:invalidate_reg(jit_regs:invalidate_reg(Regs0, TempReg), DividendReg),
    {State#state{stream = Stream1, regs = Regs1}, DividendReg}.

%% aarch64 always supports native sdiv.
-spec supports_div(state()) -> boolean().
supports_div(_State) -> true.

%% aarch64 has a hardware FPU, so it can inline double-precision fadd/fsub/fmul/
%% fdiv. The single-precision (FLOAT32) variant stores 4-byte floats in the fp
%% register array and is not handled inline here, so it falls back to the C
%% primitive.
-spec supports_fp(state()) -> boolean().
supports_fp(#state{variant = Variant}) ->
    Variant band ?JIT_VARIANT_FLOAT32 =:= 0.

%% Inline a double-precision binary float op fr[F3] = fr[F1] <op> fr[F2], and
%% return a register that is 0 iff the result is non-finite (so the caller can
%% raise badarith with the same test used for the C primitive's boolean result).
-spec float_op(state(), non_neg_integer(), non_neg_integer(), non_neg_integer(), non_neg_integer()) ->
    {state(), aarch64_register()}.
float_op(
    #state{
        stream_module = StreamModule,
        stream = Stream0,
        regs = Regs0
    } = State0,
    Primitive,
    F1,
    F2,
    F3
) ->
    Avail0 = jit_regs:available_regs(Regs0),
    Op =
        case Primitive of
            ?PRIM_FADD -> fun jit_aarch64_asm:fadd/3;
            ?PRIM_FSUB -> fun jit_aarch64_asm:fsub/3;
            ?PRIM_FMUL -> fun jit_aarch64_asm:fmul/3;
            ?PRIM_FDIV -> fun jit_aarch64_asm:fdiv/3
        end,
    CheckReg = first_avail(Avail0),
    Temp = first_avail(Avail0 band (bnot reg_bit(CheckReg))),
    %% Load the fp register array pointer (jit_state->fr), compute the operation in
    %% d0, store it back to fr[F3], then test the result's exponent bits: a
    %% value is non-finite (inf/nan) iff all exponent bits are set. cset turns
    %% that into the clean 0/1 boolean the caller's badarith test expects.
    I1 = jit_aarch64_asm:ldr(Temp, ?FP_REGS),
    I2 = jit_aarch64_asm:ldr_d(d0, {Temp, ?FP_REG_OFFSET(State0, F1)}),
    I3 = jit_aarch64_asm:ldr_d(d1, {Temp, ?FP_REG_OFFSET(State0, F2)}),
    I4 = Op(d0, d0, d1),
    I5 = jit_aarch64_asm:str_d(d0, {Temp, ?FP_REG_OFFSET(State0, F3)}),
    I6 = jit_aarch64_asm:fmov(CheckReg, d0),
    I7 = jit_aarch64_asm:movz(Temp, 16#7FF0, 48),
    I8 = jit_aarch64_asm:and_(CheckReg, CheckReg, Temp),
    I9 = jit_aarch64_asm:cmp(CheckReg, Temp),
    I10 = jit_aarch64_asm:cset(CheckReg, ne),
    Code =
        <<I1/binary, I2/binary, I3/binary, I4/binary, I5/binary, I6/binary, I7/binary, I8/binary,
            I9/binary, I10/binary>>,
    Stream1 = StreamModule:append(Stream0, Code),
    CheckBit = reg_bit(CheckReg),
    Regs1 = jit_regs:invalidate_reg(jit_regs:invalidate_reg(Regs0, Temp), CheckReg),
    {
        State0#state{stream = Stream1, regs = jit_regs:alloc_reg(Regs1, CheckBit)},
        CheckReg
    }.

%% Convert an untagged signed integer (already in IntReg, i.e. the small-int
%% term shifted right past its tag) to a double and store it in fr[FPRegIndex].
%% Used by the inline fconv fast path; integer-to-double can never be
%% non-finite, so there is nothing to check and no register is returned.
-spec float_conv_int(state(), aarch64_register(), non_neg_integer()) -> state().
float_conv_int(
    #state{
        stream_module = StreamModule,
        stream = Stream0,
        regs = Regs0
    } = State0,
    IntReg,
    FPRegIndex
) ->
    Avail0 = jit_regs:available_regs(Regs0),
    Temp = first_avail(Avail0),
    I1 = jit_aarch64_asm:ldr(Temp, ?FP_REGS),
    I2 = jit_aarch64_asm:scvtf(d0, IntReg),
    I3 = jit_aarch64_asm:str_d(d0, {Temp, ?FP_REG_OFFSET(State0, FPRegIndex)}),
    Code = <<I1/binary, I2/binary, I3/binary>>,
    Stream1 = StreamModule:append(Stream0, Code),
    Regs1 = jit_regs:invalidate_reg(Regs0, Temp),
    State0#state{stream = Stream1, regs = Regs1}.

%% Unbox a boxed float term (in BoxedReg) and store its double value into
%% fr[FPRegIndex]. The double lives just past the boxed header word, i.e. at
%% offset one word from the untagged boxed pointer. BoxedReg is clobbered by
%% the in-place untag, so it must be passed as {free, Reg}: it is invalidated
%% (any cached vm-register association would be stale) and returned to the
%% pool.
-spec float_conv_float(state(), {free, aarch64_register()}, non_neg_integer()) -> state().
float_conv_float(
    #state{
        stream_module = StreamModule,
        stream = Stream0,
        regs = Regs0
    } = State0,
    {free, BoxedReg},
    FPRegIndex
) ->
    Avail0 = jit_regs:available_regs(Regs0),
    Temp = first_avail(Avail0 band (bnot reg_bit(BoxedReg))),
    %% Clear the 2 primary (boxed) tag bits to get the boxed pointer, load the
    %% double from boxed_ptr[1], load fr base, store to fr[FPRegIndex].
    I1 = jit_aarch64_asm:and_(BoxedReg, BoxedReg, bnot ?TERM_PRIMARY_MASK),
    I2 = jit_aarch64_asm:ldr_d(d0, {BoxedReg, ?WORD_SIZE}),
    I3 = jit_aarch64_asm:ldr(Temp, ?FP_REGS),
    I4 = jit_aarch64_asm:str_d(d0, {Temp, ?FP_REG_OFFSET(State0, FPRegIndex)}),
    Code = <<I1/binary, I2/binary, I3/binary, I4/binary>>,
    Stream1 = StreamModule:append(Stream0, Code),
    Regs1 = jit_regs:invalidate_reg(Regs0, Temp),
    Regs2 = jit_regs:invalidate_reg(Regs1, BoxedReg),
    Regs3 = jit_regs:free_reg(Regs2, reg_bit(BoxedReg)),
    State0#state{stream = Stream1, regs = Regs3}.

%% Store a compile-time float constant directly into fr[FPRegIndex] as its
%% IEEE-754 double bits, avoiding any literal-table access at runtime. Only
%% called when supports_fp/1 returns true, i.e. the double-precision variant.
-spec move_float_to_fp_reg(state(), float(), non_neg_integer()) -> state().
move_float_to_fp_reg(
    #state{
        stream_module = StreamModule,
        stream = Stream0,
        regs = Regs0
    } = State0,
    Float,
    FPRegIndex
) ->
    <<Bits:64/unsigned-little>> = <<Float:64/float-little>>,
    Avail0 = jit_regs:available_regs(Regs0),
    BitsReg = first_avail(Avail0),
    BaseReg = first_avail(Avail0 band (bnot reg_bit(BitsReg))),
    I1 = jit_aarch64_asm:mov(BitsReg, Bits),
    I2 = jit_aarch64_asm:ldr(BaseReg, ?FP_REGS),
    I3 = jit_aarch64_asm:str(BitsReg, {BaseReg, ?FP_REG_OFFSET(State0, FPRegIndex)}),
    Code = <<I1/binary, I2/binary, I3/binary>>,
    Stream1 = StreamModule:append(Stream0, Code),
    Regs1 = jit_regs:invalidate_reg(jit_regs:invalidate_reg(Regs0, BitsReg), BaseReg),
    State0#state{stream = Stream1, regs = Regs1}.

%%-----------------------------------------------------------------------------
%% Deferred x-register store elision (jit_liveness pass B).
%%
%% Every store to ctx->x[N] is recorded as "pending". When a NEW store to
%% the same slot is emitted at the same conditional depth and nothing in
%% between could have observed the slot in memory, the earlier str is
%% rewritten to a nop: all intermediate consumers provably took the value
%% from the register cache. Observation points conservatively drop
%% pendings: memory reads of the slot, any call (callees read ctx->x),
%% labels (unknown predecessors), backward jumps, and branches to labels
%% whose live-in mask (from jit_liveness) contains the register.
%% Conditional bodies (if_block) only elide stores made at their own depth.
%%-----------------------------------------------------------------------------
-spec set_live_masks(
    state(), {#{non_neg_integer() => non_neg_integer()}, #{non_neg_integer() => true}}
) -> state().
set_live_masks(State, {Masks, CallTargets}) ->
    State#state{live_masks = Masks, call_targets = CallTargets}.

%% This backend opens call_only blocks with loop-header register residency
%% (site-specific reconciliation); jit.erl must not share whole op_call_last
%% blocks across sites (see OP_CALL_LAST's HotCapable).
-spec supports_loop_residency() -> boolean().
supports_loop_residency() -> true.

%% aarch64 stores are always one 4-byte instruction.
-include("jit_backend_pending_impl.hrl").

%% The store is the last emitted 4-byte instruction, so it started 4 bytes
%% before the current offset. x registers that have a home are not stored.
pending_note_store(State, X) when X < ?X_HOME_COUNT ->
    State;
pending_note_store(#state{stream_module = SM, stream = St} = State, X) ->
    pending_note_store(State, X, SM:offset(St) - 4).

pending_nop_bytes(4) ->
    jit_aarch64_asm:nop().

%% Load the fp register array pointer (jit_state->fr) into a freshly allocated
%% register and return it, so the caller can test it for NULL and only call
%% the ensure_fpregs primitive (the malloc) when it has not been allocated yet.
-spec read_fp_regs_ptr(state()) -> {state(), aarch64_register()}.
read_fp_regs_ptr(
    #state{
        stream_module = StreamModule,
        stream = Stream0,
        regs = Regs0
    } = State
) ->
    Available = jit_regs:available_regs(Regs0),
    Reg = first_avail(Available),
    Bit = reg_bit(Reg),
    I1 = jit_aarch64_asm:ldr(Reg, ?FP_REGS),
    Stream1 = StreamModule:append(Stream0, I1),
    Regs1 = jit_regs:invalidate_reg(Regs0, Reg),
    {
        State#state{stream = Stream1, regs = jit_regs:alloc_reg(Regs1, Bit)},
        Reg
    }.

%% First half of a dense select_val jump table: IP0 = Src - MinTagged; when
%% (unsigned) above Bound the next (4-byte) instruction runs — the caller
%% emits the branch to the default label there — otherwise it is skipped
%% and execution continues at jump_table_dispatch.
-spec jump_table_range_check(state(), aarch64_register(), non_neg_integer(), 0..4095) -> state().
jump_table_range_check(
    #state{stream_module = StreamModule} = State0, SrcReg, MinTagged, Bound
) ->
    State1 = op_imm(State0, sub, ?IP0_REG, SrcReg, MinTagged),
    I2 = jit_aarch64_asm:cmp(?IP0_REG, Bound),
    I3 = jit_aarch64_asm:bcc(ls, 8),
    State1#state{stream = StreamModule:append(State1#state.stream, <<I2/binary, I3/binary>>)}.

%% Second half: computed branch into the table of 4-byte b instructions the
%% caller emits right after this. IP0 holds the tagged difference (a small
%% int delta is value * 16); each table slot is 4 bytes, so the byte offset
%% is IP0 >> 2.
-spec jump_table_dispatch(state()) -> state().
jump_table_dispatch(#state{stream_module = StreamModule, stream = Stream0} = State0) ->
    I1 = jit_aarch64_asm:lsr(?IP0_REG, ?IP0_REG, 2),
    I2 = jit_aarch64_asm:adr(r17, 12),
    I3 = jit_aarch64_asm:add(r17, r17, ?IP0_REG),
    I4 = jit_aarch64_asm:br(r17),
    State0#state{
        stream = StreamModule:append(Stream0, <<I1/binary, I2/binary, I3/binary, I4/binary>>)
    }.

%% In-place variable shifts (amount in a register, callers bound-check it:
%% the hardware takes the amount mod 64).
-spec shift_right_arith_reg(state(), aarch64_register(), aarch64_register()) -> state().
shift_right_arith_reg(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State, Reg, ShiftReg
) ->
    I1 = jit_aarch64_asm:asrv(Reg, Reg, ShiftReg),
    Regs1 = jit_regs:invalidate_reg(Regs0, Reg),
    State#state{stream = StreamModule:append(Stream0, I1), regs = Regs1}.

-spec shift_left_reg(state(), aarch64_register(), aarch64_register()) -> state().
shift_left_reg(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State, Reg, ShiftReg
) ->
    I1 = jit_aarch64_asm:lslv(Reg, Reg, ShiftReg),
    Regs1 = jit_regs:invalidate_reg(Regs0, Reg),
    State#state{stream = StreamModule:append(Stream0, I1), regs = Regs1}.

%% Bump-allocate NWords terms from the context heap, returning a freshly
%% allocated register holding the pointer to the first allocated word. The
%% space is already reserved by the preceding test_heap/allocate (BEAM
%% bytecode guarantees it), so this is memory_heap_alloc inlined: no bounds
%% check, just a heap_ptr load/add/store.
-spec heap_bump_alloc(state(), pos_integer()) -> {state(), aarch64_register()}.
heap_bump_alloc(
    #state{
        stream_module = StreamModule,
        stream = Stream0,
        regs = Regs0
    } = State,
    NWords
) ->
    Available = jit_regs:available_regs(Regs0),
    Reg = first_avail(Available),
    %% hp is pinned: return the old value and bump the register directly.
    I1 = jit_aarch64_asm:mov(Reg, ?HP_REG),
    I2 = jit_aarch64_asm:add(?HP_REG, ?HP_REG, NWords * ?WORD_SIZE),
    Stream1 = StreamModule:append(Stream0, <<I1/binary, I2/binary>>),
    Regs1 = jit_regs:invalidate_reg(Regs0, Reg),
    {
        State#state{stream = Stream1, regs = jit_regs:alloc_reg(Regs1, reg_bit(Reg))},
        Reg
    }.

%%-----------------------------------------------------------------------------
%% @doc Largest number of words of a term that build_term/4 can build.
%% @end
%%-----------------------------------------------------------------------------
-spec build_term_max_words() -> pos_integer().
build_term_max_words() -> ?BUILD_TERM_MAX_WORDS.

%%-----------------------------------------------------------------------------
%% @doc Build a term in the space that a test_heap or an allocate reserved, and
%% store it to a vm register.
%%
%% The first store advances the heap pointer by the size of the term, so there
%% is no pointer to the term to compute first, nor to keep in a register: the
%% other words are stored below the heap pointer, and the term is the heap
%% pointer minus a constant that includes the tag.
%%
%% From the first store to the last one, the words that are not written yet are
%% below the heap pointer, and the address of the others depends on it. Nothing
%% can call C there: a primitive could allocate, and would see a term that is
%% not complete. This is why this function gets all the words at once, and only
%% accepts the ones that it can load without a call (see term_word()). The caller
%% loads the others, such as literals, to native registers before.
%%
%% The native registers of Words are not freed.
%% @end
%% @param State current backend state
%% @param Words words of the term, from the first one: header and elements, or
%% tail and head
%% @param Tag primary tag of the term
%% @param Dest vm register to store the term to
%% @return Updated backend state
%%-----------------------------------------------------------------------------
-spec build_term(state(), [term_word()], pos_integer(), vm_register()) -> state().
build_term(State0, Words, Tag, Dest) ->
    Count = length(Words),
    true = Count > 0 andalso Count =< ?BUILD_TERM_MAX_WORDS,
    true = lists:all(fun is_term_word/1, Words),
    Size = Count * ?WORD_SIZE,
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} =
        State1 = build_term_words(State0, Words, 0, Size),
    Reg =
        case Dest of
            {x_reg, X} when is_integer(X), X < ?X_HOME_COUNT -> x_home(X);
            _ -> first_avail(jit_regs:available_regs(Regs0))
        end,
    I = jit_aarch64_asm:sub(Reg, ?HP_REG, Size - Tag),
    State2 = State1#state{
        stream = StreamModule:append(Stream0, I),
        regs = jit_regs:invalidate_reg(Regs0, Reg)
    },
    move_to_vm_register(State2, Reg, Dest).

%% @private
is_term_word(Value) when is_integer(Value) -> true;
is_term_word(Reg) when ?IS_GPR(Reg) -> true;
is_term_word({ptr, Reg}) when ?IS_GPR(Reg) -> true;
is_term_word({x_reg, X}) when is_integer(X), X < ?MAX_REG -> true;
is_term_word({y_reg, Y}) when is_integer(Y) -> true;
is_term_word({element, Reg, Index}) when ?IS_GPR(Reg), is_integer(Index) -> true;
is_term_word(_) -> false.

%% @private Offset is the one of the next word to store in a term of Size bytes.
build_term_words(State, [], _Offset, _Size) ->
    State;
build_term_words(State0, [Word], Offset, Size) ->
    {State1, Reg, Own} = store_operand(State0, Word),
    I =
        case Offset of
            0 -> jit_aarch64_asm:str(Reg, {?HP_REG}, Size);
            _ -> jit_aarch64_asm:stur(Reg, {?HP_REG, Offset - Size})
        end,
    #state{stream_module = StreamModule, stream = Stream0} = State1,
    release_operand(State1#state{stream = StreamModule:append(Stream0, I)}, Reg, Own);
build_term_words(State0, [Word1, Word2 | Tail], Offset, Size) ->
    {State1, Reg1, Own1, Reg2, Own2} = store_operands(State0, Word1, Word2),
    I =
        case Offset of
            0 -> jit_aarch64_asm:stp(Reg1, Reg2, {?HP_REG}, Size);
            _ -> jit_aarch64_asm:stp(Reg1, Reg2, {?HP_REG, Offset - Size})
        end,
    #state{stream_module = StreamModule, stream = Stream0} = State1,
    State2 = State1#state{stream = StreamModule:append(Stream0, I)},
    State3 = release_operand(release_operand(State2, Reg1, Own1), Reg2, Own2),
    build_term_words(State3, Tail, Offset + 2 * ?WORD_SIZE, Size).

%%-----------------------------------------------------------------------------
%% @doc Box fp register F into a term, inline. The compiler only emits
%% fmove-to-register after a test_heap that reserved the float's two words, so
%% this is a bump allocation plus two stores -- the same shape as put_list --
%% instead of a call to PRIM_TERM_FROM_FLOAT.
%% @end
%%-----------------------------------------------------------------------------
-spec term_from_float_inline(state(), non_neg_integer()) -> {state(), aarch64_register()}.
term_from_float_inline(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State0,
    FPRegIndex
) ->
    Available = jit_regs:available_regs(Regs0),
    Reg = first_avail(Available),
    Temp = first_avail(Available band (bnot reg_bit(Reg))),
    %% Boxed float header: ((FLOAT_SIZE - 1) bsl 6) bor TERM_BOXED_FLOAT.
    FloatHeader = (1 bsl 6) bor 16#18,
    I1 = jit_aarch64_asm:mov(Reg, ?HP_REG),
    I2 = jit_aarch64_asm:mov(Temp, FloatHeader),
    I3 = jit_aarch64_asm:str(Temp, {Reg, 0}),
    %% The double is moved as raw bits: the fp bank holds it already boxed-ready.
    I4 = jit_aarch64_asm:ldr(Temp, ?FP_REGS),
    I5 = jit_aarch64_asm:ldr(Temp, {Temp, ?FP_REG_OFFSET(State0, FPRegIndex)}),
    I6 = jit_aarch64_asm:str(Temp, {Reg, ?WORD_SIZE}),
    I7 = jit_aarch64_asm:add(?HP_REG, ?HP_REG, 2 * ?WORD_SIZE),
    %% TERM_PRIMARY_BOXED
    I8 = jit_aarch64_asm:orr(Reg, Reg, 2),
    Code =
        <<I1/binary, I2/binary, I3/binary, I4/binary, I5/binary, I6/binary, I7/binary, I8/binary>>,
    Stream1 = StreamModule:append(Stream0, Code),
    Regs1 = jit_regs:invalidate_reg(jit_regs:invalidate_reg(Regs0, Reg), Temp),
    {
        State0#state{stream = Stream1, regs = jit_regs:alloc_reg(Regs1, reg_bit(Reg))},
        Reg
    }.

%% Available heap memory in bytes (ctx->e - ctx->heap.heap_ptr), in a freshly
%% allocated register, for inline allocate/test_heap room checks.
-spec read_avail_heap_memory(state()) -> {state(), aarch64_register()}.
read_avail_heap_memory(
    #state{
        stream_module = StreamModule,
        stream = Stream0,
        regs = Regs0
    } = State
) ->
    Available = jit_regs:available_regs(Regs0),
    Reg = first_avail(Available),
    %% e and hp are pinned: single subtraction, no loads.
    I1 = jit_aarch64_asm:sub(Reg, ?E_REG, ?HP_REG),
    Stream1 = StreamModule:append(Stream0, I1),
    Regs1 = jit_regs:invalidate_reg(Regs0, Reg),
    {
        State#state{stream = Stream1, regs = jit_regs:alloc_reg(Regs1, reg_bit(Reg))},
        Reg
    }.

%% Push a stack frame, the fast path of the allocate opcode once the room
%% check passed: e -= (StackNeed + 1) words; e[StackNeed] = lr. The 64-bit
%% continuation occupies a single stack slot.
-spec allocate_frame_fast(state(), non_neg_integer()) -> state().
allocate_frame_fast(#state{stream_module = StreamModule, stream = Stream0} = State, StackNeed) ->
    I1 = jit_aarch64_asm:sub(?E_REG, ?E_REG, (StackNeed + 1) * ?WORD_SIZE),
    I2 = jit_aarch64_asm:str(?LR_REG, {?E_REG, StackNeed * ?WORD_SIZE}),
    Stream1 = StreamModule:append(Stream0, <<I1/binary, I2/binary>>),
    set_frame_state(State#state{stream = Stream1}, framed).

%% Same as allocate_frame_fast/2, without lr: store_y_registers/3 stores it, with a
%% y register.
-spec push_frame(state(), non_neg_integer()) -> state().
push_frame(#state{stream_module = StreamModule, stream = Stream0} = State, StackNeed) ->
    I = jit_aarch64_asm:sub(?E_REG, ?E_REG, (StackNeed + 1) * ?WORD_SIZE),
    set_frame_state(State#state{stream = StreamModule:append(Stream0, I)}, framed).

%% Push a stack frame, without storing lr, and branch to Cold if it overlaps the
%% heap. The code at Cold must start with undo_push_frame/2: until then e is below hp,
%% and nothing but this branch may see it.
-spec try_push_frame(state(), non_neg_integer(), reference()) -> state().
try_push_frame(State0, StackNeed, Cold) ->
    State1 = push_frame(State0, StackNeed),
    jump_to_label_cond(State1, frame_overlaps_heap, Cold).

%% Pop the frame that try_push_frame/3 pushed, before anything else.
-spec undo_push_frame(state(), non_neg_integer()) -> state().
undo_push_frame(State, StackNeed) ->
    append_code(State, jit_aarch64_asm:add(?E_REG, ?E_REG, (StackNeed + 1) * ?WORD_SIZE)).

%% Store lr to its slot in the frame that has just been pushed.
-spec store_continuation(state(), non_neg_integer()) -> state().
store_continuation(State, StackNeed) ->
    append_code(State, jit_aarch64_asm:str(?LR_REG, {?E_REG, StackNeed * ?WORD_SIZE})).

%%-----------------------------------------------------------------------------
%% @doc Store to several y registers, two of them with each instruction if they are
%% adjacent.
%% @end
%% @param State current backend state
%% @param Stores y registers, all different, with what to store to each of them: an x
%% register or an integer, the same for all
%% @param LrSlot where to store lr also, or `none'. It must still have the
%% continuation of the function: this is for a frame that has just been pushed.
%% @return Updated backend state
%%-----------------------------------------------------------------------------
-spec store_y_registers(
    state(),
    [{non_neg_integer(), {x_reg, non_neg_integer()} | integer()}],
    non_neg_integer() | none
) -> state().
store_y_registers(State0, Stores, LrSlot) ->
    %% From the last slot, as this is the one that is next to lr
    Slots = lists:reverse(lists:keysort(1, Stores)),
    %% Keep the integer in a register from the first to the last store
    {State1, Held} =
        case [Value || {_, Value} <- Stores, is_integer(Value)] of
            [] ->
                {State0, []};
            [Integer | _] ->
                {StateI, Reg} = move_to_native_register(State0, Integer),
                {StateI, [Reg]}
        end,
    State2 =
        case LrSlot of
            none -> store_y_slots(State1, Slots);
            _ -> store_y_slots(State1, [{LrSlot, ?LR_REG} | Slots])
        end,
    free_native_registers(State2, Held).

%% @private
store_y_slots(State, []) ->
    State;
store_y_slots(State0, [{Y1, Value1}, {Y0, Value0} | Tail]) when
    Y1 =:= Y0 + 1, Y0 =< ?LDP_MAX_INDEX
->
    {State1, Reg0, Own0, Reg1, Own1} = store_operands(State0, Value0, Value1),
    I = jit_aarch64_asm:stp(Reg0, Reg1, {?E_REG, Y0 * ?WORD_SIZE}),
    State2 = release_operand(release_operand(State1, Reg0, Own0), Reg1, Own1),
    store_y_slots(stored_y(stored_y(append_code(State2, I), Y0), Y1), Tail);
store_y_slots(State0, [{Y, Value} | Tail]) ->
    {State1, Reg, Own} = store_operand(State0, Value),
    I = jit_aarch64_asm:str(Reg, {?E_REG, Y * ?WORD_SIZE}),
    State2 = release_operand(State1, Reg, Own),
    store_y_slots(stored_y(append_code(State2, I), Y), Tail).

%% @private
stored_y(#state{regs = Regs} = State, Y) ->
    State#state{regs = jit_regs:invalidate_vm_loc(Regs, {y_reg, Y})}.

%%-----------------------------------------------------------------------------
%% @doc Load several y registers to x registers, two of them with each instruction
%% if they are adjacent.
%% @end
%% @param State current backend state
%% @param Loads y registers, with the x register to load each of them to. The x
%% registers are all different.
%% @param LrSlot where to load lr from also, or `none'. The frame is then to be
%% popped, before anything that changes lr.
%% @return Updated backend state
%%-----------------------------------------------------------------------------
-spec load_y_registers(
    state(),
    [{non_neg_integer(), {x_reg, non_neg_integer()}}],
    non_neg_integer() | none
) -> state().
load_y_registers(State, Loads, LrSlot) ->
    Slots = lists:reverse(lists:keysort(1, Loads)),
    case LrSlot of
        none -> load_y_slots(State, Slots);
        _ -> load_y_slots(State, [{LrSlot, ?LR_REG} | Slots])
    end.

%% @private
load_y_slots(State, []) ->
    State;
load_y_slots(State0, [{Y1, Dest1}, {Y0, Dest0} | Tail]) when
    Y1 =:= Y0 + 1, Y0 =< ?LDP_MAX_INDEX
->
    State1 = elide_overwritten(elide_overwritten(State0, Dest0), Dest1),
    Avail0 = jit_regs:available_regs(State1#state.regs),
    {Reg0, Avail1} = load_dest_reg(Dest0, Avail0),
    {Reg1, _Avail2} = load_dest_reg(Dest1, Avail1),
    I = jit_aarch64_asm:ldp(Reg0, Reg1, {?E_REG, Y0 * ?WORD_SIZE}),
    State2 = loaded_y(append_code(State1, I), Reg0, Y0, Dest0),
    load_y_slots(loaded_y(State2, Reg1, Y1, Dest1), Tail);
load_y_slots(#state{} = State, [{Y, ?LR_REG} | Tail]) ->
    I = jit_aarch64_asm:ldr(?LR_REG, {?E_REG, Y * ?WORD_SIZE}),
    load_y_slots(append_code(State, I), Tail);
load_y_slots(State, [{Y, Dest} | Tail]) ->
    load_y_slots(move_to_vm_register(State, {y_reg, Y}, Dest), Tail).

%% @private
elide_overwritten(State, {x_reg, X}) -> pending_elide_prev(State, X);
elide_overwritten(State, ?LR_REG) -> State.

%% @private Reg has the value of a y register: store it to the x register too.
loaded_y(State, ?LR_REG, _Y, ?LR_REG) ->
    State;
loaded_y(State0, Reg, Y, {x_reg, X} = Dest) ->
    #state{regs = Regs0} =
        State1 = pending_note_store(append_code(State0, x_store_code(Reg, X)), X),
    Regs1 = jit_regs:invalidate_vm_loc(Regs0, Dest),
    State1#state{regs = jit_regs:set_contents(Regs1, Reg, {y_reg, Y})}.

%%-----------------------------------------------------------------------------
%% @doc Decrement the reduction count and schedule the next process if it
%% reaches zero. If reductions remain, execution continues; otherwise, the
%% continuation is set and the scheduler is invoked.
%% @end
%% @param State current backend state
%% @return Updated backend state
%%-----------------------------------------------------------------------------
-spec decrement_reductions_and_maybe_schedule_next(state(), non_neg_integer()) -> state().
decrement_reductions_and_maybe_schedule_next(
    #state{} = StateP,
    Live
) ->
    %% The out-of-reductions path leaves through the scheduler; pending
    %% stores must persist.
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} =
        State0 = pending_clear_all(StateP),
    Avail = jit_regs:available_regs(Regs0),
    Temp = first_avail(Avail),
    Regs1 = jit_regs:invalidate_reg(Regs0, Temp),
    % Decrement the pinned reduction count in-register: no memory traffic
    % on this path (flushed only where it can become visible to C, see
    % ?REDUCTIONS_REG).
    I2 = jit_aarch64_asm:subs(?REDUCTIONS_REG, ?REDUCTIONS_REG, 1),
    Stream1 = StreamModule:append(Stream0, I2),
    BNEOffset = StreamModule:offset(Stream1),
    % Branch if reduction count is not zero
    I4 = jit_aarch64_asm:bcc(ne, 0),
    % Set continuation to the next instruction. The reduction-count flush
    % itself is NOT emitted here: call_primitive_last (below) flushes
    % ?REDUCTIONS_REG unconditionally before tail-calling any primitive that
    % may not return directly, which covers this PRIM_SCHEDULE_NEXT_CP call.
    ADROffset = BNEOffset + byte_size(I4),
    I5 = jit_aarch64_asm:adr(Temp, 0),
    I6 = jit_aarch64_asm:str(Temp, ?JITSTATE_CONTINUATION),
    % Append the instructions to the stream
    Stream2 = StreamModule:append(Stream1, <<I4/binary, I5/binary, I6/binary>>),
    State1 = State0#state{stream = Stream2, regs = Regs1},
    State2 = call_primitive_last(State1, ?PRIM_SCHEDULE_NEXT_CP, [ctx, jit_state, Live]),
    % Rewrite the branch and adr instructions
    #state{stream = Stream3} = State2,
    NewOffset = StreamModule:offset(Stream3),
    NewI4 = jit_aarch64_asm:bcc(ne, NewOffset - BNEOffset),
    NewI5 = jit_aarch64_asm:adr(Temp, NewOffset - ADROffset),
    Stream4 = StreamModule:replace(
        Stream3, BNEOffset, <<NewI4/binary, NewI5/binary>>
    ),
    %% schedule_next clobbers caller-saved regs; invalidate cache at continuation.
    %% lr is as it was: the scheduler loop loads it when it resumes the process.
    State2#state{stream = Stream4, regs = jit_regs:invalidate_all(State1#state.regs)}.

%%-----------------------------------------------------------------------------
%% @doc Emit a call to a label with automatic scheduling: a call instruction,
%% that gives the called function the address to return to. If there are no
%% reductions left, the process is scheduled out instead, to resume in the called
%% function with the same address.
%% @end
%% @param State current backend state
%% @param Label label to call
%% @return Updated backend state
%%-----------------------------------------------------------------------------
-spec call_or_schedule_next(state(), non_neg_integer(), non_neg_integer()) -> state().
call_or_schedule_next(StateP, Label, Live) ->
    %% The called function reads the x registers of its label: see
    %% call_only_or_schedule_next/3.
    #state{loop_entries = LoopEntries} = State0 = pending_filter_label(StateP, Label),
    {State1, Target} =
        case LoopEntries of
            #{Label := {HotOffset, Bindings}} ->
                {emit_backedge_recon(State0, Bindings), {offset, HotOffset}};
            _ ->
                {State0, Label}
        end,
    #state{stream_module = StreamModule, stream = Stream1} = State1,
    I1 = jit_aarch64_asm:subs(?REDUCTIONS_REG, ?REDUCTIONS_REG, 1),
    BranchOffset = StreamModule:offset(Stream1) + byte_size(I1),
    I2 = jit_aarch64_asm:bcc(ne, 8),
    OutRef = make_ref(),
    State2 = fuse_cond_branch_forward(
        State1#state{stream = StreamModule:append(Stream1, <<I1/binary, I2/binary>>)},
        ne,
        OutRef,
        BranchOffset
    ),
    #state{stream = Stream3, regs = Regs, deferred_stubs = DS} =
        State3 = bl_to_label(State2, Target),
    ReturnOffset = StreamModule:offset(Stream3),
    Out = fun(BSt) -> emit_call_scheduled_out(BSt, Label, Live, ReturnOffset) end,
    %% The called function clobbers all registers
    State3#state{
        regs = jit_regs:invalidate_all(Regs), lr = dead, deferred_stubs = [{OutRef, Out} | DS]
    }.

%% @private
%% Schedule the process out before the call that returns at ReturnOffset.
emit_call_scheduled_out(State0, Label, Live, ReturnOffset) ->
    #state{stream_module = StreamModule, stream = Stream0} =
        State1 = set_frame_state(State0, frameless),
    I1 = adr_near(?LR_REG, ReturnOffset - StreamModule:offset(Stream0)),
    {State2, Ref} = stub_ref(
        State1#state{stream = StreamModule:append(Stream0, I1)},
        {schedule_next, Label, Live},
        fun(BSt0) ->
            BSt1 = set_continuation_to_label(set_frame_state(BSt0, frameless), Label),
            {BSt2, NextRef} = stub_ref(BSt1, {schedule_next, Live}, fun(BSt) ->
                call_primitive_last(
                    set_frame_state(BSt, frameless), ?PRIM_SCHEDULE_NEXT_CP, [ctx, jit_state, Live]
                )
            end),
            jump_to_label(BSt2, NextRef)
        end
    ),
    jump_to_label(State2, Ref).

%%-----------------------------------------------------------------------------
%% @doc Emit a tail call to a label with automatic scheduling. Decrements
%% reductions and jumps to the label if reductions remain, otherwise schedules
%% the next process. Does not set a new continuation pointer (tail call).
%% @end
%% @param State current backend state
%% @param Label label to jump to
%% @return Updated backend state
%%-----------------------------------------------------------------------------
-spec call_only_or_schedule_next(state(), non_neg_integer(), non_neg_integer()) -> state().
call_only_or_schedule_next(
    #state{} = StateLR,
    Label,
    Live
) ->
    %% Other sites may share this block: ctx->cp is not known to have lr.
    StateP = forget_saved_lr(StateLR),
    %% Control transfers into the callee, which reads exactly the x
    %% registers in its entry label's live-in mask (its arguments): other
    %% pending stores survive the call — the callee neither reads nor
    %% roots them (they are beyond its Live counts).
    #state{
        stream_module = StreamModule,
        stream = Stream0,
        branches = Branches,
        labels = Labels
    } = StateF = pending_filter_label(StateP, Label),
    %% Loop-header hot entry: emit a site-specific reconciliation of the
    %% recorded bindings BEFORE the shared part of the block. jit.erl's
    %% tail cache reuses this block for other call_only/call_last/jump
    %% sites via jump_to_offset, which intercepts the entry offset (see
    %% recon_blocks) and emits its own reconciliation — so everything
    %% from SharedOffset on must not depend on this site's register state.
    EntryOffset = StreamModule:offset(Stream0),
    {TargetOffset, State0} =
        case StateF#state.loop_entries of
            #{Label := {HotOffset, Bindings}} ->
                StateR = emit_backedge_recon(StateF, Bindings),
                SharedOffset = StreamModule:offset(StateR#state.stream),
                {HotOffset, StateR#state{
                    recon_blocks = (StateR#state.recon_blocks)#{
                        EntryOffset => {Label, SharedOffset}
                    }
                }};
            _ ->
                {maps:get(Label, Labels, unknown), StateF}
        end,
    % Decrement the pinned reduction count in-register: no memory traffic
    % on the hot backedge (see ?REDUCTIONS_REG). This is the loop we
    % benchmarked the load/subs/store pattern against before pinning.
    I2 = jit_aarch64_asm:subs(?REDUCTIONS_REG, ?REDUCTIONS_REG, 1),
    StreamR = StreamModule:append(State0#state.stream, I2),
    BNEOffset = StreamModule:offset(StreamR),
    case TargetOffset of
        LabelOffset when
            is_integer(LabelOffset) andalso
                LabelOffset - BNEOffset >= -1048576 andalso LabelOffset - BNEOffset < 1048576
        ->
            % Label is already known and in bcc range, emit direct branch
            Rel = LabelOffset - BNEOffset,
            I4 = jit_aarch64_asm:bcc(ne, Rel),
            Stream2 = StreamModule:append(StreamR, I4),
            State1 = State0#state{stream = Stream2};
        LabelOffset when is_integer(LabelOffset) ->
            % Label is beyond bcc's ±1MB range: skip over an unconditional
            % branch (±128MB) with the inverted condition
            I4 = jit_aarch64_asm:bcc(eq, 8),
            I5 = jit_aarch64_asm:b(LabelOffset - (BNEOffset + 4)),
            Stream2 = StreamModule:append(StreamR, <<I4/binary, I5/binary>>),
            State1 = State0#state{stream = Stream2};
        unknown ->
            % Label not yet known. Reserving the far-capable pair here cost an
            % instruction at every forward call site whether or not the
            % distance needed it -- and it almost never does, since bcc reaches
            % +/-1MB and a module is far smaller. Reserve the single branch
            % optimistically instead and let the backtrack loop grow it in the
            % rare case it overflows, which is exactly what jump_to_label_cond
            % already does for every other forward conditional branch.
            Placeholder = jit_aarch64_asm:bcc(eq, 8),
            StreamP = StreamModule:append(StreamR, Placeholder),
            State1 = fuse_cond_branch_forward(
                State0#state{
                    stream = StreamP,
                    branches = Branches,
                    %% Forward block: targets the cold entry even if the label
                    %% later gains a hot one — record so reuse sites can emit
                    %% a fresh hot block instead (see jump_to_offset).
                    cold_call_blocks = (State0#state.cold_call_blocks)#{
                        EntryOffset => {Label, Live}
                    }
                },
                eq,
                Label,
                BNEOffset
            )
    end,
    % Falling through here means reductions hit zero. The reduction-count
    % flush itself is NOT emitted here: call_primitive_last (below) flushes
    % ?REDUCTIONS_REG unconditionally before tail-calling any primitive that
    % may not return directly, which covers this PRIM_SCHEDULE_NEXT_CP call.
    State2 = set_continuation_to_label(State1, Label),
    call_primitive_last(State2, ?PRIM_SCHEDULE_NEXT_CP, [ctx, jit_state, Live]).

%%-----------------------------------------------------------------------------
%% @doc Emit a call to a primitive with continuation pointer setup. This is
%% used for primitives that may not return directly (e.g., those that can
%% trap or reschedule). Sets CP before calling the primitive.
%% @end
%% @param State current backend state
%% @param Primitive index of the primitive to call
%% @param Args arguments to pass to the primitive
%% @return Updated backend state
%%-----------------------------------------------------------------------------
-spec call_primitive_with_cp(state(), non_neg_integer(), [arg()]) -> state().
call_primitive_with_cp(State0, Primitive, Args) ->
    {State1, RewriteOffset, RewriteSize} = set_cp(State0),
    State2 = call_primitive_last(State1, Primitive, Args),
    rewrite_cp_offset(State2, RewriteOffset, RewriteSize).

%%-----------------------------------------------------------------------------
%% @doc OP_CALL_FUN with an inline local-fun fast path. Sets cp like
%% call_primitive_with_cp_direct, then resolves a local fun entirely in
%% generated code — unbox, fun-table lookup (arity/label/n_freeze are
%% big-endian 32-bit fields of the FunT chunk), arity check, frozen-variable
%% copy into x[ArgsCount..], jit_state module switch — and calls the callee's
%% jump-table entry. Exported funs (atom module), arity mismatches,
%% arity+freeze beyond MAX_REG and non-native targets fall through to the C
%% primitive, whose tagged-result dispatch is unchanged: what it calls is not
%% reached by a call instruction, so cp is one with a module and an offset.
%% Offsets pinned by _Static_asserts in jit.c.
%% @end
%%-----------------------------------------------------------------------------
-spec call_fun_with_cp_direct(state(), non_neg_integer(), [any()]) -> state().
call_fun_with_cp_direct(
    State0, Primitive, [ctx, jit_state, offset, FunRegArg, ArgsCount] = Args
) when
    is_integer(ArgsCount)
->
    %% The fast path branches away without a C call, so deferred vm-register
    %% stores must be committed first (the callee reads x4 and above in ctx->x[]).
    #state{regs = Regs1} = State1 = pending_clear_all(State0),
    FunReg =
        case FunRegArg of
            {free, FR} -> FR;
            FR when is_atom(FR) -> FR
        end,
    Avail = [R || R <- mask_to_list(jit_regs:available_regs(Regs1)), R =/= FunReg],
    {State2, JoinBranchOffset} =
        case length(Avail) >= 7 of
            true ->
                [T0, T1, T2, T3, T4, T5, T6 | _] = Avail,
                emit_call_fun_fast_path(State1, FunReg, ArgsCount, T0, T1, T2, T3, T4, T5, T6);
            false ->
                {State1, undefined}
        end,
    {State4, RewriteOffset, RewriteSize} = set_cp(State2),
    %% jit_call_fun_direct's jit_direct_continuation check reads
    %% remaining_reductions from memory: flush the pinned register before
    %% the call so it sees the current count. Not flushed again after: the
    %% primitive may itself have written remaining_reductions=0 to force a
    %% reschedule (e.g. via jit_schedule_wait_cp), and a post-call flush of
    %% our now-stale register would overwrite that write.
    #state{stream_module = StreamModule0, stream = Stream4} = State4,
    IPreFlush = jit_aarch64_asm:str_w(?REDUCTIONS_REG, ?JITSTATE_REDUCTIONCOUNT),
    State4b = State4#state{stream = StreamModule0:append(Stream4, IPreFlush)},
    {State5, ResultReg} = call_primitive(State4b, Primitive, Args),
    #state{stream_module = StreamModule, stream = Stream5} = State5,
    Stream6 = StreamModule:append(Stream5, dispatch_result_code(ResultReg, true)),
    State6 = free_native_register(State5#state{stream = Stream6}, ResultReg),
    JoinOffset = StreamModule:offset(Stream6),
    #state{stream = Stream7} =
        State7 = rewrite_cp_offset(State6, RewriteOffset, RewriteSize),
    case JoinBranchOffset of
        undefined ->
            State7;
        _ ->
            Stream8 = StreamModule:replace(
                Stream7, JoinBranchOffset, jit_aarch64_asm:b(JoinOffset - JoinBranchOffset)
            ),
            State7#state{stream = Stream8}
    end.

%% @private
%% What follows a call to a primitive that returns a tagged address, or another
%% Context, which is untagged: this one may already be freed then, so hp/e are
%% reloaded only past that early-out. This is the full post-call reload, deferred
%% by the call itself, with all the x registers that have a home: the function that
%% is at the address reads its arguments there.
%%
%% If CanReturn is true, the primitive may also have done everything there was to
%% do, and execution continues after this code: bit 1 says so. The code at the
%% address, when there is one, gets lr as it would from the scheduler loop.
dispatch_result_code(ResultReg, CanReturn) ->
    Exit = return_to_dispatcher_code(ResultReg),
    Branch = <<
        (jit_aarch64_asm:and_(ResultReg, ResultReg, bnot 3))/binary,
        (restore_lr_code(saved))/binary,
        (jit_aarch64_asm:br(ResultReg))/binary
    >>,
    Continue =
        case CanReturn of
            true -> jit_aarch64_asm:tbnz(ResultReg, 1, 4 + byte_size(Branch));
            false -> <<>>
        end,
    <<
        (jit_aarch64_asm:tbnz(ResultReg, 0, 4 + byte_size(Exit)))/binary,
        Exit/binary,
        (post_call_reload_code(here, ?ALL_X_HOMES))/binary,
        Continue/binary,
        Branch/binary
    >>.

%% @private
%% The inline local-fun resolve; every branch to the slow path targets the first
%% instruction after this block. Instruction indices in the comments drive the
%% branch displacements — keep them in sync. The last instruction, that the fun
%% returns to, is a branch to be written by the caller, whose offset is returned.
emit_call_fun_fast_path(State0, FunReg, ArgsCount, T0, T1, T2, T3, T4, T5, T6) ->
    #state{stream_module = StreamModule, stream = Stream0} = State0,
    %% The frozen variables are copied to ctx->x[ArgsCount..], and those that go to
    %% x registers that have a home are then loaded there. The arguments are in the
    %% others, that have no value in ctx->x.
    LoadFrozen = load_x_homes_code(?ALL_X_HOMES band (bnot first_x_homes(ArgsCount))),
    NWords = 37 + byte_size(LoadFrozen) div 4,
    Slow = fun(Idx) -> (NWords - Idx) * 4 end,
    Code = <<
        % 0: unbox the fun (verify_is_function checked the boxed fun header)
        (jit_aarch64_asm:and_(T1, FunReg, bnot 3))/binary,
        % 1: boxed[2] = fun index (small int) or function name (atom)
        (jit_aarch64_asm:ldr(T2, {T1, 16}))/binary,
        % 2-4: small-integer tag 0xF or slow
        (jit_aarch64_asm:and_(T6, T2, 16#F))/binary,
        (jit_aarch64_asm:cmp(T6, 16#F))/binary,
        (jit_aarch64_asm:bcc(ne, Slow(4)))/binary,
        % 5-7: boxed[1] = Module* (aligned) or atom (tagged) -> slow
        (jit_aarch64_asm:ldr(T3, {T1, 8}))/binary,
        (jit_aarch64_asm:tst(T3, 3))/binary,
        (jit_aarch64_asm:bcc(ne, Slow(7)))/binary,
        % 8: fun_index
        (jit_aarch64_asm:lsr(T2, T2, 4))/binary,
        % 9-11: fun_table entry = table + fun_index * 24
        (jit_aarch64_asm:ldr(T4, {T3, ?MODULE_FUN_TABLE}))/binary,
        (jit_aarch64_asm:add(T4, T4, T2, {lsl, 3}))/binary,
        (jit_aarch64_asm:add(T4, T4, T2, {lsl, 4}))/binary,
        % 12-15: arity_and_freeze (+16), n_freeze (+28), both big-endian
        (jit_aarch64_asm:ldr_w(T5, {T4, 16}))/binary,
        (jit_aarch64_asm:rev32_w(T5, T5))/binary,
        (jit_aarch64_asm:ldr_w(T6, {T4, 28}))/binary,
        (jit_aarch64_asm:rev32_w(T6, T6))/binary,
        % 16-18: fun arity must equal the call-site args count
        (jit_aarch64_asm:sub(T0, T5, T6))/binary,
        (jit_aarch64_asm:cmp(T0, ArgsCount))/binary,
        (jit_aarch64_asm:bcc(ne, Slow(18)))/binary,
        % 19-20: arity + frozen vars must fit the x registers
        (jit_aarch64_asm:cmp(T5, 16))/binary,
        (jit_aarch64_asm:bcc(hi, Slow(20)))/binary,
        % 21-22: label (+20), big-endian
        (jit_aarch64_asm:ldr_w(T5, {T4, 20}))/binary,
        (jit_aarch64_asm:rev32_w(T5, T5))/binary,
        % 23-24: target module native code, or slow (emulated)
        (jit_aarch64_asm:ldr(T4, {T3, ?MODULE_NATIVE_CODE}))/binary,
        (jit_aarch64_asm:cbz(T4, Slow(24)))/binary,
        % 25-33: copy frozen vars boxed[3..] -> x[ArgsCount..]
        (jit_aarch64_asm:add(T1, T1, 24))/binary,
        (jit_aarch64_asm:add(T0, ?CTX_REG, 16#58 + 8 * ArgsCount))/binary,
        (jit_aarch64_asm:cbz(T6, (34 - 27) * 4))/binary,
        (jit_aarch64_asm:ldr(T2, {T1, 0}))/binary,
        (jit_aarch64_asm:str(T2, {T0, 0}))/binary,
        (jit_aarch64_asm:add(T1, T1, 8))/binary,
        (jit_aarch64_asm:add(T0, T0, 8))/binary,
        (jit_aarch64_asm:sub(T6, T6, 1))/binary,
        (jit_aarch64_asm:cbnz(T6, -((33 - 28) * 4)))/binary,
        % 34a: up to two loads, only for ArgsCount < 4
        LoadFrozen/binary,
        % 34-35: call the callee's jump-table entry (4 bytes per label)
        (jit_aarch64_asm:add(T4, T4, T5, {lsl, 2}))/binary,
        (jit_aarch64_asm:blr(T4))/binary,
        % 36: skip the slow path
        (jit_aarch64_asm:b(0))/binary
    >>,
    true = NWords * 4 =:= byte_size(Code),
    %% Before append/2, that changes the stream in place in jit_stream_mmap
    BranchOffset = StreamModule:offset(Stream0) + (NWords - 1) * 4,
    {State0#state{stream = StreamModule:append(Stream0, Code)}, BranchOffset}.

%% The code that the slots of imported functions have the address of when it is not
%% that of a native function (`struct ImportSlot' in module.h). It is emitted once,
%% just after the jump table, where the loader expects it: jit.h has the offsets.
%% <ul>
%% <li>What calls a NIF, for calls then for tail calls: see nif_stub/2.</li>
%% <li>What calls a primitive that does the call, whatever the function is, and
%% updates the slot if the function has native code. For tail calls, the first
%% instruction, that clears r2, is skipped.</li>
%% </ul>
%%
%% The sites leave the address of the field of the slot that they have read in r1,
%% those of tail calls the address of what describes them in r2 (see
%% call_import_last/3), which are the registers that the primitive gets them in,
%% and the address to return to in lr. The code that calls a NIF goes to the one that
%% calls the primitive if there is more to do than to return, with what the NIF
%% returned in r3.
-spec import_stubs(state()) -> state().
import_stubs(#state{constants_counts = {_, ImportsCount, _}} = State0) when ImportsCount > 0 ->
    #state{stream_module = StreamModule, regs = Regs, frame = Frame, lr = LR} = State0,
    {State1, CallExits} = nif_stub(State0, call),
    {State2, TailCallExits} = nif_stub(State1, tail_call),
    #state{stream = Stream3} =
        State3 = append_code(State2, <<
            (jit_aarch64_asm:mov(r2, 0))/binary,
            (jit_aarch64_asm:mov(r3, ?NIF_NOT_CALLED))/binary,
            %% Not after a NIF, that was called with them in ctx->x: it can have
            %% collected garbage, and the homes then have terms that moved. Those
            %% in ctx->x are right, and are in the stacktrace if there is an error.
            (store_x_homes_code(?ALL_X_HOMES))/binary
        >>),
    PrimitiveOffset = StreamModule:offset(Stream3),
    Args = [r1, r2, r3],
    State4 = set_frame_state(State3, frameless),
    State5 = call_primitive_direct(
        State4#state{regs = jit_regs:alloc_reg(Regs, jit_regs:regs_to_mask(Args, fun reg_bit/1))},
        ?PRIM_CALL_IMPORT,
        [ctx, jit_state | [{free, Arg} || Arg <- Args]],
        fun dispatch_import_result_code/1
    ),
    State6 = append_code(patch_exits(State5, CallExits), jit_aarch64_asm:mov(r2, 0)),
    %% The primitive saves lr to ctx->cp, where it is already. After a tail call lr
    %% has something else, the address that the NIF returned to.
    #state{stream = Stream7} =
        State7 = append_code(patch_exits(State6, TailCallExits), <<
            (jit_aarch64_asm:mov(r3, r0))/binary,
            (jit_aarch64_asm:ldr(?LR_REG, ?CP))/binary
        >>),
    State8 = append_code(
        State7, jit_aarch64_asm:b(PrimitiveOffset - StreamModule:offset(Stream7))
    ),
    State8#state{regs = Regs, frame = Frame, lr = LR};
import_stubs(State) ->
    State.

%% @private
%% Call a NIF, whose slot has its address and its arity, and return to the caller.
%% This is for calls or for tail calls depending on Field, the field of the slot that
%% r1 points to.
%%
%% The NIF gets everything as it does from C code:
%% <ul>
%% <li>the heap and stack pointers are stored to ctx before the call and loaded back
%% after it, as the NIF may collect garbage. VM x registers are stored to ctx->x: those
%% that are arguments are roots for the garbage collector. They are not loaded back, as
%% they are not live after the call;</li>
%% <li>ctx->cp is lr;</li>
%% <li>the stack frame that a tail call has removed is put back, as described in
%% jit_call_import (jit.c), and removed after the call.</li>
%% </ul>
%%
%% If the NIF returned a term and there is no heap fragment, the term goes to x0,
%% which is the only VM x register that is live. Otherwise there is more to do, for
%% the primitive: these exits are returned, to be patched with patch_exits/2. The
%% code there has r1 and r2 as they were at first, the result in r0, and the address
%% to return to in ctx->cp, but not always in lr.
nif_stub(State0, Field) ->
    SlotOffset = fun(F) ->
        jit_constants:import_field_offset(F) - jit_constants:import_field_offset(Field)
    end,
    {Save, Restore, Return} =
        case Field of
            call ->
                {
                    jit_aarch64_asm:stp(r1, ?LR_REG, {sp, -16}, '!'),
                    jit_aarch64_asm:ldp(r1, ?LR_REG, {sp}, 16),
                    <<>>
                };
            tail_call ->
                %% See call_import_last/3 for what r2 points to
                FrameSize = <<
                    (jit_aarch64_asm:ldr_w(r3, {r2, 0}))/binary,
                    (jit_aarch64_asm:lsr(r3, r3, 1))/binary
                >>,
                {
                    <<
                        FrameSize/binary,
                        (jit_aarch64_asm:sub(?E_REG, ?E_REG, r3, {lsl, 3}))/binary,
                        (jit_aarch64_asm:stp(r1, r2, {sp, -16}, '!'))/binary
                    >>,
                    jit_aarch64_asm:ldp(r1, r2, {sp}, 16),
                    <<
                        FrameSize/binary,
                        (jit_aarch64_asm:add(?E_REG, ?E_REG, r3, {lsl, 3}))/binary,
                        (jit_aarch64_asm:ldr(?LR_REG, ?CP))/binary
                    >>
                }
        end,
    {X0, X0Offset} = ?X_REG(0),
    State1 = append_code(State0, <<
        Save/binary,
        (jit_aarch64_asm:str(?HP_REG, ?HEAP_PTR))/binary,
        (jit_aarch64_asm:str(?E_REG, ?Y_REGS))/binary,
        (jit_aarch64_asm:str(?LR_REG, ?CP))/binary,
        (store_x_homes_code(?ALL_X_HOMES))/binary,
        (jit_aarch64_asm:ldr(?IP0_REG, {r1, SlotOffset(function)}))/binary,
        (jit_aarch64_asm:ldr_w(r1, {r1, SlotOffset(arity)}))/binary,
        (jit_aarch64_asm:mov(r0, ?CTX_REG))/binary,
        (jit_aarch64_asm:add(r2, X0, X0Offset))/binary,
        (jit_aarch64_asm:str_w(r1, ?NIF_CALL_ARITY))/binary,
        (jit_aarch64_asm:blr(?IP0_REG))/binary,
        (poison_x_homes(State0))/binary,
        Restore/binary,
        (jit_aarch64_asm:str_w(xzr, ?NIF_CALL_ARITY))/binary,
        (reload_hp_e_code())/binary,
        (jit_aarch64_asm:ldr(r3, ?HEAP_ROOT))/binary
    >>),
    {State2, InvalidExit} = append_exit(State1, {cbz, r0}),
    State3 = append_code(State2, jit_aarch64_asm:ldr(r3, {r3, ?HEAP_FRAGMENT_NEXT})),
    {State4, FragmentExit} = append_exit(State3, {cbnz, r3}),
    State5 = append_code(State4, <<
        (jit_aarch64_asm:mov(x_home(0), r0))/binary,
        Return/binary
    >>),
    State6 =
        case Field of
            call -> append_code(State5, jit_aarch64_asm:ret());
            tail_call -> return_to_caller(State5)
        end,
    {State6#state{regs = State0#state.regs}, [InvalidExit, FragmentExit]}.

%% @private
%% The homes have old values after a NIF was called.
poison_x_homes(#state{variant = Variant}) when Variant band ?JIT_VARIANT_POISON_X_REGS =:= 0 ->
    <<>>;
poison_x_homes(_State) ->
    <<
        (jit_aarch64_asm:mov(r17, ?X_POISON))/binary,
        <<(jit_aarch64_asm:mov(x_home(X), r17)) || X <- lists:seq(0, ?X_HOME_COUNT - 1)>>/binary
    >>.

%% @private
append_code(#state{stream_module = StreamModule, stream = Stream0} = State, Code) ->
    State#state{stream = StreamModule:append(Stream0, Code)}.

%% @private
%% A conditional branch, to be patched with patch_exits/2
append_exit(#state{stream_module = StreamModule, stream = Stream0} = State, Cond) ->
    Offset = StreamModule:offset(Stream0),
    {append_code(State, rewrite_branch_instruction(Cond, 0)), {Offset, Cond}}.

%% @private
%% Make branches emitted by append_exit/2 go to the current offset
patch_exits(#state{stream_module = StreamModule, stream = Stream0} = State, Exits) ->
    Target = StreamModule:offset(Stream0),
    Stream1 = lists:foldl(
        fun({Offset, Cond}, AccStream) ->
            StreamModule:replace(
                AccStream, Offset, rewrite_branch_instruction(Cond, Target - Offset)
            )
        end,
        Stream0,
        Exits
    ),
    State#state{stream = Stream1}.

%% @private
%% Same as dispatch_result_code/2, but if the primitive has done everything there
%% was to do, this is a return to the address that it left in ctx->cp. That
%% address is the one of a call instruction, so it must be a return instruction,
%% for the processor to predict the next ones.
dispatch_import_result_code(ResultReg) ->
    Exit = return_to_dispatcher_code(ResultReg),
    <<
        (jit_aarch64_asm:tbnz(ResultReg, 0, 4 + byte_size(Exit)))/binary,
        Exit/binary,
        (post_call_reload_code(here, ?ALL_X_HOMES))/binary,
        (restore_lr_code(saved))/binary,
        (jit_aarch64_asm:tbnz(ResultReg, 1, 12))/binary,
        (jit_aarch64_asm:and_(ResultReg, ResultReg, bnot 3))/binary,
        (jit_aarch64_asm:br(ResultReg))/binary,
        (jit_aarch64_asm:ret())/binary
    >>.

%% OP_CALL_EXT: call the address that is in the slot of the imported function,
%% which is the function itself, or the code of import_stubs/1.
-spec call_import(state(), non_neg_integer()) -> state().
call_import(State0, Index) ->
    %% The function reads ctx->x[]
    #state{stream_module = StreamModule, stream = Stream0} = State1 = pending_clear_all(State0),
    Call = branch_to_import_code(State1, StreamModule:offset(Stream0), Index, call),
    State1#state{
        stream = StreamModule:append(Stream0, Call),
        regs = jit_regs:invalidate_all(State1#state.regs),
        lr = dead
    }.

%% OP_CALL_EXT_LAST/OP_CALL_EXT_ONLY: same, in tail position. For CALL_EXT_LAST
%% (NWords >= 0) the frame is popped (lr = e[NWords], e += NWords + 1).
%%
%% The frame is popped whatever the function is. If it is a NIF, an error must
%% still have this function in its stack trace: this is why the code of
%% import_stubs/1 gets the address of the 32 bits that follow the branch, which
%% are twice the number of words that were popped, and 1 if the function has no
%% frame, so that the primitive puts the frame back. Nothing writes to it before.
%% NWords is ?CALL_EXT_NO_DEALLOC in a function that has a frame if the called one
%% never returns: the size of the frame is not known then, see jit:is_exit_bif/1.
-spec call_import_last(state(), non_neg_integer(), integer()) -> state().
call_import_last(State0, Index, NWords) ->
    #state{stream_module = StreamModule, stream = Stream0, frame = Frame} =
        State1 = pending_clear_all(State0),
    Offset = StreamModule:offset(Stream0),
    {FramePop, FrameSize} =
        case NWords >= 0 of
            true -> {frame_pop_code(NWords), NWords + 1};
            false -> {<<>>, 0}
        end,
    AdrOffset = Offset + byte_size(FramePop),
    Branch = branch_to_import_code(State1, AdrOffset + 4, Index, tail_call),
    Frameless =
        case Frame of
            frameless -> 1;
            framed -> 0
        end,
    Code = <<
        FramePop/binary,
        (jit_aarch64_asm:adr(r2, 4 + byte_size(Branch)))/binary,
        Branch/binary,
        (FrameSize * 2 + Frameless):32/little
    >>,
    State1#state{
        stream = StreamModule:append(Stream0, Code),
        regs = jit_regs:invalidate_all(State1#state.regs)
    }.

%% @private
%% lr = e[NWords]; e += NWords + CP_SIZE_IN_TERMS
frame_pop_code(NWords) ->
    <<
        (jit_aarch64_asm:ldr(?LR_REG, {?E_REG, NWords * 8}))/binary,
        (jit_aarch64_asm:add(?E_REG, ?E_REG, (NWords + 1) * 8))/binary
    >>.

%% @private
%% Branch to the address that is in Field of the slot. The load-acquire pairs with
%% the store-release of jit_update_import_slot.
branch_to_import_code(State, StreamOffset, Index, Field) ->
    Branch =
        case Field of
            call -> jit_aarch64_asm:blr(?IP0_REG);
            tail_call -> jit_aarch64_asm:br(?IP0_REG)
        end,
    <<
        (import_address_code(State, StreamOffset, r1, Index, Field))/binary,
        (jit_aarch64_asm:ldar(?IP0_REG, r1))/binary,
        Branch/binary
    >>.

%% Capability marker: the generic layer inlines exact 2-tuple (in)equality
%% (see jit:emit_tuple2_exact_eq/7) on backends exporting this.
-spec supports_inline_tuple2_eq() -> true.
supports_inline_tuple2_eq() ->
    true.

%% Capability marker: the generic layer emits OP_SELECT_VAL as a binary search
%% over the unsigned tagged words (see jit:op_select_val_int_dispatch/5) on
%% backends exporting this.
-spec supports_select_val_binary_search() -> true.
supports_select_val_binary_search() ->
    true.

%% Capability marker: the generic layer coalesces consecutive OP_SELECT_VAL
%% values into ranges tested with a subtract and an unsigned bound compare
%% (see jit:op_select_val_int_ranges/5) on backends exporting this.
-spec supports_select_val_ranges() -> true.
supports_select_val_ranges() ->
    true.

%% Tail-position variant of the *_with_cp_direct calls: no cp is set (the
%% callee returns to the caller's caller), but the branch-or-return dispatch
%% on the primitive's tagged result is the same. Code after this is
%% unreachable from this site.
-spec call_primitive_direct(state(), non_neg_integer(), [arg()]) -> state().
call_primitive_direct(State0, Primitive, Args) ->
    call_primitive_direct(State0, Primitive, Args, fun(ResultReg) ->
        dispatch_result_code(ResultReg, false)
    end).

%% @private
call_primitive_direct(State0, Primitive, Args, DispatchCode) ->
    %% The wrapped primitive (e.g. PRIM_RETURN_DIRECT) reads
    %% jit_direct_continuation's remaining_reductions check from memory:
    %% flush before the call, not after (see call_primitive_with_cp_direct).
    #state{stream_module = StreamModule0, stream = Stream0} = State0,
    IPreFlush = jit_aarch64_asm:str_w(?REDUCTIONS_REG, ?JITSTATE_REDUCTIONCOUNT),
    State0b = State0#state{stream = StreamModule0:append(Stream0, IPreFlush)},
    {State1, ResultReg} = call_primitive(State0b, Primitive, Args),
    #state{stream_module = StreamModule, stream = Stream1} = State1,
    Stream2 = StreamModule:append(Stream1, DispatchCode(ResultReg)),
    State2 = free_native_register(State1#state{stream = Stream2}, ResultReg),
    State2#state{regs = jit_regs:invalidate_all(State2#state.regs)}.

%% @private
%% Make lr the address that follows the call that is being emitted, which is
%% known once rewrite_cp_offset/3 is called, there. Until then lr is not that of
%% the function, which has a stack frame, but the one of what it calls.
-spec set_cp(state()) -> {state(), non_neg_integer(), 4 | 8}.
set_cp(#state{stream_module = StreamModule, stream = Stream0} = State0) ->
    Offset = StreamModule:offset(Stream0),
    {Code, RewriteDelta, RewriteSize} = set_cp_code(State0, Offset),
    RewriteOffset = Offset + RewriteDelta,
    Stream1 = StreamModule:append(Stream0, Code),
    {State0#state{stream = Stream1, lr = live}, RewriteOffset, RewriteSize}.

%% @private
%% Code that sets lr, to be at Offset, with the location (in this code) and the
%% size of what rewrite_cp_offset/3 rewrites.
-spec set_cp_code(state(), non_neg_integer()) -> {binary(), non_neg_integer(), 4 | 8}.
set_cp_code(State, Offset) ->
    % lr = cp_base (module_index << 24) | (return offset << 2); the offset is
    % added once the return point is known.
    I1 = load_module_constant_code(State, Offset, ldr, ?LR_REG, cp_base),
    % The return offset lies past the whole call sequence (pending stores, inline
    % fast paths, argument marshalling, the call itself and its dispatch tail). A
    % single movk encodes 16 bits, i.e. return offsets up to 16383; two
    % instructions add any offset that a continuation can have (22 bits). Reserve
    % them conservatively: ?SET_CP_MAX_SEQUENCE is an upper bound on the distance
    % between this site and its return point, enforced in rewrite_cp_offset/3.
    Nop = jit_aarch64_asm:nop(),
    Slot =
        case Offset >= 16384 - ?SET_CP_MAX_SEQUENCE of
            true -> <<Nop/binary, Nop/binary>>;
            false -> Nop
        end,
    {<<I1/binary, Slot/binary>>, byte_size(I1), byte_size(Slot)}.

%% @private
-spec rewrite_cp_offset(state(), non_neg_integer(), 4 | 8) -> state().
rewrite_cp_offset(
    #state{stream_module = StreamModule, stream = Stream0, offset = CodeOffset} = State0,
    RewriteOffset,
    RewriteSize
) ->
    CpOffset = (StreamModule:offset(Stream0) - CodeOffset) bsl 2,
    %% Hard checks, deliberately not ?ASSERT: code that is larger than its slot
    %% would silently overwrite what follows, and an offset that does not fit
    %% would return to another place.
    OffsetCode =
        case RewriteSize of
            4 when CpOffset =< 16#FFFF -> jit_aarch64_asm:movk(?LR_REG, CpOffset, 0);
            8 when CpOffset =< 16#FFFFFF -> jit_aarch64_asm:add(?LR_REG, ?LR_REG, CpOffset)
        end,
    true = byte_size(OffsetCode) =< RewriteSize,
    Stream1 = StreamModule:replace(Stream0, RewriteOffset, OffsetCode),
    %% Execution resumes here when the callee returns: registers are
    %% clobbered and, crucially, code is reachable again.
    State0#state{
        stream = Stream1, regs = jit_regs:invalidate_all(State0#state.regs), lr = dead
    }.

%%-----------------------------------------------------------------------------
%% @doc Set the binary state (BS) register to point to a term and reset the
%% BS offset to zero. Used for binary matching operations.
%% @end
%% @param State current backend state
%% @param TermReg register containing the term to set as binary state
%% @return Updated backend state
%%-----------------------------------------------------------------------------
-spec set_bs(state(), aarch64_register()) -> state().
set_bs(#state{stream_module = StreamModule, stream = Stream0} = State0, TermReg) ->
    I1 = jit_aarch64_asm:str(TermReg, ?BS),
    I2 = jit_aarch64_asm:str(xzr, ?BS_OFFSET),
    Stream1 = StreamModule:append(Stream0, <<I1/binary, I2/binary>>),
    State0#state{stream = Stream1}.

%%-----------------------------------------------------------------------------
%% @param State current state
%% @doc Load ctx->bs, the binary the legacy bs_put_* opcodes fill in place.
%% @return Updated state and the register holding it
%% @end
%%-----------------------------------------------------------------------------
-spec get_bs(state()) -> {state(), aarch64_register()}.
get_bs(#state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State) ->
    Reg = first_avail(jit_regs:available_regs(Regs0)),
    I1 = jit_aarch64_asm:ldr(Reg, ?BS),
    Stream1 = StreamModule:append(Stream0, I1),
    Regs1 = jit_regs:invalidate_reg(Regs0, Reg),
    {State#state{stream = Stream1, regs = jit_regs:alloc_reg(Regs1, reg_bit(Reg))}, Reg}.

%%-----------------------------------------------------------------------------
%% @param State current state
%% @doc Load ctx->bs_offset, the bit offset the next segment is written at.
%% @return Updated state and the register holding it
%% @end
%%-----------------------------------------------------------------------------
-spec get_bs_offset(state()) -> {state(), aarch64_register()}.
get_bs_offset(#state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State) ->
    Reg = first_avail(jit_regs:available_regs(Regs0)),
    I1 = jit_aarch64_asm:ldr(Reg, ?BS_OFFSET),
    Stream1 = StreamModule:append(Stream0, I1),
    Regs1 = jit_regs:invalidate_reg(Regs0, Reg),
    {State#state{stream = Stream1, regs = jit_regs:alloc_reg(Regs1, reg_bit(Reg))}, Reg}.

%%-----------------------------------------------------------------------------
%% @param State current state
%% @param OffsetReg register holding the new bit offset
%% @doc Store ctx->bs_offset after a segment has been written.
%% @return Updated state
%% @end
%%-----------------------------------------------------------------------------
-spec set_bs_offset(state(), aarch64_register()) -> state().
set_bs_offset(#state{stream_module = StreamModule, stream = Stream0} = State0, OffsetReg) ->
    I1 = jit_aarch64_asm:str(OffsetReg, ?BS_OFFSET),
    State0#state{stream = StreamModule:append(Stream0, I1)}.

%%-----------------------------------------------------------------------------
%% @param State current state
%% @param SortedLines line information, sorted by offset
%% @doc Build labels and line tables and encode a function that returns it.
%% In this case, the function returns the effective address of what immediately
%% follows.
%% @end
%% @return New state
%%-----------------------------------------------------------------------------
-spec return_labels_and_lines(state(), [{non_neg_integer(), non_neg_integer()}]) -> state().
return_labels_and_lines(
    #state{
        stream_module = StreamModule,
        stream = Stream0,
        labels = Labels
    } = State,
    SortedLines
) ->
    SortedLabels = lists:keysort(2, [
        {Label, LabelOffset}
     || {Label, LabelOffset} <- maps:to_list(Labels), is_integer(Label)
    ]),

    %% DEBUG canary: the only legitimate caller is C metadata code calling
    %% entry_point(NULL, NULL, NULL); a rogue branch (e.g. jump-table slot 0
    %% reached from generated code) arrives with x0 /= 0 and traps here.
    I0a = jit_aarch64_asm:cbz(r0, 8),
    I0b = jit_aarch64_asm:brk(16#BAD),
    I1 = jit_aarch64_asm:adr(r0, 8),
    I2 = jit_aarch64_asm:ret(),
    LabelsTable = <<<<Label:16, Offset:32>> || {Label, Offset} <- SortedLabels>>,
    LinesTable = <<<<Line:16, Offset:32>> || {Line, Offset} <- SortedLines>>,
    Stream1 = StreamModule:append(
        Stream0,
        <<I0a/binary, I0b/binary, I1/binary, I2/binary, (length(SortedLabels)):16,
            LabelsTable/binary, (length(SortedLines)):16, LinesTable/binary>>
    ),
    State#state{stream = Stream1}.

-include("jit_prim_pure.hrl").
-include("jit_prim_module.hrl").
-include("jit_prim_x_regs.hrl").

reg_bit(r0) -> ?REG_BIT_R0;
reg_bit(r1) -> ?REG_BIT_R1;
reg_bit(r2) -> ?REG_BIT_R2;
reg_bit(r3) -> ?REG_BIT_R3;
reg_bit(r4) -> ?REG_BIT_R4;
reg_bit(r5) -> ?REG_BIT_R5;
reg_bit(r6) -> ?REG_BIT_R6;
reg_bit(r7) -> ?REG_BIT_R7;
reg_bit(r8) -> ?REG_BIT_R8;
reg_bit(r9) -> ?REG_BIT_R9;
reg_bit(r10) -> ?REG_BIT_R10;
reg_bit(r11) -> ?REG_BIT_R11;
reg_bit(r12) -> ?REG_BIT_R12;
reg_bit(r13) -> ?REG_BIT_R13;
reg_bit(r14) -> ?REG_BIT_R14;
reg_bit(r15) -> ?REG_BIT_R15;
reg_bit(r16) -> ?REG_BIT_R16;
reg_bit(r17) -> ?REG_BIT_R17;
reg_bit(r19) -> ?REG_BIT_R19;
reg_bit(r20) -> ?REG_BIT_R20;
reg_bit(r21) -> ?REG_BIT_R21;
reg_bit(r25) -> ?REG_BIT_R25;
reg_bit(r26) -> ?REG_BIT_R26;
reg_bit(r27) -> ?REG_BIT_R27;
reg_bit(r28) -> ?REG_BIT_R28.

%%-----------------------------------------------------------------------------
%% @doc Add a label at the current offset
%% @end
%% @param State current backend state
%% @param Label the label number or reference
%% @return Updated backend state
%%-----------------------------------------------------------------------------
-spec add_label(state(), integer() | reference()) -> state().
add_label(#state{} = StateP, Label) ->
    #state{stream_module = StreamModule, stream = Stream, regs = Regs0} =
        State =
        pending_flush_label(StateP, Label),
    Offset = StreamModule:offset(Stream),
    Regs1 = jit_regs:invalidate_all(Regs0),
    State1 = add_label(State#state{regs = Regs1}, Label, Offset),
    maybe_emit_loop_preload(State1, Label).

%% Loop-header residency (cold entry): when a label is a direct call
%% target (function entry / loop header, per pass A), its live-in set is
%% small and no forward branch targets it, preload those x registers right
%% after the label. The body then compiles against the cached bindings and
%% backward call_only sites can reconcile and branch past the loads (hot
%% entry). Yield resumes and jump-table entries use the label itself, so
%% memory stays authoritative on every other path.
%%
%% x0-x3 are left out: they already are in their home registers at every
%% label, so preloading them would only copy them, at the label and again at
%% every backward call.
maybe_emit_loop_preload(#state{live_masks = undefined} = State, _Label) ->
    State;
maybe_emit_loop_preload(
    #state{live_masks = Masks, call_targets = CT, branches = Branches} = State0, Label
) when is_integer(Label) ->
    Mask = maps:get(Label, Masks, -1),
    Eligible =
        is_map_key(Label, CT) andalso
            Mask > 0 andalso Mask < 16#10000 andalso
            not maps:is_key(Label, Branches),
    Xs = [X || X <- lists:seq(0, 15), Mask band (1 bsl X) =/= 0],
    InMemory = [X || X <- Xs, X >= ?X_HOME_COUNT],
    case Eligible andalso length(Xs) =< 5 andalso InMemory =/= [] of
        true ->
            {State1, RevBindings, _Regs} = lists:foldl(
                fun(X, {Acc0, Bs, [Reg | Regs]}) ->
                    {move_to_native_register(Acc0, {x_reg, X}, Reg), [{X, Reg} | Bs], Regs}
                end,
                {State0, [], ?LOOP_PRELOAD_REGS},
                InMemory
            ),
            #state{stream_module = SM, stream = Stream1, loop_entries = LE} = State1,
            HotOffset = SM:offset(Stream1),
            Bindings = lists:reverse(RevBindings),
            State1#state{loop_entries = LE#{Label => {HotOffset, Bindings}}};
        false ->
            State0
    end;
maybe_emit_loop_preload(State, _Label) ->
    State.

%%-----------------------------------------------------------------------------
%% @doc Add a label at a specific offset
%% @end
%% @param State current backend state
%% @param Label the label number or reference
%% @param Offset the explicit offset for this label
%% @return Updated backend state
%%-----------------------------------------------------------------------------
-spec add_label(state(), integer() | reference(), integer()) -> state().
add_label(
    #state{} = StateP,
    Label,
    LabelOffset
) when is_integer(Label) ->
    #state{
        stream_module = StreamModule,
        stream = Stream0,
        jump_table_start = JumpTableStart,
        branches = Branches,
        labels = Labels
    } = State = pending_clear_all(forget_saved_lr(StateP)),
    % Patch the jump table entry immediately
    % Each b instruction is 4 bytes
    JumpTableEntryOffset = JumpTableStart + Label * 4,
    RelativeOffset = LabelOffset - JumpTableEntryOffset,
    BranchInstr = jit_aarch64_asm:b(RelativeOffset),
    Stream1 = StreamModule:replace(Stream0, JumpTableEntryOffset, BranchInstr),

    % Eagerly patch any branches targeting this label
    {Stream2, RemainingBranches} = patch_branches_for_label(
        StreamModule,
        Stream1,
        Label,
        LabelOffset,
        Branches
    ),

    State#state{
        stream = Stream2, branches = RemainingBranches, labels = Labels#{Label => LabelOffset}
    };
add_label(#state{} = StateP, Label, Offset) ->
    #state{labels = Labels} = State = pending_clear_all(forget_saved_lr(StateP)),
    State#state{labels = Labels#{Label => Offset}}.

%% @doc Byte offset of the `x' register array within the Context struct.
%% Derived from ?X_REG so it tracks the codegen offset.
-spec dwarf_x_reg_offset() -> non_neg_integer().
dwarf_x_reg_offset() ->
    element(2, ?X_REG(0)).

%% @doc Record a type assertion for a VM x/y register. The assertion is
%% invalidated automatically by the same hooks that invalidate `regs` tracking
%% (writes to the VM register, C calls clobbering x regs, labels).
set_vm_record_type(#state{regs = Regs} = State, VmLoc, Type) ->
    State#state{regs = jit_regs:set_vm_type(Regs, VmLoc, Type)}.

%% @doc Look up the type assertion previously recorded for a VM x/y register.
get_vm_record_type(#state{regs = Regs}, VmLoc) ->
    jit_regs:get_vm_type(Regs, VmLoc).

-ifdef(JIT_DWARF).
%%-----------------------------------------------------------------------------
%% @doc Return the DWARF register number for the ctx parameter
%% @returns The DWARF register number of the pinned ctx register
%% @end
%%-----------------------------------------------------------------------------
-spec dwarf_ctx_register() -> non_neg_integer().
dwarf_ctx_register() ->
    dwarf_register_number(?CTX_REG).

%%-----------------------------------------------------------------------------
%% @doc Return the x registers that are in a CPU register, that never changes, and
%% not in memory
%% @returns List of x registers with their DWARF register number
%% @end
%%-----------------------------------------------------------------------------
-spec dwarf_x_reg_homes() -> [{non_neg_integer(), non_neg_integer()}].
dwarf_x_reg_homes() ->
    [{X, dwarf_register_number(x_home(X))} || X <- lists:seq(0, ?X_HOME_COUNT - 1)].

-spec dwarf_register_number(atom()) -> non_neg_integer().
dwarf_register_number(r0) -> 0;
dwarf_register_number(r1) -> 1;
dwarf_register_number(r2) -> 2;
dwarf_register_number(r3) -> 3;
dwarf_register_number(r4) -> 4;
dwarf_register_number(r5) -> 5;
dwarf_register_number(r6) -> 6;
dwarf_register_number(r7) -> 7;
dwarf_register_number(r8) -> 8;
dwarf_register_number(r9) -> 9;
dwarf_register_number(r10) -> 10;
dwarf_register_number(r11) -> 11;
dwarf_register_number(r12) -> 12;
dwarf_register_number(r13) -> 13;
dwarf_register_number(r14) -> 14;
dwarf_register_number(r15) -> 15;
dwarf_register_number(r16) -> 16;
dwarf_register_number(r17) -> 17;
dwarf_register_number(r19) -> 19;
dwarf_register_number(r20) -> 20;
dwarf_register_number(r21) -> 21;
%% x25-x28 are the home registers for VM x0-x3: see dwarf_x_reg_homes/0.
dwarf_register_number(r25) -> 25;
dwarf_register_number(r26) -> 26;
dwarf_register_number(r27) -> 27;
dwarf_register_number(r28) -> 28.
-endif.
