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

-module(jit_arm32).

-export([
    word_size/0,
    pending_flush_mask/2,
    new/3,
    set_live_masks/2,
    supports_loop_residency/0,
    supports_select_val_ranges/0,
    get_list_head_tail/4,
    copy_array_elements/5,
    stream/1,
    offset/1,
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
    call_primitive_with_cp/3,
    return_if_not_equal_to_ctx/2,
    jump_to_label/2,
    jump_to_label_cond/3,
    add_deferred_stub/2,
    take_deferred_stubs/1,
    reset_regs_fresh/1,
    jump_to_continuation/2,
    jump_to_offset/2,
    if_block/3,
    if_else_block/4,
    shift_right/3,
    shift_right_arith/3,
    shift_left/3,
    move_to_vm_register/3,
    move_to_native_register/2,
    move_to_native_register/3,
    move_to_cp/2,
    return_to_cp_address/1,
    move_array_element/4,
    move_to_array_element/4,
    move_to_array_element/5,
    set_bs/2,
    get_bs/1,
    get_bs_offset/1,
    set_bs_offset/2,
    copy_to_native_register/2,
    get_array_element/3,
    increment_sp/2,
    set_continuation_to_label/2,
    set_continuation_to_offset/1,
    continuation_entry_point/1,
    get_module_index/1,
    get_module_catch_labels_base/1,
    get_module/1,
    get_cp_module/1,
    get_cp_offset/1,
    get_module_atom_index/2,
    get_module_literal/2,
    and_/3,
    or_/3,
    add/3,
    add_overflow/3,
    addsub_smallint_fused/4,
    sub/3,
    sub_overflow/3,
    mul/3,
    mul_overflow/3,
    supports_div/1,
    supports_fp/1,
    decrement_reductions_and_maybe_schedule_next/1,
    call_or_schedule_next/2,
    call_only_or_schedule_next/2,
    call_ext_with_cp_direct/4,
    call_ext_last_direct/5,
    call_fun_with_cp_direct/3,
    call_primitive_direct/3,
    heap_bump_alloc/2,
    read_avail_heap_memory/1,
    read_heap_fragments/1,
    read_shrink_probe_mismatch/1,
    allocate_frame_fast/2,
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
    dwarf_ctx_register/0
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
-define(ASSERT(Expr), ok).

%% ARM32 (AArch32 ARM mode) AAPCS32 ABI:
%%   - r0-r3: argument passing and return value (r0-r1 for 64-bit returns)
%%   - r4-r11: callee-saved (must preserve)
%%   - r12 (IP): intra-procedure-call scratch
%%   - r13 (SP), r14 (LR), r15 (PC): special purpose
%%
%% All ARM32 instructions are 32-bit (4 bytes). All registers are
%% directly accessible (no low-register restrictions like Thumb).
%% Branch instructions have +/-32MB range.

-type arm32_register() ::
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
    | r15.

-define(IS_GPR(Reg),
    (Reg =:= r0 orelse Reg =:= r1 orelse Reg =:= r2 orelse Reg =:= r3 orelse Reg =:= r4 orelse
        Reg =:= r5 orelse Reg =:= r6 orelse Reg =:= r7 orelse Reg =:= r8 orelse Reg =:= r9 orelse
        Reg =:= r10 orelse Reg =:= r11 orelse Reg =:= r12 orelse Reg =:= r13 orelse Reg =:= r14 orelse
        Reg =:= r15)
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
    literal_pool :: [{non_neg_integer(), arm32_register(), non_neg_integer()}],
    %% Register value tracking for optimization
    regs :: jit_regs:regs(),
    %% Write-through x-store elision (jit_backend_pending_impl.hrl): per-label
    %% live-in masks (jit_liveness pass A), pending stores
    %% (x index -> {stream offset, store width, cond depth}) and the current
    %% conditional-emission depth.
    live_masks = undefined :: undefined | #{non_neg_integer() => non_neg_integer()},
    pending_x = #{} ::
        #{non_neg_integer() => {non_neg_integer(), non_neg_integer(), non_neg_integer()}},
    cond_depth = 0 :: non_neg_integer(),
    %% Shared per-module callable stubs (see stub_ref/3): Key => label ref.
    stubs = #{} :: #{term() => reference()},
    %% Blocks deferred to the module tail (jit:flush_deferred_stubs/2):
    %% the cold arms outlined out of the fast paths, and the bodies of stubs.
    deferred_stubs = [] :: [{reference(), fun((state()) -> state())}]
}).

-type state() :: #state{}.
-type immediate() :: non_neg_integer().
-type vm_register() ::
    {x_reg, non_neg_integer()} | {y_reg, non_neg_integer()} | {ptr, arm32_register()}.
-type value() :: immediate() | vm_register() | arm32_register() | {ptr, arm32_register()}.
-type arg() :: ctx | jit_state | offset | value() | {free, value()} | {avm_int64_t, integer()}.

-type maybe_free_arm32_register() ::
    {free, arm32_register()} | arm32_register().

-type condition() ::
    {arm32_register(), '(uint)>', integer()}
    | {arm32_register(), '<', integer()}
    | {maybe_free_arm32_register(), '<', arm32_register()}
    | {integer(), '<', maybe_free_arm32_register()}
    | {maybe_free_arm32_register(), '==', arm32_register() | integer()}
    | {maybe_free_arm32_register(), '!=', arm32_register() | integer()}
    | {'(int)', maybe_free_arm32_register(), '==', integer()}
    | {'(int)', maybe_free_arm32_register(), '!=', arm32_register() | integer()}
    | {'(bool)', maybe_free_arm32_register(), '==', false}
    | {'(bool)', maybe_free_arm32_register(), '!=', false}
    | {'(unsigned)', maybe_free_arm32_register(), '<', arm32_register()}
    | {maybe_free_arm32_register(), '&', non_neg_integer(), '!=', integer()}
    | {{free, arm32_register()}, '==', {free, arm32_register()}}.

% ctx->e is 0x28
% ctx->x is 0x2C
%% Pinned-register convention: ctx (r7), jit_state (r10), the primitives
%% table (r9) and ctx->e (r8) live in callee-saved registers, seeded once
%% per C->native crossing by the dispatch loop (opcodesswitch.h), which also
%% takes ownership of saving r4-r10 — so generated code has NO entry
%% prologue/epilogue frame any more. C primitives preserve the pinned
%% registers per the AAPCS. r11 is deliberately NOT pinned: it is the ARM
%% frame pointer, and binding a register variable to it in the jit.c entry
%% shims is undefined behaviour (GCC drops surrounding memory updates).
%% hp is not pinned: inline heap allocation bumps ctx->heap.heap_ptr in
%% place, which needs no register of its own.
-define(CTX_REG, r7).
-define(NATIVE_INTERFACE_REG, r9).
%% ctx->e mutates (allocate/deallocate, GC): written back to ctx before
%% every C call and reloaded after calls that return, except around
%% primitives listed in jit_prim_pure.hrl.
-define(E_REG, r8).
-define(Y_REGS, {?CTX_REG, 16#28}).
%% ctx->heap: root at 0x4 (its ->next is the pending-fragment list) and
%% heap_ptr at 0xC. hp is not pinned on arm32, so it is loaded when needed.
-define(HEAP_ROOT, {?CTX_REG, 16#4}).
-define(HEAP_PTR, {?CTX_REG, 16#C}).
-define(HEAP_END, {?CTX_REG, 16#10}).
-define(SHRINK_PROBE_HEAP_END, {?CTX_REG, 16#DC}).
-define(X_REG(N), {?CTX_REG, 16#2C + (N * 4)}).
% ctx->cp is a 64-bit cp_t occupying two slots (little-endian targets):
% ?CP holds the low word, ?CP_MODULE holds the high word (Module*). arm32 sets
% AVM_CP_LOW_IS_NATIVE_PC, so the low word is the absolute native resume
% address, not a scaled offset -- a return is an indirect branch to it.
-define(CP, {?CTX_REG, 16#70}).
-define(CP_MODULE, {?CTX_REG, 16#74}).
%% fr bank lives in jit_state (jit_state->fr, loaded via the stack slot).
-define(JITSTATE_FR_OFFSET, 16#C).
-define(BS, {?CTX_REG, 16#78}).
-define(BS_OFFSET, {?CTX_REG, 16#7C}).
% These macros expect a register that contains the jit_state pointer
% (normally ?JITSTATE_REG, pinned in r10)
-define(JITSTATE_REG, r10).
-define(JITSTATE_MODULE(Reg), {Reg, 0}).
-define(JITSTATE_CONTINUATION(Reg), {Reg, 16#4}).
-define(JITSTATE_REDUCTIONCOUNT(Reg), {Reg, 16#8}).
%% The remaining reduction count lives in r11 for the whole native
%% invocation: the dispatch loop seeds it from jit_state->remaining_reductions
%% and declares r11 clobbered, so it is callee-saved across primitive calls
%% for free. It is the only pinned value that memory does NOT track on every
%% write -- decrementing it is a bare `subs' -- so it must be flushed back
%% wherever C can read it: before tail-calling a primitive (call_primitive_last)
%% and before the *_direct wrappers, whose jit_direct_continuation check reads
%% the count from memory. Never flushed AFTER a call: the primitive may have
%% written 0 itself to force a reschedule, and a late flush of our stale copy
%% would stomp that.
-define(REDUCTIONS_REG, r11).
-define(PRIMITIVE(N), {?NATIVE_INTERFACE_REG, N * 4}).
-define(MODULE_INDEX(ModuleReg), {ModuleReg, 0}).
-define(MODULE_CATCH_LABELS_BASE(ModuleReg), {ModuleReg, 4}).
%% NULL for a module pinned to emulated execution: its cp low word is a
%% bytecode offset << 2 and the return must go through the C fallback.
-define(MODULE_NATIVE_CODE(ModuleReg), {ModuleReg, 16#40}).
-define(MODULE_LOCAL_ATOMS_TABLE(ModuleReg), {ModuleReg, 16#70}).
-define(MODULE_IMPORTED_FUNCS(ModuleReg), {ModuleReg, 16#4C}).
%% module->literals_table, sizeof(struct LiteralEntry) and
%% literal_entry->cached_term (see _Static_assert in jit.c).
-define(MODULE_LITERALS_TABLE(ModuleReg), {ModuleReg, 16#5C}).
-define(LITERAL_ENTRY_SIZE, 12).
-define(LITERAL_ENTRY_CACHED_TERM, 8).
%% struct ModuleFunction: base.type, then the resolved target and its native
%% entry point. ModuleNativeFunction is enum FunctionType's value 7.
-define(MODULE_FUNCTION_TYPE(FuncReg), {FuncReg, 0}).
-define(MODULE_FUNCTION_TARGET(FuncReg), {FuncReg, 4}).
-define(MODULE_FUNCTION_ENTRY_POINT(FuncReg), {FuncReg, 8}).
-define(MODULE_NATIVE_FUNCTION_TYPE, 7).
%% cp_t is two terms wide on 32-bit (CP_SIZE_IN_TERMS).
-define(CP_SIZE_IN_TERMS, 2).

-define(JUMP_TABLE_ENTRY_SIZE, 4).

%% ARM32 register mappings

%% IP can be used as an additional scratch register
-define(IP_REG, r12).

-define(IS_SINT8_T(X), is_integer(X) andalso X >= -128 andalso X =< 127).
-define(IS_SINT32_T(X), is_integer(X) andalso X >= -16#80000000 andalso X < 16#80000000).
-define(IS_UINT8_T(X), is_integer(X) andalso X >= 0 andalso X =< 255).
-define(IS_UINT32_T(X), is_integer(X) andalso X >= 0 andalso X < 16#100000000).
-define(IS_SIGNED_OR_UNSIGNED_INT32_T(X),
    is_integer(X) andalso X >= -16#80000000 andalso X < 16#100000000
).

%% ARM32 (AArch32 ARM mode) register allocation:
%% - r0: context pointer (reserved)
%% - r1, r3: available (r1 saved/restored, r3 can be parameter)
%% - r2: parameter register (not available for scratch)
%% - r4-r11: callee-saved (saved/restored on entry/exit), all accessible
%% - r12: intra-procedure call scratch
%% - r13 (SP), r14 (LR), r15 (PC): special purpose
%% High registers (r8-r11) are fully accessible in ARM mode
-define(AVAILABLE_REGS, [r6, r5, r4, r3, r2, r1, r0]).
-define(PARAMETER_REGS, [r0, r1, r2, r3]).
-define(SCRATCH_REGS, [r6, r5, r4, r3, r2, r1, r0, r12]).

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

-define(AVAILABLE_REGS_MASK,
    (?REG_BIT_R6 bor ?REG_BIT_R5 bor ?REG_BIT_R4 bor
        ?REG_BIT_R3 bor ?REG_BIT_R2 bor ?REG_BIT_R1 bor ?REG_BIT_R0)
).
-define(SCRATCH_REGS_MASK,
    (?REG_BIT_R11 bor ?REG_BIT_R10 bor ?REG_BIT_R9 bor ?REG_BIT_R8 bor
        ?REG_BIT_R7 bor ?REG_BIT_R6 bor ?REG_BIT_R5 bor ?REG_BIT_R4 bor
        ?REG_BIT_R3 bor ?REG_BIT_R2 bor ?REG_BIT_R1 bor ?REG_BIT_R0 bor ?REG_BIT_R12)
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
word_size() -> 4.

%%-----------------------------------------------------------------------------
%% @doc Create a new backend state for provided variant, module and stream.
%% @end
%% @param Variant JIT variant to use (currently ?JIT_VARIANT_PIC)
%% @param StreamModule module to stream instructions
%% @param Stream stream state
%% @return New backend state
%%-----------------------------------------------------------------------------
-spec new(any(), module(), stream()) -> state().
new(Variant, StreamModule, Stream) ->
    #state{
        stream_module = StreamModule,
        stream = Stream,
        branches = #{},
        jump_table_start = 0,
        offset = StreamModule:offset(Stream),
        labels = #{},
        variant = Variant,
        literal_pool = [],
        regs = jit_regs:new(?AVAILABLE_REGS_MASK, 0)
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
%% @doc Register a block to be emitted at the module tail, and return the label
%% that reaches it. The block is the cold arm of one specific site, which
%% branches to it and which the block branches back to; keeping it out of line
%% leaves the hot path contiguous and emits it once however many conditions
%% select it.
%% @end
%%-----------------------------------------------------------------------------
-spec add_deferred_stub(state(), fun((state()) -> state())) -> {state(), reference()}.
add_deferred_stub(#state{deferred_stubs = DS} = State, BodyFun) ->
    Ref = make_ref(),
    {State#state{deferred_stubs = [{Ref, BodyFun} | DS]}, Ref}.

%%-----------------------------------------------------------------------------
%% @doc Get-or-register the per-module callable stub for Key. Unlike the blocks
%% of add_deferred_stub/2, the body is emitted once for all the sites, which
%% reach it with `bl' (bl_to_label/2) and save lr, as it holds the address the
%% code of the module returns to.
%% @end
%%-----------------------------------------------------------------------------
-spec stub_ref(state(), term(), fun((state()) -> state())) -> {state(), reference()}.
stub_ref(#state{stubs = Stubs} = State0, Key, BodyFun) ->
    case Stubs of
        #{Key := Ref} ->
            {State0, Ref};
        _ ->
            {State1, Ref} = add_deferred_stub(State0, BodyFun),
            {State1#state{stubs = Stubs#{Key => Ref}}, Ref}
    end.

%% @private Emit a bl to a (possibly not yet emitted) label; patched like
%% any other branch when the label is added.
-spec bl_to_label(state(), reference()) -> state().
bl_to_label(
    #state{stream_module = StreamModule, stream = Stream0, branches = Branches} = State, Label
) ->
    Offset = StreamModule:offset(Stream0),
    Stream1 = StreamModule:append(Stream0, jit_arm32_asm:bl(al, 0)),
    BrEntry = {Offset, branch_link},
    Branches1 = maps:update_with(Label, fun(L) -> [BrEntry | L] end, [BrEntry], Branches),
    State#state{stream = Stream1, branches = Branches1}.

-spec take_deferred_stubs(state()) -> {[{reference(), fun((state()) -> state())}], state()}.
take_deferred_stubs(#state{deferred_stubs = DS} = State) ->
    {lists:reverse(DS), State#state{deferred_stubs = []}}.

%%-----------------------------------------------------------------------------
%% @doc Reset register tracking to a fresh state, used at the head of an
%% outlined block: it is entered only by its site's branch, so it owns every
%% register and depends on none.
%% @end
%%-----------------------------------------------------------------------------
-spec reset_regs_fresh(state()) -> state().
reset_regs_fresh(#state{regs = Regs} = State) ->
    State#state{regs = jit_regs:set_masks(jit_regs:invalidate_all(Regs), ?AVAILABLE_REGS_MASK, 0)}.

%%-----------------------------------------------------------------------------
%% @doc Flush the current state, e.g. literal pools
%% @end
%% @param State current backend state
%% @return The flushed state
%%-----------------------------------------------------------------------------
-spec flush(state()) -> state().
flush(#state{} = State) ->
    flush_literal_pool(State).

%%-----------------------------------------------------------------------------
%% @doc Emit a debugger of breakpoint instruction. This is used for debugging
%% and not in production.
%% @end
%% @param State current backend state
%% @return The updated backend state
%%-----------------------------------------------------------------------------
-spec debugger(state()) -> state().
debugger(#state{stream_module = StreamModule, stream = Stream0} = State) ->
    Stream1 = StreamModule:append(Stream0, jit_arm32_asm:bkpt(0)),
    State#state{stream = Stream1}.

%% Native-register allocation bookkeeping (used_regs/1, available_regs/1,
%% free_native_registers/2, free_native_register/2, assert_all_native_free/1,
%% first_avail/1, mask_to_list/1, args_regs/1, prepare_call_scratch/1) is shared
%% across the register-based backends and flows through jit_regs.
-define(FIRST_AVAIL_REGS, ?AVAILABLE_REGS).

%% ldrd/strd move a doubleword through an even register and its successor, so
%% the pair has to be allocated together. Only r0/r2/r4 can start one here
%% (r6's successor r7 is ctx). Returns `none' when no pair is free, in which
%% case the caller emits the two-instruction-per-word form instead.
-define(REG_PAIRS, [{r0, r1}, {r2, r3}, {r4, r5}]).
-define(MASK_TO_LIST_REGS, ?FIRST_AVAIL_REGS).
-define(JITSTATE_ARG_REG, jit_state).
-include("jit_backend_regs_impl.hrl").
-include("jit_prim_pure.hrl").
-include("jit_backend_pending_impl.hrl").

%% Receive the per-label live-in x-register masks (jit_liveness pass A) and
%% activate write-through store elision. No loop-header residency on arm32.
set_live_masks(State, {Masks, _CallTargets}) ->
    State#state{live_masks = Masks}.

supports_loop_residency() -> false.

%% Capability marker: the generic layer coalesces consecutive OP_SELECT_VAL
%% values into ranges tested with a subtract and an unsigned bound compare
%% (see jit:op_select_val_int_ranges/5) on backends exporting this.
-spec supports_select_val_ranges() -> true.
supports_select_val_ranges() ->
    true.

%% ARM (A32) instructions are a fixed 4 bytes; an x-store is a single `str'.
pending_nop_bytes(4) -> jit_arm32_asm:nop().

%% The store is the last emitted 4-byte instruction.
pending_note_store(#state{stream_module = SM, stream = St} = State, X) ->
    pending_note_store(State, X, SM:offset(St) - 4).

%%-----------------------------------------------------------------------------
%% @doc Emit the jump table at the beginning of the module. Branches will be
%% updated afterwards with update_branches/1. Emit branches for labels from
%% 0 (special entry for lines and labels information) to LabelsCount included
%% (special entry for OP_INT_CALL_END).
%%
%% On this platform, each jump table entry is one 4-byte branch to the label.
%% ```
%% b <label>
%% ```
%%
%% @end
%% @param State current backend state
%% @param LabelsCount number of labels in the module.
%% @return Updated backend state
%%-----------------------------------------------------------------------------
-spec jump_table(state(), pos_integer()) -> state().
jump_table(#state{stream_module = StreamModule, stream = Stream0} = State, LabelsCount) ->
    JumpTableStart = StreamModule:offset(Stream0),
    jump_table0(State#state{jump_table_start = JumpTableStart}, 0, LabelsCount).

jump_table0(State, N, LabelsCount) when N > LabelsCount ->
    State;
jump_table0(
    #state{stream_module = StreamModule, stream = Stream0} = State,
    N,
    LabelsCount
) ->
    % Jump table entry: a branch placeholder, nothing else. No prologue: the
    % dispatch loop owns saving r4-r11 and the pinned registers are already
    % live, so the entry is one instruction wide like aarch64's.
    JumpEntry = <<16#FFFFFFFF:32>>,
    Stream1 = StreamModule:append(Stream0, JumpEntry),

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
            branch ->
                % ARM32 b has +/-32MB range, always fits
                jit_arm32_asm:b(al, Rel);
            branch_link ->
                jit_arm32_asm:bl(al, Rel);
            {cond_branch, CC} ->
                % ARM32 conditional branch also has +/-32MB range
                jit_arm32_asm:b(CC, Rel);
            {add_pc, Reg} ->
                % add(al, Reg, pc, offset) where pc = Offset + 8
                jit_arm32_asm:add(al, Reg, pc, Rel - 8)
        end,
    StreamModule:replace(Stream, Offset, NewInstr).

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
        labels = Labels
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
    State#state{stream = Stream1, branches = #{}}.

%%-----------------------------------------------------------------------------
%% @doc Generate code to load a primitive function pointer into a register
%% @param Primitive index to the primitive to call
%% @param TargetReg register to load the function pointer into
%% @return Binary instruction sequence
%%-----------------------------------------------------------------------------
-spec load_primitive_ptr(non_neg_integer(), arm32_register()) -> binary().
load_primitive_ptr(Primitive, TargetReg) ->
    case Primitive of
        0 ->
            jit_arm32_asm:ldr(al, TargetReg, {?NATIVE_INTERFACE_REG, 0});
        N when N * 4 =< 4095 ->
            jit_arm32_asm:ldr(al, TargetReg, {?NATIVE_INTERFACE_REG, N * 4});
        N ->
            % For very large primitive numbers, try encoding N*4 directly or fall back to N+shift
            NTimes4 = N * 4,
            case jit_arm32_asm:encode_imm(NTimes4) of
                {_, _} ->
                    I1 = jit_arm32_asm:mov(al, TargetReg, NTimes4),
                    I2 = jit_arm32_asm:ldr(al, TargetReg, {?NATIVE_INTERFACE_REG, TargetReg}),
                    <<I1/binary, I2/binary>>;
                false ->
                    case jit_arm32_asm:encode_imm(N) of
                        {_, _} ->
                            I1 = jit_arm32_asm:mov(al, TargetReg, N),
                            I2 = jit_arm32_asm:lsl(al, TargetReg, TargetReg, 2),
                            I3 = jit_arm32_asm:ldr(
                                al, TargetReg, {?NATIVE_INTERFACE_REG, TargetReg}
                            ),
                            <<I1/binary, I2/binary, I3/binary>>;
                        false ->
                            error({primitive_index_too_large, N})
                    end
            end
    end.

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
-spec call_primitive(state(), non_neg_integer(), [arg()]) -> {state(), arm32_register()}.
call_primitive(StateP, Primitive, Args0) ->
    %% Pinned-register convention: primitives read ctx and jit_state from
    %% r11/r10 and do not take them as parameters. (BIF/computed-pointer
    %% calls go through call_func_ptr directly and keep their ctx argument.)
    Args = [A || A <- Args0, A =/= ctx, A =/= jit_state],
    %% The callee reads ctx->x: any pending x store must stay.
    call_primitive0(pending_clear_all(StateP), Primitive, Args, reload).

%% As call_primitive/3, but without the post-call reload of the pinned e
%% register. The *_direct primitives may return another Context because this
%% process terminated, in which case ctx is already freed and reloading
%% ctx->e would read freed memory: the caller emits the reload itself, past
%% the untagged-result early-out (see direct_dispatch/3).
-spec call_primitive_no_reload(state(), non_neg_integer(), [arg()]) ->
    {state(), arm32_register()}.
call_primitive_no_reload(StateP, Primitive, Args0) ->
    Args = [A || A <- Args0, A =/= ctx, A =/= jit_state],
    call_primitive0(pending_clear_all(StateP), Primitive, Args, no_reload).

call_primitive0(
    #state{
        stream_module = StreamModule,
        stream = Stream0,
        regs = Regs0
    } = State,
    Primitive,
    Args,
    Mode0
) ->
    Available = jit_regs:available_regs(Regs0),
    Mode =
        case prim_pure(Primitive) of
            true -> pure;
            false -> Mode0
        end,
    case Available of
        0 ->
            call_func_ptr0(State, {primitive, Primitive}, Args, Mode);
        _ ->
            % Use an available register for loading the function pointer
            TempReg = first_avail(Available),
            TempBit = reg_bit(TempReg),
            PrepCall = load_primitive_ptr(Primitive, TempReg),
            Stream1 = StreamModule:append(Stream0, PrepCall),
            Regs1 = jit_regs:invalidate_reg(Regs0, TempReg),
            StateCall = State#state{
                stream = Stream1,
                regs = jit_regs:alloc_reg(Regs1, TempBit)
            },
            call_func_ptr0(StateCall, {free, TempReg}, Args, Mode)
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
call_primitive_last(StateP, Primitive, Args0) ->
    %% Pinned-register convention: drop ctx/jit_state from the arguments.
    Args = [A || A <- Args0, A =/= ctx, A =/= jit_state],
    %% Control leaves through the primitive, which reads ctx->x.
    call_primitive_last0(pending_clear_all(StateP), Primitive, Args).

call_primitive_last0(
    #state{
        stream_module = StreamModule,
        stream = Stream0
    } = State0,
    Primitive,
    Args
) ->
    % We need a register for the function pointer that should not be used as a parameter
    % Since we're not returning, we can use all scratch registers except
    % registers used for parameters
    #{temp := Temp, available_mask := AvailableRegs1, used_mask := UsedRegs} =
        prepare_call_scratch(Args),
    PrepCall = load_primitive_ptr(Primitive, Temp),
    Stream1 = StreamModule:append(Stream0, PrepCall),

    % Invalidate register cache for Temp since it now holds the function pointer,
    % not whatever value the cache may have recorded for it.
    Regs1 = jit_regs:invalidate_reg(State0#state.regs, Temp),
    State1 = State0#state{
        stream = Stream1,
        regs = jit_regs:set_masks(Regs1, AvailableRegs1, UsedRegs)
    },

    % Preprocess offset special arg
    Args1 = lists:map(
        fun(Arg) ->
            case Arg of
                offset -> StreamModule:offset(Stream1);
                _ -> Arg
            end
        end,
        Args
    ),

    % Handle arguments differently for 5+ arguments - use direct call without register preservation
    State4 =
        case Args1 of
            [Arg1, Arg2, Arg3, Arg4, Arg5 | Arg6L] ->
                State2 =
                    case Arg6L of
                        [Arg6] ->
                            set_stack_args(State1, Arg5, Arg6);
                        [] ->
                            set_stack_args(State1, Arg5, undefined)
                    end,
                State3 = set_registers_args(State2, [Arg1, Arg2, Arg3, Arg4], 8),

                % Save lr around the call (ip pads to 8-byte alignment),
                % write e back to ctx, call, then return to the C dispatcher.
                #state{stream = Stream2b} = emit_reductions_flush(emit_e_writeback(State3)),
                PushLR = jit_arm32_asm:push([r12, lr]),
                Call = jit_arm32_asm:blx(al, Temp),
                Stream3 = StreamModule:append(
                    Stream2b, <<PushLR/binary, Call/binary>>
                ),
                % Deallocate stack space that was allocated for 5+ arguments
                % and return to the dispatcher (pop lr into pc).
                PopLR = jit_arm32_asm:pop([r12, lr]),
                DeallocateArgs = jit_arm32_asm:add(al, sp, sp, 8),
                Ret = jit_arm32_asm:bx(al, lr),
                Stream5 = StreamModule:append(
                    Stream3, <<PopLR/binary, DeallocateArgs/binary, Ret/binary>>
                ),
                State3#state{stream = Stream5};
            _ ->
                % For 4 or fewer args, use tail call
                State2 = set_registers_args(State1, Args1, 0),
                tail_call_with_jit_state_registers_only(
                    emit_reductions_flush(emit_e_writeback(State2)), Temp
                )
        end,
    State5 = State4#state{
        regs = jit_regs:set_masks(
            jit_regs:unreachable(State4#state.regs), ?AVAILABLE_REGS_MASK, 0
        )
    },
    flush_literal_pool(State5).

%%-----------------------------------------------------------------------------
%% @doc Tail call to address in register, restoring prolog registers including
%% jit_state in r1. Only use when target function expects jit_state as second parameter.
%% @end
%% @param State current backend state
%% @param Reg register containing the target address
%% @return Updated backend state
%%-----------------------------------------------------------------------------
tail_call_with_jit_state_registers_only(
    #state{
        stream_module = StreamModule,
        stream = Stream0
    } = State,
    Reg
) ->
    % No frame: lr still holds the C dispatcher return address (calls save
    % and restore it), so a plain indirect branch tail-calls the primitive,
    % which returns straight to the dispatcher.
    Code = jit_arm32_asm:bx(al, Reg),
    Stream1 = StreamModule:append(Stream0, Code),
    State#state{stream = Stream1}.

%%-----------------------------------------------------------------------------
%% @doc Emit a return of a value if it's not equal to ctx.
%% This logic is used to break out to the scheduler, typically after signal
%% messages have been processed.
%% @end
%% @param State current backend state
%% @param Reg register to compare to (should be {free, Reg} as it's always freed)
%% @return Updated backend state
%%-----------------------------------------------------------------------------
return_if_not_equal_to_ctx(
    #state{
        stream_module = StreamModule,
        stream = Stream0,
        regs = Regs0
    } = State,
    {free, Reg}
) ->
    I1 = jit_arm32_asm:cmp(al, Reg, ?CTX_REG),
    I3 =
        case Reg of
            % Return value is already in r0
            r0 -> <<>>;
            % Move to r0 (return register)
            _ -> jit_arm32_asm:mov(al, r0, Reg)
        end,
    I4 = jit_arm32_asm:bx(al, lr),
    I2 = jit_arm32_asm:b(eq, 4 + byte_size(I3) + byte_size(I4)),
    Stream1 = StreamModule:append(Stream0, <<I1/binary, I2/binary, I3/binary, I4/binary>>),
    RegBit = reg_bit(Reg),
    State#state{
        stream = Stream1,
        regs = jit_regs:free_reg(Regs0, RegBit)
    }.

%%-----------------------------------------------------------------------------
%% @doc Emit a jump to a label. The offset of the relocation is saved and will
%% be updated with `update_branches/1`.
%% @end
%% @param State current backend state
%% @param Label to jump to
%% @return Updated backend state
%%-----------------------------------------------------------------------------
jump_to_label(StateP, Label) ->
    %% Pendings the target may read from memory keep their store.
    jump_to_label0(pending_filter_label(StateP, Label), Label).

jump_to_label0(
    #state{stream_module = StreamModule, stream = Stream0, labels = Labels} = State0, Label
) ->
    LabelLookupResult =
        case Labels of
            #{Label := LabelOffset} -> {Label, LabelOffset};
            _ -> false
        end,
    Offset = StreamModule:offset(Stream0),
    {State1, CodeBlock} = branch_to_label_code(State0, Offset, Label, LabelLookupResult),
    Stream1 = StreamModule:append(Stream0, CodeBlock),
    %% After unconditional jump, register tracking is dead until next label
    State2 = State1#state{stream = Stream1, regs = jit_regs:unreachable(State1#state.regs)},
    flush_literal_pool(State2).

%% @doc Emit an unconditional branch to an absolute offset.
-spec jump_to_offset(state(), non_neg_integer()) -> state().
jump_to_offset(StateP, TargetOffset) ->
    %% Entering a shared (tail-cached) block that reads ctx->x: pendings stay.
    #state{stream_module = StreamModule, stream = Stream0} =
        State = pending_clear_all(StateP),
    Offset = StreamModule:offset(Stream0),
    CodeBlock = branch_to_offset_code(State, Offset, TargetOffset),
    Stream1 = StreamModule:append(Stream0, CodeBlock),
    State2 = State#state{stream = Stream1, regs = jit_regs:unreachable(State#state.regs)},
    flush_literal_pool(State2).

%%-----------------------------------------------------------------------------
%% @doc Jump to address in continuation pointer register
%% The continuation points to a function prologue, so we need to compute
%% the target address using PIC and use function epilogue to jump.
%% @end
%% @param State current backend state
%% @param {free, OffsetReg} register containing the offset value
%% @return Updated backend state
%%-----------------------------------------------------------------------------
jump_to_continuation(StateP, {free, OffsetReg}) ->
    jump_to_continuation0(pending_clear_all(StateP), {free, OffsetReg}).

jump_to_continuation0(
    #state{
        stream_module = StreamModule,
        stream = Stream0,
        regs = Regs0,
        offset = BaseOffset
    } = State0,
    {free, OffsetReg}
) ->
    Available = jit_regs:available_regs(Regs0),
    Temp = first_avail(Available),
    % ARM32 PIC implementation:
    % 1. Use mov(al, Temp, pc) to read PC (gives current instruction address + 8)
    % 2. Add PC to OffsetReg to get intermediate value
    % 3. Load base offset immediate into temp
    % 4. Add base offset to get final target address
    % 5. Use function epilogue pattern to jump

    MovPCOffset = StreamModule:offset(Stream0),
    % mov Temp, pc gives MovPCOffset + 8
    I1 = jit_arm32_asm:mov(al, Temp, pc),

    % Add PC to OffsetReg: OffsetReg = OffsetReg + Temp
    I2 = jit_arm32_asm:add(al, OffsetReg, OffsetReg, Temp),

    Stream1 = StreamModule:append(Stream0, <<I1/binary, I2/binary>>),

    % Calculate what we need to add: BaseOffset - (MovPCOffset + 8)
    ImmediateValue = BaseOffset - MovPCOffset - 8,

    % Generate mov_immediate to load the calculated base offset into Temp
    State1 = mov_immediate(State0#state{stream = Stream1}, Temp, ImmediateValue),

    % Add base offset to get final target address: OffsetReg = OffsetReg + Temp
    I3 = jit_arm32_asm:add(al, OffsetReg, OffsetReg, Temp),

    % No frame: the pinned registers stay live across this native jump and
    % lr still holds the C dispatcher return address.
    I7 = jit_arm32_asm:bx(al, OffsetReg),

    Code = <<I3/binary, I7/binary>>,
    Stream2 = StreamModule:append(State1#state.stream, Code),
    % Free all registers as this is a terminal instruction
    State2 = State1#state{
        stream = Stream2,
        regs = jit_regs:set_masks(
            jit_regs:unreachable(State1#state.regs), ?AVAILABLE_REGS_MASK, 0
        )
    },
    flush_literal_pool(State2).

branch_to_offset_code(_State, Offset, TargetOffset) ->
    % ARM32 b has +/-32MB range, always use direct branch
    Rel = TargetOffset - Offset,
    jit_arm32_asm:b(al, Rel).

branch_to_label_code(State, Offset, Label, {Label, LabelOffset}) ->
    CodeBlock = branch_to_offset_code(State, Offset, LabelOffset),
    {State, CodeBlock};
branch_to_label_code(
    #state{branches = Branches} = State0, Offset, Label, false
) ->
    % ARM32 b has +/-32MB range, emit a placeholder and add relocation
    CodeBlock = <<16#FFFFFFFF:32>>,
    ExistingBrs = maps:get(Label, Branches, []),
    State1 = State0#state{branches = Branches#{Label => [{Offset, branch} | ExistingBrs]}},
    {State1, CodeBlock}.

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
            {NewAccState, CC, ReplaceDelta} = if_block_cond(AccState, Cond),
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
            NewBranchInstr = jit_arm32_asm:b(CC, BranchOffset),
            StreamModule:replace(AccStream, ReplacementOffset, NewBranchInstr)
        end,
        Stream2,
        Replacements
    ),
    MergedRegs = jit_regs:merge(
        State1#state.regs, State2#state.regs, ?AVAILABLE_REGS_MASK
    ),
    State2#state{stream = Stream3, regs = MergedRegs};
if_block(
    #state{stream_module = StreamModule, stream = Stream0} = State0,
    Cond,
    BlockFn
) ->
    Offset = StreamModule:offset(Stream0),
    {State1, CC, BranchInstrOffset} = if_block_cond(State0, Cond),
    State2 = pending_exit_cond(BlockFn(pending_enter_cond(State1))),
    Stream2 = State2#state.stream,
    OffsetAfter = StreamModule:offset(Stream2),
    %% Patch the conditional branch instruction to jump to the end of the block
    BranchOffset = OffsetAfter - (Offset + BranchInstrOffset),
    NewBranchInstr = jit_arm32_asm:b(CC, BranchOffset),
    Stream3 = StreamModule:replace(Stream2, Offset + BranchInstrOffset, NewBranchInstr),
    MergedRegs = jit_regs:merge(
        State1#state.regs, State2#state.regs, ?AVAILABLE_REGS_MASK
    ),
    State2#state{stream = Stream3, regs = MergedRegs}.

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
    {State1, CC, BranchInstrOffset} = if_block_cond(State0, Cond),
    State2 = pending_exit_cond(BlockTrueFn(pending_enter_cond(State1))),
    Stream2 = State2#state.stream,
    %% Emit unconditional branch to skip the else block (will be replaced)
    ElseJumpOffset = StreamModule:offset(Stream2),
    ?ASSERT(byte_size(jit_arm32_asm:b(al, 0)) =:= 4),
    ElseJumpInstr = <<16#FFFFFFFF:32>>,
    Stream3 = StreamModule:append(Stream2, ElseJumpInstr),
    %% Else block starts here.
    OffsetAfter = StreamModule:offset(Stream3),
    %% Patch the conditional branch to jump to the else block
    ElseBranchOffset = OffsetAfter - (Offset + BranchInstrOffset),
    NewBranchInstr = jit_arm32_asm:b(CC, ElseBranchOffset),
    Stream4 = StreamModule:replace(Stream3, Offset + BranchInstrOffset, NewBranchInstr),
    %% Build the else block
    StateElse = State2#state{
        stream = Stream4,
        regs = State1#state.regs
    },
    State3 = pending_exit_cond(BlockFalseFn(pending_enter_cond(StateElse))),
    Stream5 = State3#state.stream,
    OffsetFinal = StreamModule:offset(Stream5),
    %% Patch the unconditional branch to jump to the end
    FinalJumpOffset = OffsetFinal - ElseJumpOffset,
    NewElseJumpInstr = jit_arm32_asm:b(al, FinalJumpOffset),
    Stream6 = StreamModule:replace(Stream5, ElseJumpOffset, NewElseJumpInstr),
    MergedRegs = jit_regs:merge(
        State2#state.regs, State3#state.regs, ?AVAILABLE_REGS_MASK
    ),
    State3#state{stream = Stream6, regs = MergedRegs}.

%%-----------------------------------------------------------------------------
%% @doc Emit a single conditional branch to a label, taken exactly when Cond
%% holds (the happy path falls through). This is the fused form of
%% `if_block(Cond, fun(S) -> jump_to_label(S, Label) end)': instead of a
%% skip-branch over an unconditional jump (two branches), it emits the compare
%% and one conditional branch straight to Label.
%%
%% `if_block_cond' already lays down the compare followed by a `b(SkipCC, 0)'
%% placeholder, where SkipCC is taken when Cond is *false* (it skips the block).
%% We invert it to TakeCC (taken when Cond is true) and retarget the branch at
%% the label. ARM32 conditional branches reach +/-32MB, so the single-branch
%% form is always encodable — no range fallback is needed. `{'and', _}' guards
%% keep the two-branch if_block form.
%% @end
%%-----------------------------------------------------------------------------
-spec jump_to_label_cond(state(), condition() | {'and', [condition()]}, integer() | reference()) ->
    state().
jump_to_label_cond(State0, {'and', _} = Cond, Label) ->
    if_block(State0, Cond, fun(BSt0) -> jump_to_label(BSt0, Label) end);
jump_to_label_cond(State0, Cond, Label) ->
    %% Commit the label's live-in stores before the branch so the taken edge
    %% sees them (committing early is safe on the fall-through edge too).
    #state{stream_module = StreamModule} = State1 = pending_filter_label(State0, Label),
    Offset0 = StreamModule:offset(State1#state.stream),
    {State2, SkipCC, BranchInstrOffset} = if_block_cond(State1, Cond),
    TakeCC = invert_cc(SkipCC),
    BranchOffset = Offset0 + BranchInstrOffset,
    #state{stream = Stream0, labels = Labels, branches = Branches} = State2,
    State3 =
        case Labels of
            #{Label := LabelOffset} ->
                Rel = LabelOffset - BranchOffset,
                NewInstr = jit_arm32_asm:b(TakeCC, Rel),
                Stream1 = StreamModule:replace(Stream0, BranchOffset, NewInstr),
                State2#state{stream = Stream1};
            _ ->
                ExistingBrs = maps:get(Label, Branches, []),
                State2#state{
                    branches = Branches#{
                        Label => [{BranchOffset, {cond_branch, TakeCC}} | ExistingBrs]
                    }
                }
        end,
    % A chain of conditional branches (a long select_val, say) emits thousands
    % of bytes without ever reaching a terminal instruction, which is where the
    % pool would otherwise be flushed. Check here too, or the pending literals
    % end up out of reach of their own ldr.
    maybe_flush_literal_pool(State3).

%% ARM condition-code inversion: flips the low bit of the 4-bit encoding.
-spec invert_cc(jit_arm32_asm:cc()) -> jit_arm32_asm:cc().
invert_cc(eq) -> ne;
invert_cc(ne) -> eq;
invert_cc(cs) -> cc;
invert_cc(cc) -> cs;
invert_cc(mi) -> pl;
invert_cc(pl) -> mi;
invert_cc(vs) -> vc;
invert_cc(vc) -> vs;
invert_cc(hi) -> ls;
invert_cc(ls) -> hi;
invert_cc(ge) -> lt;
invert_cc(lt) -> ge;
invert_cc(gt) -> le;
invert_cc(le) -> gt.

-spec if_block_cond(state(), condition()) ->
    {state(), jit_arm32_asm:cc(), non_neg_integer()}.
%% smallint_fused_fail: flags set by a preceding addsub_smallint_fused; Z is
%% set iff both operands were small integers and the result is in range. Run the
%% block (the cold arm) when they were not; skip it (branch) when they were.
if_block_cond(
    #state{stream_module = StreamModule, stream = Stream0} = State0, smallint_fused_fail
) ->
    I = jit_arm32_asm:b(eq, 0),
    Stream1 = StreamModule:append(Stream0, I),
    {State0#state{stream = Stream1}, eq, 0};
%% overflow_set: flags set by a preceding adds/subs; run the block when V
%% (signed overflow) is set, skip it (branch) when overflow is clear.
if_block_cond(#state{stream_module = StreamModule, stream = Stream0} = State0, overflow_set) ->
    I = jit_arm32_asm:b(vc, 0),
    Stream1 = StreamModule:append(Stream0, I),
    {State0#state{stream = Stream1}, vc, 0};
%% mul_overflow_set: flags set by a preceding mul_overflow (cmp Hi, sign): EQ
%% iff the product fits. Run the block (bignum fallback) when it does NOT fit;
%% skip it (branch) when it fits (eq).
if_block_cond(#state{stream_module = StreamModule, stream = Stream0} = State0, mul_overflow_set) ->
    I = jit_arm32_asm:b(eq, 0),
    Stream1 = StreamModule:append(Stream0, I),
    {State0#state{stream = Stream1}, eq, 0};
%% Handle {Reg, '(uint)>', Val}: unsigned compare, skip the block when Reg is
%% lower or same. Val is loaded into a temp when it is not an ARM rotated
%% immediate.
if_block_cond(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State0,
    {RegOrTuple, '(uint)>', Val}
) when is_integer(Val) ->
    Reg =
        case RegOrTuple of
            {free, Reg0} -> Reg0;
            RegOrTuple -> RegOrTuple
        end,
    Offset0 = StreamModule:offset(Stream0),
    {State1, CmpRhs} =
        case jit_arm32_asm:encode_imm(Val) of
            false ->
                Temp = first_avail(jit_regs:available_regs(Regs0)),
                StateT = mov_immediate(State0, Temp, Val),
                {StateT#state{regs = jit_regs:invalidate_reg(StateT#state.regs, Temp)}, Temp};
            _ ->
                {State0, Val}
        end,
    Stream1 = State1#state.stream,
    Offset1 = StreamModule:offset(Stream1),
    I1 = jit_arm32_asm:cmp(al, Reg, CmpRhs),
    I2 = jit_arm32_asm:b(ls, 0),
    Stream2 = StreamModule:append(Stream1, <<I1/binary, I2/binary>>),
    State2 = if_block_free_reg(RegOrTuple, State1),
    State3 = State2#state{stream = Stream2},
    {State3, ls, Offset1 - Offset0 + byte_size(I1)};
%% Handle {Val, '<', Reg} which means "Val < Reg" or "Reg > Val"
%% For immediate value 0-255
if_block_cond(
    #state{stream_module = StreamModule, stream = Stream0} = State0,
    {Val, '<', RegOrTuple}
) when is_integer(Val), Val >= 0, Val =< 255 ->
    Reg =
        case RegOrTuple of
            {free, Reg0} -> Reg0;
            RegOrTuple -> RegOrTuple
        end,
    I1 = jit_arm32_asm:cmp(al, Reg, Val),
    %% Branch if less than or equal (to skip the block when Val >= Reg)
    I2 = jit_arm32_asm:b(le, 0),
    Code = <<I1/binary, I2/binary>>,
    Stream1 = StreamModule:append(Stream0, Code),
    State1 = if_block_free_reg(RegOrTuple, State0),
    State2 = State1#state{stream = Stream1},
    {State2, le, byte_size(I1)};
%% Handle {Val, '<', Reg} for values > 255, need to load into temp register
if_block_cond(
    #state{stream_module = StreamModule, stream = Stream0} = State0,
    {Val, '<', RegOrTuple}
) when is_integer(Val) ->
    Reg =
        case RegOrTuple of
            {free, Reg0} -> Reg0;
            RegOrTuple -> RegOrTuple
        end,
    Offset0 = StreamModule:offset(Stream0),
    {State1, CmpRhs, Borrowed} = cmp_operand(State0, Val),
    Stream1 = State1#state.stream,
    Offset1 = StreamModule:offset(Stream1),
    I1 = jit_arm32_asm:cmp(al, Reg, CmpRhs),
    %% Branch if less than or equal (to skip the block when Val >= Reg)
    I2 = jit_arm32_asm:b(le, 0),
    Code = <<I1/binary, I2/binary>>,
    Stream2 = StreamModule:append(Stream1, Code),
    State2 = if_block_free_reg(RegOrTuple, State1),
    State3 = release_cmp_operand(State2#state{stream = Stream2}, Borrowed),
    {State3, le, Offset1 - Offset0 + byte_size(I1)};
if_block_cond(
    #state{stream_module = StreamModule, stream = Stream0} = State0, {RegOrTuple, '<', 0}
) ->
    Reg =
        case RegOrTuple of
            {free, Reg0} -> Reg0;
            RegOrTuple -> RegOrTuple
        end,
    %% Compare register with 0
    I1 = jit_arm32_asm:cmp(al, Reg, 0),
    %% Branch if positive (N flag clear)
    CC = pl,
    ?ASSERT(byte_size(jit_arm32_asm:b(pl, 0)) =:= 4),
    Stream1 = StreamModule:append(Stream0, <<I1/binary, 16#FFFFFFFF:32>>),
    State1 = if_block_free_reg(RegOrTuple, State0),
    State2 = State1#state{stream = Stream1},
    {State2, CC, byte_size(I1)};
if_block_cond(
    #state{stream_module = StreamModule, stream = Stream0} = State0,
    {RegOrTuple, '<', Val}
) when is_integer(Val), Val >= 0, Val =< 255 ->
    Reg =
        case RegOrTuple of
            {free, Reg0} -> Reg0;
            RegOrTuple -> RegOrTuple
        end,
    I1 = jit_arm32_asm:cmp(al, Reg, Val),
    % ge = greater than or equal
    CC = ge,
    ?ASSERT(byte_size(jit_arm32_asm:b(CC, 0)) =:= 4),
    Stream1 = StreamModule:append(Stream0, <<I1/binary, 16#FFFFFFFF:32>>),
    State1 = if_block_free_reg(RegOrTuple, State0),
    State2 = State1#state{stream = Stream1},
    {State2, CC, byte_size(I1)};
if_block_cond(
    #state{stream_module = StreamModule, stream = Stream0} = State0,
    {RegOrTuple, '<', Val}
) when is_integer(Val) ->
    Reg =
        case RegOrTuple of
            {free, Reg0} -> Reg0;
            RegOrTuple -> RegOrTuple
        end,
    Offset0 = StreamModule:offset(Stream0),
    {State1, CmpRhs, Borrowed} = cmp_operand(State0, Val),
    Stream1 = State1#state.stream,
    Offset1 = StreamModule:offset(Stream1),
    I1 = jit_arm32_asm:cmp(al, Reg, CmpRhs),
    % ge = greater than or equal
    CC = ge,
    ?ASSERT(byte_size(jit_arm32_asm:b(CC, 0)) =:= 4),
    Stream2 = StreamModule:append(Stream1, <<I1/binary, 16#FFFFFFFF:32>>),
    State2 = if_block_free_reg(RegOrTuple, State1),
    State3 = release_cmp_operand(State2#state{stream = Stream2}, Borrowed),
    {State3, CC, Offset1 - Offset0 + byte_size(I1)};
if_block_cond(
    #state{stream_module = StreamModule, stream = Stream0} = State0,
    {'(unsigned)', RegOrTuple, '<', RegB}
) when is_atom(RegB) ->
    Reg =
        case RegOrTuple of
            {free, Reg0} -> Reg0;
            RegOrTuple -> RegOrTuple
        end,
    I1 = jit_arm32_asm:cmp(al, Reg, RegB),
    % cs (aka hs) = greater than or equal, unsigned
    CC = cs,
    ?ASSERT(byte_size(jit_arm32_asm:b(CC, 0)) =:= 4),
    Stream1 = StreamModule:append(Stream0, <<I1/binary, 16#FFFFFFFF:32>>),
    State1 = if_block_free_reg(RegOrTuple, State0),
    State2 = State1#state{stream = Stream1},
    {State2, CC, byte_size(I1)};
if_block_cond(
    #state{stream_module = StreamModule, stream = Stream0} = State0,
    {RegOrTuple, '<', RegB}
) when is_atom(RegB) ->
    Reg =
        case RegOrTuple of
            {free, Reg0} -> Reg0;
            RegOrTuple -> RegOrTuple
        end,
    I1 = jit_arm32_asm:cmp(al, Reg, RegB),
    % ge = greater than or equal
    CC = ge,
    ?ASSERT(byte_size(jit_arm32_asm:b(CC, 0)) =:= 4),
    Stream1 = StreamModule:append(Stream0, <<I1/binary, 16#FFFFFFFF:32>>),
    State1 = if_block_free_reg(RegOrTuple, State0),
    State2 = State1#state{stream = Stream1},
    {State2, CC, byte_size(I1)};
if_block_cond(
    #state{stream_module = StreamModule, stream = Stream0} = State0, {RegOrTuple, '==', 0}
) ->
    Reg =
        case RegOrTuple of
            {free, Reg0} -> Reg0;
            RegOrTuple -> RegOrTuple
        end,
    %% Compare register with 0
    I1 = jit_arm32_asm:cmp(al, Reg, 0),
    %% Branch if not equal
    CC = ne,
    ?ASSERT(byte_size(jit_arm32_asm:b(CC, 0)) =:= 4),
    Stream1 = StreamModule:append(Stream0, <<I1/binary, 16#FFFFFFFF:32>>),
    State1 = if_block_free_reg(RegOrTuple, State0),
    State2 = State1#state{stream = Stream1},
    {State2, CC, byte_size(I1)};
%% Delegate (int) forms to regular forms since we only have 32-bit words
if_block_cond(State, {'(int)', RegOrTuple, '==', 0}) ->
    if_block_cond(State, {RegOrTuple, '==', 0});
if_block_cond(State, {'(int)', RegOrTuple, '==', Val}) when is_integer(Val) ->
    if_block_cond(State, {RegOrTuple, '==', Val});
if_block_cond(
    #state{stream_module = StreamModule, stream = Stream0} = State0,
    {RegOrTuple, '!=', Val}
) when (is_integer(Val) andalso Val >= 0 andalso Val =< 255) orelse ?IS_GPR(Val) ->
    Reg =
        case RegOrTuple of
            {free, Reg0} -> Reg0;
            RegOrTuple -> RegOrTuple
        end,
    I1 = jit_arm32_asm:cmp(al, Reg, Val),
    CC = eq,
    ?ASSERT(byte_size(jit_arm32_asm:b(CC, 0)) =:= 4),
    Stream1 = StreamModule:append(Stream0, <<I1/binary, 16#FFFFFFFF:32>>),
    State1 = if_block_free_reg(RegOrTuple, State0),
    State2 = State1#state{stream = Stream1},
    {State2, CC, byte_size(I1)};
if_block_cond(State, {'(int)', RegOrTuple, '!=', Val}) when
    is_integer(Val) orelse ?IS_GPR(Val)
->
    if_block_cond(State, {RegOrTuple, '!=', Val});
if_block_cond(
    #state{stream_module = StreamModule, stream = Stream0} = State0,
    {RegOrTuple, '==', Val}
) when is_integer(Val) andalso Val >= 0 andalso Val =< 255 ->
    Reg =
        case RegOrTuple of
            {free, Reg0} -> Reg0;
            RegOrTuple -> RegOrTuple
        end,
    I1 = jit_arm32_asm:cmp(al, Reg, Val),
    CC = ne,
    ?ASSERT(byte_size(jit_arm32_asm:b(CC, 0)) =:= 4),
    Stream1 = StreamModule:append(Stream0, <<I1/binary, 16#FFFFFFFF:32>>),
    State1 = if_block_free_reg(RegOrTuple, State0),
    State2 = State1#state{stream = Stream1},
    {State2, CC, byte_size(I1)};
if_block_cond(
    #state{stream_module = StreamModule, stream = Stream0} = State0,
    {RegOrTuple, '==', RegB}
) when is_atom(RegB) ->
    Reg =
        case RegOrTuple of
            {free, Reg0} -> Reg0;
            RegOrTuple -> RegOrTuple
        end,
    I1 = jit_arm32_asm:cmp(al, Reg, RegB),
    CC = ne,
    ?ASSERT(byte_size(jit_arm32_asm:b(CC, 0)) =:= 4),
    Stream1 = StreamModule:append(Stream0, <<I1/binary, 16#FFFFFFFF:32>>),
    State1 = if_block_free_reg(RegOrTuple, State0),
    State2 = State1#state{stream = Stream1},
    {State2, CC, byte_size(I1)};
if_block_cond(
    #state{stream_module = StreamModule, stream = Stream0} = State0,
    {{free, RegA}, '==', {free, RegB}}
) ->
    % Compare two free registers: cmp RegA, RegB; beq <target>
    I1 = jit_arm32_asm:cmp(al, RegA, RegB),
    CC = ne,
    ?ASSERT(byte_size(jit_arm32_asm:b(CC, 0)) =:= 4),
    Stream1 = StreamModule:append(Stream0, <<I1/binary, 16#FFFFFFFF:32>>),
    State1 = State0#state{stream = Stream1},
    State2 = if_block_free_reg({free, RegA}, State1),
    State3 = if_block_free_reg({free, RegB}, State2),
    {State3, CC, byte_size(I1)};
if_block_cond(
    #state{stream_module = StreamModule, stream = Stream0} = State0,
    {RegOrTuple, '==', Val}
) when is_integer(Val) ->
    Offset0 = StreamModule:offset(Stream0),
    Reg =
        case RegOrTuple of
            {free, Reg0} -> Reg0;
            RegOrTuple -> RegOrTuple
        end,
    {State1, CmpRhs, Borrowed} = cmp_operand(State0, Val),
    Stream1 = State1#state.stream,
    Offset1 = StreamModule:offset(Stream1),
    I1 = jit_arm32_asm:cmp(al, Reg, CmpRhs),
    CC = ne,
    ?ASSERT(byte_size(jit_arm32_asm:b(CC, 0)) =:= 4),
    Stream2 = StreamModule:append(Stream1, <<I1/binary, 16#FFFFFFFF:32>>),
    State2 = if_block_free_reg(RegOrTuple, State1),
    State3 = release_cmp_operand(State2#state{stream = Stream2}, Borrowed),
    {State3, CC, Offset1 - Offset0 + byte_size(I1)};
if_block_cond(
    #state{stream_module = StreamModule, stream = Stream0} = State0,
    {RegOrTuple, '!=', Val}
) when is_integer(Val) ->
    Offset0 = StreamModule:offset(Stream0),
    Reg =
        case RegOrTuple of
            {free, Reg0} -> Reg0;
            RegOrTuple -> RegOrTuple
        end,
    {State1, CmpRhs, Borrowed} = cmp_operand(State0, Val),
    Stream1 = State1#state.stream,
    Offset1 = StreamModule:offset(Stream1),
    I1 = jit_arm32_asm:cmp(al, Reg, CmpRhs),
    CC = eq,
    ?ASSERT(byte_size(jit_arm32_asm:b(CC, 0)) =:= 4),
    Stream2 = StreamModule:append(Stream1, <<I1/binary, 16#FFFFFFFF:32>>),
    State2 = if_block_free_reg(RegOrTuple, State1),
    State3 = release_cmp_operand(State2#state{stream = Stream2}, Borrowed),
    {State3, CC, Offset1 - Offset0 + byte_size(I1)};
if_block_cond(
    #state{
        stream_module = StreamModule,
        stream = Stream0
    } = State0,
    {'(bool)', RegOrTuple, '==', false}
) ->
    Reg =
        case RegOrTuple of
            {free, Reg0} -> Reg0;
            RegOrTuple -> RegOrTuple
        end,
    % Test bit 0 using TST instruction
    I1 = jit_arm32_asm:tst(al, Reg, 1),
    % branch if not zero (bit was 1/true) - skip block when bool == false means skip when true
    CC = ne,
    ?ASSERT(byte_size(jit_arm32_asm:b(CC, 0)) =:= 4),
    Stream1 = StreamModule:append(Stream0, <<I1/binary, 16#FFFFFFFF:32>>),
    State1 = if_block_free_reg(RegOrTuple, State0),
    State2 = State1#state{stream = Stream1},
    {State2, CC, byte_size(I1)};
if_block_cond(
    #state{
        stream_module = StreamModule,
        stream = Stream0
    } = State0,
    {'(bool)', RegOrTuple, '!=', false}
) ->
    Reg =
        case RegOrTuple of
            {free, Reg0} -> Reg0;
            RegOrTuple -> RegOrTuple
        end,
    % Test bit 0 using TST instruction
    I1 = jit_arm32_asm:tst(al, Reg, 1),
    % branch if zero (bit was 0/false) - skip block when bool != false means skip when false
    CC = eq,
    ?ASSERT(byte_size(jit_arm32_asm:b(CC, 0)) =:= 4),
    Stream1 = StreamModule:append(Stream0, <<I1/binary, 16#FFFFFFFF:32>>),
    State1 = if_block_free_reg(RegOrTuple, State0),
    State2 = State1#state{stream = Stream1},
    {State2, CC, byte_size(I1)};
if_block_cond(
    #state{
        stream_module = StreamModule,
        stream = Stream0,
        regs = Regs0
    } = State0,
    {RegOrTuple, '&', Val, '!=', 0}
) ->
    Available = jit_regs:available_regs(Regs0),
    Temp = first_avail(Available),
    Reg =
        case RegOrTuple of
            {free, Reg0} -> Reg0;
            RegOrTuple -> RegOrTuple
        end,
    % Test bits using TST instruction
    {TestCode, BranchCond} =
        case jit_arm32_asm:encode_imm(Val) of
            false ->
                % Value not encodable as ARM immediate, use mov+tst
                TestCode0 = jit_arm32_asm:mov(al, Temp, Val),
                TestCode1 = jit_arm32_asm:tst(al, Reg, Temp),
                {<<TestCode0/binary, TestCode1/binary>>, eq};
            _ ->
                % Value encodable as ARM immediate, use tst directly
                TestCode0 = jit_arm32_asm:tst(al, Reg, Val),
                {TestCode0, eq}
        end,
    ?ASSERT(byte_size(jit_arm32_asm:b(BranchCond, 0)) =:= 4),
    Code = <<TestCode/binary, 16#FFFFFFFF:32>>,
    Stream1 = StreamModule:append(Stream0, Code),
    State1 = if_block_free_reg(RegOrTuple, State0),
    Regs1 = jit_regs:invalidate_reg(State1#state.regs, Temp),
    State2 = State1#state{stream = Stream1, regs = Regs1},
    {State2, BranchCond, byte_size(TestCode)};
if_block_cond(
    #state{
        stream_module = StreamModule,
        stream = Stream0,
        regs = Regs0
    } = State0,
    {Reg, '&', 16#F, '!=', 16#F}
) when ?IS_GPR(Reg) ->
    Available = jit_regs:available_regs(Regs0),
    Temp = first_avail(Available),
    % Special case Reg & ?TERM_IMMED_TAG_MASK != ?TERM_INTEGER_TAG
    I1 = jit_arm32_asm:and_(al, Temp, Reg, 16#F),
    I2 = jit_arm32_asm:cmp(al, Temp, 16#F),
    CC = eq,
    ?ASSERT(byte_size(jit_arm32_asm:b(CC, 0)) =:= 4),
    Stream1 = StreamModule:append(Stream0, <<I1/binary, I2/binary, 16#FFFFFFFF:32>>),
    Regs1 = jit_regs:invalidate_reg(State0#state.regs, Temp),
    State1 = State0#state{stream = Stream1, regs = Regs1},
    {State1, CC, byte_size(I1) + byte_size(I2)};
if_block_cond(
    #state{
        stream_module = StreamModule,
        stream = Stream0
    } = State0,
    {{free, Reg} = RegTuple, '&', 16#F, '!=', 16#F}
) when ?IS_GPR(Reg) ->
    % Special case Reg & ?TERM_IMMED_TAG_MASK != ?TERM_INTEGER_TAG
    I1 = jit_arm32_asm:and_(al, Reg, Reg, 16#F),
    I2 = jit_arm32_asm:cmp(al, Reg, 16#F),
    CC = eq,
    ?ASSERT(byte_size(jit_arm32_asm:b(CC, 0)) =:= 4),
    Stream1 = StreamModule:append(Stream0, <<I1/binary, I2/binary, 16#FFFFFFFF:32>>),
    Regs1 = jit_regs:invalidate_reg(State0#state.regs, Reg),
    State1 = State0#state{stream = Stream1, regs = Regs1},
    State2 = if_block_free_reg(RegTuple, State1),
    {State2, CC, byte_size(I1) + byte_size(I2)};
if_block_cond(
    #state{
        stream_module = StreamModule,
        stream = Stream0,
        regs = Regs0
    } = State0,
    {Reg, '&', Mask, '!=', Val}
) when ?IS_GPR(Reg) ->
    Available = jit_regs:available_regs(Regs0),
    Used = jit_regs:used_regs(Regs0),
    Temp = first_avail(Available),
    TempBit = reg_bit(Temp),
    AT = Available band (bnot TempBit),
    % AND with mask
    OffsetBefore = StreamModule:offset(Stream0),
    I1 = jit_arm32_asm:mov(al, Temp, Reg),
    Stream1 = StreamModule:append(Stream0, I1),
    State1 = State0#state{stream = Stream1},
    {State2, Temp} = and_(
        State1#state{regs = jit_regs:set_masks(Regs0, AT, Used)}, {free, Temp}, Mask
    ),
    Stream2 = State2#state.stream,
    % Compare with value
    I2 = jit_arm32_asm:cmp(al, Temp, Val),
    Stream3 = StreamModule:append(Stream2, I2),
    OffsetAfter = StreamModule:offset(Stream3),
    CC = eq,
    ?ASSERT(byte_size(jit_arm32_asm:b(CC, 0)) =:= 4),
    Stream4 = StreamModule:append(Stream3, <<16#FFFFFFFF:32>>),
    Regs3 = jit_regs:invalidate_reg(State2#state.regs, Temp),
    State3 = State2#state{
        stream = Stream4,
        regs = jit_regs:set_available_regs(
            Regs3, jit_regs:available_regs(State2#state.regs) bor TempBit
        )
    },
    {State3, CC, OffsetAfter - OffsetBefore};
if_block_cond(
    #state{
        stream_module = StreamModule,
        stream = Stream0,
        regs = Regs0
    } = State0,
    {{free, Reg} = RegTuple, '&', Mask, '!=', Val}
) when ?IS_GPR(Reg) ->
    OffsetBefore = StreamModule:offset(Stream0),
    %% `and Dst, Reg, #Mask' costs the same whichever register it writes, so
    %% when the mask is an ARM immediate and a scratch is free, write the
    %% scratch and leave Reg holding what the register cache believes it does.
    %% Walking a list, the term tested here is read again by the very next
    %% instruction, and clobbering it forces a reload from ctx->x.
    Scratch = jit_regs:available_regs(Regs0) band (bnot reg_bit(Reg)),
    State1 =
        case {Scratch, logical_immediate(Mask)} of
            {_, none} ->
                {StateIP, Reg} = and_(State0, RegTuple, Mask),
                emit_masked_compare(StateIP, Reg, Val);
            {0, _} ->
                {StateIP, Reg} = and_(State0, RegTuple, Mask),
                emit_masked_compare(StateIP, Reg, Val);
            {_, {Op, Imm}} ->
                Dst = first_avail(Scratch),
                IMask =
                    case Op of
                        plain -> jit_arm32_asm:and_(al, Dst, Reg, Imm);
                        inverted -> jit_arm32_asm:bic(al, Dst, Reg, Imm)
                    end,
                StateM = State0#state{
                    stream = StreamModule:append(Stream0, IMask),
                    regs = jit_regs:invalidate_reg(Regs0, Dst)
                },
                emit_masked_compare(StateM, Dst, Val)
        end,
    OffsetAfter = StreamModule:offset(State1#state.stream),
    CC = eq,
    ?ASSERT(byte_size(jit_arm32_asm:b(CC, 0)) =:= 4),
    Stream3 = StreamModule:append(State1#state.stream, <<16#FFFFFFFF:32>>),
    State4 = if_block_free_reg(RegTuple, State1#state{stream = Stream3}),
    {State4, CC, OffsetAfter - OffsetBefore}.

%% @private
%% The `cmp' that follows a masking AND in an if_block_cond/2 tag test.
emit_masked_compare(#state{stream_module = StreamModule, stream = Stream0} = State, Reg, Val) ->
    State#state{stream = StreamModule:append(Stream0, jit_arm32_asm:cmp(al, Reg, Val))}.

%% @private
%% The right-hand side of a `cmp': the constant itself whenever ARM can encode
%% it as a rotated byte, and only otherwise a scratch register holding it.
%% Returns the borrowed register, or `none'.
-spec cmp_operand(state(), integer()) ->
    {state(), arm32_register() | integer(), arm32_register() | none}.
cmp_operand(#state{regs = Regs0} = State0, Val) ->
    Unsigned = Val band 16#FFFFFFFF,
    case jit_arm32_asm:encode_imm(Unsigned) of
        false ->
            Temp = first_avail(jit_regs:available_regs(Regs0)),
            {mov_immediate(State0, Temp, Val), Temp, Temp};
        _ ->
            {State0, Unsigned, none}
    end.

%% @private
%% Invalidate whatever cmp_operand/2 borrowed, if anything.
release_cmp_operand(State, none) ->
    State;
release_cmp_operand(#state{regs = Regs} = State, Temp) ->
    State#state{regs = jit_regs:invalidate_reg(Regs, Temp)}.

-spec if_block_free_reg(arm32_register() | {free, arm32_register()}, state()) -> state().
if_block_free_reg({free, Reg}, State0) ->
    #state{regs = Regs0} = State0,
    Bit = reg_bit(Reg),
    State0#state{
        regs = jit_regs:free_reg(Regs0, Bit)
    };
if_block_free_reg(Reg, State0) when ?IS_GPR(Reg) ->
    State0.

%%-----------------------------------------------------------------------------
%% @doc Emit a shift register right by a fixed number of bits, effectively
%% dividing it by 2^Shift
%% @param State current state
%% @param Reg register to shift
%% @param Shift number of bits to shift
%% @return new state
%%-----------------------------------------------------------------------------
-spec shift_right(#state{}, maybe_free_arm32_register(), non_neg_integer()) ->
    {#state{}, arm32_register()}.
shift_right(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State, {free, Reg}, Shift
) when
    ?IS_GPR(Reg) andalso is_integer(Shift)
->
    I = jit_arm32_asm:lsr(al, Reg, Reg, Shift),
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
    Avail = jit_regs:available_regs(Regs0),
    ResultReg = first_avail(Avail),
    Bit = reg_bit(ResultReg),
    I = jit_arm32_asm:lsr(al, ResultReg, Reg, Shift),
    Stream1 = StreamModule:append(Stream0, I),
    Regs1 = jit_regs:invalidate_reg(Regs0, ResultReg),
    {
        State#state{
            stream = Stream1,
            regs = jit_regs:alloc_reg(Regs1, Bit)
        },
        ResultReg
    }.

-spec shift_right_arith(#state{}, maybe_free_arm32_register(), non_neg_integer()) ->
    {#state{}, arm32_register()}.
shift_right_arith(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State, {free, Reg}, Shift
) when
    ?IS_GPR(Reg) andalso is_integer(Shift)
->
    I = jit_arm32_asm:asr(al, Reg, Reg, Shift),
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
    Avail = jit_regs:available_regs(Regs0),
    ResultReg = first_avail(Avail),
    Bit = reg_bit(ResultReg),
    I = jit_arm32_asm:asr(al, ResultReg, Reg, Shift),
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
shift_left(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State, Reg, Shift
) when
    is_atom(Reg)
->
    I = jit_arm32_asm:lsl(al, Reg, Reg, Shift),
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
-spec call_func_ptr(state(), {free, arm32_register()} | {primitive, non_neg_integer()}, [arg()]) ->
    {state(), arm32_register()}.
%% Write ctx->e back from its pinned register: the callee — and any GC it
%% triggers — must see a coherent stack. hp is not pinned on arm32 — inline
%% allocation bumps it in ctx — so it needs no write-back.
emit_e_writeback(#state{stream_module = StreamModule, stream = Stream0} = State) ->
    Stream1 = StreamModule:append(Stream0, jit_arm32_asm:str(al, ?E_REG, ?Y_REGS)),
    State#state{stream = Stream1}.

%% Write the pinned reduction count back to jit_state. Emitted only where C
%% can read it -- before tail-calling a primitive and before the *_direct
%% wrappers, whose jit_direct_continuation check loads it from memory -- and
%% never after a call. See ?REDUCTIONS_REG.
emit_reductions_flush(#state{stream_module = StreamModule, stream = Stream0} = State) ->
    Stream1 = StreamModule:append(
        Stream0, jit_arm32_asm:str(al, ?REDUCTIONS_REG, ?JITSTATE_REDUCTIONCOUNT(?JITSTATE_REG))
    ),
    State#state{stream = Stream1}.

call_func_ptr(StateP, FuncPtrTuple, Args) ->
    %% The callee reads ctx->x: any pending x store must stay. ctx/jit_state
    %% args are NOT filtered here: BIFs and computed function pointers take
    %% ctx explicitly (set_registers_args materializes it from r11);
    %% primitive calls are filtered in call_primitive/call_primitive_last.
    call_func_ptr0(pending_clear_all(StateP), FuncPtrTuple, Args, reload).

call_func_ptr0(
    #state{
        stream_module = StreamModule,
        stream = Stream0,
        regs = Regs0
    } = State0,
    FuncPtrTuple,
    Args,
    Mode
) ->
    AvailableRegs0Mask = jit_regs:available_regs(Regs0),
    UsedRegs0Mask = jit_regs:used_regs(Regs0),
    AvailableRegs0 = mask_to_list(AvailableRegs0Mask),
    UsedRegs0 = mask_to_list(UsedRegs0Mask),
    FreeRegs = lists:flatmap(
        fun
            ({free, {ptr, Reg}}) -> [Reg];
            ({free, Reg}) when is_atom(Reg) -> [Reg];
            (_) -> []
        end,
        [FuncPtrTuple | Args]
    ),
    UsedRegs1 = UsedRegs0 -- FreeRegs,
    %% ctx (r11), jit_state (r10), the table (r9) and e (r8) are
    %% callee-saved: the callee preserves them, so only lr and live scratch
    %% regs need saving around the call.
    SavedRegsBase = [lr | UsedRegs1],

    % Calculate available registers for potential padding
    FreeGPRegs = FreeRegs -- (FreeRegs -- ?AVAILABLE_REGS),
    AvailableRegs1 = FreeGPRegs ++ AvailableRegs0,

    % Add padding register if odd number to maintain 8-byte stack alignment per ARM AAPCS
    SavedRegs =
        case (length(SavedRegsBase) rem 2) =:= 1 of
            true when AvailableRegs1 /= [] ->
                [PaddingReg | _] = AvailableRegs1,
                SavedRegsBase ++ [PaddingReg];
            _ ->
                PaddingReg = undefined,
                SavedRegsBase
        end,

    Stream1 = push_registers(SavedRegs, StreamModule, Stream0),

    % Set up arguments following ARM AAPCS calling convention
    % First four args are passed in r0-r3, 5th and 6th on the stack.
    Args1 = lists:map(
        fun(Arg) ->
            case Arg of
                offset -> StreamModule:offset(Stream1);
                _ -> Arg
            end
        end,
        Args
    ),
    {RegArgs0, StackArgs} =
        case Args1 of
            [Arg1, Arg2, Arg3, Arg4 | StackArgs0] -> {[Arg1, Arg2, Arg3, Arg4], StackArgs0};
            %% Args1, not Args: a call with fewer arguments than parameter
            %% registers still needs `offset' resolved to the stream offset.
            _ -> {Args1, []}
        end,
    RegArgsRegs = lists:flatmap(fun arg_to_reg_list/1, RegArgs0),
    StackArgsRegs = lists:flatmap(fun arg_to_reg_list/1, StackArgs),

    % We pushed registers to stack, so we can use these registers we saved
    % and the currently available registers to push values to the stack.
    SetArgsPushStackAvailableArgs = (UsedRegs1 -- (RegArgsRegs ++ StackArgsRegs)) ++ AvailableRegs0,
    State1 = State0#state{
        regs = jit_regs:set_masks(
            Regs0,
            jit_regs:regs_to_mask(SetArgsPushStackAvailableArgs, fun reg_bit/1),
            jit_regs:regs_to_mask(
                ?AVAILABLE_REGS -- SetArgsPushStackAvailableArgs, fun reg_bit/1
            )
        ),
        stream = Stream1
    },
    State2 =
        case StackArgs of
            [] -> State1;
            [Arg5] -> set_stack_args(State1, Arg5, undefined);
            [Arg5, Args6] -> set_stack_args(State1, Arg5, Args6)
        end,

    SetArgsRegsOnlyAvailableArgs = mask_to_list(jit_regs:available_regs(State2#state.regs)),
    ParameterRegs = parameter_regs(RegArgs0),
    {Stream3, SetArgsAvailableRegs, FuncPtrReg, RegArgs} =
        case FuncPtrTuple of
            {free, FuncPtrReg0} ->
                % If FuncPtrReg is in parameter regs, we must swap it with a free reg.
                case lists:member(FuncPtrReg0, ParameterRegs) of
                    true ->
                        case SetArgsRegsOnlyAvailableArgs -- ParameterRegs of
                            [] ->
                                % Swap SetArgsRegsOnlyAvailableArgs with a reg used in RegArgs0
                                % that is not in ParameterRegs
                                [NewArgReg | _] = SetArgsRegsOnlyAvailableArgs,
                                [FuncPtrReg1 | _] = RegArgsRegs -- ParameterRegs,
                                MovInstr1 = jit_arm32_asm:mov(al, NewArgReg, FuncPtrReg1),
                                MovInstr2 = jit_arm32_asm:mov(al, FuncPtrReg1, FuncPtrReg0),
                                SetArgsAvailableArgs1 =
                                    (SetArgsRegsOnlyAvailableArgs -- [FuncPtrReg1]) ++
                                        [FuncPtrReg0],
                                RegArgs1 = replace_reg(RegArgs0, FuncPtrReg1, NewArgReg),
                                {
                                    StreamModule:append(
                                        State2#state.stream, <<MovInstr1/binary, MovInstr2/binary>>
                                    ),
                                    SetArgsAvailableArgs1,
                                    FuncPtrReg1,
                                    RegArgs1
                                };
                            [FuncPtrReg1 | _] ->
                                MovInstr = jit_arm32_asm:mov(al, FuncPtrReg1, FuncPtrReg0),
                                SetArgsAvailableArgs1 =
                                    (SetArgsRegsOnlyAvailableArgs -- [FuncPtrReg1]) ++
                                        [FuncPtrReg0],
                                {
                                    StreamModule:append(State2#state.stream, MovInstr),
                                    SetArgsAvailableArgs1,
                                    FuncPtrReg1,
                                    RegArgs0
                                }
                        end;
                    false ->
                        SetArgsAvailableArgs1 = SetArgsRegsOnlyAvailableArgs -- [FuncPtrReg0],
                        {State2#state.stream, SetArgsAvailableArgs1, FuncPtrReg0, RegArgs0}
                end;
            {primitive, Primitive} ->
                [FuncPtrReg0 | _] = SetArgsRegsOnlyAvailableArgs -- ParameterRegs,
                SetArgsAvailableRegs1 = SetArgsRegsOnlyAvailableArgs -- [FuncPtrReg0],
                PrepCall = load_primitive_ptr(Primitive, FuncPtrReg0),
                Stream2 = StreamModule:append(State2#state.stream, PrepCall),
                {Stream2, SetArgsAvailableRegs1, FuncPtrReg0, RegArgs0}
        end,

    State3 = State2#state{
        regs = jit_regs:set_masks(
            State2#state.regs,
            jit_regs:regs_to_mask(SetArgsAvailableRegs, fun reg_bit/1),
            jit_regs:regs_to_mask(?AVAILABLE_REGS -- SetArgsAvailableRegs, fun reg_bit/1)
        ),
        stream = Stream3
    },

    StackOffset =
        case StackArgs of
            [] -> length(SavedRegs) * 4;
            _ -> length(SavedRegs) * 4 + 8
        end,
    State4 = set_registers_args(State3, RegArgs, ParameterRegs, StackOffset),
    %% Write e back to ctx: the callee — and any GC it triggers — must see a
    %% coherent stack state. Skipped for pure primitives (prim_pure/1).
    State4b =
        case Mode of
            pure -> State4;
            _ -> emit_e_writeback(State4)
        end,
    Stream4 = State4b#state.stream,

    % Call the function pointer (using BLX for call with return)
    Call = jit_arm32_asm:blx(al, FuncPtrReg),
    Stream5 = StreamModule:append(Stream4, Call),

    % For result, we need a free register (including FuncPtrReg) but ideally
    % not the one used for padding. If none are available (all 8 registers
    % were pushed to the stack), we write the result to the stack position
    % of FuncPtrReg
    % When 5+ args are used, stack args space (8 bytes) is between SP and the
    % pushed registers, so we need to add 8 to the offset.
    StackArgsExtra =
        case StackArgs of
            [] -> 0;
            _ -> 8
        end,
    {Stream6, UsedRegs2} =
        case length(SavedRegs) of
            8 when element(1, FuncPtrTuple) =:= free ->
                % We use original FuncPtrReg then as we know it's available.
                % Calculate stack offset: ARM push stores registers sorted by
                % register number, so offset is the index in the sorted list.
                ResultReg = element(2, FuncPtrTuple),
                StoreResultStackOffset =
                    pushed_reg_stack_offset(ResultReg, SavedRegs) + StackArgsExtra,
                StoreResult = jit_arm32_asm:str(al, r0, {sp, StoreResultStackOffset}),
                {StreamModule:append(Stream5, StoreResult), [ResultReg | UsedRegs1]};
            8 when PaddingReg =/= undefined ->
                % We use PaddingReg then as we know it's available.
                % Calculate stack offset: ARM push stores registers sorted by
                % register number, so offset is the index in the sorted list.
                ResultReg = PaddingReg,
                StoreResultStackOffset =
                    pushed_reg_stack_offset(ResultReg, SavedRegs) + StackArgsExtra,
                StoreResult = jit_arm32_asm:str(al, r0, {sp, StoreResultStackOffset}),
                {StreamModule:append(Stream5, StoreResult), [PaddingReg | UsedRegs1]};
            _ ->
                % Use any free that is not in SavedRegs
                [ResultReg | _] = AvailableRegs1 -- SavedRegs,
                MoveResult = jit_arm32_asm:mov(al, ResultReg, r0),
                {StreamModule:append(Stream5, MoveResult), [ResultReg | UsedRegs1]}
        end,

    % Deallocate stack space if we allocated it for 5+ arguments
    Stream7 =
        case length(Args) >= 5 of
            true ->
                DeallocateArgs = jit_arm32_asm:add(al, sp, sp, 8),
                StreamModule:append(Stream6, DeallocateArgs);
            false ->
                Stream6
        end,

    Stream7b = pop_registers(lists:reverse(SavedRegs), StreamModule, Stream7),
    %% Reload e: the callee (or a GC it triggered) may have moved it.
    Stream8 =
        case Mode of
            reload -> StreamModule:append(Stream7b, jit_arm32_asm:ldr(al, ?E_REG, ?Y_REGS));
            _ -> Stream7b
        end,

    AvailableRegs2 = lists:delete(ResultReg, AvailableRegs1),
    AvailableRegs3 = ?AVAILABLE_REGS -- (?AVAILABLE_REGS -- AvailableRegs2),
    Regs1 = jit_regs:invalidate_all(State0#state.regs),
    {
        State4#state{
            stream = Stream8,
            regs = jit_regs:set_masks(
                Regs1,
                jit_regs:regs_to_mask(AvailableRegs3, fun reg_bit/1),
                jit_regs:regs_to_mask(UsedRegs2, fun reg_bit/1)
            )
        },
        ResultReg
    }.

arg_to_reg_list({free, {ptr, Reg}}) -> [Reg];
arg_to_reg_list({free, Reg}) when is_atom(Reg) -> [Reg];
arg_to_reg_list(Reg) when is_atom(Reg) -> [Reg];
arg_to_reg_list(_) -> [].

push_registers(SavedRegs, StreamModule, Stream0) when length(SavedRegs) > 0 ->
    StreamModule:append(Stream0, jit_arm32_asm:push(SavedRegs));
push_registers([], _StreamModule, Stream0) ->
    Stream0.

pop_registers(SavedRegs, StreamModule, Stream0) when length(SavedRegs) > 0 ->
    StreamModule:append(Stream0, jit_arm32_asm:pop(SavedRegs));
pop_registers([], _StreamModule, Stream0) ->
    Stream0.

%% @doc Calculate the stack offset of a register within a push frame.
%% ARM push (STMDB) stores registers sorted by register number regardless of
%% list order, so the offset is the index of the register in the sorted list.
pushed_reg_stack_offset(Reg, SavedRegs) ->
    RegNum = jit_arm32_asm:reg_to_num(Reg),
    Index = length([R || R <- SavedRegs, jit_arm32_asm:reg_to_num(R) < RegNum]),
    Index * 4.

%% @doc Handle 5th and optionally 6th arguments on stack.
%% For 5 args: push 5th arg at sp+0 with 4-byte padding at sp+4 for 8-byte alignment
%% For 6 args: push 5th arg at sp+0, 6th arg at sp+4 (2×4 bytes = 8-byte aligned, no padding)
set_stack_args(
    #state{stream_module = StreamModule, stream = Stream0} = State0, Arg5, Arg6
) ->
    % Decrement stack pointer by 8 bytes once
    I1 = jit_arm32_asm:sub(al, sp, sp, 8),
    Stream1 = StreamModule:append(Stream0, I1),

    % Handle Arg6 if present (goes at sp+4)
    State1 =
        case Arg6 of
            undefined ->
                % 5 arguments: no 6th arg to handle
                State0#state{stream = Stream1};
            {free, Reg6} when is_atom(Reg6) ->
                % 6 arguments: Arg6 is already in native register, store directly and free
                I2 = jit_arm32_asm:str(al, Reg6, {sp, 4}),
                StreamB = StreamModule:append(Stream1, I2),
                free_native_register(State0#state{stream = StreamB}, Reg6);
            _ ->
                % 6 arguments: store Arg6 at sp+4
                % Handle {free, NonNativeReg} by unwrapping
                ActualArg6 =
                    case Arg6 of
                        {free, InnerArg6} -> InnerArg6;
                        Other6 -> Other6
                    end,
                {StateA, Reg6} = move_to_native_register(
                    State0#state{stream = Stream1}, ActualArg6
                ),
                StreamA = StateA#state.stream,
                I2 = jit_arm32_asm:str(al, Reg6, {sp, 4}),
                StreamB = StreamModule:append(StreamA, I2),
                free_native_register(StateA#state{stream = StreamB}, Reg6)
        end,

    % Handle Arg5 (always present, always goes at sp+0)
    State2 =
        case Arg5 of
            {free, Reg5} when is_atom(Reg5) ->
                % Arg5 is already in native register, store directly and free
                I3 = jit_arm32_asm:str(al, Reg5, {sp, 0}),
                Stream3 = StreamModule:append(State1#state.stream, I3),
                free_native_register(State1#state{stream = Stream3}, Reg5);
            _ ->
                % Move Arg5 to register, store, and free
                % Handle {free, NonNativeReg} by unwrapping
                ActualArg5 =
                    case Arg5 of
                        {free, InnerArg5} -> InnerArg5;
                        Other5 -> Other5
                    end,
                {StateTemp, Reg5} = move_to_native_register(State1, ActualArg5),
                StreamTemp = StateTemp#state.stream,
                I3 = jit_arm32_asm:str(al, Reg5, {sp, 0}),
                Stream3 = StreamModule:append(StreamTemp, I3),
                free_native_register(StateTemp#state{stream = Stream3}, Reg5)
        end,
    State2.

set_registers_args(State0, Args, StackOffset) ->
    ParamRegs = parameter_regs(Args),
    set_registers_args(State0, Args, ParamRegs, StackOffset).

set_registers_args(
    #state{regs = Regs0} = State0,
    Args,
    ParamRegs,
    StackOffset
) ->
    UsedRegsMask = jit_regs:used_regs(Regs0),
    ArgsRegs = args_regs(Args),
    UsedRegsList = mask_to_list(UsedRegsMask),
    AvailableScratchGP = ((?SCRATCH_REGS -- ParamRegs) -- ArgsRegs) -- UsedRegsList,
    State1 = set_registers_args0(
        State0, Args, ArgsRegs, ParamRegs, AvailableScratchGP, StackOffset
    ),
    Stream1 = State1#state.stream,
    NewUsedRegsList = lists:foldl(
        fun
            ({free, {ptr, Reg}}, AccUsed) -> lists:delete(Reg, AccUsed);
            ({free, Reg}, AccUsed) -> lists:delete(Reg, AccUsed);
            (_, AccUsed) -> AccUsed
        end,
        UsedRegsList,
        Args
    ),
    FinalAvail = ?AVAILABLE_REGS -- ParamRegs -- NewUsedRegsList,
    FinalUsed = ParamRegs ++ (NewUsedRegsList -- ParamRegs),
    State1#state{
        stream = Stream1,
        regs = jit_regs:set_masks(
            State1#state.regs,
            jit_regs:regs_to_mask(FinalAvail, fun reg_bit/1),
            jit_regs:regs_to_mask(FinalUsed, fun reg_bit/1)
        )
    }.

parameter_regs(Args) ->
    parameter_regs0(Args, ?PARAMETER_REGS, []).

% AAPCS32: 64-bit arguments require double-word alignment (even register number)
parameter_regs0([], _, Acc) ->
    lists:reverse(Acc);
parameter_regs0([{avm_int64_t, _} | T], [r0, r1 | Rest], Acc) ->
    parameter_regs0(T, Rest, [r1, r0 | Acc]);
parameter_regs0([{avm_int64_t, _} | T], [r1, r2, r3 | Rest], Acc) ->
    parameter_regs0(T, Rest, [r3, r2 | Acc]);
parameter_regs0([{avm_int64_t, _} | T], [r2, r3 | Rest], Acc) ->
    parameter_regs0(T, Rest, [r3, r2 | Acc]);
parameter_regs0([_Other | T], [Reg | Rest], Acc) ->
    parameter_regs0(T, Rest, [Reg | Acc]).

replace_reg(Args, Reg1, Reg2) ->
    replace_reg0(Args, Reg1, Reg2, []).

replace_reg0([{ptr, Reg} | T], Reg, Replacement, Acc) ->
    lists:reverse(Acc, [{ptr, Replacement} | T]);
replace_reg0([{free, {ptr, Reg}} | T], Reg, Replacement, Acc) ->
    lists:reverse(Acc, [{free, {ptr, Replacement}} | T]);
replace_reg0([Reg | T], Reg, Replacement, Acc) ->
    lists:reverse(Acc, [Replacement | T]);
replace_reg0([{free, Reg} | T], Reg, Replacement, Acc) ->
    lists:reverse(Acc, [Replacement | T]);
replace_reg0([Other | T], Reg, Replacement, Acc) ->
    replace_reg0(T, Reg, Replacement, [Other | Acc]).

set_registers_args0(State, [], [], [], _AvailGP, _StackOffset) ->
    State;
set_registers_args0(State, [{free, FreeVal} | ArgsT], ArgsRegs, ParamRegs, AvailGP, StackOffset) ->
    set_registers_args0(State, [FreeVal | ArgsT], ArgsRegs, ParamRegs, AvailGP, StackOffset);
% Handle 64-bit arguments that need two registers according to AAPCS32
set_registers_args0(
    State,
    [{avm_int64_t, Value} | ArgsT],
    ArgsRegs,
    ParamRegs,
    AvailGP,
    StackOffset
) when is_integer(Value) ->
    LowPart = Value band 16#FFFFFFFF,
    HighPart = (Value bsr 32) band 16#FFFFFFFF,
    set_registers_args0(
        State, [LowPart, HighPart | ArgsT], [imm | ArgsRegs], ParamRegs, AvailGP, StackOffset
    );
% ctx is special as we need it to access x_reg/y_reg/fp_reg and we don't
% want to replace it
set_registers_args0(
    State, [Arg | ArgsT], [_ArgReg | ArgsRegs], [?CTX_REG | ParamRegs], AvailGP, StackOffset
) ->
    ?ASSERT(not lists:member(?CTX_REG, ArgsRegs)),
    State1 = set_registers_args1(State, Arg, ?CTX_REG, StackOffset),
    set_registers_args0(State1, ArgsT, ArgsRegs, ParamRegs, AvailGP, StackOffset);
set_registers_args0(
    #state{stream_module = StreamModule} = State0,
    [Arg | ArgsT],
    [_ArgReg | ArgsRegsT],
    [ParamReg | ParamRegsT],
    AvailGP,
    StackOffset
) ->
    case lists:member(ParamReg, ArgsRegsT) of
        false ->
            State1 = set_registers_args1(State0, Arg, ParamReg, StackOffset),
            set_registers_args0(State1, ArgsT, ArgsRegsT, ParamRegsT, AvailGP, StackOffset);
        true ->
            [Avail | AvailGPT] = AvailGP,
            I = jit_arm32_asm:mov(al, Avail, ParamReg),
            Stream1 = StreamModule:append(State0#state.stream, I),
            State1 = set_registers_args1(
                State0#state{stream = Stream1}, Arg, ParamReg, StackOffset
            ),
            NewArgsT = replace_reg(ArgsT, ParamReg, Avail),
            set_registers_args0(
                State1, NewArgsT, ArgsRegsT, ParamRegsT, AvailGPT, StackOffset
            )
    end.

set_registers_args1(State, Reg, Reg, _Offset) ->
    State;
%% ctx/jit_state as explicit arguments (BIFs, computed function pointers):
%% materialize from the pinned registers.
set_registers_args1(
    #state{stream_module = StreamModule, stream = Stream0} = State,
    jit_state,
    ParamReg,
    _StackOffset
) ->
    I = jit_arm32_asm:mov(al, ParamReg, ?JITSTATE_REG),
    Stream1 = StreamModule:append(Stream0, I),
    State#state{stream = Stream1};
set_registers_args1(
    #state{stream_module = StreamModule, stream = Stream0} = State, ctx, ParamReg, _StackOffset
) ->
    I = jit_arm32_asm:mov(al, ParamReg, ?CTX_REG),
    Stream1 = StreamModule:append(Stream0, I),
    State#state{stream = Stream1};
set_registers_args1(
    #state{stream_module = StreamModule, stream = Stream0} = State,
    {x_reg, extra},
    Reg,
    _StackOffset
) ->
    I = jit_arm32_asm:ldr(al, Reg, ?X_REG(?MAX_REG)),
    Stream1 = StreamModule:append(Stream0, I),
    State#state{stream = Stream1};
set_registers_args1(
    #state{stream_module = StreamModule, stream = Stream0} = State, {x_reg, X}, Reg, _StackOffset
) ->
    I = jit_arm32_asm:ldr(al, Reg, ?X_REG(X)),
    Stream1 = StreamModule:append(Stream0, I),
    State#state{stream = Stream1};
set_registers_args1(
    #state{stream_module = StreamModule, stream = Stream0} = State, {ptr, Source}, Reg, _StackOffset
) ->
    I = jit_arm32_asm:ldr(al, Reg, {Source, 0}),
    Stream1 = StreamModule:append(Stream0, I),
    State#state{stream = Stream1};
set_registers_args1(
    #state{regs = Regs0} = State,
    {y_reg, X},
    Reg,
    _StackOffset
) ->
    AvailRegs = jit_regs:available_regs(Regs0),
    ldr_y_reg(State, Reg, X, AvailRegs);
set_registers_args1(
    #state{stream_module = StreamModule, stream = Stream0} = State, ArgReg, Reg, _StackOffset
) when
    ?IS_GPR(ArgReg)
->
    I = jit_arm32_asm:mov(al, Reg, ArgReg),
    Stream1 = StreamModule:append(Stream0, I),
    State#state{stream = Stream1};
set_registers_args1(State, Value, Reg, _StackOffset) when ?IS_SIGNED_OR_UNSIGNED_INT32_T(Value) ->
    mov_immediate(State, Reg, Value).

%%-----------------------------------------------------------------------------
%% @doc Emit a move to a vm register (x_reg, y_reg, fpreg or a pointer on x_reg)
%% from an immediate, a native register or another vm register.
%% @end
%% @param State current backend state
%% @param Src value to move to vm register
%% @param Dest vm register to move to
%% @return Updated backend state
%%-----------------------------------------------------------------------------
-spec move_to_vm_register(state(), Src :: value() | vm_register(), Dest :: vm_register()) ->
    state().
move_to_vm_register(#state{regs = Regs0} = State0, Src, Dest) ->
    %% Pending-store bookkeeping (jit_backend_pending_impl.hrl): an x-register
    %% source may be re-read from memory by the emit below, so its pending
    %% store must persist; an x-register destination supersedes a same-depth
    %% pending store to the same slot. The str to x[X] is always the last
    %% instruction emitted.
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
    VmLoc = vm_dest_to_contents(Dest),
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
    I1 = jit_arm32_asm:str(al, Src, ?X_REG(?MAX_REG)),
    Stream1 = (State0#state.stream_module):append(State0#state.stream, I1),
    State0#state{stream = Stream1};
move_to_vm_register_emit(State0, Src, {x_reg, X}) when is_atom(Src) ->
    I1 = jit_arm32_asm:str(al, Src, ?X_REG(X)),
    Stream1 = (State0#state.stream_module):append(State0#state.stream, I1),
    State0#state{stream = Stream1};
move_to_vm_register_emit(State0, Src, {ptr, Reg}) when is_atom(Src) ->
    I1 = jit_arm32_asm:str(al, Src, {Reg, 0}),
    Stream1 = (State0#state.stream_module):append(State0#state.stream, I1),
    State0#state{stream = Stream1};
move_to_vm_register_emit(
    #state{regs = Regs0} = State0, Src, {y_reg, Y}
) when
    is_atom(Src)
->
    Avail = jit_regs:available_regs(Regs0),
    Temp1 = first_avail(Avail),
    AT = Avail band (bnot reg_bit(Temp1)),
    Code = str_y_reg(Src, Y, Temp1, AT),
    Stream1 = (State0#state.stream_module):append(State0#state.stream, Code),
    Regs1 = jit_regs:invalidate_reg(Regs0, Temp1),
    % str_y_reg may use first_avail(AT) as hidden temp for large offsets
    Regs2 =
        case AT of
            0 -> Regs1;
            _ -> jit_regs:invalidate_reg(Regs1, first_avail(AT))
        end,
    State0#state{stream = Stream1, regs = Regs2};
% Source is an integer to y_reg (optimized: ldr first, then movs)
move_to_vm_register_emit(
    #state{regs = Regs0} = State0, N, {y_reg, Y}
) when
    is_integer(N), N >= 0, N =< 255
->
    Avail = jit_regs:available_regs(Regs0),
    Temp1 = first_avail(Avail),
    Avail1 = Avail band (bnot reg_bit(Temp1)),
    Temp2 = first_avail(Avail1),
    AT = Avail1 band (bnot reg_bit(Temp2)),
    I1 = jit_arm32_asm:mov(al, Temp2, N),
    YCode = str_y_reg(Temp2, Y, Temp1, AT),
    Stream1 = (State0#state.stream_module):append(State0#state.stream, <<I1/binary, YCode/binary>>),
    Regs1 = jit_regs:invalidate_reg(jit_regs:invalidate_reg(Regs0, Temp1), Temp2),
    % str_y_reg may use first_avail(AT) as hidden temp for large offsets
    Regs2 =
        case AT of
            0 -> Regs1;
            _ -> jit_regs:invalidate_reg(Regs1, first_avail(AT))
        end,
    State0#state{stream = Stream1, regs = Regs2};
% Source is an integer (0-255 for movs, negative values need different handling)
move_to_vm_register_emit(State0, N, Dest) when
    is_integer(N), N >= 0, N =< 255
->
    with_temp(
        State0,
        fun(StateAT, Temp, _AT) ->
            I1 = jit_arm32_asm:mov(al, Temp, N),
            Stream1 = (StateAT#state.stream_module):append(StateAT#state.stream, I1),
            move_to_vm_register(StateAT#state{stream = Stream1}, Temp, Dest)
        end,
        fun(Regs, Temp) -> jit_regs:set_contents(Regs, Temp, {imm, N}) end
    );
%% Handle large values using simple literal pool (branch-over pattern)
move_to_vm_register_emit(State0, N, Dest) when
    is_integer(N)
->
    with_temp(
        State0,
        fun(StateAT, Temp, _AT) ->
            State1 = mov_immediate(StateAT, Temp, N),
            move_to_vm_register(State1, Temp, Dest)
        end,
        fun(Regs, Temp) -> jit_regs:set_contents(Regs, Temp, {imm, N}) end
    );
% Source is a VM register
move_to_vm_register_emit(State0, {x_reg, extra}, Dest) ->
    with_temp(
        State0,
        fun(StateAT, Temp, _AT) ->
            I1 = jit_arm32_asm:ldr(al, Temp, ?X_REG(?MAX_REG)),
            Stream1 = (StateAT#state.stream_module):append(StateAT#state.stream, I1),
            move_to_vm_register(StateAT#state{stream = Stream1}, Temp, Dest)
        end,
        fun(Regs, Temp) -> jit_regs:set_contents(Regs, Temp, {x_reg, ?MAX_REG}) end
    );
move_to_vm_register_emit(State0, {x_reg, X}, Dest) ->
    with_temp(
        State0,
        fun(StateAT, Temp, _AT) ->
            I1 = jit_arm32_asm:ldr(al, Temp, ?X_REG(X)),
            Stream1 = (StateAT#state.stream_module):append(StateAT#state.stream, I1),
            move_to_vm_register(StateAT#state{stream = Stream1}, Temp, Dest)
        end,
        fun(Regs, Temp) -> jit_regs:set_contents(Regs, Temp, {x_reg, X}) end
    );
move_to_vm_register_emit(State0, {ptr, Reg}, Dest) ->
    with_temp(
        State0,
        fun(StateAT, Temp, _AT) ->
            I1 = jit_arm32_asm:ldr(al, Temp, {Reg, 0}),
            Stream1 = (StateAT#state.stream_module):append(StateAT#state.stream, I1),
            move_to_vm_register(StateAT#state{stream = Stream1}, Temp, Dest)
        end,
        fun(Regs, Temp) -> jit_regs:invalidate_reg(Regs, Temp) end
    );
move_to_vm_register_emit(State0, {y_reg, Y}, Dest) ->
    with_temp(
        State0,
        fun(StateAT, Temp, AT) ->
            State0a = ldr_y_reg(StateAT, Temp, Y, AT),
            move_to_vm_register(State0a, Temp, Dest)
        end,
        fun(Regs, Temp) -> jit_regs:set_contents(Regs, Temp, {y_reg, Y}) end
    );
% term_to_float
move_to_vm_register_emit(
    #state{
        stream_module = StreamModule,
        regs = Regs0,
        stream = Stream0,
        variant = Variant
    } =
        State0,
    {free, {ptr, Reg, 1}},
    {fp_reg, F}
) ->
    Avail = jit_regs:available_regs(Regs0),
    Temp1 = first_avail(Avail),
    Temp2 = first_avail(Avail band (bnot reg_bit(Temp1))),
    I1 = <<
        (jit_arm32_asm:mov(al, Temp1, ?JITSTATE_REG))/binary,
        (jit_arm32_asm:ldr(al, Temp1, {Temp1, ?JITSTATE_FR_OFFSET}))/binary
    >>,
    I2 = jit_arm32_asm:ldr(al, Temp2, {Reg, 4}),
    case Variant band ?JIT_VARIANT_FLOAT32 of
        0 ->
            % Double precision: write both 32-bit parts
            I3 = jit_arm32_asm:str(al, Temp2, {Temp1, F * 8}),
            I4 = jit_arm32_asm:ldr(al, Temp2, {Reg, 8}),
            I5 = jit_arm32_asm:str(al, Temp2, {Temp1, F * 8 + 4}),
            Code = <<I1/binary, I2/binary, I3/binary, I4/binary, I5/binary>>;
        _ ->
            % Single precision: write only first 32-bit part
            I3 = jit_arm32_asm:str(al, Temp2, {Temp1, F * 4}),
            Code = <<I1/binary, I2/binary, I3/binary>>
    end,
    Stream1 = StreamModule:append(Stream0, Code),
    State1 = free_native_register(State0, Reg),
    Regs1 = jit_regs:invalidate_reg(jit_regs:invalidate_reg(State1#state.regs, Temp1), Temp2),
    State1#state{stream = Stream1, regs = Regs1}.

-spec with_temp(
    state(),
    fun((state(), arm32_register(), non_neg_integer()) -> state()),
    fun((jit_regs:regs(), arm32_register()) -> jit_regs:regs())
) -> state().
with_temp(#state{regs = Regs0} = State0, EmitFun, ContentsFun) ->
    AR0 = jit_regs:available_regs(Regs0),
    Temp = first_avail(AR0),
    AT = AR0 band (bnot reg_bit(Temp)),
    State1 = EmitFun(State0#state{regs = jit_regs:set_available_regs(Regs0, AT)}, Temp, AT),
    Regs1 = jit_regs:set_available_regs(ContentsFun(State1#state.regs, Temp), AR0),
    State1#state{regs = Regs1}.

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
    arm32_register(),
    non_neg_integer() | arm32_register(),
    vm_register() | arm32_register()
) -> state().
move_array_element(
    #state{stream_module = StreamModule, stream = _Stream0, regs = Regs0} =
        State0,
    Reg,
    Index,
    {x_reg, X}
) when X < ?MAX_REG andalso is_atom(Reg) andalso is_integer(Index) andalso Index * 4 =< 4095 ->
    %% A same-depth pending store to x[X] is superseded by this one.
    State = pending_elide_prev(State0, X),
    Avail = jit_regs:available_regs(Regs0),
    Temp = first_avail(Avail),
    I1 = jit_arm32_asm:ldr(al, Temp, {Reg, Index * 4}),
    I2 = jit_arm32_asm:str(al, Temp, ?X_REG(X)),
    Stream1 = StreamModule:append(State#state.stream, <<I1/binary, I2/binary>>),
    Regs1 = jit_regs:invalidate_vm_loc(Regs0, {x_reg, X}),
    %% Temp still holds what was just stored: record it, so the next read of
    %% x[X] -- and walking a list there is always one, immediately -- reuses
    %% the register instead of loading back what this str just wrote. This is
    %% what the aarch64 backend already does here.
    Regs2 = jit_regs:set_contents(Regs1, Temp, {x_reg, X}),
    %% The str to x[X] is the last emitted instruction.
    pending_note_store(State#state{stream = Stream1, regs = Regs2}, X);
move_array_element(
    #state{stream_module = StreamModule, regs = Regs0} =
        State0,
    Reg,
    Index,
    {x_reg, X}
) when X < ?MAX_REG andalso is_atom(Reg) andalso is_integer(Index) ->
    StateE = pending_elide_prev(State0, X),
    Avail = jit_regs:available_regs(Regs0),
    Temp1 = first_avail(Avail),
    Temp2 = first_avail(Avail band (bnot reg_bit(Temp1))),
    % For large offsets, use max offset (4092) in ldr + remainder in temp register
    Offset = Index * 4,
    LdrOffset = 4092,
    Remainder = Offset - LdrOffset,
    % Load offset remainder into temp register and add to base
    State1 = mov_immediate(StateE, Temp1, Remainder),
    Stream1 = State1#state.stream,
    % add Temp1, Reg (Temp1 = Temp1 + Reg)
    I1 = jit_arm32_asm:add(al, Temp1, Temp1, Reg),
    % ldr Temp2, [Temp1, #4092]
    I2 = jit_arm32_asm:ldr(al, Temp2, {Temp1, LdrOffset}),
    % str Temp2, [r0, #X*4]
    I3 = jit_arm32_asm:str(al, Temp2, ?X_REG(X)),
    Stream2 = StreamModule:append(Stream1, <<I1/binary, I2/binary, I3/binary>>),
    Regs1 = jit_regs:invalidate_vm_loc(State1#state.regs, {x_reg, X}),
    Regs2 = jit_regs:set_contents(
        jit_regs:invalidate_reg(Regs1, Temp1), Temp2, {x_reg, X}
    ),
    %% The str to x[X] is the last emitted instruction.
    pending_note_store(State1#state{stream = Stream2, regs = Regs2}, X);
move_array_element(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} =
        State,
    Reg,
    Index,
    {ptr, Dest}
) when is_atom(Reg) andalso is_integer(Index) andalso Index * 4 =< 4095 ->
    Avail = jit_regs:available_regs(Regs0),
    Temp = first_avail(Avail),
    I1 = jit_arm32_asm:ldr(al, Temp, {Reg, Index * 4}),
    I2 = jit_arm32_asm:str(al, Temp, {Dest, 0}),
    Stream1 = StreamModule:append(Stream0, <<I1/binary, I2/binary>>),
    Regs1 = jit_regs:invalidate_reg(Regs0, Temp),
    State#state{stream = Stream1, regs = Regs1};
move_array_element(
    #state{stream_module = StreamModule, regs = Regs0} =
        State,
    Reg,
    Index,
    {ptr, Dest}
) when is_atom(Reg) andalso is_integer(Index) ->
    Avail = jit_regs:available_regs(Regs0),
    Temp = first_avail(Avail),
    % For large offsets, use max offset (4092) in ldr + remainder in temp register
    Offset = Index * 4,
    LdrOffset = 4092,
    Remainder = Offset - LdrOffset,
    % Load offset remainder into temp register and add to base
    State1 = mov_immediate(State, Temp, Remainder),
    Stream1 = State1#state.stream,
    I1 = jit_arm32_asm:add(al, Temp, Temp, Reg),
    I2 = jit_arm32_asm:ldr(al, Temp, {Temp, LdrOffset}),
    I3 = jit_arm32_asm:str(al, Temp, {Dest, 0}),
    Stream2 = StreamModule:append(Stream1, <<I1/binary, I2/binary, I3/binary>>),
    Regs1 = jit_regs:invalidate_reg(State1#state.regs, Temp),
    State1#state{stream = Stream2, regs = Regs1};
move_array_element(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} =
        State,
    Reg,
    Index,
    {y_reg, Y}
) when is_atom(Reg) andalso is_integer(Index) andalso Index * 4 =< 4095 ->
    Avail = jit_regs:available_regs(Regs0),
    Temp1 = first_avail(Avail),
    Avail1 = Avail band (bnot reg_bit(Temp1)),
    Temp2 = first_avail(Avail1),
    AT = Avail1 band (bnot reg_bit(Temp2)),
    I1 = jit_arm32_asm:ldr(al, Temp2, {Reg, Index * 4}),
    YCode = str_y_reg(Temp2, Y, Temp1, AT),
    Code = <<I1/binary, YCode/binary>>,
    Stream1 = StreamModule:append(Stream0, Code),
    Regs1 = jit_regs:invalidate_reg(jit_regs:invalidate_reg(Regs0, Temp1), Temp2),
    Regs2 = jit_regs:invalidate_vm_loc(Regs1, {y_reg, Y}),
    State#state{stream = Stream1, regs = Regs2};
move_array_element(
    #state{
        stream_module = StreamModule, regs = Regs0
    } =
        State,
    Reg,
    Index,
    {y_reg, Y}
) when is_atom(Reg) andalso is_integer(Index) ->
    Avail = jit_regs:available_regs(Regs0),
    Temp1 = first_avail(Avail),
    Avail1 = Avail band (bnot reg_bit(Temp1)),
    Temp2 = first_avail(Avail1),
    AT = Avail1 band (bnot reg_bit(Temp2)),
    % For large offsets, use max offset (4092) in ldr + remainder in temp register
    Offset = Index * 4,
    LdrOffset = 4092,
    Remainder = Offset - LdrOffset,
    State1 = mov_immediate(State, Temp2, Remainder),
    Stream1 = State1#state.stream,
    I1 = jit_arm32_asm:add(al, Temp2, Temp2, Reg),
    I2 = jit_arm32_asm:ldr(al, Temp2, {Temp2, LdrOffset}),
    YCode = str_y_reg(Temp2, Y, Temp1, AT),
    Code = <<I1/binary, I2/binary, YCode/binary>>,
    Stream2 = StreamModule:append(Stream1, Code),
    Regs1 = jit_regs:invalidate_reg(jit_regs:invalidate_reg(State1#state.regs, Temp1), Temp2),
    Regs2 = jit_regs:invalidate_vm_loc(Regs1, {y_reg, Y}),
    State1#state{stream = Stream2, regs = Regs2};
move_array_element(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} =
        State,
    {free, Reg},
    Index,
    {y_reg, Y}
) when is_integer(Index) andalso Index * 4 =< 4095 ->
    Avail = jit_regs:available_regs(Regs0),
    Temp = first_avail(Avail),
    AT = Avail band (bnot reg_bit(Temp)),
    I1 = jit_arm32_asm:ldr(al, Reg, {Reg, Index * 4}),
    YCode = str_y_reg(Reg, Y, Temp, AT),
    Code = <<I1/binary, YCode/binary>>,
    Stream1 = StreamModule:append(Stream0, Code),
    Regs1 = jit_regs:invalidate_reg(jit_regs:invalidate_reg(Regs0, Temp), Reg),
    Regs2 = jit_regs:invalidate_vm_loc(Regs1, {y_reg, Y}),
    State#state{stream = Stream1, regs = Regs2};
move_array_element(
    #state{stream_module = StreamModule, regs = Regs0} =
        State,
    {free, Reg},
    Index,
    {y_reg, Y}
) when is_integer(Index) ->
    Avail = jit_regs:available_regs(Regs0),
    Temp1 = first_avail(Avail),
    Avail1 = Avail band (bnot reg_bit(Temp1)),
    Temp2 = first_avail(Avail1),
    AT = Avail1 band (bnot reg_bit(Temp2)),
    % For large offsets, use max offset (4092) in ldr + remainder in a temp
    % register; the element lands in the (freed) base register
    State1 = mov_immediate(State, Temp2, Index * 4 - 4092),
    I1 = jit_arm32_asm:add(al, Temp2, Temp2, Reg),
    I2 = jit_arm32_asm:ldr(al, Reg, {Temp2, 4092}),
    YCode = str_y_reg(Reg, Y, Temp1, AT),
    Code = <<I1/binary, I2/binary, YCode/binary>>,
    Stream1 = StreamModule:append(State1#state.stream, Code),
    Regs1 = jit_regs:invalidate_reg(
        jit_regs:invalidate_reg(jit_regs:invalidate_reg(State1#state.regs, Temp1), Temp2), Reg
    ),
    Regs2 = jit_regs:invalidate_vm_loc(Regs1, {y_reg, Y}),
    State1#state{stream = Stream1, regs = Regs2};
move_array_element(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State, Reg, Index, Dest
) when is_atom(Dest) andalso is_integer(Index) andalso Index * 4 =< 4095 ->
    I1 = jit_arm32_asm:ldr(al, Dest, {Reg, Index * 4}),
    Stream1 = StreamModule:append(Stream0, I1),
    Regs1 = jit_regs:invalidate_reg(Regs0, Dest),
    State#state{stream = Stream1, regs = Regs1};
move_array_element(
    #state{stream_module = StreamModule, regs = Regs0} = State, Reg, Index, Dest
) when is_atom(Dest) andalso is_integer(Index) ->
    % For large offsets, use max offset (4092) in ldr + remainder in a temp
    % register (Dest may be the base register, so it cannot hold the remainder)
    Temp = first_avail(jit_regs:available_regs(Regs0)),
    State1 = mov_immediate(State, Temp, Index * 4 - 4092),
    I1 = jit_arm32_asm:add(al, Temp, Temp, Reg),
    I2 = jit_arm32_asm:ldr(al, Dest, {Temp, 4092}),
    Stream1 = StreamModule:append(State1#state.stream, <<I1/binary, I2/binary>>),
    Regs1 = jit_regs:invalidate_reg(jit_regs:invalidate_reg(State1#state.regs, Temp), Dest),
    State1#state{stream = Stream1, regs = Regs1};
move_array_element(
    #state{
        stream_module = StreamModule,
        stream = _Stream0,
        regs = Regs0
    } = State0,
    Reg,
    {free, IndexReg},
    {x_reg, X}
) when X < ?MAX_REG andalso is_atom(IndexReg) ->
    State = pending_elide_prev(State0, X),
    I1 = jit_arm32_asm:lsl(al, IndexReg, IndexReg, 2),
    I2 = jit_arm32_asm:ldr(al, IndexReg, {Reg, IndexReg}),
    I3 = jit_arm32_asm:str(al, IndexReg, ?X_REG(X)),
    Bit = reg_bit(IndexReg),
    Stream1 = StreamModule:append(State#state.stream, <<I1/binary, I2/binary, I3/binary>>),
    Regs1 = jit_regs:invalidate_vm_loc(Regs0, {x_reg, X}),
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
    I1 = jit_arm32_asm:lsl(al, IndexReg, IndexReg, 2),
    I2 = jit_arm32_asm:ldr(al, IndexReg, {Reg, IndexReg}),
    I3 = jit_arm32_asm:str(al, IndexReg, {PtrReg, 0}),
    Bit = reg_bit(IndexReg),
    Stream1 = StreamModule:append(Stream0, <<I1/binary, I2/binary, I3/binary>>),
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
) when is_atom(IndexReg) ->
    AvailableRegs0 = jit_regs:available_regs(Regs0),
    I1 = jit_arm32_asm:lsl(al, IndexReg, IndexReg, 2),
    I2 = jit_arm32_asm:ldr(al, IndexReg, {Reg, IndexReg}),
    Temp = first_avail(AvailableRegs0),
    TempBit = reg_bit(Temp),
    AT = mask_to_list(AvailableRegs0 band (bnot TempBit)),
    Code = str_y_reg(IndexReg, Y, Temp, AT),
    I3 = Code,
    Bit = reg_bit(IndexReg),
    Stream1 = StreamModule:append(
        Stream0, <<I1/binary, I2/binary, I3/binary>>
    ),
    Regs1 = jit_regs:invalidate_reg(jit_regs:invalidate_reg(Regs0, Temp), IndexReg),
    Regs2 = jit_regs:invalidate_vm_loc(Regs1, {y_reg, Y}),
    State#state{
        stream = Stream1,
        regs = jit_regs:free_reg(Regs2, Bit)
    }.

%% @doc move reg[x] to a vm or native register
-spec get_array_element(state(), arm32_register() | {free, arm32_register()}, non_neg_integer()) ->
    {state(), arm32_register()}.
get_array_element(
    #state{
        stream_module = StreamModule,
        stream = Stream0,
        regs = Regs0
    } = State,
    {free, Reg},
    Index
) when Index * 4 =< 4095 ->
    I1 = jit_arm32_asm:ldr(al, Reg, {Reg, Index * 4}),
    Stream1 = StreamModule:append(Stream0, <<I1/binary>>),
    Regs1 = jit_regs:invalidate_reg(Regs0, Reg),
    {State#state{stream = Stream1, regs = Regs1}, Reg};
get_array_element(
    #state{
        stream_module = StreamModule,
        regs = Regs0
    } = State,
    {free, Reg},
    Index
) ->
    Avail = jit_regs:available_regs(Regs0),
    Temp = first_avail(Avail),
    % For large offsets, split into ldr immediate (max 4092) + remainder in temp register
    Offset = Index * 4,
    Remainder = Offset - 4092,
    State1 = mov_immediate(State, Temp, Remainder),
    Stream1 = State1#state.stream,
    I1 = jit_arm32_asm:add(al, Reg, Reg, Temp),
    I2 = jit_arm32_asm:ldr(al, Reg, {Reg, 4092}),
    Stream2 = StreamModule:append(Stream1, <<I1/binary, I2/binary>>),
    Regs1 = jit_regs:invalidate_reg(State1#state.regs, Reg),
    {State1#state{stream = Stream2, regs = Regs1}, Reg};
get_array_element(
    #state{
        stream_module = StreamModule,
        stream = Stream0,
        regs = Regs0
    } = State,
    Reg,
    Index
) when Index * 4 =< 4095 ->
    Avail = jit_regs:available_regs(Regs0),
    ElemReg = first_avail(Avail),
    ElemBit = reg_bit(ElemReg),
    I1 = jit_arm32_asm:ldr(al, ElemReg, {Reg, Index * 4}),
    Stream1 = StreamModule:append(Stream0, <<I1/binary>>),
    Regs1 = jit_regs:invalidate_reg(Regs0, ElemReg),
    {
        State#state{
            stream = Stream1,
            regs = jit_regs:alloc_reg(Regs1, ElemBit)
        },
        ElemReg
    };
get_array_element(
    #state{
        stream_module = StreamModule,
        regs = Regs0
    } = State,
    Reg,
    Index
) ->
    Avail = jit_regs:available_regs(Regs0),
    ElemReg = first_avail(Avail),
    ElemBit = reg_bit(ElemReg),
    Avail1 = Avail band (bnot ElemBit),
    Temp = first_avail(Avail1),
    % For large offsets, split into ldr immediate (max 4092) + remainder in temp register
    Offset = Index * 4,
    Remainder = Offset - 4092,
    % Load offset remainder into temp register
    State1 = mov_immediate(State, Temp, Remainder),
    Stream1 = State1#state.stream,
    I1 = jit_arm32_asm:add(al, Temp, Temp, Reg),
    I2 = jit_arm32_asm:ldr(al, ElemReg, {Temp, 4092}),
    Stream2 = StreamModule:append(Stream1, <<I1/binary, I2/binary>>),
    Regs1 = jit_regs:invalidate_reg(State1#state.regs, ElemReg),
    {
        State1#state{
            stream = Stream2,
            regs = jit_regs:alloc_reg(Regs1, ElemBit)
        },
        ElemReg
    }.

%% @doc move an integer, a vm or native register to reg[x]
-spec move_to_array_element(
    state(), integer() | vm_register() | arm32_register(), arm32_register(), non_neg_integer()
) -> state().
move_to_array_element(State, Value, Reg, Index) ->
    %% put_tuple2, put_map and update_record store their elements one after
    %% another, and a run of stores whose offsets all encode directly adds no
    %% literal, so nothing else would check the pending pool. A wide tuple or
    %% map then walks the oldest ldr out of its own 4095 byte range. Bound the
    %% run here: one element emits a handful of instructions at most.
    move_to_array_element0(maybe_flush_literal_pool(State), Value, Reg, Index).

move_to_array_element0(
    #state{stream_module = StreamModule, stream = Stream0} = State0,
    ValueReg,
    Reg,
    Index
) when ?IS_GPR(ValueReg) andalso ?IS_GPR(Reg) andalso is_integer(Index) andalso Index < 32 ->
    I1 = jit_arm32_asm:str(al, ValueReg, {Reg, Index * 4}),
    Stream1 = StreamModule:append(Stream0, I1),
    State0#state{stream = Stream1};
move_to_array_element0(
    #state{stream_module = StreamModule, regs = Regs0} = State0,
    ValueReg,
    Reg,
    Index
) when ?IS_GPR(ValueReg) andalso ?IS_GPR(Reg) andalso is_integer(Index) ->
    Avail = jit_regs:available_regs(Regs0),
    Temp = first_avail(Avail),
    % For large offsets, split into str immediate (max 4092) + remainder in temp register
    Offset = Index * 4,
    Remainder = Offset - 4092,
    % Load offset remainder into temp register
    State1 = mov_immediate(State0, Temp, Remainder),
    Stream1 = State1#state.stream,
    I1 = jit_arm32_asm:add(al, Temp, Temp, Reg),
    I2 = jit_arm32_asm:str(al, ValueReg, {Temp, 4092}),
    Stream2 = StreamModule:append(Stream1, <<I1/binary, I2/binary>>),
    Regs1 = jit_regs:invalidate_reg(State1#state.regs, Temp),
    State1#state{stream = Stream2, regs = Regs1};
move_to_array_element0(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} =
        State0,
    ValueReg,
    Reg,
    IndexReg
) when ?IS_GPR(ValueReg) andalso ?IS_GPR(Reg) andalso ?IS_GPR(IndexReg) ->
    Avail = jit_regs:available_regs(Regs0),
    Temp = first_avail(Avail),
    I1 = jit_arm32_asm:mov(al, Temp, IndexReg),
    I2 = jit_arm32_asm:lsl(al, Temp, Temp, 2),
    I3 = jit_arm32_asm:str(al, ValueReg, {Reg, Temp}),
    Stream1 = StreamModule:append(Stream0, <<I1/binary, I2/binary, I3/binary>>),
    Regs1 = jit_regs:invalidate_reg(Regs0, Temp),
    State0#state{stream = Stream1, regs = Regs1};
move_to_array_element0(
    State0,
    Value,
    Reg,
    Index
) when not ?IS_GPR(Value) andalso ?IS_GPR(Reg) ->
    {State1, Temp} = copy_to_native_register(State0, Value),
    State2 = move_to_array_element0(State1, Temp, Reg, Index),
    free_native_register(State2, Temp).

move_to_array_element(
    State,
    Value,
    BaseReg,
    IndexReg,
    Offset
) when is_integer(IndexReg) andalso is_integer(Offset) ->
    move_to_array_element(State, Value, BaseReg, IndexReg + Offset);
move_to_array_element(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State,
    ValueReg,
    BaseReg,
    IndexReg,
    Offset
) when ?IS_GPR(ValueReg) andalso ?IS_GPR(IndexReg) andalso is_integer(Offset) ->
    Avail = jit_regs:available_regs(Regs0),
    Temp = first_avail(Avail),
    I1 = jit_arm32_asm:add(al, Temp, IndexReg, Offset),
    I2 = jit_arm32_asm:lsl(al, Temp, Temp, 2),
    I3 = jit_arm32_asm:str(al, ValueReg, {BaseReg, Temp}),
    Stream1 = StreamModule:append(Stream0, <<I1/binary, I2/binary, I3/binary>>),
    State#state{stream = Stream1};
move_to_array_element(
    State0,
    Value,
    BaseReg,
    IndexReg,
    Offset
) ->
    {State1, ValueReg} = copy_to_native_register(State0, Value),
    Temp = first_avail(jit_regs:available_regs(State1#state.regs)),
    I1 = jit_arm32_asm:add(al, Temp, IndexReg, Offset),
    I2 = jit_arm32_asm:lsl(al, Temp, Temp, 2),
    I3 = jit_arm32_asm:str(al, ValueReg, {BaseReg, Temp}),
    Stream1 = (State1#state.stream_module):append(
        State1#state.stream, <<I1/binary, I2/binary, I3/binary>>
    ),
    State2 = State1#state{stream = Stream1},
    free_native_register(State2, ValueReg).

-spec move_to_native_register(state(), value() | cp) -> {state(), arm32_register()}.
move_to_native_register(State, Reg) when ?IS_GPR(Reg) ->
    {State, Reg};
move_to_native_register(#state{regs = Regs} = State, Value) ->
    Contents = value_to_contents(Value),
    case Contents =/= unknown andalso jit_regs:find_reg_with_contents(Regs, Contents) of
        {ok, CachedReg} ->
            Bit = reg_bit(CachedReg),
            Used = jit_regs:used_regs(Regs),
            case Used band Bit of
                0 ->
                    Avail = jit_regs:available_regs(Regs),
                    case Avail band Bit of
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
    #state{
        stream_module = StreamModule,
        stream = Stream0,
        regs = Regs0
    } = State,
    cp,
    Contents
) ->
    Avail = jit_regs:available_regs(Regs0),
    Reg = first_avail(Avail),
    Bit = reg_bit(Reg),
    I1 = jit_arm32_asm:ldr(al, Reg, ?CP),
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
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State,
    {ptr, Reg},
    _Contents
) when is_atom(Reg) ->
    I1 = jit_arm32_asm:ldr(al, Reg, {Reg, 0}),
    Stream1 = StreamModule:append(Stream0, I1),
    Regs1 = jit_regs:invalidate_reg(Regs0, Reg),
    {State#state{stream = Stream1, regs = Regs1}, Reg};
move_to_native_register_emit(
    #state{regs = Regs0} = State0,
    Imm,
    Contents
) when
    is_integer(Imm)
->
    Avail = jit_regs:available_regs(Regs0),
    Reg = first_avail(Avail),
    Bit = reg_bit(Reg),
    Regs1 = jit_regs:set_contents(Regs0, Reg, Contents),
    Regs2 = jit_regs:alloc_reg(Regs1, Bit),
    State1 = State0#state{regs = Regs2},
    {move_to_native_register(State1, Imm, Reg), Reg};
move_to_native_register_emit(
    #state{
        stream_module = StreamModule,
        stream = Stream0,
        regs = Regs0
    } = State,
    {x_reg, extra},
    Contents
) ->
    Avail = jit_regs:available_regs(Regs0),
    Reg = first_avail(Avail),
    Bit = reg_bit(Reg),
    I1 = jit_arm32_asm:ldr(al, Reg, ?X_REG(?MAX_REG)),
    Stream1 = StreamModule:append(Stream0, I1),
    Regs1 = jit_regs:set_contents(Regs0, Reg, Contents),
    Regs2 = jit_regs:alloc_reg(Regs1, Bit),
    {State#state{stream = Stream1, regs = Regs2}, Reg};
move_to_native_register_emit(
    StateP,
    {x_reg, X},
    Contents
) when
    X < ?MAX_REG
->
    %% Cache miss: this loads ctx->x[X] from memory, so keep its pending store.
    #state{
        stream_module = StreamModule,
        stream = Stream0,
        regs = Regs0
    } = State = pending_clear_x(StateP, X),
    Avail = jit_regs:available_regs(Regs0),
    Reg = first_avail(Avail),
    Bit = reg_bit(Reg),
    I1 = jit_arm32_asm:ldr(al, Reg, ?X_REG(X)),
    Stream1 = StreamModule:append(Stream0, I1),
    Regs1 = jit_regs:set_contents(Regs0, Reg, Contents),
    Regs2 = jit_regs:alloc_reg(Regs1, Bit),
    {State#state{stream = Stream1, regs = Regs2}, Reg};
move_to_native_register_emit(
    #state{regs = Regs0} = State,
    {y_reg, Y},
    Contents
) ->
    Avail = jit_regs:available_regs(Regs0),
    Reg = first_avail(Avail),
    Bit = reg_bit(Reg),
    AvailT = Avail band (bnot Bit),
    State1 = ldr_y_reg(
        State#state{regs = jit_regs:alloc_reg(Regs0, Bit)},
        Reg,
        Y,
        AvailT
    ),
    Regs1 = jit_regs:set_contents(State1#state.regs, Reg, Contents),
    {State1#state{regs = Regs1}, Reg};
move_to_native_register_emit(
    #state{
        stream_module = StreamModule,
        stream = Stream0,
        regs = Regs0
    } = State,
    {fp_reg, F},
    _Contents
) ->
    Avail = jit_regs:available_regs(Regs0),
    Used = jit_regs:used_regs(Regs0),
    RegA = first_avail(Avail),
    BitA = reg_bit(RegA),
    Avail1 = Avail band (bnot BitA),
    RegB = first_avail(Avail1),
    BitB = reg_bit(RegB),
    AvailT = Avail1 band (bnot BitB),
    I1 = <<
        (jit_arm32_asm:mov(al, RegB, ?JITSTATE_REG))/binary,
        (jit_arm32_asm:ldr(al, RegB, {RegB, ?JITSTATE_FR_OFFSET}))/binary
    >>,
    I2 = jit_arm32_asm:ldr(al, RegA, {RegB, F * 8}),
    I3 = jit_arm32_asm:ldr(al, RegB, {RegB, F * 8 + 4}),
    Code = <<I1/binary, I2/binary, I3/binary>>,
    Stream1 = StreamModule:append(Stream0, Code),
    Regs1 = jit_regs:set_masks(Regs0, AvailT, Used bor BitA bor BitB),
    {State#state{stream = Stream1, regs = Regs1}, {fp, RegA, RegB}}.

-spec move_to_native_register(state(), value(), arm32_register()) -> state().
move_to_native_register(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State, RegSrc, RegDst
) when is_atom(RegSrc) ->
    I = jit_arm32_asm:mov(al, RegDst, RegSrc),
    Stream1 = StreamModule:append(Stream0, I),
    SrcContents = jit_regs:get_contents(Regs0, RegSrc),
    Regs1 = jit_regs:set_contents(Regs0, RegDst, SrcContents),
    State#state{stream = Stream1, regs = Regs1};
move_to_native_register(State, ValSrc, RegDst) when is_integer(ValSrc) ->
    State1 = mov_immediate(State, RegDst, ValSrc),
    #state{regs = Regs0} = State1,
    Regs1 = jit_regs:set_contents(Regs0, RegDst, {imm, ValSrc}),
    State1#state{regs = Regs1};
move_to_native_register(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State, {ptr, Reg}, RegDst
) when ?IS_GPR(Reg) ->
    I1 = jit_arm32_asm:ldr(al, RegDst, {Reg, 0}),
    Stream1 = StreamModule:append(Stream0, I1),
    Regs1 = jit_regs:invalidate_reg(Regs0, RegDst),
    State#state{stream = Stream1, regs = Regs1};
move_to_native_register(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State,
    {x_reg, extra},
    RegDst
) ->
    I1 = jit_arm32_asm:ldr(al, RegDst, ?X_REG(?MAX_REG)),
    Stream1 = StreamModule:append(Stream0, I1),
    Regs1 = jit_regs:set_contents(Regs0, RegDst, {x_reg, extra}),
    State#state{stream = Stream1, regs = Regs1};
move_to_native_register(
    StateP, {x_reg, X}, RegDst
) when
    X < ?MAX_REG
->
    %% Reads ctx->x[X] from memory: keep its pending store.
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} =
        State = pending_clear_x(StateP, X),
    I1 = jit_arm32_asm:ldr(al, RegDst, ?X_REG(X)),
    Stream1 = StreamModule:append(Stream0, I1),
    Regs1 = jit_regs:set_contents(Regs0, RegDst, {x_reg, X}),
    State#state{stream = Stream1, regs = Regs1};
move_to_native_register(
    #state{regs = Regs0} = State,
    {y_reg, Y},
    RegDst
) ->
    AT = jit_regs:available_regs(Regs0),
    State1 = ldr_y_reg(State, RegDst, Y, AT),
    #state{regs = Regs1} = State1,
    Regs2 = jit_regs:set_contents(Regs1, RegDst, {y_reg, Y}),
    State1#state{regs = Regs2};
move_to_native_register(
    #state{
        stream_module = StreamModule,
        stream = Stream0
    } = State,
    {fp_reg, F},
    {fp, RegA, RegB}
) ->
    I1 = <<
        (jit_arm32_asm:mov(al, RegB, ?JITSTATE_REG))/binary,
        (jit_arm32_asm:ldr(al, RegB, {RegB, ?JITSTATE_FR_OFFSET}))/binary
    >>,
    I2 = jit_arm32_asm:ldr(al, RegA, {RegB, F * 8}),
    I3 = jit_arm32_asm:ldr(al, RegB, {RegB, F * 8 + 4}),
    Code = <<I1/binary, I2/binary, I3/binary>>,
    Stream1 = StreamModule:append(Stream0, Code),
    State#state{stream = Stream1}.

-spec copy_to_native_register(state(), value()) -> {state(), arm32_register()}.
copy_to_native_register(
    #state{
        stream_module = StreamModule,
        stream = Stream0,
        regs = Regs0
    } = State,
    Reg
) when is_atom(Reg) ->
    Avail = jit_regs:available_regs(Regs0),
    SaveReg = first_avail(Avail),
    SaveBit = reg_bit(SaveReg),
    I1 = jit_arm32_asm:mov(al, SaveReg, Reg),
    Stream1 = StreamModule:append(Stream0, I1),
    SrcContents = jit_regs:get_contents(Regs0, Reg),
    Regs1 = jit_regs:set_contents(Regs0, SaveReg, SrcContents),
    Regs2 = jit_regs:alloc_reg(Regs1, SaveBit),
    {
        State#state{
            stream = Stream1,
            regs = Regs2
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
    Avail = jit_regs:available_regs(Regs0),
    SaveReg = first_avail(Avail),
    SaveBit = reg_bit(SaveReg),
    I1 = jit_arm32_asm:ldr(al, SaveReg, {Reg, 0}),
    Stream1 = StreamModule:append(Stream0, I1),
    Regs1 = jit_regs:invalidate_reg(Regs0, SaveReg),
    Regs2 = jit_regs:alloc_reg(Regs1, SaveBit),
    {
        State#state{
            stream = Stream1,
            regs = Regs2
        },
        SaveReg
    };
copy_to_native_register(State, Reg) ->
    move_to_native_register(State, Reg).

move_to_cp(
    #state{regs = Regs0} = State,
    {y_reg, Y}
) ->
    Avail = jit_regs:available_regs(Regs0),
    Reg = first_avail(Avail),
    AvailT = Avail band (bnot reg_bit(Reg)),
    % The saved cp spans two slots: y[Y] = offset word (-> ?CP), y[Y+1] = Module*
    % (-> ?CP_MODULE). Copy both into ctx->cp.
    State1 = ldr_y_reg(State, Reg, Y, AvailT),
    SM = State1#state.stream_module,
    Stream1 = SM:append(State1#state.stream, jit_arm32_asm:str(al, Reg, ?CP)),
    State2 = ldr_y_reg(State1#state{stream = Stream1}, Reg, Y + 1, AvailT),
    Stream2 = SM:append(State2#state.stream, jit_arm32_asm:str(al, Reg, ?CP_MODULE)),
    State2#state{stream = Stream2}.

increment_sp(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State,
    Offset
) ->
    %% e is pinned: bump the register directly.
    Code = jit_arm32_asm:add(al, ?E_REG, ?E_REG, Offset * 4),
    Stream1 = StreamModule:append(Stream0, Code),
    State#state{stream = Stream1, regs = jit_regs:invalidate_y_regs(Regs0)}.

set_continuation_to_label(
    StateP,
    Label
) ->
    %% Re-entry point with unknown x-cache state: commit pending stores.
    #state{
        stream_module = StreamModule,
        stream = Stream0,
        offset = JumpTableOffset,
        regs = Regs0
    } = State = pending_clear_all(StateP),
    Avail = jit_regs:available_regs(Regs0),
    Temp1 = first_avail(Avail),
    Temp2 = first_avail(Avail band (bnot reg_bit(Temp1))),
    % Calculate jump table entry offset
    JumpTableEntryOffset = (Label * ?JUMP_TABLE_ENTRY_SIZE) + JumpTableOffset,

    PCOffset = StreamModule:offset(Stream0),
    % A data-processing instruction reads pc as its own offset + 8.
    Displacement = JumpTableEntryOffset - PCOffset - 8,

    State1 = materialize_pc_relative(State, Temp1, Temp2, Displacement),

    % jit_state is pinned, so the continuation stores straight through it.
    IStore = jit_arm32_asm:str(al, Temp2, ?JITSTATE_CONTINUATION(?JITSTATE_REG)),
    Stream2 = StreamModule:append(State1#state.stream, IStore),
    Regs1 = jit_regs:invalidate_reg(jit_regs:invalidate_reg(State#state.regs, Temp1), Temp2),
    State1#state{stream = Stream2, regs = Regs1}.

%% @private
%% Put pc + Displacement in Dst. The jump table sits at the module start and
%% these sites are after it, so the displacement is almost always a small
%% negative number that one `sub Dst, pc, #imm' covers; a 16-bit one takes a
%% second add/sub of the low byte, exactly as rewrite_cp_offset/3 splits its
%% ADRL. Anything wider falls back to materializing pc and the displacement
%% separately, which is what this used to do unconditionally.
materialize_pc_relative(
    #state{stream_module = StreamModule, stream = Stream0} = State, Scratch, Dst, Displacement
) ->
    Op =
        case Displacement < 0 of
            true -> fun jit_arm32_asm:sub/4;
            false -> fun jit_arm32_asm:add/4
        end,
    Magnitude = abs(Displacement),
    Low = Magnitude band 16#FF,
    High = Magnitude - Low,
    case {jit_arm32_asm:encode_imm(Magnitude), Magnitude =< 16#FFFF} of
        {false, false} ->
            I1 = jit_arm32_asm:mov(al, Scratch, pc),
            State1 = mov_immediate(
                State#state{stream = StreamModule:append(Stream0, I1)}, Dst, Displacement
            ),
            I2 = jit_arm32_asm:add(al, Dst, Dst, Scratch),
            State1#state{stream = StreamModule:append(State1#state.stream, I2)};
        {false, true} ->
            Code = <<
                (Op(al, Dst, pc, High))/binary,
                (Op(al, Dst, Dst, Low))/binary
            >>,
            State#state{stream = StreamModule:append(Stream0, Code)};
        _ ->
            State#state{stream = StreamModule:append(Stream0, Op(al, Dst, pc, Magnitude))}
    end.

%% @doc Set the continuation to a given offset
%% Return a reference so the offset will be updated with update_branches
%% This is only used with OP_WAIT_TIMEOUT and the offset is after the current
%% code and not too far, so we can use add(Rd, pc, #imm) instruction.
set_continuation_to_offset(
    StateP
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
    % In ARM32, use add(al, Temp, pc, #imm) as placeholder - will be patched
    % pc reads as Offset + 8, so add(al, Temp, pc, 0) gives Offset + 8
    % We need to patch this to add(al, Temp, pc, TargetOffset - Offset - 8)
    ?ASSERT(byte_size(jit_arm32_asm:add(al, Temp, pc, 0)) =:= 4),
    I1 = <<16#FFFFFFFF:32>>,
    BrEntry = {Offset, {add_pc, Temp}},
    I3 = jit_arm32_asm:str(al, Temp, ?JITSTATE_CONTINUATION(?JITSTATE_REG)),
    Code = <<I1/binary, I3/binary>>,
    Stream1 = StreamModule:append(Stream0, Code),
    Regs1 = jit_regs:invalidate_reg(Regs0, Temp),
    {
        State#state{stream = Stream1, branches = Branches#{OffsetRef => [BrEntry]}, regs = Regs1},
        OffsetRef
    }.

%% @doc Implement a continuation entry point.
-spec continuation_entry_point(#state{}) -> #state{}.
continuation_entry_point(
    StateP
) ->
    %% Resumption target: re-entry with unknown x-cache state.
    #state{
        stream_module = StreamModule,
        stream = Stream0
    } = State = pending_clear_all(StateP),
    % No prologue: the dispatch loop owns saving r4-r11 and re-seeds the
    % pinned registers on re-entry.
    _ = StreamModule,
    State#state{stream = Stream0}.

get_module_index(
    #state{
        stream_module = StreamModule,
        stream = Stream0,
        regs = Regs0
    } = State
) ->
    Avail = jit_regs:available_regs(Regs0),
    Reg = first_avail(Avail),
    RegBit = reg_bit(Reg),
    I1b = jit_arm32_asm:ldr(al, Reg, ?JITSTATE_MODULE(?JITSTATE_REG)),
    I2 = jit_arm32_asm:ldr(al, Reg, ?MODULE_INDEX(Reg)),
    Code = <<I1b/binary, I2/binary>>,
    Stream1 = StreamModule:append(Stream0, Code),
    Regs1 = Regs0,
    Regs2 = jit_regs:set_contents(Regs1, Reg, module_index),
    Regs3 = jit_regs:alloc_reg(Regs2, RegBit),
    {
        State#state{
            stream = Stream1,
            regs = Regs3
        },
        Reg
    }.

%% @doc Load the catch id of the current module's label 0 into a native register.
get_module_catch_labels_base(
    #state{
        stream_module = StreamModule,
        stream = Stream0,
        regs = Regs0
    } = State
) ->
    Avail = jit_regs:available_regs(Regs0),
    Reg = first_avail(Avail),
    RegBit = reg_bit(Reg),
    I1b = jit_arm32_asm:ldr(al, Reg, ?JITSTATE_MODULE(?JITSTATE_REG)),
    I2 = jit_arm32_asm:ldr(al, Reg, ?MODULE_CATCH_LABELS_BASE(Reg)),
    Code = <<I1b/binary, I2/binary>>,
    Stream1 = StreamModule:append(Stream0, Code),
    Regs1 = Regs0,
    Regs2 = jit_regs:set_contents(Regs1, Reg, catch_labels_base),
    Regs3 = jit_regs:alloc_reg(Regs2, RegBit),
    {
        State#state{
            stream = Stream1,
            regs = Regs3
        },
        Reg
    }.

%% @doc Load the current module pointer (jit_state->module) into a register.
get_module(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State
) ->
    Avail = jit_regs:available_regs(Regs0),
    Reg = first_avail(Avail),
    RegBit = reg_bit(Reg),
    I1b = jit_arm32_asm:ldr(al, Reg, ?JITSTATE_MODULE(?JITSTATE_REG)),
    Stream1 = StreamModule:append(Stream0, I1b),
    Regs1 = jit_regs:invalidate_reg(Regs0, Reg),
    Regs2 = jit_regs:alloc_reg(Regs1, RegBit),
    {State#state{stream = Stream1, regs = Regs2}, Reg}.

%% @doc Load the Module pointer stored in ctx->cp (?CP_MODULE) into a register.
get_cp_module(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State
) ->
    Avail = jit_regs:available_regs(Regs0),
    Reg = first_avail(Avail),
    RegBit = reg_bit(Reg),
    I = jit_arm32_asm:ldr(al, Reg, ?CP_MODULE),
    Stream1 = StreamModule:append(Stream0, I),
    Regs1 = jit_regs:invalidate_reg(Regs0, Reg),
    Regs2 = jit_regs:alloc_reg(Regs1, RegBit),
    {State#state{stream = Stream1, regs = Regs2}, Reg}.

%% @doc Load the offset word (offset << 2) stored in ctx->cp (?CP) into a register.
get_cp_offset(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State
) ->
    Avail = jit_regs:available_regs(Regs0),
    Reg = first_avail(Avail),
    RegBit = reg_bit(Reg),
    I = jit_arm32_asm:ldr(al, Reg, ?CP),
    Stream1 = StreamModule:append(Stream0, I),
    Regs1 = jit_regs:invalidate_reg(Regs0, Reg),
    Regs2 = jit_regs:alloc_reg(Regs1, RegBit),
    {State#state{stream = Stream1, regs = Regs2}, Reg}.

%% @doc Load the global atom index for a module-local atom index.
%% Returns a register holding the raw 32-bit global atom index (untagged); the
%% caller (jit.erl) applies the term tag (shift_left 6, add 16#B) afterwards.
get_module_atom_index(
    #state{
        stream_module = StreamModule,
        stream = Stream0,
        regs = Regs0
    } = State,
    AtomIndex
) ->
    Avail = jit_regs:available_regs(Regs0),
    Reg = first_avail(Avail),
    RegBit = reg_bit(Reg),
    Avail1 = Avail band (bnot RegBit),
    TempJitState = first_avail(Avail1),
    I1b = jit_arm32_asm:ldr(al, Reg, ?JITSTATE_MODULE(?JITSTATE_REG)),
    % Reg = module->local_atoms_to_global_table
    I2 = jit_arm32_asm:ldr(al, Reg, ?MODULE_LOCAL_ATOMS_TABLE(Reg)),
    Stream1 = StreamModule:append(Stream0, <<I1b/binary, I2/binary>>),
    % Reg = local_atoms_to_global_table[AtomIndex] (table is uint32_t[]; each
    % entry is 4 bytes). ldr immediate offset range is 0..4095. For larger
    % offsets, materialize the offset into a temp register (reusing TempJitState,
    % which is free after the jit_state load), add it to the base, then ldr at
    % offset 0.
    Offset = AtomIndex * 4,
    State2 =
        case Offset =< 4095 of
            true ->
                I3 = jit_arm32_asm:ldr(al, Reg, {Reg, Offset}),
                State#state{
                    stream = StreamModule:append(Stream1, I3),
                    regs = Regs0
                };
            false ->
                StateOff = mov_immediate(
                    State#state{stream = Stream1, regs = Regs0}, TempJitState, Offset
                ),
                I3 = jit_arm32_asm:add(al, Reg, Reg, TempJitState),
                I4 = jit_arm32_asm:ldr(al, Reg, {Reg, 0}),
                StateOff#state{
                    stream = StreamModule:append(StateOff#state.stream, <<I3/binary, I4/binary>>)
                }
        end,
    Regs1 = jit_regs:invalidate_reg(State2#state.regs, TempJitState),
    Regs2 = jit_regs:set_contents(Regs1, Reg, {atom_index, AtomIndex}),
    Regs3 = jit_regs:alloc_reg(Regs2, RegBit),
    {
        State2#state{
            regs = Regs3
        },
        Reg
    }.

%% @doc Load a literal of the module into a fresh register, i.e.
%% jit_state->module->literals_table[Index].cached_term. A literal is built the
%% first time it is used and its entry is 0 until then: this is the cold arm, at
%% the module tail, where the primitive is called. Neither arm changes any other
%% register, so what is cached in registers remains so.
%%
%% module_load_literal reads cached_term with an acquire load; a plain one is
%% enough here. The term is published with a release store, once the literal it
%% points to is written, never to be changed nor moved. Generated code only gets
%% to the literal through the pointer it has just loaded, and the architecture
%% orders a load after the one its address depends on. A load that misses the
%% store reads 0, and the primitive takes a lock.
-spec get_module_literal(state(), non_neg_integer()) -> {state(), arm32_register()}.
get_module_literal(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State0, Index
) ->
    Reg = first_avail(jit_regs:available_regs(Regs0)),
    Offset = Index * ?LITERAL_ENTRY_SIZE + ?LITERAL_ENTRY_CACHED_TERM,
    %% The ldr immediate reaches an offset of 4095. What is above goes in rotated
    %% immediates, 8 bits each.
    AddHigh = <<
        <<(jit_arm32_asm:add(al, Reg, Reg, High))/binary>>
     || High <- [Offset band 16#FF000, Offset band 16#FF00000], High =/= 0
    >>,
    Code = <<
        (jit_arm32_asm:ldr(al, Reg, ?JITSTATE_MODULE(?JITSTATE_REG)))/binary,
        (jit_arm32_asm:ldr(al, Reg, ?MODULE_LITERALS_TABLE(Reg)))/binary,
        AddHigh/binary,
        (jit_arm32_asm:ldr(al, Reg, {Reg, Offset band 16#FFF}))/binary
    >>,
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
    {State2#state{deferred_stubs = [{ColdRef, ColdArm} | DS]}, Reg}.

%% @private The cold arm of a site: Reg = index in, literal out. lr is saved, and
%% ip with it to keep the stack aligned.
emit_module_literal_cold_arm(
    #state{stream_module = StreamModule, stream = Stream0} = State0,
    Index,
    Reg,
    StubRef,
    JoinOffset
) ->
    Saved = [?IP_REG, lr],
    Stream1 = StreamModule:append(Stream0, jit_arm32_asm:push(Saved)),
    State1 = mov_immediate(State0#state{stream = Stream1}, Reg, Index),
    #state{stream = Stream2} = State2 = bl_to_label(State1, StubRef),
    Stream3 = StreamModule:append(Stream2, jit_arm32_asm:pop(Saved)),
    Rel = JoinOffset - StreamModule:offset(Stream3),
    Stream4 = StreamModule:append(Stream3, jit_arm32_asm:b(al, Rel)),
    flush_literal_pool(State2#state{stream = Stream4}).

%% @private What the cold arms of a module that load to Reg share: a call to the
%% primitive that preserves every other register, lr included. All of them count
%% as used, so that call_primitive/3 saves them.
emit_module_literal_stub_body(#state{regs = Regs0} = State0, Reg) ->
    Regs1 = jit_regs:set_masks(Regs0, 0, ?AVAILABLE_REGS_MASK),
    {#state{stream_module = StreamModule, stream = Stream1} = State1, Reg} = call_primitive(
        State0#state{regs = Regs1}, ?PRIM_MODULE_LOAD_LITERAL, [ctx, jit_state, {free, Reg}]
    ),
    State1#state{stream = StreamModule:append(Stream1, jit_arm32_asm:bx(al, lr))}.

%% @doc Perform an AND of a register with an immediate.
%% ARM data-processing immediates are a byte rotated by an even amount, and BIC
%% is AND-NOT, so between the two every mask the JIT actually uses --
%% ?TERM_PRIMARY_CLEAR_MASK (-4), ?TERM_BOXED_TAG_MASK (0x3F), the 24-bit mask
%% -- fits in one instruction, with no literal and no scratch register. Only a
%% mask that is neither goes through a materialized immediate.
and_(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State0,
    {free, Reg},
    SrcReg
) when
    is_atom(SrcReg)
->
    I = jit_arm32_asm:and_(al, Reg, Reg, SrcReg),
    Stream1 = StreamModule:append(Stream0, I),
    Regs1 = jit_regs:invalidate_reg(Regs0, Reg),
    {State0#state{stream = Stream1, regs = Regs1}, Reg};
and_(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State0,
    {free, Reg},
    Val
) when is_integer(Val) ->
    case logical_immediate(Val) of
        none ->
            and_materialized(State0, Reg, Val);
        {Op, Imm} ->
            I =
                case Op of
                    plain -> jit_arm32_asm:and_(al, Reg, Reg, Imm);
                    inverted -> jit_arm32_asm:bic(al, Reg, Reg, Imm)
                end,
            Stream1 = StreamModule:append(Stream0, I),
            {State0#state{stream = Stream1, regs = jit_regs:invalidate_reg(Regs0, Reg)}, Reg}
    end;
and_(
    #state{stream_module = StreamModule, regs = Regs0} =
        State0,
    Reg,
    ?TERM_PRIMARY_CLEAR_MASK
) ->
    Avail = jit_regs:available_regs(Regs0),
    ResultReg = first_avail(Avail),
    ResultBit = reg_bit(ResultReg),
    I1 = jit_arm32_asm:bic(al, ResultReg, Reg, bnot ?TERM_PRIMARY_CLEAR_MASK),
    Stream1 = StreamModule:append(State0#state.stream, I1),
    Regs1 = jit_regs:invalidate_reg(Regs0, ResultReg),
    {
        State0#state{
            stream = Stream1,
            regs = jit_regs:alloc_reg(Regs1, ResultBit)
        },
        ResultReg
    }.

%% @private
%% How an ARM data-processing instruction can take Mask: directly as a rotated
%% byte, as the complement of one via BIC, or not at all.
-spec logical_immediate(integer()) -> {plain | inverted, non_neg_integer()} | none.
logical_immediate(Mask) ->
    Val = Mask band 16#FFFFFFFF,
    case jit_arm32_asm:encode_imm(Val) of
        false ->
            Inverted = (bnot Val) band 16#FFFFFFFF,
            case jit_arm32_asm:encode_imm(Inverted) of
                false -> none;
                _ -> {inverted, Inverted}
            end;
        _ ->
            {plain, Val}
    end.

%% @private
%% AND with a mask that is neither a rotated-byte immediate nor the complement
%% of one: materialize it, preferring a scratch register and falling back to
%% borrowing r0 through ip when the pool is empty.
and_materialized(
    #state{stream_module = StreamModule, regs = Regs0} = State0,
    Reg,
    Val
) ->
    Avail = jit_regs:available_regs(Regs0),
    case Avail of
        0 ->
            % No available registers, use r0 as temp and save it to r12
            Stream0 = State0#state.stream,
            % Save r0 to r12
            Save = jit_arm32_asm:mov(al, ?IP_REG, r0),
            Stream1 = StreamModule:append(Stream0, Save),
            % Load immediate value into r0
            State1 = mov_immediate(State0#state{stream = Stream1}, r0, Val),
            Stream2 = State1#state.stream,
            % Perform AND operation
            I = jit_arm32_asm:and_(al, Reg, Reg, r0),
            Stream3 = StreamModule:append(Stream2, I),
            % Restore r0 from r12
            Restore = jit_arm32_asm:mov(al, r0, ?IP_REG),
            Stream4 = StreamModule:append(Stream3, Restore),
            Regs1 = jit_regs:invalidate_reg(Regs0, Reg),
            {State0#state{stream = Stream4, regs = Regs1}, Reg};
        _ ->
            Temp = first_avail(Avail),
            TempBit = reg_bit(Temp),
            AT = Avail band (bnot TempBit),
            State1 = mov_immediate(
                State0#state{regs = jit_regs:set_available_regs(Regs0, AT)}, Temp, Val
            ),
            Stream1 = State1#state.stream,
            I = jit_arm32_asm:and_(al, Reg, Reg, Temp),
            Stream2 = StreamModule:append(Stream1, I),
            Regs1 = jit_regs:invalidate_reg(jit_regs:invalidate_reg(State1#state.regs, Reg), Temp),
            {
                State1#state{
                    stream = Stream2,
                    regs = jit_regs:set_available_regs(Regs1, AT bor TempBit)
                },
                Reg
            }
    end.

or_(#state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State0, Reg, SrcReg) when
    is_atom(SrcReg)
->
    I = jit_arm32_asm:orr(al, Reg, Reg, SrcReg),
    Stream1 = StreamModule:append(Stream0, I),
    Regs1 = jit_regs:invalidate_reg(Regs0, Reg),
    State0#state{stream = Stream1, regs = Regs1};
or_(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State0,
    Reg,
    Val
) when is_integer(Val) ->
    % ARM encodes a rotated byte inline, which covers every tag the JIT ORs or
    % XORs in; only a wider constant needs a scratch register.
    case jit_arm32_asm:encode_imm(Val band 16#FFFFFFFF) of
        false ->
            or_materialized(State0, Reg, Val);
        _ ->
            I = jit_arm32_asm:orr(al, Reg, Reg, Val band 16#FFFFFFFF),
            Stream1 = StreamModule:append(Stream0, I),
            State0#state{stream = Stream1, regs = jit_regs:invalidate_reg(Regs0, Reg)}
    end.

%% @private
%% OR/XOR with a constant too wide for an ARM immediate.
or_materialized(
    #state{stream_module = StreamModule, regs = Regs0} = State0,
    Reg,
    Val
) ->
    Avail = jit_regs:available_regs(Regs0),
    Temp = first_avail(Avail),
    AT = Avail band (bnot reg_bit(Temp)),
    State1 = mov_immediate(
        State0#state{regs = jit_regs:set_available_regs(Regs0, AT)}, Temp, Val
    ),
    Stream1 = State1#state.stream,
    I = jit_arm32_asm:orr(al, Reg, Reg, Temp),
    Stream2 = StreamModule:append(Stream1, I),
    Regs1 = jit_regs:invalidate_reg(jit_regs:invalidate_reg(State1#state.regs, Reg), Temp),
    State1#state{stream = Stream2, regs = jit_regs:set_available_regs(Regs1, Avail)}.

xor_(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State0, Reg, SrcReg
) when
    is_atom(SrcReg)
->
    I = jit_arm32_asm:eor(al, Reg, Reg, SrcReg),
    Stream1 = StreamModule:append(Stream0, I),
    Regs1 = jit_regs:invalidate_reg(Regs0, Reg),
    State0#state{stream = Stream1, regs = Regs1};
xor_(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State0,
    Reg,
    Val
) when is_integer(Val) ->
    % ARM encodes a rotated byte inline, which covers every tag the JIT ORs or
    % XORs in; only a wider constant needs a scratch register.
    case jit_arm32_asm:encode_imm(Val band 16#FFFFFFFF) of
        false ->
            xor_materialized(State0, Reg, Val);
        _ ->
            I = jit_arm32_asm:eor(al, Reg, Reg, Val band 16#FFFFFFFF),
            Stream1 = StreamModule:append(Stream0, I),
            State0#state{stream = Stream1, regs = jit_regs:invalidate_reg(Regs0, Reg)}
    end.

%% @private
%% OR/XOR with a constant too wide for an ARM immediate.
xor_materialized(
    #state{stream_module = StreamModule, regs = Regs0} = State0,
    Reg,
    Val
) ->
    Avail = jit_regs:available_regs(Regs0),
    Temp = first_avail(Avail),
    AT = Avail band (bnot reg_bit(Temp)),
    State1 = mov_immediate(
        State0#state{regs = jit_regs:set_available_regs(Regs0, AT)}, Temp, Val
    ),
    Stream1 = State1#state.stream,
    I = jit_arm32_asm:eor(al, Reg, Reg, Temp),
    Stream2 = StreamModule:append(Stream1, I),
    Regs1 = jit_regs:invalidate_reg(jit_regs:invalidate_reg(State1#state.regs, Reg), Temp),
    State1#state{stream = Stream2, regs = jit_regs:set_available_regs(Regs1, Avail)}.

add(#state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State0, Reg, Val) when
    (Val >= 0 andalso Val =< 255) orelse is_atom(Val)
->
    I = jit_arm32_asm:add(al, Reg, Reg, Val),
    Stream1 = StreamModule:append(Stream0, I),
    Regs1 = jit_regs:invalidate_reg(Regs0, Reg),
    State0#state{stream = Stream1, regs = Regs1};
add(#state{stream_module = StreamModule, regs = Regs0} = State0, Reg, Val) ->
    Avail = jit_regs:available_regs(Regs0),
    Temp = first_avail(Avail),
    AT = Avail band (bnot reg_bit(Temp)),
    State1 = mov_immediate(
        State0#state{regs = jit_regs:set_available_regs(Regs0, AT)}, Temp, Val
    ),
    Stream1 = State1#state.stream,
    I = jit_arm32_asm:add(al, Reg, Reg, Temp),
    Stream2 = StreamModule:append(Stream1, I),
    Regs1 = jit_regs:invalidate_reg(State1#state.regs, Reg),
    State1#state{stream = Stream2, regs = jit_regs:set_available_regs(Regs1, Avail)}.

mov_immediate(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State, Reg, Val
) when
    is_integer(Val)
->
    % Invalidate register cache since we're overwriting Reg with a constant
    State1 = State#state{regs = jit_regs:invalidate_reg(Regs0, Reg)},
    % ARM32: try encode_imm for mov(al, Reg, Val)
    UVal = Val band 16#FFFFFFFF,
    case jit_arm32_asm:encode_imm(UVal) of
        false ->
            % Try MVN with inverted value
            InvVal = bnot Val band 16#FFFFFFFF,
            case jit_arm32_asm:encode_imm(InvVal) of
                false ->
                    % Try shifted byte
                    case Val > 0 andalso Val =< 16#7FFFFFFF of
                        true ->
                            case find_shifted_byte(Val) of
                                {ok, Byte, Shift} ->
                                    I1 = jit_arm32_asm:mov(al, Reg, Byte),
                                    I2 = jit_arm32_asm:lsl(al, Reg, Reg, Shift),
                                    Stream1 = StreamModule:append(
                                        Stream0, <<I1/binary, I2/binary>>
                                    ),
                                    State1#state{stream = Stream1};
                                not_encodable ->
                                    mov_immediate_literal_pool(State1, Reg, Val)
                            end;
                        false ->
                            mov_immediate_literal_pool(State1, Reg, Val)
                    end;
                _ ->
                    % MVN with inverted value
                    I = jit_arm32_asm:mvn(al, Reg, InvVal),
                    Stream1 = StreamModule:append(Stream0, I),
                    State1#state{stream = Stream1}
            end;
        _ ->
            % Direct mov with encodable immediate
            I = jit_arm32_asm:mov(al, Reg, UVal),
            Stream1 = StreamModule:append(Stream0, I),
            State1#state{stream = Stream1}
    end.

%% Helper to add value to literal pool
mov_immediate_literal_pool(
    #state{stream_module = StreamModule, stream = Stream0, literal_pool = LP} = State0, Reg, Val
) ->
    LdrInstructionAddr = StreamModule:offset(Stream0),
    ?ASSERT(byte_size(jit_arm32_asm:ldr(al, Reg, {pc, 0})) =:= 4),
    Stream1 = StreamModule:append(Stream0, <<16#FFFFFFFF:32>>),
    State1 = State0#state{stream = Stream1, literal_pool = [{LdrInstructionAddr, Reg, Val} | LP]},
    maybe_flush_literal_pool(State1).

%% Find if a value can be encoded as (0-255) << N
find_shifted_byte(Val) when Val > 255, Val =< 16#7FFFFFFF ->
    find_shifted_byte(Val, 1, 31).

find_shifted_byte(_Val, Shift, MaxShift) when Shift > MaxShift ->
    not_encodable;
find_shifted_byte(Val, Shift, MaxShift) ->
    case Val band ((1 bsl Shift) - 1) of
        0 ->
            % Lower bits are zero, check if upper bits fit in a byte
            ShiftedDown = Val bsr Shift,
            if
                ShiftedDown >= 0 andalso ShiftedDown =< 255 ->
                    {ok, ShiftedDown, Shift};
                true ->
                    find_shifted_byte(Val, Shift + 1, MaxShift)
            end;
        _ ->
            find_shifted_byte(Val, Shift + 1, MaxShift)
    end.

maybe_flush_literal_pool(#state{literal_pool = []} = State) ->
    State;
maybe_flush_literal_pool(
    #state{stream_module = StreamModule, stream = Stream0, literal_pool = LP} = State
) ->
    % Determine the offset of the oldest pending item.
    Offset = StreamModule:offset(Stream0),
    {Addr, _, _} = lists:last(LP),
    % Worst-case reach once the pool is laid out here: the oldest ldr (whose pc
    % is its own address + 8) has to reach the *last* word of the pool, so the
    % pool's own size counts against the 4095 byte range of an ARM32 ldr. Flush
    % at half of what is left, so that the code emitted between two checks has
    % room before the limit is actually reached.
    Reach = Offset - Addr - 8 + length(LP) * 4,
    if
        Reach > 2048 ->
            NbLiterals = length(LP),
            % ARM32: all instructions are 4-byte, no alignment needed
            Continuation = NbLiterals * 4 + 4,
            Stream1 = StreamModule:append(Stream0, jit_arm32_asm:b(al, Continuation)),
            flush_literal_pool(State#state{stream = Stream1});
        true ->
            State
    end.

flush_literal_pool(#state{literal_pool = []} = State) ->
    State;
flush_literal_pool(
    #state{stream_module = StreamModule, stream = Stream0, literal_pool = LP} = State
) ->
    % ARM32: no alignment needed, all instructions are 4 bytes
    Stream1 = Stream0,
    % Lay all values and update ldr instructions
    Stream2 = lists:foldl(
        fun({LdrInstructionAddr, Reg, Val}, AccStream) ->
            LiteralPosition = StreamModule:offset(AccStream),
            % ARM32: PC = instruction address + 8
            LdrPC = LdrInstructionAddr + 8,
            LiteralOffset = LiteralPosition - LdrPC,
            LdrInstruction = jit_arm32_asm:ldr(al, Reg, {pc, LiteralOffset}),
            AccStream1 = StreamModule:append(AccStream, <<Val:32/little>>),
            StreamModule:replace(
                AccStream1, LdrInstructionAddr, LdrInstruction
            )
        end,
        Stream1,
        lists:reverse(LP)
    ),
    State#state{stream = Stream2, literal_pool = []}.

sub(#state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State, Reg, Val) when
    (Val >= 0 andalso Val =< 255) orelse is_atom(Val)
->
    I1 = jit_arm32_asm:sub(al, Reg, Reg, Val),
    Stream1 = StreamModule:append(Stream0, I1),
    Regs1 = jit_regs:invalidate_reg(Regs0, Reg),
    State#state{stream = Stream1, regs = Regs1};
sub(#state{stream_module = StreamModule, regs = Regs0} = State0, Reg, Val) ->
    Avail = jit_regs:available_regs(Regs0),
    Temp = first_avail(Avail),
    AT = Avail band (bnot reg_bit(Temp)),
    State1 = mov_immediate(
        State0#state{regs = jit_regs:set_available_regs(Regs0, AT)}, Temp, Val
    ),
    Stream1 = State1#state.stream,
    I = jit_arm32_asm:sub(al, Reg, Reg, Temp),
    Stream2 = StreamModule:append(Stream1, I),
    Regs1 = jit_regs:invalidate_reg(State1#state.regs, Reg),
    State1#state{stream = Stream2, regs = jit_regs:set_available_regs(Regs1, Avail)}.

%% Compute `Reg1 Op Reg2' for two tagged terms, setting the flags so that the
%% `smallint_fused_fail' condition is false exactly when both operands were
%% small integers and the result did not overflow. See the aarch64 backend for
%% the reasoning; A32 predication gives the same single-branch shape, with a
%% conditional CMP standing in for CCMP.
-spec addsub_smallint_fused(state(), '+' | '-', arm32_register(), arm32_register()) ->
    {state(), arm32_register()}.
addsub_smallint_fused(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State, Op, Reg1, Reg2
) ->
    Available0 = jit_regs:available_regs(Regs0),
    ResultReg = first_avail(Available0),
    Tmp = first_avail(Available0 band bnot reg_bit(ResultReg)),
    I0 = jit_arm32_asm:bic(al, Tmp, Reg2, ?TERM_IMMED_TAG_MASK),
    I1 =
        case Op of
            '+' -> jit_arm32_asm:adds(al, ResultReg, Reg1, Tmp);
            '-' -> jit_arm32_asm:subs(al, ResultReg, Reg1, Tmp)
        end,
    I2 = jit_arm32_asm:and_(al, Tmp, Reg1, Reg2),
    I3 = jit_arm32_asm:and_(al, Tmp, Tmp, ?TERM_IMMED_TAG_MASK),
    %% Force a tag mismatch when the arithmetic overflowed, then compare
    %% unconditionally. A predicated compare would not do: skipping it leaves
    %% the flags of the adds/subs, and those can carry Z alongside V
    %% (0x80000000 + 0x80000000 is zero and overflows), which would select the
    %% fast path for a result that is not a small integer.
    I4 = jit_arm32_asm:mov(vs, Tmp, 0),
    I5 = jit_arm32_asm:cmp(al, Tmp, ?TERM_INTEGER_TAG),
    Code = <<I0/binary, I1/binary, I2/binary, I3/binary, I4/binary, I5/binary>>,
    Regs1 = jit_regs:invalidate_reg(jit_regs:invalidate_reg(Regs0, Tmp), ResultReg),
    Regs2 = jit_regs:alloc_reg(Regs1, reg_bit(ResultReg)),
    {State#state{stream = StreamModule:append(Stream0, Code), regs = Regs2}, ResultReg}.

%% Add register Val to Reg in place, setting flags (V on signed overflow);
%% testable with the `overflow_set' if-condition.
add_overflow(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State, Reg, Val
) when is_atom(Val) ->
    I = jit_arm32_asm:adds(al, Reg, Reg, Val),
    Stream1 = StreamModule:append(Stream0, I),
    Regs1 = jit_regs:invalidate_reg(Regs0, Reg),
    State#state{stream = Stream1, regs = Regs1};
add_overflow(State, Reg, Val) when is_integer(Val) ->
    addsub_overflow_imm(State, fun jit_arm32_asm:adds/4, Reg, Val).

%% Subtract register Val from Reg in place, setting flags. See add_overflow/3.
sub_overflow(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State, Reg, Val
) when is_atom(Val) ->
    I = jit_arm32_asm:subs(al, Reg, Reg, Val),
    Stream1 = StreamModule:append(Stream0, I),
    Regs1 = jit_regs:invalidate_reg(Regs0, Reg),
    State#state{stream = Stream1, regs = Regs1};
sub_overflow(State, Reg, Val) when is_integer(Val) ->
    addsub_overflow_imm(State, fun jit_arm32_asm:subs/4, Reg, Val).

%% @private
%% Flag-setting add/sub of a literal: straight to an immediate when it is an
%% ARM rotated immediate, otherwise through a temporary.
addsub_overflow_imm(#state{regs = Regs0} = State0, AsmFun, Reg, Val) ->
    {State1, Rhs} =
        case jit_arm32_asm:encode_imm(Val) of
            false ->
                Temp = first_avail(jit_regs:available_regs(Regs0)),
                StateT = mov_immediate(State0, Temp, Val),
                {StateT#state{regs = jit_regs:invalidate_reg(StateT#state.regs, Temp)}, Temp};
            _ ->
                {State0, Val}
        end,
    #state{stream_module = StreamModule, stream = Stream1, regs = Regs1} = State1,
    I = AsmFun(al, Reg, Reg, Rhs),
    State1#state{
        stream = StreamModule:append(Stream1, I),
        regs = jit_regs:invalidate_reg(Regs1, Reg)
    }.

%% Multiply two tagged small integers Reg and Val, leaving the product shifted
%% into the value field of Reg but WITHOUT the small-integer tag (low bits
%% zero); the caller re-tags on the no-overflow path. Sets the EQ flag so the
%% `mul_overflow_set' if-condition is true (NE) iff the result does NOT fit.
%%
%% Strip Reg's tag (keep it shifted: a << 4), untag Val to b, then SMULL gives
%% the 64-bit product {Hi, Reg} = (a << 4) * b = (a * b) << 4. Because the kept
%% factor is pre-shifted by the tag size, the 32-bit (low word) value overflows
%% exactly when (a * b) leaves the small-integer range, which is detected by
%% Hi != (Reg asr 31). cmp leaves EQ iff Hi == sign-extension of the low word.
mul_overflow(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State,
    Reg,
    Val
) when is_atom(Val) ->
    Avail = jit_regs:available_regs(Regs0),
    Hi = first_avail(Avail),
    %% SMULL requires RdLo, RdHi and the first multiplicand (Rm) to be three
    %% distinct registers (RdLo == Rm is UNPREDICTABLE on ARMv6/v7). Compute the
    %% low word into a dedicated scratch Lo (not Reg, which is also a
    %% multiplicand), then move it back into Reg for the caller.
    Lo = first_avail(Avail band (bnot reg_bit(Hi))),
    Sign = first_avail(Avail band (bnot reg_bit(Hi)) band (bnot reg_bit(Lo))),
    %% When Reg =:= Val (squaring, X*X), the second factor aliases Reg. Untag it
    %% into the Sign scratch rather than Val: untagging via Val would also clear
    %% Reg's kept << 4 shift (they are the same register), so the product would
    %% come out divided by 16.
    {UntagVal, Rm} =
        case Reg =:= Val of
            false -> {jit_arm32_asm:asr(al, Val, Val, 4), Val};
            true -> {jit_arm32_asm:asr(al, Sign, Reg, 4), Sign}
        end,
    Code = <<
        %% strip Reg's tag (a << 4, via bit-clear) and untag the second factor (b)
        (jit_arm32_asm:bic(al, Reg, Reg, 16#F))/binary,
        UntagVal/binary,
        %% {Hi, Lo} = (a << 4) * b  (Lo distinct from the Reg multiplicand)
        (jit_arm32_asm:smull(al, Lo, Hi, Reg, Rm))/binary,
        %% fits iff Hi == (Lo asr 31): cmp sets EQ when they match
        (jit_arm32_asm:asr(al, Sign, Lo, 31))/binary,
        (jit_arm32_asm:cmp(al, Hi, Sign))/binary,
        %% move the product low word into Reg for the caller's re-tag/store
        (jit_arm32_asm:mov(al, Reg, Lo))/binary
    >>,
    Stream1 = StreamModule:append(Stream0, Code),
    Regs1 = jit_regs:invalidate_reg(jit_regs:invalidate_reg(Regs0, Reg), Val),
    State#state{stream = Stream1, regs = Regs1}.

mul(State, _Reg, 1) ->
    State;
mul(State, Reg, 2) ->
    shift_left(State, Reg, 1);
mul(#state{regs = Regs0} = State, Reg, 3) ->
    Avail = jit_regs:available_regs(Regs0),
    Temp = first_avail(Avail),
    I1 = jit_arm32_asm:lsl(al, Temp, Reg, 1),
    I2 = jit_arm32_asm:add(al, Reg, Temp, Reg),
    Stream1 = (State#state.stream_module):append(State#state.stream, <<I1/binary, I2/binary>>),
    Regs1 = jit_regs:invalidate_reg(jit_regs:invalidate_reg(Regs0, Temp), Reg),
    State#state{stream = Stream1, regs = Regs1};
mul(State, Reg, 4) ->
    shift_left(State, Reg, 2);
mul(#state{regs = Regs0} = State, Reg, 5) ->
    Avail = jit_regs:available_regs(Regs0),
    Temp = first_avail(Avail),
    I1 = jit_arm32_asm:lsl(al, Temp, Reg, 2),
    I2 = jit_arm32_asm:add(al, Reg, Temp, Reg),
    Stream1 = (State#state.stream_module):append(State#state.stream, <<I1/binary, I2/binary>>),
    Regs1 = jit_regs:invalidate_reg(jit_regs:invalidate_reg(Regs0, Temp), Reg),
    State#state{stream = Stream1, regs = Regs1};
mul(State0, Reg, 6) ->
    State1 = mul(State0, Reg, 3),
    mul(State1, Reg, 2);
mul(#state{regs = Regs0} = State, Reg, 7) ->
    Avail = jit_regs:available_regs(Regs0),
    Temp = first_avail(Avail),
    I1 = jit_arm32_asm:lsl(al, Temp, Reg, 3),
    I2 = jit_arm32_asm:sub(al, Reg, Temp, Reg),
    Stream1 = (State#state.stream_module):append(State#state.stream, <<I1/binary, I2/binary>>),
    Regs1 = jit_regs:invalidate_reg(jit_regs:invalidate_reg(Regs0, Temp), Reg),
    State#state{stream = Stream1, regs = Regs1};
mul(State, Reg, 8) ->
    shift_left(State, Reg, 3);
mul(#state{regs = Regs0} = State, Reg, 9) ->
    Avail = jit_regs:available_regs(Regs0),
    Temp = first_avail(Avail),
    I1 = jit_arm32_asm:lsl(al, Temp, Reg, 3),
    I2 = jit_arm32_asm:add(al, Reg, Temp, Reg),
    Stream1 = (State#state.stream_module):append(State#state.stream, <<I1/binary, I2/binary>>),
    Regs1 = jit_regs:invalidate_reg(jit_regs:invalidate_reg(Regs0, Temp), Reg),
    State#state{stream = Stream1, regs = Regs1};
mul(State0, Reg, 10) ->
    State1 = mul(State0, Reg, 5),
    mul(State1, Reg, 2);
mul(#state{regs = Regs0} = State, Reg, 15) ->
    Avail = jit_regs:available_regs(Regs0),
    Temp = first_avail(Avail),
    I1 = jit_arm32_asm:lsl(al, Temp, Reg, 4),
    I2 = jit_arm32_asm:sub(al, Reg, Temp, Reg),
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
    #state{stream_module = StreamModule, regs = Regs0} = State0,
    Reg,
    Val
) when is_integer(Val) ->
    Avail = jit_regs:available_regs(Regs0),
    Temp = first_avail(Avail),
    TempBit = reg_bit(Temp),
    AT = Avail band (bnot TempBit),
    State1 = mov_immediate(
        State0#state{regs = jit_regs:set_available_regs(Regs0, AT)}, Temp, Val
    ),
    Stream1 = State1#state.stream,
    I = jit_arm32_asm:mul(al, Reg, Reg, Temp),
    Stream2 = StreamModule:append(Stream1, I),
    Regs1 = jit_regs:invalidate_reg(jit_regs:invalidate_reg(State1#state.regs, Temp), Reg),
    State1#state{
        stream = Stream2,
        regs = jit_regs:set_available_regs(
            Regs1, jit_regs:available_regs(State1#state.regs) bor TempBit
        )
    };
mul(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State, DestReg, SrcReg
) when is_atom(SrcReg) ->
    I = jit_arm32_asm:mul(al, DestReg, DestReg, SrcReg),
    Stream1 = StreamModule:append(Stream0, I),
    Regs1 = jit_regs:invalidate_reg(Regs0, DestReg),
    State#state{stream = Stream1, regs = Regs1}.

%% ARMv7-A baseline does not always include the divide extension, so we do
%% not currently emit native sdiv on the arm32 backend.
-spec supports_div(state()) -> boolean().
supports_div(_State) -> false.

%% Whether this backend can emit inline floating-point arithmetic instead of
%% calling the float primitives. False until the inline fp ops are implemented.
-spec supports_fp(state()) -> boolean().
supports_fp(_State) -> false.

%% @doc Decrement reductions and schedule next process if zero.
%% When reductions != 0, branch past the prolog directly to the function body.
%% When reductions == 0, schedule next process; on resume, execute the prolog
%% then continue to the function body.
-spec decrement_reductions_and_maybe_schedule_next(state()) -> state().
decrement_reductions_and_maybe_schedule_next(
    #state{
        stream_module = StreamModule, stream = Stream0, regs = Regs0
    } = State0
) ->
    Avail = jit_regs:available_regs(Regs0),
    Temp = first_avail(Avail),
    % Decrement the pinned reduction count in-register: no memory traffic on
    % this path, which is the hot back-edge of every loop (see ?REDUCTIONS_REG).
    I2 = jit_arm32_asm:subs(al, ?REDUCTIONS_REG, ?REDUCTIONS_REG, 1),
    Stream1 = StreamModule:append(Stream0, I2),
    BNEOffset = StreamModule:offset(Stream1),
    % Branch if reduction count is not zero
    ?ASSERT(byte_size(jit_arm32_asm:b(ne, 0)) =:= 4),
    I4 = <<16#FFFFFFFF:32>>,
    % Set continuation to the next instruction
    AddPCOffset = BNEOffset + byte_size(I4),
    ?ASSERT(byte_size(jit_arm32_asm:add(al, Temp, pc, 0)) =:= 4),
    I5 = <<16#FFFFFFFF:32>>,
    I6 = jit_arm32_asm:str(al, Temp, ?JITSTATE_CONTINUATION(?JITSTATE_REG)),
    % Append the instructions to the stream
    Stream2 = StreamModule:append(Stream1, <<I4/binary, I5/binary, I6/binary>>),
    State1 = State0#state{stream = Stream2},
    State2 = call_primitive_last(State1, ?PRIM_SCHEDULE_NEXT_CP, [ctx, jit_state]),
    % No prologue at the continuation point: the dispatch loop owns saving
    % r4-r6 and r11, and re-seeds the pinned registers on re-entry.
    #state{stream = Stream3} = State2,
    ContinuationOffset = StreamModule:offset(Stream3),
    Stream4 = Stream3,
    ContinuationAfterPrologOffset = StreamModule:offset(Stream4),
    NewI4 = jit_arm32_asm:b(ne, ContinuationAfterPrologOffset - BNEOffset),
    % Rewrite the add pc to point to the continuation point (prolog location)
    % ARM32: PC reads as instruction_address + 8
    AddPCImmediate = ContinuationOffset - AddPCOffset - 8,
    NewI5 = jit_arm32_asm:add(al, Temp, pc, AddPCImmediate),
    Stream5 = StreamModule:replace(
        Stream4, BNEOffset, <<NewI4/binary, NewI5/binary>>
    ),
    %% schedule_next clobbers caller-saved regs; invalidate cache at continuation.
    State2#state{stream = Stream5, regs = jit_regs:invalidate_all(State1#state.regs)}.

-spec call_or_schedule_next(state(), non_neg_integer()) -> state().
call_or_schedule_next(State0, Label) ->
    {State1, RewriteOffset, TempReg} = set_cp(State0),
    State2 = call_only_or_schedule_next(State1, Label),
    rewrite_cp_offset(State2, RewriteOffset, TempReg).

call_only_or_schedule_next(
    StateP,
    Label
) ->
    %% Both the hot jump and the reschedule resume by reading ctx->x at
    %% Label: pendings the target reads keep their store.
    #state{
        stream_module = StreamModule,
        stream = Stream0
    } = State0 = pending_filter_label(StateP, Label),
    % Decrement the pinned reduction count in-register: no memory traffic on
    % this path, which is the hot back-edge of every loop (see ?REDUCTIONS_REG).
    I2 = jit_arm32_asm:subs(al, ?REDUCTIONS_REG, ?REDUCTIONS_REG, 1),
    Stream1 = StreamModule:append(Stream0, I2),
    % Use trampoline technique: branch if zero (eq) to skip over the long branch
    % If not zero, we want to continue execution at Label
    % If zero, we want to fall through to scheduling code

    BccOffset = StreamModule:offset(Stream1),

    State4 =
        case State0#state.labels of
            #{Label := LabelOffset} ->
                % Label is known, use direct conditional branch (ARM32 has +/-32MB range)
                Rel = LabelOffset - BccOffset,
                I4 = jit_arm32_asm:b(ne, Rel),
                Stream2 = StreamModule:append(Stream1, I4),
                State0#state{stream = Stream2};
            _ ->
                % Label not known, emit placeholder and add relocation
                I4 = <<16#FFFFFFFF:32>>,
                Stream2 = StreamModule:append(Stream1, I4),
                Branches = State0#state.branches,
                ExistingBrs = maps:get(Label, Branches, []),
                State0#state{
                    stream = Stream2,
                    branches = Branches#{Label => [{BccOffset, {cond_branch, ne}} | ExistingBrs]}
                }
        end,
    State5 = set_continuation_to_label(State4, Label),
    call_primitive_last(State5, ?PRIM_SCHEDULE_NEXT_CP, [ctx, jit_state]).

%% @doc Emit a call to a primitive with continuation point. Sets CP before
%% calling, then rewrites the CP offset after the call returns.
-spec call_primitive_with_cp(state(), non_neg_integer(), [arg()]) -> state().
call_primitive_with_cp(State0, Primitive, Args) ->
    {State1, RewriteOffset, TempReg} = set_cp(State0),
    State2 = call_primitive_last(State1, Primitive, Args),
    rewrite_cp_offset(State2, RewriteOffset, TempReg).

-spec set_cp(state()) -> {state(), non_neg_integer(), arm32_register()}.
set_cp(#state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State0) ->
    % cp is two words: the Module pointer (jit_state->module) at ?CP_MODULE and
    % the absolute address of the resume point at ?CP. That address is built
    % pc-relatively by an ADRL pair -- ARM's idiom for a pc-relative address
    % wider than one rotated immediate -- which rewrite_cp_offset/3 patches once
    % the resume point is known. The second `add` becomes a nop whenever the
    % whole displacement fits the first.
    %
    % The two words are adjacent and doubleword-aligned, so a register pair
    % writes the whole cp_t with one store. The ADRL pair goes first so its
    % patched displacement is still measured from the offset returned here, and
    % the module load sits between it and the store, where it fills the slot the
    % dependent store would otherwise stall in.
    ?ASSERT(element(2, ?CP) + 4 =:= element(2, ?CP_MODULE)),
    Placeholder = <<16#FFFFFFFF:32>>,
    AdrOffset = StreamModule:offset(Stream0),
    IModLoad = fun(Reg) -> jit_arm32_asm:ldr(al, Reg, ?JITSTATE_MODULE(?JITSTATE_REG)) end,
    {Code, TempReg, Regs1} =
        case first_avail_pair(jit_regs:available_regs(Regs0)) of
            {Low, High} ->
                {
                    <<Placeholder/binary, Placeholder/binary, (IModLoad(High))/binary,
                        (jit_arm32_asm:strd(al, Low, ?CP))/binary>>,
                    Low,
                    jit_regs:invalidate_reg(jit_regs:invalidate_reg(Regs0, Low), High)
                };
            none ->
                Addr = first_avail(jit_regs:available_regs(Regs0)),
                Mod = first_avail(jit_regs:available_regs(Regs0) band (bnot reg_bit(Addr))),
                {
                    <<Placeholder/binary, Placeholder/binary, (IModLoad(Mod))/binary,
                        (jit_arm32_asm:str(al, Addr, ?CP))/binary,
                        (jit_arm32_asm:str(al, Mod, ?CP_MODULE))/binary>>,
                    Addr,
                    jit_regs:invalidate_reg(jit_regs:invalidate_reg(Regs0, Addr), Mod)
                }
        end,
    {State0#state{stream = StreamModule:append(Stream0, Code), regs = Regs1}, AdrOffset, TempReg}.

%%-----------------------------------------------------------------------------
%% @doc Bump-allocate NWords terms from the context heap, returning a freshly
%% allocated register holding the pointer to the first allocated word. The
%% space is already reserved by the preceding test_heap/allocate (BEAM
%% bytecode guarantees it), so this is memory_heap_alloc inlined: no bounds
%% check, just a heap_ptr load, add and store.
%%
%% hp is not pinned on arm32, so the bump goes through ctx. ip is the ARM
%% intra-procedure scratch and holds the bumped value across the store, which
%% keeps the common case at three instructions and needs no second allocatable
%% register; nothing lives in ip across these three instructions, as no call
%% intervenes. A block too large for an add immediate bumps the result
%% register in place and undoes it, so add/3 and sub/3 handle the constant.
%% @end
%%-----------------------------------------------------------------------------
-spec heap_bump_alloc(state(), pos_integer()) -> {state(), arm32_register()}.
heap_bump_alloc(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State0, NWords
) ->
    Reg = first_avail(jit_regs:available_regs(Regs0)),
    Bytes = NWords * 4,
    Regs1 = jit_regs:alloc_reg(jit_regs:invalidate_reg(Regs0, Reg), reg_bit(Reg)),
    Load = jit_arm32_asm:ldr(al, Reg, ?HEAP_PTR),
    case jit_arm32_asm:encode_imm(Bytes) of
        false ->
            State1 = State0#state{
                stream = StreamModule:append(Stream0, Load), regs = Regs1
            },
            State2 = add(State1, Reg, Bytes),
            State3 = State2#state{
                stream = StreamModule:append(
                    State2#state.stream, jit_arm32_asm:str(al, Reg, ?HEAP_PTR)
                )
            },
            {sub(State3, Reg, Bytes), Reg};
        _ ->
            Code = <<
                Load/binary,
                (jit_arm32_asm:add(al, ?IP_REG, Reg, Bytes))/binary,
                (jit_arm32_asm:str(al, ?IP_REG, ?HEAP_PTR))/binary
            >>,
            {State0#state{stream = StreamModule:append(Stream0, Code), regs = Regs1}, Reg}
    end.

%%-----------------------------------------------------------------------------
%% @doc Words between hp and e, in a freshly allocated register, so
%% OP_ALLOCATE can decide inline whether the frame fits. Unlike aarch64 and
%% x86_64, arm32 does not pin hp, so it is loaded from ctx.
%% @end
%%-----------------------------------------------------------------------------
-spec read_avail_heap_memory(state()) -> {state(), arm32_register()}.
read_avail_heap_memory(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State
) ->
    Reg = first_avail(jit_regs:available_regs(Regs0)),
    I1 = jit_arm32_asm:ldr(al, Reg, ?HEAP_PTR),
    I2 = jit_arm32_asm:sub(al, Reg, ?E_REG, Reg),
    Stream1 = StreamModule:append(Stream0, <<I1/binary, I2/binary>>),
    Regs1 = jit_regs:invalidate_reg(Regs0, Reg),
    {State#state{stream = Stream1, regs = jit_regs:alloc_reg(Regs1, reg_bit(Reg))}, Reg}.

%%-----------------------------------------------------------------------------
%% @doc Load ctx->heap.root->next into a freshly allocated register, so
%% OP_DEALLOCATE can test for pending heap fragments inline and only call the
%% primitive (which compacts them) when there are any.
%% @end
%%-----------------------------------------------------------------------------
-spec read_heap_fragments(state()) -> {state(), arm32_register()}.
read_heap_fragments(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State
) ->
    Reg = first_avail(jit_regs:available_regs(Regs0)),
    I1 = jit_arm32_asm:ldr(al, Reg, ?HEAP_ROOT),
    I2 = jit_arm32_asm:ldr(al, Reg, {Reg, 0}),
    Stream1 = StreamModule:append(Stream0, <<I1/binary, I2/binary>>),
    Regs1 = jit_regs:invalidate_reg(Regs0, Reg),
    {State#state{stream = Stream1, regs = jit_regs:alloc_reg(Regs1, reg_bit(Reg))}, Reg}.

%%-----------------------------------------------------------------------------
%% @doc ctx->heap.root->next | (ctx->heap.heap_end ^ ctx->shrink_probe_heap_end),
%% in a freshly allocated register: zero exactly when no heap fragments are
%% pending and the shrink probe already ran for this root block, i.e. when a
%% test_heap whose free space exceeds the shrink corridor can skip the
%% primitive call entirely (mirrors the probe short-circuit in jit_test_heap).
%% @end
%%-----------------------------------------------------------------------------
-spec read_shrink_probe_mismatch(state()) -> {state(), arm32_register()}.
read_shrink_probe_mismatch(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State
) ->
    Available = jit_regs:available_regs(Regs0),
    Reg = first_avail(Available),
    Tmp1 = first_avail(Available band (bnot reg_bit(Reg))),
    Tmp2 = first_avail(Available band (bnot (reg_bit(Reg) bor reg_bit(Tmp1)))),
    I1 = jit_arm32_asm:ldr(al, Reg, ?HEAP_ROOT),
    I2 = jit_arm32_asm:ldr(al, Reg, {Reg, 0}),
    I3 = jit_arm32_asm:ldr(al, Tmp1, ?HEAP_END),
    I4 = jit_arm32_asm:ldr(al, Tmp2, ?SHRINK_PROBE_HEAP_END),
    I5 = jit_arm32_asm:eor(al, Tmp1, Tmp1, Tmp2),
    I6 = jit_arm32_asm:orr(al, Reg, Reg, Tmp1),
    Stream1 = StreamModule:append(
        Stream0, <<I1/binary, I2/binary, I3/binary, I4/binary, I5/binary, I6/binary>>
    ),
    Regs1 = jit_regs:invalidate_reg(
        jit_regs:invalidate_reg(jit_regs:invalidate_reg(Regs0, Reg), Tmp1), Tmp2
    ),
    {State#state{stream = Stream1, regs = jit_regs:alloc_reg(Regs1, reg_bit(Reg))}, Reg}.

%%-----------------------------------------------------------------------------
%% @doc Push a stack frame without calling the allocate primitive, once the
%% caller has checked there is room: e -= StackNeed + CP_SIZE_IN_TERMS, then
%% ctx->cp into the new frame. cp is a two-word cp_t on 32-bit, so it moves in
%% two halves.
%% @end
%%-----------------------------------------------------------------------------
%%-----------------------------------------------------------------------------
%% @doc OP_GET_LIST: fetch both cells of a cons with one ldrd. The cells are
%% adjacent and the pair is doubleword-aligned (a cons is allocated on the
%% heap, which is doubleword-aligned), and cell[0] is the tail with cell[1]
%% the head -- exactly the order an even/odd register pair receives them. Head
%% and tail land in DISTINCT registers, so a following read of either elides
%% the reload; the generic path reuses one temp and evicts the first.
%% @end
%%-----------------------------------------------------------------------------
-spec get_list_head_tail(state(), {free, arm32_register()}, vm_register(), vm_register()) ->
    state().
get_list_head_tail(State0, {free, ListReg}, {x_reg, H}, {x_reg, T}) when
    is_integer(H), is_integer(T), H < ?MAX_REG, T < ?MAX_REG, H =/= T
->
    #state{stream_module = SM, regs = Regs0} =
        State1 = pending_elide_prev(pending_elide_prev(State0, H), T),
    case first_avail_pair(jit_regs:available_regs(Regs0)) of
        {TailReg, HeadReg} ->
            Ldrd = jit_arm32_asm:ldrd(al, TailReg, {ListReg, 0}),
            StreamA = SM:append(State1#state.stream, Ldrd),
            %% Note each store while its str is the last instruction, so
            %% pending_note_store records the right offset.
            StH = jit_arm32_asm:str(al, HeadReg, ?X_REG(H)),
            StreamB = SM:append(StreamA, StH),
            StateB = pending_note_store(State1#state{stream = StreamB}, H),
            StT = jit_arm32_asm:str(al, TailReg, ?X_REG(T)),
            StreamC = SM:append(StateB#state.stream, StT),
            StateC = pending_note_store(StateB#state{stream = StreamC}, T),
            Regs1 = jit_regs:free_reg(StateC#state.regs, reg_bit(ListReg)),
            Regs2 = jit_regs:invalidate_vm_loc(Regs1, {x_reg, H}),
            Regs3 = jit_regs:invalidate_vm_loc(Regs2, {x_reg, T}),
            Regs4 = jit_regs:set_contents(Regs3, HeadReg, {x_reg, H}),
            Regs5 = jit_regs:set_contents(Regs4, TailReg, {x_reg, T}),
            StateC#state{regs = Regs5};
        none ->
            get_list_head_tail_generic(State0, ListReg, {x_reg, H}, {x_reg, T})
    end;
get_list_head_tail(State0, {free, ListReg}, HeadDest, TailDest) ->
    %% y_reg / ptr destinations, or no free register pair: the two-load form.
    get_list_head_tail_generic(State0, ListReg, HeadDest, TailDest).

get_list_head_tail_generic(State0, ListReg, HeadDest, TailDest) ->
    State1 = move_array_element(State0, ListReg, ?LIST_HEAD_INDEX, HeadDest),
    State2 = free_native_register(State1, HeadDest),
    State3 = move_array_element(State2, ListReg, ?LIST_TAIL_INDEX, TailDest),
    State4 = free_native_register(State3, ListReg),
    free_native_register(State4, TailDest).

-spec allocate_frame_fast(state(), non_neg_integer()) -> state().
allocate_frame_fast(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State, StackNeed
) ->
    Avail = jit_regs:available_regs(Regs0),
    Bump = jit_arm32_asm:sub(al, ?E_REG, ?E_REG, (StackNeed + ?CP_SIZE_IN_TERMS) * 4),
    %% ?CP and ?CP_MODULE are adjacent and doubleword-aligned, and so is the
    %% pair of stack slots, so one ldrd/strd moves the whole cp_t.
    ?ASSERT(element(2, ?CP) + 4 =:= element(2, ?CP_MODULE)),
    {Code, Regs1} =
        case first_avail_pair(Avail) of
            {Low, High} when StackNeed * 4 + 4 =< 255 ->
                {
                    <<
                        Bump/binary,
                        (jit_arm32_asm:ldrd(al, Low, ?CP))/binary,
                        (jit_arm32_asm:strd(al, Low, {?E_REG, StackNeed * 4}))/binary
                    >>,
                    jit_regs:invalidate_reg(jit_regs:invalidate_reg(Regs0, Low), High)
                };
            _ ->
                Tmp = first_avail(Avail),
                {
                    <<
                        Bump/binary,
                        (jit_arm32_asm:ldr(al, Tmp, ?CP))/binary,
                        (jit_arm32_asm:str(al, Tmp, {?E_REG, StackNeed * 4}))/binary,
                        (jit_arm32_asm:ldr(al, Tmp, ?CP_MODULE))/binary,
                        (jit_arm32_asm:str(al, Tmp, {?E_REG, StackNeed * 4 + 4}))/binary
                    >>,
                    jit_regs:invalidate_reg(Regs0, Tmp)
                }
        end,
    Stream1 = StreamModule:append(Stream0, Code),
    State#state{stream = Stream1, regs = Regs1}.

%%-----------------------------------------------------------------------------
%% @doc OP_CALL_EXT with direct dispatch: the primitive resolves the callee
%% and returns a tagged result the call site acts on in generated code,
%% instead of returning to the C dispatch loop for it to re-enter native
%% code. See direct_dispatch/3 for the result encoding.
%% @end
%%-----------------------------------------------------------------------------
-spec call_ext_with_cp_direct(state(), non_neg_integer(), non_neg_integer(), [arg()]) -> state().
call_ext_with_cp_direct(State0, Primitive, Index, Args) ->
    {State1, AdrOffset, TempReg} = set_cp(State0),
    State1b = emit_call_ext_fast_path(State1, Index, no_frame_pop),
    %% The primitive's jit_direct_continuation check reads remaining_reductions
    %% from memory: flush the pinned register before the call, never after (the
    %% NIF may itself have zeroed it to force a reschedule). The inline fast
    %% path above stays in native code and needs no flush.
    State1c = emit_reductions_flush(State1b),
    {State2, ResultReg} = call_primitive_no_reload(State1c, Primitive, Args),
    %% JIT_NATIVE_STAY (a NIF that returned to this very call site) falls
    %% through the dispatch block, so the resume point -- and with it the cp
    %% this site just stored -- is the instruction after it.
    State3 = direct_dispatch(State2, ResultReg, true),
    State4 = free_native_register(State3, ResultReg),
    State5 = rewrite_cp_offset(State4, AdrOffset, TempReg),
    State5#state{regs = jit_regs:invalidate_all(State5#state.regs)}.

%%-----------------------------------------------------------------------------
%% @doc OP_CALL_FUN / OP_CALL_FUN2: set cp, call PRIM_CALL_FUN_DIRECT and branch
%% to the resolved fun where we stand instead of round-tripping through the
%% scheduler loop. No JIT_NATIVE_STAY test: jit_call_fun_direct answers with a
%% tagged entry point or a Context *, never the sentinel, which jit.c returns
%% only from the call_ext paths and only for a leaf NIF.
%% @end
%%-----------------------------------------------------------------------------
-spec call_fun_with_cp_direct(state(), non_neg_integer(), [arg()]) -> state().
call_fun_with_cp_direct(State0, Primitive, Args) ->
    {State1, AdrOffset, TempReg} = set_cp(State0),
    %% Same contract as call_ext_with_cp_direct: flush the reductions the
    %% primitive reads from memory before the call, never after.
    {State2, ResultReg} = call_primitive_no_reload(
        emit_reductions_flush(State1), Primitive, Args
    ),
    State3 = direct_dispatch(State2, ResultReg, false),
    State4 = free_native_register(State3, ResultReg),
    State5 = rewrite_cp_offset(State4, AdrOffset, TempReg),
    State5#state{regs = jit_regs:invalidate_all(State5#state.regs)}.

%%-----------------------------------------------------------------------------
%% @doc Tail-position variant of call_ext_with_cp_direct: no cp is set (the
%% callee returns to this caller's caller), but the dispatch on the tagged
%% result is the same. Used for OP_CALL_EXT_LAST/ONLY and for OP_RETURN's
%% cross-module path. Code after this is unreachable from this site.
%% @end
%%-----------------------------------------------------------------------------
-spec call_primitive_direct(state(), non_neg_integer(), [arg()]) -> state().
call_primitive_direct(State0, Primitive, Args) ->
    %% Same contract as call_ext_with_cp_direct: flush before, not after.
    {State1, ResultReg} = call_primitive_no_reload(
        emit_reductions_flush(State0), Primitive, Args
    ),
    State2 = direct_dispatch(State1, ResultReg, false),
    State3 = free_native_register(State2, ResultReg),
    State4 = State3#state{regs = jit_regs:invalidate_all(State3#state.regs)},
    flush_literal_pool(State4).

%%-----------------------------------------------------------------------------
%% @doc OP_CALL_EXT_LAST/OP_CALL_EXT_ONLY with the same inline resolved fast
%% path as call_ext_with_cp_direct. Tail position: no cp is set here; for
%% CALL_EXT_LAST (NWords >= 0) the fast path also pops the frame exactly like
%% the primitive would.
%% @end
%%-----------------------------------------------------------------------------
-spec call_ext_last_direct(state(), non_neg_integer(), non_neg_integer(), integer(), [arg()]) ->
    state().
call_ext_last_direct(State0, Primitive, Index, NWords, Args) ->
    State1 = emit_call_ext_fast_path(State0, Index, NWords),
    call_primitive_direct(State1, Primitive, Args).

%% @private
%% Resolve module->imported_funcs[Index] inline and branch to the callee's
%% native entry, so an already-resolved cross-module call costs no C call at
%% all. Anything else -- an unresolved import, a BIF, a NIF, a target not yet
%% native-loaded -- falls through to the primitive, whose tagged-result
%% dispatch is unchanged. Emits nothing when the offsets do not fit an ldr
%% immediate or there are too few scratch registers.
-spec emit_call_ext_fast_path(state(), non_neg_integer(), integer() | no_frame_pop) -> state().
emit_call_ext_fast_path(StateP, Index, NWords) ->
    %% The fast path branches to the callee without a C call, and the callee
    %% reads ctx->x: deferred x stores must be committed before the branch,
    %% not by the primitive call that only the slow path reaches.
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} =
        State0 = pending_clear_all(StateP),
    Avail = mask_to_list(jit_regs:available_regs(Regs0)),
    FramePopFits =
        case NWords of
            no_frame_pop -> true;
            N when N < 0 -> true;
            N -> N * 4 + 4 =< 4095
        end,
    case length(Avail) >= 3 andalso Index * 4 =< 4095 andalso FramePopFits of
        false ->
            State0;
        true ->
            [T0, T1, T2 | _] = Avail,
            %% ctx->cp = load_cp(ctx->e + NWords); ctx->e += NWords + CP_SIZE_IN_TERMS.
            %% One ldrd/strd when an even register pair is free, since the two
            %% cp words are adjacent at both ends (see allocate_frame_fast).
            FramePop =
                case is_integer(NWords) andalso NWords >= 0 of
                    true ->
                        Bump = jit_arm32_asm:add(
                            al, ?E_REG, ?E_REG, (NWords + ?CP_SIZE_IN_TERMS) * 4
                        ),
                        %% T0/T1 still hold the resolved ModuleFunction here
                        %% (T2 is dead, which is why the fallback reuses it):
                        %% the pair must avoid them.
                        PairAvail =
                            jit_regs:available_regs(Regs0) band
                                bnot (reg_bit(T0) bor reg_bit(T1)),
                        case first_avail_pair(PairAvail) of
                            {Low, _High} when NWords * 4 + 4 =< 255 ->
                                <<
                                    (jit_arm32_asm:ldrd(al, Low, {?E_REG, NWords * 4}))/binary,
                                    (jit_arm32_asm:strd(al, Low, ?CP))/binary,
                                    Bump/binary
                                >>;
                            _ ->
                                <<
                                    (jit_arm32_asm:ldr(al, T2, {?E_REG, NWords * 4}))/binary,
                                    (jit_arm32_asm:str(al, T2, ?CP))/binary,
                                    (jit_arm32_asm:ldr(al, T2, {?E_REG, NWords * 4 + 4}))/binary,
                                    (jit_arm32_asm:str(al, T2, ?CP_MODULE))/binary,
                                    Bump/binary
                                >>
                        end;
                    false ->
                        <<>>
                end,
            Head = <<
                (jit_arm32_asm:ldr(al, T0, ?JITSTATE_MODULE(?JITSTATE_REG)))/binary,
                (jit_arm32_asm:ldr(al, T0, ?MODULE_IMPORTED_FUNCS(T0)))/binary,
                (jit_arm32_asm:ldr(al, T1, {T0, Index * 4}))/binary,
                (jit_arm32_asm:ldr(al, T2, ?MODULE_FUNCTION_TYPE(T1)))/binary,
                (jit_arm32_asm:cmp(al, T2, ?MODULE_NATIVE_FUNCTION_TYPE))/binary
            >>,
            Tail = <<
                %% Acquire, pairing with the release store of the in-place
                %% ModuleFunction -> ModuleNativeFunction upgrade in jit.c: an
                %% upgraded type must imply the entry point written before it.
                %% The branch above is only a control dependency, which ARM
                %% lets the target loads speculate past, so carry the type
                %% value into their base register instead -- an address
                %% dependency is ordered, and unlike dmb it exists on ARMv6.
                %% The and also leaves T2 zeroed for the continuation store.
                (jit_arm32_asm:and_(al, T2, T2, 0))/binary,
                (jit_arm32_asm:add(al, T1, T1, T2))/binary,
                %% Clear any stale continuation, like the *_direct C wrappers.
                (jit_arm32_asm:str(al, T2, ?JITSTATE_CONTINUATION(?JITSTATE_REG)))/binary,
                FramePop/binary,
                (jit_arm32_asm:ldr(al, T2, ?MODULE_FUNCTION_TARGET(T1)))/binary,
                (jit_arm32_asm:ldr(al, T1, ?MODULE_FUNCTION_ENTRY_POINT(T1)))/binary,
                (jit_arm32_asm:str(al, T2, ?JITSTATE_MODULE(?JITSTATE_REG)))/binary,
                (jit_arm32_asm:bx(al, T1))/binary
            >>,
            %% Not ModuleNativeFunction: skip the whole tail and take the
            %% primitive that follows this block.
            IBne = jit_arm32_asm:b(ne, 4 + byte_size(Tail)),
            Code = <<Head/binary, IBne/binary, Tail/binary>>,
            State0#state{stream = StreamModule:append(Stream0, Code)}
    end.

%% @private
%% Dispatch on a *_direct primitive's tagged result (jit.c, JIT_DIRECT_TAGGED
%% and JIT_NATIVE_STAY):
%%   bit 0 clear           -- a Context *: return it to the C dispatch loop.
%%   bits 0 and 1 set (3)  -- JIT_NATIVE_STAY: the continuation is this site's
%%                            own fall-through, so just carry on inline. Only
%%                            reachable from call sites that set a cp, hence
%%                            the TestStay flag.
%%   bit 0 set, bit 1 clear -- a tagged native entry point: branch to it.
%% The e reload sits past the untagged early-out: an untagged result is
%% another Context, and this one may already be freed.
-spec direct_dispatch(state(), arm32_register(), boolean()) -> state().
direct_dispatch(
    #state{stream_module = StreamModule, stream = Stream0} = State0, ResultReg, TestStay
) ->
    MovRet =
        case ResultReg of
            r0 -> <<>>;
            _ -> jit_arm32_asm:mov(al, r0, ResultReg)
        end,
    IRet = jit_arm32_asm:bx(al, lr),
    IReload = jit_arm32_asm:ldr(al, ?E_REG, ?Y_REGS),
    IClearTag = jit_arm32_asm:bic(al, ResultReg, ResultReg, 3),
    IBranch = jit_arm32_asm:bx(al, ResultReg),
    ITest0 = jit_arm32_asm:tst(al, ResultReg, 1),
    %% Skip the return path when bit 0 is set.
    IBne0 = jit_arm32_asm:b(ne, 4 + byte_size(MovRet) + byte_size(IRet)),
    Tail =
        case TestStay of
            true ->
                ITest1 = jit_arm32_asm:tst(al, ResultReg, 2),
                %% Bit 1 set as well: JIT_NATIVE_STAY, fall through past the
                %% branch pair to the instruction after this block.
                IBne1 = jit_arm32_asm:b(
                    ne, 4 + byte_size(IClearTag) + byte_size(IBranch)
                ),
                <<ITest1/binary, IBne1/binary, IClearTag/binary, IBranch/binary>>;
            false ->
                <<IClearTag/binary, IBranch/binary>>
        end,
    Code = <<ITest0/binary, IBne0/binary, MovRet/binary, IRet/binary, IReload/binary, Tail/binary>>,
    State0#state{stream = StreamModule:append(Stream0, Code)}.

%% @private
%% Patch set_cp/1's ADRL pair now that the resume point -- the instruction the
%% callee returns to -- has been emitted. `add Rd, pc, #imm` reads pc as the
%% instruction's own address + 8, so the pair is position independent and the
%% displacement it encodes is bounded by the call sequence in between, never by
%% the size of the module.
-spec rewrite_cp_offset(state(), non_neg_integer(), arm32_register()) -> state().
rewrite_cp_offset(
    #state{stream_module = StreamModule, stream = Stream0} = State0,
    AdrOffset,
    TempReg
) ->
    ResumeOffset = StreamModule:offset(Stream0),
    Displacement = ResumeOffset - (AdrOffset + 8),
    true = Displacement >= 0 andalso Displacement =< 16#FFFF,
    {IAdd1, IAdd2} =
        case jit_arm32_asm:encode_imm(Displacement) of
            false ->
                %% Split into two rotated immediates: a byte and a byte shifted
                %% by 8, both always encodable within the 16-bit bound above.
                Low = Displacement band 16#FF,
                High = Displacement - Low,
                {
                    jit_arm32_asm:add(al, TempReg, pc, High),
                    jit_arm32_asm:add(al, TempReg, TempReg, Low)
                };
            _ ->
                {jit_arm32_asm:add(al, TempReg, pc, Displacement), jit_arm32_asm:nop()}
        end,
    Stream1 = StreamModule:replace(Stream0, AdrOffset, <<IAdd1/binary, IAdd2/binary>>),
    %% Execution resumes here when the callee returns: registers are clobbered,
    %% and there is no prologue -- the pinned registers stay live across native
    %% tail-jumps and the dispatch loop re-seeds them on re-entry.
    State0#state{stream = Stream1, regs = jit_regs:invalidate_all(State0#state.regs)}.

%%-----------------------------------------------------------------------------
%% @doc Emit OP_RETURN: branch to the native address held in the cp's low word,
%% having restored jit_state->module from its high word.
%%
%% There is no module comparison, no offset scaling and no reconstruction of the
%% module's code base, so an intra-module return and a cross-module one cost the
%% same four instructions -- the latter no longer goes through a C primitive at
%% all. Only a return into a module pinned to emulated execution needs help: its
%% native_code is NULL and its cp low word is a bytecode offset rather than an
%% address, so that case falls through to the caller's fallback tail.
%% @end
%% @param State current backend state
%% @return Updated backend state
%%-----------------------------------------------------------------------------
-spec return_to_cp_address(state()) -> state().
return_to_cp_address(StateP) ->
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} =
        State = pending_clear_all(StateP),
    Avail0 = jit_regs:available_regs(Regs0),
    %% The resume address is the last thing the block needs and the first thing
    %% it can load: it depends only on ctx, whereas the emulated-target test is
    %% a two-deep chain through the module pointer. Loading it up front turns
    %% the `ldr'/`bx' pair -- a load-use stall on an in-order core -- into four
    %% instructions of distance. ?CP and ?CP_MODULE are adjacent and
    %% doubleword-aligned, so when a register pair is free the whole cp_t
    %% arrives in one access.
    ?ASSERT(element(2, ?CP) + 4 =:= element(2, ?CP_MODULE)),
    {Load, AddrReg, ModReg, Regs1} =
        case first_avail_pair(Avail0) of
            {Low, High} ->
                {
                    jit_arm32_asm:ldrd(al, Low, ?CP),
                    Low,
                    High,
                    jit_regs:invalidate_reg(jit_regs:invalidate_reg(Regs0, Low), High)
                };
            _ ->
                A = first_avail(Avail0),
                M = first_avail(Avail0 band (bnot reg_bit(A))),
                {
                    <<
                        (jit_arm32_asm:ldr(al, A, ?CP))/binary,
                        (jit_arm32_asm:ldr(al, M, ?CP_MODULE))/binary
                    >>,
                    A,
                    M,
                    jit_regs:invalidate_reg(jit_regs:invalidate_reg(Regs0, A), M)
                }
        end,
    %% The native-code field only has to survive a `cmp'; with no call in
    %% between, ip is a legal home for it if the pool happens to be empty.
    NativeReg =
        case Avail0 band (bnot (reg_bit(AddrReg) bor reg_bit(ModReg))) of
            0 -> ?IP_REG;
            Avail1 -> first_avail(Avail1)
        end,
    I2 = jit_arm32_asm:ldr(al, NativeReg, ?MODULE_NATIVE_CODE(ModReg)),
    I3 = jit_arm32_asm:cmp(al, NativeReg, 0),
    %% Emulated target: skip the two instructions below and fall through.
    I4 = jit_arm32_asm:b(eq, 12),
    I5 = jit_arm32_asm:str(al, ModReg, ?JITSTATE_MODULE(?JITSTATE_REG)),
    %% No frame: the pinned registers stay live across this native jump and
    %% lr still holds the C dispatcher return address.
    I6 = jit_arm32_asm:bx(al, AddrReg),
    Code = <<Load/binary, I2/binary, I3/binary, I4/binary, I5/binary, I6/binary>>,
    Stream1 = StreamModule:append(Stream0, Code),
    Regs2 = jit_regs:invalidate_reg(Regs1, NativeReg),
    State#state{stream = Stream1, regs = Regs2}.

set_bs(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} =
        State0,
    TermReg
) ->
    Avail = jit_regs:available_regs(Regs0),
    Temp = first_avail(Avail),
    I1 = jit_arm32_asm:str(al, TermReg, ?BS),
    I2 = jit_arm32_asm:mov(al, Temp, 0),
    I3 = jit_arm32_asm:str(al, Temp, ?BS_OFFSET),
    Stream1 = StreamModule:append(Stream0, <<I1/binary, I2/binary, I3/binary>>),
    Regs1 = jit_regs:invalidate_reg(Regs0, Temp),
    State0#state{stream = Stream1, regs = Regs1}.

%% @doc Load ctx->bs, the binary the legacy bs_put_* opcodes fill in place.
-spec get_bs(state()) -> {state(), arm32_register()}.
get_bs(#state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State) ->
    Reg = first_avail(jit_regs:available_regs(Regs0)),
    I1 = jit_arm32_asm:ldr(al, Reg, ?BS),
    Stream1 = StreamModule:append(Stream0, I1),
    Regs1 = jit_regs:invalidate_reg(Regs0, Reg),
    {State#state{stream = Stream1, regs = jit_regs:alloc_reg(Regs1, reg_bit(Reg))}, Reg}.

%% @doc Load ctx->bs_offset, the bit offset the next segment is written at.
-spec get_bs_offset(state()) -> {state(), arm32_register()}.
get_bs_offset(#state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State) ->
    Reg = first_avail(jit_regs:available_regs(Regs0)),
    I1 = jit_arm32_asm:ldr(al, Reg, ?BS_OFFSET),
    Stream1 = StreamModule:append(Stream0, I1),
    Regs1 = jit_regs:invalidate_reg(Regs0, Reg),
    {State#state{stream = Stream1, regs = jit_regs:alloc_reg(Regs1, reg_bit(Reg))}, Reg}.

%% @doc Store ctx->bs_offset after a segment has been written.
-spec set_bs_offset(state(), arm32_register()) -> state().
set_bs_offset(#state{stream_module = StreamModule, stream = Stream0} = State0, OffsetReg) ->
    I1 = jit_arm32_asm:str(al, OffsetReg, ?BS_OFFSET),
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

    % add r0, pc, #0 sets r0 to instruction_address + 8 = address of data after bx
    % We have: add (4 bytes) + bx (4 bytes) = 8 bytes before data
    % PC reads as instruction_address + 8, so offset 0 points right after the bx
    I1 = jit_arm32_asm:add(al, r0, pc, 0),
    I2 = jit_arm32_asm:bx(al, lr),
    LabelsTable = <<<<Label:16, Offset:32>> || {Label, Offset} <- SortedLabels>>,
    LinesTable = <<<<Line:16, Offset:32>> || {Line, Offset} <- SortedLines>>,
    Stream1 = StreamModule:append(
        Stream0,
        <<I1/binary, I2/binary, (length(SortedLabels)):16, LabelsTable/binary,
            (length(SortedLines)):16, LinesTable/binary>>
    ),
    State#state{stream = Stream1}.

%% Helper function to generate str instruction with y_reg offset, handling large offsets
str_y_reg(SrcReg, Y, _TempReg, _) when Y * 4 =< 4095 ->
    % Small offset - e is pinned, single store
    jit_arm32_asm:str(al, SrcReg, {?E_REG, Y * 4});
str_y_reg(SrcReg, Y, TempReg1, _AvailMask) ->
    % Large offset (Y * 4 > 4095) - split into base + 4080 + remainder
    % 4080 (0xFF0) is the largest ARM-encodable immediate close to the 4095 ldr/str limit
    Offset = Y * 4,
    BaseOffset = 4080,
    Remainder = Offset - BaseOffset,
    I2 = jit_arm32_asm:add(al, TempReg1, ?E_REG, BaseOffset),
    I3 = jit_arm32_asm:str(al, SrcReg, {TempReg1, Remainder}),
    <<I2/binary, I3/binary>>.

%% Helper function to generate ldr instruction with y_reg offset, handling large offsets
ldr_y_reg(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State,
    DstReg,
    Y,
    _AvailMask
) when Y * 4 =< 4095 ->
    % Small offset - e is pinned, single load
    Code = jit_arm32_asm:ldr(al, DstReg, {?E_REG, Y * 4}),
    Stream1 = StreamModule:append(Stream0, Code),
    Regs1 = jit_regs:invalidate_reg(Regs0, DstReg),
    State#state{stream = Stream1, regs = Regs1};
ldr_y_reg(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State,
    DstReg,
    Y,
    _AvailMask
) ->
    % Large offset (Y * 4 > 4095) - split into base + 4080 + remainder
    % 4080 (0xFF0) is the largest ARM-encodable immediate close to the 4095 ldr/str limit
    Offset = Y * 4,
    BaseOffset = 4080,
    Remainder = Offset - BaseOffset,
    I2 = jit_arm32_asm:add(al, DstReg, ?E_REG, BaseOffset),
    I3 = jit_arm32_asm:ldr(al, DstReg, {DstReg, Remainder}),
    Code = <<I2/binary, I3/binary>>,
    Stream1 = StreamModule:append(Stream0, Code),
    Regs1 = jit_regs:invalidate_reg(Regs0, DstReg),
    State#state{stream = Stream1, regs = Regs1}.

%%-----------------------------------------------------------------------------
%% @doc Copy `Count' consecutive words from one boxed term to another with
%% `ldm'/`stm', moving several words per instruction.
%%
%% This is update_record's rebuild copy. `ldrd'/`strd' look like the obvious
%% choice and are the fastest form when both ends happen to be doubleword
%% aligned, but a 32-bit AtomVM heap pointer is only word aligned, so that is
%% one case in four. Measured on a Cortex-A7 over a 32-word copy, average over
%% the four alignment combinations: 46.1 cycles one word at a time, 36.9 with
%% `ldrd'/`strd' (26.7 when aligned but 47.4 when not -- slower than singles),
%% and 34.1 with a three-register `ldm'/`stm', which stays between 33.4 and
%% 34.7 whatever the alignment. `ldm'/`stm' also need only word alignment;
%% `ldrd' at a 4-mod-8 address is UNPREDICTABLE on ARMv6, which the `arm32'
%% backend also serves. GCC makes the same choice: it emits `ldrd' for an
%% 8-byte-aligned copy and `ldm'/`stm' for a word-aligned one.
%%
%% `ldm'/`stm' have no immediate offset, so the run streams off two scratch
%% bases with writeback; that setup is why very short runs stay scalar.
%% @end
%%-----------------------------------------------------------------------------
-spec copy_array_elements(
    state(), arm32_register(), arm32_register(), non_neg_integer(), integer()
) -> state().
copy_array_elements(#state{regs = Regs0} = State0, SrcReg, DestReg, From, Count) when
    Count >= 3
->
    case mask_to_list(jit_regs:available_regs(Regs0)) of
        [SrcBase, DstBase | Data] when length(Data) >= 2 ->
            Group = lists:sublist(Data, 4),
            copy_array_elements_ldm(
                State0, SrcReg, DestReg, From, Count, SrcBase, DstBase, Group
            );
        _ ->
            copy_array_elements_scalar(State0, SrcReg, DestReg, From, Count)
    end;
copy_array_elements(State0, SrcReg, DestReg, From, Count) ->
    copy_array_elements_scalar(State0, SrcReg, DestReg, From, Count).

copy_array_elements_ldm(
    #state{stream_module = SM, stream = Stream0, regs = Regs0} = State0,
    SrcReg,
    DestReg,
    From,
    Count,
    SrcBase,
    DstBase,
    Group
) ->
    Offset = From * 4,
    Setup = <<
        (jit_arm32_asm:add(al, SrcBase, SrcReg, Offset))/binary,
        (jit_arm32_asm:add(al, DstBase, DestReg, Offset))/binary
    >>,
    Stream1 = SM:append(Stream0, Setup),
    Regs1 = lists:foldl(
        fun(R, Acc) -> jit_regs:invalidate_reg(Acc, R) end,
        Regs0,
        [SrcBase, DstBase | Group]
    ),
    State1 = State0#state{stream = Stream1, regs = Regs1},
    copy_array_elements_ldm_run(State1, SrcBase, DstBase, Group, Count).

copy_array_elements_ldm_run(State, _SrcBase, _DstBase, _Group, 0) ->
    State;
copy_array_elements_ldm_run(
    #state{stream_module = SM, stream = Stream0} = State0, SrcBase, DstBase, Group, Count
) when Count >= 2 ->
    Take = min(Count, length(Group)),
    List = lists:sublist(Group, Take),
    Code = <<
        (jit_arm32_asm:ldmia_wb(SrcBase, List))/binary,
        (jit_arm32_asm:stmia_wb(DstBase, List))/binary
    >>,
    State1 = State0#state{stream = SM:append(Stream0, Code)},
    copy_array_elements_ldm_run(State1, SrcBase, DstBase, Group, Count - Take);
copy_array_elements_ldm_run(
    #state{stream_module = SM, stream = Stream0} = State0, SrcBase, DstBase, Group, 1
) ->
    %% The bases have been walked to the last word, so index 0 off them.
    [Temp | _] = Group,
    Code = <<
        (jit_arm32_asm:ldr(al, Temp, {SrcBase, 0}))/binary,
        (jit_arm32_asm:str(al, Temp, {DstBase, 0}))/binary
    >>,
    State0#state{stream = SM:append(Stream0, Code)}.

copy_array_elements_scalar(State, _SrcReg, _DestReg, _Index, Count) when Count =< 0 ->
    State;
copy_array_elements_scalar(State0, SrcReg, DestReg, Index, Count) ->
    {State1, Value} = get_array_element(State0, SrcReg, Index),
    State2 = move_to_array_element(State1, Value, DestReg, Index),
    State3 = free_native_register(State2, Value),
    copy_array_elements_scalar(State3, SrcReg, DestReg, Index + 1, Count - 1).

%% @private
%% The first free even/odd register pair usable by ldrd/strd, or `none'.
first_avail_pair(Avail) ->
    first_avail_pair0(?REG_PAIRS, Avail).

first_avail_pair0([], _Avail) ->
    none;
first_avail_pair0([{Low, High} | Tail], Avail) ->
    Mask = reg_bit(Low) bor reg_bit(High),
    case Avail band Mask =:= Mask of
        true -> {Low, High};
        false -> first_avail_pair0(Tail, Avail)
    end.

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
reg_bit(r15) -> ?REG_BIT_R15.

%%-----------------------------------------------------------------------------
%% @doc Add a label at the current offset. Eventually align it with a nop.
%% @end
%% @param State current backend state
%% @param Label the label number or reference
%% @return Updated backend state
%%-----------------------------------------------------------------------------
-spec add_label(state(), integer() | reference()) -> state().
add_label(StateP, Label) ->
    %% Unknown predecessors may join here: pending stores not in the label's
    %% live-in mask are dead and get nop'd; those in the mask keep their store.
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} =
        State0 = maybe_flush_literal_pool(pending_flush_label(StateP, Label)),
    Offset0 = StreamModule:offset(Stream0),
    Regs1 = jit_regs:invalidate_all(Regs0),
    add_label(State0#state{regs = Regs1}, Label, Offset0).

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
    #state{
        stream_module = StreamModule,
        stream = Stream0,
        jump_table_start = JumpTableStart,
        branches = Branches,
        labels = Labels
    } = State,
    Label,
    LabelOffset
) when is_integer(Label) ->
    % Patch the jump table entry immediately: it is the 4-byte branch itself.
    BranchOffset = JumpTableStart + Label * ?JUMP_TABLE_ENTRY_SIZE,

    % Calculate relative offset from the branch instruction to target label
    Rel = LabelOffset - BranchOffset,
    BranchInstr = jit_arm32_asm:b(al, Rel),

    Stream1 = StreamModule:replace(Stream0, BranchOffset, BranchInstr),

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
add_label(#state{labels = Labels} = State, Label, Offset) ->
    State#state{labels = Labels#{Label => Offset}}.

%% @doc Record a type assertion for a VM x/y register. The assertion is
%% invalidated automatically by the same hooks that invalidate `regs` tracking
%% (writes to the VM register, C calls clobbering x regs, labels).
set_vm_record_type(#state{regs = Regs} = State, VmLoc, Type) ->
    State#state{regs = jit_regs:set_vm_type(Regs, VmLoc, Type)}.

%% @doc Look up the type assertion previously recorded for a VM x/y register.
get_vm_record_type(#state{regs = Regs}, VmLoc) ->
    jit_regs:get_vm_type(Regs, VmLoc).

%% Convert a value to a contents descriptor for tracking.
value_to_contents(Value) -> jit_regs:value_to_contents(Value, ?MAX_REG).

%% Convert a VM register destination to a contents descriptor.
vm_dest_to_contents(Dest) -> jit_regs:vm_dest_to_contents(Dest, ?MAX_REG).

%% @doc Byte offset of the `x' register array within the Context struct.
%% Derived from ?X_REG so it tracks the codegen offset.
-spec dwarf_x_reg_offset() -> non_neg_integer().
dwarf_x_reg_offset() ->
    element(2, ?X_REG(0)).

-ifdef(JIT_DWARF).
%%-----------------------------------------------------------------------------
%% @doc Return the DWARF register number for the ctx parameter
%% @return The DWARF register number where ctx is passed (r0 in ARM)
%% @end
%%-----------------------------------------------------------------------------
-spec dwarf_ctx_register() -> non_neg_integer().
dwarf_ctx_register() ->
    dwarf_register_number(?CTX_REG).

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
dwarf_register_number(r15) -> 15.
-endif.
