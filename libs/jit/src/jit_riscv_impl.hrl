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

%% Shared implementation for RISC-V JIT backends (riscv32 and riscv64).
%%
%% Before including this file, the backend module must define:
%%   ?ASM - assembler module (jit_riscv32_asm or jit_riscv64_asm)
%%   ?WORD_SIZE_BYTES - 4 or 8
%%   ?BOOL_SHIFT - 31 or 63
%%   ?Y_OFFSET_LIMIT - 124 or 248
%%   ?PRIMITIVE_DIRECT_LOAD_LIMIT - 124 or -1 (direct offset limit in load_primitive_ptr)
%%   ?FLOAT_DATA_OFFSET - 4 or 8
%%   ?IS_SIGNED_OR_UNSIGNED_WORD(X) - integer range guard
%%   ?LOAD_WORD(Dst, Base, Off) - word-sized load (lw or ld)
%%   ?STORE_WORD(Base, Src, Off) - word-sized store (sw or sd)
%%   ?DWARF_CTX_REG - DWARF register constant
%%   ?CONSTANTS_REG - register that has the address of the constants of the module
%%   ?ARRAY_OFFSET_FOLD_GUARD(Offset) - guard for move_to_array_element/5 integer fold
%%   ?ARRAY_OFFSET_FOLD(IndexReg, Offset) - fold offset into index for move_to_array_element/5
%%
%% The backend module must also define these callback functions:
%%   handle_avm_int64_t/7 - handles {avm_int64_t, Value} in set_registers_args0
%%   parameter_regs0_avm_int64_t/3 - handles {avm_int64_t, _} in parameter_regs0

%%-----------------------------------------------------------------------------
new(Variant, StreamModule, Stream) ->
    #state{
        stream_module = StreamModule,
        stream = Stream,
        branches = #{},
        jump_table_start = 0,
        offset = StreamModule:offset(Stream),
        labels = #{},
        variant = Variant,
        regs = jit_regs:new(?AVAILABLE_REGS_MASK, 0)
    }.

%% Write-through x-store elision (see jit_backend_pending_impl.hrl). The
%% backend #state must carry live_masks, pending_x and cond_depth fields.
-include("jit_backend_pending_impl.hrl").

%% Receive the per-label live-in x-register masks (jit_liveness pass A) and
%% activate elision. The call-target set is unused (no loop-header residency).
set_live_masks(State, {Masks, _CallTargets}) ->
    State#state{live_masks = Masks}.

%% No loop-header register residency: jit.erl may share op_call_last blocks.
supports_loop_residency() -> false.

%% Nop of a given store width. RISC-V stores are a single word (4 bytes) or,
%% when both registers are compressible and the offset fits, a compressed
%% halfword (2 bytes). The canonical nops: `addi x0, x0, 0' (4) and the
%% compressed `c.nop' (2).
pending_nop_bytes(2) -> ?ASM:c_nop();
pending_nop_bytes(4) -> ?ASM:nop().

%%-----------------------------------------------------------------------------
%% @doc Access the stream object.
%% @end
%% @param State current backend state
%% @return The stream object
%%-----------------------------------------------------------------------------
stream(#state{stream = Stream}) ->
    Stream.

%%-----------------------------------------------------------------------------
%% @doc Get the current offset in the stream
%% @end
%% @param State current backend state
%% @return The current offset
%%-----------------------------------------------------------------------------
offset(#state{stream_module = StreamModule, stream = Stream}) ->
    StreamModule:offset(Stream).

%%-----------------------------------------------------------------------------
%% @doc Flush the stream.
%% @end
%% @param State current backend state
%% @return The new state
%%-----------------------------------------------------------------------------
flush(#state{stream_module = StreamModule, stream = Stream0} = State) ->
    Stream1 = StreamModule:flush(Stream0),
    State#state{stream = Stream1}.

%%-----------------------------------------------------------------------------
%% @doc Emit a debugger or breakpoint instruction. This is used for debugging
%% and not in production.
%% @end
%% @param State current backend state
%% @return The updated backend state
%%-----------------------------------------------------------------------------
debugger(#state{stream_module = StreamModule, stream = Stream0} = State) ->
    Stream1 = StreamModule:append(Stream0, ?ASM:c_ebreak()),
    State#state{stream = Stream1}.

%% Native-register allocation bookkeeping (used_regs/1, available_regs/1,
%% free_native_registers/2, free_native_register/2, assert_all_native_free/1)
%% is provided by the includer (jit_riscv32 / jit_riscv64) via
%% -include("jit_backend_regs_impl.hrl").

%%-----------------------------------------------------------------------------
%% @doc Emit the jump table at the beginning of the module. Branches will be
%% updated afterwards with update_branches/2. Emit branches for labels from
%% 0 (special entry for lines and labels information) to LabelsCount included
%% (special entry for OP_INT_CALL_END).
%%
%% On this platform, each jump table entry is 8 bytes (AUIPC + JALR).
%% The entries are patched by add_label when label offsets are known.
%%
%% @end
%% @param State current backend state
%% @param LabelsCount number of labels in the module.
%% @return Updated backend state
%%-----------------------------------------------------------------------------
jump_table(#state{stream_module = StreamModule, stream = Stream0} = State, LabelsCount) ->
    JumpTableStart = StreamModule:offset(Stream0),
    jump_table0(State#state{jump_table_start = JumpTableStart}, 0, LabelsCount).

jump_table0(State, N, LabelsCount) when N > LabelsCount ->
    State;
jump_table0(
    #state{
        stream_module = StreamModule,
        stream = Stream0,
        jump_table_start = JumpTableStart,
        preset_labels = PresetLabels
    } = State,
    N,
    LabelsCount
) ->
    % Create jump table entry: AUIPC + JALR (8 bytes total).
    % With preset labels (emission pass of the two-pass flash compile, see
    % jit:compile_emit) the final entry is emitted directly -- written once,
    % never re-patched, so the flash flush horizon may pass the table.
    % Otherwise a placeholder is emitted and patched in add_label.
    JumpEntry =
        case PresetLabels of
            undefined ->
                <<16#FFFFFFFF:32, 16#FFFFFFFF:32>>;
            #{N := LabelOffset} ->
                jump_table_entry_code(JumpTableStart, N, LabelOffset)
        end,
    Stream1 = StreamModule:append(Stream0, JumpEntry),
    jump_table0(State#state{stream = Stream1}, N + 1, LabelsCount).

%% @private
%% Final 8-byte jump table entry (AUIPC + JALR, padded) for a label offset.
jump_table_entry_code(JumpTableStart, Label, LabelOffset) ->
    JumpTableEntryOffset = JumpTableStart + Label * 8,
    PCRelOffset = LabelOffset - JumpTableEntryOffset,
    Upper20 = (PCRelOffset + 16#800) bsr 12,
    Lower12 = PCRelOffset band 16#FFF,
    Lower12Signed =
        if
            Lower12 >= 16#800 -> Lower12 - 16#1000;
            true -> Lower12
        end,
    I1 = ?ASM:auipc(a3, Upper20),
    I2 = ?ASM:jalr(zero, a3, Lower12Signed),
    JumpTableEntry = <<I1/binary, I2/binary>>,
    case byte_size(JumpTableEntry) of
        6 -> <<JumpTableEntry/binary, (?ASM:c_nop())/binary>>;
        8 -> JumpTableEntry
    end.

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
patch_branch(StreamModule, Stream, Offset, Type, LabelOffset) ->
    Rel = LabelOffset - Offset,
    NewInstr =
        case Type of
            {adr, Reg} when Rel rem 4 =:= 0 ->
                % Generate pc_relative_address and pad to 8 bytes with NOP
                I = pc_relative_address(Reg, Rel),
                case byte_size(I) of
                    4 -> <<I/binary, (?ASM:nop())/binary>>;
                    6 -> <<I/binary, (?ASM:c_nop())/binary>>;
                    8 -> I
                end;
            {adr, Reg} when Rel rem 4 =:= 2; Rel rem 4 =:= -2 ->
                % Handle 2-byte aligned offsets and pad to 8 bytes
                % Handle both positive and negative offsets (Erlang rem can be negative)
                I = pc_relative_address(Reg, Rel),
                case byte_size(I) of
                    4 -> <<I/binary, (?ASM:nop())/binary>>;
                    6 -> <<I/binary, (?ASM:c_nop())/binary>>;
                    8 -> I
                end;
            {far_branch, TempReg} ->
                % Check if branch can now be optimized to near branch
                if
                    Rel >= -1048576 andalso Rel =< 1048574 andalso (Rel rem 2) =:= 0 ->
                        % RISC-V jal has ±1MB range
                        % Optimize to near branch: jal + nops to fill original size
                        DirectBranch = ?ASM:jal(zero, Rel),
                        case byte_size(DirectBranch) of
                            2 ->
                                <<DirectBranch/binary, (?ASM:c_nop())/binary, (?ASM:nop())/binary>>;
                            4 ->
                                <<DirectBranch/binary, (?ASM:nop())/binary>>
                        end;
                    true ->
                        % Keep far branch sequence: auipc + jalr (PC-relative, 8 bytes)
                        % Split the relative offset into upper 20 bits and lower 12 bits
                        Hi20 = (Rel + 16#800) bsr 12,
                        Lo12 = Rel - (Hi20 bsl 12),
                        I1 = ?ASM:auipc(TempReg, Hi20),
                        I2 = ?ASM:jalr(zero, TempReg, Lo12),
                        Entry = <<I1/binary, I2/binary>>,
                        case byte_size(Entry) of
                            6 -> <<Entry/binary, (?ASM:c_nop())/binary>>;
                            8 -> Entry
                        end
                end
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
update_branches(
    #state{
        stream_module = StreamModule,
        stream = Stream0,
        branches = Branches,
        labels = Labels,
        fused_branches = Fused,
        regs = Regs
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
    {Stream2, Overflows} = resolve_fused_branches(
        StreamModule, Stream1, Fused, Labels, jit_regs:available_regs(Regs), #{}
    ),
    %% With preset labels (emission pass of the two-pass compile), the final
    %% label offsets must match the sizing pass exactly: the jump table was
    %% emitted from the preset and add_label never re-patched it. Divergence
    %% means the two passes did not emit identical code -- fail loudly.
    case State#state.preset_labels of
        undefined ->
            ok;
        Preset ->
            FinalLabels = maps:filter(fun(K, _) -> is_integer(K) end, Labels),
            case Preset =:= FinalLabels of
                true -> ok;
                false -> error({jit_preset_labels_diverged, Preset, FinalLabels})
            end
    end,
    State#state{stream = Stream2, branches = #{}, fused_branches = [], overflows = Overflows}.

%% @private
%% Final label offsets of a completed pass (used by jit:compile_sizing to
%% build the emission-pass plan).
labels(#state{labels = Labels}) ->
    Labels.

%% @private
%% Install the sizing pass' final label offsets before the jump table is
%% emitted (jit:compile_emit): jump_table0 then emits final entries directly.
set_preset_labels(#state{} = State, Labels) ->
    State#state{preset_labels = Labels}.

%%-----------------------------------------------------------------------------
%% @doc Generate code to load a primitive function pointer into a register
%% @param Primitive index to the primitive to call
%% @param TargetReg register to load the function pointer into
%% @return Binary instruction sequence
%%-----------------------------------------------------------------------------
load_primitive_ptr(Primitive, TargetReg) ->
    case Primitive of
        0 ->
            ?LOAD_WORD(TargetReg, ?NATIVE_INTERFACE_REG, 0);
        N when N * ?WORD_SIZE_BYTES =< ?PRIMITIVE_DIRECT_LOAD_LIMIT ->
            ?LOAD_WORD(TargetReg, ?NATIVE_INTERFACE_REG, N * ?WORD_SIZE_BYTES);
        N when N * ?WORD_SIZE_BYTES < 256 ->
            % Can encode N * WORD_SIZE_BYTES directly in li instruction
            I1 = ?ASM:li(TargetReg, N * ?WORD_SIZE_BYTES),
            I2 = ?ASM:add(TargetReg, TargetReg, ?NATIVE_INTERFACE_REG),
            I3 = ?LOAD_WORD(TargetReg, TargetReg, 0),
            <<I1/binary, I2/binary, I3/binary>>;
        N ->
            % For very large primitive numbers, load N and shift left (multiply by word_size)
            I1 = ?ASM:li(TargetReg, N),
            I2 = ?ASM:slli(TargetReg, TargetReg, (?WORD_SIZE_BYTES bsr 2) + 1),
            I3 = ?ASM:add(TargetReg, TargetReg, ?NATIVE_INTERFACE_REG),
            I4 = ?LOAD_WORD(TargetReg, TargetReg, 0),
            <<I1/binary, I2/binary, I3/binary, I4/binary>>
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
call_primitive(
    StateP,
    Primitive,
    Args0
) ->
    %% Pinned-register convention: primitives read ctx and jit_state from
    %% s1/s2 and do not take them as parameters. (BIF/computed-pointer calls
    %% go through call_func_ptr directly and keep their ctx argument.)
    Args = [A || A <- Args0, A =/= ctx, A =/= jit_state],
    %% The callee reads ctx->x: any pending (elidable) x store must stay.
    call_primitive0(pending_clear_all(StateP), Primitive, Args).

call_primitive0(
    #state{
        stream_module = StreamModule,
        stream = Stream0,
        regs = Regs0
    } = State,
    Primitive,
    Args
) ->
    Available = jit_regs:available_regs(Regs0),
    Pure = prim_pure(Primitive),
    call_primitive1(State, Primitive, Args, Pure, Available, Regs0, StreamModule, Stream0).

%% @private
%% As call_primitive/3, but without the post-call reload of the pinned e
%% register: used where the primitive may return a different Context, whose
%% caller must not dereference this (possibly freed) one before it has checked.
call_primitive_no_reload(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State, Primitive, Args
) ->
    call_primitive1(
        State,
        Primitive,
        Args,
        no_reload,
        jit_regs:available_regs(Regs0),
        Regs0,
        StreamModule,
        Stream0
    ).

%% @private
%% Dispatch on what a *_direct primitive returned, in generated code, instead
%% of going back through the scheduler loop:
%%   bit 0 clear -- a Context *: hand it to the loop (this process is done
%%                  running here, and this Context may already be freed, so
%%                  nothing of ours is dereferenced on the way out);
%%   bit 0 set   -- a tagged native entry point: e is reloaded (the Context is
%%                  still ours), as are the constants, since it can be in
%%                  another module, and bit 0 cleared before branching.
%%                  jit_state->constants is only up to date in this case: with
%%                  JIT_NATIVE_STAY, the constants are the ones in the register.
%% Only bit 0 is a tag here. The other backends clear bits 0 and 1 because
%% their entry points are 4-aligned and bit 1 carries JIT_NATIVE_STAY; with the
%% C extension a label lands on any even address, so bit 1 belongs to the
%% address and clearing it jumps into the middle of an instruction. A call site
%% that can receive JIT_NATIVE_STAY therefore cannot bit-test for it either: it
%% has to compare the whole result against 3, which no tagged entry point can
%% be (that would mean a label at address 2).
direct_dispatch(State0, ResultReg) ->
    direct_dispatch(State0, ResultReg, false).

%% @private
direct_dispatch(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State0,
    ResultReg,
    TestStay
) ->
    Temp = first_avail(jit_regs:available_regs(Regs0) band (bnot reg_bit(ResultReg))),
    {YBase, YOff} = ?Y_REGS,
    MovRet =
        case ResultReg of
            a0 -> <<>>;
            _ -> ?ASM:mv(a0, ResultReg)
        end,
    IRet = ?ASM:ret(),
    IReload = ?LOAD_WORD(?E_REG, YBase, YOff),
    Branch = <<
        (?LOAD_WORD(?CONSTANTS_REG, ?JITSTATE_REG, ?JITSTATE_CONSTANTS_OFFSET))/binary,
        (?ASM:andi(ResultReg, ResultReg, -2))/binary,
        (?ASM:jr(ResultReg))/binary
    >>,
    ITest0 = ?ASM:andi(Temp, ResultReg, 1),
    %% Skip the return path when bit 0 is set.
    IBne0 = branch_over(Temp, byte_size(MovRet) + byte_size(IRet)),
    Tail =
        case TestStay of
            true ->
                %% JIT_NATIVE_STAY is compared as a whole value rather than
                %% bit-tested, for the alignment reason above. Equal means the
                %% continuation is this site's own fall-through: skip the
                %% branch and carry on inline.
                ITest1 = ?ASM:addi(Temp, ResultReg, -3),
                IBeq = branch_over_eq(Temp, byte_size(Branch)),
                <<ITest1/binary, IBeq/binary, Branch/binary>>;
            false ->
                Branch
        end,
    Code =
        <<ITest0/binary, IBne0/binary, MovRet/binary, IRet/binary, IReload/binary, Tail/binary>>,
    State0#state{
        stream = StreamModule:append(Stream0, Code),
        regs = jit_regs:invalidate_reg(Regs0, Temp)
    }.

%% @private
%% `bne Reg, zero' over Bytes of code. The branch's own size is part of its
%% displacement and the assembler compresses a zero comparison from a
%% compressible register to two bytes, so try the wide form first and redo the
%% encoding when it came back compressed; the match pins that the second
%% attempt did not flip back.
branch_over(Reg, Bytes) ->
    Wide = ?ASM:bne(Reg, zero, 4 + Bytes),
    case byte_size(Wide) of
        4 ->
            Wide;
        2 ->
            Compressed = ?ASM:bne(Reg, zero, 2 + Bytes),
            2 = byte_size(Compressed),
            Compressed
    end.

%% @private
%% `beq Reg, zero' over Bytes of code; same encode-then-redo dance as
%% branch_over/2.
branch_over_eq(Reg, Bytes) ->
    Wide = ?ASM:beq(Reg, zero, 4 + Bytes),
    case byte_size(Wide) of
        4 ->
            Wide;
        2 ->
            Compressed = ?ASM:beq(Reg, zero, 2 + Bytes),
            2 = byte_size(Compressed),
            Compressed
    end.

%% Tail-position external call that dispatches on the primitive's result in
%% generated code. Code after this site is unreachable from it.
call_primitive_direct(StateP, Primitive, Args0) ->
    %% Pinned-register convention: primitives read ctx and jit_state from
    %% s1/s2, drop them from the argument list.
    Args = [A || A <- Args0, A =/= ctx, A =/= jit_state],
    %% The callee reads ctx->x.
    State0 = pending_clear_all(StateP),
    {State1, ResultReg} = call_primitive_no_reload(State0, Primitive, Args),
    State2 = direct_dispatch(State1, ResultReg),
    State3 = free_native_register(State2, ResultReg),
    State3#state{
        regs = jit_regs:set_masks(
            jit_regs:unreachable(State3#state.regs), ?AVAILABLE_REGS_MASK, 0
        )
    }.

%% OP_CALL_EXT: set cp, try the inline resolved fast path, and dispatch on the
%% primitive's result in generated code. JIT_NATIVE_STAY (a leaf NIF that
%% answered at this very call site) falls through the dispatch block, so the
%% resume point -- and with it the cp this site just stored -- is the
%% instruction after it.
call_ext_with_cp_direct(State0, Primitive, Index, Args0) ->
    {State1, RewriteOffset, TempReg} = set_cp(State0),
    State2 = emit_call_ext_fast_path(State1, Index, no_frame_pop),
    %% Pinned-register convention: primitives read ctx and jit_state from
    %% s1/s2, drop them from the argument list.
    Args = [A || A <- Args0, A =/= ctx, A =/= jit_state],
    {State3, ResultReg} = call_primitive_no_reload(State2, Primitive, Args),
    State4 = direct_dispatch(State3, ResultReg, true),
    State5 = free_native_register(State4, ResultReg),
    State6 = rewrite_cp_offset(State5, RewriteOffset, TempReg),
    State6#state{regs = jit_regs:invalidate_all(State6#state.regs)}.

%% OP_CALL_FUN / OP_CALL_FUN2: set cp, call PRIM_CALL_FUN_DIRECT and branch to
%% the resolved fun in generated code instead of round-tripping through the
%% scheduler loop. No JIT_NATIVE_STAY test: jit_call_fun_direct answers with a
%% tagged entry point or a Context *, never the sentinel (jit.c returns that
%% only from the call_ext paths, for a leaf NIF).
call_fun_with_cp_direct(State0, Primitive, Args0) ->
    {State1, RewriteOffset, TempReg} = set_cp(State0),
    %% Pinned-register convention: primitives read ctx and jit_state from
    %% s1/s2, drop them from the argument list.
    Args = [A || A <- Args0, A =/= ctx, A =/= jit_state],
    %% The callee reads ctx->x.
    State2 = pending_clear_all(State1),
    {State3, ResultReg} = call_primitive_no_reload(State2, Primitive, Args),
    State4 = direct_dispatch(State3, ResultReg),
    State5 = free_native_register(State4, ResultReg),
    State6 = rewrite_cp_offset(State5, RewriteOffset, TempReg),
    State6#state{regs = jit_regs:invalidate_all(State6#state.regs)}.

%% @private Code that loads a constant of the module, at Offset, to Reg. Load
%% makes the load from a base and an offset.
load_constant_code(Load, Reg, Offset) when Offset =< 2047 ->
    Load(Reg, ?CONSTANTS_REG, Offset);
load_constant_code(Load, Reg, Offset) ->
    Low = ((Offset + 16#800) band 16#FFF) - 16#800,
    <<
        (?ASM:lui(Reg, (Offset - Low) bsr 12))/binary,
        (?ASM:add(Reg, Reg, ?CONSTANTS_REG))/binary,
        (Load(Reg, Reg, Low))/binary
    >>.

%% @private Code that loads the pointer to an imported function
load_imported_function_code(#state{constants_counts = Counts}, Reg, Index) ->
    Offset = jit_constants:import_offset(Counts, ?WORD_SIZE_BYTES, Index),
    load_constant_code(fun load_word_code/3, Reg, Offset).

%% @private
load_word_code(Reg, Base, Offset) -> ?LOAD_WORD(Reg, Base, Offset).

%% @private
load_atom_code(Reg, Base, Offset) -> ?LOAD_ATOM(Reg, Base, Offset).

%% @private
load_constant(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State0, Load, Offset
) ->
    Reg = first_avail(jit_regs:available_regs(Regs0)),
    Regs1 = jit_regs:alloc_reg(jit_regs:invalidate_reg(Regs0, Reg), reg_bit(Reg)),
    Code = load_constant_code(Load, Reg, Offset),
    {State0#state{stream = StreamModule:append(Stream0, Code), regs = Regs1}, Reg}.

%% @doc Load the term of an atom of the module into a fresh register. This is hot
%% (every use of an atom that is not a default one).
get_module_atom_term(State, AtomIndex) ->
    load_constant(State, fun load_atom_code/3, jit_constants:atom_offset(AtomIndex)).

%% @doc Load a literal of the module into a fresh register, 0 if it is not loaded
%% yet. A plain load is enough to read what the literal has: the term is
%% published with a release store once the literal it points to is written, and
%% the architecture orders a load after the one its address depends on.
get_module_literal_if_loaded(#state{constants_counts = Counts} = State, Index) ->
    Offset = jit_constants:literal_offset(Counts, ?WORD_SIZE_BYTES, Index),
    load_constant(State, fun load_word_code/3, Offset).

%% @doc Load the pointer to the function of an imported BIF into a fresh
%% register.
move_imported_bif_to_native_register(#state{constants_counts = Counts} = State0, Index) ->
    Offset = jit_constants:import_offset(Counts, ?WORD_SIZE_BYTES, Index),
    {#state{stream_module = StreamModule, stream = Stream0} = State1, Reg} =
        load_constant(State0, fun load_word_code/3, Offset),
    Stream1 = StreamModule:append(Stream0, ?LOAD_WORD(Reg, Reg, ?BIF_BIF0_PTR_OFFSET)),
    {State1#state{stream = Stream1}, Reg}.

%% OP_CALL_EXT_LAST/OP_CALL_EXT_ONLY with an inline resolved fast path in
%% front of the same dispatch as call_primitive_direct. Tail position: no cp is
%% set here; for CALL_EXT_LAST (NWords >= 0) the fast path pops the frame
%% exactly like the primitive would.
call_ext_last_direct(State0, Primitive, Index, NWords, Args) ->
    State1 = emit_call_ext_fast_path(State0, Index, NWords),
    call_primitive_direct(State1, Primitive, Args).

%% @private
%% Resolve an imported function inline and branch to the callee's
%% native entry, so an already-resolved cross-module call costs no C call at
%% all. Anything else -- an unresolved import, a BIF, a NIF, a target not yet
%% native-loaded -- falls through to the primitive, whose tagged-result
%% dispatch is unchanged. Emits nothing when the frame does not fit the 12-bit
%% load immediate or there are too few scratch registers.
emit_call_ext_fast_path(StateP, Index, NWords) ->
    %% The fast path branches to the callee without a C call, and the callee
    %% reads ctx->x: deferred x stores must be committed before the branch, not
    %% by the primitive call that only the slow path reaches.
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} =
        State0 = pending_clear_all(StateP),
    Avail = mask_to_list(jit_regs:available_regs(Regs0)),
    PopsFrame = is_integer(NWords) andalso NWords >= 0,
    FramePopFits =
        (not PopsFrame) orelse
            (NWords + ?CP_SIZE_IN_TERMS) * ?WORD_SIZE_BYTES =< 2047,
    case length(Avail) >= 3 andalso FramePopFits of
        false ->
            State0;
        true ->
            [T1, T2, T3 | _] = Avail,
            Head = <<
                %% func, a constant of the module
                (load_imported_function_code(State0, T1, Index))/binary,
                %% func->type is an enum, 32 bits on both widths
                (?ASM:lw(T2, T1, ?MODULE_FUNCTION_TYPE_OFFSET))/binary,
                (?ASM:addi(T3, T2, -?MODULE_NATIVE_FUNCTION_TYPE))/binary
            >>,
            Tail = <<
                %% Acquire, pairing with the release store of the in-place
                %% ModuleFunction -> ModuleNativeFunction upgrade in jit.c: an
                %% upgraded type must imply the entry point written before it.
                %% The branch below is only a control dependency, which RVWMO
                %% lets the target loads speculate past, so carry the type value
                %% into their base register instead -- an address dependency is
                %% ordered, and needs no fence. The andi also leaves T2 zeroed
                %% for the continuation store.
                (?ASM:andi(T2, T2, 0))/binary,
                (?ASM:add(T1, T1, T2))/binary,
                %% Clear any stale continuation, like the *_direct C wrappers.
                (?STORE_WORD(?JITSTATE_REG, T2, ?JITSTATE_CONTINUATION_OFFSET))/binary,
                (frame_pop_code(PopsFrame, NWords, T3))/binary,
                (?LOAD_WORD(T2, T1, ?MODULE_FUNCTION_TARGET_OFFSET))/binary,
                (?LOAD_WORD(T1, T1, ?MODULE_FUNCTION_ENTRY_POINT_OFFSET))/binary,
                (?STORE_WORD(?JITSTATE_REG, T2, ?JITSTATE_MODULE_OFFSET))/binary,
                (?LOAD_WORD(?CONSTANTS_REG, T2, ?MODULE_CONSTANTS_OFFSET))/binary,
                (?ASM:jr(T1))/binary
            >>,
            %% Not ModuleNativeFunction: skip the whole tail and take the
            %% primitive that follows this block.
            IBne = branch_over(T3, byte_size(Tail)),
            Code = <<Head/binary, IBne/binary, Tail/binary>>,
            State0#state{
                stream = StreamModule:append(Stream0, Code),
                regs = lists:foldl(
                    fun(R, Acc) -> jit_regs:invalidate_reg(Acc, R) end,
                    Regs0,
                    [T1, T2, T3]
                )
            }
    end.

%% @private
%% cp = load_cp(e + NWords); e += NWords + CP_SIZE_IN_TERMS -- what
%% PRIM_CALL_EXT_DIRECT does for CALL_EXT_LAST before it transfers control.
-if(?WORD_SIZE_BYTES =:= 4).
frame_pop_code(false, _NWords, _Temp) ->
    <<>>;
frame_pop_code(true, NWords, Temp) ->
    %% 32-bit: cp spans two words, the offset and the Module *.
    {CpBase, CpOff} = ?CP,
    {CpModBase, CpModOff} = ?CP_MODULE,
    <<
        (?LOAD_WORD(Temp, ?E_REG, NWords * 4))/binary,
        (?STORE_WORD(CpBase, Temp, CpOff))/binary,
        (?LOAD_WORD(Temp, ?E_REG, NWords * 4 + 4))/binary,
        (?STORE_WORD(CpModBase, Temp, CpModOff))/binary,
        (?ASM:addi(?E_REG, ?E_REG, (NWords + ?CP_SIZE_IN_TERMS) * 4))/binary
    >>.
-else.
frame_pop_code(false, _NWords, _Temp) ->
    <<>>;
frame_pop_code(true, NWords, Temp) ->
    {CpBase, CpOff} = ?CP,
    <<
        (?LOAD_WORD(Temp, ?E_REG, NWords * 8))/binary,
        (?STORE_WORD(CpBase, Temp, CpOff))/binary,
        (?ASM:addi(?E_REG, ?E_REG, (NWords + ?CP_SIZE_IN_TERMS) * 8))/binary
    >>.
-endif.

%% @private
%% Shared tail of call_primitive/3 and call_primitive_no_reload/3.
call_primitive1(State, Primitive, Args, Pure, Available, Regs0, StreamModule, Stream0) ->
    case Available of
        0 ->
            call_func_ptr0(State, {primitive, Primitive}, Args, Pure);
        _ ->
            TempReg = first_avail(Available),
            TempBit = reg_bit(TempReg),
            % Load primitive function pointer
            PrepCall = load_primitive_ptr(Primitive, TempReg),
            Stream1 = StreamModule:append(Stream0, PrepCall),
            Regs1 = jit_regs:invalidate_reg(Regs0, TempReg),
            StateCall = State#state{
                stream = Stream1,
                regs = jit_regs:alloc_reg(Regs1, TempBit)
            },
            call_func_ptr0(StateCall, {free, TempReg}, Args, Pure)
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
call_primitive_last(StateP, Primitive, Args0) ->
    %% Pinned-register convention: primitives read ctx and jit_state from
    %% s1/s2, drop them from the argument list.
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
    #{temp := Temp, available_mask := AvailableRegs1, used_mask := UsedMask} =
        prepare_call_scratch(Args),
    PrepCall = load_primitive_ptr(Primitive, Temp),
    Stream1 = StreamModule:append(Stream0, PrepCall),

    State1 = State0#state{
        stream = Stream1,
        regs = jit_regs:set_masks(
            jit_regs:invalidate_reg(State0#state.regs, Temp), AvailableRegs1, UsedMask
        )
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

    % In RISC-V, all up to 8 arguments fit in registers (a0-a7)
    % Always use tail call when calling primitives in tail position
    State2 = set_registers_args(State1, Args1, 0),
    %% Write e back to ctx before tail-calling into C (see call_func_ptr0).
    State4 = tail_call_with_jit_state_registers_only(emit_e_writeback(State2), Temp),
    State4#state{
        regs = jit_regs:set_masks(
            jit_regs:unreachable(State4#state.regs), ?AVAILABLE_REGS_MASK, 0
        )
    }.

%%-----------------------------------------------------------------------------
%% @doc Tail call to address in register.
%% RA is preserved across regular calls (call_func_ptr saves/restores it),
%% so when the called C primitive returns, it returns to opcodesswitch.h.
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
    % Jump to address in register (tail call)
    I1 = ?ASM:jr(Reg),
    Stream1 = StreamModule:append(Stream0, I1),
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
    % RISC-V doesn't have a separate cmp instruction, use beq directly
    I2 =
        case Reg of
            % Return value is already in a0
            a0 -> <<>>;
            % Move to a0 (return register)
            _ -> ?ASM:mv(a0, Reg)
        end,
    I3 = ?ASM:ret(),
    % Branch if equal (skip the return)
    % Offset must account for the beq instruction itself (4 bytes) plus I2 and I3
    I1 = ?ASM:beq(Reg, ?CTX_REG, 4 + byte_size(I2) + byte_size(I3)),
    Stream1 = StreamModule:append(Stream0, <<I1/binary, I2/binary, I3/binary>>),
    RegBit = reg_bit(Reg),
    State#state{
        stream = Stream1,
        regs = jit_regs:free_reg(Regs0, RegBit)
    }.

%%-----------------------------------------------------------------------------
%% @doc Emit a jump to a label. The offset of the relocation is saved and will
%% be updated with `update_branches/2`.
%% @end
%% @param State current backend state
%% @param Label to jump to
%% @return Updated backend state
%%-----------------------------------------------------------------------------
jump_to_label(StateP, Label) ->
    %% Pendings the target may read from memory (its live-in mask) keep their
    %% store; the rest stay pending for a possible flush.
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
    State1#state{stream = Stream1, regs = jit_regs:unreachable(State1#state.regs)}.

jump_to_offset(StateP, TargetOffset) ->
    %% Entering a shared (tail-cached) block that reads ctx->x: pendings stay.
    #state{stream_module = StreamModule, stream = Stream0} =
        State = pending_clear_all(StateP),
    Offset = StreamModule:offset(Stream0),
    CodeBlock = branch_to_offset_code(State, Offset, TargetOffset),
    Stream1 = StreamModule:append(Stream0, CodeBlock),
    State#state{stream = Stream1, regs = jit_regs:unreachable(State#state.regs)}.

%%-----------------------------------------------------------------------------
%% @doc Jump to address in continuation pointer register
%% Calculate absolute address and jump to it.
%% @end
%% @param State current backend state
%% @param {free, OffsetReg} register containing the offset value
%% @return Updated backend state
%%-----------------------------------------------------------------------------
jump_to_continuation(
    StateP,
    {free, OffsetReg}
) ->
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
    % Calculate absolute address: native_code_base + target_offset
    % where native_code_base = current_pc + (BaseOffset - CurrentStreamOffset)
    CurrentStreamOffset = StreamModule:offset(Stream0),
    NetOffset = BaseOffset - CurrentStreamOffset,

    % Get native code base address into temporary register
    I1 = pc_relative_address(Temp, NetOffset),
    % Add target offset to get final absolute address
    I2 = ?ASM:add(Temp, Temp, OffsetReg),
    % Indirect branch to the calculated absolute address
    I3 = ?ASM:jr(Temp),

    Code = <<I1/binary, I2/binary, I3/binary>>,
    Stream1 = StreamModule:append(Stream0, Code),
    % Free all registers since this is a tail jump
    State0#state{
        stream = Stream1,
        regs = jit_regs:set_masks(
            jit_regs:unreachable(Regs0), ?AVAILABLE_REGS_MASK, 0
        )
    }.

branch_to_offset_code(_State, Offset, TargetOffset) when
    TargetOffset - Offset =< 2050, TargetOffset - Offset >= -2044
->
    % Near branch: use direct J instruction
    Rel = TargetOffset - Offset,
    ?ASM:j(Rel);
branch_to_offset_code(
    #state{regs = Regs0}, Offset, TargetOffset
) ->
    Available = jit_regs:available_regs(Regs0),
    true = Available =/= 0,
    TempReg = first_avail(Available),
    % Far branch: use auipc + jalr sequence for PC-relative addressing
    % This computes: PC + Immediate and jumps to it

    Rel = TargetOffset - Offset,
    % Split the relative offset into upper 20 bits and lower 12 bits
    % RISC-V PC-relative addressing: target = PC + (imm20 << 12) + sign_extend(imm12)
    % Since jalr's imm12 is sign-extended, if bit 11 of Rel is set,
    % we need to add 0x800 before splitting to compensate
    Hi20 = (Rel + 16#800) bsr 12,
    Lo12Unsigned = Rel band 16#FFF,
    % Convert to signed 12-bit value: if bit 11 is set, subtract 4096
    Lo12 =
        if
            Lo12Unsigned >= 16#800 -> Lo12Unsigned - 16#1000;
            true -> Lo12Unsigned
        end,

    % TempReg = PC + (Hi20 << 12)
    I1 = ?ASM:auipc(TempReg, Hi20),
    % Jump to TempReg + sign_extend(Lo12)
    I2 = ?ASM:jalr(zero, TempReg, Lo12),
    <<I1/binary, I2/binary>>.

branch_to_label_code(State, Offset, Label, {Label, LabelOffset}) ->
    CodeBlock = branch_to_offset_code(State, Offset, LabelOffset),
    {State, CodeBlock};
branch_to_label_code(
    #state{regs = Regs0, branches = Branches} = State0, Offset, Label, false
) ->
    Available = jit_regs:available_regs(Regs0),
    TempReg =
        case Available of
            0 -> t6;
            _ -> first_avail(Available)
        end,
    % RISC-V: Far branch sequence using PC-relative auipc + jalr (8 bytes)
    % When no scratch register is available, use t6 (caller-saved, safe to clobber).

    % Placeholder: auipc TempReg, 0
    % Placeholder: jalr zero, TempReg, 0
    CodeBlock = <<16#FFFFFFFF:32, 16#FFFFFFFF:32>>,
    % Add relocation entry
    BrEntry = {Offset, {far_branch, TempReg}},
    State1 = State0#state{branches = Branches#{Label => [BrEntry | maps:get(Label, Branches, [])]}},
    {State1, CodeBlock};
branch_to_label_code(#state{}, _Offset, _Label, LabelLookup) ->
    error({no_available_registers, LabelLookup}).

%%-----------------------------------------------------------------------------
%% @doc Emit an if block, i.e. emit a test of a condition and conditionally
%% execute a block.
%% @end
%% @param State current backend state
%% @param Cond condition to test
%% @param BlockFn function to emit the block that may be executed
%% @return Updated backend state
%%-----------------------------------------------------------------------------
if_block(
    #state{stream_module = StreamModule} = State0,
    {'and', CondList},
    BlockFn
) ->
    {Replacements, State1} = lists:foldl(
        fun(Cond, {AccReplacements, AccState}) ->
            Offset = StreamModule:offset(AccState#state.stream),
            {NewAccState, BranchInfo, ReplaceDelta} = if_block_cond(AccState, Cond),
            {[{Offset + ReplaceDelta, BranchInfo} | AccReplacements], NewAccState}
        end,
        {[], State0},
        CondList
    ),
    State2 = pending_exit_cond(BlockFn(pending_enter_cond(State1))),
    Stream2 = State2#state.stream,
    OffsetAfter = StreamModule:offset(Stream2),
    Stream3 = lists:foldl(
        fun({ReplacementOffset, {BranchFunc, Reg, Operand}}, AccStream) ->
            BranchOffset = OffsetAfter - ReplacementOffset,
            NewBranchInstr = apply(?ASM, BranchFunc, [Reg, Operand, BranchOffset]),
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
    {State1, {BranchFunc, Reg, Operand}, BranchInstrDelta} = if_block_cond(State0, Cond),
    State2 = pending_exit_cond(BlockFn(pending_enter_cond(State1))),
    Stream2 = State2#state.stream,
    OffsetAfter = StreamModule:offset(Stream2),
    %% Patch the conditional branch instruction to jump to the end of the block
    BranchInstrOffset = Offset + BranchInstrDelta,
    BranchOffset = OffsetAfter - BranchInstrOffset,
    NewBranchInstr = apply(?ASM, BranchFunc, [Reg, Operand, BranchOffset]),
    Stream3 = StreamModule:replace(Stream2, BranchInstrOffset, NewBranchInstr),
    MergedRegs = jit_regs:merge(
        State1#state.regs, State2#state.regs, ?AVAILABLE_REGS_MASK
    ),
    State2#state{stream = Stream3, regs = MergedRegs}.

%%-----------------------------------------------------------------------------
%% @doc Emit an if else block, i.e. emit a test of a condition and
%% conditionally execute a block or another block.
%% @end
%% @param State current backend state
%% @param Cond condition to test
%% @param BlockTrueFn function to emit the block that is executed if condition is true
%% @param BlockFalseFn function to emit the block that is executed if condition is false
%% @return Updated backend state
%%-----------------------------------------------------------------------------
if_else_block(
    #state{stream_module = StreamModule, stream = Stream0} = State0,
    Cond,
    BlockTrueFn,
    BlockFalseFn
) ->
    Offset = StreamModule:offset(Stream0),
    {State1, {BranchFunc, Reg, Operand}, BranchInstrDelta} = if_block_cond(State0, Cond),
    BranchInstrOffset = Offset + BranchInstrDelta,
    State2 = pending_exit_cond(BlockTrueFn(pending_enter_cond(State1))),
    Stream2 = State2#state.stream,
    %% Emit unconditional branch to skip the else block (will be replaced)
    ElseJumpOffset = StreamModule:offset(Stream2),
    %% Use all-1s placeholder for flash compatibility (can only flip 1->0)
    ElseJumpInstr = <<16#FFFF:16>>,
    Stream3 = StreamModule:append(Stream2, ElseJumpInstr),
    %% Else block starts here.
    OffsetAfter = StreamModule:offset(Stream3),
    %% Patch the conditional branch to jump to the else block
    ElseBranchOffset = OffsetAfter - BranchInstrOffset,
    NewBranchInstr = apply(?ASM, BranchFunc, [Reg, Operand, ElseBranchOffset]),
    Stream4 = StreamModule:replace(Stream3, BranchInstrOffset, NewBranchInstr),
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
    NewElseJumpInstr = ?ASM:j(FinalJumpOffset),
    %% Assert that replacement is 2 bytes (c.j range: -2048..2046)
    %% If this fails, the if/else blocks are too large
    2 = byte_size(NewElseJumpInstr),
    Stream6 = StreamModule:replace(Stream5, ElseJumpOffset, NewElseJumpInstr),
    MergedRegs = jit_regs:merge(
        State2#state.regs, State3#state.regs, ?AVAILABLE_REGS_MASK
    ),
    State3#state{stream = Stream6, regs = MergedRegs}.

%%-----------------------------------------------------------------------------
%% @doc Emit a conditional branch to a label, taken when Cond holds (the happy
%% path falls through) -- the fused form of
%% `if_block(Cond, fun(S) -> jump_to_label(S, Label) end)'.
%%
%% RISC-V has no flags; if_block_cond returns a compare-and-branch descriptor
%% `{BranchFunc, Reg, Operand}' whose BranchFunc is taken when Cond is *false*
%% (it skips the block). We invert BranchFunc to jump straight to the label
%% when Cond is true.
%%
%% For a *backward* label the distance is known exactly, so we always emit the
%% minimal correct form: a single B-type (±4 KB) collapses today's skip-branch
%% + far-jump (12 bytes) into 4; larger spans use an inverted-skip + jal/far
%% sequence.
%%
%% A *forward* label's distance is unknown at emit time. On a backtrackable
%% (buffered) stream we emit it optimistically at a size taken from branch_hints
%% (default 4 = a single B-type), record it, and let update_branches resolve it
%% at finalize once every label offset is known; a branch that overflows its
%% reservation is reported in overflows so jit:compile re-emits pinned larger
%% (see the backtrack loop). On a non-backtrackable stream we keep the safe
%% two-branch form. `{'and', _}' keeps if_block.
%% @end
%%-----------------------------------------------------------------------------
jump_to_label_cond(State0, {'and', _} = Cond, Label) ->
    if_block(State0, Cond, fun(BSt0) -> jump_to_label(BSt0, Label) end);
jump_to_label_cond(#state{labels = Labels} = State0, Cond, Label) ->
    case Labels of
        #{Label := LabelOffset} ->
            %% Backward: commit the label's live-ins first (ordering, and safe
            %% on the fall-through edge), then emit the exact minimal branch.
            #state{stream_module = StreamModule, regs = Regs} =
                State1 = pending_filter_label(State0, Label),
            Offset0 = StreamModule:offset(State1#state.stream),
            {State2, {BranchFunc, Reg, Operand}, BranchDelta} = if_block_cond(State1, Cond),
            BranchOffset = Offset0 + BranchDelta,
            Code = fused_branch_bytes(
                BranchFunc, Reg, Operand, LabelOffset - BranchOffset, jit_regs:available_regs(Regs)
            ),
            grow_reservation_and_replace(State2, BranchOffset, Code, 4);
        _ ->
            case backtrack_enabled(State0) of
                true -> fuse_cond_branch_forward(State0, Cond, Label);
                false -> if_block(State0, Cond, fun(BSt0) -> jump_to_label(BSt0, Label) end)
            end
    end.

%% @private
%% The compile-time backtrack loop can re-emit forward fused branches only on a
%% stream that exposes its commit horizon (see committed_offset/1); otherwise we
%% cannot recover from an under-sized optimistic reservation, so we stay safe.
backtrack_enabled(#state{stream_module = StreamModule}) ->
    erlang:function_exported(StreamModule, committed_offset, 1).

%% @private
%% Emit a forward fused branch optimistically: reserve branch_hints size (default
%% 4) of 0xFF and record the branch for finalize resolution.
fuse_cond_branch_forward(State0, Cond, Label) ->
    #state{stream_module = StreamModule, branch_counter = BId, branch_hints = Hints} =
        State1 = pending_filter_label(State0, Label),
    AssumedSize = maps:get(BId, Hints, 4),
    Offset0 = StreamModule:offset(State1#state.stream),
    {State2, {BranchFunc, Reg, Operand}, BranchDelta} = if_block_cond(State1, Cond),
    BranchOffset = Offset0 + BranchDelta,
    %% if_block_cond reserved 4 bytes; grow to the assumed size with 0xFF filler.
    Stream1 =
        case AssumedSize > 4 of
            true ->
                StreamModule:append(State2#state.stream, binary:copy(<<16#FF>>, AssumedSize - 4));
            false ->
                State2#state.stream
        end,
    Fused = {BId, BranchOffset, Label, BranchFunc, Reg, Operand, AssumedSize},
    State2#state{
        stream = Stream1,
        branch_counter = BId + 1,
        fused_branches = [Fused | State2#state.fused_branches]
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
%% one that does not is reported in overflows and left as its 0xFF placeholder.
resolve_fused_branches(_StreamModule, Stream, [], _Labels, _Avail, Overflows) ->
    {Stream, Overflows};
resolve_fused_branches(
    StreamModule,
    Stream,
    [{BId, BranchOffset, Label, BranchFunc, Reg, Operand, AssumedSize} | Rest],
    Labels,
    Avail,
    Overflows
) ->
    #{Label := LabelOffset} = Labels,
    Code = fused_branch_bytes(BranchFunc, Reg, Operand, LabelOffset - BranchOffset, Avail),
    case byte_size(Code) =< AssumedSize of
        true ->
            Padded = pad_reservation(Code, AssumedSize),
            Stream1 = StreamModule:replace(Stream, BranchOffset, Padded),
            resolve_fused_branches(StreamModule, Stream1, Rest, Labels, Avail, Overflows);
        false ->
            resolve_fused_branches(
                StreamModule, Stream, Rest, Labels, Avail, Overflows#{BId => byte_size(Code)}
            )
    end.

%% @private
%% Pad Code to Size with 4-byte nops on the fall-through side of the branch.
pad_reservation(Code, Size) when byte_size(Code) =:= Size ->
    Code;
pad_reservation(Code, Size) ->
    Nops = binary:copy(?ASM:nop(), (Size - byte_size(Code)) div 4),
    <<Code/binary, Nops/binary>>.

%% @private
%% Overwrite the reserved placeholder at BranchOffset with Code, growing the
%% reservation (0xFF filler, flash bit-clear-safe) when Code exceeds Reserved.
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
%% inverted B-type within ±4 KB, else an inverted-sense skip over a jal (±1 MB)
%% or auipc+jalr jump. Avail is the available-register mask for the far temp.
fused_branch_bytes(BranchFunc, Reg, Operand, Rel, Avail) ->
    if
        Rel >= -4096 andalso Rel =< 4094 ->
            apply(?ASM, invert_branch_func(BranchFunc), [Reg, Operand, Rel]);
        true ->
            TempReg =
                case Avail of
                    0 -> t6;
                    _ -> first_avail(Avail)
                end,
            %% The jump sits 4 bytes after the skip branch.
            Jump = fused_jump_bytes(Rel - 4, TempReg),
            Skip = apply(?ASM, BranchFunc, [Reg, Operand, 4 + byte_size(Jump)]),
            <<Skip/binary, Jump/binary>>
    end.

%% @private
%% Unconditional jump covering the relative distance JumpRel from the jump
%% instruction: jal within ±1 MB, else auipc+jalr. JumpRel is always outside
%% c.j range here (callers only use this beyond the ±4 KB B-type window), so the
%% size is a deterministic 4 (jal) or 8 (auipc+jalr).
fused_jump_bytes(JumpRel, _TempReg) when JumpRel >= -1048576, JumpRel =< 1048574 ->
    ?ASM:jal(zero, JumpRel);
fused_jump_bytes(JumpRel, TempReg) ->
    Hi20 = (JumpRel + 16#800) bsr 12,
    Lo12Unsigned = JumpRel band 16#FFF,
    Lo12 =
        if
            Lo12Unsigned >= 16#800 -> Lo12Unsigned - 16#1000;
            true -> Lo12Unsigned
        end,
    <<(?ASM:auipc(TempReg, Hi20))/binary, (?ASM:jalr(zero, TempReg, Lo12))/binary>>.

%% @private
%% Invert a RISC-V compare-and-branch so it is taken on the opposite condition.
invert_branch_func(beq) -> bne;
invert_branch_func(bne) -> beq;
invert_branch_func(blt) -> bge;
invert_branch_func(bge) -> blt;
invert_branch_func(bltu) -> bgeu;
invert_branch_func(bgeu) -> bltu.

%% Unsigned above zero: skip the block when the register is zero.
if_block_cond(
    #state{stream_module = StreamModule, stream = Stream0} = State0,
    {RegOrTuple, '(uint)>', 0}
) ->
    Reg =
        case RegOrTuple of
            {free, Reg0} -> Reg0;
            RegOrTuple -> RegOrTuple
        end,
    BranchInstr = <<16#FFFFFFFF:32/little>>,
    Stream1 = StreamModule:append(Stream0, BranchInstr),
    State1 = if_block_free_reg(RegOrTuple, State0),
    {State1#state{stream = Stream1}, {beq, Reg, zero}, 0};
%% Unsigned above: skip the block when Reg <= Val unsigned, which RISC-V says
%% as `bltu Reg, Val + 1' (Val is a bound, never the maximum word).
if_block_cond(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State0,
    {RegOrTuple, '(uint)>', Val}
) when is_integer(Val), Val > 0 ->
    Temp = first_avail(jit_regs:available_regs(Regs0)),
    Reg =
        case RegOrTuple of
            {free, Reg0} -> Reg0;
            RegOrTuple -> RegOrTuple
        end,
    OffsetBefore = StreamModule:offset(Stream0),
    State1 = mov_immediate(State0, Temp, Val + 1),
    Stream1 = State1#state.stream,
    BranchDelta = StreamModule:offset(Stream1) - OffsetBefore,
    BranchInstr = <<16#FFFFFFFF:32/little>>,
    Stream2 = StreamModule:append(Stream1, BranchInstr),
    State2 = if_block_free_reg(RegOrTuple, State1),
    Regs2 = jit_regs:set_contents(State2#state.regs, Temp, {imm, Val + 1}),
    {State2#state{stream = Stream2, regs = Regs2}, {bltu, Reg, Temp}, BranchDelta};
if_block_cond(
    #state{stream_module = StreamModule, stream = Stream0} = State0, {RegOrTuple, '<', 0}
) ->
    Reg =
        case RegOrTuple of
            {free, Reg0} -> Reg0;
            RegOrTuple -> RegOrTuple
        end,
    %% RISC-V: bge Reg, zero, offset (branch if Reg >= 0, i.e., NOT negative/NOT less than 0)
    BranchInstr = <<16#FFFFFFFF:32/little>>,
    Stream1 = StreamModule:append(Stream0, BranchInstr),
    State1 = if_block_free_reg(RegOrTuple, State0),
    State2 = State1#state{stream = Stream1},
    {State2, {bge, Reg, zero}, 0};
if_block_cond(
    #state{stream_module = StreamModule, stream = Stream0} = State0,
    {RegOrTuple, '<', Val}
) when is_integer(Val), Val >= 0, Val =< 255 ->
    Reg =
        case RegOrTuple of
            {free, Reg0} -> Reg0;
            RegOrTuple -> RegOrTuple
        end,
    % RISC-V: bge Reg, Val, offset (branch if Reg >= Val, i.e., NOT less than)
    % Load immediate into a temp register for comparison
    Temp = first_avail(jit_regs:available_regs(State0#state.regs)),
    OffsetBefore = StreamModule:offset(Stream0),
    State1 = mov_immediate(State0, Temp, Val),
    Stream1 = State1#state.stream,
    BranchDelta = StreamModule:offset(Stream1) - OffsetBefore,
    BranchInstr = <<16#FFFFFFFF:32/little>>,
    Stream2 = StreamModule:append(Stream1, BranchInstr),
    State2 = if_block_free_reg(RegOrTuple, State1),
    Regs2 = jit_regs:set_contents(State2#state.regs, Temp, {imm, Val}),
    State3 = State2#state{stream = Stream2, regs = Regs2},
    {State3, {bge, Reg, Temp}, BranchDelta};
if_block_cond(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State0,
    {RegOrTuple, '<', Val}
) when is_integer(Val) ->
    Available = jit_regs:available_regs(Regs0),
    Temp = first_avail(Available),
    Reg =
        case RegOrTuple of
            {free, Reg0} -> Reg0;
            RegOrTuple -> RegOrTuple
        end,
    % RISC-V: bge Reg, Temp, offset (branch if Reg >= Temp, i.e., NOT less than)
    OffsetBefore = StreamModule:offset(Stream0),
    State1 = mov_immediate(State0, Temp, Val),
    Stream1 = State1#state.stream,
    BranchDelta = StreamModule:offset(Stream1) - OffsetBefore,
    BranchInstr = <<16#FFFFFFFF:32/little>>,
    Stream2 = StreamModule:append(Stream1, BranchInstr),
    State2 = if_block_free_reg(RegOrTuple, State1),
    Regs2 = jit_regs:set_contents(State2#state.regs, Temp, {imm, Val}),
    State3 = State2#state{stream = Stream2, regs = Regs2},
    {State3, {bge, Reg, Temp}, BranchDelta};
if_block_cond(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State0,
    {Val, '<', RegOrTuple}
) when is_integer(Val), Val >= 0, Val =< 255 ->
    Available = jit_regs:available_regs(Regs0),
    Temp = first_avail(Available),
    Reg =
        case RegOrTuple of
            {free, Reg0} -> Reg0;
            RegOrTuple -> RegOrTuple
        end,
    % RISC-V: bge Temp, Reg, offset (branch if Val >= Reg, i.e., NOT Val < Reg)
    OffsetBefore = StreamModule:offset(Stream0),
    State1 = mov_immediate(State0, Temp, Val),
    Stream1 = State1#state.stream,
    BranchDelta = StreamModule:offset(Stream1) - OffsetBefore,
    BranchInstr = <<16#FFFFFFFF:32/little>>,
    Stream2 = StreamModule:append(Stream1, BranchInstr),
    State2 = if_block_free_reg(RegOrTuple, State1),
    Regs2 = jit_regs:set_contents(State2#state.regs, Temp, {imm, Val}),
    State3 = State2#state{stream = Stream2, regs = Regs2},
    {State3, {bge, Temp, Reg}, BranchDelta};
if_block_cond(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State0,
    {Val, '<', RegOrTuple}
) when is_integer(Val) ->
    Available = jit_regs:available_regs(Regs0),
    Temp = first_avail(Available),
    Reg =
        case RegOrTuple of
            {free, Reg0} -> Reg0;
            RegOrTuple -> RegOrTuple
        end,
    % RISC-V: bge Temp, Reg, offset (branch if Val >= Reg, i.e., NOT Val < Reg)
    OffsetBefore = StreamModule:offset(Stream0),
    State1 = mov_immediate(State0, Temp, Val),
    Stream1 = State1#state.stream,
    BranchDelta = StreamModule:offset(Stream1) - OffsetBefore,
    BranchInstr = <<16#FFFFFFFF:32/little>>,
    Stream2 = StreamModule:append(Stream1, BranchInstr),
    State2 = if_block_free_reg(RegOrTuple, State1),
    Regs2 = jit_regs:set_contents(State2#state.regs, Temp, {imm, Val}),
    State3 = State2#state{stream = Stream2, regs = Regs2},
    {State3, {bge, Temp, Reg}, BranchDelta};
% See jit:op_test_heap/4
if_block_cond(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State0,
    {{free, Reg} = RegTuple, '(uint)>=', heap_slack_limit}
) ->
    Temp = first_avail(jit_regs:available_regs(Regs0)),
    I1 = ?LOAD_WORD(Temp, ?CTX_REG, ?HEAP_SLACK_LIMIT_OFFSET),
    BranchInstr = <<16#FFFFFFFF:32/little>>,
    Stream1 = StreamModule:append(Stream0, <<I1/binary, BranchInstr/binary>>),
    State1 = State0#state{stream = Stream1, regs = jit_regs:invalidate_reg(Regs0, Temp)},
    {if_block_free_reg(RegTuple, State1), {bltu, Reg, Temp}, byte_size(I1)};
if_block_cond(
    #state{stream_module = StreamModule, stream = Stream0} = State0,
    {'(unsigned)', RegOrTuple, '<', RegB}
) when is_atom(RegB) ->
    Reg =
        case RegOrTuple of
            {free, Reg0} -> Reg0;
            RegOrTuple -> RegOrTuple
        end,
    % RISC-V: bgeu Reg, RegB, offset (branch if Reg >= RegB unsigned, i.e., NOT below)
    BranchInstr = <<16#FFFFFFFF:32/little>>,
    Stream1 = StreamModule:append(Stream0, BranchInstr),
    State1 = if_block_free_reg(RegOrTuple, State0),
    State2 = State1#state{stream = Stream1},
    {State2, {bgeu, Reg, RegB}, 0};
if_block_cond(
    #state{stream_module = StreamModule, stream = Stream0} = State0,
    {RegOrTuple, '<', RegB}
) when is_atom(RegB) ->
    Reg =
        case RegOrTuple of
            {free, Reg0} -> Reg0;
            RegOrTuple -> RegOrTuple
        end,
    % RISC-V: bge Reg, RegB, offset (branch if Reg >= RegB, i.e., NOT less than)
    BranchInstr = <<16#FFFFFFFF:32/little>>,
    Stream1 = StreamModule:append(Stream0, BranchInstr),
    State1 = if_block_free_reg(RegOrTuple, State0),
    State2 = State1#state{stream = Stream1},
    {State2, {bge, Reg, RegB}, 0};
if_block_cond(
    #state{stream_module = StreamModule, stream = Stream0} = State0, {RegOrTuple, '==', 0}
) ->
    Reg =
        case RegOrTuple of
            {free, Reg0} -> Reg0;
            RegOrTuple -> RegOrTuple
        end,
    %% RISC-V: bne Reg, zero, offset (branch if Reg != 0, i.e., NOT equal to 0)
    BranchInstr = <<16#FFFFFFFF:32/little>>,
    Stream1 = StreamModule:append(Stream0, BranchInstr),
    State1 = if_block_free_reg(RegOrTuple, State0),
    State2 = State1#state{stream = Stream1},
    {State2, {bne, Reg, zero}, 0};
if_block_cond(
    #state{stream_module = StreamModule, stream = Stream0} = State0, {RegOrTuple, '!=', 0}
) ->
    Reg =
        case RegOrTuple of
            {free, Reg0} -> Reg0;
            RegOrTuple -> RegOrTuple
        end,
    %% RISC-V: beq Reg, zero, offset (branch if Reg == 0, i.e., NOT not-equal to 0).
    %% Using the hardwired zero register avoids materializing 0 in a temporary.
    BranchInstr = <<16#FFFFFFFF:32/little>>,
    Stream1 = StreamModule:append(Stream0, BranchInstr),
    State1 = if_block_free_reg(RegOrTuple, State0),
    State2 = State1#state{stream = Stream1},
    {State2, {beq, Reg, zero}, 0};
if_block_cond(
    #state{stream_module = StreamModule, stream = Stream0} = State0,
    {RegOrTuple, '==', RegB}
) when is_atom(RegB) ->
    Reg =
        case RegOrTuple of
            {free, Reg0} -> Reg0;
            RegOrTuple -> RegOrTuple
        end,
    %% RISC-V: bne Reg, RegB, offset (branch if Reg != RegB, i.e., NOT equal)
    BranchInstr = <<16#FFFFFFFF:32/little>>,
    Stream1 = StreamModule:append(Stream0, BranchInstr),
    State1 = if_block_free_reg(RegOrTuple, State0),
    State2 = State1#state{stream = Stream1},
    {State2, {bne, Reg, RegB}, 0};
%% Delegate (int) forms to regular forms for integer-width comparison
if_block_cond(State, {'(int)', RegOrTuple, '==', 0}) ->
    if_block_cond(State, {RegOrTuple, '==', 0});
if_block_cond(State, {'(int)', RegOrTuple, '==', Val}) when is_integer(Val) ->
    if_block_cond(State, {RegOrTuple, '==', Val});
if_block_cond(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State0,
    {RegOrTuple, '!=', Val}
) when is_integer(Val) andalso Val >= 0 andalso Val =< 255 ->
    Available = jit_regs:available_regs(Regs0),
    Temp = first_avail(Available),
    Reg =
        case RegOrTuple of
            {free, Reg0} -> Reg0;
            RegOrTuple -> RegOrTuple
        end,
    %% RISC-V: Load immediate into temp, then beq Reg, Temp, offset
    OffsetBefore = StreamModule:offset(Stream0),
    State1 = mov_immediate(State0, Temp, Val),
    Stream1 = State1#state.stream,
    BranchDelta = StreamModule:offset(Stream1) - OffsetBefore,
    BranchInstr = <<16#FFFFFFFF:32/little>>,
    Stream2 = StreamModule:append(Stream1, BranchInstr),
    State2 = if_block_free_reg(RegOrTuple, State1),
    Regs2 = jit_regs:set_contents(State2#state.regs, Temp, {imm, Val}),
    State3 = State2#state{stream = Stream2, regs = Regs2},
    {State3, {beq, Reg, Temp}, BranchDelta};
if_block_cond(
    #state{stream_module = StreamModule, stream = Stream0} = State0,
    {RegOrTuple, '!=', Val}
) when ?IS_GPR(Val) ->
    Reg =
        case RegOrTuple of
            {free, Reg0} -> Reg0;
            RegOrTuple -> RegOrTuple
        end,
    %% RISC-V: beq Reg, Val, offset (branch if Reg == Val, i.e., NOT not-equal)
    BranchInstr = <<16#FFFFFFFF:32/little>>,
    Stream1 = StreamModule:append(Stream0, BranchInstr),
    State1 = if_block_free_reg(RegOrTuple, State0),
    State2 = State1#state{stream = Stream1},
    {State2, {beq, Reg, Val}, 0};
if_block_cond(State, {'(int)', RegOrTuple, '!=', Val}) when
    is_integer(Val) orelse ?IS_GPR(Val)
->
    if_block_cond(State, {RegOrTuple, '!=', Val});
if_block_cond(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State0,
    {RegOrTuple, '==', Val}
) when is_integer(Val) andalso Val >= 0 andalso Val =< 255 ->
    Avail = jit_regs:available_regs(Regs0),
    Temp = first_avail(Avail),
    Reg =
        case RegOrTuple of
            {free, Reg0} -> Reg0;
            RegOrTuple -> RegOrTuple
        end,
    %% RISC-V: Load immediate into temp, then bne Reg, Temp, offset
    OffsetBefore = StreamModule:offset(Stream0),
    State1 = mov_immediate(State0, Temp, Val),
    Stream1 = State1#state.stream,
    BranchDelta = StreamModule:offset(Stream1) - OffsetBefore,
    BranchInstr = <<16#FFFFFFFF:32/little>>,
    Stream2 = StreamModule:append(Stream1, BranchInstr),
    State2 = if_block_free_reg(RegOrTuple, State1),
    Regs2 = jit_regs:set_contents(State2#state.regs, Temp, {imm, Val}),
    State3 = State2#state{stream = Stream2, regs = Regs2},
    {State3, {bne, Reg, Temp}, BranchDelta};
if_block_cond(
    #state{stream_module = StreamModule, stream = Stream0} = State0,
    {{free, RegA}, '==', {free, RegB}}
) ->
    %% RISC-V: bne RegA, RegB, offset (branch if RegA != RegB, i.e., NOT equal)
    BranchInstr = <<16#FFFFFFFF:32/little>>,
    Stream1 = StreamModule:append(Stream0, BranchInstr),
    State1 = State0#state{stream = Stream1},
    State2 = if_block_free_reg({free, RegA}, State1),
    State3 = if_block_free_reg({free, RegB}, State2),
    {State3, {bne, RegA, RegB}, 0};
if_block_cond(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State0,
    {RegOrTuple, '==', Val}
) when is_integer(Val) ->
    Avail = jit_regs:available_regs(Regs0),
    Temp = first_avail(Avail),
    Reg =
        case RegOrTuple of
            {free, Reg0} -> Reg0;
            RegOrTuple -> RegOrTuple
        end,
    OffsetBefore = StreamModule:offset(Stream0),
    State1 = mov_immediate(State0, Temp, Val),
    Stream1 = State1#state.stream,
    BranchDelta = StreamModule:offset(Stream1) - OffsetBefore,
    %% RISC-V: bne Reg, Temp, offset (branch if Reg != Temp, i.e., NOT equal)
    BranchInstr = <<16#FFFFFFFF:32/little>>,
    Stream2 = StreamModule:append(Stream1, BranchInstr),
    State2 = if_block_free_reg(RegOrTuple, State1),
    Regs2 = jit_regs:set_contents(State2#state.regs, Temp, {imm, Val}),
    State3 = State2#state{stream = Stream2, regs = Regs2},
    {State3, {bne, Reg, Temp}, BranchDelta};
if_block_cond(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State0,
    {RegOrTuple, '!=', Val}
) when is_integer(Val) ->
    Avail = jit_regs:available_regs(Regs0),
    Temp = first_avail(Avail),
    Reg =
        case RegOrTuple of
            {free, Reg0} -> Reg0;
            RegOrTuple -> RegOrTuple
        end,
    OffsetBefore = StreamModule:offset(Stream0),
    State1 = mov_immediate(State0, Temp, Val),
    Stream1 = State1#state.stream,
    BranchDelta = StreamModule:offset(Stream1) - OffsetBefore,
    %% RISC-V: beq Reg, Temp, offset (branch if Reg == Temp, i.e., NOT not-equal)
    BranchInstr = <<16#FFFFFFFF:32/little>>,
    Stream2 = StreamModule:append(Stream1, BranchInstr),
    State2 = if_block_free_reg(RegOrTuple, State1),
    Regs2 = jit_regs:set_contents(State2#state.regs, Temp, {imm, Val}),
    State3 = State2#state{stream = Stream2, regs = Regs2},
    {State3, {beq, Reg, Temp}, BranchDelta};
if_block_cond(
    #state{
        stream_module = StreamModule,
        stream = Stream0,
        regs = Regs0
    } = State0,
    {'(bool)', RegOrTuple, '==', false}
) ->
    Avail = jit_regs:available_regs(Regs0),
    Temp = first_avail(Avail),
    Reg =
        case RegOrTuple of
            {free, Reg0} -> Reg0;
            RegOrTuple -> RegOrTuple
        end,
    %% RISC-V: Test bit 0 by shifting to MSB, then branch if negative (bit was 1, NOT false)
    I1 = ?ASM:slli(Temp, Reg, ?BOOL_SHIFT),
    Stream1 = StreamModule:append(Stream0, I1),
    BranchInstr = <<16#FFFFFFFF:32/little>>,
    Stream2 = StreamModule:append(Stream1, BranchInstr),
    State1 = if_block_free_reg(RegOrTuple, State0),
    Regs1 = jit_regs:invalidate_reg(State1#state.regs, Temp),
    State2 = State1#state{stream = Stream2, regs = Regs1},
    {State2, {blt, Temp, zero}, byte_size(I1)};
if_block_cond(
    #state{
        stream_module = StreamModule,
        stream = Stream0,
        regs = Regs0
    } = State0,
    {'(bool)', RegOrTuple, '!=', false}
) ->
    Avail = jit_regs:available_regs(Regs0),
    Temp = first_avail(Avail),
    Reg =
        case RegOrTuple of
            {free, Reg0} -> Reg0;
            RegOrTuple -> RegOrTuple
        end,
    %% RISC-V: Test bit 0 by shifting to MSB, then branch if non-negative (bit was 0, NOT true)
    I1 = ?ASM:slli(Temp, Reg, ?BOOL_SHIFT),
    Stream1 = StreamModule:append(Stream0, I1),
    BranchInstr = <<16#FFFFFFFF:32/little>>,
    Stream2 = StreamModule:append(Stream1, BranchInstr),
    State1 = if_block_free_reg(RegOrTuple, State0),
    Regs1 = jit_regs:invalidate_reg(State1#state.regs, Temp),
    State2 = State1#state{stream = Stream2, regs = Regs1},
    {State2, {bge, Temp, zero}, byte_size(I1)};
if_block_cond(
    #state{
        stream_module = StreamModule,
        stream = Stream0,
        regs = Regs0
    } = State0,
    {RegOrTuple, '&', Val, '!=', 0}
) ->
    Avail = jit_regs:available_regs(Regs0),
    Temp = first_avail(Avail),
    Reg =
        case RegOrTuple of
            {free, Reg0} -> Reg0;
            RegOrTuple -> RegOrTuple
        end,
    %% RISC-V: Test bits using ANDI or li+and
    TestCode =
        if
            Val >= -2048 andalso Val =< 2047 ->
                %% Can use ANDI instruction directly
                ?ASM:andi(Temp, Reg, Val);
            true ->
                %% Need to load immediate into temp register first
                TestCode0 = ?ASM:li(Temp, Val),
                TestCode1 = ?ASM:and_(Temp, Reg, Temp),
                <<TestCode0/binary, TestCode1/binary>>
        end,
    OffsetBefore = StreamModule:offset(Stream0),
    Stream1 = StreamModule:append(Stream0, TestCode),
    BranchDelta = StreamModule:offset(Stream1) - OffsetBefore,
    %% Branch if result is zero (no bits set, NOT != 0)
    BranchInstr = <<16#FFFFFFFF:32/little>>,
    Stream2 = StreamModule:append(Stream1, BranchInstr),
    State1 = if_block_free_reg(RegOrTuple, State0),
    Regs1 = jit_regs:invalidate_reg(State1#state.regs, Temp),
    State2 = State1#state{stream = Stream2, regs = Regs1},
    {State2, {beq, Temp, zero}, BranchDelta};
if_block_cond(
    #state{
        stream_module = StreamModule,
        stream = Stream0,
        regs = Regs0
    } = State0,
    {Reg, '&', 16#F, '!=', 16#F}
) when ?IS_GPR(Reg) ->
    Avail = jit_regs:available_regs(Regs0),
    Temp = first_avail(Avail),
    %% RISC-V: Special case Reg & ?TERM_IMMED_TAG_MASK != ?TERM_INTEGER_TAG
    I1 = ?ASM:not_(Temp, Reg),
    I2 = ?ASM:slli(Temp, Temp, ?WORD_SIZE_BYTES * 8 - 4),
    Stream1 = StreamModule:append(Stream0, <<I1/binary, I2/binary>>),
    BranchInstr = <<16#FFFFFFFF:32/little>>,
    Stream2 = StreamModule:append(Stream1, BranchInstr),
    Regs1 = jit_regs:invalidate_reg(State0#state.regs, Temp),
    State1 = State0#state{stream = Stream2, regs = Regs1},
    {State1, {beq, Temp, zero}, byte_size(I1) + byte_size(I2)};
if_block_cond(
    #state{
        stream_module = StreamModule,
        stream = Stream0
    } = State0,
    {{free, Reg} = RegTuple, '&', 16#F, '!=', 16#F}
) when ?IS_GPR(Reg) ->
    %% RISC-V: Special case Reg & ?TERM_IMMED_TAG_MASK != ?TERM_INTEGER_TAG
    I1 = ?ASM:not_(Reg, Reg),
    I2 = ?ASM:slli(Reg, Reg, ?WORD_SIZE_BYTES * 8 - 4),
    Stream1 = StreamModule:append(Stream0, <<I1/binary, I2/binary>>),
    BranchInstr = <<16#FFFFFFFF:32/little>>,
    Stream2 = StreamModule:append(Stream1, BranchInstr),
    Regs1 = jit_regs:invalidate_reg(State0#state.regs, Reg),
    State1 = State0#state{stream = Stream2, regs = Regs1},
    State2 = if_block_free_reg(RegTuple, State1),
    {State2, {beq, Reg, zero}, byte_size(I1) + byte_size(I2)};
if_block_cond(
    #state{
        stream_module = StreamModule,
        stream = Stream0,
        regs = Regs0
    } = State0,
    {Reg, '&', Mask, '!=', Val}
) when ?IS_GPR(Reg) ->
    Avail = jit_regs:available_regs(Regs0),
    Temp = first_avail(Avail),
    TempBit = reg_bit(Temp),
    %% RISC-V: AND with mask, then compare with value
    OffsetBefore = StreamModule:offset(Stream0),
    I1 = ?ASM:mv(Temp, Reg),
    Stream1 = StreamModule:append(Stream0, I1),
    State1 = State0#state{
        stream = Stream1,
        regs = jit_regs:alloc_reg(Regs0, TempBit)
    },
    {State2, Temp} = and_(State1, {free, Temp}, Mask),
    Stream2 = State2#state.stream,
    Regs2 = State2#state.regs,
    Avail2 = jit_regs:available_regs(Regs2),
    %% Compare Temp with Val and branch if equal (NOT != Val)
    case Val of
        0 ->
            %% Optimize comparison with zero
            BranchDelta = StreamModule:offset(Stream2) - OffsetBefore,
            BranchInstr = <<16#FFFFFFFF:32/little>>,
            Stream3 = StreamModule:append(Stream2, BranchInstr),
            State3 = State2#state{
                stream = Stream3,
                regs = jit_regs:free_reg(Regs2, TempBit)
            },
            {State3, {beq, Temp, zero}, BranchDelta};
        _ when ?IS_GPR(Val) ->
            %% Val is a register
            BranchDelta = StreamModule:offset(Stream2) - OffsetBefore,
            BranchInstr = <<16#FFFFFFFF:32/little>>,
            Stream3 = StreamModule:append(Stream2, BranchInstr),
            State3 = State2#state{
                stream = Stream3,
                regs = jit_regs:free_reg(Regs2, TempBit)
            },
            {State3, {beq, Temp, Val}, BranchDelta};
        _ ->
            %% Val is an immediate - need second temp register
            %% Reuse the mask register for the comparison value
            MaskReg = first_avail(Avail2),
            MaskRegBit = reg_bit(MaskReg),
            State3 = mov_immediate(
                State2#state{
                    regs = jit_regs:alloc_reg(Regs2, MaskRegBit)
                },
                MaskReg,
                Val
            ),
            Stream3 = State3#state.stream,
            Regs3 = State3#state.regs,
            BranchDelta = StreamModule:offset(Stream3) - OffsetBefore,
            BranchInstr = <<16#FFFFFFFF:32/little>>,
            Stream4 = StreamModule:append(Stream3, BranchInstr),
            Regs4 = jit_regs:invalidate_reg(Regs3, MaskReg),
            ReleaseBits = TempBit bor MaskRegBit,
            State4 = State3#state{
                stream = Stream4,
                regs = jit_regs:free_reg(Regs4, ReleaseBits)
            },
            {State4, {beq, Temp, MaskReg}, BranchDelta}
    end;
if_block_cond(
    #state{
        stream_module = StreamModule,
        stream = Stream0,
        regs = Regs0
    } = State0,
    {{free, Reg} = RegTuple, '&', Mask, '!=', Val}
) when ?IS_GPR(Reg) ->
    AvailRegs = jit_regs:available_regs(Regs0),
    %% RISC-V: AND with mask, then compare with value
    OffsetBefore = StreamModule:offset(Stream0),
    {State1, Reg} = and_(State0, RegTuple, Mask),
    Stream1 = State1#state.stream,
    %% Compare Reg with Val and branch if equal (NOT != Val)
    case Val of
        0 ->
            %% Optimize comparison with zero
            BranchDelta = StreamModule:offset(Stream1) - OffsetBefore,
            BranchInstr = <<16#FFFFFFFF:32/little>>,
            Stream2 = StreamModule:append(Stream1, BranchInstr),
            State2 = State1#state{stream = Stream2},
            State3 = if_block_free_reg(RegTuple, State2),
            {State3, {beq, Reg, zero}, BranchDelta};
        _ when ?IS_GPR(Val) ->
            %% Val is a register
            BranchDelta = StreamModule:offset(Stream1) - OffsetBefore,
            BranchInstr = <<16#FFFFFFFF:32/little>>,
            Stream2 = StreamModule:append(Stream1, BranchInstr),
            State2 = State1#state{stream = Stream2},
            State3 = if_block_free_reg(RegTuple, State2),
            {State3, {beq, Reg, Val}, BranchDelta};
        _ ->
            %% Val is an immediate - need temp register
            %% Reuse the mask register for the comparison value
            Regs1 = State1#state.regs,
            Avail1 = jit_regs:available_regs(Regs1),
            MaskReg = first_avail(Avail1),
            MaskRegBit = reg_bit(MaskReg),
            State2 = mov_immediate(
                State1#state{
                    regs = jit_regs:alloc_reg(Regs1, MaskRegBit)
                },
                MaskReg,
                Val
            ),
            Stream2 = State2#state.stream,
            Regs2 = State2#state.regs,
            Used2 = jit_regs:used_regs(Regs2),
            BranchDelta = StreamModule:offset(Stream2) - OffsetBefore,
            BranchInstr = <<16#FFFFFFFF:32/little>>,
            Stream3 = StreamModule:append(Stream2, BranchInstr),
            Regs3 = jit_regs:invalidate_reg(Regs2, MaskReg),
            State3 = State2#state{
                stream = Stream3,
                regs = jit_regs:set_masks(
                    Regs3, AvailRegs, Used2 band (bnot MaskRegBit)
                )
            },
            State4 = if_block_free_reg(RegTuple, State3),
            {State4, {beq, Reg, MaskReg}, BranchDelta}
    end.

if_block_free_reg({free, Reg}, #state{regs = Regs0} = State0) ->
    Bit = reg_bit(Reg),
    State0#state{regs = jit_regs:free_reg(Regs0, Bit)};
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
shift_right(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State, {free, Reg}, Shift
) when
    ?IS_GPR(Reg) andalso is_integer(Shift)
->
    I = ?ASM:srli(Reg, Reg, Shift),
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
    ResultBit = reg_bit(ResultReg),
    I = ?ASM:srli(ResultReg, Reg, Shift),
    Stream1 = StreamModule:append(Stream0, I),
    Regs1 = jit_regs:invalidate_reg(Regs0, ResultReg),
    {
        State#state{
            stream = Stream1,
            regs = jit_regs:alloc_reg(Regs1, ResultBit)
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
    I = ?ASM:slli(Reg, Reg, Shift),
    Stream1 = StreamModule:append(Stream0, I),
    Regs1 = jit_regs:invalidate_reg(Regs0, Reg),
    State#state{stream = Stream1, regs = Regs1}.

shift_right_arith(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State, {free, Reg}, Shift
) when
    ?IS_GPR(Reg) andalso is_integer(Shift)
->
    I = ?ASM:srai(Reg, Reg, Shift),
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
    ResultBit = reg_bit(ResultReg),
    I = ?ASM:srai(ResultReg, Reg, Shift),
    Stream1 = StreamModule:append(Stream0, I),
    Regs1 = jit_regs:invalidate_reg(Regs0, ResultReg),
    {
        State#state{
            stream = Stream1,
            regs = jit_regs:alloc_reg(Regs1, ResultBit)
        },
        ResultReg
    }.

%%-----------------------------------------------------------------------------
%% @doc Emit a call to a function pointer with arguments. This function converts
%% arguments and passes them following the backend ABI convention.
%% @end
%% @param State current backend state
%% @param FuncPtrTuple either {free, Reg} or {primitive, PrimitiveIndex}
%% @param Args arguments to pass to the function
%% @return Updated backend state and return register
%%-----------------------------------------------------------------------------
%% Write ctx->e back from its pinned register: the callee — and any GC it
%% triggers — must see a coherent stack. There are no inline heap operations
%% on RISC-V, so hp needs no pinning and no write-back.
emit_e_writeback(#state{stream_module = StreamModule, stream = Stream0} = State) ->
    {YBase, YOff} = ?Y_REGS,
    Stream1 = StreamModule:append(Stream0, ?STORE_WORD(YBase, ?E_REG, YOff)),
    State#state{stream = Stream1}.

call_func_ptr(StateP, FuncPtrTuple, Args) ->
    %% The callee reads ctx->x: any pending x store must stay. ctx/jit_state
    %% args are NOT filtered here: BIFs and computed function pointers take
    %% ctx explicitly (set_registers_args materializes it from s1);
    %% primitive calls are filtered in call_primitive/call_primitive_last.
    call_func_ptr0(pending_clear_all(StateP), FuncPtrTuple, Args, false).

call_func_ptr0(
    #state{
        stream_module = StreamModule,
        stream = Stream0,
        regs = Regs0
    } = State0,
    FuncPtrTuple,
    Args,
    Pure
) ->
    AvailableRegs0Mask = jit_regs:available_regs(Regs0),
    UsedRegs0Mask = jit_regs:used_regs(Regs0),
    FreeRegs = lists:flatmap(
        fun
            ({free, {ptr, Reg}}) -> [Reg];
            ({free, Reg}) when is_atom(Reg) -> [Reg];
            (_) -> []
        end,
        [FuncPtrTuple | Args]
    ),
    FreeMask = regs_to_mask(FreeRegs),
    UsedRegs1Mask = UsedRegs0Mask band (bnot FreeMask),
    %% ctx (s1), jit_state (s2), the table (s3) and e (s4) are callee-saved:
    %% the callee preserves them, so only ra and live scratch regs need
    %% saving around the call.
    SavedRegs = [?RA_REG | mask_to_list(UsedRegs1Mask)],

    % Calculate available registers
    FreeGPMask = FreeMask band ?AVAILABLE_REGS_MASK,
    AvailableRegs1Mask = FreeGPMask bor AvailableRegs0Mask,

    % Calculate stack space: round up to 16-byte boundary for RISC-V ABI
    NumRegs = length(SavedRegs),
    StackBytes = NumRegs * ?WORD_SIZE_BYTES,
    AlignedStackBytes = ((StackBytes + 15) div 16) * 16,

    Stream1 = push_registers(SavedRegs, AlignedStackBytes, StreamModule, Stream0),

    % Set up arguments following RISC-V calling convention
    % Arguments are passed in a0-a7 (up to 8 register arguments)
    Args1 = lists:map(
        fun(Arg) ->
            case Arg of
                offset -> StreamModule:offset(Stream1);
                _ -> Arg
            end
        end,
        Args
    ),

    RegArgs0 = Args1,
    RegArgsRegs = lists:flatmap(fun arg_to_reg_list/1, RegArgs0),
    RegArgsRegsMask = regs_to_mask(RegArgsRegs),

    % We pushed registers to stack, so we can use these registers we saved
    % and the currently available registers
    SetArgsMask = (UsedRegs1Mask band (bnot RegArgsRegsMask)) bor AvailableRegs0Mask,
    State1 = State0#state{
        stream = Stream1,
        regs = jit_regs:set_masks(
            Regs0, SetArgsMask, ?AVAILABLE_REGS_MASK band (bnot SetArgsMask)
        )
    },

    ParameterRegs = parameter_regs(RegArgs0),
    ParamMask = regs_to_mask(ParameterRegs),
    {Stream3, SetArgsAvailMask, FuncPtrReg, RegArgs} =
        case FuncPtrTuple of
            {free, FuncPtrReg0} ->
                FuncPtrReg0Bit = reg_bit(FuncPtrReg0),
                % If FuncPtrReg is in parameter regs, we must swap it with a free reg.
                case ParamMask band FuncPtrReg0Bit =/= 0 of
                    true ->
                        AvailNotParam = SetArgsMask band (bnot ParamMask),
                        case AvailNotParam of
                            0 ->
                                % Swap with a reg used in RegArgs0
                                % that is not in ParameterRegs
                                NewArgReg = first_avail(SetArgsMask),
                                FuncPtrReg1 = first_avail(RegArgsRegsMask band (bnot ParamMask)),
                                FuncPtrReg1Bit = reg_bit(FuncPtrReg1),
                                MovInstr1 = ?ASM:mv(NewArgReg, FuncPtrReg1),
                                MovInstr2 = ?ASM:mv(FuncPtrReg1, FuncPtrReg0),
                                SetArgsAvailMask1 =
                                    (SetArgsMask band (bnot FuncPtrReg1Bit)) bor FuncPtrReg0Bit,
                                RegArgs1 = replace_reg(RegArgs0, FuncPtrReg1, NewArgReg),
                                {
                                    StreamModule:append(
                                        State1#state.stream, <<MovInstr1/binary, MovInstr2/binary>>
                                    ),
                                    SetArgsAvailMask1,
                                    FuncPtrReg1,
                                    RegArgs1
                                };
                            _ ->
                                FuncPtrReg1 = first_avail(AvailNotParam),
                                FuncPtrReg1Bit = reg_bit(FuncPtrReg1),
                                MovInstr = ?ASM:mv(FuncPtrReg1, FuncPtrReg0),
                                SetArgsAvailMask1 =
                                    (SetArgsMask band (bnot FuncPtrReg1Bit)) bor FuncPtrReg0Bit,
                                {
                                    StreamModule:append(State1#state.stream, MovInstr),
                                    SetArgsAvailMask1,
                                    FuncPtrReg1,
                                    RegArgs0
                                }
                        end;
                    false ->
                        SetArgsAvailMask1 = SetArgsMask band (bnot FuncPtrReg0Bit),
                        {State1#state.stream, SetArgsAvailMask1, FuncPtrReg0, RegArgs0}
                end;
            {primitive, Primitive} ->
                FuncPtrReg0 = first_avail(SetArgsMask band (bnot ParamMask)),
                FuncPtrReg0Bit = reg_bit(FuncPtrReg0),
                SetArgsAvailMask1 = SetArgsMask band (bnot FuncPtrReg0Bit),
                PrepCall = load_primitive_ptr(Primitive, FuncPtrReg0),
                Stream2 = StreamModule:append(State1#state.stream, PrepCall),
                {Stream2, SetArgsAvailMask1, FuncPtrReg0, RegArgs0}
        end,

    State3 = State1#state{
        stream = Stream3,
        regs = jit_regs:set_masks(
            State1#state.regs,
            SetArgsAvailMask,
            ?AVAILABLE_REGS_MASK band (bnot SetArgsAvailMask)
        )
    },

    StackOffset = AlignedStackBytes,
    State4 = set_registers_args(State3, RegArgs, ParameterRegs, StackOffset),

    % Call the function pointer (using JALR for call with return)
    %% `Pure' is true for primitives listed in jit_prim_pure.hrl (no writeback,
    %% no reload), `no_reload' for one that may return another Context -- the
    %% caller reloads e itself on the path where this Context is still ours --
    %% and false otherwise.
    State4b =
        case Pure of
            true -> State4;
            _ -> emit_e_writeback(State4)
        end,
    Stream4b = State4b#state.stream,
    Call = ?ASM:jalr(ra, FuncPtrReg, 0),
    Stream5 = StreamModule:append(Stream4b, Call),

    % For result, we need a free register (including FuncPtrReg).
    % If none are available (all registers were pushed to the stack),
    % we write the result to the stack position of FuncPtrReg
    {Stream6, UsedRegs2Mask, ResultReg} =
        case {length(SavedRegs), FuncPtrTuple} of
            {N, {free, ResultFPReg0}} when N >= 7 ->
                % Registers exhausted: use FuncPtrReg which is free after the call
                RegIndex = index_of(ResultFPReg0, SavedRegs),
                case RegIndex >= 0 of
                    true ->
                        StoreResultStackOffset = RegIndex * ?WORD_SIZE_BYTES,
                        StoreResult = ?STORE_WORD(sp, a0, StoreResultStackOffset),
                        {
                            StreamModule:append(Stream5, StoreResult),
                            UsedRegs1Mask bor reg_bit(ResultFPReg0),
                            ResultFPReg0
                        };
                    false ->
                        MoveResult = ?ASM:mv(ResultFPReg0, a0),
                        {
                            StreamModule:append(Stream5, MoveResult),
                            UsedRegs1Mask bor reg_bit(ResultFPReg0),
                            ResultFPReg0
                        }
                end;
            {_, {free, ResultFPReg1}} ->
                % FuncPtrReg is free after the call, use it for result
                MoveResult = ?ASM:mv(ResultFPReg1, a0),
                {
                    StreamModule:append(Stream5, MoveResult),
                    UsedRegs1Mask bor reg_bit(ResultFPReg1),
                    ResultFPReg1
                };
            _ ->
                ResultReg0 = first_avail(AvailableRegs1Mask),
                MoveResult = ?ASM:mv(ResultReg0, a0),
                {
                    StreamModule:append(Stream5, MoveResult),
                    UsedRegs1Mask bor reg_bit(ResultReg0),
                    ResultReg0
                }
        end,

    Stream7 = pop_registers(SavedRegs, AlignedStackBytes, StreamModule, Stream6),
    Stream8 =
        case Pure of
            false ->
                {YBase2, YOff2} = ?Y_REGS,
                StreamModule:append(Stream7, ?LOAD_WORD(?E_REG, YBase2, YOff2));
            _ ->
                Stream7
        end,

    ResultRegBit = reg_bit(ResultReg),
    AvailableRegs3Mask = (AvailableRegs1Mask band (bnot ResultRegBit)) band ?AVAILABLE_REGS_MASK,
    Regs1 = jit_regs:invalidate_all(State0#state.regs),
    {
        State4#state{
            stream = Stream8,
            regs = jit_regs:set_masks(Regs1, AvailableRegs3Mask, UsedRegs2Mask)
        },
        ResultReg
    }.

arg_to_reg_list({free, {ptr, Reg}}) -> [Reg];
arg_to_reg_list({free, Reg}) when is_atom(Reg) -> [Reg];
arg_to_reg_list(Reg) when is_atom(Reg) -> [Reg];
arg_to_reg_list(_) -> [].

index_of(Item, List) -> index_of(Item, List, 0).

index_of(_, [], _) -> -1;
index_of(Item, [Item | _], Index) -> Index;
index_of(Item, [_ | Rest], Index) -> index_of(Item, Rest, Index + 1).

push_registers(SavedRegs, AlignedStackBytes, StreamModule, Stream0) when length(SavedRegs) > 0 ->
    % RISC-V: addi sp, sp, -AlignedStackBytes then store reg for each reg
    StackAdjust = ?ASM:addi(sp, sp, -AlignedStackBytes),
    Stream1 = StreamModule:append(Stream0, StackAdjust),
    {Stream2, _} = lists:foldl(
        fun(Reg, {StreamAcc, Offset}) ->
            Store = ?STORE_WORD(sp, Reg, Offset),
            {StreamModule:append(StreamAcc, Store), Offset + ?WORD_SIZE_BYTES}
        end,
        {Stream1, 0},
        SavedRegs
    ),
    Stream2;
push_registers([], _AlignedStackBytes, _StreamModule, Stream0) ->
    Stream0.

pop_registers(SavedRegs, AlignedStackBytes, StreamModule, Stream0) when length(SavedRegs) > 0 ->
    % RISC-V: load reg, offset(sp) for each reg then addi sp, sp, AlignedStackBytes
    {Stream1, _} = lists:foldl(
        fun(Reg, {StreamAcc, Offset}) ->
            Load = ?LOAD_WORD(Reg, sp, Offset),
            {StreamModule:append(StreamAcc, Load), Offset + ?WORD_SIZE_BYTES}
        end,
        {Stream0, 0},
        SavedRegs
    ),
    StackAdjust = ?ASM:addi(sp, sp, AlignedStackBytes),
    StreamModule:append(Stream1, StackAdjust);
pop_registers([], _AlignedStackBytes, _StreamModule, Stream0) ->
    Stream0.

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
    ParamMask = regs_to_mask(ParamRegs),
    ArgsMask = regs_to_mask(ArgsRegs),
    AvailableScratchMask =
        ?AVAILABLE_REGS_MASK band (bnot (ParamMask bor ArgsMask bor UsedRegsMask)),
    AvailableScratchGP = mask_to_list(AvailableScratchMask),
    State1 = set_registers_args0(
        State0, Args, ArgsRegs, ParamRegs, AvailableScratchGP, StackOffset
    ),
    Stream1 = State1#state.stream,
    NewUsedMask = lists:foldl(
        fun
            ({free, {ptr, Reg}}, AccUsed) -> AccUsed band (bnot reg_bit(Reg));
            ({free, Reg}, AccUsed) when is_atom(Reg) -> AccUsed band (bnot reg_bit(Reg));
            (_, AccUsed) -> AccUsed
        end,
        UsedRegsMask,
        Args
    ),
    State1#state{
        stream = Stream1,
        regs = jit_regs:set_masks(
            State1#state.regs,
            ?AVAILABLE_REGS_MASK band (bnot (ParamMask bor NewUsedMask)),
            ParamMask bor NewUsedMask
        )
    }.

parameter_regs(Args) ->
    parameter_regs0(Args, ?PARAMETER_REGS, []).

parameter_regs0([], _, Acc) ->
    lists:reverse(Acc);
parameter_regs0([{avm_int64_t, _} | T], Regs, Acc) ->
    parameter_regs0_avm_int64_t(T, Regs, Acc);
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
% Handle 64-bit arguments via backend-specific callback
set_registers_args0(
    State,
    [{avm_int64_t, Value} | ArgsT],
    ArgsRegs,
    ParamRegs,
    AvailGP,
    StackOffset
) when is_integer(Value) ->
    handle_avm_int64_t(State, Value, ArgsT, ArgsRegs, ParamRegs, AvailGP, StackOffset);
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
            I = ?ASM:mv(Avail, ParamReg),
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
    I = ?ASM:mv(ParamReg, ?JITSTATE_REG),
    Stream1 = StreamModule:append(Stream0, I),
    State#state{stream = Stream1};
set_registers_args1(
    #state{stream_module = StreamModule, stream = Stream0} = State,
    ctx,
    ParamReg,
    _StackOffset
) ->
    I = ?ASM:mv(ParamReg, ?CTX_REG),
    Stream1 = StreamModule:append(Stream0, I),
    State#state{stream = Stream1};
set_registers_args1(
    #state{stream_module = StreamModule, stream = Stream0} = State,
    {x_reg, extra},
    Reg,
    _StackOffset
) ->
    {BaseReg, Off} = ?X_REG(?MAX_REG),
    I = ?LOAD_WORD(Reg, BaseReg, Off),
    Stream1 = StreamModule:append(Stream0, I),
    State#state{stream = Stream1};
set_registers_args1(
    #state{stream_module = StreamModule, stream = Stream0} = State, {x_reg, X}, Reg, _StackOffset
) ->
    {XReg, X_REGOffset} = ?X_REG(X),
    I = ?LOAD_WORD(Reg, XReg, X_REGOffset),
    Stream1 = StreamModule:append(Stream0, I),
    State#state{stream = Stream1};
set_registers_args1(
    #state{stream_module = StreamModule, stream = Stream0} = State, {ptr, Source}, Reg, _StackOffset
) ->
    I = ?LOAD_WORD(Reg, Source, 0),
    Stream1 = StreamModule:append(Stream0, I),
    State#state{stream = Stream1};
set_registers_args1(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State,
    {y_reg, X},
    Reg,
    _StackOffset
) ->
    AvailRegs = jit_regs:available_regs(Regs0),
    Code = ldr_y_reg(Reg, X, AvailRegs),
    Stream1 = StreamModule:append(Stream0, Code),
    State#state{stream = Stream1};
set_registers_args1(
    #state{stream_module = StreamModule, stream = Stream0} = State, ArgReg, Reg, _StackOffset
) when
    ?IS_GPR(ArgReg)
->
    I = ?ASM:mv(Reg, ArgReg),
    Stream1 = StreamModule:append(Stream0, I),
    State#state{stream = Stream1};
set_registers_args1(State, Value, Reg, _StackOffset) when ?IS_SIGNED_OR_UNSIGNED_WORD(Value) ->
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
move_to_vm_register(#state{regs = Regs0} = State0, Src, Dest) ->
    %% Pending-store bookkeeping (jit_backend_pending_impl.hrl): an x-register
    %% source may be re-read from memory by the emit below, so its pending
    %% store must persist; a direct native-register store to an x slot
    %% supersedes a same-depth pending store to the same slot. Immediate and
    %% vm-register sources recurse through move_to_vm_register (a nested
    %% native-register store), which does its own bookkeeping.
    StateA =
        case Src of
            {x_reg, SrcX} when is_integer(SrcX) -> pending_clear_x(State0, SrcX);
            _ -> State0
        end,
    DirectStore =
        case {Src, Dest} of
            {Reg0, {x_reg, DestX0}} when is_atom(Reg0), is_integer(DestX0) -> {true, DestX0};
            _ -> false
        end,
    State =
        case DirectStore of
            {true, DestX1} -> pending_elide_prev(StateA, DestX1);
            false -> StateA
        end,
    VmLoc = jit_regs:vm_dest_to_contents(Dest, ?MAX_REG),
    Regs1 =
        case VmLoc of
            unknown -> Regs0;
            _ -> jit_regs:invalidate_vm_loc(Regs0, VmLoc)
        end,
    State1 = move_to_vm_register_emit(State#state{regs = Regs1}, Src, Dest),
    State2 =
        case DirectStore of
            {true, DestX2} ->
                {BaseReg, Off} = ?X_REG(DestX2),
                Width = byte_size(?STORE_WORD(BaseReg, Src, Off)),
                StartOffset = (State1#state.stream_module):offset(State1#state.stream) - Width,
                pending_note_store(State1, DestX2, StartOffset);
            false ->
                State1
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
    {BaseReg, Off} = ?X_REG(?MAX_REG),
    I1 = ?STORE_WORD(BaseReg, Src, Off),
    Stream1 = (State0#state.stream_module):append(State0#state.stream, I1),
    State0#state{stream = Stream1};
move_to_vm_register_emit(State0, Src, {x_reg, X}) when is_atom(Src) ->
    {BaseReg, Off} = ?X_REG(X),
    I1 = ?STORE_WORD(BaseReg, Src, Off),
    Stream1 = (State0#state.stream_module):append(State0#state.stream, I1),
    State0#state{stream = Stream1};
move_to_vm_register_emit(State0, Src, {ptr, Reg}) when is_atom(Src) ->
    I1 = ?STORE_WORD(Reg, Src, 0),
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
    % str_y_reg clobbers Temp1, and for large offsets also clobbers first_avail(AT)
    Regs1 = jit_regs:invalidate_reg(Regs0, Temp1),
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
    Avail2 = Avail band (bnot reg_bit(Temp1)),
    Temp2 = first_avail(Avail2),
    AT = Avail2 band (bnot reg_bit(Temp2)),
    I1 = ?ASM:li(Temp2, N),
    YCode = str_y_reg(Temp2, Y, Temp1, AT),
    Stream1 = (State0#state.stream_module):append(State0#state.stream, <<I1/binary, YCode/binary>>),
    Regs1 = jit_regs:set_contents(jit_regs:invalidate_reg(Regs0, Temp1), Temp2, {imm, N}),
    % str_y_reg may clobber first_avail(AT) for large offsets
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
        fun(StateT, Temp, _AT) ->
            I1 = ?ASM:li(Temp, N),
            Stream1 = (StateT#state.stream_module):append(StateT#state.stream, I1),
            move_to_vm_register(StateT#state{stream = Stream1}, Temp, Dest)
        end,
        fun(Regs, Temp) -> jit_regs:set_contents(Regs, Temp, {imm, N}) end
    );
%% Handle large values using simple literal pool (branch-over pattern)
move_to_vm_register_emit(State0, N, Dest) when
    is_integer(N)
->
    with_temp(
        State0,
        fun(StateT, Temp, _AT) ->
            State1 = mov_immediate(StateT, Temp, N),
            move_to_vm_register(State1, Temp, Dest)
        end,
        fun(Regs, Temp) -> jit_regs:set_contents(Regs, Temp, {imm, N}) end
    );
% Source is a VM register
move_to_vm_register_emit(State0, {x_reg, extra}, Dest) ->
    with_temp(
        State0,
        fun(StateT, Temp, _AT) ->
            {BaseReg, Off} = ?X_REG(?MAX_REG),
            I1 = ?LOAD_WORD(Temp, BaseReg, Off),
            Stream1 = (StateT#state.stream_module):append(StateT#state.stream, I1),
            move_to_vm_register(StateT#state{stream = Stream1}, Temp, Dest)
        end,
        fun(Regs, Temp) -> jit_regs:set_contents(Regs, Temp, {x_reg, ?MAX_REG}) end
    );
move_to_vm_register_emit(State0, {x_reg, X}, Dest) ->
    with_temp(
        State0,
        fun(StateT, Temp, _AT) ->
            {XReg, X_REGOffset} = ?X_REG(X),
            I1 = ?LOAD_WORD(Temp, XReg, X_REGOffset),
            Stream1 = (StateT#state.stream_module):append(StateT#state.stream, I1),
            move_to_vm_register(StateT#state{stream = Stream1}, Temp, Dest)
        end,
        fun(Regs, Temp) -> jit_regs:set_contents(Regs, Temp, {x_reg, X}) end
    );
move_to_vm_register_emit(State0, {ptr, Reg}, Dest) ->
    with_temp(
        State0,
        fun(StateT, Temp, _AT) ->
            I1 = ?LOAD_WORD(Temp, Reg, 0),
            Stream1 = (StateT#state.stream_module):append(StateT#state.stream, I1),
            move_to_vm_register(StateT#state{stream = Stream1}, Temp, Dest)
        end,
        fun(Regs, Temp) -> jit_regs:invalidate_reg(Regs, Temp) end
    );
move_to_vm_register_emit(State0, {y_reg, Y}, Dest) ->
    with_temp(
        State0,
        fun(StateT, Temp, AT) ->
            Code = ldr_y_reg(Temp, Y, AT),
            Stream1 = (StateT#state.stream_module):append(StateT#state.stream, Code),
            % ldr_y_reg clobbers first_avail(AT) as a hidden temp for the Y_REGS pointer
            Regs0a =
                case AT of
                    0 -> StateT#state.regs;
                    _ -> jit_regs:invalidate_reg(StateT#state.regs, first_avail(AT))
                end,
            move_to_vm_register(StateT#state{stream = Stream1, regs = Regs0a}, Temp, Dest)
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
    {BaseReg, Off} = ?FP_REGS,
    I1 = ?LOAD_WORD(Temp1, BaseReg, Off),
    I2 = ?ASM:lw(Temp2, Reg, ?FLOAT_DATA_OFFSET),
    case Variant band ?JIT_VARIANT_FLOAT32 of
        0 ->
            % Double precision: write both 32-bit parts
            I3 = ?ASM:sw(Temp1, Temp2, F * 8),
            I4 = ?ASM:lw(Temp2, Reg, ?FLOAT_DATA_OFFSET + 4),
            I5 = ?ASM:sw(Temp1, Temp2, F * 8 + 4),
            Code = <<I1/binary, I2/binary, I3/binary, I4/binary, I5/binary>>;
        _ ->
            % Single precision: write only first 32-bit part
            I3 = ?ASM:sw(Temp1, Temp2, F * 4),
            Code = <<I1/binary, I2/binary, I3/binary>>
    end,
    Stream1 = StreamModule:append(Stream0, Code),
    State1 = free_native_register(State0, Reg),
    Regs1 = jit_regs:invalidate_reg(jit_regs:invalidate_reg(State1#state.regs, Temp1), Temp2),
    State1#state{stream = Stream1, regs = Regs1}.

-spec with_temp(
    state(),
    fun((state(), native_register(), non_neg_integer()) -> state()),
    fun((jit_regs:regs(), native_register()) -> jit_regs:regs())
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
%% lw/sw (ld/sd on rv64) encode a signed 12-bit displacement, i.e. at most
%% 2047 bytes: an element past the 511th (255th on rv64) needs the address
%% materialised first. Scratch may be the destination register but must not be
%% the base, which is still live when the offset is loaded.
-define(LOAD_STORE_MAX_OFFSET, 2047).

array_load_code(DstReg, BaseReg, Offset, _Scratch) when Offset =< ?LOAD_STORE_MAX_OFFSET ->
    ?LOAD_WORD(DstReg, BaseReg, Offset);
array_load_code(DstReg, BaseReg, Offset, Scratch) ->
    <<
        (?ASM:li(Scratch, Offset))/binary,
        (?ASM:add(Scratch, BaseReg, Scratch))/binary,
        (?LOAD_WORD(DstReg, Scratch, 0))/binary
    >>.

array_store_code(BaseReg, ValueReg, Offset, _Scratch) when Offset =< ?LOAD_STORE_MAX_OFFSET ->
    ?STORE_WORD(BaseReg, ValueReg, Offset);
array_store_code(BaseReg, ValueReg, Offset, Scratch) ->
    <<
        (?ASM:li(Scratch, Offset))/binary,
        (?ASM:add(Scratch, BaseReg, Scratch))/binary,
        (?STORE_WORD(Scratch, ValueReg, 0))/binary
    >>.

move_array_element(
    #state{stream_module = StreamModule, stream = _Stream0, regs = Regs0} =
        State0,
    Reg,
    Index,
    {x_reg, X}
) when X < ?MAX_REG andalso is_atom(Reg) andalso is_integer(Index) ->
    %% A same-depth pending store to x[X] is superseded by this one.
    State = pending_elide_prev(State0, X),
    Avail = jit_regs:available_regs(Regs0),
    Temp = first_avail(Avail),
    I1 = array_load_code(Temp, Reg, Index * ?WORD_SIZE_BYTES, Temp),
    {BaseReg, Off} = ?X_REG(X),
    I2 = ?STORE_WORD(BaseReg, Temp, Off),
    Stream1 = StreamModule:append(State#state.stream, <<I1/binary, I2/binary>>),
    Regs1 = jit_regs:invalidate_vm_loc(Regs0, {x_reg, X}),
    Regs2 = jit_regs:set_contents(Regs1, Temp, {x_reg, X}),
    State1 = State#state{stream = Stream1, regs = Regs2},
    pending_note_store(State1, X, StreamModule:offset(Stream1) - byte_size(I2));
move_array_element(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} =
        State,
    Reg,
    Index,
    {ptr, Dest}
) when is_atom(Reg) andalso is_integer(Index) ->
    Avail = jit_regs:available_regs(Regs0),
    Temp = first_avail(Avail),
    I1 = array_load_code(Temp, Reg, Index * ?WORD_SIZE_BYTES, Temp),
    I2 = ?STORE_WORD(Dest, Temp, 0),
    Stream1 = StreamModule:append(Stream0, <<I1/binary, I2/binary>>),
    Regs1 = jit_regs:invalidate_reg(Regs0, Temp),
    State#state{stream = Stream1, regs = Regs1};
move_array_element(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} =
        State,
    Reg,
    Index,
    {y_reg, Y}
) when is_atom(Reg) andalso is_integer(Index) ->
    Avail = jit_regs:available_regs(Regs0),
    Temp1 = first_avail(Avail),
    Avail2 = Avail band (bnot reg_bit(Temp1)),
    Temp2 = first_avail(Avail2),
    AT = Avail2 band (bnot reg_bit(Temp2)),
    I1 = array_load_code(Temp2, Reg, Index * ?WORD_SIZE_BYTES, Temp2),
    YCode = str_y_reg(Temp2, Y, Temp1, AT),
    Code = <<I1/binary, YCode/binary>>,
    Stream1 = StreamModule:append(Stream0, Code),
    Regs1 = jit_regs:invalidate_vm_loc(Regs0, {y_reg, Y}),
    Regs2 = jit_regs:invalidate_reg(Regs1, Temp1),
    Regs3 = jit_regs:invalidate_reg(Regs2, Temp2),
    State#state{stream = Stream1, regs = Regs3};
move_array_element(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} =
        State,
    {free, Reg},
    Index,
    {y_reg, Y}
) when is_integer(Index) ->
    Avail = jit_regs:available_regs(Regs0),
    Temp = first_avail(Avail),
    AT = Avail band (bnot reg_bit(Temp)),
    I1 = array_load_code(Reg, Reg, Index * ?WORD_SIZE_BYTES, Temp),
    YCode = str_y_reg(Reg, Y, Temp, AT),
    Code = <<I1/binary, YCode/binary>>,
    Stream1 = StreamModule:append(Stream0, Code),
    Regs1 = jit_regs:invalidate_vm_loc(Regs0, {y_reg, Y}),
    Regs2 = jit_regs:invalidate_reg(Regs1, Reg),
    Regs3 = jit_regs:invalidate_reg(Regs2, Temp),
    State#state{stream = Stream1, regs = Regs3};
move_array_element(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State,
    Reg,
    Index,
    Dest
) when is_atom(Dest) andalso is_integer(Index) ->
    %% Dest doubles as the address scratch unless it is the base itself.
    Scratch =
        case Dest of
            Reg -> first_avail(jit_regs:available_regs(Regs0));
            _ -> Dest
        end,
    I1 = array_load_code(Dest, Reg, Index * ?WORD_SIZE_BYTES, Scratch),
    Stream1 = StreamModule:append(Stream0, I1),
    Regs1 = jit_regs:invalidate_reg(jit_regs:invalidate_reg(Regs0, Scratch), Dest),
    State#state{stream = Stream1, regs = Regs1};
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
    I1 = ?ASM:slli(IndexReg, IndexReg, (?WORD_SIZE_BYTES bsr 2) + 1),
    I2 = ?ASM:add(IndexReg, Reg, IndexReg),
    I3 = ?LOAD_WORD(IndexReg, IndexReg, 0),
    {BaseReg, Off} = ?X_REG(X),
    I4 = ?STORE_WORD(BaseReg, IndexReg, Off),
    Bit = reg_bit(IndexReg),
    Stream1 = StreamModule:append(
        State#state.stream, <<I1/binary, I2/binary, I3/binary, I4/binary>>
    ),
    Regs1 = jit_regs:invalidate_vm_loc(Regs0, {x_reg, X}),
    Regs2 = jit_regs:invalidate_reg(Regs1, IndexReg),
    State1 = State#state{
        stream = Stream1,
        regs = jit_regs:free_reg(Regs2, Bit)
    },
    pending_note_store(State1, X, StreamModule:offset(Stream1) - byte_size(I4));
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
    I1 = ?ASM:slli(IndexReg, IndexReg, (?WORD_SIZE_BYTES bsr 2) + 1),
    I2 = ?ASM:add(IndexReg, Reg, IndexReg),
    I3 = ?LOAD_WORD(IndexReg, IndexReg, 0),
    I4 = ?STORE_WORD(PtrReg, IndexReg, 0),
    Bit = reg_bit(IndexReg),
    Stream1 = StreamModule:append(Stream0, <<I1/binary, I2/binary, I3/binary, I4/binary>>),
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
    Temp = first_avail(AvailableRegs0),
    AT = AvailableRegs0 band (bnot reg_bit(Temp)),
    I1 = ?ASM:slli(IndexReg, IndexReg, (?WORD_SIZE_BYTES bsr 2) + 1),
    I2 = ?ASM:add(IndexReg, Reg, IndexReg),
    I3 = ?LOAD_WORD(IndexReg, IndexReg, 0),
    Code = str_y_reg(IndexReg, Y, Temp, AT),
    I4 = Code,
    Bit = reg_bit(IndexReg),
    Stream1 = StreamModule:append(
        Stream0, <<I1/binary, I2/binary, I3/binary, I4/binary>>
    ),
    Regs1 = jit_regs:invalidate_vm_loc(Regs0, {y_reg, Y}),
    Regs2 = jit_regs:invalidate_reg(Regs1, Temp),
    Regs3 = jit_regs:invalidate_reg(Regs2, IndexReg),
    State#state{
        stream = Stream1,
        regs = jit_regs:free_reg(Regs3, Bit)
    }.

%% @doc move reg[x] to a vm or native register
get_array_element(
    #state{
        stream_module = StreamModule,
        stream = Stream0,
        regs = Regs0
    } = State,
    {free, Reg},
    Index
) ->
    Scratch = first_avail(jit_regs:available_regs(Regs0)),
    I1 = array_load_code(Reg, Reg, Index * ?WORD_SIZE_BYTES, Scratch),
    Stream1 = StreamModule:append(Stream0, <<I1/binary>>),
    Regs1 = jit_regs:invalidate_reg(jit_regs:invalidate_reg(Regs0, Scratch), Reg),
    {State#state{stream = Stream1, regs = Regs1}, Reg};
get_array_element(
    #state{
        stream_module = StreamModule,
        stream = Stream0,
        regs = Regs0
    } = State,
    Reg,
    Index
) ->
    Avail = jit_regs:available_regs(Regs0),
    ElemReg = first_avail(Avail),
    ElemBit = reg_bit(ElemReg),
    I1 = array_load_code(ElemReg, Reg, Index * ?WORD_SIZE_BYTES, ElemReg),
    Stream1 = StreamModule:append(Stream0, <<I1/binary>>),
    Regs1 = jit_regs:invalidate_reg(Regs0, ElemReg),
    {
        State#state{
            stream = Stream1,
            regs = jit_regs:alloc_reg(Regs1, ElemBit)
        },
        ElemReg
    }.

%% @doc move an integer, a vm or native register to reg[x]
move_to_array_element(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State0,
    ValueReg,
    Reg,
    Index
) when ?IS_GPR(ValueReg) andalso ?IS_GPR(Reg) andalso is_integer(Index) ->
    Scratch = first_avail(jit_regs:available_regs(Regs0)),
    I1 = array_store_code(Reg, ValueReg, Index * ?WORD_SIZE_BYTES, Scratch),
    Stream1 = StreamModule:append(Stream0, I1),
    State0#state{stream = Stream1, regs = jit_regs:invalidate_reg(Regs0, Scratch)};
move_to_array_element(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} =
        State0,
    ValueReg,
    Reg,
    IndexReg
) when ?IS_GPR(ValueReg) andalso ?IS_GPR(Reg) andalso ?IS_GPR(IndexReg) ->
    Avail = jit_regs:available_regs(Regs0),
    Temp = first_avail(Avail),
    I1 = ?ASM:mv(Temp, IndexReg),
    I2 = ?ASM:slli(Temp, Temp, (?WORD_SIZE_BYTES bsr 2) + 1),
    I3 = ?ASM:add(Temp, Reg, Temp),
    I4 = ?STORE_WORD(Temp, ValueReg, 0),
    Stream1 = StreamModule:append(Stream0, <<I1/binary, I2/binary, I3/binary, I4/binary>>),
    Regs1 = jit_regs:invalidate_reg(Regs0, Temp),
    State0#state{stream = Stream1, regs = Regs1};
move_to_array_element(
    State0,
    Value,
    Reg,
    Index
) ->
    {State1, Temp} = copy_to_native_register(State0, Value),
    State2 = move_to_array_element(State1, Temp, Reg, Index),
    free_native_register(State2, Temp).

move_to_array_element(
    State,
    Value,
    BaseReg,
    IndexReg,
    Offset
) when is_integer(IndexReg) andalso is_integer(Offset) andalso ?ARRAY_OFFSET_FOLD_GUARD(Offset) ->
    move_to_array_element(State, Value, BaseReg, ?ARRAY_OFFSET_FOLD(IndexReg, Offset));
move_to_array_element(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} =
        State,
    ValueReg,
    BaseReg,
    IndexReg,
    Offset
) when ?IS_GPR(ValueReg) andalso ?IS_GPR(IndexReg) andalso is_integer(Offset) ->
    Avail = jit_regs:available_regs(Regs0),
    Temp = first_avail(Avail),
    I1 = ?ASM:addi(Temp, IndexReg, Offset),
    I2 = ?ASM:slli(Temp, Temp, (?WORD_SIZE_BYTES bsr 2) + 1),
    I3 = ?ASM:add(Temp, BaseReg, Temp),
    I4 = ?STORE_WORD(Temp, ValueReg, 0),
    Stream1 = StreamModule:append(Stream0, <<I1/binary, I2/binary, I3/binary, I4/binary>>),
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
    I1 = ?ASM:addi(Temp, IndexReg, Offset),
    I2 = ?ASM:slli(Temp, Temp, (?WORD_SIZE_BYTES bsr 2) + 1),
    I3 = ?ASM:add(Temp, BaseReg, Temp),
    I4 = ?STORE_WORD(Temp, ValueReg, 0),
    Stream1 = (State1#state.stream_module):append(
        State1#state.stream, <<I1/binary, I2/binary, I3/binary, I4/binary>>
    ),
    Regs1 = jit_regs:invalidate_reg(State1#state.regs, Temp),
    State2 = State1#state{stream = Stream1, regs = Regs1},
    free_native_register(State2, ValueReg).

move_to_native_register(State, Reg) when ?IS_GPR(Reg) ->
    {State, Reg};
move_to_native_register(#state{regs = Regs} = State, Value) ->
    Contents = jit_regs:value_to_contents(Value, ?MAX_REG),
    case Contents =/= unknown andalso jit_regs:find_reg_with_contents(Regs, Contents) of
        {ok, CachedReg} ->
            Bit = reg_bit(CachedReg),
            Used = jit_regs:used_regs(Regs),
            Avail = jit_regs:available_regs(Regs),
            case Used band Bit of
                0 ->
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
    RegBit = reg_bit(Reg),
    {BaseReg, Off} = ?CP,
    I1 = ?LOAD_WORD(Reg, BaseReg, Off),
    Stream1 = StreamModule:append(Stream0, I1),
    Regs1 = jit_regs:set_contents(Regs0, Reg, Contents),
    {
        State#state{
            stream = Stream1,
            regs = jit_regs:alloc_reg(Regs1, RegBit)
        },
        Reg
    };
move_to_native_register_emit(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State,
    {ptr, Reg},
    _Contents
) when is_atom(Reg) ->
    I1 = ?LOAD_WORD(Reg, Reg, 0),
    Stream1 = StreamModule:append(Stream0, I1),
    Regs1 = jit_regs:invalidate_reg(Regs0, Reg),
    {State#state{stream = Stream1, regs = Regs1}, Reg};
move_to_native_register_emit(
    #state{
        regs = Regs0
    } = State0,
    Imm,
    Contents
) when
    is_integer(Imm)
->
    Avail = jit_regs:available_regs(Regs0),
    Reg = first_avail(Avail),
    RegBit = reg_bit(Reg),
    Regs1 = jit_regs:set_contents(Regs0, Reg, Contents),
    State1 = State0#state{
        regs = jit_regs:alloc_reg(Regs1, RegBit)
    },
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
    RegBit = reg_bit(Reg),
    {BaseReg, Off} = ?X_REG(?MAX_REG),
    I1 = ?LOAD_WORD(Reg, BaseReg, Off),
    Stream1 = StreamModule:append(Stream0, I1),
    Regs1 = jit_regs:set_contents(Regs0, Reg, Contents),
    {
        State#state{
            stream = Stream1,
            regs = jit_regs:alloc_reg(Regs1, RegBit)
        },
        Reg
    };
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
    RegBit = reg_bit(Reg),
    {BaseReg, Offset} = ?X_REG(X),
    I1 = ?LOAD_WORD(Reg, BaseReg, Offset),
    Stream1 = StreamModule:append(Stream0, I1),
    Regs1 = jit_regs:set_contents(Regs0, Reg, Contents),
    {
        State#state{
            stream = Stream1,
            regs = jit_regs:alloc_reg(Regs1, RegBit)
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
    Avail = jit_regs:available_regs(Regs0),
    Reg = first_avail(Avail),
    RegBit = reg_bit(Reg),
    AvailT = Avail band (bnot RegBit),
    Code = ldr_y_reg(Reg, Y, AvailT),
    Stream1 = StreamModule:append(Stream0, Code),
    Regs1 = jit_regs:set_contents(Regs0, Reg, Contents),
    % ldr_y_reg clobbers first_avail(AvailT) as a hidden temp for loading Y_REGS pointer
    Regs2 =
        case AvailT of
            0 -> Regs1;
            _ -> jit_regs:invalidate_reg(Regs1, first_avail(AvailT))
        end,
    {
        State#state{
            stream = Stream1,
            regs = jit_regs:alloc_reg(Regs2, RegBit)
        },
        Reg
    };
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
    RegA = first_avail(Avail),
    RegABit = reg_bit(RegA),
    Avail2 = Avail band (bnot RegABit),
    RegB = first_avail(Avail2),
    RegBBit = reg_bit(RegB),
    {BaseReg, Off} = ?FP_REGS,
    I1 = ?LOAD_WORD(RegB, BaseReg, Off),
    I2 = ?ASM:lw(RegA, RegB, F * 8),
    I3 = ?ASM:lw(RegB, RegB, F * 8 + 4),
    Code = <<I1/binary, I2/binary, I3/binary>>,
    Stream1 = StreamModule:append(Stream0, Code),
    {
        State#state{
            stream = Stream1,
            regs = jit_regs:alloc_reg(Regs0, RegABit bor RegBBit)
        },
        {fp, RegA, RegB}
    }.

move_to_native_register(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State, RegSrc, RegDst
) when is_atom(RegSrc) ->
    I = ?ASM:mv(RegDst, RegSrc),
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
    I1 = ?LOAD_WORD(RegDst, Reg, 0),
    Stream1 = StreamModule:append(Stream0, I1),
    Regs1 = jit_regs:invalidate_reg(Regs0, RegDst),
    State#state{stream = Stream1, regs = Regs1};
move_to_native_register(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State,
    {x_reg, extra},
    RegDst
) ->
    {BaseReg, Off} = ?X_REG(?MAX_REG),
    I1 = ?LOAD_WORD(RegDst, BaseReg, Off),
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
    {XReg, X_REGOffset} = ?X_REG(X),
    I1 = ?LOAD_WORD(RegDst, XReg, X_REGOffset),
    Stream1 = StreamModule:append(Stream0, I1),
    Regs1 = jit_regs:set_contents(Regs0, RegDst, {x_reg, X}),
    State#state{stream = Stream1, regs = Regs1};
move_to_native_register(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} =
        State,
    {y_reg, Y},
    RegDst
) ->
    AT = jit_regs:available_regs(Regs0),
    Code = ldr_y_reg(RegDst, Y, AT),
    Stream1 = StreamModule:append(Stream0, Code),
    % ldr_y_reg clobbers first_avail(AT) as a hidden temp for loading Y_REGS pointer
    Regs1 =
        case AT of
            0 ->
                jit_regs:set_contents(Regs0, RegDst, {y_reg, Y});
            _ ->
                jit_regs:invalidate_reg(
                    jit_regs:set_contents(Regs0, RegDst, {y_reg, Y}), first_avail(AT)
                )
        end,
    State#state{stream = Stream1, regs = Regs1};
move_to_native_register(
    #state{
        stream_module = StreamModule,
        stream = Stream0
    } = State,
    {fp_reg, F},
    {fp, RegA, RegB}
) ->
    {BaseReg, Off} = ?FP_REGS,
    I1 = ?LOAD_WORD(RegB, BaseReg, Off),
    I2 = ?ASM:lw(RegA, RegB, F * 8),
    I3 = ?ASM:lw(RegB, RegB, F * 8 + 4),
    Code = <<I1/binary, I2/binary, I3/binary>>,
    Stream1 = StreamModule:append(Stream0, Code),
    State#state{stream = Stream1}.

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
    I1 = ?ASM:mv(SaveReg, Reg),
    Stream1 = StreamModule:append(Stream0, I1),
    SrcContents = jit_regs:get_contents(Regs0, Reg),
    Regs1 = jit_regs:set_contents(Regs0, SaveReg, SrcContents),
    {
        State#state{
            stream = Stream1,
            regs = jit_regs:alloc_reg(Regs1, SaveBit)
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
    I1 = ?LOAD_WORD(SaveReg, Reg, 0),
    Stream1 = StreamModule:append(Stream0, I1),
    Regs1 = jit_regs:invalidate_reg(Regs0, SaveReg),
    {
        State#state{
            stream = Stream1,
            regs = jit_regs:alloc_reg(Regs1, SaveBit)
        },
        SaveReg
    };
copy_to_native_register(State, Reg) ->
    move_to_native_register(State, Reg).

-if(?WORD_SIZE_BYTES =:= 4).
move_to_cp(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} =
        State,
    {y_reg, Y}
) ->
    Avail = jit_regs:available_regs(Regs0),
    Reg = first_avail(Avail),
    AvailT = Avail band (bnot reg_bit(Reg)),
    % The saved cp spans two slots: y[Y] = offset word (-> ?CP), y[Y+1] = Module*
    % (-> ?CP_MODULE). Copy both into ctx->cp.
    I1 = ldr_y_reg(Reg, Y, AvailT),
    {CpBase, CpOff} = ?CP,
    I2 = ?STORE_WORD(CpBase, Reg, CpOff),
    I3 = ldr_y_reg(Reg, Y + 1, AvailT),
    {CpModBase, CpModOff} = ?CP_MODULE,
    I4 = ?STORE_WORD(CpModBase, Reg, CpModOff),
    Code = <<I1/binary, I2/binary, I3/binary, I4/binary>>,
    Stream1 = StreamModule:append(Stream0, Code),
    % Reg ends holding y[Y+1] (the Module*); ldr_y_reg also clobbers
    % first_avail(AvailT) as a hidden temp for loading the Y_REGS pointer.
    Regs1a = jit_regs:invalidate_reg(Regs0, Reg),
    Regs1 =
        case AvailT of
            0 -> Regs1a;
            _ -> jit_regs:invalidate_reg(Regs1a, first_avail(AvailT))
        end,
    State#state{stream = Stream1, regs = Regs1}.
-else.
move_to_cp(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} =
        State,
    {y_reg, Y}
) ->
    Avail = jit_regs:available_regs(Regs0),
    Reg = first_avail(Avail),
    AvailT = Avail band (bnot reg_bit(Reg)),
    I1 = ldr_y_reg(Reg, Y, AvailT),
    {BaseReg, Off} = ?CP,
    I2 = ?STORE_WORD(BaseReg, Reg, Off),
    Code = <<I1/binary, I2/binary>>,
    Stream1 = StreamModule:append(Stream0, Code),
    % ldr_y_reg clobbers first_avail(AvailT) as a hidden temp for loading Y_REGS pointer
    Regs1a = jit_regs:set_contents(Regs0, Reg, {y_reg, Y}),
    Regs1 =
        case AvailT of
            0 -> Regs1a;
            _ -> jit_regs:invalidate_reg(Regs1a, first_avail(AvailT))
        end,
    State#state{stream = Stream1, regs = Regs1}.
-endif.

increment_sp(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State,
    Offset
) ->
    %% e is pinned: bump the register directly.
    {Code, Regs1} =
        case Offset * ?WORD_SIZE_BYTES of
            Bytes when Bytes =< 2047 ->
                {?ASM:addi(?E_REG, ?E_REG, Bytes), Regs0};
            Bytes ->
                %% More than the immediate of addi has
                Temp = first_avail(jit_regs:available_regs(Regs0)),
                {
                    <<(?ASM:li(Temp, Bytes))/binary, (?ASM:add(?E_REG, ?E_REG, Temp))/binary>>,
                    jit_regs:invalidate_reg(Regs0, Temp)
                }
        end,
    Stream1 = StreamModule:append(Stream0, Code),
    State#state{stream = Stream1, regs = jit_regs:invalidate_y_regs(Regs1)}.

set_continuation_to_label(
    StateP,
    Label
) ->
    %% Re-entry point with unknown x-cache state: commit pending stores.
    #state{
        stream_module = StreamModule,
        stream = Stream0,
        branches = Branches,
        labels = Labels,
        regs = Regs0
    } = State = pending_clear_all(StateP),
    Avail = jit_regs:available_regs(Regs0),
    Temp = first_avail(Avail),
    Regs1 = jit_regs:invalidate_reg(Regs0, Temp),
    Offset = StreamModule:offset(Stream0),
    case Labels of
        #{Label := LabelOffset} ->
            % Label is already known, emit direct pc-relative address without relocation
            Rel = LabelOffset - Offset,
            I1 = pc_relative_address(Temp, Rel),
            I2 = ?STORE_WORD(?JITSTATE_REG, Temp, ?JITSTATE_CONTINUATION_OFFSET),
            Code = <<I1/binary, I2/binary>>,
            Stream1 = StreamModule:append(Stream0, Code),
            State#state{stream = Stream1, regs = Regs1};
        _ ->
            % Label not yet known, emit placeholder and add relocation
            % Reserve 8 bytes (2 x 32-bit instructions) with all-1s placeholder for flash programming
            % The relocation will replace these with the correct offset
            I1 = <<16#FFFFFFFF:32/little, 16#FFFFFFFF:32/little>>,
            BrEntry = {Offset, {adr, Temp}},
            I2 = ?STORE_WORD(?JITSTATE_REG, Temp, ?JITSTATE_CONTINUATION_OFFSET),
            Code = <<I1/binary, I2/binary>>,
            Stream1 = StreamModule:append(Stream0, Code),
            State#state{
                stream = Stream1,
                branches = Branches#{Label => [BrEntry | maps:get(Label, Branches, [])]},
                regs = Regs1
            }
    end.

%% @doc Set the continuation to a given offset.
%% Return a reference so the offset will be updated with update_branches.
%% This is only used with OP_WAIT_TIMEOUT and the offset is after the current
%% code and not too far, so we can use a pc-relative address.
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
    % Reserve 8 bytes with all-1s placeholder for flash programming
    I1 = <<16#FFFFFFFF:32/little, 16#FFFFFFFF:32/little>>,
    BrEntry = {Offset, {adr, Temp}},
    % Store continuation (jit_state is in a1)
    I2 = ?STORE_WORD(?JITSTATE_REG, Temp, ?JITSTATE_CONTINUATION_OFFSET),
    Code = <<I1/binary, I2/binary>>,
    Stream1 = StreamModule:append(Stream0, Code),
    Regs1 = jit_regs:invalidate_reg(Regs0, Temp),
    {
        State#state{stream = Stream1, branches = Branches#{OffsetRef => [BrEntry]}, regs = Regs1},
        OffsetRef
    }.

%% @doc Implement a continuation entry point.
continuation_entry_point(State) ->
    %% Resumption target: re-entry with unknown x-cache state.
    pending_clear_all(State).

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
    % Load module pointer from jit_state (which is in a1)
    I1 = ?LOAD_WORD(Reg, ?JITSTATE_REG, ?JITSTATE_MODULE_OFFSET),
    I2 = ?ASM:lw(Reg, Reg, 0),
    Code = <<I1/binary, I2/binary>>,
    Stream1 = StreamModule:append(Stream0, Code),
    Regs1 = jit_regs:set_contents(Regs0, Reg, module_index),
    {
        State#state{
            stream = Stream1,
            regs = jit_regs:alloc_reg(Regs1, RegBit)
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
    % Load module pointer from jit_state (which is in a1)
    I1 = ?LOAD_WORD(Reg, ?JITSTATE_REG, ?JITSTATE_MODULE_OFFSET),
    I2 = ?ASM:lw(Reg, Reg, ?MODULE_CATCH_LABELS_BASE_OFFSET),
    Code = <<I1/binary, I2/binary>>,
    Stream1 = StreamModule:append(Stream0, Code),
    Regs1 = jit_regs:set_contents(Regs0, Reg, catch_labels_base),
    {
        State#state{
            stream = Stream1,
            regs = jit_regs:alloc_reg(Regs1, RegBit)
        },
        Reg
    }.

%% @doc Perform an AND of a register with an immediate.
%% JIT currently calls this with two values: ?TERM_PRIMARY_CLEAR_MASK (-4) to
%% clear bits and ?TERM_BOXED_TAG_MASK (0x3F). We can avoid any literal pool
%% by using andi (which accepts sign-extended 12-bit immediates).
and_(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State0,
    {free, Reg},
    SrcReg
) when
    is_atom(SrcReg)
->
    I = ?ASM:and_(Reg, Reg, SrcReg),
    Stream1 = StreamModule:append(Stream0, I),
    Regs1 = jit_regs:invalidate_reg(Regs0, Reg),
    {State0#state{stream = Stream1, regs = Regs1}, Reg};
and_(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State0,
    {free, Reg},
    Val
) when Val =:= (1 bsl (?BOOL_SHIFT + 1 - 8)) - 1 ->
    %% Optimization: clear top 8 bits by shift left then shift right
    I1 = ?ASM:slli(Reg, Reg, 8),
    I2 = ?ASM:srli(Reg, Reg, 8),
    Stream1 = StreamModule:append(Stream0, <<I1/binary, I2/binary>>),
    Regs1 = jit_regs:invalidate_reg(Regs0, Reg),
    {State0#state{stream = Stream1, regs = Regs1}, Reg};
and_(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State0, {free, Reg}, Val
) when
    Val >= -2048 andalso Val =< 2047
->
    I = ?ASM:andi(Reg, Reg, Val),
    Stream1 = StreamModule:append(Stream0, I),
    Regs1 = jit_regs:invalidate_reg(Regs0, Reg),
    {State0#state{stream = Stream1, regs = Regs1}, Reg};
and_(
    #state{stream_module = StreamModule, regs = Regs0} = State0,
    {free, Reg},
    Val
) when Val < 0 andalso Val >= -256 ->
    Avail = jit_regs:available_regs(Regs0),
    Temp = first_avail(Avail),
    AT = Avail band (bnot reg_bit(Temp)),
    State1 = mov_immediate(
        State0#state{regs = jit_regs:set_available_regs(Regs0, AT)}, Temp, bnot (Val)
    ),
    Stream1 = State1#state.stream,
    % RISC-V doesn't have bics, use not + and
    I1 = ?ASM:not_(Temp, Temp),
    I2 = ?ASM:and_(Reg, Reg, Temp),
    Stream2 = StreamModule:append(Stream1, <<I1/binary, I2/binary>>),
    Regs1 = jit_regs:invalidate_reg(jit_regs:invalidate_reg(State1#state.regs, Reg), Temp),
    {
        State1#state{
            stream = Stream2,
            regs = jit_regs:set_available_regs(Regs1, Avail)
        },
        Reg
    };
and_(
    #state{stream_module = StreamModule, regs = Regs0} = State0,
    {free, Reg},
    Val
) ->
    Avail = jit_regs:available_regs(Regs0),
    true = Avail =/= 0,
    Temp = first_avail(Avail),
    AT = Avail band (bnot reg_bit(Temp)),
    State1 = mov_immediate(
        State0#state{regs = jit_regs:set_available_regs(Regs0, AT)}, Temp, Val
    ),
    Stream1 = State1#state.stream,
    I = ?ASM:and_(Reg, Reg, Temp),
    Stream2 = StreamModule:append(Stream1, I),
    Regs1 = jit_regs:invalidate_reg(jit_regs:invalidate_reg(State1#state.regs, Reg), Temp),
    {
        State1#state{
            stream = Stream2,
            regs = jit_regs:set_available_regs(Regs1, Avail)
        },
        Reg
    };
and_(
    #state{stream_module = StreamModule, regs = Regs0} =
        State0,
    Reg,
    ?TERM_PRIMARY_CLEAR_MASK
) ->
    Avail = jit_regs:available_regs(Regs0),
    ResultReg = first_avail(Avail),
    ResultBit = reg_bit(ResultReg),
    I = ?ASM:andi(ResultReg, Reg, -4),
    Stream1 = StreamModule:append(State0#state.stream, I),
    Regs1 = jit_regs:invalidate_reg(Regs0, ResultReg),
    {
        State0#state{
            stream = Stream1,
            regs = jit_regs:alloc_reg(Regs1, ResultBit)
        },
        ResultReg
    }.

or_(#state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State0, Reg, SrcReg) when
    is_atom(SrcReg)
->
    I = ?ASM:or_(Reg, Reg, SrcReg),
    Stream1 = StreamModule:append(Stream0, I),
    Regs1 = jit_regs:invalidate_reg(Regs0, Reg),
    State0#state{stream = Stream1, regs = Regs1};
or_(#state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State0, Reg, Val) when
    Val >= -2048 andalso Val =< 2047
->
    I = ?ASM:ori(Reg, Reg, Val),
    Stream1 = StreamModule:append(Stream0, I),
    Regs1 = jit_regs:invalidate_reg(Regs0, Reg),
    State0#state{stream = Stream1, regs = Regs1};
or_(
    #state{stream_module = StreamModule, regs = Regs0} = State0,
    Reg,
    Val
) ->
    Avail = jit_regs:available_regs(Regs0),
    Temp = first_avail(Avail),
    AT = Avail band (bnot reg_bit(Temp)),
    State1 = mov_immediate(State0#state{regs = jit_regs:set_available_regs(Regs0, AT)}, Temp, Val),
    Stream1 = State1#state.stream,
    I = ?ASM:or_(Reg, Temp),
    Stream2 = StreamModule:append(Stream1, I),
    Regs1 = jit_regs:invalidate_reg(jit_regs:invalidate_reg(State1#state.regs, Reg), Temp),
    State1#state{stream = Stream2, regs = jit_regs:set_available_regs(Regs1, Avail)}.

xor_(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State0, Reg, SrcReg
) when
    is_atom(SrcReg)
->
    I = ?ASM:xor_(Reg, Reg, SrcReg),
    Stream1 = StreamModule:append(Stream0, I),
    Regs1 = jit_regs:invalidate_reg(Regs0, Reg),
    State0#state{stream = Stream1, regs = Regs1};
xor_(#state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State0, Reg, Val) when
    Val >= -2048 andalso Val =< 2047
->
    I = ?ASM:xori(Reg, Reg, Val),
    Stream1 = StreamModule:append(Stream0, I),
    Regs1 = jit_regs:invalidate_reg(Regs0, Reg),
    State0#state{stream = Stream1, regs = Regs1};
xor_(
    #state{stream_module = StreamModule, regs = Regs0} = State0,
    Reg,
    Val
) ->
    Avail = jit_regs:available_regs(Regs0),
    Temp = first_avail(Avail),
    AT = Avail band (bnot reg_bit(Temp)),
    State1 = mov_immediate(State0#state{regs = jit_regs:set_available_regs(Regs0, AT)}, Temp, Val),
    Stream1 = State1#state.stream,
    I = ?ASM:xor_(Reg, Reg, Temp),
    Stream2 = StreamModule:append(Stream1, I),
    Regs1 = jit_regs:invalidate_reg(jit_regs:invalidate_reg(State1#state.regs, Reg), Temp),
    State1#state{stream = Stream2, regs = jit_regs:set_available_regs(Regs1, Avail)}.

add(#state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State0, Reg, Val) when
    Val >= 0 andalso Val =< 255
->
    I = ?ASM:addi(Reg, Reg, Val),
    Stream1 = StreamModule:append(Stream0, I),
    Regs1 = jit_regs:invalidate_reg(Regs0, Reg),
    State0#state{stream = Stream1, regs = Regs1};
add(#state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State0, Reg, Val) when
    is_atom(Val)
->
    I = ?ASM:add(Reg, Reg, Val),
    Stream1 = StreamModule:append(Stream0, I),
    Regs1 = jit_regs:invalidate_reg(Regs0, Reg),
    State0#state{stream = Stream1, regs = Regs1};
add(#state{stream_module = StreamModule, regs = Regs0} = State0, Reg, Val) ->
    Avail = jit_regs:available_regs(Regs0),
    Temp = first_avail(Avail),
    AT = Avail band (bnot reg_bit(Temp)),
    State1 = mov_immediate(State0#state{regs = jit_regs:set_available_regs(Regs0, AT)}, Temp, Val),
    Stream1 = State1#state.stream,
    I = ?ASM:add(Reg, Reg, Temp),
    Stream2 = StreamModule:append(Stream1, I),
    Regs1 = jit_regs:invalidate_reg(jit_regs:invalidate_reg(State1#state.regs, Reg), Temp),
    State1#state{stream = Stream2, regs = jit_regs:set_available_regs(Regs1, Avail)}.

mov_immediate(#state{stream_module = StreamModule, stream = Stream0} = State, Reg, Val) when
    Val >= -16#800, Val =< 16#7FF
->
    % RISC-V li can handle 12-bit signed immediates in a single instruction (addi)
    I = ?ASM:li(Reg, Val),
    Stream1 = StreamModule:append(Stream0, I),
    State#state{stream = Stream1};
mov_immediate(#state{stream_module = StreamModule, stream = Stream0} = State, Reg, Val) ->
    % For values outside 12-bit range, li generates a multi-instruction sequence
    % which is efficient enough, no need for literal pool
    I = ?ASM:li(Reg, Val),
    Stream1 = StreamModule:append(Stream0, I),
    State#state{stream = Stream1}.

sub(#state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State, Reg, Val) when
    Val >= 0 andalso Val =< 255
->
    I1 = ?ASM:addi(Reg, Reg, -Val),
    Stream1 = StreamModule:append(Stream0, I1),
    Regs1 = jit_regs:invalidate_reg(Regs0, Reg),
    State#state{stream = Stream1, regs = Regs1};
sub(#state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State, Reg, Val) when
    is_atom(Val)
->
    I = ?ASM:sub(Reg, Reg, Val),
    Stream1 = StreamModule:append(Stream0, I),
    Regs1 = jit_regs:invalidate_reg(Regs0, Reg),
    State#state{stream = Stream1, regs = Regs1};
sub(#state{stream_module = StreamModule, regs = Regs0} = State0, Reg, Val) ->
    Avail = jit_regs:available_regs(Regs0),
    Temp = first_avail(Avail),
    AT = Avail band (bnot reg_bit(Temp)),
    State1 = mov_immediate(State0#state{regs = jit_regs:set_available_regs(Regs0, AT)}, Temp, Val),
    Stream1 = State1#state.stream,
    I = ?ASM:sub(Reg, Reg, Temp),
    Stream2 = StreamModule:append(Stream1, I),
    Regs1 = jit_regs:invalidate_reg(jit_regs:invalidate_reg(State1#state.regs, Reg), Temp),
    State1#state{stream = Stream2, regs = jit_regs:set_available_regs(Regs1, Avail)}.

%% Flagless overflow-checked add/sub/mul of two tagged small integers Reg and
%% Val (both small). RISC-V has no condition flags, so instead of setting a
%% flag these leave the result shifted into the value field of Reg (untagged,
%% low bits zero; the caller ORs the small-integer tag) and return a CheckReg
%% that is NONZERO iff the result left the small-integer range. The caller
%% branches on {CheckReg, '!=', 0}.
%%
%% Both operands are (v << 4) | TERM_INTEGER_TAG. Untag both (arithmetic shift
%% right by 4), compute s, then result = s << 4. s fits in a small integer iff
%% (s << 4) >> 4 == s (the shift is lossless), so CheckReg = ((s<<4)>>4) xor s
%% is zero exactly when it fits. This is word-size independent: the tag size
%% (4) defines the value-field width on both 32- and 64-bit.
add_overflow_check(State, Reg, Val) ->
    addsub_overflow_check(State, Reg, Val, add).
sub_overflow_check(State, Reg, Val) ->
    addsub_overflow_check(State, Reg, Val, sub).

addsub_overflow_check(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State,
    Reg,
    Val,
    Op
) ->
    Avail = jit_regs:available_regs(Regs0),
    Check = first_avail(Avail),
    OpI =
        case Op of
            add -> ?ASM:add(Reg, Reg, Val);
            sub -> ?ASM:sub(Reg, Reg, Val)
        end,
    %% When both operands are the same register (e.g. X+X, X-X), it is already
    %% untagged by the srai(Reg) below; untagging it a second time via Val would
    %% shift it right by 8 and corrupt the result.
    UntagVal =
        case Reg =:= Val of
            true -> <<>>;
            false -> ?ASM:srai(Val, Val, 4)
        end,
    Code = <<
        %% untag both operands: Reg = a, Val = b
        (?ASM:srai(Reg, Reg, 4))/binary,
        UntagVal/binary,
        %% Reg = a Op b (untagged result s)
        OpI/binary,
        %% Check = ((s << 4) >> 4) xor s  (0 iff s fits the small range)
        (?ASM:slli(Check, Reg, 4))/binary,
        (?ASM:srai(Check, Check, 4))/binary,
        (?ASM:xor_(Check, Check, Reg))/binary,
        %% Reg = s << 4 (result shifted into the value field, tag added later)
        (?ASM:slli(Reg, Reg, 4))/binary
    >>,
    Stream1 = StreamModule:append(Stream0, Code),
    Regs1 = jit_regs:invalidate_reg(
        jit_regs:invalidate_reg(jit_regs:invalidate_reg(Regs0, Reg), Val), Check
    ),
    {State#state{stream = Stream1, regs = Regs1}, Check}.

%% Flagless overflow-checked multiply. Untag both, compute the low and high
%% words of the signed product (mul / mulh); the product fits in a word iff
%% hi == (lo >> (word_bits-1)). It additionally fits a small integer iff the
%% low word fits the value field, i.e. (lo << 4) >> 4 == lo. CheckReg combines
%% both: nonzero iff either check fails. Result (lo << 4) is left in Reg.
mul_overflow_check(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State,
    Reg,
    Val
) ->
    WordBits = word_size() * 8,
    Avail = jit_regs:available_regs(Regs0),
    Hi = first_avail(Avail),
    Check = first_avail(Avail band (bnot reg_bit(Hi))),
    %% Same-register operands (X*X, squaring) are already untagged by srai(Reg);
    %% re-untagging via Val would corrupt the value (shift right by 8). Also use
    %% Check (not Val) as the sign-extension scratch below: when Reg =:= Val, Val
    %% aliases the low-word result in Reg, so writing it would clobber the product.
    UntagVal =
        case Reg =:= Val of
            true -> <<>>;
            false -> ?ASM:srai(Val, Val, 4)
        end,
    Code = <<
        %% untag both: Reg = a, Val = b
        (?ASM:srai(Reg, Reg, 4))/binary,
        UntagVal/binary,
        %% Hi = high word, Reg = low word of the signed product a*b
        (?ASM:mulh(Hi, Reg, Val))/binary,
        (?ASM:mul(Reg, Reg, Val))/binary,
        %% product fits a word iff Hi == (lo >> (WordBits-1)) (sign extension):
        %% Check = Hi xor (lo >> (WordBits-1))
        (?ASM:srai(Check, Reg, WordBits - 1))/binary,
        (?ASM:xor_(Check, Hi, Check))/binary,
        %% small-range fit: ((lo << 4) >> 4) xor lo, OR'd into Check
        (?ASM:slli(Hi, Reg, 4))/binary,
        (?ASM:srai(Hi, Hi, 4))/binary,
        (?ASM:xor_(Hi, Hi, Reg))/binary,
        (?ASM:or_(Check, Check, Hi))/binary,
        %% Reg = lo << 4 (result shifted into the value field, tag added later)
        (?ASM:slli(Reg, Reg, 4))/binary
    >>,
    Stream1 = StreamModule:append(Stream0, Code),
    Regs1 = jit_regs:invalidate_reg(
        jit_regs:invalidate_reg(
            jit_regs:invalidate_reg(jit_regs:invalidate_reg(Regs0, Reg), Val), Hi
        ),
        Check
    ),
    {State#state{stream = Stream1, regs = Regs1}, Check}.

mul(State, _Reg, 1) ->
    State;
mul(State, Reg, 2) ->
    shift_left(State, Reg, 1);
mul(#state{regs = Regs0} = State, Reg, 3) ->
    Avail = jit_regs:available_regs(Regs0),
    Temp = first_avail(Avail),
    I1 = ?ASM:slli(Temp, Reg, 1),
    I2 = ?ASM:add(Reg, Temp, Reg),
    Stream1 = (State#state.stream_module):append(State#state.stream, <<I1/binary, I2/binary>>),
    Regs1 = jit_regs:invalidate_reg(jit_regs:invalidate_reg(Regs0, Temp), Reg),
    State#state{stream = Stream1, regs = Regs1};
mul(State, Reg, 4) ->
    shift_left(State, Reg, 2);
mul(#state{regs = Regs0} = State, Reg, 5) ->
    Avail = jit_regs:available_regs(Regs0),
    Temp = first_avail(Avail),
    I1 = ?ASM:slli(Temp, Reg, 2),
    I2 = ?ASM:add(Reg, Temp, Reg),
    Stream1 = (State#state.stream_module):append(State#state.stream, <<I1/binary, I2/binary>>),
    Regs1 = jit_regs:invalidate_reg(jit_regs:invalidate_reg(Regs0, Temp), Reg),
    State#state{stream = Stream1, regs = Regs1};
mul(State0, Reg, 6) ->
    State1 = mul(State0, Reg, 3),
    mul(State1, Reg, 2);
mul(#state{regs = Regs0} = State, Reg, 7) ->
    Avail = jit_regs:available_regs(Regs0),
    Temp = first_avail(Avail),
    I1 = ?ASM:slli(Temp, Reg, 3),
    I2 = ?ASM:sub(Reg, Temp, Reg),
    Stream1 = (State#state.stream_module):append(State#state.stream, <<I1/binary, I2/binary>>),
    Regs1 = jit_regs:invalidate_reg(jit_regs:invalidate_reg(Regs0, Temp), Reg),
    State#state{stream = Stream1, regs = Regs1};
mul(State, Reg, 8) ->
    shift_left(State, Reg, 3);
mul(#state{regs = Regs0} = State, Reg, 9) ->
    Avail = jit_regs:available_regs(Regs0),
    Temp = first_avail(Avail),
    I1 = ?ASM:slli(Temp, Reg, 3),
    I2 = ?ASM:add(Reg, Temp, Reg),
    Stream1 = (State#state.stream_module):append(State#state.stream, <<I1/binary, I2/binary>>),
    Regs1 = jit_regs:invalidate_reg(jit_regs:invalidate_reg(Regs0, Temp), Reg),
    State#state{stream = Stream1, regs = Regs1};
mul(State0, Reg, 10) ->
    State1 = mul(State0, Reg, 5),
    mul(State1, Reg, 2);
mul(#state{regs = Regs0} = State, Reg, 15) ->
    Avail = jit_regs:available_regs(Regs0),
    Temp = first_avail(Avail),
    I1 = ?ASM:slli(Temp, Reg, 4),
    I2 = ?ASM:sub(Reg, Temp, Reg),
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
    AT = Avail band (bnot reg_bit(Temp)),
    State1 = mov_immediate(State0#state{regs = jit_regs:set_available_regs(Regs0, AT)}, Temp, Val),
    Stream1 = State1#state.stream,
    I = ?ASM:mul(Reg, Reg, Temp),
    Stream2 = StreamModule:append(Stream1, I),
    Regs1 = jit_regs:invalidate_reg(jit_regs:invalidate_reg(State1#state.regs, Temp), Reg),
    AvailAfter = jit_regs:available_regs(State1#state.regs) bor reg_bit(Temp),
    State1#state{
        stream = Stream2,
        regs = jit_regs:set_available_regs(Regs1, AvailAfter)
    };
mul(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State, DestReg, SrcReg
) when is_atom(SrcReg) ->
    I = ?ASM:mul(DestReg, DestReg, SrcReg),
    Stream1 = StreamModule:append(Stream0, I),
    Regs1 = jit_regs:invalidate_reg(Regs0, DestReg),
    State#state{stream = Stream1, regs = Regs1}.

%%
%% RISC-V implementation (no prolog/epilog needed due to 32 registers):
%%   Decrement reductions, store back.
%%   Branch if reductions != 0 to continuation.
%%   Otherwise, set continuation and schedule next process.
%%   continuation: [actual function body]
%%
%% Key insight: With 32 registers, RISC-V doesn't need prolog/epilog like ARM Thumb.
%% When reductions != 0, we branch directly to continue execution.
%% When reductions == 0, we schedule the next process, and resume at the continuation point.
%%
decrement_reductions_and_maybe_schedule_next(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} =
        State0,
    Live
) ->
    Avail = jit_regs:available_regs(Regs0),
    Temp = first_avail(Avail),
    Regs1 = jit_regs:invalidate_reg(Regs0, Temp),
    % Load reduction count
    I1 = ?ASM:lw(Temp, ?JITSTATE_REG, ?JITSTATE_REDUCTIONCOUNT_OFFSET),
    % Decrement reduction count
    I2 = ?ASM:addi(Temp, Temp, -1),
    % Store back the decremented value
    I3 = ?ASM:sw(?JITSTATE_REG, Temp, ?JITSTATE_REDUCTIONCOUNT_OFFSET),
    Stream1 = StreamModule:append(Stream0, <<I1/binary, I2/binary, I3/binary>>),
    BNEOffset = StreamModule:offset(Stream1),
    % Branch if reduction count is not zero
    I4 = <<16#FFFFFFFF:32/little>>,
    % Set continuation to the next instruction
    ADROffset = BNEOffset + byte_size(I4),
    % Use 8-byte placeholder (2 words of 0xFFFFFFFF) for pc_relative_address
    % This ensures we can always rewrite with either auipc alone (4 bytes) or auipc+addi (8 bytes)
    I5 = <<16#FFFFFFFF:32/little, 16#FFFFFFFF:32/little>>,
    I6 = ?STORE_WORD(?JITSTATE_REG, Temp, ?JITSTATE_CONTINUATION_OFFSET),
    % Append the instructions to the stream
    Stream2 = StreamModule:append(Stream1, <<I4/binary, I5/binary, I6/binary>>),
    State1 = State0#state{stream = Stream2, regs = Regs1},
    State2 = call_primitive_last(State1, ?PRIM_SCHEDULE_NEXT_CP, [ctx, jit_state, Live]),
    % Rewrite the branch and adr instructions
    #state{stream = Stream3} = State2,
    NewOffset = StreamModule:offset(Stream3),
    NewI4 = ?ASM:bne(Temp, zero, NewOffset - BNEOffset),
    NewI5Offset = NewOffset - ADROffset,
    % Generate the new pc_relative_address instruction, padding with NOP if needed
    NewI5 =
        case pc_relative_address(Temp, NewI5Offset) of
            I when byte_size(I) =:= 4 ->
                % Only auipc, pad with NOP (4 bytes)
                <<I/binary, (?ASM:nop())/binary>>;
            I when byte_size(I) =:= 6 ->
                % auipc + c.addi, pad with c.nop (2 bytes)
                <<I/binary, (?ASM:c_nop())/binary>>;
            I when byte_size(I) =:= 8 ->
                % auipc + addi, no padding needed
                I
        end,
    Stream4 = StreamModule:replace(
        Stream3, BNEOffset, <<NewI4/binary, NewI5/binary>>
    ),
    StreamN = Stream4,
    %% schedule_next clobbers caller-saved regs; invalidate cache at continuation.
    State2#state{stream = StreamN, regs = jit_regs:invalidate_all(State1#state.regs)}.

call_or_schedule_next(State0, Label, Live) ->
    {State1, RewriteOffset, TempReg} = set_cp(State0),
    State2 = call_only_or_schedule_next(State1, Label, Live),
    rewrite_cp_offset(State2, RewriteOffset, TempReg).

call_only_or_schedule_next(
    StateP,
    Label,
    Live
) ->
    %% Both the hot jump and the reschedule resume by reading ctx->x at
    %% Label: pendings the target reads keep their store.
    #state{
        stream_module = StreamModule,
        stream = Stream0,
        regs = RegsCO
    } = State0 = pending_filter_label(StateP, Label),
    Avail = jit_regs:available_regs(RegsCO),
    Temp = first_avail(Avail),
    % Load reduction count (jit_state is in a1)
    I1 = ?ASM:lw(Temp, ?JITSTATE_REG, ?JITSTATE_REDUCTIONCOUNT_OFFSET),
    % Decrement reduction count
    I2 = ?ASM:addi(Temp, Temp, -1),
    % Store back the decremented value
    I3 = ?ASM:sw(?JITSTATE_REG, Temp, ?JITSTATE_REDUCTIONCOUNT_OFFSET),
    Stream1 = StreamModule:append(Stream0, <<I1/binary, I2/binary, I3/binary>>),
    % Use trampoline technique: branch if zero (eq) to skip over the long branch
    % If not zero, we want to continue execution at Label
    % If zero, we want to fall through to scheduling code

    % Look up label once to avoid duplicate lookup in helper
    LabelLookupResult =
        case State0#state.labels of
            #{Label := KnownLabelOffset} -> {Label, KnownLabelOffset};
            _ -> false
        end,

    BccOffset = StreamModule:offset(Stream1),

    State4 =
        case LabelLookupResult of
            {Label, LabelOffset} ->
                % Label is known, check if we can optimize the conditional branch
                % After branch instruction
                Rel = LabelOffset - BccOffset,

                if
                    Rel >= -4096 andalso Rel =< 4094 andalso (Rel rem 2) =:= 0 ->
                        % Near branch: use direct conditional branch (RISC-V has ±4KB range)

                        % Branch if NOT zero (temp != 0)
                        I4 = ?ASM:bne(Temp, zero, Rel),
                        Stream2 = StreamModule:append(Stream1, I4),
                        State0#state{stream = Stream2};
                    true ->
                        % Far branch: use trampoline with helper
                        % Get the code block size for the far branch sequence that will follow

                        % RISC-V branch is 4 bytes
                        FarSeqOffset = BccOffset + 4,
                        {State1, FarCodeBlock} = branch_to_label_code(
                            State0, FarSeqOffset, Label, LabelLookupResult
                        ),
                        FarSeqSize = byte_size(FarCodeBlock),
                        % Skip over the far branch sequence if zero (temp == 0)
                        I4 = ?ASM:beq(Temp, zero, FarSeqSize + 4),
                        Stream2 = StreamModule:append(Stream1, I4),
                        Stream3 = StreamModule:append(Stream2, FarCodeBlock),
                        State1#state{stream = Stream3}
                end;
            false ->
                % Label not known, get the far branch size for the skip

                % RISC-V branch is 4 bytes
                FarSeqOffset = BccOffset + 4,
                {State1, FarCodeBlock} = branch_to_label_code(State0, FarSeqOffset, Label, false),
                FarSeqSize = byte_size(FarCodeBlock),
                I4 = ?ASM:beq(Temp, zero, FarSeqSize + 4),
                Stream2 = StreamModule:append(Stream1, I4),
                Stream3 = StreamModule:append(Stream2, FarCodeBlock),
                State1#state{stream = Stream3}
        end,
    State5 = set_continuation_to_label(State4, Label),
    call_primitive_last(State5, ?PRIM_SCHEDULE_NEXT_CP, [ctx, jit_state, Live]).

call_primitive_with_cp(State0, Primitive, Args) ->
    {State1, RewriteOffset, TempReg} = set_cp(State0),
    State2 = call_primitive_last(State1, Primitive, Args),
    rewrite_cp_offset(State2, RewriteOffset, TempReg).

-if(?WORD_SIZE_BYTES =:= 4).
set_cp(State0) ->
    % 32-bit: cp spans two words. Store the Module pointer (jit_state->module)
    % to ?CP_MODULE, and a placeholder offset << 2 to ?CP (the placeholder is
    % patched by rewrite_cp_offset once the resume offset is known).
    {
        #state{stream_module = StreamModule, stream = Stream0} = State1,
        ModReg
    } = get_module(State0),
    {CpModBase, CpModOff} = ?CP_MODULE,
    IModStore = ?STORE_WORD(CpModBase, ModReg, CpModOff),
    Stream1 = StreamModule:append(Stream0, IModStore),
    State2 = free_native_register(State1#state{stream = Stream1}, ModReg),
    Avail = jit_regs:available_regs(State2#state.regs),
    TempReg = first_avail(Avail),
    Offset = StreamModule:offset(Stream1),
    % Reserve 8 bytes (two instructions) for the offset load; li may expand to
    % one or two instructions, so always reserve the larger form. The 0xFFFFFFFF
    % placeholders are flash-friendly (bits can only flip 1->0).
    I1 = <<16#FFFFFFFF:32/little>>,
    I2 = <<16#FFFFFFFF:32/little>>,
    MOVOffset = Offset,
    {CpBase, CpOff} = ?CP,
    I3 = ?STORE_WORD(CpBase, TempReg, CpOff),
    Code = <<I1/binary, I2/binary, I3/binary>>,
    Stream2 = StreamModule:append(Stream1, Code),
    State3 = State2#state{stream = Stream2},
    {State3, MOVOffset, TempReg}.
-else.
set_cp(#state{regs = RegsSC} = State0) ->
    Avail = jit_regs:available_regs(RegsSC),
    TempReg = first_avail(Avail),
    TempBit = reg_bit(TempReg),
    % Reserve a temporary register for the offset BEFORE calling get_module_index
    % to avoid running out of available registers
    State0b = State0#state{
        regs = jit_regs:alloc_reg(RegsSC, TempBit)
    },
    % get module index (dynamically)
    {
        #state{stream_module = StreamModule, stream = Stream0} = State1,
        Reg
    } = get_module_index(
        State0b
    ),

    Offset = StreamModule:offset(Stream0),
    % build cp with module_index << 24
    I1 = ?ASM:slli(Reg, Reg, 24),
    % Reserve space for offset load instruction
    % li can generate 1 instruction (4 bytes) for small immediates (< 2048)
    % or 2 instructions (8 bytes) for large immediates
    % Since we don't know the final CP value yet (it depends on code size),
    % we must always reserve 2 instructions (8 bytes) to be safe
    % The final CP value is (final_offset << 2), and final_offset is unknown
    % Use 0xFFFFFFFF placeholders for flash compatibility (can only flip 1->0)
    I2 = <<16#FFFFFFFF:32/little>>,
    I3 = <<16#FFFFFFFF:32/little>>,
    MOVOffset = Offset + byte_size(I1),
    % OR the module index with the offset (loaded in temp register)
    I4 = ?ASM:or_(Reg, TempReg),
    {BaseReg, Off} = ?CP,
    I5 = ?STORE_WORD(BaseReg, Reg, Off),
    Code = <<I1/binary, I2/binary, I3/binary, I4/binary, I5/binary>>,
    Stream1 = StreamModule:append(Stream0, Code),
    State2 = State1#state{stream = Stream1},
    State3 = free_native_register(State2, Reg),
    State4 = free_native_register(State3, TempReg),
    {State4, MOVOffset, TempReg}.
-endif.

rewrite_cp_offset(
    #state{stream_module = StreamModule, stream = Stream0, offset = CodeOffset} = State0,
    RewriteOffset,
    TempReg
) ->
    NewOffset = StreamModule:offset(Stream0) - CodeOffset,
    CPValue = NewOffset bsl 2,
    NewMoveInstr = ?ASM:li(TempReg, CPValue),
    % We reserved 8 bytes (2 instructions) for the CP value
    % Pad with NOP if needed to maintain alignment
    PaddedInstr =
        case byte_size(NewMoveInstr) of
            2 ->
                <<NewMoveInstr/binary, (?ASM:nop())/binary, (?ASM:c_nop())/binary>>;
            4 ->
                <<NewMoveInstr/binary, (?ASM:nop())/binary>>;
            6 ->
                <<NewMoveInstr/binary, (?ASM:c_nop())/binary>>;
            8 ->
                NewMoveInstr
        end,
    Stream1 = StreamModule:replace(Stream0, RewriteOffset, PaddedInstr),
    %% Execution resumes here when the callee returns: registers are
    %% clobbered and, crucially, code is reachable again.
    State0#state{stream = Stream1, regs = jit_regs:invalidate_all(State0#state.regs)}.

set_bs(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} =
        State0,
    TermReg
) ->
    Avail = jit_regs:available_regs(Regs0),
    Temp = first_avail(Avail),
    {BaseReg1, Off1} = ?BS,
    I1 = ?STORE_WORD(BaseReg1, TermReg, Off1),
    I2 = ?ASM:li(Temp, 0),
    {BaseReg2, Off2} = ?BS_OFFSET,
    I3 = ?STORE_WORD(BaseReg2, Temp, Off2),
    Stream1 = StreamModule:append(Stream0, <<I1/binary, I2/binary, I3/binary>>),
    Regs1 = jit_regs:invalidate_reg(Regs0, Temp),
    State0#state{stream = Stream1, regs = Regs1}.

%% @doc Load ctx->bs, the binary the legacy bs_put_* opcodes fill in place.
get_bs(#state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State) ->
    Reg = first_avail(jit_regs:available_regs(Regs0)),
    {BaseReg, Off} = ?BS,
    I1 = array_load_code(Reg, BaseReg, Off, Reg),
    Stream1 = StreamModule:append(Stream0, I1),
    Regs1 = jit_regs:invalidate_reg(Regs0, Reg),
    {State#state{stream = Stream1, regs = jit_regs:alloc_reg(Regs1, reg_bit(Reg))}, Reg}.

%% @doc Load ctx->bs_offset, the bit offset the next segment is written at.
get_bs_offset(#state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State) ->
    Reg = first_avail(jit_regs:available_regs(Regs0)),
    {BaseReg, Off} = ?BS_OFFSET,
    I1 = array_load_code(Reg, BaseReg, Off, Reg),
    Stream1 = StreamModule:append(Stream0, I1),
    Regs1 = jit_regs:invalidate_reg(Regs0, Reg),
    {State#state{stream = Stream1, regs = jit_regs:alloc_reg(Regs1, reg_bit(Reg))}, Reg}.

%% @doc Store ctx->bs_offset after a segment has been written.
set_bs_offset(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State0, OffsetReg
) ->
    Scratch = first_avail(jit_regs:available_regs(Regs0) band (bnot reg_bit(OffsetReg))),
    {BaseReg, Off} = ?BS_OFFSET,
    I1 = array_store_code(BaseReg, OffsetReg, Off, Scratch),
    Stream1 = StreamModule:append(Stream0, I1),
    State0#state{stream = Stream1, regs = jit_regs:invalidate_reg(Regs0, Scratch)}.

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

    I2 = ?ASM:ret(),
    % Assume total size is 10 bytes (8-byte I1 + 2-byte c.ret)
    % If actual is 8 bytes (6-byte I1 + 2-byte c.ret), we'll pad with 2 bytes
    I1 = pc_relative_address(a0, 10),
    Prologue = <<I1/binary, I2/binary>>,
    ProloguePadded =
        case byte_size(Prologue) of
            10 -> Prologue;
            % 2-byte padding
            8 -> <<Prologue/binary, 16#FFFF:16>>
        end,
    LabelsTable = <<<<Label:16, Offset:32>> || {Label, Offset} <- SortedLabels>>,
    LinesTable = <<<<Line:16, Offset:32>> || {Line, Offset} <- SortedLines>>,
    Stream1 = StreamModule:append(
        Stream0,
        <<ProloguePadded/binary, (length(SortedLabels)):16, LabelsTable/binary,
            (length(SortedLines)):16, LinesTable/binary>>
    ),
    State#state{stream = Stream1}.

%% @doc Generate PC-relative address calculation using AUIPC + ADDI
%% This replaces the ARM-style 'adr' pseudo-instruction with native RISC-V instructions
pc_relative_address(Rd, 0) ->
    % Simple case: just get current PC
    ?ASM:auipc(Rd, 0);
pc_relative_address(Rd, Offset) ->
    % PC-relative address calculation
    % Split offset into upper 20 bits and lower 12 bits
    % AUIPC can represent offsets in range: (-524288 << 12) to (524287 << 12)
    % Combined with ADDI: (-524288 << 12) - 2048 to (524287 << 12) + 2047
    Lower = Offset band 16#FFF,
    % Sign extend lower 12 bits
    LowerSigned =
        if
            Lower >= 16#800 -> Lower - 16#1000;
            true -> Lower
        end,
    % Compute upper 20 bits, adjusting if lower is negative
    % Use arithmetic right shift (bsr) which preserves sign in Erlang
    Upper =
        if
            LowerSigned < 0 ->
                (Offset bsr 12) + 1;
            true ->
                Offset bsr 12
        end,
    % Validate that Upper is in valid range for AUIPC
    if
        Upper < -16#80000; Upper > 16#7FFFF ->
            error({offset_out_of_range, Offset, Upper, -16#80000, 16#7FFFF});
        true ->
            ok
    end,
    case {Upper, LowerSigned} of
        {0, 0} ->
            % Zero offset
            ?ASM:auipc(Rd, 0);
        {0, _} ->
            % Only lower bits needed: auipc + addi
            AuipcInstr = ?ASM:auipc(Rd, 0),
            AddiInstr = ?ASM:addi(Rd, Rd, LowerSigned),
            <<AuipcInstr/binary, AddiInstr/binary>>;
        {_, 0} ->
            % Only upper bits needed
            ?ASM:auipc(Rd, Upper);
        {_, _} ->
            % Both upper and lower bits
            AuipcInstr = ?ASM:auipc(Rd, Upper),
            AddiInstr = ?ASM:addi(Rd, Rd, LowerSigned),
            <<AuipcInstr/binary, AddiInstr/binary>>
    end.

%% Helper function to generate str instruction with y_reg offset, handling large offsets
str_y_reg(SrcReg, Y, _TempReg, _AvailableMask) when Y * ?WORD_SIZE_BYTES =< ?Y_OFFSET_LIMIT ->
    % Small offset - e is pinned, single store
    ?STORE_WORD(?E_REG, SrcReg, Y * ?WORD_SIZE_BYTES);
str_y_reg(SrcReg, Y, TempReg1, _AvailableMask) ->
    % Large offset - use register arithmetic with the temp register
    Offset = Y * ?WORD_SIZE_BYTES,
    I2 = ?ASM:li(TempReg1, Offset),
    I3 = ?ASM:add(TempReg1, TempReg1, ?E_REG),
    I4 = ?STORE_WORD(TempReg1, SrcReg, 0),
    <<I2/binary, I3/binary, I4/binary>>.

%% Helper function to generate ldr instruction with y_reg offset, handling large offsets
ldr_y_reg(DstReg, Y, _AvailableMask) when Y * ?WORD_SIZE_BYTES =< ?Y_OFFSET_LIMIT ->
    % Small offset - e is pinned, single load
    ?LOAD_WORD(DstReg, ?E_REG, Y * ?WORD_SIZE_BYTES);
ldr_y_reg(DstReg, Y, _AvailableMask) ->
    % Large offset - use DstReg for the address arithmetic
    Offset = Y * ?WORD_SIZE_BYTES,
    I2 = ?ASM:li(DstReg, Offset),
    I3 = ?ASM:add(DstReg, DstReg, ?E_REG),
    I4 = ?LOAD_WORD(DstReg, DstReg, 0),
    <<I2/binary, I3/binary, I4/binary>>.

%% Scratch-register orderings consumed by jit_backend_regs_impl.hrl. They must be
%% defined before that file is included by jit_riscv32 / jit_riscv64; since this
%% file is itself included earlier, defining them here suffices. first_avail uses
%% only the temporaries (t0-t6); mask_to_list additionally covers the argument
%% registers (a0-a7), which appear in used masks during calls.
-define(FIRST_AVAIL_REGS, [t6, t5, t4, t3, t2, t1, t0, a2, a1, a0]).
-define(MASK_TO_LIST_REGS, [t6, t5, t4, t3, t2, t1, t0, a7, a6, a5, a4, a3, a2, a1, a0]).
-define(JITSTATE_ARG_REG, jit_state).

reg_bit(a0) -> ?REG_BIT_A0;
reg_bit(a1) -> ?REG_BIT_A1;
reg_bit(a2) -> ?REG_BIT_A2;
reg_bit(a3) -> ?REG_BIT_A3;
reg_bit(a4) -> ?REG_BIT_A4;
reg_bit(a5) -> ?REG_BIT_A5;
reg_bit(a6) -> ?REG_BIT_A6;
reg_bit(a7) -> ?REG_BIT_A7;
reg_bit(t0) -> ?REG_BIT_T0;
reg_bit(t1) -> ?REG_BIT_T1;
reg_bit(t2) -> ?REG_BIT_T2;
reg_bit(t3) -> ?REG_BIT_T3;
reg_bit(t4) -> ?REG_BIT_T4;
reg_bit(t5) -> ?REG_BIT_T5;
reg_bit(t6) -> ?REG_BIT_T6;
reg_bit(s1) -> ?REG_BIT_S1;
reg_bit(s2) -> ?REG_BIT_S2;
reg_bit(s3) -> ?REG_BIT_S3;
reg_bit(s4) -> ?REG_BIT_S4.

regs_to_mask([]) -> 0;
regs_to_mask([ctx | T]) -> regs_to_mask(T);
regs_to_mask([imm | T]) -> regs_to_mask(T);
regs_to_mask([jit_state | T]) -> regs_to_mask(T);
regs_to_mask([offset | T]) -> regs_to_mask(T);
regs_to_mask([stack | T]) -> regs_to_mask(T);
regs_to_mask([Reg | T]) -> reg_bit(Reg) bor regs_to_mask(T).

%%-----------------------------------------------------------------------------
%% @doc Add a label at the current offset.
%% @end
%% @param State current backend state
%% @param Label the label number or reference
%% @return Updated backend state
%%-----------------------------------------------------------------------------
add_label(StateP, Label) ->
    %% Unknown predecessors may join here: pending stores not in the label's
    %% live-in mask are dead and get nop'd; those in the mask keep their store.
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} =
        State0 = pending_flush_label(StateP, Label),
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
add_label(
    #state{
        stream_module = StreamModule,
        stream = Stream0,
        jump_table_start = JumpTableStart,
        branches = Branches,
        labels = Labels,
        preset_labels = PresetLabels
    } = State,
    Label,
    LabelOffset
) when is_integer(Label) ->
    % Patch the jump table entry immediately (each entry is AUIPC + JALR,
    % 8 bytes). With preset labels the table was emitted final by jump_table0
    % and is never re-patched (labels are re-added -- OP_INT_CALL_END,
    % loop-residency hot entries -- so re-patching would rewrite flashed
    % content); the final equality with the preset is asserted in
    % update_branches.
    Stream1 =
        case PresetLabels of
            undefined ->
                PaddedEntry = jump_table_entry_code(JumpTableStart, Label, LabelOffset),
                StreamModule:replace(Stream0, JumpTableStart + Label * 8, PaddedEntry);
            _ ->
                Stream0
        end,

    % Eagerly patch any branches targeting this label
    {Stream2, RemainingBranches} = patch_branches_for_label(
        StreamModule,
        Stream1,
        Label,
        LabelOffset,
        Branches
    ),

    State1 = State#state{
        stream = Stream2, branches = RemainingBranches, labels = Labels#{Label => LabelOffset}
    },
    maybe_eager_resolve_flush(State1, Label);
add_label(#state{labels = Labels} = State, Label, Offset) ->
    State#state{labels = Labels#{Label => Offset}}.

%% @private
%% Eager-flush mode (emission pass of the two-pass flash compile, see
%% jit:compile_emit): resolve the forward fused branches targeting the label
%% that was just placed -- the sizing pass guarantees they fit -- then advance
%% the stream's flush horizon to the earliest still-pending write. Everything
%% below the horizon is final, bounding the RAM the flash stream holds.
maybe_eager_resolve_flush(#state{eager_flush = false} = State, _Label) ->
    State;
maybe_eager_resolve_flush(
    #state{
        stream_module = StreamModule,
        stream = Stream0,
        fused_branches = Fused0,
        labels = Labels,
        branches = Branches,
        regs = Regs,
        overflows = Overflows0
    } = State,
    Label
) ->
    {Targeting, Fused1} = lists:partition(fun(F) -> element(3, F) =:= Label end, Fused0),
    {Stream1, Overflows1} = resolve_fused_branches(
        StreamModule, Stream0, Targeting, Labels, jit_regs:available_regs(Regs), Overflows0
    ),
    PendingOffsets =
        [element(2, F) || F <- Fused1] ++
            [O || {O, _Type} <- lists:append(maps:values(Branches))],
    SafeOffset =
        case PendingOffsets of
            [] -> StreamModule:offset(Stream1);
            _ -> lists:min(PendingOffsets)
        end,
    Stream2 = StreamModule:flush_upto(Stream1, SafeOffset),
    State#state{stream = Stream2, fused_branches = Fused1, overflows = Overflows1}.

%% @private
%% Opt into eager resolution + flushing for streams that expose a controlled
%% flush horizon (jit:compile_emit calls this on the emission pass).
enable_eager_flush(#state{stream_module = StreamModule} = State) ->
    State#state{eager_flush = erlang:function_exported(StreamModule, flush_upto, 2)}.

%% @doc Record a type assertion for a VM x/y register. The assertion is
%% invalidated automatically by the same hooks that invalidate `regs` tracking
%% (writes to the VM register, C calls clobbering x regs, labels).
set_vm_record_type(#state{regs = Regs} = State, VmLoc, Type) ->
    State#state{regs = jit_regs:set_vm_type(Regs, VmLoc, Type)}.

%% @doc Look up the type assertion previously recorded for a VM x/y register.
get_vm_record_type(#state{regs = Regs}, VmLoc) ->
    jit_regs:get_vm_type(Regs, VmLoc).

%%-----------------------------------------------------------------------------
%% @doc Bump-allocate NWords terms from the context heap, returning a freshly
%% allocated register holding the pointer to the first allocated word. The
%% space is already reserved by the preceding test_heap/allocate (BEAM
%% bytecode guarantees it), so this is memory_heap_alloc inlined: no bounds
%% check, just a heap_ptr load, add and store.
%%
%% hp is not pinned on RISC-V, so the bump goes through ctx. With a second
%% register free the bumped value goes there and the sequence is three
%% instructions; otherwise the result register is bumped and undone, which
%% costs one more instruction but no register. add/3 and sub/3 materialize a
%% constant too large for addi, so any block size works.
%% @end
%%-----------------------------------------------------------------------------
%% A run of consecutive select_val values is a subtract and one unsigned
%% bound test, which is cheaper than the compare chain it replaces; the
%% unsigned compare is `bltu' (see if_block_cond above).
-spec supports_select_val_ranges() -> boolean().
supports_select_val_ranges() -> true.

%% Available heap memory in bytes (ctx->e - ctx->heap.heap_ptr) in a freshly
%% allocated register, for the inline test_heap.
%% OP_GET_LIST: load both cells of the cons into DISTINCT registers and track
%% each as its destination x register, so an immediately following read of
%% either is served from the register instead of reloading from memory (the
%% list walk in every tail-recursive traversal reads the tail right back).
%% RISC-V has no paired load, so the two loads stay two loads: the win here is
%% the tracking, not the fetch. Falls back to the one-temp form for y_reg/ptr
%% destinations, or when only one register is free.
get_list_head_tail(State0, {free, ListReg}, {x_reg, H}, {x_reg, T}) when
    is_integer(H), is_integer(T), H < ?MAX_REG, T < ?MAX_REG, H =/= T
->
    State1 = pending_elide_prev(pending_elide_prev(State0, H), T),
    #state{stream_module = StreamModule, regs = Regs0} = State1,
    Available = jit_regs:available_regs(Regs0),
    HeadReg = first_avail(Available),
    case Available band (bnot reg_bit(HeadReg)) of
        0 ->
            get_list_head_tail_generic(State1, ListReg, {x_reg, H}, {x_reg, T});
        Rest ->
            TailReg = first_avail(Rest),
            LoadH = array_load_code(
                HeadReg, ListReg, ?LIST_HEAD_INDEX * ?WORD_SIZE_BYTES, HeadReg
            ),
            LoadT = array_load_code(
                TailReg, ListReg, ?LIST_TAIL_INDEX * ?WORD_SIZE_BYTES, TailReg
            ),
            %% Each store is noted while it is the last instruction emitted, so
            %% pending_note_store records its own offset.
            {HeadBase, HeadOff} = ?X_REG(H),
            StoreH = ?STORE_WORD(HeadBase, HeadReg, HeadOff),
            StreamA = StreamModule:append(
                State1#state.stream, <<LoadH/binary, LoadT/binary, StoreH/binary>>
            ),
            StateA = pending_note_store(
                State1#state{stream = StreamA},
                H,
                StreamModule:offset(StreamA) - byte_size(StoreH)
            ),
            {TailBase, TailOff} = ?X_REG(T),
            StoreT = ?STORE_WORD(TailBase, TailReg, TailOff),
            StreamB = StreamModule:append(StateA#state.stream, StoreT),
            StateB = pending_note_store(
                StateA#state{stream = StreamB},
                T,
                StreamModule:offset(StreamB) - byte_size(StoreT)
            ),
            Regs1 = jit_regs:free_reg(StateB#state.regs, reg_bit(ListReg)),
            Regs2 = jit_regs:invalidate_vm_loc(Regs1, {x_reg, H}),
            Regs3 = jit_regs:invalidate_vm_loc(Regs2, {x_reg, T}),
            Regs4 = jit_regs:set_contents(Regs3, HeadReg, {x_reg, H}),
            Regs5 = jit_regs:set_contents(Regs4, TailReg, {x_reg, T}),
            StateB#state{regs = Regs5}
    end;
get_list_head_tail(State0, {free, ListReg}, HeadDest, TailDest) ->
    get_list_head_tail_generic(State0, ListReg, HeadDest, TailDest).

get_list_head_tail_generic(State0, ListReg, HeadDest, TailDest) ->
    State1 = move_array_element(State0, ListReg, ?LIST_HEAD_INDEX, HeadDest),
    State2 = free_native_register(State1, HeadDest),
    State3 = move_array_element(State2, ListReg, ?LIST_TAIL_INDEX, TailDest),
    State4 = free_native_register(State3, ListReg),
    free_native_register(State4, TailDest).

read_avail_heap_memory(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State
) ->
    Reg = first_avail(jit_regs:available_regs(Regs0)),
    I1 = ?LOAD_WORD(Reg, ?CTX_REG, ?HEAP_PTR_OFFSET),
    I2 = ?ASM:sub(Reg, ?E_REG, Reg),
    Stream1 = StreamModule:append(Stream0, <<I1/binary, I2/binary>>),
    Regs1 = jit_regs:invalidate_reg(Regs0, Reg),
    {State#state{stream = Stream1, regs = jit_regs:alloc_reg(Regs1, reg_bit(Reg))}, Reg}.

heap_bump_alloc(
    #state{stream_module = StreamModule, stream = Stream0, regs = Regs0} = State0, NWords
) ->
    Avail = jit_regs:available_regs(Regs0),
    Reg = first_avail(Avail),
    Bytes = NWords * ?WORD_SIZE_BYTES,
    Regs1 = jit_regs:alloc_reg(jit_regs:invalidate_reg(Regs0, Reg), reg_bit(Reg)),
    Load = ?LOAD_WORD(Reg, ?CTX_REG, ?HEAP_PTR_OFFSET),
    case Avail band (bnot reg_bit(Reg)) of
        Rest when Rest =/= 0, Bytes =< 16#7FF ->
            Temp = first_avail(Rest),
            Code = <<
                Load/binary,
                (?ASM:addi(Temp, Reg, Bytes))/binary,
                (?STORE_WORD(?CTX_REG, Temp, ?HEAP_PTR_OFFSET))/binary
            >>,
            {
                State0#state{
                    stream = StreamModule:append(Stream0, Code),
                    regs = jit_regs:invalidate_reg(Regs1, Temp)
                },
                Reg
            };
        _ ->
            State1 = State0#state{
                stream = StreamModule:append(Stream0, Load), regs = Regs1
            },
            State2 = add(State1, Reg, Bytes),
            State3 = State2#state{
                stream = StreamModule:append(
                    State2#state.stream, ?STORE_WORD(?CTX_REG, Reg, ?HEAP_PTR_OFFSET)
                )
            },
            {sub(State3, Reg, Bytes), Reg}
    end.
