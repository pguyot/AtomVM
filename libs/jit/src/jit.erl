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

-module(jit).

-export([
    stream/2,
    backend/3,
    beam_chunk_header/4,
    compile/9,
    compile_sizing/9,
    compile_emit/10,
    decode_value64/1
]).

% NIFs
-export([
    stream_module/0,
    backend_module/0,
    variant/0
]).

-export_type([
    stream/0
]).

-export([
    small_integer_bounds/1,
    is_small_integer_range/3,
    can_inline_div_guarded/4
]).

-compile([warnings_as_errors]).

-include("jit.hrl").

-include("default_atoms.hrl").
-include("opcodes.hrl").
-include("primitives.hrl").
-include("term.hrl").
-include("compact_term.hrl").

-ifdef(JIT_DWARF).
-compile({parse_transform, jit_dwarf_pt}).
-define(DWARF_LABEL(MMod, MSt, Label), MMod:dwarf_label(MSt, Label)).
-define(DWARF_FUNCTION(MMod, MSt, FunctionName, Arity),
    MMod:dwarf_function(MSt, (State0#state.atom_resolver)(FunctionName), Arity)
).
-define(DWARF_LINE(MMod, MSt, Line), MMod:dwarf_line(MSt, Line)).
-define(DWARF_VARIABLES(MMod, MSt, Vars), MMod:dwarf_variables(MSt, Vars)).
-else.
-define(DWARF_LABEL(_MMod, MSt, _Label), MSt).
-define(DWARF_FUNCTION(_MMod, MSt, _FunctionName, _Arity), MSt).
-define(DWARF_LINE(_MMod, MSt, _Line), MSt).
-define(DWARF_VARIABLES(_MMod, MSt, _Vars), MSt).
-endif.

% atomvm:profile_stop/0 native-code line tracking (see msacc.h). Independent
% of JIT_DWARF: this emits a real runtime store on every line boundary (see
% jit_aarch64:track_line/2), a per-line cost paid by every JIT-compiled
% module built this way, not just while profiling -- hence the separate,
% off-by-default gate (AVM_ENABLE_JIT_LINE_PROFILING in CMakeLists.txt).
-ifdef(JIT_LINE_PROFILING).
-define(TRACK_LINE(MMod, MSt, Line), MMod:track_line(MSt, Line)).
-else.
-define(TRACK_LINE(_MMod, MSt, _Line), MSt).
-endif.

-define(BOXED_FUN_SIZE, 3).
-define(FLOAT_SIZE_64, 2).
-define(FLOAT_SIZE_32, 3).

-define(INT32_MIN, -16#80000000).
-define(INT32_MAX, 16#7FFFFFFF).

-define(INT64_MIN, -16#8000000000000000).
-define(INT64_MAX, 16#7FFFFFFFFFFFFFFF).

-define(WAITING_TIMEOUT_EXPIRED, 2).

-define(BITSTRING_FLAG_LITTLE_ENDIAN, 16#2).
-define(BITSTRING_FLAG_SIGNED, 16#4).
-define(BITSTRING_FLAG_NATIVE_ENDIAN, 16#10).

%% Larger records are always copied: the code of the copy is skipped, and has to be
%% in the range of a branch
-define(MAX_REUSED_RECORD_SIZE, 128).
%% Largest number of operands that are loaded to native registers before a term is
%% built with them. The backends that have build_term/4 also need registers for the
%% words that they load between the stores.
-define(BUILD_TERM_MAX_LOADED, 8).

-record(state, {
    line_offsets :: [{integer(), integer()}],
    current_line :: integer() | undefined,
    labels_count :: pos_integer(),
    atom_resolver :: fun((integer()) -> atom()),
    literal_resolver :: fun((integer()) -> any()),
    type_resolver :: fun((integer()) -> any()),
    import_resolver :: fun((integer()) -> {atom(), atom(), non_neg_integer()}),
    debug_info_resolver :: fun(
        (integer()) -> [{binary(), {x, integer()} | {y, integer()} | {value, any()}}] | false
    ),
    record_resolver ::
        fun(
            (atom()) ->
                #{
                    index := non_neg_integer(),
                    fields := [atom()],
                    is_exported := boolean()
                }
                | undefined
        ),
    %% Per-VM-register "this register holds a record of known type" tracking
    %% lives in the backend's `jit_regs' state, keyed by VM x/y reg. It is set
    %% by OP_IS_NATIVE_RECORD via `MMod:set_vm_record_type/3' and consumed by
    %% OP_GET_RECORD_FIELD/ELEMENTS and OP_IS_RECORD_ACCESSIBLE via
    %% `MMod:get_vm_record_type/2'. Invalidation is automatic: the backend
    %% drops the entry alongside its `regs' tracking on any write to the VM
    %% register, on C calls that clobber x regs, and at labels.
    tail_cache :: tail_cache(),
    %% Whether the backend consumes jit_liveness label masks
    %% (set_live_masks/2): dirty x-cache store deferral and, where
    %% supported, loop-header residency.
    live_capable = false :: boolean(),
    %% Whether the backend implements loop-header register residency
    %% (supports_loop_residency/0): call_only blocks then open with a
    %% site-specific reconciliation and the whole-op op_call_last block is
    %% not re-enterable from another site (see OP_CALL_LAST).
    hot_capable = false :: boolean(),
    %% Dead moves from jit_liveness:analysis/1: byte offsets (relative to
    %% the opcode stream) of OP_MOVE ops whose x destination is provably
    %% never observed before being overwritten. emit_pass skips them
    %% entirely — smaller and faster code on every backend.
    dead_moves = #{} :: #{non_neg_integer() => true},
    %% Whether the register that has the continuation of the function has been loaded
    %% from the frame that the current instruction pops, see pop_continuation/4
    continuation_loaded = false :: boolean(),
    %% Mask of the x registers that are read from every label, from
    %% jit_liveness:analysis/1 (see live_at_label/3).
    live_masks = #{} :: #{non_neg_integer() => non_neg_integer()},
    %% Size of the opcode stream, to turn a match context tail size into
    %% the current opcode's byte offset.
    code_size = 0 :: non_neg_integer(),
    %% Byte offset of an OP_REMOVE_MESSAGE whose clause forwards the message it
    %% consumed (see forward_analysis/2), and whether the OP_SEND now being
    %% emitted is that clause's. Both are set from OP_LOOP_REC.
    forward_remove = none :: none | non_neg_integer(),
    forwarding = false :: boolean(),
    %% Whether the function has a stack frame at every label, from
    %% jit_liveness:analysis/1, and at the current opcode (see assert_frame/2).
    frame_states :: jit_liveness:frame_states(),
    frame = unknown :: jit_liveness:frame_state()
}).

-type tail_cache() :: #{tuple() => non_neg_integer()} | disabled.
-type stream() :: any().

%%-define(TRACE(Fmt, Args), io:format(Fmt, Args)).
-define(TRACE(Fmt, Args), ok).

tail_cache_find(_Key, disabled) ->
    false;
tail_cache_find(Key, TC) ->
    case TC of
        #{Key := Value} -> {Key, Value};
        _ -> false
    end.

tail_cache_store(_Key, _Value, disabled) -> disabled;
tail_cache_store(Key, Value, TC) -> TC#{Key => Value}.

%%-define(ASSERT_ALL_NATIVE_FREE(St), MMod:assert_all_native_free(St)).
%%-define(ASSERT(Expr), true = Expr).
-define(ASSERT_ALL_NATIVE_FREE(St), ok).
-define(ASSERT(Expr), ok).

%%-----------------------------------------------------------------------------
%% @param   LabelsCount number of labels
%% @param   Arch code for the architecture
%% @param   Variant code for the JIT variant
%% @param   ConstantsCounts numbers of atoms, imported functions and literals of
%%          the module, that the loader checks
%% @returns Beam chunk header
%% @doc     Create the beam chunk header for a single architecture/variant
%% @end
%%-----------------------------------------------------------------------------
-spec beam_chunk_header(
    non_neg_integer(), non_neg_integer(), non_neg_integer(), jit_constants:counts()
) -> binary().
beam_chunk_header(LabelsCount, Arch, Variant, ConstantsCounts) ->
    Info = <<
        LabelsCount:32,
        ?JIT_FORMAT_VERSION:16,
        1:16,
        Arch:16,
        Variant:16,
        0:32,
        (jit_constants:encode_counts(ConstantsCounts))/binary
    >>,
    <<(byte_size(Info)):32, Info/binary>>.

%% Current variant supposes any entry point (labels or continuation pointer)
%% has the following signature
%% Context *(*ModuleNativeEntryPoint)(Context *ctx, JITState *jit_state, const ModuleNativeInterface *p)
-spec compile(
    binary(),
    fun((pos_integer()) -> atom()),
    fun((non_neg_integer()) -> term()),
    fun((non_neg_integer()) -> term()),
    fun((non_neg_integer()) -> {atom(), atom(), non_neg_integer()}),
    fun((term()) -> term()),
    fun((atom()) -> map() | undefined),
    module(),
    term()
) -> {non_neg_integer(), term()}.
compile(
    CodeChunk,
    AtomResolver,
    LiteralResolver,
    TypeResolver,
    ImportResolver,
    DebugInfoResolver,
    RecordResolver,
    MMod,
    MSt0
) ->
    compile0(
        CodeChunk,
        AtomResolver,
        LiteralResolver,
        TypeResolver,
        ImportResolver,
        DebugInfoResolver,
        RecordResolver,
        MMod,
        MSt0,
        stream
    ).

%% Sizing pass of the two-pass flash compile: run the backtrack loop on a
%% counting stream (jit_stream_size) and return the converged forward
%% fused-branch size hints instead of the stream. Compilation is a pure
%% function of its input and the hints, so a subsequent compile_emit/10 with
%% these hints produces identical offsets and cannot overflow.
compile_sizing(
    CodeChunk,
    AtomResolver,
    LiteralResolver,
    TypeResolver,
    ImportResolver,
    DebugInfoResolver,
    RecordResolver,
    MMod,
    MSt0
) ->
    compile0(
        CodeChunk,
        AtomResolver,
        LiteralResolver,
        TypeResolver,
        ImportResolver,
        DebugInfoResolver,
        RecordResolver,
        MMod,
        MSt0,
        sizing
    ).

%% Emission pass of the two-pass flash compile: a single pass with the hints
%% from compile_sizing/9. The backend may flush eagerly (enable_eager_flush)
%% since no backtrack re-emit can be needed; any overflow is a hard error.
compile_emit(
    CodeChunk,
    AtomResolver,
    LiteralResolver,
    TypeResolver,
    ImportResolver,
    DebugInfoResolver,
    RecordResolver,
    MMod,
    MSt0,
    Hints
) ->
    compile0(
        CodeChunk,
        AtomResolver,
        LiteralResolver,
        TypeResolver,
        ImportResolver,
        DebugInfoResolver,
        RecordResolver,
        MMod,
        MSt0,
        {emit, Hints}
    ).

compile0(
    <<16:32, 0:32, OpcodeMax:32, LabelsCount:32, _FunctionsCount:32, Opcodes/binary>>,
    AtomResolver,
    LiteralResolver,
    TypeResolver,
    ImportResolver,
    DebugInfoResolver,
    RecordResolver,
    MMod,
    MSt0,
    Mode
) when OpcodeMax =< ?OPCODE_MAX ->
    LiveCapable = erlang:function_exported(MMod, set_live_masks, 2),
    HotCapable =
        erlang:function_exported(MMod, supports_loop_residency, 0) andalso
            MMod:supports_loop_residency(),
    %% Liveness pre-analysis (pass A) runs for every backend: the dead-move
    %% set lets emit_pass skip provably-unobservable moves entirely. The
    %% per-label masks additionally feed backends implementing pass B
    %% (deferred store elision, loop-header residency) via set_live_masks/2.
    {LiveMasks, CallTargets, DeadMoves, FrameStates} = jit_liveness:analysis(Opcodes),
    State0 = #state{
        live_capable = LiveCapable,
        hot_capable = HotCapable,
        dead_moves = DeadMoves,
        live_masks = LiveMasks,
        frame_states = FrameStates,
        code_size = byte_size(Opcodes),
        line_offsets = [],
        current_line = undefined,
        labels_count = LabelsCount,
        atom_resolver = AtomResolver,
        literal_resolver = LiteralResolver,
        type_resolver = TypeResolver,
        import_resolver = ImportResolver,
        debug_info_resolver = DebugInfoResolver,
        record_resolver = RecordResolver,
        tail_cache =
            case erlang:function_exported(MMod, supports_tail_cache, 0) of
                true ->
                    case MMod:supports_tail_cache() of
                        true -> #{};
                        false -> disabled
                    end;
                false ->
                    #{}
            end
    },
    %% Backends with the deferred x-register store elision get the
    %% per-label live-in masks from the pass-A analysis; a store to a dead
    %% x register can then be dropped when its value is only consumed from
    %% the register cache (see jit_liveness).
    MSt0b =
        case LiveCapable of
            true -> MMod:set_live_masks(MSt0, {LiveMasks, CallTargets});
            false -> MSt0
        end,
    %% The emission pass of the two-pass compile knows every final label
    %% offset from the sizing pass: give them to the backend before the jump
    %% table is emitted, so it can emit final (write-once) entries directly.
    MSt0c =
        case Mode of
            {emit, #{labels := PresetLabels}} when PresetLabels =/= undefined ->
                case erlang:function_exported(MMod, set_preset_labels, 2) of
                    true -> MMod:set_preset_labels(MSt0b, PresetLabels);
                    false -> MSt0b
                end;
            _ ->
                MSt0b
        end,
    MSt0d = MMod:jump_table(MSt0c, LabelsCount),
    %% Just after the jump table, where the loader finds them
    MSt1 =
        case erlang:function_exported(MMod, import_stubs, 1) of
            true -> MMod:import_stubs(MSt0d);
            false -> MSt0d
        end,
    case Mode of
        stream ->
            MSt4 = emit_finalize_loop(Opcodes, MMod, MSt1, State0, #{}, 0),
            {LabelsCount, MSt4};
        sizing ->
            Plan = sizing_loop(Opcodes, MMod, MSt1, State0, #{}, 0),
            {LabelsCount, Plan};
        {emit, Plan} ->
            MSt4 = emit_with_hints(Opcodes, MMod, MSt1, State0, Plan),
            {LabelsCount, MSt4}
    end;
compile0(
    <<16:32, 0:32, OpcodeMax:32, _LabelsCount:32, _FunctionsCount:32, _Opcodes/binary>>,
    _AtomResolver,
    _LiteralResolver,
    _TypeResolver,
    _ImportResolver,
    _DebugInfoResolver,
    _RecordResolver,
    _MMod,
    _MSt,
    _Mode
) ->
    error(badarg, [OpcodeMax]);
compile0(
    CodeChunk,
    _AtomResolver,
    _LiteralResolver,
    _TypeResolver,
    _ImportResolver,
    _DebugInfoResolver,
    _RecordResolver,
    _MMod,
    _MSt,
    _Mode
) ->
    error(badarg, [CodeChunk]).

%% Emit + finalize, with the buffered-stream backtrack loop. Backends that fuse
%% forward guard branches optimistically (see jump_to_label_cond) report any
%% that overflowed their reservation via take_overflows/1; we then re-emit from
%% the post-jump_table checkpoint (MSt1/State0 are pure terms) with those
%% branches pinned to the size they needed. An externally stateful stream
%% (mmap) additionally has its write cursor rewound to the checkpoint through
%% the backend's rewind_stream/2 before each re-emit; buffered streams need
%% nothing (the checkpoint term is the stream). Pinning only grows reservations
%% and the maximum form fits any distance, so this converges; MaxAttempts is a
%% backstop against a bug, never expected to bind. Backends without the hooks
%% run a single pass identical to the previous behaviour.
emit_finalize_loop(Opcodes, MMod, MSt1, State0, Hints, Attempt) ->
    emit_finalize_loop(Opcodes, MMod, MSt1, State0, Hints, Attempt, MMod:offset(MSt1)).

%% Sizing pass: identical convergence loop, but the result is the converged
%% hints map (the stream is a discarded counting stream).
sizing_loop(Opcodes, MMod, MSt1, State0, Hints, Attempt) ->
    sizing_loop(Opcodes, MMod, MSt1, State0, Hints, Attempt, MMod:offset(MSt1)).

sizing_loop(Opcodes, MMod, MSt1, State0, Hints, Attempt, CheckpointOffset) ->
    MSt1a =
        case Attempt > 0 andalso erlang:function_exported(MMod, rewind_stream, 2) of
            true -> MMod:rewind_stream(MSt1, CheckpointOffset);
            false -> MSt1
        end,
    MSt1b =
        case erlang:function_exported(MMod, set_branch_hints, 2) of
            true -> MMod:set_branch_hints(MSt1a, Hints);
            false -> MSt1a
        end,
    {State1, MSt2} = emit_pass(Opcodes, MMod, MSt1b, State0),
    MSt3 = finalize_pass(MMod, MSt2, State1),
    Overflows =
        case erlang:function_exported(MMod, take_overflows, 1) of
            true -> MMod:take_overflows(MSt3);
            false -> #{}
        end,
    MaxAttempts = 64,
    case map_size(Overflows) of
        0 ->
            %% The plan for the emission pass: the converged size hints, plus
            %% the final (BEAM-integer) label offsets when the backend can
            %% report them -- these let the emission pass emit final jump
            %% table entries directly (write-once) and flush eagerly.
            Labels =
                case erlang:function_exported(MMod, labels, 1) of
                    true ->
                        maps:filter(
                            fun(K, _) -> is_integer(K) end, MMod:labels(MSt3)
                        );
                    false ->
                        undefined
                end,
            #{hints => Hints, labels => Labels};
        _ when Attempt < MaxAttempts ->
            sizing_loop(
                Opcodes,
                MMod,
                MSt1,
                State0,
                maps:merge(Hints, Overflows),
                Attempt + 1,
                CheckpointOffset
            );
        _ ->
            error({jit_branch_relaxation_did_not_converge, Attempt, map_size(Overflows)})
    end.

%% Emission pass with the hints from a sizing pass: exactly one emission, no
%% backtrack possible. The backend may flush eagerly to a bounded-RAM stream
%% (enable_eager_flush); an overflow here means the sizing pass and this pass
%% diverged, which is a bug -- fail loudly rather than emit corrupt code.
emit_with_hints(Opcodes, MMod, MSt1, State0, #{hints := Hints} = Plan) ->
    MSt1a =
        case erlang:function_exported(MMod, set_branch_hints, 2) of
            true -> MMod:set_branch_hints(MSt1, Hints);
            false -> MSt1
        end,
    %% Eager flushing requires preset labels: jump-table entries are patched
    %% more than once during a plain emission (OP_INT_CALL_END re-adds label
    %% LabelsCount; loop-residency hot entries re-patch), so the flush horizon
    %% may only advance past the table when it was emitted final (write-once)
    %% from the sizing pass' label offsets.
    MSt1b =
        case
            maps:get(labels, Plan, undefined) =/= undefined andalso
                erlang:function_exported(MMod, enable_eager_flush, 1)
        of
            true -> MMod:enable_eager_flush(MSt1a);
            false -> MSt1a
        end,
    {State1, MSt2} = emit_pass(Opcodes, MMod, MSt1b, State0),
    MSt3 = finalize_pass(MMod, MSt2, State1),
    Overflows =
        case erlang:function_exported(MMod, take_overflows, 1) of
            true -> MMod:take_overflows(MSt3);
            false -> #{}
        end,
    case map_size(Overflows) of
        0 -> MMod:flush(MSt3);
        _ -> error({jit_emit_overflow_after_sizing, Overflows})
    end.

emit_finalize_loop(Opcodes, MMod, MSt1, State0, Hints, Attempt, CheckpointOffset) ->
    MSt1a =
        case Attempt > 0 andalso erlang:function_exported(MMod, rewind_stream, 2) of
            true -> MMod:rewind_stream(MSt1, CheckpointOffset);
            false -> MSt1
        end,
    MSt1b =
        case erlang:function_exported(MMod, set_branch_hints, 2) of
            true -> MMod:set_branch_hints(MSt1a, Hints);
            false -> MSt1a
        end,
    {State1, MSt2} = emit_pass(Opcodes, MMod, MSt1b, State0),
    MSt3 = finalize_pass(MMod, MSt2, State1),
    Overflows =
        case erlang:function_exported(MMod, take_overflows, 1) of
            true -> MMod:take_overflows(MSt3);
            false -> #{}
        end,
    MaxAttempts = 64,
    case map_size(Overflows) of
        0 ->
            MMod:flush(MSt3);
        _ when Attempt < MaxAttempts ->
            emit_finalize_loop(
                Opcodes,
                MMod,
                MSt1,
                State0,
                maps:merge(Hints, Overflows),
                Attempt + 1,
                CheckpointOffset
            );
        _ ->
            error({jit_branch_relaxation_did_not_converge, Attempt, map_size(Overflows)})
    end.

%% Whether the function has a stack frame decides where the address to return to
%% is. beam_validator guarantees what is expected here for the output of the
%% compiler: a mismatch is a bug of the analysis, and no code is better than
%% code that returns to the wrong place.
assert_frame(Expected, #state{frame = Frame}) when Frame =:= Expected; Frame =:= unknown ->
    ok;
assert_frame(Expected, #state{frame = Frame}) ->
    error({unexpected_stack_frame_state, Frame, Expected}).

%% Tell a backend that keeps the address to return to in a register whether the
%% function has a stack frame from here on. A label with an unknown state cannot
%% be reached: jit_liveness follows all the opcodes that are compiled here. The
%% address is then considered to be in the register, which costs a store.
set_frame_state(MMod, MSt, unknown) ->
    set_frame_state(MMod, MSt, frameless);
set_frame_state(MMod, MSt, Frame) ->
    case erlang:function_exported(MMod, set_frame_state, 2) of
        true -> MMod:set_frame_state(MSt, Frame);
        false -> MSt
    end.

%% The offset of an opcode, for a primitive or for code that is emitted later at
%% the module tail. Backends that implement set_frame_state/2 put the state of
%% the stack frame in it, and get it back with enter_site/3.
site_offset(MMod, MSt) ->
    case erlang:function_exported(MMod, site_offset, 1) of
        true -> MMod:site_offset(MSt);
        false -> MMod:offset(MSt)
    end.

%% What primitives expect for the offset of an opcode, for code that several
%% opcodes share. It is not always the offset that site_offset/2 returns: some
%% backends give the address.
move_site_to_native_register(MMod, MSt, SiteOffset) ->
    case erlang:function_exported(MMod, move_site_to_native_register, 2) of
        true -> MMod:move_site_to_native_register(MSt, SiteOffset);
        false -> MMod:move_to_native_register(MSt, SiteOffset)
    end.

enter_site(MMod, MSt, SiteOffset) ->
    case erlang:function_exported(MMod, enter_site, 2) of
        true -> MMod:enter_site(MSt, SiteOffset);
        false -> {MSt, undefined}
    end.

% 1
emit_pass(
    <<?OP_LABEL, Rest0/binary>>, MMod, MSt0, #state{frame_states = FrameStates} = State0
) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    {Label, Rest1} = decode_literal(Rest0),
    ?TRACE("OP_LABEL ~p\n", [Label]),
    MSt1 = ?DWARF_LABEL(MMod, MSt0, Label),
    MSt2 = MMod:add_label(MSt1, Label),
    ?ASSERT_ALL_NATIVE_FREE(MSt2),
    %% Record-type tracking lives in the backend's jit_regs state; the
    %% add_label above already cleared it alongside other per-register info.
    Frame = jit_liveness:frame_state(Label, FrameStates),
    MSt3 = set_frame_state(MMod, MSt2, Frame),
    emit_pass(Rest1, MMod, MSt3, State0#state{frame = Frame});
% 2
emit_pass(<<?OP_FUNC_INFO, Rest0/binary>>, MMod, MSt0, #state{tail_cache = TC} = State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    assert_frame(frameless, State0),
    {_ModuleAtomIndex, Rest1} = decode_atom(Rest0),
    {FunctionAtomIndex, Rest2} = decode_atom(Rest1),
    {Arity, Rest3} = decode_literal(Rest2),
    ?TRACE("OP_FUNC_INFO ~p, ~p, ~p\n", [_ModuleAtomIndex, FunctionAtomIndex, Arity]),
    Offset = site_offset(MMod, MSt0),
    {MSt1, OffsetReg} = move_site_to_native_register(MMod, MSt0, Offset),
    {MSt2, FunctionAtomIndexReg} = MMod:move_to_native_register(MSt1, FunctionAtomIndex),
    {MSt3, ArityReg} = MMod:move_to_native_register(MSt2, Arity),
    TailCacheKey =
        {call_primitive_last, ?PRIM_RAISE_ERROR_MFA, [OffsetReg, FunctionAtomIndexReg, ArityReg]},
    {MSt4, State1} =
        case tail_cache_find(TailCacheKey, TC) of
            false ->
                CacheOffset = MMod:offset(MSt3),
                MSt4a = MMod:call_primitive_last(MSt3, ?PRIM_RAISE_ERROR_MFA, [
                    ctx,
                    jit_state,
                    {free, OffsetReg},
                    {free, FunctionAtomIndexReg},
                    {free, ArityReg}
                ]),
                {MSt4a, State0#state{tail_cache = tail_cache_store(TailCacheKey, CacheOffset, TC)}};
            {TailCacheKey, CacheOffset} ->
                MSt4a = MMod:jump_to_offset(MSt3, CacheOffset),
                MSt4b = MMod:free_native_registers(MSt4a, [
                    OffsetReg, FunctionAtomIndexReg, ArityReg
                ]),
                {MSt4b, State0}
        end,
    MSt5 = ?DWARF_FUNCTION(MMod, MSt4, FunctionAtomIndex, Arity),
    ?ASSERT_ALL_NATIVE_FREE(MSt5),
    emit_pass(Rest3, MMod, MSt5, State1);
% 3
emit_pass(
    <<?OP_INT_CALL_END>>, MMod, MSt0, #state{labels_count = LabelsCount} = State
) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    ?TRACE("OP_INT_CALL_END\n", []),
    MSt1 = MMod:add_label(MSt0, LabelsCount),
    MSt2 = MMod:call_primitive_last(MSt1, ?PRIM_TERMINATE_CONTEXT, [
        ctx, jit_state
    ]),
    {State, MSt2};
% 4
emit_pass(<<?OP_CALL, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    assert_frame(framed, State0),
    {Arity, Rest1} = decode_literal(Rest0),
    {Label, Rest2} = decode_label(Rest1),
    ?TRACE("OP_CALL ~p, ~p\n", [Arity, Label]),
    MSt1 = MMod:call_or_schedule_next(MSt0, Label, live_at_label(Label, Arity, State0)),
    ?ASSERT_ALL_NATIVE_FREE(MSt1),
    emit_pass(Rest2, MMod, MSt1, State0);
% 5
emit_pass(
    <<?OP_CALL_LAST, Rest0/binary>>,
    MMod,
    MSt0,
    #state{tail_cache = TC, hot_capable = HotCapable} = State0
) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    assert_frame(framed, State0),
    {Arity, Rest1} = decode_literal(Rest0),
    {Label, Rest2} = decode_label(Rest1),
    {NWords, Rest3} = decode_literal(Rest2),
    ?TRACE("OP_CALL_LAST ~p, ~p, ~p\n", [Arity, Label, NWords]),
    Live = live_at_label(Label, Arity, State0),
    TailCacheKey0 = {op_call_last, NWords, Label},
    %% Backends with loop-header residency (set_live_masks) may open the
    %% call_only block with a site-specific register reconciliation; the
    %% whole-op block is then not re-enterable from another site. Only the
    %% inner {op_call_only, Label, Live} block is shared there — its entry is
    %% intercepted by the backend's jump_to_offset, which emits the
    %% reusing site's own reconciliation.
    case (not HotCapable) andalso tail_cache_find(TailCacheKey0, TC) of
        false ->
            Offset0 = MMod:offset(MSt0),
            {MSt2, State0a} = pop_frame(MMod, MSt0, NWords, State0),
            TailCacheKey1 = {op_call_only, Label, Live},
            TC0 =
                case HotCapable of
                    true -> TC;
                    false -> tail_cache_store(TailCacheKey0, Offset0, TC)
                end,
            case tail_cache_find(TailCacheKey1, TC) of
                false ->
                    Offset1 = MMod:offset(MSt2),
                    MSt3 = MMod:call_only_or_schedule_next(MSt2, Label, Live),
                    State1 = State0a#state{
                        tail_cache = tail_cache_store(TailCacheKey1, Offset1, TC0)
                    };
                {TailCacheKey1, Offset1} ->
                    MSt3 = MMod:jump_to_offset(MSt2, Offset1),
                    State1 = State0a#state{tail_cache = TC0}
            end;
        {TailCacheKey0, Offset0} ->
            MSt3 = MMod:jump_to_offset(MSt0, Offset0),
            State1 = State0
    end,
    ?ASSERT_ALL_NATIVE_FREE(MSt3),
    emit_pass(Rest3, MMod, MSt3, State1);
% 6
emit_pass(<<?OP_CALL_ONLY, Rest0/binary>>, MMod, MSt0, #state{tail_cache = TC} = State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    assert_frame(frameless, State0),
    {Arity, Rest1} = decode_literal(Rest0),
    {Label, Rest2} = decode_label(Rest1),
    ?TRACE("OP_CALL_ONLY ~p, ~p\n", [Arity, Label]),
    Live = live_at_label(Label, Arity, State0),
    TailCacheKey = {op_call_only, Label, Live},
    case tail_cache_find(TailCacheKey, TC) of
        false ->
            Offset = MMod:offset(MSt0),
            MSt1 = MMod:call_only_or_schedule_next(MSt0, Label, Live),
            State1 = State0#state{tail_cache = tail_cache_store(TailCacheKey, Offset, TC)};
        {TailCacheKey, Offset} ->
            MSt1 = MMod:jump_to_offset(MSt0, Offset),
            State1 = State0
    end,
    ?ASSERT_ALL_NATIVE_FREE(MSt1),
    emit_pass(Rest2, MMod, MSt1, State1);
% 7
emit_pass(<<?OP_CALL_EXT, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    assert_frame(framed, State0),
    {Arity, Rest1} = decode_literal(Rest0),
    {Index, Rest2} = decode_literal(Rest1),
    ?TRACE("OP_CALL_EXT ~p, ~p\n", [Arity, Index]),
    MSt1 = MMod:decrement_reductions_and_maybe_schedule_next(MSt0, live_args(Arity)),
    State1 = record_continuation_line(MMod, MSt1, State0),
    MSt2 = call_ext_with_cp(MMod, MSt1, Arity, Index, ?CALL_EXT_NO_DEALLOC_MFA),
    ?ASSERT_ALL_NATIVE_FREE(MSt2),
    emit_pass(Rest2, MMod, MSt2, State1);
% 8
emit_pass(<<?OP_CALL_EXT_LAST, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    assert_frame(framed, State0),
    {Arity, Rest1} = decode_literal(Rest0),
    {Index, Rest2} = decode_literal(Rest1),
    {NWords, Rest3} = decode_literal(Rest2),
    ?TRACE("OP_CALL_EXT_LAST ~p, ~p, ~p\n", [Arity, Index, NWords]),
    MSt1 = MMod:decrement_reductions_and_maybe_schedule_next(MSt0, live_args(Arity)),
    State1 = record_continuation_line(MMod, MSt1, State0),
    MSt2 = call_ext_last(MMod, MSt1, Arity, Index, NWords, State1),
    ?ASSERT_ALL_NATIVE_FREE(MSt2),
    emit_pass(Rest3, MMod, MSt2, State1);
% 9
emit_pass(<<?OP_BIF0, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    {Bif, Rest1} = decode_literal(Rest0),
    {MSt1, FuncPtr} = MMod:move_imported_bif_to_native_register(MSt0, Bif),
    {MSt2, Dest, Rest2} = decode_dest(Rest1, MMod, MSt1),
    ?TRACE("OP_BIF0 ~p, ~p\n", [Bif, Dest]),
    {MSt3, ResultReg} = MMod:call_func_ptr(MSt2, {free, FuncPtr}, [
        ctx
    ]),
    MSt4 = MMod:move_to_vm_register(MSt3, ResultReg, Dest),
    MSt5 = MMod:free_native_registers(MSt4, [Dest, ResultReg]),
    ?ASSERT_ALL_NATIVE_FREE(MSt5),
    emit_pass(Rest2, MMod, MSt5, State0);
% 10
emit_pass(<<?OP_BIF1, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    {FailLabel, Rest1} = decode_label(Rest0),
    {Bif, Rest2} = decode_literal(Rest1),
    {MSt1, FuncPtr} = MMod:move_imported_bif_to_native_register(MSt0, Bif),
    {MSt2, Arg, Rest3} = decode_compact_term(Rest2, MMod, MSt1, State0),
    {MSt3, Dest, Rest4} = decode_dest(Rest3, MMod, MSt2),
    ?TRACE("OP_BIF1 ~p, ~p, ~p, ~p\n", [FailLabel, Bif, Arg, Dest]),
    {MSt4, ResultReg} = MMod:call_func_ptr(MSt3, {free, FuncPtr}, [
        ctx, FailLabel, {free, Arg}
    ]),
    MSt5 = bif_faillabel_test(FailLabel, MMod, MSt4, {free, ResultReg}, {free, Dest}),
    ?ASSERT_ALL_NATIVE_FREE(MSt5),
    emit_pass(Rest4, MMod, MSt5, State0);
% 11
emit_pass(
    <<?OP_BIF2, Rest0/binary>>, MMod, MSt0, #state{import_resolver = ImportResolver} = State0
) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    {FailLabel, Rest1} = decode_label(Rest0),
    {Bif, Rest2} = decode_literal(Rest1),
    {BifModule, BifFunName, 2} = ImportResolver(Bif),
    {MSt1, Arg1, Rest3} = decode_exact_operand(Rest2, MMod, MSt0, State0),
    {MSt2, Arg2, Rest4} = decode_exact_operand(Rest3, MMod, MSt1, State0),
    {MSt3, Dest, Rest5} = decode_dest(Rest4, MMod, MSt2),
    ?TRACE("OP_BIF2 ~p, ~p (~p:~p/2), ~p, ~p, ~p\n", [
        FailLabel, Bif, BifModule, BifFunName, Arg1, Arg2, Dest
    ]),
    MSt4 = op_bif2(MMod, MSt3, FailLabel, BifModule, BifFunName, Bif, Arg1, Arg2, Dest),
    ?ASSERT_ALL_NATIVE_FREE(MSt4),
    emit_pass(Rest5, MMod, MSt4, State0);
% 12
emit_pass(<<?OP_ALLOCATE, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    assert_frame(frameless, State0),
    {StackNeed, Rest1} = decode_literal(Rest0),
    {Live, Rest2} = decode_literal(Rest1),
    ?TRACE("OP_ALLOCATE ~p, ~p\n", [StackNeed, Live]),
    {MSt1, Rest3} = op_allocate(MMod, MSt0, StackNeed, 0, Live, Rest2, State0),
    ?ASSERT_ALL_NATIVE_FREE(MSt1),
    emit_pass(Rest3, MMod, MSt1, State0#state{frame = framed});
% 13
emit_pass(<<?OP_ALLOCATE_HEAP, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    assert_frame(frameless, State0),
    {StackNeed, Rest1} = decode_literal(Rest0),
    {HeapNeed, Rest2} = decode_allocator_list(MMod, Rest1),
    {Live, Rest3} = decode_literal(Rest2),
    ?TRACE("OP_ALLOCATE_HEAP ~p, ~p, ~p\n", [StackNeed, HeapNeed, Live]),
    {MSt1, Rest4} = op_allocate(MMod, MSt0, StackNeed, HeapNeed, Live, Rest3, State0),
    ?ASSERT_ALL_NATIVE_FREE(MSt1),
    emit_pass(Rest4, MMod, MSt1, State0#state{frame = framed});
% 16
emit_pass(<<?OP_TEST_HEAP, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    {HeapNeed, Rest1} = decode_allocator_list(MMod, Rest0),
    {Live, Rest2} = decode_literal(Rest1),
    ?TRACE("OP_TEST_HEAP ~p, ~p\n", [HeapNeed, Live]),
    MSt2 = op_test_heap(MMod, MSt0, HeapNeed, Live),
    ?ASSERT_ALL_NATIVE_FREE(MSt2),
    emit_pass(Rest2, MMod, MSt2, State0);
% 18
emit_pass(<<?OP_DEALLOCATE, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    assert_frame(framed, State0),
    {NWords, Rest1} = decode_literal(Rest0),
    ?TRACE("OP_DEALLOCATE ~p\n", [NWords]),
    %% Heap fragments are not merged here, see op_allocate/5.
    {MSt1, State1} = pop_frame(MMod, MSt0, NWords, State0),
    MSt2 = set_frame_state(MMod, MSt1, frameless),
    ?ASSERT_ALL_NATIVE_FREE(MSt2),
    emit_pass(Rest1, MMod, MSt2, State1#state{frame = frameless});
% 19
emit_pass(<<?OP_RETURN, Rest/binary>>, MMod, MSt0a, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0a),
    assert_frame(frameless, State0),
    ?TRACE("OP_RETURN\n", []),
    %% Control leaves here without passing through a label, so the deferred-store
    %% window never ends and every store in it survives -- including stores to
    %% registers no caller may read. Only x0 is live across a return, so end the
    %% window explicitly with that live-out set and let the rest go.
    MSt0 =
        case erlang:function_exported(MMod, pending_flush_mask, 2) of
            true -> MMod:pending_flush_mask(MSt0a, 1);
            false -> MSt0a
        end,
    {MSt1, State1} =
        case erlang:function_exported(MMod, return_to_caller, 1) of
            true -> {MMod:return_to_caller(MSt0), State0};
            false -> op_return(MMod, MSt0, State0)
        end,
    ?ASSERT_ALL_NATIVE_FREE(MSt1),
    emit_pass(Rest, MMod, MSt1, State1);
% 20
emit_pass(<<?OP_SEND, Rest/binary>>, MMod, MSt0, #state{forwarding = Forwarding} = State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    Prim =
        case Forwarding of
            true ->
                ?TRACE("OP_SEND (forwarding the block)\n", []),
                ?PRIM_FORWARD_MESSAGE;
            false ->
                ?TRACE("OP_SEND\n", []),
                ?PRIM_SEND
        end,
    {MSt1, ResultReg} = MMod:call_primitive(MSt0, Prim, [
        ctx, jit_state
    ]),
    MSt2 = handle_error_if({'(bool)', {free, ResultReg}, '==', false}, MMod, MSt1),
    ?ASSERT_ALL_NATIVE_FREE(MSt2),
    emit_pass(Rest, MMod, MSt2, State0#state{forwarding = false});
% 21
emit_pass(
    <<?OP_REMOVE_MESSAGE, Rest/binary>>,
    MMod,
    MSt0,
    #state{forward_remove = ForwardRemove, code_size = CodeSize} = State0
) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    Forwarding =
        ForwardRemove =/= none andalso
            ForwardRemove =:= CodeSize - byte_size(Rest) - 1,
    ?TRACE("OP_REMOVE_MESSAGE~s\n", [
        case Forwarding of
            true -> " (keeping the block to forward)";
            false -> ""
        end
    ]),
    {MSt1, Reg1} = MMod:call_primitive(MSt0, ?PRIM_CANCEL_TIMEOUT, [
        ctx
    ]),
    MSt2 = MMod:free_native_registers(MSt1, [Reg1]),
    {MSt3, ResultReg} = MMod:call_primitive(MSt2, ?PRIM_PROCESS_SIGNAL_MESSAGES, [
        ctx, jit_state
    ]),
    MSt4 = MMod:return_if_not_equal_to_ctx(MSt3, {free, ResultReg}),
    RemovePrim =
        case Forwarding of
            true -> ?PRIM_REMOVE_MESSAGE_KEEP;
            false -> ?PRIM_MAILBOX_REMOVE_MESSAGE
        end,
    {MSt5, Reg2} = MMod:call_primitive(MSt4, RemovePrim, [
        ctx
    ]),
    MSt6 = MMod:free_native_registers(MSt5, [Reg2]),
    ?ASSERT_ALL_NATIVE_FREE(MSt6),
    emit_pass(Rest, MMod, MSt6, State0#state{forwarding = Forwarding});
% 22
emit_pass(<<?OP_TIMEOUT, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    ?TRACE("OP_TIMEOUT\n", []),
    {MSt1, ResultReg} = MMod:call_primitive(MSt0, ?PRIM_TIMEOUT, [
        ctx
    ]),
    MSt2 = MMod:free_native_registers(MSt1, [ResultReg]),
    ?ASSERT_ALL_NATIVE_FREE(MSt2),
    emit_pass(Rest0, MMod, MSt2, State0);
% 23
emit_pass(<<?OP_LOOP_REC, Rest0/binary>>, MMod, MSt0, #state{code_size = CodeSize} = State00) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    State0 = State00#state{
        forward_remove = forward_analysis(
            <<?OP_LOOP_REC, Rest0/binary>>, CodeSize
        )
    },
    {Label, Rest1} = decode_label(Rest0),
    {MSt1, ResultReg} = MMod:call_primitive(MSt0, ?PRIM_PROCESS_SIGNAL_MESSAGES, [
        ctx, jit_state
    ]),
    MSt2 = MMod:return_if_not_equal_to_ctx(MSt1, {free, ResultReg}),
    {MSt3, Dest, Rest2} = decode_compact_term(Rest1, MMod, MSt2, State0),
    ?TRACE("OP_LOOP_REC ~p, ~p\n", [Label, Dest]),
    {MSt4, PeekResult} = MMod:call_primitive(MSt3, ?PRIM_MAILBOX_PEEK, [ctx]),
    MSt5 = cond_jump_to_label({PeekResult, '==', 0}, Label, MMod, MSt4),
    MSt6 = MMod:move_to_vm_register(MSt5, PeekResult, Dest),
    MSt7 = MMod:free_native_registers(MSt6, [PeekResult, Dest]),
    ?ASSERT_ALL_NATIVE_FREE(MSt7),
    emit_pass(Rest2, MMod, MSt7, State0);
% 24
emit_pass(<<?OP_LOOP_REC_END, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    {Label, Rest1} = decode_label(Rest0),
    ?TRACE("OP_LOOP_REC_END ~p\n", [Label]),
    {MSt1, ResultReg} = MMod:call_primitive(MSt0, ?PRIM_PROCESS_SIGNAL_MESSAGES, [
        ctx, jit_state
    ]),
    MSt2 = MMod:return_if_not_equal_to_ctx(MSt1, {free, ResultReg}),
    {MSt3, Reg1} = MMod:call_primitive(MSt2, ?PRIM_MAILBOX_NEXT, [
        ctx
    ]),
    MSt4 = MMod:free_native_registers(MSt3, [Reg1]),
    MSt5 = MMod:jump_to_label(MSt4, Label),
    ?ASSERT_ALL_NATIVE_FREE(MSt5),
    emit_pass(Rest1, MMod, MSt5, State0);
% 25
emit_pass(<<?OP_WAIT, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    {Label, Rest1} = decode_label(Rest0),
    ?TRACE("OP_WAIT ~p\n", [Label]),
    MSt1 = MMod:set_continuation_to_label(MSt0, Label),
    MSt2 = MMod:call_primitive_last(MSt1, ?PRIM_SCHEDULE_WAIT_CP, [ctx, jit_state]),
    ?ASSERT_ALL_NATIVE_FREE(MSt2),
    emit_pass(Rest1, MMod, MSt2, State0);
% 26
emit_pass(<<?OP_WAIT_TIMEOUT, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    {Label, Rest1} = decode_label(Rest0),
    {MSt1, OffsetRef0} = MMod:set_continuation_to_offset(MSt0),
    {MSt2, Timeout, Rest2} = decode_compact_term(Rest1, MMod, MSt1, State0),
    ?TRACE("OP_WAIT_TIMEOUT ~p, ~p\n", [Label, Timeout]),
    MSt3 = MMod:call_primitive_last(MSt2, ?PRIM_WAIT_TIMEOUT, [
        ctx, jit_state, {free, Timeout}, Label
    ]),
    MSt4 = MMod:add_label(MSt3, OffsetRef0),
    MSt5 = MMod:continuation_entry_point(MSt4),
    {MSt6, ResultReg0} = MMod:call_primitive(MSt5, ?PRIM_PROCESS_SIGNAL_MESSAGES, [
        ctx, jit_state
    ]),
    MSt7 = MMod:return_if_not_equal_to_ctx(MSt6, {free, ResultReg0}),
    {MSt8, ResultReg1} = MMod:call_primitive(MSt7, ?PRIM_CONTEXT_GET_FLAGS, [
        ctx, ?WAITING_TIMEOUT_EXPIRED
    ]),
    MSt9 = MMod:if_block(MSt8, {{free, ResultReg1}, '==', 0}, fun(BlockSt) ->
        MMod:call_primitive_last(BlockSt, ?PRIM_WAIT_TIMEOUT_TRAP_HANDLER, [
            ctx, jit_state, Label
        ])
    end),
    ?ASSERT_ALL_NATIVE_FREE(MSt9),
    emit_pass(Rest2, MMod, MSt9, State0);
% 39
emit_pass(<<?OP_IS_LT, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    {Label, Rest1} = decode_label(Rest0),
    {MSt1, Arg1, Rest2} = decode_typed_compact_term(Rest1, MMod, MSt0, State0),
    {MSt2, Arg2, Rest3} = decode_typed_compact_term(Rest2, MMod, MSt1, State0),
    ?TRACE("OP_IS_LT ~p, ~p, ~p\n", [Label, Arg1, Arg2]),
    MSt5 = op_is_lt(MMod, MSt2, Label, Arg1, Arg2),
    ?ASSERT_ALL_NATIVE_FREE(MSt5),
    emit_pass(Rest3, MMod, MSt5, State0);
% 40
emit_pass(<<?OP_IS_GE, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    {Label, Rest1} = decode_label(Rest0),
    {MSt1, Arg1, Rest2} = decode_typed_compact_term(Rest1, MMod, MSt0, State0),
    {MSt2, Arg2, Rest3} = decode_typed_compact_term(Rest2, MMod, MSt1, State0),
    ?TRACE("OP_IS_GE ~p, ~p, ~p\n", [Label, Arg1, Arg2]),
    MSt5 = op_is_ge(MMod, MSt2, Label, Arg1, Arg2),
    ?ASSERT_ALL_NATIVE_FREE(MSt5),
    emit_pass(Rest3, MMod, MSt5, State0);
% 41
emit_pass(<<?OP_IS_EQUAL, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    {Label, Rest1} = decode_label(Rest0),
    {MSt1, Arg1, Rest2} = decode_typed_compact_term(Rest1, MMod, MSt0, State0),
    {MSt2, Arg2, Rest3} = decode_typed_compact_term(Rest2, MMod, MSt1, State0),
    ?TRACE("OP_IS_EQUAL ~p, ~p, ~p\n", [Label, Arg1, Arg2]),
    MSt5 = op_is_equal(MMod, MSt2, Label, Arg1, Arg2),
    ?ASSERT_ALL_NATIVE_FREE(MSt5),
    emit_pass(Rest3, MMod, MSt5, State0);
% 42
emit_pass(<<?OP_IS_NOT_EQUAL, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    {Label, Rest1} = decode_label(Rest0),
    {MSt1, Arg1, Rest2} = decode_typed_compact_term(Rest1, MMod, MSt0, State0),
    {MSt2, Arg2, Rest3} = decode_typed_compact_term(Rest2, MMod, MSt1, State0),
    ?TRACE("OP_IS_NOT_EQUAL ~p, ~p, ~p\n", [Label, Arg1, Arg2]),
    MSt5 = op_is_not_equal(MMod, MSt2, Label, Arg1, Arg2),
    ?ASSERT_ALL_NATIVE_FREE(MSt5),
    emit_pass(Rest3, MMod, MSt5, State0);
% 43
emit_pass(<<?OP_IS_EQ_EXACT, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    {Label, Rest1} = decode_label(Rest0),
    {MSt1, Arg1, Rest2} = decode_exact_operand(Rest1, MMod, MSt0, State0),
    {MSt2, Arg2, Rest3} = decode_exact_operand(Rest2, MMod, MSt1, State0),
    ?TRACE("OP_IS_EQ_EXACT ~p, ~p, ~p\n", [Label, Arg1, Arg2]),
    MSt5 = op_is_eq_exact(MMod, MSt2, Label, Arg1, Arg2),
    ?ASSERT_ALL_NATIVE_FREE(MSt5),
    emit_pass(Rest3, MMod, MSt5, State0);
% 44
emit_pass(<<?OP_IS_NOT_EQ_EXACT, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    {Label, Rest1} = decode_label(Rest0),
    {MSt1, Arg1, Rest2} = decode_exact_operand(Rest1, MMod, MSt0, State0),
    {MSt2, Arg2, Rest3} = decode_exact_operand(Rest2, MMod, MSt1, State0),
    ?TRACE("OP_IS_NOT_EQ_EXACT ~p, ~p, ~p\n", [Label, Arg1, Arg2]),
    MSt5 = op_is_not_eq_exact(MMod, MSt2, Label, Arg1, Arg2),
    ?ASSERT_ALL_NATIVE_FREE(MSt5),
    emit_pass(Rest3, MMod, MSt5, State0);
% 45
emit_pass(<<?OP_IS_INTEGER, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    {Label, Rest1} = decode_label(Rest0),
    {MSt1, Arg1, Rest2} = decode_compact_term(Rest1, MMod, MSt0, State0),
    ?TRACE("OP_IS_INTEGER ~p, ~p\n", [Label, Arg1]),
    MSt2 = verify_is_any_integer({free, Arg1}, Label, MMod, MSt1),
    ?ASSERT_ALL_NATIVE_FREE(MSt2),
    emit_pass(Rest2, MMod, MSt2, State0);
% 46
emit_pass(<<?OP_IS_FLOAT, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    {Label, Rest1} = decode_label(Rest0),
    {MSt1, Arg1, Rest2} = decode_compact_term(Rest1, MMod, MSt0, State0),
    ?TRACE("OP_IS_FLOAT ~p, ~p\n", [Label, Arg1]),
    MSt2 = verify_is_boxed_with_tag(Label, {free, Arg1}, ?TERM_BOXED_FLOAT, MMod, MSt1),
    ?ASSERT_ALL_NATIVE_FREE(MSt2),
    emit_pass(Rest2, MMod, MSt2, State0);
% 47
emit_pass(<<?OP_IS_NUMBER, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    {Label, Rest1} = decode_label(Rest0),
    {MSt1, Arg1, Rest2} = decode_compact_term(Rest1, MMod, MSt0, State0),
    ?TRACE("OP_IS_NUMBER ~p, ~p\n", [Label, Arg1]),
    MSt2 = verify_is_immediate_or_boxed(
        {free, Arg1},
        ?TERM_INTEGER_TAG,
        ?TERM_BOXED_TAG_MASK_INTEGER_OR_FLOAT,
        ?TERM_BOXED_TAG_POSITIVE_INTEGER_OR_FLOAT,
        Label,
        MMod,
        MSt1
    ),
    ?ASSERT_ALL_NATIVE_FREE(MSt2),
    emit_pass(Rest2, MMod, MSt2, State0);
% 48
emit_pass(<<?OP_IS_ATOM, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    {Label, Rest1} = decode_label(Rest0),
    {MSt1, Arg1, Rest2} = decode_compact_term(Rest1, MMod, MSt0, State0),
    ?TRACE("OP_IS_ATOM ~p, ~p\n", [Label, Arg1]),
    {MSt2, Reg} = MMod:move_to_native_register(MSt1, Arg1),
    MSt3 = cond_jump_to_label(
        {{free, Reg}, '&', ?TERM_IMMED2_TAG_MASK, '!=', ?TERM_IMMED2_ATOM},
        Label,
        MMod,
        MSt2
    ),
    ?ASSERT_ALL_NATIVE_FREE(MSt3),
    emit_pass(Rest2, MMod, MSt3, State0);
% 49
emit_pass(<<?OP_IS_PID, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    {Label, Rest1} = decode_label(Rest0),
    {MSt1, Arg1, Rest2} = decode_compact_term(Rest1, MMod, MSt0, State0),
    ?TRACE("OP_IS_PID ~p, ~p\n", [Label, Arg1]),
    MSt2 = verify_is_immediate_or_boxed(
        {free, Arg1}, ?TERM_PID_TAG, ?TERM_BOXED_EXTERNAL_PID, Label, MMod, MSt1
    ),
    ?ASSERT_ALL_NATIVE_FREE(MSt2),
    emit_pass(Rest2, MMod, MSt2, State0);
% 50
emit_pass(<<?OP_IS_REFERENCE, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    {Label, Rest1} = decode_label(Rest0),
    {MSt1, Arg1, Rest2} = decode_compact_term(Rest1, MMod, MSt0, State0),
    ?TRACE("OP_IS_REFERENCE ~p, ~p\n", [Label, Arg1]),
    {MSt2, Op, Own} = test_operand(MMod, MSt1, Arg1),
    MSt3a = cond_jump_to_label(
        {Op, '&', ?TERM_PRIMARY_MASK, '!=', ?TERM_PRIMARY_BOXED}, Label, MMod, MSt2
    ),
    {MSt4, Reg} = untag_after_test(MMod, MSt3a, Op, Own, Arg1),
    MSt5 = MMod:move_array_element(MSt4, Reg, 0, Reg),
    {MSt6, Reg} = MMod:and_(MSt5, {free, Reg}, ?TERM_BOXED_TAG_MASK),
    MSt7 = cond_jump_to_label(
        {'and', [{Reg, '!=', ?TERM_BOXED_REF}, {Reg, '!=', ?TERM_BOXED_EXTERNAL_REF}]},
        Label,
        MMod,
        MSt6
    ),
    MSt8 = MMod:free_native_registers(MSt7, [Reg]),
    ?ASSERT_ALL_NATIVE_FREE(MSt8),
    emit_pass(Rest2, MMod, MSt8, State0);
% 51
emit_pass(<<?OP_IS_PORT, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    {Label, Rest1} = decode_label(Rest0),
    {MSt1, Arg1, Rest2} = decode_compact_term(Rest1, MMod, MSt0, State0),
    ?TRACE("OP_IS_PORT ~p, ~p\n", [Label, Arg1]),
    MSt2 = verify_is_immediate_or_boxed(
        {free, Arg1}, ?TERM_PORT_TAG, ?TERM_BOXED_EXTERNAL_PORT, Label, MMod, MSt1
    ),
    ?ASSERT_ALL_NATIVE_FREE(MSt2),
    emit_pass(Rest2, MMod, MSt2, State0);
% 52
emit_pass(<<?OP_IS_NIL, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    {Label, Rest1} = decode_label(Rest0),
    {MSt1, Arg1, Rest2} = decode_compact_term(Rest1, MMod, MSt0, State0),
    ?TRACE("OP_IS_NIL ~p, ~p\n", [Label, Arg1]),
    %% Test the value where it already lives when the backend can: copying it
    %% into a scratch first only to compare it leaves the copy dead, since a
    %% compare does not write its operand.
    {MSt2, Op, Own} = single_test_operand(MMod, MSt1, Arg1),
    MSt3 = cond_jump_to_label(
        {test_operand_arg(Op, Own), '!=', ?TERM_NIL}, Label, MMod, MSt2
    ),
    ?ASSERT_ALL_NATIVE_FREE(MSt3),
    emit_pass(Rest2, MMod, MSt3, State0);
% 53
emit_pass(<<?OP_IS_BINARY, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    {Label, Rest1} = decode_label(Rest0),
    {MSt1, Arg1, Rest2} = decode_compact_term(Rest1, MMod, MSt0, State0),
    ?TRACE("OP_IS_BINARY ~p, ~p\n", [Label, Arg1]),
    MSt2 = verify_is_bitstring(Arg1, Label, MMod, MSt1),
    {MSt4, Reg} = boxed_ptr_to_native_register(MMod, MSt2, Arg1),
    {MSt5, TagReg} = MMod:get_array_element(MSt4, Reg, 0),
    {MSt6, TagReg} = MMod:and_(MSt5, {free, TagReg}, ?TERM_BOXED_TAG_MASK),
    %% is_binary/1 is false for a non-byte-aligned bitstring
    MSt7 = MMod:if_block(MSt6, {{free, TagReg}, '==', ?TERM_BOXED_SUB_BINARY}, fun(BSt0) ->
        {BSt1, OffsetReg} = MMod:get_array_element(BSt0, Reg, 2),
        cond_jump_to_label({{free, OffsetReg}, '&', 16#7, '!=', 0}, Label, MMod, BSt1)
    end),
    MSt8 = MMod:free_native_registers(MSt7, [Reg]),
    ?ASSERT_ALL_NATIVE_FREE(MSt8),
    emit_pass(Rest2, MMod, MSt8, State0);
% 55
emit_pass(<<?OP_IS_LIST, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    {Label, Rest1} = decode_label(Rest0),
    {MSt1, Arg1, Rest2} = decode_compact_term(Rest1, MMod, MSt0, State0),
    ?TRACE("OP_IS_LIST ~p, ~p\n", [Label, Arg1]),
    {MSt2, Op, Own} = single_test_operand(MMod, MSt1, Arg1),
    MSt3 = cond_jump_to_label(
        {'and', [
            {Op, '!=', ?TERM_NIL},
            {test_operand_arg(Op, Own), '&', ?TERM_PRIMARY_MASK, '!=', ?TERM_PRIMARY_LIST}
        ]},
        Label,
        MMod,
        MSt2
    ),
    ?ASSERT_ALL_NATIVE_FREE(MSt3),
    emit_pass(Rest2, MMod, MSt3, State0);
% 56
emit_pass(<<?OP_IS_NONEMPTY_LIST, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    {Label, Rest1} = decode_label(Rest0),
    {MSt1, Arg1, Rest2} = decode_compact_term(Rest1, MMod, MSt0, State0),
    ?TRACE("OP_IS_NONEMPTY_LIST ~p, ~p\n", [Label, Arg1]),
    {MSt2, Op, Own} = single_test_operand(MMod, MSt1, Arg1),
    MSt3 = cond_jump_to_label(
        {test_operand_arg(Op, Own), '&', ?TERM_PRIMARY_MASK, '!=', ?TERM_PRIMARY_LIST},
        Label,
        MMod,
        MSt2
    ),
    ?ASSERT_ALL_NATIVE_FREE(MSt3),
    emit_pass(Rest2, MMod, MSt3, State0);
% 57
emit_pass(<<?OP_IS_TUPLE, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    {Label, Rest1} = decode_label(Rest0),
    {MSt1, Arg1, Rest2} = decode_compact_term(Rest1, MMod, MSt0, State0),
    ?TRACE("OP_IS_TUPLE ~p, ~p\n", [Label, Arg1]),
    case try_fuse_tuple_ops(Rest2, Arg1, Label, MMod, MSt1) of
        {fused, MStFused, RestFused} ->
            emit_pass(RestFused, MMod, MStFused, State0);
        not_fused ->
            MSt2 = verify_is_boxed_with_tag(Label, {free, Arg1}, ?TERM_BOXED_TUPLE, MMod, MSt1),
            ?ASSERT_ALL_NATIVE_FREE(MSt2),
            emit_pass(Rest2, MMod, MSt2, State0)
    end;
% 58
emit_pass(<<?OP_TEST_ARITY, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    {Label, Rest1} = decode_label(Rest0),
    {MSt1, Arg1, Rest2} = decode_compact_term(Rest1, MMod, MSt0, State0),
    {Arity, Rest3} = decode_literal(Rest2),
    ?TRACE("OP_TEST_ARITY ~p, ~p, ~p\n", [Label, Arg1, Arity]),
    {MSt3, Reg} = boxed_ptr_to_native_register(MMod, MSt1, Arg1),
    MSt4 = MMod:move_array_element(MSt3, Reg, 0, Reg),
    %% Compare the whole header rather than shifting the arity out of it (see
    %% ?TUPLE_HEADER). This also rejects a boxed non-tuple, which the shift did
    %% not: BEAM only ever emits test_arity after is_tuple, so that could not
    %% happen, but failing the test is the right answer if it ever did.
    MSt6 = cond_jump_to_label({{free, Reg}, '!=', ?TUPLE_HEADER(Arity)}, Label, MMod, MSt4),
    ?ASSERT_ALL_NATIVE_FREE(MSt6),
    emit_pass(Rest3, MMod, MSt6, State0);
% 59
emit_pass(<<?OP_SELECT_VAL, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    {MSt1, SrcValue, Rest1} = decode_typed_compact_term(Rest0, MMod, MSt0, State0),
    {DefaultLabel, Rest2} = decode_label(Rest1),
    {ListSize, Rest3} = decode_extended_list_header(Rest2),
    ?TRACE("OP_SELECT_VAL ~p, ~p", [SrcValue, DefaultLabel]),
    %% When every case value is a static small-integer immediate, the tagged
    %% compare is type-safe for ANY source (a boxed term's word never equals
    %% an immediate), so no per-entry PRIM_TERM_COMPARE call is needed even
    %% for untyped sources. For large lists, backends advertising
    %% supports_select_val_binary_search/0 get a binary-search tree over the
    %% unsigned tagged words (log2(N) compares, mirroring BeamAsm) instead of a
    %% linear chain.
    N = ListSize div 2,
    {MSt2, Rest4} =
        case scan_select_val_int_entries(Rest3, N, MMod, []) of
            {ok, Entries, RestAfter} ->
                Sorted = lists:keysort(1, Entries),
                Runs = select_val_int_runs(Sorted, []),
                case
                    N >= 4 andalso
                        (select_val_ranges_supported(MMod, Runs, Sorted) orelse
                            erlang:function_exported(
                                MMod, supports_select_val_binary_search, 0
                            ))
                of
                    true ->
                        {
                            op_select_val_int_dispatch(
                                MMod, MSt1, SrcValue, Sorted, Runs, DefaultLabel
                            ),
                            RestAfter
                        };
                    false ->
                        op_select_val_inline_loop(MMod, MSt1, SrcValue, Rest3, N, State0)
                end;
            nomatch ->
                %% Not all-small-int, but if every case value is still an
                %% immediate (atoms included — a loaded atom term is a
                %% canonical immediate word), the tagged word compare is
                %% exact for ANY source: no boxed/list word ever equals an
                %% immediate word. This keeps atom-dispatch select_vals off
                %% the per-entry PRIM_TERM_COMPARE call (the Erlang
                %% compiler compiles itself through millions of these).
                case scan_select_val_all_immediates(Rest3, N, MMod) of
                    true ->
                        op_select_val_inline_loop(MMod, MSt1, SrcValue, Rest3, N, State0);
                    false ->
                        op_select_val_loop(MMod, MSt1, SrcValue, Rest3, N, State0)
                end
        end,
    ?TRACE("\n", []),
    MSt3 = MMod:jump_to_label(MSt2, DefaultLabel),
    ?ASSERT_ALL_NATIVE_FREE(MSt3),
    emit_pass(Rest4, MMod, MSt3, State0);
% 60
emit_pass(<<?OP_SELECT_TUPLE_ARITY, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    {MSt1, SrcValue, Rest1} = decode_compact_term(Rest0, MMod, MSt0, State0),
    {DefaultLabel, Rest2} = decode_label(Rest1),
    {ListSize, Rest3} = decode_extended_list_header(Rest2),
    ?TRACE("OP_SELECT_TUPLE_ARITY ~p, ~p", [SrcValue, DefaultLabel]),
    %% The source is a tuple: its header tells its arity (see ?TUPLE_HEADER).
    {MSt2a, Base} = boxed_base(MMod, MSt1, SrcValue, 0),
    {MSt2, Reg} = MMod:get_array_element(MSt2a, {free, Base}, 0),
    {MSt3, Rest4} = lists:foldl(
        fun(_Index, {AccMSt0, AccRest0}) ->
            {CmpValue, AccRest1} = decode_literal(AccRest0),
            {JmpLabel, AccRest2} = decode_label(AccRest1),
            ?TRACE(", ~p => ~p", [CmpValue, JmpLabel]),
            AccMSt1 = cond_jump_to_label(
                {Reg, '==', ?TUPLE_HEADER(CmpValue)}, JmpLabel, MMod, AccMSt0
            ),
            {AccMSt1, AccRest2}
        end,
        {MSt2, Rest3},
        lists:seq(0, (ListSize div 2) - 1)
    ),
    ?TRACE("\n", []),
    MSt4 = MMod:free_native_registers(MSt3, [Reg]),
    MSt5 = MMod:jump_to_label(MSt4, DefaultLabel),
    ?ASSERT_ALL_NATIVE_FREE(MSt5),
    emit_pass(Rest4, MMod, MSt5, State0);
% 61
emit_pass(<<?OP_JUMP, Rest0/binary>>, MMod, MSt0, #state{tail_cache = TC} = State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    {Label, Rest1} = decode_label(Rest0),
    ?TRACE("OP_JUMP ~p\n", [Label]),
    %% The x registers that are live are not known, only some that are not.
    Live = ?LIVE_UNKNOWN,
    TailCacheKey = {op_call_only, Label, Live},
    case tail_cache_find(TailCacheKey, TC) of
        false ->
            Offset = MMod:offset(MSt0),
            MSt1 = MMod:call_only_or_schedule_next(MSt0, Label, Live),
            ?ASSERT_ALL_NATIVE_FREE(MSt1),
            emit_pass(Rest1, MMod, MSt1, State0#state{
                tail_cache = tail_cache_store(TailCacheKey, Offset, TC)
            });
        {TailCacheKey, Offset} ->
            MSt1 = MMod:jump_to_offset(MSt0, Offset),
            ?ASSERT_ALL_NATIVE_FREE(MSt1),
            emit_pass(Rest1, MMod, MSt1, State0)
    end;
% 62
% Same implementation as OP_TRY, to confirm.
emit_pass(<<?OP_CATCH, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    {MSt1, Dest, Rest1} = decode_dest(Rest0, MMod, MSt0),
    {Label, Rest2} = decode_label(Rest1),
    ?TRACE("OP_CATCH ~p, ~p\n", [Dest, Label]),
    MSt2 = term_from_catch_label(Dest, Label, MMod, MSt1),
    ?ASSERT_ALL_NATIVE_FREE(MSt2),
    emit_pass(Rest2, MMod, MSt2, State0);
% 63
emit_pass(<<?OP_CATCH_END, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    {MSt1, Dest, Rest1} = decode_dest(Rest0, MMod, MSt0),
    ?TRACE("OP_CATCH_END ~p\n", [Dest]),
    MSt2 = MMod:move_to_vm_register(MSt1, ?TERM_NIL, Dest),
    MSt3 = MMod:free_native_registers(MSt2, [Dest]),
    {MSt4, ResultReg} = MMod:call_primitive(MSt3, ?PRIM_CATCH_END, [ctx, jit_state]),
    MSt5 = handle_error_if({'(bool)', {free, ResultReg}, '==', false}, MMod, MSt4),
    ?ASSERT_ALL_NATIVE_FREE(MSt5),
    emit_pass(Rest1, MMod, MSt5, State0);
% 64
emit_pass(
    <<?OP_MOVE, Rest0/binary>>,
    MMod,
    MSt0,
    #state{dead_moves = DeadMoves, code_size = CodeSize} = State0
) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    case is_map_key(CodeSize - byte_size(Rest0) - 1, DeadMoves) of
        true ->
            %% Provably-dead destination (jit_liveness:analysis/1): nothing
            %% observes the store before the register is overwritten, so
            %% emit nothing at all.
            ?TRACE("OP_MOVE (dead, skipped)\n", []),
            Rest1 = skip_compact_term(Rest0),
            Rest2 = skip_compact_term(Rest1),
            emit_pass(Rest2, MMod, MSt0, State0);
        false ->
            case collect_stack_moves(Rest0, MMod, State0) of
                {stores, Stores, Rest1} ->
                    ?TRACE("OP_MOVE, stores ~p\n", [Stores]),
                    MSt1 = MMod:store_y_registers(MSt0, Stores, none),
                    ?ASSERT_ALL_NATIVE_FREE(MSt1),
                    emit_pass(Rest1, MMod, MSt1, State0);
                {loads, Loads, LrSlot, Rest1} ->
                    ?TRACE("OP_MOVE, loads ~p, continuation ~p\n", [Loads, LrSlot]),
                    MSt1 = MMod:load_y_registers(MSt0, Loads, LrSlot),
                    ?ASSERT_ALL_NATIVE_FREE(MSt1),
                    emit_pass(Rest1, MMod, MSt1, State0#state{
                        continuation_loaded = LrSlot =/= none
                    });
                false ->
                    {MSt1, Source, Rest1} = decode_compact_term(Rest0, MMod, MSt0, State0),
                    {MSt2, Dest, Rest2} = decode_dest(Rest1, MMod, MSt1),
                    ?TRACE("OP_MOVE ~p, ~p\n", [Source, Dest]),
                    MSt3 = MMod:move_to_vm_register(MSt2, Source, Dest),
                    MSt4 = MMod:free_native_registers(MSt3, [Source, Dest]),
                    ?ASSERT_ALL_NATIVE_FREE(MSt4),
                    emit_pass(Rest2, MMod, MSt4, State0)
            end
    end;
% 65
emit_pass(<<?OP_GET_LIST, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    {MSt1, List, Rest1} = decode_compact_term(Rest0, MMod, MSt0, State0),
    {MSt2, HeadDest, Rest2} = decode_dest(Rest1, MMod, MSt1),
    {MSt3, TailDest, Rest3} = decode_dest(Rest2, MMod, MSt2),
    ?TRACE("OP_GET_LIST ~p, ~p, ~p\n", [List, HeadDest, TailDest]),
    {MSt5, Base} = list_base(MMod, MSt3, List),
    %% Backends exporting get_list_head_tail/4 fetch both cells with one
    %% paired load and keep head and tail in DISTINCT registers (each tracked
    %% as its destination VM register), so a following read of either elides
    %% the reload. The generic path reuses one temp and evicts the first.
    MSt10 =
        case erlang:function_exported(MMod, get_list_head_tail, 4) of
            true ->
                MMod:get_list_head_tail(MSt5, {free, Base}, HeadDest, TailDest);
            false ->
                MSt6 = MMod:move_array_element(MSt5, Base, ?LIST_HEAD_INDEX, HeadDest),
                MSt7 = MMod:free_native_registers(MSt6, [HeadDest]),
                MSt8 = MMod:move_array_element(MSt7, Base, ?LIST_TAIL_INDEX, TailDest),
                MSt9 = free_base(MMod, MSt8, Base),
                MMod:free_native_registers(MSt9, [TailDest])
        end,
    ?ASSERT_ALL_NATIVE_FREE(MSt10),
    emit_pass(Rest3, MMod, MSt10, State0);
% 66
emit_pass(<<?OP_GET_TUPLE_ELEMENT, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    {MSt1, Source, Rest1} = decode_compact_term(Rest0, MMod, MSt0, State0),
    {Element, Rest2} = decode_literal(Rest1),
    {MSt2, Dest, Rest3} = decode_dest(Rest2, MMod, MSt1),
    ?TRACE("OP_GET_TUPLE_ELEMENT ~p, ~p, ~p\n", [Source, Element, Dest]),
    %% Strip the boxed tag once for the whole run of reads from this tuple,
    %% rather than per element. The is_tuple/is_tagged_tuple fusions already do
    %% this when the reads follow the type test directly, but anything in
    %% between -- a test_heap, most commonly -- ends that run and leaves the
    %% reads here. BEAM has the same adjacency limit and solves it the same
    %% way, by re-establishing the pointer for the run (load_tuple_ptr).
    %% A read whose destination is the source register ends the run: the ops
    %% after it read the new value, not the tuple.
    {Others, Rest4, MSt2b} =
        case Dest =:= unwrap_typed(Source) of
            true -> {[], Rest3, MSt2};
            false -> collect_get_tuple_elements(Rest3, Source, MMod, MSt2)
        end,
    Elements = [{Element, Dest} | Others],
    %% A pair of elements is only loaded through a pointer without its tag
    Pairs = Others =/= [] andalso erlang:function_exported(MMod, move_array_elements_pair, 5),
    {MSt4, Base} =
        case Pairs of
            false -> boxed_base(MMod, MSt2b, Source, max_element_index(Elements));
            true -> boxed_ptr_to_native_register(MMod, MSt2b, Source)
        end,
    MSt5c = emit_tuple_element_run(MMod, MSt4, Base, Elements),
    MSt6 = free_base(MMod, MSt5c, Base),
    ?ASSERT_ALL_NATIVE_FREE(MSt6),
    emit_pass(Rest4, MMod, MSt6, State0);
% 67
emit_pass(<<?OP_SET_TUPLE_ELEMENT, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    {MSt1, NewElement, Rest1} = decode_compact_term(Rest0, MMod, MSt0, State0),
    {MSt2, Tuple, Rest2} = decode_compact_term(Rest1, MMod, MSt1, State0),
    {Position, Rest3} = decode_literal(Rest2),
    ?TRACE("OP_SET_TUPLE_ELEMENT ~p, ~p, ~p\n", [NewElement, Tuple, Position]),
    %% No write barrier needed: the compiler emits set_tuple_element only
    %% right after the tuple's creation, with no possible GC in between, so
    %% the tuple cannot be in the old generation.
    {MSt4, Reg} = boxed_ptr_to_native_register(MMod, MSt2, Tuple),
    MSt5 = MMod:move_to_array_element(MSt4, NewElement, Reg, Position + 1),
    MSt6 = MMod:free_native_registers(MSt5, [NewElement, Reg]),
    ?ASSERT_ALL_NATIVE_FREE(MSt6),
    emit_pass(Rest3, MMod, MSt6, State0);
% 69
emit_pass(<<?OP_PUT_LIST, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    {MSt1, Head, Rest1} = decode_compact_term(Rest0, MMod, MSt0, State0),
    {MSt2, Tail, Rest2} = decode_compact_term(Rest1, MMod, MSt1, State0),
    {MSt3, Dest, Rest3} = decode_dest(Rest2, MMod, MSt2),
    ?TRACE("OP_PUT_LIST ~p, ~p, ~p\n", [Head, Tail, Dest]),
    MSt7 =
        case can_build_term(MMod, 2) of
            true ->
                MSt4 = MMod:build_term(MSt3, [Tail, Head], ?TERM_PRIMARY_LIST, Dest),
                MMod:free_native_registers(MSt4, [Head, Tail, Dest]);
            false ->
                put_list(MMod, MSt3, Head, Tail, Dest)
        end,
    ?ASSERT_ALL_NATIVE_FREE(MSt7),
    emit_pass(Rest3, MMod, MSt7, State0);
% 72
emit_pass(<<?OP_BADMATCH, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    {MSt1, Arg1, Rest1} = decode_compact_term(Rest0, MMod, MSt0, State0),
    ?TRACE("OP_BADMATCH ~p\n", [Arg1]),
    MSt2 = MMod:call_primitive_last(MSt1, ?PRIM_RAISE_ERROR_TUPLE, [
        ctx, jit_state, offset, ?BADMATCH_ATOM, {free, Arg1}
    ]),
    ?ASSERT_ALL_NATIVE_FREE(MSt2),
    emit_pass(Rest1, MMod, MSt2, State0);
% 73
emit_pass(<<?OP_IF_END, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    ?TRACE("OP_IF_END\n", []),
    MSt1 = MMod:call_primitive_last(MSt0, ?PRIM_RAISE_ERROR, [
        ctx, jit_state, offset, ?IF_CLAUSE_ATOM
    ]),
    ?ASSERT_ALL_NATIVE_FREE(MSt1),
    emit_pass(Rest0, MMod, MSt1, State0);
% 74
emit_pass(<<?OP_CASE_END, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    {MSt1, Arg1, Rest1} = decode_compact_term(Rest0, MMod, MSt0, State0),
    ?TRACE("OP_CASE_END ~p\n", [Arg1]),
    MSt2 = MMod:call_primitive_last(MSt1, ?PRIM_RAISE_ERROR_TUPLE, [
        ctx, jit_state, offset, ?CASE_CLAUSE_ATOM, {free, Arg1}
    ]),
    ?ASSERT_ALL_NATIVE_FREE(MSt2),
    emit_pass(Rest1, MMod, MSt2, State0);
% 75
emit_pass(<<?OP_CALL_FUN, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    assert_frame(framed, State0),
    {ArgsCount, Rest1} = decode_literal(Rest0),
    ?TRACE("OP_CALL_FUN ~p\n", [ArgsCount]),
    MSt1 = MMod:decrement_reductions_and_maybe_schedule_next(MSt0, live_args(ArgsCount + 1)),
    State1a = record_continuation_line(MMod, MSt1, State0),
    {MSt2, FuncReg} = read_any_xreg(ArgsCount, MMod, MSt1),
    {MSt3, Reg} = verify_is_function(FuncReg, MMod, MSt2),
    MSt4 = op_call_fun(MMod, MSt3, Reg, ArgsCount),
    ?ASSERT_ALL_NATIVE_FREE(MSt4),
    emit_pass(Rest1, MMod, MSt4, State1a);
% 77
emit_pass(<<?OP_IS_FUNCTION, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    {Label, Rest1} = decode_label(Rest0),
    {MSt1, Arg1, Rest2} = decode_compact_term(Rest1, MMod, MSt0, State0),
    ?TRACE("OP_IS_FUNCTION ~p, ~p\n", [Label, Arg1]),
    MSt2 = verify_is_boxed_with_tag(Label, {free, Arg1}, ?TERM_BOXED_FUN, MMod, MSt1),
    ?ASSERT_ALL_NATIVE_FREE(MSt2),
    emit_pass(Rest2, MMod, MSt2, State0);
% 78
emit_pass(<<?OP_CALL_EXT_ONLY, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    assert_frame(frameless, State0),
    {Arity, Rest1} = decode_literal(Rest0),
    {Index, Rest2} = decode_literal(Rest1),
    ?TRACE("OP_CALL_EXT_ONLY ~p, ~p\n", [Arity, Index]),
    MSt1 = MMod:decrement_reductions_and_maybe_schedule_next(MSt0, live_args(Arity)),
    State1 = record_continuation_line(MMod, MSt1, State0),
    MSt2 = call_ext_last(MMod, MSt1, Arity, Index, ?CALL_EXT_NO_DEALLOC, State1),
    ?ASSERT_ALL_NATIVE_FREE(MSt2),
    emit_pass(Rest2, MMod, MSt2, State1);
% 96
emit_pass(<<?OP_FMOVE, ?COMPACT_EXTENDED_FP_REGISTER, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    {FPRegIndex, Rest1} = decode_literal(Rest0),
    {MSt1, Dest, Rest2} = decode_dest(Rest1, MMod, MSt0),
    ?TRACE("OP_FMOVE {fp_reg, ~p}, ~p\n", [FPRegIndex, Dest]),
    %% Boxing the float is a guaranteed-space bump allocation (the compiler
    %% only emits fmove-to-register after a test_heap reserving the float's
    %% words), so FPU backends box it inline instead of calling
    %% PRIM_TERM_FROM_FLOAT.
    {MSt2, ResultReg} =
        case
            MMod:supports_fp(MSt1) andalso
                erlang:function_exported(MMod, term_from_float_inline, 2)
        of
            true -> MMod:term_from_float_inline(MSt1, FPRegIndex);
            false -> MMod:call_primitive(MSt1, ?PRIM_TERM_FROM_FLOAT, [ctx, jit_state, FPRegIndex])
        end,
    MSt3 = MMod:move_to_vm_register(MSt2, ResultReg, Dest),
    MSt4 = MMod:free_native_registers(MSt3, [ResultReg, Dest]),
    ?ASSERT_ALL_NATIVE_FREE(MSt4),
    emit_pass(Rest2, MMod, MSt4, State0);
emit_pass(
    <<?OP_FMOVE, ?COMPACT_EXTENDED_LITERAL, Rest0/binary>>,
    MMod,
    MSt0,
    #state{literal_resolver = LiteralResolver} = State0
) ->
    %% fmove of a float literal into an fp register. The float value is known
    %% at compile time, so on FPU backends store its IEEE-754 bits directly
    %% into fr[N] instead of loading the boxed literal term through
    %% PRIM_MODULE_LOAD_LITERAL, which re-parses the literal's external term
    %% format and allocates a heap fragment on every execution (and the
    %% fragment forces a GC at the next heap allocation).
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    {LiteralIndex, Rest1} = decode_literal(Rest0),
    {{fp_reg, FPRegIndex} = FPReg, Rest2} = decode_fp_register(Rest1),
    ?TRACE("OP_FMOVE {literal, ~p}, ~p\n", [LiteralIndex, FPReg]),
    Float = LiteralResolver(LiteralIndex),
    MSt4 =
        case
            is_float(Float) andalso MMod:supports_fp(MSt0) andalso
                erlang:function_exported(MMod, move_float_to_fp_reg, 3)
        of
            true ->
                MSt1 = ensure_fpregs(MMod, MSt0),
                MMod:move_float_to_fp_reg(MSt1, Float, FPRegIndex);
            false ->
                {MSt1, SrcValue, Rest2} = decode_compact_term_module_literal(
                    LiteralIndex, MMod, MSt0, Rest2
                ),
                {MSt2, ResultReg} = MMod:call_primitive(MSt1, ?PRIM_ENSURE_FPREGS, [jit_state]),
                MSt3 = MMod:free_native_registers(MSt2, [ResultReg]),
                {MSt3c, Reg} = boxed_ptr_to_native_register(MMod, MSt3, SrcValue),
                MMod:move_to_vm_register(MSt3c, {free, {ptr, Reg, 1}}, FPReg)
        end,
    ?ASSERT_ALL_NATIVE_FREE(MSt4),
    emit_pass(Rest2, MMod, MSt4, State0);
emit_pass(<<?OP_FMOVE, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    {MSt1, SrcValue, Rest1} = decode_compact_term(Rest0, MMod, MSt0, State0),
    {FPReg, Rest2} = decode_fp_register(Rest1),
    ?TRACE("OP_FMOVE ~p, ~p\n", [SrcValue, FPReg]),
    {MSt2, ResultReg} = MMod:call_primitive(MSt1, ?PRIM_ENSURE_FPREGS, [jit_state]),
    MSt3 = MMod:free_native_registers(MSt2, [ResultReg]),
    {MSt5, Reg} = boxed_ptr_to_native_register(MMod, MSt3, SrcValue),
    MSt6 = MMod:move_to_vm_register(MSt5, {free, {ptr, Reg, 1}}, FPReg),
    ?ASSERT_ALL_NATIVE_FREE(MSt6),
    emit_pass(Rest2, MMod, MSt6, State0);
% 97
emit_pass(<<?OP_FCONV, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    {MSt1, SrcValue, Rest1} = decode_typed_compact_term(Rest0, MMod, MSt0, State0),
    {{fp_reg, FPRegIndex}, Rest2} = decode_fp_register(Rest1),
    ?TRACE("OP_FCONV ~p, ~p\n", [SrcValue, {fp_reg, FPRegIndex}]),
    MSt2 = op_fconv(MMod, MSt1, SrcValue, FPRegIndex),
    ?ASSERT_ALL_NATIVE_FREE(MSt2),
    emit_pass(Rest2, MMod, MSt2, State0);
% 98
emit_pass(<<?OP_FADD, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    emit_pass_float3(?PRIM_FADD, Rest0, MMod, MSt0, State0);
% 99
emit_pass(<<?OP_FSUB, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    emit_pass_float3(?PRIM_FSUB, Rest0, MMod, MSt0, State0);
% 100
emit_pass(<<?OP_FMUL, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    emit_pass_float3(?PRIM_FMUL, Rest0, MMod, MSt0, State0);
% 101
emit_pass(<<?OP_FDIV, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    emit_pass_float3(?PRIM_FDIV, Rest0, MMod, MSt0, State0);
% 102
emit_pass(<<?OP_FNEGATE, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    {_Label, Rest1} = decode_label(Rest0),
    {{fp_reg, FPRegIndex1}, Rest2} = decode_fp_register(Rest1),
    {{fp_reg, FPRegIndex2}, Rest3} = decode_fp_register(Rest2),
    ?TRACE("OP_FNEGATE ~p, ~p, ~p\n", [_Label, {fp_reg, FPRegIndex1}, {fp_reg, FPRegIndex2}]),
    {MSt1, Reg} = MMod:call_primitive(MSt0, ?PRIM_FNEGATE, [
        jit_state, FPRegIndex1, FPRegIndex2
    ]),
    MSt2 = MMod:free_native_registers(MSt1, [Reg]),
    ?ASSERT_ALL_NATIVE_FREE(MSt2),
    emit_pass(Rest3, MMod, MSt2, State0);
% 104
emit_pass(<<?OP_TRY, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    {MSt1, Dest, Rest1} = decode_dest(Rest0, MMod, MSt0),
    {Label, Rest2} = decode_label(Rest1),
    ?TRACE("OP_TRY ~p, ~p\n", [Dest, Label]),
    MSt2 = term_from_catch_label(Dest, Label, MMod, MSt1),
    ?ASSERT_ALL_NATIVE_FREE(MSt2),
    emit_pass(Rest2, MMod, MSt2, State0);
% 105
emit_pass(<<?OP_TRY_END, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    {MSt1, Dest, Rest1} = decode_dest(Rest0, MMod, MSt0),
    ?TRACE("OP_TRY_END ~p\n", [Dest]),
    MSt2 = MMod:move_to_vm_register(MSt1, ?TERM_NIL, Dest),
    MSt3 = MMod:free_native_registers(MSt2, [Dest]),
    ?ASSERT_ALL_NATIVE_FREE(MSt3),
    emit_pass(Rest1, MMod, MSt3, State0);
% 106
emit_pass(<<?OP_TRY_CASE, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    {MSt1, Dest, Rest1} = decode_dest(Rest0, MMod, MSt0),
    ?TRACE("OP_TRY_CASE ~p\n", [Dest]),
    MSt2 = MMod:move_to_vm_register(MSt1, ?TERM_NIL, Dest),
    MSt3 = MMod:free_native_registers(MSt2, [Dest]),
    {MSt4, ResultReg} = MMod:call_primitive(MSt3, ?PRIM_TRY_CASE, [ctx]),
    MSt5 = MMod:free_native_registers(MSt4, [ResultReg]),
    ?ASSERT_ALL_NATIVE_FREE(MSt5),
    emit_pass(Rest1, MMod, MSt5, State0);
% 107
emit_pass(<<?OP_TRY_CASE_END, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    {MSt1, Arg1, Rest1} = decode_compact_term(Rest0, MMod, MSt0, State0),
    ?TRACE("OP_TRY_CASE_END ~p\n", [Arg1]),
    MSt2 = MMod:call_primitive_last(MSt1, ?PRIM_RAISE_ERROR_TUPLE, [
        ctx, jit_state, offset, ?TRY_CLAUSE_ATOM, Arg1
    ]),
    ?ASSERT_ALL_NATIVE_FREE(MSt2),
    emit_pass(Rest1, MMod, MSt2, State0);
% 108
emit_pass(<<?OP_RAISE, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    {MSt1, Stacktrace, Rest1} = decode_compact_term(Rest0, MMod, MSt0, State0),
    {MSt2, ExcValue, Rest2} = decode_compact_term(Rest1, MMod, MSt1, State0),
    ?TRACE("OP_RAISE ~p, ~p\n", [Stacktrace, ExcValue]),
    MSt3 = MMod:call_primitive_last(MSt2, ?PRIM_RAISE, [
        ctx, jit_state, Stacktrace, ExcValue
    ]),
    ?ASSERT_ALL_NATIVE_FREE(MSt3),
    emit_pass(Rest2, MMod, MSt3, State0);
% 112
emit_pass(<<?OP_APPLY, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    assert_frame(framed, State0),
    {Arity, Rest1} = decode_literal(Rest0),
    ?TRACE("OP_APPLY ~p\n", [Arity]),
    MSt1 = MMod:decrement_reductions_and_maybe_schedule_next(MSt0, live_args(Arity + 2)),
    State1a = record_continuation_line(MMod, MSt1, State0),
    {MSt2, Module} = read_any_xreg(Arity, MMod, MSt1),
    {MSt3, Function} = read_any_xreg(Arity + 1, MMod, MSt2),
    MSt4 = verify_is_atom(Module, 0, MMod, MSt3),
    MSt5 = verify_is_atom(Function, 0, MMod, MSt4),
    MSt6 = MMod:call_primitive_with_cp(MSt5, ?PRIM_APPLY, [
        ctx, jit_state, offset, {free, Module}, {free, Function}, Arity
    ]),
    ?ASSERT_ALL_NATIVE_FREE(MSt6),
    emit_pass(Rest1, MMod, MSt6, State1a);
% 113
emit_pass(<<?OP_APPLY_LAST, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    assert_frame(framed, State0),
    {Arity, Rest1} = decode_literal(Rest0),
    {NWords, Rest2} = decode_literal(Rest1),
    ?TRACE("OP_APPLY_LAST ~p, ~p\n", [Arity, NWords]),
    MSt1 = MMod:decrement_reductions_and_maybe_schedule_next(MSt0, live_args(Arity + 2)),
    State1 = record_continuation_line(MMod, MSt1, State0),
    {MSt2, Module} = read_any_xreg(Arity, MMod, MSt1),
    {MSt3, Function} = read_any_xreg(Arity + 1, MMod, MSt2),
    MSt4 = verify_is_atom(Module, 0, MMod, MSt3),
    MSt5 = verify_is_atom(Function, 0, MMod, MSt4),
    {MSt7, State2} = pop_frame(MMod, MSt5, NWords, State1),
    MSt8 = MMod:call_primitive_last(MSt7, ?PRIM_APPLY, [
        ctx, jit_state, offset, {free, Module}, {free, Function}, Arity
    ]),
    ?ASSERT_ALL_NATIVE_FREE(MSt8),
    emit_pass(Rest2, MMod, MSt8, State2);
% 114
emit_pass(<<?OP_IS_BOOLEAN, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    {Label, Rest1} = decode_label(Rest0),
    {MSt1, Arg1, Rest2} = decode_compact_term(Rest1, MMod, MSt0, State0),
    ?TRACE("OP_IS_BOOLEAN ~p, ~p\n", [Label, Arg1]),
    {MSt2, Reg} = MMod:move_to_native_register(MSt1, Arg1),
    MSt3 = cond_jump_to_label(
        {'and', [{Reg, '!=', ?TRUE_ATOM}, {Reg, '!=', ?FALSE_ATOM}]}, Label, MMod, MSt2
    ),
    MSt4 = MMod:free_native_registers(MSt3, [Reg]),
    ?ASSERT_ALL_NATIVE_FREE(MSt4),
    emit_pass(Rest2, MMod, MSt4, State0);
% 115
emit_pass(<<?OP_IS_FUNCTION2, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    {Label, Rest1} = decode_label(Rest0),
    {MSt1, Arg1, Rest2} = decode_compact_term(Rest1, MMod, MSt0, State0),
    {MSt2, ArityTerm, Rest3} = decode_typed_compact_term(Rest2, MMod, MSt1, State0),
    ?TRACE("OP_IS_FUNCTION2 ~p,~p,~p\n", [Label, Arg1, ArityTerm]),
    {MSt3, FuncPtr} = term_is_boxed_with_tag_and_get_ptr(Label, Arg1, ?TERM_BOXED_FUN, MMod, MSt2),
    {MSt4, Arity} = term_to_int(ArityTerm, Label, MMod, MSt3),
    {MSt6, ModuleReg, IndexOrModuleReg} = get_array_element_pair(MMod, MSt4, FuncPtr, 1),
    ArityInFun = fun(BSt0) ->
        BSt1 = MMod:free_native_registers(BSt0, [IndexOrModuleReg]),
        {BSt2, FunArity} = MMod:get_array_element(BSt1, FuncPtr, 3),
        {BSt3, FunArityReg} = MMod:shift_right(BSt2, {free, FunArity}, 4),
        cond_jump_to_label({'(int)', {free, FunArityReg}, '!=', Arity}, Label, MMod, BSt3)
    end,
    MSt7 = MMod:if_else_block(
        MSt6,
        {IndexOrModuleReg, '&', ?TERM_IMMED2_TAG_MASK, '!=', ?TERM_IMMED2_ATOM},
        fun(BSt0) ->
            MMod:if_else_block(
                BSt0,
                {ModuleReg, '&', ?TERM_IMMED2_TAG_MASK, '!=', ?TERM_IMMED2_ATOM},
                fun(CSt0) ->
                    {CSt1, IndexReg} = MMod:shift_right(CSt0, {free, IndexOrModuleReg}, 4),
                    {CSt2, FunArity} = MMod:call_primitive(CSt1, ?PRIM_MODULE_GET_FUN_ARITY, [
                        ModuleReg, {free, IndexReg}
                    ]),
                    cond_jump_to_label({'(int)', {free, FunArity}, '!=', Arity}, Label, MMod, CSt2)
                end,
                ArityInFun
            )
        end,
        ArityInFun
    ),
    MSt8 = MMod:free_native_registers(MSt7, [FuncPtr, ModuleReg, Arity]),
    ?ASSERT_ALL_NATIVE_FREE(MSt8),
    emit_pass(Rest3, MMod, MSt8, State0);
% 117
emit_pass(<<?OP_BS_GET_INTEGER2, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    {Fail, Rest1} = decode_label(Rest0),
    {MSt1, Src, Rest2} = decode_typed_compact_term(Rest1, MMod, MSt0, State0),
    {_Live, Rest3} = decode_literal(Rest2),
    {MSt2, Size, Rest4} = decode_typed_compact_term(Rest3, MMod, MSt1, State0),
    {Unit, Rest5} = decode_literal(Rest4),
    {FlagsValue, Rest6} = decode_literal(Rest5),
    {MSt3, MatchStateRegPtr} = verify_is_match_state_and_get_ptr(MMod, MSt2, Src),
    {MSt4, SizeReg} = term_to_int(Size, Fail, MMod, MSt3),
    {MSt6, NumBits} =
        if
            is_integer(SizeReg) ->
                {MSt4, SizeReg * Unit};
            true ->
                MSt5 = scale_size_by_unit(SizeReg, Unit, Fail, MMod, MSt4),
                {MSt5, SizeReg}
        end,
    {MSt7, Dest, Rest7} = decode_dest(Rest6, MMod, MSt6),
    ?TRACE("OP_BS_GET_INTEGER2 ~p,~p,~p,~p,~p,~p,~p\n", [
        Fail, Src, _Live, Size, Unit, FlagsValue, Dest
    ]),
    % Byte-aligned unsigned big-endian extraction of a constant 8/16/32 bits
    % is emitted inline on backends providing load_be_unsigned; the result
    % always fits a small integer (on 32-bit targets only 8/16 do).
    CanInline =
        (NumBits =:= 8 orelse NumBits =:= 16 orelse NumBits =:= 32) andalso
            NumBits =< MMod:word_size() * 4 andalso
            FlagsValue =:= 0 andalso
            Fail =/= 0 andalso
            erlang:function_exported(MMod, load_be_unsigned, 3),
    MSt8 =
        case CanInline of
            true ->
                op_bs_get_integer2_inline(Fail, NumBits, MatchStateRegPtr, Dest, MMod, MSt7);
            false ->
                op_bs_get_integer2_prim(
                    Fail, NumBits, FlagsValue, MatchStateRegPtr, Dest, MMod, MSt7
                )
        end,
    ?ASSERT_ALL_NATIVE_FREE(MSt8),
    emit_pass(Rest7, MMod, MSt8, State0);
% 118
emit_pass(<<?OP_BS_GET_FLOAT2, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    {Fail, Rest1} = decode_label(Rest0),
    {MSt1, Src, Rest2} = decode_typed_compact_term(Rest1, MMod, MSt0, State0),
    {Live, Rest3} = decode_literal(Rest2),
    {MSt2, Size, Rest4} = decode_typed_compact_term(Rest3, MMod, MSt1, State0),
    {Unit, Rest5} = decode_literal(Rest4),
    {FlagsValue, Rest6} = decode_literal(Rest5),
    {MSt3, MatchStateRegPtr} = verify_is_match_state_and_get_ptr(MMod, MSt2, Src),
    {MSt4, SizeReg} = term_to_int(Size, Fail, MMod, MSt3),
    {MSt6, NumBits} =
        if
            is_integer(SizeReg) ->
                {MSt4, SizeReg * Unit};
            true ->
                MSt5 = scale_size_by_unit(SizeReg, Unit, Fail, MMod, MSt4),
                {MSt5, SizeReg}
        end,
    {MSt7, Result} = MMod:call_primitive(MSt6, ?PRIM_BITSTRING_EXTRACT_FLOAT, [
        ctx, jit_state, {free, MatchStateRegPtr}, {free, NumBits}, {free, FlagsValue}, Live
    ]),
    MSt8 = handle_error_if({Result, '==', 0}, MMod, MSt7),
    MSt9 = cond_jump_to_label({Result, '==', ?FALSE_ATOM}, Fail, MMod, MSt8),
    {MSt10, Dest, Rest7} = decode_dest(Rest6, MMod, MSt9),
    ?TRACE("OP_BS_GET_FLOAT2 ~p,~p,~p,~p,~p,~p,~p\n", [
        Fail, Src, Live, Size, Unit, FlagsValue, Dest
    ]),
    MSt11 = MMod:move_to_vm_register(MSt10, Result, Dest),
    MSt12 = MMod:free_native_registers(MSt11, [Result, Dest]),
    ?ASSERT_ALL_NATIVE_FREE(MSt12),
    emit_pass(Rest7, MMod, MSt12, State0);
% 119
emit_pass(<<?OP_BS_GET_BINARY2, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    {Fail, Rest1} = decode_label(Rest0),
    {MSt1, Src, Rest2} = decode_typed_compact_term(Rest1, MMod, MSt0, State0),
    {Live, Rest3} = decode_literal(Rest2),
    {MSt2, Size, Rest4} = decode_compact_term(Rest3, MMod, MSt1, State0),
    {Unit, Rest5} = decode_literal(Rest4),
    {FlagsValue, Rest6} = decode_literal(Rest5),
    {MSt3, MatchStateRegPtr} = verify_is_match_state_and_get_ptr(MMod, MSt2, Src),
    {MSt5, BSBinaryReg0, BSOffsetReg0} = get_array_element_pair(MMod, MSt3, MatchStateRegPtr, 1),
    MSt6 =
        if
            FlagsValue =/= 0 ->
                MMod:call_primitive_last(MSt5, ?PRIM_RAISE_ERROR, [
                    ctx, jit_state, offset, ?UNSUPPORTED_ATOM
                ]);
            true ->
                MSt5
        end,
    {MSt7, BinPtrReg} = MMod:and_(MSt6, {free, BSBinaryReg0}, ?TERM_PRIMARY_CLEAR_MASK),
    {MSt8, RemainingReg} = term_bit_size({ptr, BinPtrReg}, MMod, MSt7),
    MSt9 = MMod:free_native_registers(MSt8, [BinPtrReg]),
    MSt10 = MMod:sub(MSt9, RemainingReg, BSOffsetReg0),
    {MSt14, SizeBits} =
        if
            Size =:= ?ALL_ATOM ->
                MSt11 = bs_fail_or_badarg_unless_multiple_of_unit(
                    RemainingReg, Unit, Fail, MMod, MSt10
                ),
                {MSt11, RemainingReg};
            is_integer(Size) ->
                % Size is a tagged integer: (N bsl 4) bor 0xF
                SizeBitsLit = (Size bsr 4) * Unit,
                MSt11 = cond_jump_to_label(
                    {{free, RemainingReg}, '<', SizeBitsLit}, Fail, MMod, MSt10
                ),
                {MSt11, SizeBitsLit};
            true ->
                {MSt11, SizeValReg} = MMod:move_to_native_register(MSt10, Size),
                MSt12 = MMod:if_else_block(
                    MSt11,
                    {SizeValReg, '==', ?ALL_ATOM},
                    fun(BSt0) ->
                        BSt1 = bs_fail_or_badarg_unless_multiple_of_unit(
                            RemainingReg, Unit, Fail, MMod, BSt0
                        ),
                        MMod:move_to_native_register(BSt1, RemainingReg, SizeValReg)
                    end,
                    fun(BSt0) ->
                        {BSt1, SizeValReg} = term_to_int(SizeValReg, Fail, MMod, BSt0),
                        BSt2 = scale_size_by_unit(SizeValReg, Unit, Fail, MMod, BSt1),
                        cond_jump_to_label({RemainingReg, '<', SizeValReg}, Fail, MMod, BSt2)
                    end
                ),
                MSt13 = MMod:free_native_registers(MSt12, [RemainingReg]),
                {MSt13, SizeValReg}
        end,
    {MSt15, NewOffsetReg} = MMod:copy_to_native_register(MSt14, BSOffsetReg0),
    MSt16 = MMod:add(MSt15, NewOffsetReg, SizeBits),
    % Write new offset
    MSt17 = MMod:move_to_array_element(MSt16, NewOffsetReg, MatchStateRegPtr, 2),
    MSt18 = MMod:free_native_registers(MSt17, [NewOffsetReg]),
    {MSt19, TrimResultReg} = MMod:call_primitive(MSt18, ?PRIM_TRIM_LIVE_REGS, [ctx, Live]),
    MSt20 = MMod:free_native_registers(MSt19, [TrimResultReg]),
    {MSt21, BSBinaryReg1} = MMod:get_array_element(MSt20, {free, MatchStateRegPtr}, 1),
    MSt22 = MMod:or_(MSt21, BSBinaryReg1, ?TERM_PRIMARY_BOXED),
    {MSt23, TmpPtrReg} = MMod:copy_to_native_register(MSt22, BSBinaryReg1),
    {MSt24, TmpPtrReg} = MMod:and_(MSt23, {free, TmpPtrReg}, ?TERM_PRIMARY_CLEAR_MASK),
    {MSt25, HeapSizeReg} = MMod:call_primitive(MSt24, ?PRIM_BITSTRING_SLICE_HEAP_SIZE, [
        {free, TmpPtrReg}, BSOffsetReg0, SizeBits
    ]),
    {MSt26, BSBinaryReg2} = memory_ensure_free_with_extra_root(
        BSBinaryReg1, Live, {free, HeapSizeReg}, MMod, MSt25
    ),
    SizeBitsArg =
        if
            is_integer(SizeBits) -> SizeBits;
            true -> {free, SizeBits}
        end,
    {MSt27, ResultTerm} = MMod:call_primitive(MSt26, ?PRIM_BITSTRING_SLICE, [
        ctx, {free, BSBinaryReg2}, {free, BSOffsetReg0}, SizeBitsArg
    ]),
    MSt28 = raise_out_of_memory_if_invalid(ResultTerm, MMod, MSt27),
    {MSt29, Dest, Rest7} = decode_dest(Rest6, MMod, MSt28),
    ?TRACE("OP_BS_GET_BINARY2 ~p,~p,~p,~p,~p,~p,~p\n", [
        Fail, Src, Live, Size, Unit, FlagsValue, Dest
    ]),
    MSt30 = MMod:move_to_vm_register(MSt29, ResultTerm, Dest),
    MSt31 = MMod:free_native_registers(MSt30, [ResultTerm, Dest]),
    ?ASSERT_ALL_NATIVE_FREE(MSt31),
    emit_pass(Rest7, MMod, MSt31, State0);
% 120
emit_pass(<<?OP_BS_SKIP_BITS2, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    {Fail, Rest1} = decode_label(Rest0),
    {MSt1, Src, Rest2} = decode_typed_compact_term(Rest1, MMod, MSt0, State0),
    {MSt2, Size, Rest3} = decode_typed_compact_term(Rest2, MMod, MSt1, State0),
    {Unit, Rest4} = decode_literal(Rest3),
    {_FlagsValue, Rest5} = decode_literal(Rest4),
    ?TRACE("OP_BS_SKIP_BITS2 ~p, ~p, ~p, ~p, ~p\n", [Fail, Src, Size, Unit, _FlagsValue]),
    {MSt3, MatchStateRegPtr} = verify_is_match_state_and_get_ptr(MMod, MSt2, Src),
    {MSt4, SizeReg} = term_to_int(Size, Fail, MMod, MSt3),
    {MSt6, NumBits} =
        if
            is_integer(SizeReg) ->
                {MSt4, SizeReg * Unit};
            true ->
                MSt5 = scale_size_by_unit(SizeReg, Unit, Fail, MMod, MSt4),
                {MSt5, SizeReg}
        end,
    {MSt8, BSBinaryReg, BSOffsetReg} = get_array_element_pair(MMod, MSt6, MatchStateRegPtr, 1),
    MSt9 = MMod:add(MSt8, BSOffsetReg, NumBits),
    MSt10 = MMod:free_native_registers(MSt9, [NumBits]),
    {MSt11, BSBinarySize} = term_bit_size({free, BSBinaryReg}, MMod, MSt10),
    MSt12 = cond_jump_to_label({{free, BSBinarySize}, '<', BSOffsetReg}, Fail, MMod, MSt11),
    MSt13 = MMod:move_to_array_element(MSt12, BSOffsetReg, MatchStateRegPtr, 2),
    MSt14 = MMod:free_native_registers(MSt13, [BSOffsetReg, MatchStateRegPtr]),
    ?ASSERT_ALL_NATIVE_FREE(MSt14),
    emit_pass(Rest5, MMod, MSt14, State0);
% 121
emit_pass(<<?OP_BS_TEST_TAIL2, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    {Fail, Rest1} = decode_label(Rest0),
    {MSt1, Src, Rest2} = decode_typed_compact_term(Rest1, MMod, MSt0, State0),
    {Bits, Rest3} = decode_literal(Rest2),
    ?TRACE("OP_BS_TEST_TAIL2 ~p, ~p, ~p\n", [Fail, Src, Bits]),
    {MSt2, MatchStateRegPtr} = verify_is_match_state_and_get_ptr(MMod, MSt1, Src),
    {MSt4, BSBinaryReg, BSOffsetReg} = get_array_element_pair(MMod, MSt2, MatchStateRegPtr, 1),
    MSt5 = MMod:free_native_registers(MSt4, [MatchStateRegPtr]),
    MSt6 = MMod:add(MSt5, BSOffsetReg, Bits),
    {MSt7, BSBinarySize} = term_bit_size({free, BSBinaryReg}, MMod, MSt6),
    MSt8 = cond_jump_to_label({{free, BSBinarySize}, '!=', BSOffsetReg}, Fail, MMod, MSt7),
    MSt9 = MMod:free_native_registers(MSt8, [BSOffsetReg]),
    ?ASSERT_ALL_NATIVE_FREE(MSt9),
    emit_pass(Rest3, MMod, MSt9, State0);
% 124
emit_pass(
    <<?OP_GC_BIF1, Rest0/binary>>, MMod, MSt0, #state{import_resolver = ImportResolver} = State0
) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    {FailLabel, Rest1} = decode_label(Rest0),
    {Live, Rest2} = decode_literal(Rest1),
    {Bif, Rest3} = decode_literal(Rest2),
    {MSt1, Arg, Rest4} = decode_typed_compact_term(Rest3, MMod, MSt0, State0),
    {MSt2, Dest, Rest5} = decode_gc_bif_dest(Rest4, MMod, MSt1),
    {BifModule, BifFunName, 1} = ImportResolver(Bif),
    ?TRACE("OP_GC_BIF1 ~p, ~p, ~p, ~p, ~p\n", [FailLabel, Live, Bif, Arg, Dest]),
    MSt3 = op_gc_bif1(MMod, MSt2, FailLabel, Live, Bif, BifModule, BifFunName, Arg, Dest),
    MSt4 = store_gc_bif_result(Dest, Rest4, MMod, MSt3),
    ?ASSERT_ALL_NATIVE_FREE(MSt4),
    emit_pass(Rest5, MMod, MSt4, State0);
% 125
emit_pass(
    <<?OP_GC_BIF2, Rest0/binary>>, MMod, MSt0, #state{import_resolver = ImportResolver} = State0
) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    {FailLabel, Rest1} = decode_label(Rest0),
    {Live, Rest2} = decode_literal(Rest1),
    {Bif, Rest3} = decode_literal(Rest2),
    {MSt1, Arg1, Rest4} = decode_typed_compact_term(Rest3, MMod, MSt0, State0),
    {MSt2, Arg2, Rest5} = decode_typed_compact_term(Rest4, MMod, MSt1, State0),
    {MSt3, Dest, Rest6} = decode_gc_bif_dest(Rest5, MMod, MSt2),
    {BifModule, BifFunName, 2} = ImportResolver(Bif),
    ?TRACE("OP_GC_BIF2 ~p, ~p, ~p, ~p, ~p, ~p\n", [FailLabel, Live, Bif, Arg1, Arg2, Dest]),
    MSt4 = op_gc_bif2(MMod, MSt3, FailLabel, Live, Bif, BifModule, BifFunName, Arg1, Arg2, Dest),
    MSt5 = store_gc_bif_result(Dest, Rest5, MMod, MSt4),
    ?ASSERT_ALL_NATIVE_FREE(MSt5),
    emit_pass(Rest6, MMod, MSt5, State0);
% 129
emit_pass(<<?OP_IS_BITSTR, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    {Label, Rest1} = decode_label(Rest0),
    {MSt1, Arg1, Rest2} = decode_compact_term(Rest1, MMod, MSt0, State0),
    ?TRACE("OP_IS_BITSTR ~p, ~p\n", [Label, Arg1]),
    {MSt2, Op, Own} = test_operand(MMod, MSt1, Arg1),
    MSt3a = cond_jump_to_label(
        {Op, '&', ?TERM_PRIMARY_MASK, '!=', ?TERM_PRIMARY_BOXED}, Label, MMod, MSt2
    ),
    {MSt4, Reg} = untag_after_test(MMod, MSt3a, Op, Own, Arg1),
    MSt5 = MMod:move_array_element(MSt4, Reg, 0, Reg),
    {MSt6, Reg} = MMod:and_(MSt5, {free, Reg}, ?TERM_BOXED_TAG_MASK),
    MSt7 = cond_jump_to_label(
        {'and', [
            {Reg, '!=', ?TERM_BOXED_REFC_BINARY},
            {Reg, '!=', ?TERM_BOXED_HEAP_BINARY},
            {Reg, '!=', ?TERM_BOXED_SUB_BINARY}
        ]},
        Label,
        MMod,
        MSt6
    ),
    MSt8 = MMod:free_native_registers(MSt7, [Reg]),
    ?ASSERT_ALL_NATIVE_FREE(MSt8),
    emit_pass(Rest2, MMod, MSt8, State0);
% 131
emit_pass(<<?OP_BS_TEST_UNIT, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    {Fail, Rest1} = decode_label(Rest0),
    {MSt1, Src, Rest2} = decode_typed_compact_term(Rest1, MMod, MSt0, State0),
    {Unit, Rest3} = decode_literal(Rest2),
    ?TRACE("OP_BS_TEST_UNIT ~p, ~p, ~p\n", [Fail, Src, Unit]),
    {MSt2, MatchStateRegPtr} = verify_is_match_state_and_get_ptr(MMod, MSt1, Src),
    {MSt4, BSBinaryReg, BSOffsetReg} = get_array_element_pair(MMod, MSt2, MatchStateRegPtr, 1),
    MSt5 = MMod:free_native_registers(MSt4, [MatchStateRegPtr]),
    {MSt6, BSBinarySize} = term_bit_size({free, BSBinaryReg}, MMod, MSt5),
    % BSBinarySize = source bit size
    MSt7 = MMod:sub(MSt6, BSBinarySize, BSOffsetReg),
    % BSBinarySize = (binary_size * 8) - offset = remaining bits
    MSt8 = MMod:free_native_registers(MSt7, [BSOffsetReg]),
    MSt9 = bs_fail_or_badarg_unless_multiple_of_unit(BSBinarySize, Unit, Fail, MMod, MSt8),
    MSt10 = MMod:free_native_registers(MSt9, [BSBinarySize]),
    ?ASSERT_ALL_NATIVE_FREE(MSt10),
    emit_pass(Rest3, MMod, MSt10, State0);
% 132
emit_pass(<<?OP_BS_MATCH_STRING, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    {Fail, Rest1} = decode_label(Rest0),
    {MSt1, Src, Rest2} = decode_typed_compact_term(Rest1, MMod, MSt0, State0),
    {Bits, Rest3} = decode_literal(Rest2),
    {Offset, Rest4} = decode_literal(Rest3),
    ?TRACE("OP_BS_MATCH_STRING ~p,~p,~p,~p\n", [Fail, Src, Bits, Offset]),
    {MSt2, MatchStateRegPtr} = verify_is_match_state_and_get_ptr(MMod, MSt1, Src),
    {MSt4, BSBinaryReg, BSOffsetReg} = get_array_element_pair(MMod, MSt2, MatchStateRegPtr, 1),
    {MSt5, MatchResult} = MMod:call_primitive(MSt4, ?PRIM_BITSTRING_MATCH_MODULE_STR, [
        ctx, jit_state, {free, BSBinaryReg}, BSOffsetReg, Offset, Bits
    ]),
    MSt6 = cond_jump_to_label({'(bool)', {free, MatchResult}, '==', false}, Fail, MMod, MSt5),
    MSt7 = MMod:add(MSt6, BSOffsetReg, Bits),
    MSt8 = MMod:move_to_array_element(MSt7, BSOffsetReg, MatchStateRegPtr, 2),
    MSt9 = MMod:free_native_registers(MSt8, [BSOffsetReg, MatchStateRegPtr]),
    ?ASSERT_ALL_NATIVE_FREE(MSt9),
    emit_pass(Rest4, MMod, MSt9, State0);
% 90
%% OTP 27 (and 26) only, see OP_BS_ADD below: bs_put_binary copies a bitstring
%% segment into ctx->bs at ctx->bs_offset. The copy primitive takes the segment
%% size as a term (`all\' copies the whole source) and returns the number of bits
%% written, which is what the offset advances by.
emit_pass(<<?OP_BS_PUT_BINARY, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    {Fail, Rest1} = decode_label(Rest0),
    {MSt1, Size, Rest2} = decode_typed_compact_term(Rest1, MMod, MSt0, State0),
    {Unit, Rest3} = decode_literal(Rest2),
    {Flags, Rest4} = decode_literal(Rest3),
    {MSt2, Src, Rest5} = decode_typed_compact_term(Rest4, MMod, MSt1, State0),
    ?TRACE("OP_BS_PUT_BINARY ~p,~p,~p,~p,~p\n", [Fail, Size, Unit, Flags, Src]),
    %% The emulator only builds unsigned big-endian binaries here.
    MSt3 =
        case Flags of
            0 ->
                MSt2;
            _ ->
                MMod:call_primitive_last(MSt2, ?PRIM_RAISE_ERROR, [
                    ctx, jit_state, offset, ?UNSUPPORTED_ATOM
                ])
        end,
    MSt4 = legacy_put_binary_check(Src, Size, Unit, Fail, MMod, MSt3),
    {MSt5, SizeInBits} = legacy_segment_size_term(MMod, MSt4, Size, Unit, Fail),
    {MSt6, BsReg} = MMod:get_bs(MSt5),
    {MSt7, OffsetReg} = MMod:get_bs_offset(MSt6),
    {MSt8, CopiedBits} = MMod:call_primitive(MSt7, ?PRIM_BITSTRING_COPY_BINARY, [
        {free, BsReg}, {free, OffsetReg}, unwrap_typed(Src), SizeInBits
    ]),
    MSt9 = MMod:if_block(MSt8, {CopiedBits, '<', 0}, fun(BlockSt) ->
        MMod:call_primitive_last(BlockSt, ?PRIM_HANDLE_ERROR, [
            ctx, jit_state, offset
        ])
    end),
    {MSt10, NewOffsetReg} = MMod:get_bs_offset(MSt9),
    MSt11 = MMod:add(MSt10, NewOffsetReg, CopiedBits),
    MSt12 = MMod:set_bs_offset(MSt11, NewOffsetReg),
    MSt13 = MMod:free_native_registers(MSt12, [NewOffsetReg, CopiedBits]),
    ?ASSERT_ALL_NATIVE_FREE(MSt13),
    emit_pass(Rest5, MMod, MSt13, State0);
% 91
%% OTP 27 (and 26) only, see OP_BS_ADD below: bs_put_float writes one float
%% segment into ctx->bs at ctx->bs_offset.
emit_pass(<<?OP_BS_PUT_FLOAT, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    {Fail, Rest1} = decode_label(Rest0),
    {MSt1, Size, Rest2} = decode_typed_compact_term(Rest1, MMod, MSt0, State0),
    {Unit, Rest3} = decode_literal(Rest2),
    {Flags, Rest4} = decode_literal(Rest3),
    {MSt2, Src, Rest5} = decode_typed_compact_term(Rest4, MMod, MSt1, State0),
    ?TRACE("OP_BS_PUT_FLOAT ~p,~p,~p,~p,~p\n", [Fail, Size, Unit, Flags, Src]),
    %% The insert primitive converts the value unchecked, as the emulator's
    %% OP_BS_PUT_FLOAT only does after its own term_is_number check.
    MSt2a = verify_is_number(unwrap_typed(Src), Fail, MMod, MSt2),
    {MSt3, SizeValue} = float_segment_size(Size, Fail, MMod, MSt2a),
    {MSt4, NumBits} = scale_bits(MMod, MSt3, SizeValue, Unit),
    {MSt5, BsReg} = MMod:get_bs(MSt4),
    {MSt6, OffsetReg} = MMod:get_bs_offset(MSt5),
    {MSt7, BoolResult} = MMod:call_primitive(MSt6, ?PRIM_BITSTRING_INSERT_FLOAT, [
        {free, BsReg}, {free, OffsetReg}, unwrap_typed(Src), free_if_reg(NumBits), Flags
    ]),
    MSt8 = cond_raise_badarg_or_jump_to_fail_label(
        {'(bool)', {free, BoolResult}, '==', false}, Fail, MMod, MSt7
    ),
    {MSt9, SizeValue2} = float_segment_size(Size, Fail, MMod, MSt8),
    {MSt10, NumBits2} = scale_bits(MMod, MSt9, SizeValue2, Unit),
    MSt11 = advance_bs_offset(MMod, MSt10, NumBits2),
    ?ASSERT_ALL_NATIVE_FREE(MSt11),
    emit_pass(Rest5, MMod, MSt11, State0);
% 92
%% OTP 27 (and 26) only, see OP_BS_ADD below: bs_put_string copies a literal
%% string from the module's string table into ctx->bs at ctx->bs_offset.
emit_pass(<<?OP_BS_PUT_STRING, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    {Size, Rest1} = decode_literal(Rest0),
    {Offset, Rest2} = decode_literal(Rest1),
    ?TRACE("OP_BS_PUT_STRING ~p,~p\n", [Size, Offset]),
    BitSize = Size * 8,
    {MSt1, BsReg} = MMod:get_bs(MSt0),
    {MSt2, OffsetReg} = MMod:get_bs_offset(MSt1),
    {MSt3, VoidResult} = MMod:call_primitive(MSt2, ?PRIM_BITSTRING_COPY_MODULE_STR, [
        ctx, jit_state, {free, BsReg}, {free, OffsetReg}, Offset, BitSize
    ]),
    MSt4 = MMod:free_native_registers(MSt3, [VoidResult]),
    {MSt5, NewOffsetReg} = MMod:get_bs_offset(MSt4),
    MSt6 = MMod:add(MSt5, NewOffsetReg, BitSize),
    MSt7 = MMod:set_bs_offset(MSt6, NewOffsetReg),
    MSt8 = MMod:free_native_registers(MSt7, [NewOffsetReg]),
    ?ASSERT_ALL_NATIVE_FREE(MSt8),
    emit_pass(Rest2, MMod, MSt8, State0);
% 144, 146
%% OTP 27 (and 26) only, see OP_BS_ADD below: bs_utf8_size / bs_utf16_size
%% compute the encoded size, in bytes, of a code point ahead of the matching
%% bs_put_utf8 / bs_put_utf16.
emit_pass(<<?OP_BS_UTF8_SIZE, Rest0/binary>>, MMod, MSt0, State0) ->
    emit_pass_bs_utf_size(?PRIM_BITSTRING_UTF8_SIZE, Rest0, MMod, MSt0, State0);
emit_pass(<<?OP_BS_UTF16_SIZE, Rest0/binary>>, MMod, MSt0, State0) ->
    emit_pass_bs_utf_size(?PRIM_BITSTRING_UTF16_SIZE, Rest0, MMod, MSt0, State0);
% 145
%% OTP 27 (and 26) only, see OP_BS_ADD below: bs_put_utf8 encodes a code point
%% into ctx->bs at ctx->bs_offset and advances it by the encoded size, which the
%% insert primitive returns in bytes.
emit_pass(<<?OP_BS_PUT_UTF8, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    {Fail, Rest1} = decode_label(Rest0),
    {_Flags, Rest2} = decode_literal(Rest1),
    {MSt1, Src, Rest3} = decode_typed_compact_term(Rest2, MMod, MSt0, State0),
    ?TRACE("OP_BS_PUT_UTF8 ~p,~p\n", [Fail, Src]),
    {MSt2, SrcValue} = term_to_int(Src, Fail, MMod, MSt1),
    {MSt3, BsReg} = MMod:get_bs(MSt2),
    {MSt4, OffsetReg} = MMod:get_bs_offset(MSt3),
    {MSt5, Size} = MMod:call_primitive(MSt4, ?PRIM_BITSTRING_INSERT_UTF8, [
        {free, BsReg}, {free, OffsetReg}, free_if_reg(SrcValue)
    ]),
    MSt6 = cond_raise_badarg_or_jump_to_fail_label({Size, '==', 0}, Fail, MMod, MSt5),
    MSt7 = MMod:mul(MSt6, Size, 8),
    MSt8 = advance_bs_offset(MMod, MSt7, Size),
    ?ASSERT_ALL_NATIVE_FREE(MSt8),
    emit_pass(Rest3, MMod, MSt8, State0);
% 147
%% OTP 27 (and 26) only, see OP_BS_ADD below.
emit_pass(<<?OP_BS_PUT_UTF16, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    {Fail, Rest1} = decode_label(Rest0),
    {Flags, Rest2} = decode_literal(Rest1),
    {MSt1, Src, Rest3} = decode_typed_compact_term(Rest2, MMod, MSt0, State0),
    ?TRACE("OP_BS_PUT_UTF16 ~p,~p,~p\n", [Fail, Flags, Src]),
    {MSt2, SrcValue} = term_to_int(Src, Fail, MMod, MSt1),
    {MSt3, BsReg} = MMod:get_bs(MSt2),
    {MSt4, OffsetReg} = MMod:get_bs_offset(MSt3),
    {MSt5, Size} = MMod:call_primitive(MSt4, ?PRIM_BITSTRING_INSERT_UTF16, [
        {free, BsReg}, {free, OffsetReg}, free_if_reg(SrcValue), Flags
    ]),
    MSt6 = cond_raise_badarg_or_jump_to_fail_label({Size, '==', 0}, Fail, MMod, MSt5),
    MSt7 = MMod:mul(MSt6, Size, 8),
    MSt8 = advance_bs_offset(MMod, MSt7, Size),
    ?ASSERT_ALL_NATIVE_FREE(MSt8),
    emit_pass(Rest3, MMod, MSt8, State0);
% 148
%% OTP 27 (and 26) only, see OP_BS_ADD below: utf32 is always four bytes.
emit_pass(<<?OP_BS_PUT_UTF32, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    {Fail, Rest1} = decode_label(Rest0),
    {Flags, Rest2} = decode_literal(Rest1),
    {MSt1, Src, Rest3} = decode_typed_compact_term(Rest2, MMod, MSt0, State0),
    ?TRACE("OP_BS_PUT_UTF32 ~p,~p,~p\n", [Fail, Flags, Src]),
    {MSt2, SrcValue} = term_to_int(Src, Fail, MMod, MSt1),
    {MSt3, BsReg} = MMod:get_bs(MSt2),
    {MSt4, OffsetReg} = MMod:get_bs_offset(MSt3),
    {MSt5, BoolResult} = MMod:call_primitive(MSt4, ?PRIM_BITSTRING_INSERT_UTF32, [
        {free, BsReg}, {free, OffsetReg}, free_if_reg(SrcValue), Flags
    ]),
    MSt6 = cond_raise_badarg_or_jump_to_fail_label(
        {'(bool)', {free, BoolResult}, '==', false}, Fail, MMod, MSt5
    ),
    MSt7 = advance_bs_offset(MMod, MSt6, 32),
    ?ASSERT_ALL_NATIVE_FREE(MSt7),
    emit_pass(Rest3, MMod, MSt7, State0);
% 111
%% OTP 27 (and 26) only: bs_add belongs to the legacy binary construction family
%% (bs_add, bs_init_bits, bs_append, bs_private_append, bs_put_*, bs_utf*_size),
%% which those releases emit in place of bs_create_bin when a module is compiled
%% with `no_bs_create_bin'. OTP 28 and later never emit it -- the compiler has no
%% option to go back to the legacy instructions -- so this clause is dead code on
%% anything newer, and it is only reachable from modules compiled by OTP =< 27.
%%
%% It accumulates the size of the binary about to be built, ahead of the
%% bs_init_bits / bs_append that allocates it: Dest = (Src1 + Src2) * Unit, with
%% both operands verified to be integers, like the emulator's OP_BS_ADD.
emit_pass(<<?OP_BS_ADD, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    {Fail, Rest1} = decode_label(Rest0),
    {MSt1, Src1, Rest2} = decode_typed_compact_term(Rest1, MMod, MSt0, State0),
    {MSt2, Src2, Rest3} = decode_typed_compact_term(Rest2, MMod, MSt1, State0),
    {Unit, Rest4} = decode_literal(Rest3),
    {MSt3, Dest, Rest5} = decode_dest(Rest4, MMod, MSt2),
    ?TRACE("OP_BS_ADD ~p,~p,~p,~p,~p\n", [Fail, Src1, Src2, Unit, Dest]),
    {MSt4, Val1} = term_to_int(Src1, Fail, MMod, MSt3),
    {MSt5, Val2} = term_to_int(Src2, Fail, MMod, MSt4),
    %% Dest = Src1 + Src2 * Unit: only the second operand is scaled.
    {MSt7, SumReg} =
        case {Val1, Val2} of
            {V1, V2} when is_integer(V1), is_integer(V2) ->
                MMod:move_to_native_register(MSt5, V1 + V2 * Unit);
            {V1, V2} when is_integer(V2) ->
                {MMod:add(MSt5, V1, V2 * Unit), V1};
            {V1, V2} when is_integer(V1) ->
                MSt6 = MMod:mul(MSt5, V2, Unit),
                {MMod:add(MSt6, V2, V1), V2};
            {V1, V2} ->
                MSt6 = MMod:mul(MSt5, V2, Unit),
                MSt6a = MMod:add(MSt6, V1, V2),
                {MMod:free_native_registers(MSt6a, [V2]), V1}
        end,
    %% Re-tag the byte/bit count as a small integer.
    MSt8 = MMod:shift_left(MSt7, SumReg, 4),
    MSt9 = MMod:or_(MSt8, SumReg, ?TERM_INTEGER_TAG),
    MSt10 = MMod:move_to_vm_register(MSt9, SumReg, Dest),
    MSt11 = MMod:free_native_registers(MSt10, [SumReg, Dest]),
    ?ASSERT_ALL_NATIVE_FREE(MSt11),
    emit_pass(Rest5, MMod, MSt11, State0);
% 133
emit_pass(<<?OP_BS_INIT_WRITABLE, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    ?TRACE("OP_BS_INIT_WRITABLE\n", []),
    HeapSize = term_binary_heap_size(0, MMod),
    {MSt1, MemoryEnsureFreeReg} = MMod:call_primitive(
        MSt0, ?PRIM_MEMORY_ENSURE_FREE_WITH_ROOTS, [
            ctx, jit_state, HeapSize, 0, ?MEMORY_CAN_SHRINK
        ]
    ),
    MSt2 = handle_error_if({'(bool)', {free, MemoryEnsureFreeReg}, '==', false}, MMod, MSt1),
    {MSt3, CreatedBin} = MMod:call_primitive(MSt2, ?PRIM_TERM_CREATE_EMPTY_BINARY, [ctx, 0]),
    MSt4 = MMod:if_block(MSt3, {CreatedBin, '==', ?TERM_INVALID_TERM}, fun(BSt0) ->
        MMod:call_primitive_last(BSt0, ?PRIM_RAISE_ERROR, [
            ctx, jit_state, offset, ?OUT_OF_MEMORY_ATOM
        ])
    end),
    MSt5 = MMod:set_bs(MSt4, CreatedBin),
    MSt6 = MMod:move_to_vm_register(MSt5, CreatedBin, {x_reg, 0}),
    MSt7 = MMod:free_native_registers(MSt6, [CreatedBin]),
    ?ASSERT_ALL_NATIVE_FREE(MSt7),
    emit_pass(Rest0, MMod, MSt7, State0);
% 89
%% OTP 27 (and 26) only, see OP_BS_ADD above: bs_put_integer writes one integer
%% segment into the binary bs_init_bits/bs_append recorded in ctx->bs, at
%% ctx->bs_offset, then advances that offset. The insert primitive is the one
%% bs_create_bin already uses, and it takes the value as a term, so bignum
%% sources need no special case here.
emit_pass(<<?OP_BS_PUT_INTEGER, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    {Fail, Rest1} = decode_label(Rest0),
    {MSt1, Size, Rest2} = decode_typed_compact_term(Rest1, MMod, MSt0, State0),
    {Unit, Rest3} = decode_literal(Rest2),
    {Flags, Rest4} = decode_literal(Rest3),
    {MSt2, Src, Rest5} = decode_typed_compact_term(Rest4, MMod, MSt1, State0),
    ?TRACE("OP_BS_PUT_INTEGER ~p,~p,~p,~p,~p\n", [Fail, Size, Unit, Flags, Src]),
    MSt3 = verify_is_any_integer(Src, Fail, MMod, MSt2),
    {MSt4, SizeValue} = term_to_int(Size, Fail, MMod, MSt3),
    %% Field width in bits is Size * Unit; a literal size folds at compile time,
    %% a register one is scaled in place.
    {MSt5, NumBits} = scale_bits(MMod, MSt4, SizeValue, Unit),
    {MSt6, BsReg} = MMod:get_bs(MSt5),
    {MSt7, OffsetReg} = MMod:get_bs_offset(MSt6),
    %% The source is passed as the VM operand it already is: the backends load it
    %% straight into the parameter register, one native register less to shuffle
    %% (armv6m runs out otherwise). The binary, the offset and a non-literal
    %% width are consumed by the call, and recomputed after it -- cheaper than
    %% keeping them live across it.
    {MSt9, BoolResult} = MMod:call_primitive(MSt7, ?PRIM_BITSTRING_INSERT_INTEGER, [
        {free, BsReg}, {free, OffsetReg}, unwrap_typed(Src), free_if_reg(NumBits), Flags
    ]),
    MSt10 = cond_raise_badarg_or_jump_to_fail_label(
        {'(bool)', {free, BoolResult}, '==', false}, Fail, MMod, MSt9
    ),
    {MSt11, SizeValue2} = term_to_int(Size, Fail, MMod, MSt10),
    {MSt12, NumBits2} = scale_bits(MMod, MSt11, SizeValue2, Unit),
    {MSt13, NewOffsetReg} = MMod:get_bs_offset(MSt12),
    MSt14 = MMod:add(MSt13, NewOffsetReg, NumBits2),
    MSt15 = MMod:set_bs_offset(MSt14, NewOffsetReg),
    MSt16 = MMod:free_native_registers(MSt15, [NewOffsetReg, NumBits2]),
    ?ASSERT_ALL_NATIVE_FREE(MSt16),
    emit_pass(Rest5, MMod, MSt16, State0);
% 137
%% OTP 27 (and 26) only, see OP_BS_ADD above: bs_init_bits allocates the binary
%% that the bs_put_* opcodes of the legacy family then fill in place, recording
%% it in ctx->bs with a zero bit offset. A non-byte-aligned total is stored whole
%% and the destination gets a sub-binary carrying the trailing bit count, exactly
%% as bs_create_bin does.
emit_pass(<<?OP_BS_INIT_BITS, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    {Fail, Rest1} = decode_label(Rest0),
    {MSt1, Size, Rest2} = decode_typed_compact_term(Rest1, MMod, MSt0, State0),
    {Words, Rest3} = decode_allocator_list(MMod, Rest2),
    {Live, Rest4} = decode_literal(Rest3),
    {Flags, Rest5} = decode_literal(Rest4),
    {MSt2, Dest, Rest6} = decode_dest(Rest5, MMod, MSt1),
    ?TRACE("OP_BS_INIT_BITS ~p,~p,~p,~p,~p,~p\n", [Fail, Size, Words, Live, Flags, Dest]),
    %% The emulator rejects any flag here (only unsigned big-endian is built).
    MSt3 =
        case Flags of
            0 ->
                MSt2;
            _ ->
                MMod:call_primitive_last(MSt2, ?PRIM_RAISE_ERROR, [
                    ctx, jit_state, offset, ?UNSUPPORTED_ATOM
                ])
        end,
    {MSt4, SizeBits} = term_to_int(Size, Fail, MMod, MSt3),
    MSt5 = emit_pass_bs_init_bits(
        MMod, MSt4, SizeBits, Words, Live, Dest
    ),
    ?ASSERT_ALL_NATIVE_FREE(MSt5),
    emit_pass(Rest6, MMod, MSt5, State0);
% 134
%% OTP 27 (and 26) only, see OP_BS_ADD above: bs_append starts a new binary that
%% carries over the bits of an existing one, leaving ctx->bs_offset at the source
%% bit size so the following bs_put_* opcodes append to it.
emit_pass(<<?OP_BS_APPEND, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    {Fail, Rest1} = decode_label(Rest0),
    {MSt1, Size, Rest2} = decode_typed_compact_term(Rest1, MMod, MSt0, State0),
    %% Extra heap words, a number or an allocation list, reserved on top of
    %% the binary as the emulator does.
    {Extra, Rest3} = decode_allocator_list(MMod, Rest2),
    {Live, Rest4} = decode_literal(Rest3),
    {Unit, Rest5} = decode_literal(Rest4),
    {MSt2, Src, Rest6} = decode_typed_compact_term(Rest5, MMod, MSt1, State0),
    %% Flags: only unsigned big-endian binaries are built here.
    Rest7 = skip_compact_term(Rest6),
    {MSt3, Dest, Rest8} = decode_dest(Rest7, MMod, MSt2),
    ?TRACE("OP_BS_APPEND ~p,~p,~p,~p,~p,~p\n", [Fail, Size, Live, Unit, Src, Dest]),
    MSt4 = emit_pass_bs_append(
        legacy_append, MMod, MSt3, Size, Extra, Unit, Live, Src, Dest, Fail
    ),
    ?ASSERT_ALL_NATIVE_FREE(MSt4),
    emit_pass(Rest8, MMod, MSt4, State0);
% 135
%% OTP 27 (and 26) only, see OP_BS_ADD above: bs_private_append is bs_append on a
%% binary known to have a single reference, so the storage is grown in place when
%% the source owns whole bytes.
emit_pass(<<?OP_BS_PRIVATE_APPEND, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    {Fail, Rest1} = decode_label(Rest0),
    {MSt1, Size, Rest2} = decode_typed_compact_term(Rest1, MMod, MSt0, State0),
    {Unit, Rest3} = decode_literal(Rest2),
    {MSt2, Src, Rest4} = decode_typed_compact_term(Rest3, MMod, MSt1, State0),
    Rest5 = skip_compact_term(Rest4),
    {MSt3, Dest, Rest6} = decode_dest(Rest5, MMod, MSt2),
    ?TRACE("OP_BS_PRIVATE_APPEND ~p,~p,~p,~p\n", [Fail, Size, Unit, Src, Dest]),
    MSt4 = emit_pass_bs_append(
        private_append, MMod, MSt3, Size, 0, Unit, ?MAX_REG, Src, Dest, Fail
    ),
    ?ASSERT_ALL_NATIVE_FREE(MSt4),
    emit_pass(Rest6, MMod, MSt4, State0);
% 136
emit_pass(<<?OP_TRIM, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    {NWords, Rest1} = decode_literal(Rest0),
    {_NRemaining, Rest2} = decode_literal(Rest1),
    ?TRACE("OP_TRIM ~p, ~p\n", [NWords, _NRemaining]),
    MSt1 = MMod:increment_sp(MSt0, NWords),
    ?ASSERT_ALL_NATIVE_FREE(MSt1),
    emit_pass(Rest2, MMod, MSt1, State0);
% 138
emit_pass(<<?OP_BS_GET_UTF8, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    {Fail, Rest1} = decode_label(Rest0),
    {MSt1, Src, Rest2} = decode_compact_term(Rest1, MMod, MSt0, State0),
    Rest3 = skip_compact_term(Rest2),
    Rest4 = skip_compact_term(Rest3),
    {MSt2, Value} = MMod:call_primitive(MSt1, ?PRIM_BITSTRING_GET_UTF8, [{free, Src}]),
    MSt3 = cond_jump_to_label({Value, '==', 0}, Fail, MMod, MSt2),
    {MSt4, Dest, Rest5} = decode_dest(Rest4, MMod, MSt3),
    ?TRACE("OP_BS_GET_UTF8 ~p,~p,~p\n", [Fail, Src, Dest]),
    MSt5 = MMod:move_to_vm_register(MSt4, Value, Dest),
    MSt6 = MMod:free_native_registers(MSt5, [Value, Dest]),
    ?ASSERT_ALL_NATIVE_FREE(MSt6),
    emit_pass(Rest5, MMod, MSt6, State0);
% 139
emit_pass(<<?OP_BS_SKIP_UTF8, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    {Fail, Rest1} = decode_label(Rest0),
    {MSt1, Src, Rest2} = decode_compact_term(Rest1, MMod, MSt0, State0),
    Rest3 = skip_compact_term(Rest2),
    Rest4 = skip_compact_term(Rest3),
    {MSt2, Value} = MMod:call_primitive(MSt1, ?PRIM_BITSTRING_GET_UTF8, [{free, Src}]),
    MSt3 = cond_jump_to_label({{free, Value}, '==', 0}, Fail, MMod, MSt2),
    ?TRACE("OP_BS_SKIP_UTF8 ~p,~p\n", [Fail, Src]),
    ?ASSERT_ALL_NATIVE_FREE(MSt3),
    emit_pass(Rest4, MMod, MSt3, State0);
% 140
emit_pass(<<?OP_BS_GET_UTF16, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    {Fail, Rest1} = decode_label(Rest0),
    {MSt1, Src, Rest2} = decode_compact_term(Rest1, MMod, MSt0, State0),
    Rest3 = skip_compact_term(Rest2),
    {FlagsValue, Rest4} = decode_literal(Rest3),
    {MSt2, Value} = MMod:call_primitive(MSt1, ?PRIM_BITSTRING_GET_UTF16, [
        {free, Src}, {free, FlagsValue}
    ]),
    MSt3 = cond_jump_to_label({Value, '==', 0}, Fail, MMod, MSt2),
    {MSt4, Dest, Rest5} = decode_dest(Rest4, MMod, MSt3),
    ?TRACE("OP_BS_GET_UTF16 ~p,~p,~p,~p\n", [Fail, Src, FlagsValue, Dest]),
    MSt5 = MMod:move_to_vm_register(MSt4, Value, Dest),
    MSt6 = MMod:free_native_registers(MSt5, [Value, Dest]),
    ?ASSERT_ALL_NATIVE_FREE(MSt6),
    emit_pass(Rest5, MMod, MSt6, State0);
% 141
emit_pass(<<?OP_BS_SKIP_UTF16, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    {Fail, Rest1} = decode_label(Rest0),
    {MSt1, Src, Rest2} = decode_compact_term(Rest1, MMod, MSt0, State0),
    Rest3 = skip_compact_term(Rest2),
    {FlagsValue, Rest4} = decode_literal(Rest3),
    {MSt2, Value} = MMod:call_primitive(MSt1, ?PRIM_BITSTRING_GET_UTF16, [
        {free, Src}, {free, FlagsValue}
    ]),
    MSt3 = cond_jump_to_label({{free, Value}, '==', 0}, Fail, MMod, MSt2),
    ?TRACE("OP_BS_SKIP_UTF16 ~p,~p,~p\n", [Fail, Src, FlagsValue]),
    ?ASSERT_ALL_NATIVE_FREE(MSt3),
    emit_pass(Rest4, MMod, MSt3, State0);
% 142
emit_pass(<<?OP_BS_GET_UTF32, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    {Fail, Rest1} = decode_label(Rest0),
    {MSt1, Src, Rest2} = decode_compact_term(Rest1, MMod, MSt0, State0),
    Rest3 = skip_compact_term(Rest2),
    {FlagsValue, Rest4} = decode_literal(Rest3),
    {MSt2, Value} = MMod:call_primitive(MSt1, ?PRIM_BITSTRING_GET_UTF32, [
        {free, Src}, {free, FlagsValue}
    ]),
    MSt3 = cond_jump_to_label({Value, '==', 0}, Fail, MMod, MSt2),
    {MSt4, Dest, Rest5} = decode_dest(Rest4, MMod, MSt3),
    ?TRACE("OP_BS_GET_UTF32 ~p,~p,~p,~p\n", [Fail, Src, FlagsValue, Dest]),
    MSt5 = MMod:move_to_vm_register(MSt4, Value, Dest),
    MSt6 = MMod:free_native_registers(MSt5, [Value, Dest]),
    ?ASSERT_ALL_NATIVE_FREE(MSt6),
    emit_pass(Rest5, MMod, MSt6, State0);
% 143
emit_pass(<<?OP_BS_SKIP_UTF32, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    {Fail, Rest1} = decode_label(Rest0),
    {MSt1, Src, Rest2} = decode_compact_term(Rest1, MMod, MSt0, State0),
    Rest3 = skip_compact_term(Rest2),
    {FlagsValue, Rest4} = decode_literal(Rest3),
    {MSt2, Value} = MMod:call_primitive(MSt1, ?PRIM_BITSTRING_GET_UTF32, [
        {free, Src}, {free, FlagsValue}
    ]),
    MSt3 = cond_jump_to_label({{free, Value}, '==', 0}, Fail, MMod, MSt2),
    ?TRACE("OP_BS_SKIP_UTF32 ~p,~p,~p\n", [Fail, Src, FlagsValue]),
    ?ASSERT_ALL_NATIVE_FREE(MSt3),
    emit_pass(Rest4, MMod, MSt3, State0);
% 152
emit_pass(<<?OP_GC_BIF3, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    {FailLabel, Rest1} = decode_label(Rest0),
    {Live, Rest2} = decode_literal(Rest1),
    {Bif, Rest3} = decode_literal(Rest2),
    {MSt3, FuncPtr} = resolve_gcbif_func_ptr(MMod, MSt0, Live, Bif),
    {MSt4, Arg1, Rest4} = decode_compact_term(Rest3, MMod, MSt3, State0),
    {MSt5, Arg2, Rest5} = decode_compact_term(Rest4, MMod, MSt4, State0),
    {MSt6, Arg3, Rest6} = decode_compact_term(Rest5, MMod, MSt5, State0),
    {MSt7, Dest, Rest7} = decode_dest(Rest6, MMod, MSt6),
    ?TRACE("OP_GC_BIF3 ~p, ~p, ~p, ~p, ~p, ~p, ~p\n", [FailLabel, Live, Bif, Arg1, Arg2, Arg3, Dest]),
    {MSt8, ResultReg} = MMod:call_func_ptr(MSt7, {free, FuncPtr}, [
        ctx, FailLabel, live_roots(Live), {free, Arg1}, {free, Arg2}, {free, Arg3}
    ]),
    MSt9 = bif_faillabel_test(FailLabel, MMod, MSt8, {free, ResultReg}, {free, Dest}),
    ?ASSERT_ALL_NATIVE_FREE(MSt9),
    emit_pass(Rest7, MMod, MSt9, State0);
% 153
emit_pass(
    <<?OP_LINE, Rest0/binary>>,
    MMod,
    MSt,
    #state{line_offsets = AccLines} = State0
) ->
    {Line, Rest1} = decode_literal(Rest0),
    ?TRACE("OP_LINE ~p\n", [Line]),
    MSt0 = ?DWARF_LINE(MMod, MSt, Line),
    MSt1 = ?TRACK_LINE(MMod, MSt0, Line),
    Offset = MMod:offset(MSt1),
    emit_pass(Rest1, MMod, MSt1, State0#state{
        line_offsets = [{Line, Offset} | AccLines],
        current_line = Line
    });
% 154
emit_pass(<<?OP_PUT_MAP_ASSOC, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    {_Label, Rest1} = decode_label(Rest0),
    {MSt1, Src, Rest2} = decode_compact_term(Rest1, MMod, MSt0, State0),
    {Live, Rest4} = decode_literal(skip_compact_term(Rest2)),
    ?TRACE("OP_PUT_MAP_ASSOC ~p,~p,~p,[", [_Label, Src, Live]),
    {ListSize, Rest5} = decode_extended_list_header(Rest4),
    case ListSize of
        2 ->
            % Single key (the dominant Map#{K => V} shape): one primitive trims,
            % makes room and updates.
            put_map_assoc_one(Src, Rest2, Live, Rest5, MMod, MSt1, State0);
        _ ->
            {MSt3, NewEntriesReg} = MMod:move_to_native_register(MSt1, 0),
            % First iteration to compute size
            NumElements = ListSize div 2,
            {MSt4, _Rest6a} = lists:foldl(
                fun(_Index, {ASt0, ARest0}) ->
                    {ASt1, Key, ARest1} = decode_compact_term(ARest0, MMod, ASt0, State0),
                    ARest2 = skip_compact_term(ARest1),
                    {ASt2, PosReg} = MMod:call_primitive(ASt1, ?PRIM_TERM_FIND_MAP_POS, [
                        ctx, Src, {free, Key}
                    ]),
                    ASt3 = MMod:if_block(ASt2, {'(int)', PosReg, '==', ?TERM_MAP_NOT_FOUND}, fun(
                        BSt0
                    ) ->
                        MMod:add(BSt0, NewEntriesReg, 1)
                    end),
                    ASt4 = MMod:if_block(
                        ASt3, {'(int)', {free, PosReg}, '==', ?TERM_MAP_MEMORY_ALLOC_FAIL}, fun(
                            BSt0
                        ) ->
                            MMod:call_primitive_last(BSt0, ?PRIM_RAISE_ERROR, [
                                ctx, jit_state, offset, ?OUT_OF_MEMORY_ATOM
                            ])
                        end
                    ),
                    {ASt4, ARest2}
                end,
                {MSt3, Rest5},
                lists:seq(1, NumElements)
            ),
            % Heap words to reserve: computed in C because a large (tree-backed) result
            % map has a very different footprint than a flat one. Src is still valid
            % here (the ensure_free below may relocate it, returning NewSrc).
            {MSt6, SrcSizeReg} = MMod:call_primitive(MSt4, ?PRIM_PUT_MAP_HEAP_NEED, [
                ctx, Src, NewEntriesReg, NumElements
            ]),
            {MSt9, NewSrc} = trim_and_ensure_free_with_extra_root(
                Src, Live, {free, SrcSizeReg}, MMod, MSt6
            ),
            % Second iteration to prepare KV pairs
            {MSt10, KVReg} = MMod:call_primitive(MSt9, ?PRIM_MALLOC, [
                ctx, jit_state, ListSize * MMod:word_size()
            ]),
            MSt11 = handle_error_if({KVReg, '==', 0}, MMod, MSt10),
            {MSt12, Rest6} = lists:foldl(
                fun(Index, {ASt0, ARest0}) ->
                    {ASt1, Key, ARest1} = decode_compact_term(ARest0, MMod, ASt0, State0),
                    {ASt2, Value, ARest2} = decode_compact_term(ARest1, MMod, ASt1, State0),
                    ?TRACE("(~p,~p),", [Key, Value]),
                    ASt3 = MMod:move_to_array_element(ASt2, Key, KVReg, Index * 2),
                    ASt4 = MMod:move_to_array_element(ASt3, Value, KVReg, (Index * 2) + 1),
                    ASt5 = MMod:free_native_registers(ASt4, [Key, Value]),
                    {ASt5, ARest2}
                end,
                {MSt11, Rest5},
                lists:seq(0, NumElements - 1)
            ),
            ?TRACE("]\n", []),
            {MSt13, PutMapAssocReg} = MMod:call_primitive(MSt12, ?PRIM_PUT_MAP_ASSOC, [
                ctx, jit_state, {free, NewSrc}, {free, NewEntriesReg}, NumElements, KVReg
            ]),
            {MSt14, FreeReg} = MMod:call_primitive(MSt13, ?PRIM_FREE, [{free, KVReg}]),
            MSt15 = MMod:free_native_registers(MSt14, [FreeReg]),
            MSt16 = handle_error_if({PutMapAssocReg, '==', 0}, MMod, MSt15),
            {MSt17, _} = store_result(PutMapAssocReg, Rest2, MMod, MSt16),
            ?ASSERT_ALL_NATIVE_FREE(MSt17),
            emit_pass(Rest6, MMod, MSt17, State0)
    end;
% 155
emit_pass(<<?OP_PUT_MAP_EXACT, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    {Label, Rest1} = decode_label(Rest0),
    {MSt1, Src, Rest2} = decode_compact_term(Rest1, MMod, MSt0, State0),
    {Live, Rest4} = decode_literal(skip_compact_term(Rest2)),
    ?TRACE("OP_PUT_MAP_EXACT ~p,~p,~p,[", [Label, Src, Live]),
    {ListSize, Rest5} = decode_extended_list_header(Rest4),
    case ListSize of
        2 ->
            % Single key (the dominant Map#{K := V} shape): one primitive trims,
            % makes room, finds the key and updates at the position it found.
            put_map_exact_one(Label, Src, Rest2, Live, Rest5, MMod, MSt1, State0);
        _ ->
            % Make sure every key from list is in src
            NumElements = ListSize div 2,
            {MSt3, Rest6} = lists:foldl(
                fun(_Index, {ASt0, ARest0}) ->
                    {ASt1, Key, ARest1} = decode_compact_term(ARest0, MMod, ASt0, State0),
                    ARest2 = skip_compact_term(ARest1),
                    {ASt2, PosReg} = MMod:call_primitive(ASt1, ?PRIM_TERM_FIND_MAP_POS, [
                        ctx, Src, {free, Key}
                    ]),
                    % A missing required key (:=) fails the guard when a fail label is
                    % set (label /= 0); only raise badarg in body context (label == 0).
                    ASt3 = cond_raise_badarg_or_jump_to_fail_label(
                        {'(int)', PosReg, '==', ?TERM_MAP_NOT_FOUND}, Label, MMod, ASt2
                    ),
                    ASt4 = MMod:if_block(
                        ASt3, {'(int)', {free, PosReg}, '==', ?TERM_MAP_MEMORY_ALLOC_FAIL}, fun(
                            BSt0
                        ) ->
                            MMod:call_primitive_last(BSt0, ?PRIM_RAISE_ERROR, [
                                ctx, jit_state, offset, ?OUT_OF_MEMORY_ATOM
                            ])
                        end
                    ),
                    {ASt4, ARest2}
                end,
                {MSt1, Rest5},
                lists:seq(1, NumElements)
            ),
            % Every key is present, so an exact update is an assoc with zero new
            % entries: reuse PRIM_PUT_MAP_ASSOC, which updates existing keys in place
            % for flat maps and path-copies for tree-backed maps. Heap reservation is
            % computed in C (PRIM_PUT_MAP_HEAP_NEED) with new_entries = 0.
            {MSt4, SrcSizeReg} = MMod:call_primitive(MSt3, ?PRIM_PUT_MAP_HEAP_NEED, [
                ctx, Src, 0, NumElements
            ]),
            {MSt7, NewSrc} = trim_and_ensure_free_with_extra_root(
                Src, Live, {free, SrcSizeReg}, MMod, MSt4
            ),
            {MSt8, KVReg} = MMod:call_primitive(MSt7, ?PRIM_MALLOC, [
                ctx, jit_state, ListSize * MMod:word_size()
            ]),
            MSt9 = handle_error_if({KVReg, '==', 0}, MMod, MSt8),
            {MSt10, Rest6} = lists:foldl(
                fun(Index, {ASt0, ARest0}) ->
                    {ASt1, Key, ARest1} = decode_compact_term(ARest0, MMod, ASt0, State0),
                    {ASt2, Value, ARest2} = decode_compact_term(ARest1, MMod, ASt1, State0),
                    ?TRACE("(~p,~p),", [Key, Value]),
                    ASt3 = MMod:move_to_array_element(ASt2, Key, KVReg, Index * 2),
                    ASt4 = MMod:move_to_array_element(ASt3, Value, KVReg, (Index * 2) + 1),
                    ASt5 = MMod:free_native_registers(ASt4, [Key, Value]),
                    {ASt5, ARest2}
                end,
                {MSt9, Rest5},
                lists:seq(0, NumElements - 1)
            ),
            ?TRACE("]\n", []),
            {MSt11, PutMapAssocReg} = MMod:call_primitive(MSt10, ?PRIM_PUT_MAP_ASSOC, [
                ctx, jit_state, {free, NewSrc}, 0, NumElements, KVReg
            ]),
            {MSt12, FreeReg} = MMod:call_primitive(MSt11, ?PRIM_FREE, [{free, KVReg}]),
            MSt13 = MMod:free_native_registers(MSt12, [FreeReg]),
            MSt14 = handle_error_if({PutMapAssocReg, '==', 0}, MMod, MSt13),
            {MSt15, _} = store_result(PutMapAssocReg, Rest2, MMod, MSt14),
            ?ASSERT_ALL_NATIVE_FREE(MSt15),
            emit_pass(Rest6, MMod, MSt15, State0)
    end;
% 156
emit_pass(<<?OP_IS_MAP, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    {Label, Rest1} = decode_label(Rest0),
    {MSt1, Arg1, Rest2} = decode_compact_term(Rest1, MMod, MSt0, State0),
    ?TRACE("OP_IS_MAP ~p, ~p\n", [Label, Arg1]),
    MSt2 = verify_is_boxed_with_tag(Label, {free, Arg1}, ?TERM_BOXED_MAP, MMod, MSt1),
    ?ASSERT_ALL_NATIVE_FREE(MSt2),
    emit_pass(Rest2, MMod, MSt2, State0);
% 157
emit_pass(<<?OP_HAS_MAP_FIELDS, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    {Label, Rest1} = decode_label(Rest0),
    {MSt1, Src, Rest2} = decode_compact_term(Rest1, MMod, MSt0, State0),
    {ListSize, Rest3} = decode_extended_list_header(Rest2),
    ?TRACE("OP_HAS_MAP_FIELDS ~p,~p,[", [Label, Src]),
    {MSt2, Key1, Rest4} = decode_compact_term(Rest3, MMod, MSt1, State0),
    ?TRACE("~p", [Key1]),
    {MSt3, PosReg1} = MMod:call_primitive(MSt2, ?PRIM_TERM_FIND_MAP_POS, [ctx, Src, {free, Key1}]),
    MSt4 = cond_jump_to_label({'(int)', PosReg1, '==', ?TERM_MAP_NOT_FOUND}, Label, MMod, MSt3),
    MSt5 = MMod:if_block(MSt4, {'(int)', {free, PosReg1}, '==', ?TERM_MAP_MEMORY_ALLOC_FAIL}, fun(
        BSt0
    ) ->
        MMod:call_primitive_last(BSt0, ?PRIM_RAISE_ERROR, [
            ctx, jit_state, offset, ?OUT_OF_MEMORY_ATOM
        ])
    end),
    {MSt6, Rest5} = lists:foldl(
        fun(_Index, {AccMSt0, AccRest0}) ->
            {AccMSt1, Key, AccRest1} = decode_compact_term(AccRest0, MMod, AccMSt0, State0),
            ?TRACE(",~p", [Key]),
            {AccMSt2, PosReg} = MMod:call_primitive(AccMSt1, ?PRIM_TERM_FIND_MAP_POS, [
                ctx, Src, Key
            ]),
            AccMSt3 = cond_jump_to_label(
                {'(int)', PosReg, '==', ?TERM_MAP_NOT_FOUND}, Label, MMod, AccMSt2
            ),
            AccMSt4 = MMod:if_block(
                AccMSt3, {'(int)', {free, PosReg}, '==', ?TERM_MAP_MEMORY_ALLOC_FAIL}, fun(BSt0) ->
                    % TODO: previous implementation yielded a slightly smaller code as raise block was shared.
                    MMod:call_primitive_last(BSt0, ?PRIM_RAISE_ERROR, [
                        ctx, jit_state, offset, ?OUT_OF_MEMORY_ATOM
                    ])
                end
            ),
            AccMSt5 = MMod:free_native_registers(AccMSt4, [Key]),
            {AccMSt5, AccRest1}
        end,
        {MSt5, Rest4},
        lists:seq(2, ListSize)
    ),
    ?TRACE("]\n", []),
    MSt7 = MMod:free_native_registers(MSt6, [Src]),
    ?ASSERT_ALL_NATIVE_FREE(MSt7),
    emit_pass(Rest5, MMod, MSt7, State0);
% 158
emit_pass(<<?OP_GET_MAP_ELEMENTS, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    {Label, Rest1} = decode_label(Rest0),
    {MSt1, Src, Rest2} = decode_compact_term(Rest1, MMod, MSt0, State0),
    {ListSize, Rest3} = decode_extended_list_header(Rest2),
    ?TRACE("OP_GET_MAP_ELEMENTS ~p,~p,[", [Label, Src]),
    KeysCount = ListSize div 2,
    %% With several keys, the map is read again after a value is stored, which may
    %% be where the map was: use a copy.
    {MSt2, MapOp, Own} =
        case KeysCount of
            1 ->
                test_operand(MMod, MSt1, Src);
            _ ->
                {MSt1a, MapReg} = MMod:move_to_native_register(MSt1, Src),
                {MSt1a, MapReg, owned}
        end,
    {MSt3, Rest4} = lists:foldl(
        fun(Index, {AccMSt0, AccRest0}) ->
            {AccMSt1, Key, AccRest1} = decode_compact_term(AccRest0, MMod, AccMSt0, State0),
            ?TRACE(",~p", [Key]),
            {AccMSt2, Dest, AccRest2} = decode_dest(AccRest1, MMod, AccMSt1),
            ?TRACE(",~p", [Dest]),
            %% The last call does not have to keep the map
            Map =
                case Index of
                    KeysCount -> test_operand_arg(MapOp, Own);
                    _ -> MapOp
                end,
            {get_map_element(MMod, AccMSt2, Map, Key, Dest, Label), AccRest2}
        end,
        {MSt2, Rest3},
        lists:seq(1, KeysCount)
    ),
    ?TRACE("]\n", []),
    ?ASSERT_ALL_NATIVE_FREE(MSt3),
    emit_pass(Rest4, MMod, MSt3, State0);
% 159
emit_pass(
    <<?OP_IS_TAGGED_TUPLE, Rest0/binary>>, MMod, MSt0, #state{atom_resolver = AtomResolver} = State0
) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    {Label, Rest1} = decode_label(Rest0),
    {MSt1, TypedArg1, Rest2} = decode_typed_compact_term(Rest1, MMod, MSt0, State0),
    {Arity, Rest3} = decode_literal(Rest2),
    {AtomIndex, Rest4} = decode_atom(Rest3),
    %% The Type chunk may prove the source is already a tuple (record matches
    %% flow through a variable whose SSA type is a tuple); then the boxed
    %% primary-tag check is provably true and skipped (the header is still
    %% checked for the arity -- Types v2-4 carry no tuple arity).
    KnownTuple = is_known_tuple(TypedArg1),
    Arg1 = unwrap_typed(TypedArg1),
    ?TRACE("OP_IS_TAGGED_TUPLE ~p, ~p, ~p, ~p\n", [Label, Arg1, Arity, AtomIndex]),
    case try_fuse_tagged_tuple_ops(Rest4, TypedArg1, Label, Arity, AtomIndex, MMod, MSt1, State0) of
        {fused, MStFused, RestFused} ->
            ?ASSERT_ALL_NATIVE_FREE(MStFused),
            emit_pass(RestFused, MMod, MStFused, State0);
        not_fused ->
            {MSt4, Base} = record_base(MMod, MSt1, Arg1, KnownTuple, Label, 1),
            MSt9 = jump_unless_tuple_arity(MMod, MSt4, Base, Arity, Label),
            {MSt10, Reg} = last_element_of_base(MMod, MSt9, Base, 1),
            {MSt11, AtomReg} =
                case maps:find(AtomResolver(AtomIndex), ?DEFAULT_ATOMS) of
                    error ->
                        MMod:get_module_atom_term(MSt10, AtomIndex);
                    {ok, Val} ->
                        {MSt10, Val}
                end,
            MSt12 = cond_jump_to_label({Reg, '!=', AtomReg}, Label, MMod, MSt11),
            MSt13 = MMod:free_native_registers(MSt12, [Reg]),
            MSt14 = MMod:free_native_registers(MSt13, [AtomReg]),
            ?ASSERT_ALL_NATIVE_FREE(MSt14),
            emit_pass(Rest4, MMod, MSt14, State0)
    end;
% 160
emit_pass(<<?OP_BUILD_STACKTRACE, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    {MSt1, ResultReg} = MMod:call_primitive(MSt0, ?PRIM_STACKTRACE_BUILD, [ctx]),
    MSt2 = MMod:move_to_vm_register(MSt1, ResultReg, {x_reg, 0}),
    MSt3 = MMod:free_native_registers(MSt2, [ResultReg]),
    ?ASSERT_ALL_NATIVE_FREE(MSt3),
    emit_pass(Rest0, MMod, MSt3, State0);
% 161
emit_pass(<<?OP_RAW_RAISE, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    {MSt1, ExClassReg} = MMod:move_to_native_register(MSt0, {x_reg, 0}),
    MSt2 = MMod:if_block(MSt1, {ExClassReg, '==', ?ERROR_ATOM}, fun(BSt0) ->
        MMod:call_primitive_last(BSt0, ?PRIM_RAW_RAISE, [ctx, jit_state])
    end),
    MSt3 = MMod:if_block(MSt2, {ExClassReg, '==', ?LOWERCASE_EXIT_ATOM}, fun(BSt0) ->
        MMod:call_primitive_last(BSt0, ?PRIM_RAW_RAISE, [ctx, jit_state])
    end),
    MSt4 = MMod:if_block(MSt3, {{free, ExClassReg}, '==', ?THROW_ATOM}, fun(BSt0) ->
        MMod:call_primitive_last(BSt0, ?PRIM_RAW_RAISE, [ctx, jit_state])
    end),
    MSt5 = MMod:move_to_vm_register(MSt4, ?BADARG_ATOM, {x_reg, 0}),
    ?ASSERT_ALL_NATIVE_FREE(MSt5),
    emit_pass(Rest0, MMod, MSt5, State0);
% 162
emit_pass(<<?OP_GET_HD, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    {MSt1, SrcValue, Rest1} = decode_compact_term(Rest0, MMod, MSt0, State0),
    {MSt2, Dest, Rest3} = decode_dest(Rest1, MMod, MSt1),
    ?TRACE("OP_GET_HD ~p, ~p\n", [SrcValue, Dest]),
    {MSt4, Base} = list_base(MMod, MSt2, SrcValue),
    MSt5 = MMod:move_array_element(MSt4, Base, ?LIST_HEAD_INDEX, Dest),
    MSt6 = free_base(MMod, MMod:free_native_registers(MSt5, [Dest]), Base),
    ?ASSERT_ALL_NATIVE_FREE(MSt6),
    emit_pass(Rest3, MMod, MSt6, State0);
% 163
emit_pass(<<?OP_GET_TL, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    {MSt1, SrcValue, Rest1} = decode_compact_term(Rest0, MMod, MSt0, State0),
    {MSt2, Dest, Rest3} = decode_dest(Rest1, MMod, MSt1),
    ?TRACE("OP_GET_TL ~p, ~p\n", [SrcValue, Dest]),
    {MSt4, Base} = list_base(MMod, MSt2, SrcValue),
    MSt5 = MMod:move_array_element(MSt4, Base, ?LIST_TAIL_INDEX, Dest),
    MSt6 = free_base(MMod, MMod:free_native_registers(MSt5, [Dest]), Base),
    ?ASSERT_ALL_NATIVE_FREE(MSt6),
    emit_pass(Rest3, MMod, MSt6, State0);
% 164
emit_pass(<<?OP_PUT_TUPLE2, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    {MSt1, Dest, Rest1} = decode_dest(Rest0, MMod, MSt0),
    {ListSize, Rest2} = decode_extended_list_header(Rest1),
    ?TRACE("OP_PUT_TUPLE2 ~p, [", [Dest]),
    {MSt6, Rest3} =
        case
            can_build_term(MMod, ListSize + 1) andalso
                loaded_operands(Rest2, ListSize, State0) =< ?BUILD_TERM_MAX_LOADED
        of
            true ->
                {MSt2, Elements, ARest} = decode_compact_terms(
                    Rest2, ListSize, MMod, MSt1, State0
                ),
                Header = (ListSize bsl 6) bor ?TERM_BOXED_TUPLE,
                MSt3 = MMod:build_term(MSt2, [Header | Elements], ?TERM_PRIMARY_BOXED, Dest),
                {MMod:free_native_registers(MSt3, Elements), ARest};
            false ->
                {MSt2, ResultReg, FirstSlot, Pending} = alloc_tuple_cells(MMod, MSt1, ListSize),
                {MSt3, ARest} = emit_array_words(
                    MMod, MSt2, Rest2, State0, ResultReg, FirstSlot, Pending, ListSize
                ),
                {tag_to_vm_register(MMod, MSt3, ResultReg, ?TERM_PRIMARY_BOXED, Dest), ARest}
        end,
    ?TRACE("]\n", []),
    MSt7 = MMod:free_native_registers(MSt6, [Dest]),
    ?ASSERT_ALL_NATIVE_FREE(MSt7),
    emit_pass(Rest3, MMod, MSt7, State0);
% 165
emit_pass(<<?OP_BS_GET_TAIL, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    {MSt1, Src, Rest1} = decode_typed_compact_term(Rest0, MMod, MSt0, State0),
    {MSt2, Dest, Rest2} = decode_dest(Rest1, MMod, MSt1),
    {Live, Rest3} = decode_literal(Rest2),
    ?TRACE("OP_BS_GET_TAIL ~p, ~p, ~p\n", [Src, Dest, Live]),
    % The match state is a root of the collection and is read again after it, so
    % if Src is the pointer to an extended register, keep it: check a copy
    {MSt2a, MatchStateReg0} = MMod:copy_to_native_register(MSt2, unwrap_typed(Src)),
    {MSt3, MatchStateRegPtr} = verify_is_match_state_and_get_ptr(MMod, MSt2a, MatchStateReg0),
    {MSt5, BSBinaryReg, BSOffsetReg} = get_array_element_pair(MMod, MSt3, MatchStateRegPtr, 1),
    MSt6 = MMod:free_native_registers(MSt5, [MatchStateRegPtr]),
    {MSt7, BSBinaryReg} = MMod:and_(MSt6, {free, BSBinaryReg}, ?TERM_PRIMARY_CLEAR_MASK),
    {MSt8, ResultTerm, NewMatchState} = do_get_tail(
        unwrap_typed(Src), Live, BSOffsetReg, BSBinaryReg, MMod, MSt7
    ),
    MSt9 = MMod:free_native_registers(MSt8, [BSBinaryReg]),
    {MSt11, MatchStateReg1} = boxed_ptr_to_native_register(MMod, MSt9, NewMatchState),
    MSt12 = MMod:move_to_array_element(MSt11, BSOffsetReg, MatchStateReg1, 2),
    MSt13 = MMod:move_to_vm_register(MSt12, ResultTerm, Dest),
    MSt14 = MMod:free_native_registers(MSt13, [MatchStateReg1, BSOffsetReg, ResultTerm, Dest]),
    ?ASSERT_ALL_NATIVE_FREE(MSt14),
    emit_pass(Rest3, MMod, MSt14, State0);
% 166
emit_pass(<<?OP_BS_START_MATCH3, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    {Fail, Rest1} = decode_label(Rest0),
    {MSt1, Src, Rest2} = decode_compact_term(Rest1, MMod, MSt0, State0),
    {Live, Rest3} = decode_literal(Rest2),
    ?TRACE("OP_BS_START_MATCH3 ~p, ~p, ~p\n", [Fail, Src, Live]),
    MSt2 = verify_is_binary_or_match_state(Fail, Src, MMod, MSt1),
    MSt3 = term_alloc_bin_match_state(Live, Src, Rest3, MMod, MSt2),
    ?ASSERT_ALL_NATIVE_FREE(MSt3),
    emit_pass(skip_dest(Rest3), MMod, MSt3, State0);
% 167
emit_pass(<<?OP_BS_GET_POSITION, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    {MSt1, Src, Rest1} = decode_compact_term(Rest0, MMod, MSt0, State0),
    {MSt2, Dest, Rest2} = decode_dest(Rest1, MMod, MSt1),
    {_Live, Rest3} = decode_literal(Rest2),
    ?TRACE("OP_BS_GET_POSITION ~p, ~p, ~p\n", [Src, Dest, _Live]),
    {MSt4, Reg} = boxed_ptr_to_native_register(MMod, MSt2, Src),
    MSt5 = MMod:move_array_element(MSt4, Reg, 2, Reg),
    {MSt6, Reg} = term_from_int(Reg, MMod, MSt5),
    MSt7 = MMod:move_to_vm_register(MSt6, Reg, Dest),
    MSt8 = MMod:free_native_registers(MSt7, [Reg, Dest]),
    ?ASSERT_ALL_NATIVE_FREE(MSt8),
    emit_pass(Rest3, MMod, MSt8, State0);
% 168
emit_pass(<<?OP_BS_SET_POSITION, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    {MSt1, Src, Rest1} = decode_typed_compact_term(Rest0, MMod, MSt0, State0),
    {MSt2, Pos, Rest2} = decode_typed_compact_term(Rest1, MMod, MSt1, State0),
    ?TRACE("OP_BS_SET_POSITION ~p, ~p\n", [Src, Pos]),
    {MSt3, MatchStateRegPtr} = verify_is_match_state_and_get_ptr(MMod, MSt2, Src),
    {MSt4, PosVal} = term_to_int(Pos, 0, MMod, MSt3),
    MSt5 = MMod:move_to_array_element(MSt4, PosVal, MatchStateRegPtr, 2),
    MSt6 = MMod:free_native_registers(MSt5, [PosVal, MatchStateRegPtr]),
    ?ASSERT_ALL_NATIVE_FREE(MSt6),
    emit_pass(Rest2, MMod, MSt6, State0);
% 169
emit_pass(<<?OP_SWAP, Rest0/binary>>, MMod, MSt0, State) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    {MSt1, ArgA, Rest1} = decode_dest(Rest0, MMod, MSt0),
    {MSt2, ArgB, Rest2} = decode_dest(Rest1, MMod, MSt1),
    ?TRACE("OP_SWAP ~p, ~p\n", [ArgA, ArgB]),
    % ArgA is written after it is read, so if it is the pointer to an extended
    % register, the value must not be loaded in its place
    {MSt3, Reg} = MMod:copy_to_native_register(MSt2, ArgA),
    MSt4 = MMod:move_to_vm_register(MSt3, ArgB, ArgA),
    MSt5 = MMod:move_to_vm_register(MSt4, Reg, ArgB),
    MSt6 = MMod:free_native_registers(MSt5, [Reg, ArgA, ArgB]),
    ?ASSERT_ALL_NATIVE_FREE(MSt6),
    emit_pass(Rest2, MMod, MSt6, State);
% 170
emit_pass(<<?OP_BS_START_MATCH4, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    {Fail, Rest1} = decode_atom_or_label(Rest0, State0),
    {Live, Rest2} = decode_literal(Rest1),
    {MSt1, Src, Rest3} = decode_compact_term(Rest2, MMod, MSt0, State0),
    ?TRACE("OP_BS_START_MATCH4 ~p, ~p, ~p\n", [Fail, Live, Src]),
    MSt2 =
        if
            is_integer(Fail) ->
                verify_is_binary_or_match_state(Fail, Src, MMod, MSt1);
            Fail =:= no_fail ->
                MSt1;
            Fail =:= resume ->
                MSt1
        end,
    MSt3 = term_alloc_bin_match_state(Live, Src, Rest3, MMod, MSt2),
    ?ASSERT_ALL_NATIVE_FREE(MSt3),
    emit_pass(skip_dest(Rest3), MMod, MSt3, State0);
% 171
emit_pass(<<?OP_MAKE_FUN3, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    {FunIndex, Rest1} = decode_literal(Rest0),
    {MSt1, Dest, Rest2} = decode_dest(Rest1, MMod, MSt0),
    {NumFree, Rest3} = decode_extended_list_header(Rest2),
    ?TRACE("OP_MAKE_FUN3 ~p, [", [Dest]),
    {MSt2, ResultReg} = MMod:call_primitive(MSt1, ?PRIM_TERM_ALLOC_FUN, [
        ctx, jit_state, FunIndex, NumFree
    ]),
    {MSt3, ResultReg} = MMod:and_(MSt2, {free, ResultReg}, ?TERM_PRIMARY_CLEAR_MASK),
    {MSt4, Rest4} = lists:foldl(
        fun(Index, {AccMSt0, AccRest0}) ->
            {AccMSt1, Element, AccRest1} = decode_compact_term(AccRest0, MMod, AccMSt0, State0),
            ?TRACE("~p,", [Element]),
            AccMSt2 = MMod:move_to_array_element(AccMSt1, Element, ResultReg, Index),
            AccMSt3 = MMod:free_native_registers(AccMSt2, [Element]),
            {AccMSt3, AccRest1}
        end,
        {MSt3, Rest3},
        lists:seq(3, NumFree + 2)
    ),
    ?TRACE("]\n", []),
    MSt6 = tag_to_vm_register(MMod, MSt4, ResultReg, ?TERM_PRIMARY_BOXED, Dest),
    MSt7 = MMod:free_native_registers(MSt6, [Dest]),
    ?ASSERT_ALL_NATIVE_FREE(MSt7),
    emit_pass(Rest4, MMod, MSt7, State0);
% 172
emit_pass(<<?OP_INIT_YREGS, Rest0/binary>>, MMod, MSt0, State) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    {ListSize, Rest1} = decode_extended_list_header(Rest0),
    ?TRACE("OP_INIT_YREGS ~p\n", [ListSize]),
    {MSt1, RevDests, Rest2} = lists:foldl(
        fun(_, {AccMSt0, AccDests, AccRest0}) ->
            {AccMSt1, Dest, AccRest1} = decode_dest(AccRest0, MMod, AccMSt0),
            {AccMSt1, [Dest | AccDests], AccRest1}
        end,
        {MSt0, [], Rest1},
        lists:duplicate(ListSize, [])
    ),
    MSt2 = emit_init_yregs(MMod, MSt1, lists:reverse(RevDests)),
    ?ASSERT_ALL_NATIVE_FREE(MSt2),
    emit_pass(Rest2, MMod, MSt2, State);
% 173
emit_pass(<<?OP_RECV_MARKER_BIND, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    {MSt1, RegA, Rest1} = decode_dest(Rest0, MMod, MSt0),
    {MSt2, RegB, Rest2} = decode_dest(Rest1, MMod, MSt1),
    ?TRACE("OP_RECV_MARKER_BIND ~p, ~p\n", [RegA, RegB]),
    MSt3 = MMod:free_native_registers(MSt2, [RegA, RegB]),
    ?ASSERT_ALL_NATIVE_FREE(MSt3),
    emit_pass(Rest2, MMod, MSt3, State0);
% 174
emit_pass(<<?OP_RECV_MARKER_CLEAR, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    {MSt1, RegA, Rest1} = decode_dest(Rest0, MMod, MSt0),
    ?TRACE("OP_RECV_MARKER_CLEAR ~p\n", [RegA]),
    {MSt1a, ClearReg} = MMod:call_primitive(MSt1, ?PRIM_RECV_MARKER_CLEAR, [ctx]),
    MSt1b = MMod:free_native_registers(MSt1a, [ClearReg]),
    MSt2 = MMod:free_native_registers(MSt1b, [RegA]),
    ?ASSERT_ALL_NATIVE_FREE(MSt2),
    emit_pass(Rest1, MMod, MSt2, State0);
% 175
emit_pass(<<?OP_RECV_MARKER_RESERVE, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    {MSt1, Dest, Rest1} = decode_dest(Rest0, MMod, MSt0),
    ?TRACE("OP_RECV_MARKER_RESERVE ~p\n", [Dest]),
    % Clear register to avoid any issue with GC
    MSt1a = MMod:move_to_vm_register(MSt1, ?TERM_NIL, Dest),
    %% Remember where the mailbox ends: the reference this receive will match
    %% does not exist yet, so nothing queued now can match it.
    {MSt1b, MarkerReg} = MMod:call_primitive(MSt1a, ?PRIM_RECV_MARKER_RESERVE, [ctx]),
    MSt2 = MMod:free_native_registers(MSt1b, [MarkerReg]),
    MSt3 = MMod:free_native_registers(MSt2, [Dest]),
    ?ASSERT_ALL_NATIVE_FREE(MSt3),
    emit_pass(Rest1, MMod, MSt3, State0);
% 176
emit_pass(<<?OP_RECV_MARKER_USE, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    {MSt1, RegA, Rest1} = decode_dest(Rest0, MMod, MSt0),
    ?TRACE("OP_RECV_MARKER_USE ~p\n", [RegA]),
    %% Start this receive after the messages that were already queued when the
    %% marker was reserved, instead of walking them again.
    {MSt1a, UseReg} = MMod:call_primitive(MSt1, ?PRIM_RECV_MARKER_USE, [ctx]),
    MSt1b = MMod:free_native_registers(MSt1a, [UseReg]),
    MSt2 = MMod:free_native_registers(MSt1b, [RegA]),
    ?ASSERT_ALL_NATIVE_FREE(MSt2),
    emit_pass(Rest1, MMod, MSt2, State0);
% 177
emit_pass(
    <<?OP_BS_CREATE_BIN, Rest0/binary>>, MMod, MSt0, #state{atom_resolver = AtomResolver} = State0
) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    {Fail, Rest1} = decode_label(Rest0),
    {Alloc, Rest2} = decode_allocator_list(MMod, Rest1),
    {Live, Rest3} = decode_literal(Rest2),
    {_Unit, Rest4} = decode_literal(Rest3),
    Rest5 = skip_dest(Rest4),
    ?TRACE("OP_BS_CREATE_BIN ~p, ~p, ~p, ~p, [", [Fail, Alloc, Live, _Unit]),
    {ListLen, Rest6} = decode_extended_list_header(Rest5),
    % Compute binary size and verify types in first iteration
    NBSegments = ListLen div 6,
    {Rest7, MSt2, BinaryLitSize, BinaryRegSize, State1, ReuseSourceBinary} = lists:foldl(
        fun(Index, {AccRest0, AccMSt0, AccLiteralSize0, AccSizeReg0, AccState0, AccReuseSrc}) ->
            {AtomTypeIndex, AccRest1} = decode_atom(AccRest0),
            AtomType = AtomResolver(AtomTypeIndex),
            {_Seg, AccRest2} = decode_literal(AccRest1),
            {SegmentUnit, AccRest3} = decode_literal(AccRest2),
            AccRest4 = skip_compact_term(AccRest3),
            {AccMSt1, Src, AccRest5} = decode_compact_term(AccRest4, MMod, AccMSt0, AccState0),
            {AccMSt2, Size, AccRest6} = decode_compact_term(AccRest5, MMod, AccMSt1, AccState0),
            {AccMSt3, AccLiteralSize1, AccSizeReg1, AccState1} = emit_pass_bs_create_bin_compute_size(
                AtomType,
                Src,
                Size,
                SegmentUnit,
                Fail,
                AccLiteralSize0,
                AccSizeReg0,
                MMod,
                AccMSt2,
                AccState0
            ),
            NewReuseSrc =
                AccReuseSrc orelse
                    (Index =:= 1 andalso AtomType =:= private_append andalso Size =:= ?ALL_ATOM),
            AccMSt4 = MMod:free_native_registers(AccMSt3, [Src, Size]),
            {AccRest6, AccMSt4, AccLiteralSize1, AccSizeReg1, AccState1, NewReuseSrc}
        end,
        {Rest6, MSt0, 0, undefined, State0, false},
        lists:seq(1, NBSegments)
    ),
    MaxBinarySize = max_binary_size_in_bytes(MMod),
    {MSt6, BinaryTotalSize} =
        case {BinaryLitSize, BinaryRegSize} of
            {_, _} when BinaryLitSize > MaxBinarySize * 8 ->
                {raise_system_limit(MMod, MSt2), BinaryLitSize};
            {_, undefined} ->
                {MSt2, BinaryLitSize};
            {0, Reg} ->
                {MSt2, Reg};
            {_, _} ->
                {MSt3, LitReg} = MMod:move_to_native_register(MSt2, BinaryLitSize),
                MSt4 = MMod:add(MSt3, BinaryRegSize, LitReg),
                MSt5 = MMod:if_block(MSt4, {'(unsigned)', BinaryRegSize, '<', LitReg}, fun(BSt0) ->
                    raise_system_limit(MMod, BSt0)
                end),
                {MMod:free_native_registers(MSt5, [LitReg]), BinaryRegSize}
        end,
    {MSt19, BinaryTotalSizeInBytes, AllocSize, WrapInfo} =
        if
            is_integer(BinaryTotalSize) ->
                Trailing = BinaryTotalSize rem 8,
                ByteSize = (BinaryTotalSize + 7) div 8,
                {Extra, Wrap} =
                    case Trailing of
                        0 -> {0, no_wrap};
                        _ -> {?TERM_BOXED_SUB_BINARY_SIZE, {wrap_lit, BinaryTotalSize}}
                    end,
                MSt9 =
                    case ByteSize > MaxBinarySize of
                        true -> raise_system_limit(MMod, MSt6);
                        false -> MSt6
                    end,
                {MSt9, ByteSize, term_binary_heap_size(ByteSize, MMod) + Alloc + Extra, Wrap};
            true ->
                {MSt9, SevenReg} = MMod:move_to_native_register(MSt6, 7),
                MSt10 = MMod:add(MSt9, BinaryTotalSize, SevenReg),
                MSt11 = MMod:if_block(MSt10, {'(unsigned)', BinaryTotalSize, '<', SevenReg}, fun(
                    BSt0
                ) ->
                    raise_system_limit(MMod, BSt0)
                end),
                MSt12 = MMod:free_native_registers(MSt11, [SevenReg]),
                {MSt13, CeilBytes} = MMod:shift_right(MSt12, {free, BinaryTotalSize}, 3),
                MSt14 = MMod:if_block(MSt13, {MaxBinarySize, '<', CeilBytes}, fun(BSt0) ->
                    raise_system_limit(MMod, BSt0)
                end),
                {MSt15, CeilCopy} = MMod:copy_to_native_register(MSt14, CeilBytes),
                {MSt16, AllocSizeReg} = term_binary_heap_size({free, CeilCopy}, MMod, MSt15),
                MSt17 = MMod:add(MSt16, AllocSizeReg, ?TERM_BOXED_SUB_BINARY_SIZE),
                MSt18 =
                    case Alloc of
                        0 -> MSt17;
                        _ -> MMod:add(MSt17, AllocSizeReg, Alloc)
                    end,
                {MSt18, CeilBytes, AllocSizeReg, wrap_dyn}
        end,
    {MSt20, MemoryEnsureFreeReg} = MMod:call_primitive(
        MSt19, ?PRIM_MEMORY_ENSURE_FREE_WITH_ROOTS, [
            ctx, jit_state, {free, AllocSize}, Live, ?MEMORY_CAN_SHRINK bor ?MEMORY_TRIM_LIVE_REGS
        ]
    ),
    MSt21 = handle_error_if({'(bool)', {free, MemoryEnsureFreeReg}, '==', false}, MMod, MSt20),
    {MSt23, InitialCreatedBin} =
        case ReuseSourceBinary of
            false ->
                % No reuse - create the binary now
                {MSt22, CreatedBinResult} = MMod:call_primitive(
                    MSt21, ?PRIM_TERM_CREATE_EMPTY_BINARY, [
                        ctx, {free, BinaryTotalSizeInBytes}
                    ]
                ),
                {raise_out_of_memory_if_invalid(CreatedBinResult, MMod, MSt22), CreatedBinResult};
            true ->
                % Will reuse - defer creation until first segment
                {MSt21, {private_append, BinaryTotalSizeInBytes}}
        end,
    % We redo the decoding. Rest7 should still be equal to previous value.
    {Rest7, MSt24, FinalOffset, CreatedBin} = lists:foldl(
        fun(_Index, {AccRest0, AccMSt0, AccOffset0, AccCreatedBin}) ->
            {AtomTypeIndex, AccRest1} = decode_atom(AccRest0),
            AtomType = AtomResolver(AtomTypeIndex),
            {_Seg, AccRest2} = decode_literal(AccRest1),
            {SegmentUnit, AccRest3} = decode_literal(AccRest2),
            % Segment flags are a compile-time constant (nil or a literal
            % list); resolving them here lets decode_flags_list fold them to
            % an immediate instead of decoding the list again at runtime on
            % every bs_create_bin execution.
            {AccMSt1, Flags, AccRest4} =
                try decode_compile_time_literal(AccRest3, State1) of
                    {FlagsList, CTRest} -> {AccMSt0, FlagsList, CTRest}
                catch
                    error:function_clause ->
                        decode_compact_term(AccRest3, MMod, AccMSt0, State1)
                end,
            {AccMSt2, Src, AccRest5} = decode_compact_term(AccRest4, MMod, AccMSt1, State1),
            {AccMSt3, Size, AccRest6} = decode_compact_term(AccRest5, MMod, AccMSt2, State1),
            ?TRACE("{~p,~p,~p,~p,~p,~p},", [AtomType, _Seg, SegmentUnit, Flags, Src, Size]),
            {AccMSt4, AccOffset1, AccCreatedBin1} = emit_pass_bs_create_bin_insert_value(
                AtomType,
                Flags,
                Src,
                Size,
                SegmentUnit,
                Fail,
                AccCreatedBin,
                AccOffset0,
                MMod,
                AccMSt3
            ),
            AccMSt5 = MMod:free_native_registers(AccMSt4, [Flags, Size]),
            {AccRest6, AccMSt5, AccOffset1, AccCreatedBin1}
        end,
        {Rest6, MSt23, 0, InitialCreatedBin},
        lists:seq(1, NBSegments)
    ),
    ?TRACE("]\n", []),
    {MSt25, CreatedBin1} =
        case WrapInfo of
            no_wrap ->
                {MSt24, CreatedBin};
            {wrap_lit, TotalBits} ->
                MMod:call_primitive(MSt24, ?PRIM_BS_CREATE_BIN_WRAP, [
                    ctx, {free, CreatedBin}, TotalBits
                ]);
            wrap_dyn ->
                MMod:call_primitive(MSt24, ?PRIM_BS_CREATE_BIN_WRAP, [
                    ctx, {free, CreatedBin}, FinalOffset
                ])
        end,
    MSt26 = MMod:free_native_registers(MSt25, [FinalOffset]),
    {MSt27, _} = store_result(CreatedBin1, Rest4, MMod, MSt26),
    ?ASSERT_ALL_NATIVE_FREE(MSt27),
    emit_pass(Rest7, MMod, MSt27, State1);
% 178
emit_pass(<<?OP_CALL_FUN2, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    assert_frame(framed, State0),
    {MSt1, Tag, Rest1} = decode_compact_term(Rest0, MMod, MSt0, State0),
    {ArgsCount, Rest2} = decode_literal(Rest1),
    ?TRACE("OP_CALL_FUN2 ~p, ~p\n", [Tag, ArgsCount]),
    % We ignore Tag (could be literal 0 or atom unsafe)
    MSt2 = MMod:free_native_registers(MSt1, [Tag]),
    Live = live_args(ArgsCount) bor live_operand(Rest2),
    MSt3 = MMod:decrement_reductions_and_maybe_schedule_next(MSt2, Live),
    State1 = record_continuation_line(MMod, MSt3, State0),
    {MSt4, Fun, Rest3} = decode_typed_compact_term(Rest2, MMod, MSt3, State1),
    {MSt5, Reg} = verify_is_function(Fun, MMod, MSt4),
    MSt6 = op_call_fun(MMod, MSt5, Reg, ArgsCount),
    ?ASSERT_ALL_NATIVE_FREE(MSt6),
    emit_pass(Rest3, MMod, MSt6, State1);
% 179
emit_pass(<<?OP_NIF_START, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    ?TRACE("OP_NIF_START\n", []),
    emit_pass(Rest0, MMod, MSt0, State0);
% 180
emit_pass(<<?OP_BADRECORD, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    {MSt1, Arg1, Rest1} = decode_compact_term(Rest0, MMod, MSt0, State0),
    ?TRACE("OP_BADRECORD ~p\n", [Arg1]),
    MSt2 = MMod:call_primitive_last(MSt1, ?PRIM_RAISE_ERROR_TUPLE, [
        ctx, jit_state, offset, ?BADRECORD_ATOM, Arg1
    ]),
    ?ASSERT_ALL_NATIVE_FREE(MSt2),
    emit_pass(Rest1, MMod, MSt2, State0);
% 181
emit_pass(
    <<?OP_UPDATE_RECORD, Rest0/binary>>, MMod, MSt0, #state{atom_resolver = AtomResolver} = State0
) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    {HintAtomIndex, Rest1} = decode_atom(Rest0),
    Hint = AtomResolver(HintAtomIndex),
    {Size, Rest2} = decode_literal(Rest1),
    case Hint of
        inplace ->
            emit_pass_update_record_inplace(Rest2, MMod, MSt0, State0);
        _ ->
            emit_pass_update_record(Rest2, Hint, Size, MMod, MSt0, State0)
    end;
% 182
emit_pass(<<?OP_BS_MATCH, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    {Fail, Rest1} = decode_label(Rest0),
    {MSt1, MatchState, Rest2} = decode_compact_term(Rest1, MMod, MSt0, State0),
    {ListLen, Rest3} = decode_extended_list_header(Rest2),
    ?TRACE("OP_BS_MATCH ~p, ~p, [", [Fail, MatchState]),
    {MSt2, MatchStateReg0} = MMod:move_to_native_register(MSt1, MatchState),
    {MSt3, MatchStateReg1} = MMod:and_(MSt2, MatchStateReg0, ?TERM_PRIMARY_CLEAR_MASK),
    {MSt5, BSBinaryReg, BSOffsetReg} = get_array_element_pair(MMod, MSt3, MatchStateReg1, 1),
    MSt6 = MMod:free_native_registers(MSt5, [MatchStateReg1]),
    {MSt7, BSBinaryReg} = MMod:and_(MSt6, {free, BSBinaryReg}, ?TERM_PRIMARY_CLEAR_MASK),
    {MSt8, Rest4, MatchStateReg2, NewBSOffsetReg} = emit_pass_bs_match(
        Fail, MatchStateReg0, BSBinaryReg, BSOffsetReg, ListLen, Rest3, MMod, MSt7, State0
    ),
    ?TRACE("]\n", []),
    %% Commit the final bit offset to match_state[2] once, after the whole
    %% command sequence (the per-command writeback was hoisted out of the loop).
    {MSt8a, MatchStatePtr} = MMod:and_(MSt8, MatchStateReg2, ?TERM_PRIMARY_CLEAR_MASK),
    MSt8b = MMod:move_to_array_element(MSt8a, NewBSOffsetReg, MatchStatePtr, 2),
    MSt8c = MMod:free_native_registers(MSt8b, [MatchStatePtr]),
    MSt9 = MMod:free_native_registers(MSt8c, [BSBinaryReg, NewBSOffsetReg, MatchStateReg2]),
    ?ASSERT_ALL_NATIVE_FREE(MSt9),
    emit_pass(Rest4, MMod, MSt9, State0);
% 183
emit_pass(<<?OP_EXECUTABLE_LINE, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    {MSt1, {literal, _Location}, Rest1} = decode_compact_term(Rest0, MMod, MSt0, State0),
    {_LineNum, Rest2} = decode_literal(Rest1),
    ?TRACE("OP_EXECUTABLE_LINE ~p, ~p\n", [_Location, _LineNum]),
    MSt2 = ?DWARF_LINE(MMod, MSt1, _Location),
    MSt3 = ?TRACK_LINE(MMod, MSt2, _LineNum),
    ?ASSERT_ALL_NATIVE_FREE(MSt3),
    emit_pass(Rest2, MMod, MSt3, State0);
% 184
emit_pass(
    <<?OP_DEBUG_LINE, Rest0/binary>>,
    MMod,
    MSt0,
    #state{debug_info_resolver = DebugInfoResolver} = State0
) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    Rest1 = skip_compact_term(Rest0),
    {MSt1, {literal, _Location}, Rest2} = decode_compact_term(Rest1, MMod, MSt0, State0),
    {Index, Rest3} = decode_literal(Rest2),
    {_Live, Rest4} = decode_literal(Rest3),
    ?TRACE("OP_DEBUG_LINE ~p, ~p, ~p\n", [_Location, Index, _Live]),
    MSt2 = ?DWARF_LINE(MMod, MSt1, _Location),
    MSt3 =
        case DebugInfoResolver(Index) of
            false ->
                MSt2;
            _VarMappings ->
                ?DWARF_VARIABLES(MMod, MSt2, _VarMappings)
        end,
    ?ASSERT_ALL_NATIVE_FREE(MSt3),
    emit_pass(Rest4, MMod, MSt3, State0);
% 185
emit_pass(<<?OP_BIF3, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    {FailLabel, Rest1} = decode_label(Rest0),
    {Bif, Rest2} = decode_literal(Rest1),
    {MSt1, FuncPtr} = MMod:move_imported_bif_to_native_register(MSt0, Bif),
    {MSt2, Arg1, Rest3} = decode_compact_term(Rest2, MMod, MSt1, State0),
    {MSt3, Arg2, Rest4} = decode_compact_term(Rest3, MMod, MSt2, State0),
    {MSt4, Arg3, Rest5} = decode_compact_term(Rest4, MMod, MSt3, State0),
    {MSt5, Dest, Rest6} = decode_dest(Rest5, MMod, MSt4),
    ?TRACE("OP_BIF3 ~p, ~p, ~p, ~p, ~p, ~p\n", [FailLabel, Bif, Arg1, Arg2, Arg3, Dest]),
    {MSt6, ResultReg} = MMod:call_func_ptr(MSt5, {free, FuncPtr}, [
        ctx, FailLabel, {free, Arg1}, {free, Arg2}, {free, Arg3}
    ]),
    MSt7 = bif_faillabel_test(FailLabel, MMod, MSt6, {free, ResultReg}, {free, Dest}),
    ?ASSERT_ALL_NATIVE_FREE(MSt7),
    emit_pass(Rest6, MMod, MSt7, State0);
% 186
emit_pass(<<?OP_IS_ANY_NATIVE_RECORD, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    {Label, Rest1} = decode_label(Rest0),
    {MSt1, Src, Rest2} = decode_compact_term(Rest1, MMod, MSt0, State0),
    ?TRACE("OP_IS_ANY_NATIVE_RECORD ~p, ~p\n", [Label, Src]),
    {MSt2, Op, Own} = test_operand(MMod, MSt1, Src),
    MSt3a = cond_jump_to_label(
        {Op, '&', ?TERM_PRIMARY_MASK, '!=', ?TERM_PRIMARY_BOXED}, Label, MMod, MSt2
    ),
    {MSt4, Reg} = untag_after_test(MMod, MSt3a, Op, Own, Src),
    {MSt5, TagReg} = MMod:get_array_element(MSt4, Reg, 0),
    MSt6 = cond_jump_to_label(
        {TagReg, '&', ?TERM_BOXED_TAG_MASK, '!=', ?TERM_BOXED_RECORD}, Label, MMod, MSt5
    ),
    MSt7 = MMod:free_native_registers(MSt6, [Reg, TagReg]),
    ?ASSERT_ALL_NATIVE_FREE(MSt7),
    emit_pass(Rest2, MMod, MSt7, State0);
% 187
emit_pass(
    <<?OP_IS_NATIVE_RECORD, Rest0/binary>>,
    MMod,
    MSt0,
    #state{atom_resolver = AtomResolver, record_resolver = RecordResolver} = State0
) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    {Label, Rest1} = decode_label(Rest0),
    {MSt1, Src, Rest2} = decode_compact_term(Rest1, MMod, MSt0, State0),
    {ModAtomIndex, Rest3} = decode_atom(Rest2),
    {NameAtomIndex, Rest4} = decode_atom(Rest3),
    ?TRACE("OP_IS_NATIVE_RECORD ~p, ~p, ~p, ~p\n", [Label, Src, ModAtomIndex, NameAtomIndex]),
    {MSt2, ModAtom} =
        case maps:find(AtomResolver(ModAtomIndex), ?DEFAULT_ATOMS) of
            error ->
                MMod:call_primitive(
                    MSt1, ?PRIM_MODULE_GET_ATOM_TERM_BY_ID, [jit_state, ModAtomIndex]
                );
            {ok, ModVal} ->
                {MSt1, ModVal}
        end,
    {MSt3, NameAtom} =
        case maps:find(AtomResolver(NameAtomIndex), ?DEFAULT_ATOMS) of
            error ->
                MMod:call_primitive(
                    MSt2, ?PRIM_MODULE_GET_ATOM_TERM_BY_ID, [jit_state, NameAtomIndex]
                );
            {ok, NameVal} ->
                {MSt2, NameVal}
        end,
    {MSt4, ResultReg} = MMod:call_primitive(MSt3, ?PRIM_IS_RECORD_OF, [
        {free, Src}, {free, ModAtom}, {free, NameAtom}
    ]),
    MSt5 = cond_jump_to_label({{free, ResultReg}, '==', 0}, Label, MMod, MSt4),
    ?ASSERT_ALL_NATIVE_FREE(MSt5),
    %% On the fall-through edge, src is proven to be a record of (Mod, Name).
    %% If the record is module-local, mark src so subsequent GET_RECORD_* /
    %% IS_RECORD_ACCESSIBLE opcodes can specialize via JIT-time offsets. The
    %% backend's `set_vm_record_type' overwrites any prior assertion for src.
    MSt6 = maybe_track_record_type(
        Src, ModAtomIndex, NameAtomIndex, AtomResolver, RecordResolver, MMod, MSt5
    ),
    emit_pass(Rest4, MMod, MSt6, State0);
% 188
emit_pass(
    <<?OP_GET_RECORD_ELEMENTS, Rest0/binary>>,
    MMod,
    MSt0,
    State0
) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    {Fail, Rest1} = decode_label(Rest0),
    get_record_elements(Fail, undefined, Rest1, MMod, MSt0, State0);
% 189
emit_pass(<<?OP_PUT_RECORD, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    {Fail, Rest1} = decode_label(Rest0),
    put_record(Fail, Rest1, MMod, MSt0, State0);
% 192
emit_pass(<<?OP_GET_RECORD_ELEMENTS_ID, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    {Fail, Rest1} = decode_label(Rest0),
    %% An atom id means a record created by this module: layout is known.
    {RecInfo, Rest2} =
        case peek_local_atom_record_id(Rest1, State0) of
            {ok, Info, R} -> {Info, R};
            not_local -> {undefined, skip_compact_term(Rest1)}
        end,
    get_record_elements(Fail, RecInfo, Rest2, MMod, MSt0, State0);
% 193
emit_pass(<<?OP_UPDATE_RECORD_ID, Rest0/binary>>, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    {Fail, Rest1} = decode_label(Rest0),
    {_Hint, Rest2} = decode_atom(Rest1),
    put_record(Fail, Rest2, MMod, MSt0, State0);
% 190
emit_pass(
    <<?OP_IS_RECORD_ACCESSIBLE, Rest0/binary>>,
    MMod,
    MSt0,
    #state{atom_resolver = AtomResolver} = State0
) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    {Label, Rest1} = decode_label(Rest0),
    {MSt1, Src, Rest2} = decode_compact_term(Rest1, MMod, MSt0, State0),
    {ScopeAtomIndex, Rest3} = decode_atom(Rest2),
    ?TRACE("OP_IS_RECORD_ACCESSIBLE ~p, ~p, ~p\n", [Label, Src, ScopeAtomIndex]),
    case MMod:get_vm_record_type(MSt1, Src) of
        #{is_exported := IsExported} ->
            %% Flow-proven module-local record: def->module is the current
            %% module, so jit_is_record_accessible passes iff the record is
            %% exported OR scope is not 'external'. Both inputs are known at
            %% JIT time — constant-fold.
            ScopeAtom = AtomResolver(ScopeAtomIndex),
            case IsExported orelse ScopeAtom =/= external of
                true ->
                    %% Statically passes — no code, no jump.
                    ?ASSERT_ALL_NATIVE_FREE(MSt1),
                    emit_pass(Rest3, MMod, MSt1, State0);
                false ->
                    %% Statically fails — unconditional jump to Label.
                    MSt2 = MMod:jump_to_label(MSt1, Label),
                    ?ASSERT_ALL_NATIVE_FREE(MSt2),
                    emit_pass(Rest3, MMod, MSt2, State0)
            end;
        undefined ->
            {MSt2, ScopeAtom} =
                case maps:find(AtomResolver(ScopeAtomIndex), ?DEFAULT_ATOMS) of
                    error ->
                        MMod:call_primitive(
                            MSt1, ?PRIM_MODULE_GET_ATOM_TERM_BY_ID, [jit_state, ScopeAtomIndex]
                        );
                    {ok, ScopeVal} ->
                        {MSt1, ScopeVal}
                end,
            {MSt3, ResultReg} = MMod:call_primitive(MSt2, ?PRIM_IS_RECORD_ACCESSIBLE, [
                ctx, jit_state, {free, Src}, {free, ScopeAtom}
            ]),
            MSt4 = cond_jump_to_label({{free, ResultReg}, '==', 0}, Label, MMod, MSt3),
            ?ASSERT_ALL_NATIVE_FREE(MSt4),
            emit_pass(Rest3, MMod, MSt4, State0)
    end;
% 191
emit_pass(
    <<?OP_GET_RECORD_FIELD, Rest0/binary>>,
    MMod,
    MSt0,
    #state{atom_resolver = AtomResolver} = State0
) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    {FailLabel, Rest1} = decode_label(Rest0),
    {MSt1, Src, Rest2} = decode_compact_term(Rest1, MMod, MSt0, State0),
    IdAtom = peek_record_id_atom(Rest2, AtomResolver),
    case MMod:get_vm_record_type(MSt1, Src) of
        #{fields := FieldAtoms, name := IdAtom} when IdAtom =/= undefined ->
            %% Flow-proven type, and Id is the tracked record's name — skip the
            %% runtime record check and the per-field name lookup. Discard Id
            %% and FailLabel (the record-type guard is statically satisfied; no
            %% field can be missing because the JIT verified the layout at
            %% compile time). Any other Id (e.g. is_native_record(other)
            %% followed by get_record_field on this record) must go through
            %% the generic path, which raises badrecord.
            Rest3 = skip_compact_term(Rest2),
            {FieldAtomIndex, Rest4} = decode_atom(Rest3),
            FieldAtom = AtomResolver(FieldAtomIndex),
            case maps:find(FieldAtom, field_position_map(FieldAtoms)) of
                {ok, Position} ->
                    {MSt2, Dest, Rest5} = decode_dest(Rest4, MMod, MSt1),
                    {MSt4, SrcReg} = boxed_ptr_to_native_register(MMod, MSt2, Src),
                    MSt5 = MMod:move_array_element(MSt4, SrcReg, Position, Dest),
                    MSt6 = MMod:free_native_registers(MSt5, [SrcReg, Dest]),
                    ?ASSERT_ALL_NATIVE_FREE(MSt6),
                    emit_pass(Rest5, MMod, MSt6, State0);
                error ->
                    %% Field name not present in the tracked layout — fall back
                    %% to the generic primitive path, which does its own runtime
                    %% type check, and decodes from Rest2 (Id, FieldAtomIndex,
                    %% Dest). Dest is not decoded before: this emits code if it
                    %% is an extended register.
                    get_record_field_generic(
                        FailLabel, Src, Rest2, MMod, MSt1, State0
                    )
            end;
        _ ->
            %% Untracked, or tracked with a different name than Id.
            get_record_field_generic(FailLabel, Src, Rest2, MMod, MSt1, State0)
    end.

%% @doc Resolve the Id operand of OP_GET_RECORD_FIELD to an atom when it is
%% an atom literal, `undefined' otherwise (nil, `{Module, Name}', register).
peek_record_id_atom(<<0:4, ?COMPACT_ATOM:4, _/binary>>, _AtomResolver) ->
    undefined;
peek_record_id_atom(<<_:4, ?COMPACT_ATOM:4, _/binary>> = Bin, AtomResolver) ->
    {AtomIndex, _} = decode_value64(Bin),
    AtomResolver(AtomIndex);
peek_record_id_atom(_Bin, _AtomResolver) ->
    undefined.

%% @doc Generic OP_GET_RECORD_FIELD path: src isn't tracked (or tracking was
%% stale), so the runtime PRIM_GET_RECORD_FIELD primitive does its own type
%% check against `Id' and resolves the field offset by name.
get_record_field_generic(
    FailLabel,
    Src,
    Rest2,
    MMod,
    MSt1,
    #state{atom_resolver = AtomResolver} = State0
) ->
    {MSt2, Id, Rest3} = decode_compact_term(Rest2, MMod, MSt1, State0),
    {FieldAtomIndex, Rest4} = decode_atom(Rest3),
    {MSt3, Dest, Rest5} = decode_dest(Rest4, MMod, MSt2),
    ?TRACE("OP_GET_RECORD_FIELD ~p, ~p, ~p, ~p, ~p\n", [
        FailLabel, Src, Id, FieldAtomIndex, Dest
    ]),
    {MSt4, FieldAtom} =
        case maps:find(AtomResolver(FieldAtomIndex), ?DEFAULT_ATOMS) of
            error ->
                MMod:call_primitive(
                    MSt3, ?PRIM_MODULE_GET_ATOM_TERM_BY_ID, [jit_state, FieldAtomIndex]
                );
            {ok, FieldVal} ->
                {MSt3, FieldVal}
        end,
    {MSt5, ResultReg} = MMod:call_primitive(MSt4, ?PRIM_GET_RECORD_FIELD, [
        ctx, jit_state, FailLabel, {free, Src}, {free, Id}, {free, FieldAtom}
    ]),
    MSt6 = bif_faillabel_test(FailLabel, MMod, MSt5, {free, ResultReg}, {free, Dest}),
    ?ASSERT_ALL_NATIVE_FREE(MSt6),
    emit_pass(Rest5, MMod, MSt6, State0).

emit_pass_bs_create_bin_compute_size(
    AtomType, Src, _Size, _SegmentUnit, Fail, AccLiteralSize0, AccSizeReg0, MMod, MSt0, State0
) when AtomType =:= utf8 orelse AtomType =:= utf16 ->
    {MSt1, SrcValue} = term_to_int(Src, Fail, MMod, MSt0),
    {MSt2, ResultReg} =
        case AtomType of
            utf8 ->
                MMod:call_primitive(MSt1, ?PRIM_BITSTRING_UTF8_SIZE, [{free, SrcValue}]);
            utf16 ->
                MMod:call_primitive(MSt1, ?PRIM_BITSTRING_UTF16_SIZE, [{free, SrcValue}])
        end,
    MSt3 = cond_raise_badarg_or_jump_to_fail_label(
        {ResultReg, '==', 0}, Fail, MMod, MSt2
    ),
    MSt4 = MMod:shift_left(MSt3, ResultReg, 3),
    {MSt5, AccSizeReg1} = accumulate_segment_size(AccSizeReg0, ResultReg, MMod, MSt4),
    {MSt5, AccLiteralSize0, AccSizeReg1, State0};
emit_pass_bs_create_bin_compute_size(
    utf32, Src, _Size, _SegmentUnit, Fail, AccLiteralSize0, AccSizeReg0, MMod, MSt0, State0
) ->
    MSt1 = verify_is_integer(Src, Fail, MMod, MSt0),
    {MSt1, AccLiteralSize0 + 32, AccSizeReg0, State0};
emit_pass_bs_create_bin_compute_size(
    float, Src, Size, SegmentUnit, Fail, AccLiteralSize0, AccSizeReg0, MMod, MSt0, State0
) ->
    MSt1 = verify_is_number(Src, Fail, MMod, MSt0),
    {MSt2, SizeValue} = term_to_int(Size, Fail, MMod, MSt1),
    % The field width is Size * Unit bits; account for the product (the insert
    % primitive validates it is 16/32/64), so a valid unit allocates the right
    % size and the offset advances correctly.
    if
        is_integer(SizeValue) ->
            {MSt2, AccLiteralSize0 + (SizeValue * SegmentUnit), AccSizeReg0, State0};
        is_atom(SizeValue) ->
            % Validate the product Size * Unit, not Size alone.
            MSt3 = MMod:mul(MSt2, SizeValue, SegmentUnit),
            MSt4 = cond_raise_badarg_or_jump_to_fail_label(
                {'and', [
                    {SizeValue, '!=', 16},
                    {SizeValue, '!=', 32},
                    {SizeValue, '!=', 64}
                ]},
                Fail,
                MMod,
                MSt3
            ),
            {MSt5, AccSizeReg1} = accumulate_segment_size(AccSizeReg0, SizeValue, MMod, MSt4),
            {MSt5, AccLiteralSize0, AccSizeReg1, State0}
    end;
emit_pass_bs_create_bin_compute_size(
    integer, Src, Size, SegmentUnit, Fail, AccLiteralSize0, AccSizeReg0, MMod, MSt0, State0
) ->
    MSt1 = verify_is_any_integer(Src, Fail, MMod, MSt0),
    {MSt3, SizeValue} = segment_size_to_int(Size, Fail, MMod, MSt1),
    MSt5 =
        if
            is_integer(SizeValue) andalso SizeValue > 0 ->
                MSt3;
            is_integer(SizeValue) andalso Fail =:= 0 ->
                MMod:call_primitive_last(MSt3, ?PRIM_RAISE_ERROR, [
                    ctx, jit_state, offset, ?BADARG_ATOM
                ]);
            is_integer(SizeValue) andalso Fail =/= 0 ->
                MMod:jump_to_label(MSt3, Fail);
            true ->
                cond_raise_badarg_or_jump_to_fail_label(
                    {SizeValue, '<', 0}, Fail, MMod, MSt3
                )
        end,
    if
        is_integer(SizeValue) ->
            {MSt5, AccLiteralSize0 + (SizeValue * SegmentUnit), AccSizeReg0, State0};
        true ->
            MSt6 = scale_size_by_unit_raising(SizeValue, SegmentUnit, Fail, MMod, MSt5),
            {MSt7, AccSizeReg1} = accumulate_segment_size(AccSizeReg0, SizeValue, MMod, MSt6),
            {MSt7, AccLiteralSize0, AccSizeReg1, State0}
    end;
emit_pass_bs_create_bin_compute_size(
    string, _Src, Size, SegmentUnit, Fail, AccLiteralSize0, AccSizeReg0, MMod, MSt1, State0
) ->
    {MSt3, SizeValue} = segment_size_to_int(Size, Fail, MMod, MSt1),
    MSt5 =
        if
            is_integer(SizeValue) andalso SizeValue > 0 ->
                MSt3;
            is_integer(SizeValue) andalso Fail =:= 0 ->
                MMod:call_primitive_last(MSt3, ?PRIM_RAISE_ERROR, [
                    ctx, jit_state, offset, ?BADARG_ATOM
                ]);
            is_integer(SizeValue) andalso Fail =/= 0 ->
                MMod:jump_to_label(MSt3, Fail)
        end,
    {MSt5, AccLiteralSize0 + (SizeValue * SegmentUnit), AccSizeReg0, State0};
emit_pass_bs_create_bin_compute_size(
    AtomType, Src, ?ALL_ATOM, SegmentUnit, Fail, AccLiteralSize0, AccSizeReg0, MMod, MSt0, State0
) when AtomType =:= binary orelse AtomType =:= append orelse AtomType =:= private_append ->
    MSt1 = verify_is_bitstring(Src, Fail, MMod, MSt0),
    {MSt2, Reg0} = MMod:copy_to_native_register(MSt1, Src),
    {MSt3, Reg1} = term_bit_size({free, Reg0}, MMod, MSt2),
    MSt4 = bs_fail_or_badarg_unless_multiple_of_unit(Reg1, SegmentUnit, Fail, MMod, MSt3),
    {MSt5, AccSizeReg1} = accumulate_segment_size(AccSizeReg0, Reg1, MMod, MSt4),
    {MSt5, AccLiteralSize0, AccSizeReg1, State0};
emit_pass_bs_create_bin_compute_size(
    AtomType, Src, Size, SegmentUnit, Fail, AccLiteralSize0, AccSizeReg0, MMod, MSt0, State0
) when
    (AtomType =:= binary orelse AtomType =:= append orelse
        AtomType =:= private_append) andalso is_integer(Size) andalso Size > 0
->
    MSt1 = verify_is_bitstring(Src, Fail, MMod, MSt0),
    {MSt2, SizeValue} = term_to_int(Size, 0, MMod, MSt1),
    RequiredBits = SizeValue * SegmentUnit,
    {MSt3, SrcBitsReg0} = MMod:copy_to_native_register(MSt2, Src),
    {MSt4, SrcBitsReg} = term_bit_size({free, SrcBitsReg0}, MMod, MSt3),
    MSt5 = cond_raise_badarg_or_jump_to_fail_label(
        {{free, SrcBitsReg}, '<', RequiredBits}, Fail, MMod, MSt4
    ),
    {MSt5, AccLiteralSize0 + RequiredBits, AccSizeReg0, State0};
emit_pass_bs_create_bin_compute_size(
    AtomType, Src, Size, SegmentUnit, Fail, AccLiteralSize0, AccSizeReg0, MMod, MSt0, State0
) when AtomType =:= binary orelse AtomType =:= append orelse AtomType =:= private_append ->
    MSt1 = verify_is_bitstring(Src, Fail, MMod, MSt0),
    {MSt2, Reg0} = MMod:copy_to_native_register(MSt1, Size),
    {MSt3, Reg1} = MMod:copy_to_native_register(MSt2, Src),
    {MSt4a, Reg2} = term_bit_size({free, Reg1}, MMod, MSt3),
    % This is not in the block below, as the size of a block is limited
    MSt4 = verify_is_segment_size_or_all(Reg0, Fail, MMod, MSt4a),
    MSt5 = MMod:if_block(MSt4, {{free, Reg0}, '!=', ?ALL_ATOM}, fun(BSt0) ->
        {BSt1a, SizeTermReg} = MMod:move_to_native_register(BSt0, Size),
        {BSt1, SizeReg} = MMod:shift_right_arith(BSt1a, {free, SizeTermReg}, 4),
        BSt3 = scale_size_by_unit_raising(SizeReg, SegmentUnit, Fail, MMod, BSt1),
        BSt4 = cond_raise_badarg_or_jump_to_fail_label(
            {Reg2, '<', SizeReg}, Fail, MMod, BSt3
        ),
        BSt5 = MMod:move_to_native_register(BSt4, SizeReg, Reg2),
        MMod:free_native_registers(BSt5, [SizeReg])
    end),
    {MSt6, AccSizeReg1} = accumulate_segment_size(AccSizeReg0, Reg2, MMod, MSt5),
    {MSt6, AccLiteralSize0, AccSizeReg1, State0}.

emit_pass_bs_create_bin_insert_value(
    utf8, _Flags, Src, _Size, _SegmentUnit, Fail, CreatedBin, Offset, MMod, MSt0
) ->
    {MSt1, SrcValue} = utf_term_to_int(Src, Fail, MMod, MSt0),
    {MSt2, Size} = MMod:call_primitive(MSt1, ?PRIM_BITSTRING_INSERT_UTF8, [
        CreatedBin, Offset, {free, SrcValue}
    ]),
    {MSt3, NewOffset} = emit_pass_bs_create_bin_insert_value_increment_offset(
        MMod, MSt2, Offset, Size, 8
    ),
    {MSt3, NewOffset, CreatedBin};
emit_pass_bs_create_bin_insert_value(
    utf16, Flags, Src, _Size, _SegmentUnit, Fail, CreatedBin, Offset, MMod, MSt0
) ->
    {MSt1, FlagsValue} = decode_flags_list(Flags, MMod, MSt0),
    {MSt2, SrcValue} = utf_term_to_int(Src, Fail, MMod, MSt1),
    {MSt3, Size} = MMod:call_primitive(MSt2, ?PRIM_BITSTRING_INSERT_UTF16, [
        CreatedBin, Offset, {free, SrcValue}, {free, FlagsValue}
    ]),
    {MSt4, NewOffset} = emit_pass_bs_create_bin_insert_value_increment_offset(
        MMod, MSt3, Offset, Size, 8
    ),
    {MSt4, NewOffset, CreatedBin};
emit_pass_bs_create_bin_insert_value(
    utf32, Flags, Src, _Size, _SegmentUnit, Fail, CreatedBin, Offset, MMod, MSt0
) ->
    {MSt1, FlagsValue} = decode_flags_list(Flags, MMod, MSt0),
    {MSt2, SrcValue} = utf_term_to_int(Src, Fail, MMod, MSt1),
    {MSt3, BoolResult} = MMod:call_primitive(MSt2, ?PRIM_BITSTRING_INSERT_UTF32, [
        CreatedBin, Offset, {free, SrcValue}, {free, FlagsValue}
    ]),
    MSt4 = cond_raise_badarg_or_jump_to_fail_label(
        {'(bool)', {free, BoolResult}, '==', false}, Fail, MMod, MSt3
    ),
    {MSt5, NewOffset} = emit_pass_bs_create_bin_insert_value_increment_offset(
        MMod, MSt4, Offset, 4, 8
    ),
    {MSt5, NewOffset, CreatedBin};
emit_pass_bs_create_bin_insert_value(
    integer, Flags, Src, Size, SegmentUnit, Fail, CreatedBin, Offset, MMod, MSt0
) ->
    % term_to_int can raise a badarg and use a temp register for this, start
    % with it.
    {MSt1, SizeValue0} = term_to_int(Size, Fail, MMod, MSt0),
    % Because we're calling a function without ctx as an arg, we need to move
    % the value now to a register
    {MSt2, SrcReg} = MMod:move_to_native_register(MSt1, Src),
    {MSt3, FlagsValue} = decode_flags_list(Flags, MMod, MSt2),
    {MSt4, SizeValue} =
        if
            % Literal size: compute size*unit directly. mul/3 cannot take a
            % literal in its register slot (it would dispatch to shift_left/3
            % and crash), and an integer is immutable so the in-place product
            % below would be lost anyway.
            is_integer(SizeValue0) ->
                {MSt3, SizeValue0 * SegmentUnit};
            true ->
                % mul mutates the register in place to hold size*unit.
                {MMod:mul(MSt3, SizeValue0, SegmentUnit), SizeValue0}
        end,
    % Byte-aligned unsigned/signed big-endian insertion of a constant 8/16/32
    % bits is emitted inline on backends providing store_be. Signedness does
    % not affect the stored bytes (only the low NumBits are written), so only
    % the endianness must be big. Sign/size validity is otherwise the same as
    % the primitive: a non-small-int source falls back, like a bignum would.
    InlineEligible =
        is_integer(SizeValue) andalso
            (SizeValue =:= 8 orelse SizeValue =:= 16 orelse SizeValue =:= 32) andalso
            is_integer(FlagsValue) andalso
            (FlagsValue band (?BITSTRING_FLAG_LITTLE_ENDIAN bor ?BITSTRING_FLAG_NATIVE_ENDIAN)) =:=
                0 andalso
            erlang:function_exported(MMod, store_be, 4) andalso
            length(MMod:available_regs(MSt4)) >= 3,
    case InlineEligible of
        true ->
            emit_pass_bs_create_bin_insert_integer_inline(
                Fail, SrcReg, SizeValue, CreatedBin, Offset, MMod, MSt4
            );
        false ->
            {MSt5, BoolResult} = MMod:call_primitive(MSt4, ?PRIM_BITSTRING_INSERT_INTEGER, [
                CreatedBin, Offset, {free, SrcReg}, SizeValue, {free, FlagsValue}
            ]),
            MSt6 = cond_raise_badarg_or_jump_to_fail_label(
                {'(bool)', {free, BoolResult}, '==', false}, Fail, MMod, MSt5
            ),
            {MSt7, NewOffset} = emit_pass_bs_create_bin_insert_value_increment_offset(
                MMod, MSt6, Offset, SizeValue, 1
            ),
            {MSt7, NewOffset, CreatedBin}
    end;
emit_pass_bs_create_bin_insert_value(
    float, Flags, Src, Size, SegmentUnit, Fail, CreatedBin, Offset, MMod, MSt0
) ->
    % term_to_int can raise a badarg and use a temp register for this, start
    % with it.
    {MSt1, SizeValue} = term_to_int(Size, Fail, MMod, MSt0),
    {MSt2, SrcReg} = MMod:move_to_native_register(MSt1, Src),
    {MSt3, FlagsValue} = decode_flags_list(Flags, MMod, MSt2),
    % The field width is Size * Unit bits; pass the product (validated as
    % 16/32/64 by the primitive), not Size alone, and advance by it.
    {MSt4, TotalSize} =
        if
            is_integer(SizeValue) ->
                {MSt3, SizeValue * SegmentUnit};
            true ->
                MSt3b = MMod:mul(MSt3, SizeValue, SegmentUnit),
                {MSt3b, SizeValue}
        end,
    % Call single primitive with size parameter
    {MSt5, BoolResult} = MMod:call_primitive(MSt4, ?PRIM_BITSTRING_INSERT_FLOAT, [
        CreatedBin, Offset, {free, SrcReg}, TotalSize, {free, FlagsValue}
    ]),
    MSt6 = cond_raise_badarg_or_jump_to_fail_label(
        {'(bool)', {free, BoolResult}, '==', false}, Fail, MMod, MSt5
    ),
    {MSt7, NewOffset} = emit_pass_bs_create_bin_insert_value_increment_offset(
        MMod, MSt6, Offset, TotalSize, 1
    ),
    {MSt7, NewOffset, CreatedBin};
emit_pass_bs_create_bin_insert_value(
    string, _Flags, Src, Size, SegmentUnit, Fail, CreatedBin, Offset, MMod, MSt0
) ->
    {MSt1, SrcValue} = term_to_int(Src, Fail, MMod, MSt0),
    {MSt2, SizeValue} = term_to_int(Size, Fail, MMod, MSt1),
    true = is_integer(SizeValue) andalso is_integer(SegmentUnit),
    BitSize = SizeValue * SegmentUnit,
    {MSt4, VoidResult} = MMod:call_primitive(MSt2, ?PRIM_BITSTRING_COPY_MODULE_STR, [
        ctx, jit_state, CreatedBin, Offset, {free, SrcValue}, BitSize
    ]),
    MSt5 = MMod:free_native_registers(MSt4, [VoidResult]),
    {MSt6, NewOffset} = emit_pass_bs_create_bin_insert_value_increment_offset(
        MMod, MSt5, Offset, BitSize, 1
    ),
    {MSt6, NewOffset, CreatedBin};
emit_pass_bs_create_bin_insert_value(
    private_append,
    _Flags,
    Src,
    _Size,
    _SegmentUnit,
    _Fail,
    {private_append, BinaryTotalSizeInBytes},
    Offset,
    MMod,
    MSt0
) ->
    % Special case: first segment is private_append with undefined CreatedBin
    % Get original size before reusing
    {MSt1, OriginalBits} = term_bit_size(Src, MMod, MSt0),
    % Reuse the source binary (content is already there, no need to copy)
    {MSt2, CreatedBin} = MMod:call_primitive(MSt1, ?PRIM_TERM_REUSE_BINARY, [
        ctx, {free, Src}, {free, BinaryTotalSizeInBytes}
    ]),
    MSt3 = raise_out_of_memory_if_invalid(CreatedBin, MMod, MSt2),
    {MSt4, NewOffset} = emit_pass_bs_create_bin_insert_value_increment_offset(
        MMod, MSt3, Offset, OriginalBits, 1
    ),
    {MSt4, NewOffset, CreatedBin};
emit_pass_bs_create_bin_insert_value(
    AtomType, _Flags, Src, Size, SegmentUnit, Fail, CreatedBin, Offset, MMod, MSt0
) when AtomType =:= binary orelse AtomType =:= append orelse AtomType =:= private_append ->
    {MSt4, SizeInBits} =
        if
            is_integer(Size) andalso Size band 16#F =:= ?TERM_INTEGER_TAG ->
                {MSt0, term_from_int(SegmentUnit * (Size bsr 4))};
            Size =:= ?ALL_ATOM ->
                {MSt0, Size};
            SegmentUnit =:= 1 ->
                {MSt1, SizeReg} = MMod:move_to_native_register(MSt0, Size),
                MSt2 = cond_raise_badarg_or_jump_to_fail_label(
                    {SizeReg, '&', ?TERM_IMMED_TAG_MASK, '!=', ?TERM_INTEGER_TAG}, Fail, MMod, MSt1
                ),
                {MSt2, {free, SizeReg}};
            true ->
                {MSt1, SizeReg} = term_to_int(Size, Fail, MMod, MSt0),
                MSt2 = MMod:mul(MSt1, SizeReg, SegmentUnit),
                {MSt3, SizeReg} = term_from_int(SizeReg, MMod, MSt2),
                {MSt3, {free, SizeReg}}
        end,
    {MSt5, SrcReg} = MMod:move_to_native_register(MSt4, Src),
    {MSt6, SizeValue} = MMod:call_primitive(MSt5, ?PRIM_BITSTRING_COPY_BINARY, [
        CreatedBin, Offset, {free, SrcReg}, SizeInBits
    ]),
    {MSt7, NewOffset} = emit_pass_bs_create_bin_insert_value_increment_offset(
        MMod, MSt6, Offset, SizeValue, 1
    ),
    {MSt7, NewOffset, CreatedBin};
emit_pass_bs_create_bin_insert_value(
    _OtherType, _Flag, Src, _Size, _SegmentUnit, _Fail, CreatedBin, Offset, MMod, MSt0
) ->
    MSt1 = MMod:free_native_registers(MSt0, [Src]),
    {MSt1, Offset, CreatedBin}.

%% Inline fast path for the bs_create_bin integer segment: byte-aligned
%% big-endian insertion of a constant 8/16/32 bits of a small-integer source
%% into a heap binary or refc binary. SrcReg holds the (still tagged) source;
%% it is consumed. CreatedBin and Offset stay live for the caller's offset
%% increment. A bignum source, an unaligned offset, a resource-managed refc
%% binary, or a binary type other than heap/refc falls back to the primitive.
emit_pass_bs_create_bin_insert_integer_inline(
    Fail, SrcReg, NumBits, CreatedBin, Offset, MMod, MSt0
) ->
    Fallback = fun(FSt0) ->
        {FSt1, BoolResult} = MMod:call_primitive(FSt0, ?PRIM_BITSTRING_INSERT_INTEGER, [
            CreatedBin, Offset, {free, SrcReg}, NumBits, 0
        ]),
        cond_raise_badarg_or_jump_to_fail_label(
            {'(bool)', {free, BoolResult}, '==', false}, Fail, MMod, FSt1
        )
    end,
    %% StoreTail: SrcReg already untagged; add the byte offset to DataPtr and
    %% store. DataPtr and SrcReg are consumed.
    StoreTail = fun(TSt0, DataPtr) ->
        TSt1 =
            if
                is_integer(Offset) ->
                    MMod:add(TSt0, DataPtr, Offset div 8);
                true ->
                    {TSt0a, OffTmp} = MMod:shift_right(TSt0, Offset, 3),
                    TSt0b = MMod:add(TSt0a, DataPtr, OffTmp),
                    MMod:free_native_registers(TSt0b, [OffTmp])
            end,
        TSt2 = MMod:store_be(TSt1, DataPtr, SrcReg, NumBits),
        MMod:free_native_registers(TSt2, [DataPtr, SrcReg])
    end,
    %% Resolve the data pointer of a heap/refc binary into DataPtr, then store.
    %% Mirrors the extraction fast path's binary-type dispatch.
    Resolve = fun(RSt0) ->
        {RSt1, RSt1Src} = MMod:shift_right_arith(RSt0, {free, SrcReg}, 4),
        SrcReg = RSt1Src,
        {RSt2, DataPtr} = MMod:copy_to_native_register(RSt1, CreatedBin),
        {RSt3, DataPtr} = MMod:and_(RSt2, {free, DataPtr}, ?TERM_PRIMARY_CLEAR_MASK),
        {RSt4, HdrReg} = MMod:get_array_element(RSt3, DataPtr, 0),
        {RSt5, HdrReg} = MMod:and_(RSt4, {free, HdrReg}, ?TERM_BOXED_TAG_MASK),
        MMod:if_else_block(
            RSt5,
            {'(int)', HdrReg, '==', ?TERM_BOXED_HEAP_BINARY},
            fun(HSt0) ->
                HSt1 = MMod:free_native_registers(HSt0, [HdrReg]),
                HSt2 = MMod:add(HSt1, DataPtr, 2 * MMod:word_size()),
                StoreTail(HSt2, DataPtr)
            end,
            fun(ESt0) ->
                MMod:if_else_block(
                    ESt0,
                    {{free, HdrReg}, '&', ?TERM_BOXED_TAG_MASK, '!=', ?TERM_BOXED_REFC_BINARY},
                    fun(FSt0) ->
                        FSt1 = MMod:free_native_registers(FSt0, [DataPtr]),
                        Fallback(FSt1)
                    end,
                    fun(CSt0) ->
                        {CSt1, FlagsReg} = MMod:get_array_element(CSt0, DataPtr, 2),
                        MMod:if_else_block(
                            CSt1,
                            {FlagsReg, '&', ?REFC_BINARY_IS_RESOURCE_MANAGED, '!=', 0},
                            fun(FSt0) ->
                                FSt1 = MMod:free_native_registers(FSt0, [FlagsReg, DataPtr]),
                                Fallback(FSt1)
                            end,
                            fun(DSt0) ->
                                DSt1 = MMod:move_array_element(DSt0, DataPtr, 3, DataPtr),
                                DSt2 = MMod:if_block(
                                    DSt1,
                                    {
                                        {free, FlagsReg},
                                        '&',
                                        ?REFC_BINARY_IS_CONST,
                                        '!=',
                                        ?REFC_BINARY_IS_CONST
                                    },
                                    fun(KSt0) ->
                                        MMod:add(
                                            KSt0,
                                            DataPtr,
                                            ?REFC_BINARY_DATA_OFFSET_WORDS * MMod:word_size()
                                        )
                                    end
                                ),
                                StoreTail(DSt2, DataPtr)
                            end
                        )
                    end
                )
            end
        )
    end,
    MSt1 =
        if
            is_integer(Offset) andalso (Offset rem 8) =/= 0 ->
                %% statically unaligned: never inline
                Fallback(MSt0);
            is_integer(Offset) ->
                MMod:if_else_block(
                    MSt0,
                    {SrcReg, '&', ?TERM_IMMED_TAG_MASK, '!=', ?TERM_INTEGER_TAG},
                    Fallback,
                    Resolve
                );
            true ->
                MMod:if_else_block(
                    MSt0,
                    {SrcReg, '&', ?TERM_IMMED_TAG_MASK, '!=', ?TERM_INTEGER_TAG},
                    Fallback,
                    fun(ASt0) ->
                        MMod:if_else_block(
                            ASt0,
                            {Offset, '&', 16#7, '!=', 0},
                            Fallback,
                            Resolve
                        )
                    end
                )
        end,
    {MSt2, NewOffset} = emit_pass_bs_create_bin_insert_value_increment_offset(
        MMod, MSt1, Offset, NumBits, 1
    ),
    {MSt2, NewOffset, CreatedBin}.

emit_pass_bs_create_bin_insert_value_increment_offset(_MMod, MSt0, Offset, Size, Unit) when
    is_integer(Offset) andalso is_integer(Size) andalso is_integer(Unit)
->
    {MSt0, Offset + (Size * Unit)};
emit_pass_bs_create_bin_insert_value_increment_offset(MMod, MSt0, 0, Size, 8) when is_atom(Size) ->
    MSt1 = MMod:shift_left(MSt0, Size, 3),
    {MSt1, Size};
emit_pass_bs_create_bin_insert_value_increment_offset(_MMod, MSt0, 0, Size, 1) ->
    {MSt0, Size};
emit_pass_bs_create_bin_insert_value_increment_offset(MMod, MSt0, Offset, Size, 8) when
    is_integer(Offset) andalso is_atom(Size)
->
    MSt1 = MMod:shift_left(MSt0, Size, 3),
    MSt2 = MMod:add(MSt1, Size, Offset),
    {MSt2, Size};
emit_pass_bs_create_bin_insert_value_increment_offset(MMod, MSt0, Offset, Size, 1) when
    is_integer(Offset)
->
    MSt1 = MMod:add(MSt0, Size, Offset),
    {MSt1, Size};
emit_pass_bs_create_bin_insert_value_increment_offset(MMod, MSt0, Offset, Size, Unit) when
    is_integer(Size) andalso is_integer(Unit)
->
    MSt1 = MMod:add(MSt0, Offset, Size * Unit),
    {MSt1, Offset};
emit_pass_bs_create_bin_insert_value_increment_offset(MMod, MSt0, Offset, Size, 8) when
    is_atom(Size)
->
    MSt1 = MMod:shift_left(MSt0, Size, 3),
    MSt2 = MMod:add(MSt1, Offset, Size),
    MSt3 = MMod:free_native_registers(MSt2, [Size]),
    {MSt3, Offset};
emit_pass_bs_create_bin_insert_value_increment_offset(MMod, MSt0, Offset, Size, 1) ->
    MSt1 = MMod:add(MSt0, Offset, Size),
    MSt2 = MMod:free_native_registers(MSt1, [Size]),
    {MSt2, Offset}.

%% The compiler proved the source tuple unique and dying with this update
%% (and never a literal): update it destructively instead of copying. The
%% set_tuple_element primitive applies the generational write barrier for
%% stores into a promoted tuple.
emit_pass_update_record_inplace(Rest0, MMod, MSt0, State0) ->
    {MSt1, Src, Rest1} = decode_compact_term(Rest0, MMod, MSt0, State0),
    {MSt2, SrcReg} = MMod:move_to_native_register(MSt1, Src),
    {MSt3, Dest, Rest2} = decode_dest(Rest1, MMod, MSt2),
    {ListLen, Rest3} = decode_extended_list_header(Rest2),
    ?TRACE("OP_UPDATE_RECORD inplace, ~p, ~p, [", [Src, Dest]),
    {MSt4, Rest4} = lists:foldl(
        fun(_Index, {AccMSt0, AccRest0}) ->
            {UpdateIx, AccRest1} = decode_literal(AccRest0),
            {AccMSt1, UpdateValue, AccRest2} = decode_compact_term(AccRest1, MMod, AccMSt0, State0),
            ?TRACE("(~p,~p),", [UpdateIx, UpdateValue]),
            {AccMSt2, ResultReg} = MMod:call_primitive(AccMSt1, ?PRIM_SET_TUPLE_ELEMENT, [
                ctx, SrcReg, UpdateIx - 1, {free, UpdateValue}
            ]),
            AccMSt3 = MMod:free_native_registers(AccMSt2, [ResultReg]),
            {AccMSt3, AccRest2}
        end,
        {MSt3, Rest3},
        lists:seq(1, ListLen div 2)
    ),
    ?TRACE("]\n", []),
    MSt5 = MMod:move_to_vm_register(MSt4, SrcReg, Dest),
    MSt6 = MMod:free_native_registers(MSt5, [SrcReg, Dest]),
    ?ASSERT_ALL_NATIVE_FREE(MSt6),
    emit_pass(Rest4, MMod, MSt6, State0).

%% The reuse hint tells that the new values are often the ones the source already
%% has, and allows the result to be the source. As in BEAM, words are compared
%% and not terms, before anything is allocated, and only if a single field is
%% updated.
emit_pass_update_record(Rest2, Hint, Size, MMod, MSt0, State0) ->
    {MSt1, Src, Rest3} = decode_compact_term(Rest2, MMod, MSt0, State0),
    {MSt2, SrcReg} = boxed_ptr_to_native_register(MMod, MSt1, Src),
    {MSt3, Dest, Rest4} = decode_dest(Rest3, MMod, MSt2),
    {ListLen, Rest5} = decode_extended_list_header(Rest4),
    ?TRACE("OP_UPDATE_RECORD ~p, ~p, ~p, ~p, [", [Hint, Size, Src, Dest]),
    {MSt4, Rest6} =
        case Hint =:= reuse andalso ListLen =:= 2 andalso Size =< ?MAX_REUSED_RECORD_SIZE of
            true ->
                update_record_reuse(Rest5, Src, SrcReg, Dest, Size, MMod, MSt3, State0);
            false ->
                update_record_copy(Rest5, SrcReg, Dest, Size, ListLen div 2, MMod, MSt3, State0)
        end,
    ?TRACE("]\n", []),
    MSt5 = MMod:free_native_registers(MSt4, [SrcReg, Dest]),
    ?ASSERT_ALL_NATIVE_FREE(MSt5),
    emit_pass(Rest6, MMod, MSt5, State0).

update_record_copy(Rest0, SrcReg, Dest, Size, UpdatesCount, MMod, MSt0, State0) ->
    case
        can_build_term(MMod, Size + 1) andalso
            loaded_updates(Rest0, UpdatesCount, State0) =< ?BUILD_TERM_MAX_LOADED
    of
        true ->
            {MSt1, Updates, Rest1} = decode_updates(Rest0, UpdatesCount, MMod, MSt0, State0),
            MSt2 = build_record(MMod, MSt1, SrcReg, Size, Updates, Dest),
            {MMod:free_native_registers(MSt2, [Value || {_, Value} <- Updates]), Rest1};
        false ->
            {MSt1, DestReg} = copy_record(MMod, MSt0, SrcReg, Size),
            {MSt2, Rest1} = lists:foldl(
                fun(_Index, {AccMSt0, AccRest0}) ->
                    {UpdateIx, AccRest1} = decode_literal(AccRest0),
                    {AccMSt1, UpdateValue, AccRest2} = decode_compact_term(
                        AccRest1, MMod, AccMSt0, State0
                    ),
                    ?TRACE("(~p,~p),", [UpdateIx, UpdateValue]),
                    AccMSt2 = MMod:move_to_array_element(
                        AccMSt1, UpdateValue, DestReg, UpdateIx
                    ),
                    {MMod:free_native_registers(AccMSt2, [UpdateValue]), AccRest2}
                end,
                {MSt1, Rest0},
                lists:seq(1, UpdatesCount)
            ),
            {store_record(MMod, MSt2, DestReg, Dest), Rest1}
    end.

update_record_reuse(Rest0, Src, SrcReg, Dest, Size, MMod, MSt0, State0) ->
    {UpdateIx, Rest1} = decode_literal(Rest0),
    {MSt1, UpdateValue, Rest2} = decode_compact_term(Rest1, MMod, MSt0, State0),
    ?TRACE("(~p,~p),", [UpdateIx, UpdateValue]),
    {MSt2, Value, Ownership} = second_test_operand(MMod, MSt1, UpdateValue),
    {MSt3, OldValueReg} = MMod:get_array_element(MSt2, SrcReg, UpdateIx),
    %% The branch of the condition skips the short block: a record can be larger
    %% than the range of conditional branches, which is short on some backends.
    MSt4 = MMod:if_else_block(
        MSt3,
        {{free, OldValueReg}, '==', Value},
        fun(BSt0) ->
            case Src of
                Dest ->
                    BSt0;
                _ ->
                    BSt1 = MMod:or_(BSt0, SrcReg, ?TERM_PRIMARY_BOXED),
                    MMod:move_to_vm_register(BSt1, SrcReg, Dest)
            end
        end,
        fun(BSt0) ->
            case can_build_term(MMod, Size + 1) of
                true ->
                    build_record(MMod, BSt0, SrcReg, Size, [{UpdateIx, Value}], Dest);
                false ->
                    {BSt1, DestReg} = copy_record(MMod, BSt0, SrcReg, Size),
                    BSt2 = MMod:move_to_array_element(BSt1, Value, DestReg, UpdateIx),
                    store_record(MMod, BSt2, DestReg, Dest)
            end
        end
    ),
    {release_test_operand(MMod, MSt4, Value, Ownership), Rest2}.

%% Build the record that has the values of Updates, a list of {Index, Value}, and
%% for the other words the ones of the record that SrcReg points to.
build_record(MMod, MSt, SrcReg, Size, Updates, Dest) ->
    Words = [
        case lists:keyfind(Index, 1, Updates) of
            {Index, Value} -> Value;
            false -> {element, SrcReg, Index}
        end
     || Index <- lists:seq(1, Size)
    ],
    Header = (Size bsl 6) bor ?TERM_BOXED_TUPLE,
    MMod:build_term(MSt, [Header | Words], ?TERM_PRIMARY_BOXED, Dest).

copy_record(MMod, MSt0, SrcReg, Size) ->
    {MSt1, DestReg} = alloc_tuple(MMod, MSt0, Size),
    {copy_array_elements(MMod, MSt1, SrcReg, DestReg, 1, Size), DestReg}.

store_record(MMod, MSt0, DestReg, Dest) ->
    tag_to_vm_register(MMod, MSt0, DestReg, ?TERM_PRIMARY_BOXED, Dest).

emit_pass_bs_match(_Fail, MatchState, _BSBinaryReg, BSOffsetReg, 0, Rest, _MMod, MSt, _State) ->
    {MSt, Rest, MatchState, BSOffsetReg};
emit_pass_bs_match(
    Fail,
    MatchState,
    BSBinaryReg,
    BSOffsetReg,
    J0,
    Rest0,
    MMod,
    MSt0,
    #state{atom_resolver = AtomResolver} = State0
) ->
    {CommandAtomIndex, Rest1} = decode_atom(Rest0),
    Command = AtomResolver(CommandAtomIndex),
    J1 = J0 - 1,
    {J2, Rest2, NewMatchState, NewBSOffsetReg, MSt1} =
        case Command of
            ensure_at_least ->
                emit_pass_bs_match_ensure_at_least(
                    Fail, MatchState, BSBinaryReg, BSOffsetReg, J1, Rest1, MMod, MSt0
                );
            ensure_exactly ->
                emit_pass_bs_match_ensure_exactly(
                    Fail, MatchState, BSBinaryReg, BSOffsetReg, J1, Rest1, MMod, MSt0
                );
            integer ->
                emit_pass_bs_match_integer(
                    Fail, MatchState, BSBinaryReg, BSOffsetReg, J1, Rest1, MMod, MSt0, State0
                );
            binary ->
                emit_pass_bs_match_binary(
                    Fail, MatchState, BSBinaryReg, BSOffsetReg, J1, Rest1, MMod, MSt0, State0
                );
            get_tail ->
                emit_pass_bs_match_get_tail(
                    MatchState, BSBinaryReg, BSOffsetReg, J1, Rest1, MMod, MSt0
                );
            '=:=' ->
                emit_pass_bs_match_equal_colon_equal(
                    Fail, MatchState, BSBinaryReg, BSOffsetReg, J1, Rest1, MMod, MSt0
                );
            skip ->
                emit_pass_bs_match_skip(MatchState, BSOffsetReg, J1, Rest1, MMod, MSt0)
        end,
    % The updated bit offset stays in NewBSOffsetReg (a register) across the
    % whole command sequence; every sub-command reads it from there, never from
    % the match state. Writing it back to match_state[2] after each command is
    % therefore a dead store for fixed-size field reads -- the common shape in
    % binary/protocol decoders (`<<A:8, B:16, C:32, ...>>`), which lower to one
    % ensure command followed by a run of integer reads. Commit the offset once,
    % after the loop, in the OP_BS_MATCH handler instead.
    emit_pass_bs_match(
        Fail, NewMatchState, BSBinaryReg, NewBSOffsetReg, J2, Rest2, MMod, MSt1, State0
    ).

emit_pass_bs_match_ensure_at_least(
    Fail, MatchState, BSBinaryReg, BSOffsetReg, J0, Rest0, MMod, MSt0
) ->
    {Stride, Rest1} = decode_literal(Rest0),
    if
        Stride < 0 ->
            MSt1 = MMod:call_primitive_last(MSt0, ?PRIM_RAISE_ERROR, [
                ctx, jit_state, offset, ?BADARG_ATOM
            ]),
            {J0, Rest0, MatchState, BSOffsetReg, MSt1};
        true ->
            {Unit, Rest2} = decode_literal(Rest1),
            ?TRACE("{ensure_at_least,~p,~p},", [Stride, Unit]),
            {MSt1, Reg} = term_bit_size({ptr, BSBinaryReg}, MMod, MSt0),
            % Reg is the source bit size
            MSt2 = MMod:sub(MSt1, Reg, BSOffsetReg),
            % Reg is (bs_bin_size * 8) - bs_offset = remaining bits
            MSt3 = cond_jump_to_label({Reg, '<', Stride}, Fail, MMod, MSt2),
            % Also check unit alignment: (remaining - stride) % unit == 0
            MSt7 =
                if
                    Unit > 1 ->
                        MSt4 = MMod:sub(MSt3, Reg, Stride),
                        MSt5 = bs_fail_or_badarg_unless_multiple_of_unit(
                            Reg, Unit, Fail, MMod, MSt4
                        ),
                        MMod:free_native_registers(MSt5, [Reg]);
                    true ->
                        MMod:free_native_registers(MSt3, [Reg])
                end,
            {J0 - 2, Rest2, MatchState, BSOffsetReg, MSt7}
    end.

emit_pass_bs_match_ensure_exactly(
    Fail, MatchState, BSBinaryReg, BSOffsetReg, J0, Rest0, MMod, MSt0
) ->
    {Stride, Rest1} = decode_literal(Rest0),
    if
        Stride < 0 ->
            MSt1 = MMod:call_primitive_last(MSt0, ?PRIM_RAISE_ERROR, [
                ctx, jit_state, offset, ?BADARG_ATOM
            ]),
            {J0, Rest0, MatchState, BSOffsetReg, MSt1};
        true ->
            ?TRACE("{ensure_exactly,~p},", [Stride]),
            {MSt1, Reg} = term_bit_size({ptr, BSBinaryReg}, MMod, MSt0),
            % Reg is the source bit size
            MSt2 = MMod:sub(MSt1, Reg, BSOffsetReg),
            % Reg is (bs_bin_size * 8) - bs_offset
            MSt3 = cond_jump_to_label({Reg, '!=', Stride}, Fail, MMod, MSt2),
            MSt4 = MMod:free_native_registers(MSt3, [Reg]),
            {J0 - 1, Rest1, MatchState, BSOffsetReg, MSt4}
    end.

emit_pass_bs_match_integer(
    Fail, MatchState, BSBinaryReg, BSOffsetReg, J0, Rest0, MMod, MSt0, State0
) ->
    {_Live, Rest1} = decode_literal(Rest0),
    {Flags, Rest2} = decode_compile_time_literal(Rest1, State0),
    {MSt1, FlagsValue} = decode_flags_list(Flags, MMod, MSt0),
    {Size, Rest3} = decode_literal(Rest2),
    {Unit, Rest4} = decode_literal(Rest3),
    ?TRACE("{integer,~p,~p,~p, ", [Flags, Size, Unit]),
    NumBits = Size * Unit,
    % Byte-aligned unsigned big-endian extraction of a constant 8/16/32 bits
    % is emitted inline on backends providing load_be_unsigned. Bounds are
    % already guaranteed by the ensure_at_least/ensure_exactly commands the
    % compiler emits before reads, like BEAM's JIT assumes.
    CanInline =
        (NumBits =:= 8 orelse NumBits =:= 16 orelse NumBits =:= 32) andalso
            NumBits =< MMod:word_size() * 4 andalso
            FlagsValue =:= 0 andalso
            Fail =/= 0 andalso
            erlang:function_exported(MMod, load_be_unsigned, 3) andalso
            length(MMod:available_regs(MSt1)) >= 3,
    case CanInline of
        true ->
            emit_pass_bs_match_integer_inline(
                Fail, MatchState, BSBinaryReg, BSOffsetReg, NumBits, J0, Rest4, MMod, MSt1
            );
        false ->
            emit_pass_bs_match_integer_prim(
                Fail,
                MatchState,
                BSBinaryReg,
                BSOffsetReg,
                NumBits,
                FlagsValue,
                J0,
                Rest4,
                MMod,
                MSt1
            )
    end.

emit_pass_bs_match_integer_prim(
    Fail, MatchState, BSBinaryReg, BSOffsetReg, NumBits, FlagsValue, J0, Rest4, MMod, MSt1
) ->
    {MSt2, Result} = MMod:call_primitive(MSt1, ?PRIM_BITSTRING_EXTRACT_INTEGER, [
        ctx, jit_state, BSBinaryReg, BSOffsetReg, NumBits, {free, FlagsValue}
    ]),
    MSt3 = handle_error_if({Result, '==', 0}, MMod, MSt2),
    MSt4 = cond_jump_to_label({Result, '==', ?FALSE_ATOM}, Fail, MMod, MSt3),
    MSt5 =
        case MMod:available_regs(MSt4) of
            [] ->
                MMod:free_native_registers(MSt4, [BSOffsetReg]);
            _ ->
                MSt4
        end,
    {MSt6, Dest, Rest5} = decode_dest(Rest4, MMod, MSt5),
    ?TRACE("~p},", [Dest]),
    MSt7 = MMod:move_to_vm_register(MSt6, Result, Dest),
    MSt8 = MMod:free_native_registers(MSt7, [Result, Dest]),
    case MMod:available_regs(MSt4) of
        [] ->
            {MSt9, MatchState} = MMod:and_(MSt8, {free, MatchState}, ?TERM_PRIMARY_CLEAR_MASK),
            {MSt10, NewBSOffsetReg} = MMod:get_array_element(MSt9, MatchState, 2),
            MSt11 = MMod:or_(MSt10, MatchState, ?TERM_PRIMARY_BOXED),
            MSt12 = MMod:add(MSt11, NewBSOffsetReg, NumBits),
            MSt13 = MMod:free_native_registers(MSt12, [NumBits]),
            {J0 - 5, Rest5, MatchState, NewBSOffsetReg, MSt13};
        _ ->
            MSt9 = MMod:add(MSt8, BSOffsetReg, NumBits),
            MSt10 = MMod:free_native_registers(MSt9, [NumBits]),
            {J0 - 5, Rest5, MatchState, BSOffsetReg, MSt10}
    end.

%% Inline fast path for the bs_match integer command: byte-aligned unsigned
%% big-endian extraction of a constant 8/16/32 bits from a heap binary or a
%% refc binary. Sub binaries, resource-managed refc binaries and unaligned
%% offsets fall back to the primitive. BSBinaryReg and BSOffsetReg stay owned
%% by the command loop; BSOffsetReg is advanced by NumBits like the primitive
%% path does.
emit_pass_bs_match_integer_inline(
    Fail, MatchState, BSBinaryReg, BSOffsetReg, NumBits, J0, Rest4, MMod, MSt0
) ->
    {MSt1, Dest, Rest5} = decode_dest(Rest4, MMod, MSt0),
    ?TRACE("~p},", [Dest]),
    Prim = fun(FSt0) ->
        {FSt1, Result} = MMod:call_primitive(FSt0, ?PRIM_BITSTRING_EXTRACT_INTEGER, [
            ctx, jit_state, BSBinaryReg, BSOffsetReg, NumBits, 0
        ]),
        FSt2 = handle_error_if({Result, '==', 0}, MMod, FSt1),
        FSt3 = cond_jump_to_label({Result, '==', ?FALSE_ATOM}, Fail, MMod, FSt2),
        FSt4 = MMod:move_to_vm_register(FSt3, Result, Dest),
        FSt5 = MMod:free_native_registers(FSt4, [Result]),
        MMod:add(FSt5, BSOffsetReg, NumBits)
    end,
    MSt2 = MMod:if_else_block(
        MSt1,
        {BSOffsetReg, '&', 16#7, '!=', 0},
        Prim,
        fun(ISt0) ->
            {ISt1, DataReg} = MMod:copy_to_native_register(ISt0, BSBinaryReg),
            {ISt2, HdrReg} = MMod:get_array_element(ISt1, DataReg, 0),
            {ISt3, HdrReg} = MMod:and_(ISt2, {free, HdrReg}, ?TERM_BOXED_TAG_MASK),
            MMod:if_else_block(
                ISt3,
                {'(int)', HdrReg, '==', ?TERM_BOXED_HEAP_BINARY},
                fun(HSt0) ->
                    HSt1 = MMod:free_native_registers(HSt0, [HdrReg]),
                    HSt2 = MMod:add(HSt1, DataReg, 2 * MMod:word_size()),
                    emit_pass_bs_match_integer_inline_extract(
                        NumBits, DataReg, BSOffsetReg, Dest, MMod, HSt2
                    )
                end,
                fun(ESt0) ->
                    % the '&' condition form emits a rel32 skip: the refc arm
                    % below is far larger than a rel8 displacement allows
                    MMod:if_else_block(
                        ESt0,
                        {{free, HdrReg}, '&', ?TERM_BOXED_TAG_MASK, '!=', ?TERM_BOXED_REFC_BINARY},
                        fun(FSt0) ->
                            FSt1 = MMod:free_native_registers(FSt0, [DataReg]),
                            Prim(FSt1)
                        end,
                        fun(RSt0) ->
                            {RSt1, FlagsReg} = MMod:get_array_element(RSt0, DataReg, 2),
                            MMod:if_else_block(
                                RSt1,
                                {FlagsReg, '&', ?REFC_BINARY_IS_RESOURCE_MANAGED, '!=', 0},
                                fun(FSt0) ->
                                    FSt1 = MMod:free_native_registers(FSt0, [FlagsReg, DataReg]),
                                    Prim(FSt1)
                                end,
                                fun(DSt0) ->
                                    % data pointer for const refc binaries,
                                    % RefcBinary pointer otherwise
                                    DSt1 = MMod:move_array_element(DSt0, DataReg, 3, DataReg),
                                    DSt2 = MMod:if_block(
                                        DSt1,
                                        {
                                            {free, FlagsReg},
                                            '&',
                                            ?REFC_BINARY_IS_CONST,
                                            '!=',
                                            ?REFC_BINARY_IS_CONST
                                        },
                                        fun(CSt0) ->
                                            MMod:add(
                                                CSt0,
                                                DataReg,
                                                ?REFC_BINARY_DATA_OFFSET_WORDS * MMod:word_size()
                                            )
                                        end
                                    ),
                                    emit_pass_bs_match_integer_inline_extract(
                                        NumBits, DataReg, BSOffsetReg, Dest, MMod, DSt2
                                    )
                                end
                            )
                        end
                    )
                end
            )
        end
    ),
    MSt3 = MMod:free_native_registers(MSt2, [Dest]),
    {J0 - 5, Rest5, MatchState, BSOffsetReg, MSt3}.

%% Common tail of the inline fast path: DataReg points at the binary data and
%% is consumed; BSOffsetReg holds the byte-aligned bit offset and is advanced
%% by NumBits.
emit_pass_bs_match_integer_inline_extract(NumBits, DataReg, BSOffsetReg, Dest, MMod, MSt0) ->
    {MSt1, BSOffsetReg} = MMod:shift_right(MSt0, {free, BSOffsetReg}, 3),
    MSt2 = MMod:add(MSt1, DataReg, BSOffsetReg),
    MSt3 = MMod:load_be_unsigned(MSt2, DataReg, NumBits),
    % tag as small integer
    MSt4 = MMod:shift_left(MSt3, DataReg, 4),
    MSt5 = MMod:or_(MSt4, DataReg, ?TERM_INTEGER_TAG),
    % the byte offset back to bits, plus NumBits
    MSt6 = MMod:shift_left(MSt5, BSOffsetReg, 3),
    MSt7 = MMod:add(MSt6, BSOffsetReg, NumBits),
    MSt8 = MMod:move_to_vm_register(MSt7, DataReg, Dest),
    MMod:free_native_registers(MSt8, [DataReg]).

emit_pass_bs_match_binary(
    Fail,
    MatchState,
    BSBinaryReg,
    BSOffsetReg,
    J0,
    Rest0,
    MMod,
    MSt0,
    State0
) ->
    {Live, Rest1} = decode_literal(Rest0),
    {_Flags, Rest2} = decode_compile_time_literal(Rest1, State0),
    %   {_FlagsValue, MSt1} = decode_flags_list(Flags, MMod, MSt0),
    {Size, Rest3} = decode_literal(Rest2),
    {Unit, Rest4} = decode_literal(Rest3),
    ?TRACE("{binary,~p,~p,~p,~p", [Live, _Flags, Size, Unit]),
    MatchedBits = Size * Unit,
    {MSt1, RemainingBitsReg} = term_bit_size({ptr, BSBinaryReg}, MMod, MSt0),
    MSt2 = MMod:sub(MSt1, RemainingBitsReg, BSOffsetReg),
    MSt3 = cond_jump_to_label({{free, RemainingBitsReg}, '<', MatchedBits}, Fail, MMod, MSt2),
    {MSt4, HeapSizeReg} = MMod:call_primitive(MSt3, ?PRIM_BITSTRING_SLICE_HEAP_SIZE, [
        BSBinaryReg, BSOffsetReg, MatchedBits
    ]),
    {MSt5, NewMatchState} = memory_ensure_free_with_extra_root(
        MatchState, Live, {free, HeapSizeReg}, MMod, MSt4
    ),
    % Restore BSBinaryReg as it may have been gc'd as well
    {MSt6, MatchStateReg0} = MMod:copy_to_native_register(MSt5, NewMatchState),
    {MSt7, MatchStateReg0} = MMod:and_(MSt6, {free, MatchStateReg0}, ?TERM_PRIMARY_CLEAR_MASK),
    MSt8 = MMod:move_array_element(MSt7, MatchStateReg0, 1, BSBinaryReg),
    MSt9 = MMod:free_native_registers(MSt8, [MatchStateReg0]),
    {MSt10, ResultTerm} = MMod:call_primitive(MSt9, ?PRIM_BITSTRING_SLICE, [
        ctx, BSBinaryReg, BSOffsetReg, MatchedBits
    ]),
    MSt11 = raise_out_of_memory_if_invalid(ResultTerm, MMod, MSt10),
    {MSt12, BSBinaryReg} = MMod:and_(MSt11, {free, BSBinaryReg}, ?TERM_PRIMARY_CLEAR_MASK),
    {MSt13, Dest, Rest5} = decode_dest(Rest4, MMod, MSt12),
    ?TRACE("~p},", [Dest]),
    MSt14 = MMod:move_to_vm_register(MSt13, ResultTerm, Dest),
    MSt15 = MMod:free_native_registers(MSt14, [ResultTerm, Dest]),
    MSt16 = MMod:add(MSt15, BSOffsetReg, MatchedBits),
    {J0 - 5, Rest5, NewMatchState, BSOffsetReg, MSt16}.

emit_pass_bs_match_get_tail(MatchState, BSBinaryReg, BSOffsetReg, J0, Rest0, MMod, MSt0) ->
    {Live, Rest1} = decode_literal(Rest0),
    {_Unit, Rest2} = decode_literal(Rest1),
    ?TRACE("{get_tail,~p,~p,", [Live, _Unit]),
    {MSt1, ResultTerm, NewMatchState} = do_get_tail(
        MatchState, Live, BSOffsetReg, BSBinaryReg, MMod, MSt0
    ),
    % This is get_tail, we don't need to fix BSBinaryReg by doing an and with ?TERM_PRIMARY_CLEAR_MASK
    {MSt2, Dest, Rest3} = decode_dest(Rest2, MMod, MSt1),
    ?TRACE("~p},", [Dest]),
    MSt3 = MMod:move_to_vm_register(MSt2, ResultTerm, Dest),
    MSt4 = MMod:free_native_registers(MSt3, [ResultTerm, Dest]),
    {J0 - 3, Rest3, NewMatchState, BSOffsetReg, MSt4}.

do_get_tail(
    MatchState, Live, BSOffsetReg, BSBinaryReg, MMod, MSt0
) ->
    {MSt1, HeapSizeReg} = MMod:call_primitive(MSt0, ?PRIM_BITSTRING_GET_TAIL_HEAP_SIZE, [
        BSBinaryReg, BSOffsetReg
    ]),
    {MSt2, NewMatchState} = memory_ensure_free_with_extra_root(
        MatchState, Live, {free, HeapSizeReg}, MMod, MSt1
    ),
    % Restore BSBinaryReg as it may have been gc'd as well
    {MSt3, MatchStateReg0} = MMod:copy_to_native_register(MSt2, NewMatchState),
    {MSt4, MatchStateReg0} = MMod:and_(MSt3, {free, MatchStateReg0}, ?TERM_PRIMARY_CLEAR_MASK),
    MSt5 = MMod:move_array_element(MSt4, MatchStateReg0, 1, BSBinaryReg),
    MSt6 = MMod:free_native_registers(MSt5, [MatchStateReg0]),
    {MSt7, ResultTerm} = MMod:call_primitive(MSt6, ?PRIM_BITSTRING_CREATE_TAIL, [
        ctx, BSBinaryReg, BSOffsetReg
    ]),
    MSt8 = raise_out_of_memory_if_invalid(ResultTerm, MMod, MSt7),
    {MSt8, ResultTerm, NewMatchState}.

emit_pass_bs_match_equal_colon_equal(
    Fail, MatchState, BSBinaryReg, BSOffsetReg, J0, Rest0, MMod, MSt0
) ->
    % genot.tab says Live, but compiler always put nil
    Rest1 = decode_nil(Rest0),
    {Size, Rest2} = decode_literal(Rest1),
    {PatternValue, Rest3} = decode_literal(Rest2),
    ?TRACE("{'=:=',[],~p,~p},", [Size, PatternValue]),
    MSt1 = match_literal_bits(Size, PatternValue, Fail, BSBinaryReg, BSOffsetReg, MMod, MSt0),
    {J0 - 3, Rest3, MatchState, BSOffsetReg, MSt1}.

%% Match the next Size bits with an unsigned integer, and move the offset past them.
%%
%% The OTP compiler splits literals in groups of at most ?LITERAL_BITS bits
%% (bs_eq_fixup_split in beam_ssa_codegen), so that each fits in a word of a 32-bit
%% system. Do the same if a group is larger: the integer that the primitive returns
%% is then never boxed on a 64-bit system, and has a single word on a 32-bit one.
-define(LITERAL_BITS, 31).

match_literal_bits(Size, Value, Fail, BSBinaryReg, BSOffsetReg, MMod, MSt0) when
    Size > ?LITERAL_BITS
->
    TailSize = Size - ?LITERAL_BITS,
    MSt1 = match_literal_bits(
        ?LITERAL_BITS, Value bsr TailSize, Fail, BSBinaryReg, BSOffsetReg, MMod, MSt0
    ),
    TailValue = Value band ((1 bsl TailSize) - 1),
    match_literal_bits(TailSize, TailValue, Fail, BSBinaryReg, BSOffsetReg, MMod, MSt1);
match_literal_bits(Size, Value, Fail, BSBinaryReg, BSOffsetReg, MMod, MSt0) ->
    {MSt1, Result} = MMod:call_primitive(MSt0, ?PRIM_BITSTRING_EXTRACT_INTEGER, [
        ctx, jit_state, BSBinaryReg, BSOffsetReg, Size, 0
    ]),
    MSt2 = handle_error_if({Result, '==', 0}, MMod, MSt1),
    MSt3 = cond_jump_to_label({Result, '==', ?FALSE_ATOM}, Fail, MMod, MSt2),
    MSt4 =
        case MMod:word_size() of
            4 when Value > (?INT32_MAX bsr 4) ->
                %% The value is that of a boxed integer: any other one is boxed or not
                MSt3a = cond_jump_to_label(
                    {Result, '&', ?TERM_PRIMARY_MASK, '!=', ?TERM_PRIMARY_BOXED}, Fail, MMod, MSt3
                ),
                {MSt3b, Result} = MMod:and_(MSt3a, {free, Result}, ?TERM_PRIMARY_CLEAR_MASK),
                {MSt3c, IntValue} = MMod:get_array_element(MSt3b, {free, Result}, 1),
                cond_jump_to_label({{free, IntValue}, '!=', Value}, Fail, MMod, MSt3c);
            4 when (1 bsl Size) - 1 > (?INT32_MAX bsr 4) ->
                %% The result can be boxed: compare the terms, not to take the address
                %% for a value
                cond_jump_to_label({{free, Result}, '!=', term_from_int(Value)}, Fail, MMod, MSt3);
            _ ->
                {MSt3a, ResultInt} = MMod:shift_right(MSt3, {free, Result}, 4),
                cond_jump_to_label({{free, ResultInt}, '!=', Value}, Fail, MMod, MSt3a)
        end,
    MMod:add(MSt4, BSOffsetReg, Size).

emit_pass_bs_match_skip(MatchState, BSOffsetReg, J0, Rest0, MMod, MSt0) ->
    {Stride, Rest1} = decode_literal(Rest0),
    MSt1 = MMod:add(MSt0, BSOffsetReg, Stride),
    ?TRACE("{skip,~p},", [Stride]),
    {J0 - 1, Rest1, MatchState, BSOffsetReg, MSt1}.

% OP_BIF2 dispatch (Module, Function known at compile time):
% inline fast paths for a few hot BIFs, otherwise fall back to a generic
% indirect call.
op_bif2(MMod, MSt0, FailLabel, erlang, element, _Bif, Index, Tuple, Dest) ->
    op_bif2_element(MMod, MSt0, FailLabel, Index, Tuple, Dest);
op_bif2(MMod, MSt0, FailLabel, erlang, Op, Bif, Arg1, Arg2, Dest) when
    Op =:= '=:='; Op =:= '=/='
->
    %% Value-context exact (in)equality with an operand the type proves is a
    %% non-boxed immediate: a single word compare selects true/false, no BIF
    %% call (same soundness argument as op_is_exact_eq_immediate). These
    %% comparison BIFs cannot fail, so FailLabel is irrelevant to the inline
    %% path.
    case is_immediate_typed(Arg1) orelse is_immediate_typed(Arg2) of
        true ->
            {EqAtom, NeAtom} =
                case Op of
                    '=:=' -> {?TRUE_ATOM, ?FALSE_ATOM};
                    '=/=' -> {?FALSE_ATOM, ?TRUE_ATOM}
                end,
            op_bif2_exact_eq_immediate(MMod, MSt0, Arg1, Arg2, Dest, EqAtom, NeAtom);
        false ->
            op_bif2_default(
                MMod, MSt0, FailLabel, Bif, unwrap_typed(Arg1), unwrap_typed(Arg2), Dest
            )
    end;
op_bif2(MMod, MSt0, FailLabel, _Module, _Function, Bif, Arg1, Arg2, Dest) ->
    op_bif2_default(MMod, MSt0, FailLabel, Bif, unwrap_typed(Arg1), unwrap_typed(Arg2), Dest).

%% erlang:'=:='/2 (or '=/=') as a value, one operand provably immediate:
%% Dest := EqAtom when the tagged words are equal, NeAtom otherwise.
op_bif2_exact_eq_immediate(MMod, MSt0, Arg1, Arg2, Dest, EqAtom, NeAtom) ->
    {MSt1, Op1, Own1} = test_operand(MMod, MSt0, unwrap_typed(Arg1)),
    {MSt2, Op2, Own2} = second_test_operand(MMod, MSt1, unwrap_typed(Arg2)),
    MSt3 = MMod:if_else_block(
        MSt2,
        {test_operand_arg(Op1, Own1), '==', Op2},
        fun(BSt) -> MMod:move_to_vm_register(BSt, EqAtom, Dest) end,
        fun(BSt) -> MMod:move_to_vm_register(BSt, NeAtom, Dest) end
    ),
    MSt4 = release_test_operand(MMod, MSt3, Op2, Own2),
    MMod:free_native_registers(MSt4, [Dest]).

op_bif2_default(MMod, MSt0, FailLabel, Bif, Arg1, Arg2, Dest) ->
    {MSt1, FuncPtr} = MMod:move_imported_bif_to_native_register(MSt0, Bif),
    {MSt2, ResultReg} = MMod:call_func_ptr(MSt1, {free, FuncPtr}, [
        ctx, FailLabel, {free, Arg1}, {free, Arg2}
    ]),
    bif_faillabel_test(FailLabel, MMod, MSt2, {free, ResultReg}, {free, Dest}).

%% Inline erlang:element/2: verify Index is a small int and Tuple is a boxed
%% tuple with arity >= Index >= 1, then read the element directly.  Any check
%% failure jumps to FailLabel (or raises badarg if FailLabel=0).
%%
%% Type-driven simplification: if Tuple is statically known to be a tuple,
%% skip the boxed-primary check and the boxed-tuple-tag check.
op_bif2_element(MMod, MSt0, FailLabel, Index, Tuple, Dest) ->
    TupleIsTuple = is_known_tuple(Tuple),
    Index1 = unwrap_typed(Index),
    Tuple1 = unwrap_typed(Tuple),
    {MSt1, IndexReg} = MMod:move_to_native_register(MSt0, Index1),
    MSt2 = cond_raise_badarg_or_jump_to_fail_label(
        {IndexReg, '&', ?TERM_IMMED_TAG_MASK, '!=', ?TERM_INTEGER_TAG},
        FailLabel,
        MMod,
        MSt1
    ),
    {MSt3, TupleReg} = MMod:move_to_native_register(MSt2, Tuple1),
    MSt4 =
        case TupleIsTuple of
            true ->
                MSt3;
            false ->
                cond_raise_badarg_or_jump_to_fail_label(
                    {TupleReg, '&', ?TERM_PRIMARY_MASK, '!=', ?TERM_PRIMARY_BOXED},
                    FailLabel,
                    MMod,
                    MSt3
                )
        end,
    %% Strip primary tag bits to get the heap pointer
    {MSt5, TupleReg} = MMod:and_(MSt4, {free, TupleReg}, ?TERM_PRIMARY_CLEAR_MASK),
    %% Allocate a fresh register for the header so we can keep TupleReg
    %% alive for the final indexed read.
    {MSt6, HeaderReg} = MMod:copy_to_native_register(MSt5, TupleReg),
    MSt7 = MMod:move_array_element(MSt6, HeaderReg, 0, HeaderReg),
    MSt8 =
        case TupleIsTuple of
            true ->
                MSt7;
            false ->
                cond_raise_badarg_or_jump_to_fail_label(
                    {HeaderReg, '&', ?TERM_BOXED_TAG_MASK, '!=', ?TERM_BOXED_TUPLE},
                    FailLabel,
                    MMod,
                    MSt7
                )
        end,
    %% Convert the term-encoded Index to a raw integer (>> 4)
    {MSt9, IndexInt} = MMod:shift_right(MSt8, {free, IndexReg}, 4),
    MSt10 = cond_raise_badarg_or_jump_to_fail_label(
        {IndexInt, '<', 1}, FailLabel, MMod, MSt9
    ),
    %% Arity = header >> 6
    {MSt11, ArityReg} = MMod:shift_right(MSt10, {free, HeaderReg}, 6),
    %% IndexInt > Arity means out-of-range; encoded as (Arity < IndexInt)
    MSt12 = cond_raise_badarg_or_jump_to_fail_label(
        {{free, ArityReg}, '<', IndexInt}, FailLabel, MMod, MSt11
    ),
    %% Read TupleReg[IndexInt] (1-based, so byte offset IndexInt*8)
    MSt13 = MMod:move_array_element(MSt12, TupleReg, {free, IndexInt}, Dest),
    MSt14 = MMod:free_native_registers(MSt13, [TupleReg, Dest]),
    MSt14.

% map_size on a known map - inline (no badmap check needed: the type proves it)
op_gc_bif1(MMod, MSt0, _FailLabel, _Live, _Bif, erlang, 'map_size', {typed, _, t_map} = Arg, Dest) ->
    op_gc_bif1_map_size(MMod, MSt0, unwrap_typed(Arg), Dest);
% byte_size on a known binary - inline
op_gc_bif1(MMod, MSt0, FailLabel, Live, Bif, erlang, 'byte_size', Arg, Dest) ->
    case is_known_binary(MMod, MSt0, Arg) of
        true ->
            op_gc_bif1_byte_size_binary(MMod, MSt0, unwrap_typed(Arg), Dest);
        false ->
            op_gc_bif1_default(MMod, MSt0, FailLabel, Live, Bif, unwrap_typed(Arg), Dest)
    end;
op_gc_bif1(
    MMod, MSt0, FailLabel, Live, Bif, erlang, '-', {typed, _, {t_integer, Range}} = Arg, Dest
) ->
    case can_inline_neg(Range, MMod) of
        true ->
            %% term(n) = (n bsl 4) bor 0xF = 16n + 15, so term(-n) = 30 - term(n).
            %% The range proves the argument and its negation are both small.
            {MSt1, Reg} = MMod:move_to_native_register(MSt0, unwrap_typed(Arg)),
            {MSt2, TmpReg} = MMod:move_to_native_register(MSt1, 2 * ?TERM_INTEGER_TAG),
            MSt3 = MMod:sub(MSt2, TmpReg, Reg),
            MSt4 = MMod:free_native_registers(MSt3, [Reg]),
            MSt5 = MMod:move_to_vm_register(MSt4, TmpReg, Dest),
            MMod:free_native_registers(MSt5, [TmpReg, Dest]);
        false ->
            op_gc_bif1_neg_fallback(MMod, MSt0, FailLabel, Live, Bif, Arg, Dest)
    end;
% Default: call BIF via function pointer
op_gc_bif1(MMod, MSt0, FailLabel, Live, Bif, _Module, _Function, Arg, Dest) ->
    op_gc_bif1_default(MMod, MSt0, FailLabel, Live, Bif, unwrap_typed(Arg), Dest).

%% Negation maps [Min, Max] to [-Max, -Min]; inline when both the argument
%% and the negated range are provably small integers.
can_inline_neg({Min, Max}, MMod) when is_integer(Min), is_integer(Max) ->
    {MinSafe, MaxSafe} = small_integer_bounds(MMod),
    Min >= MinSafe andalso Max =< MaxSafe andalso
        -Max >= MinSafe andalso -Min =< MaxSafe;
can_inline_neg(_Range, _MMod) ->
    false.

%% Integer-typed argument whose range cannot prove the absence of overflow
%% (e.g. {t_integer, any}, as produced for a sign value flipped on every
%% loop iteration): use a runtime small-int check with hardware overflow
%% detection. The small encoding fills the machine word exactly
%% (term = 16n + 15), so signed overflow of 30 - term coincides with the
%% negation leaving the small range.
op_gc_bif1_neg_fallback(MMod, MSt0, FailLabel, Live, Bif, Arg, Dest) ->
    case
        addsub_fastpath_reloadable(unwrap_typed(Arg)) andalso
            erlang:function_exported(MMod, sub_overflow, 3)
    of
        true ->
            op_gc_bif1_neg_runtime(MMod, MSt0, FailLabel, Live, Bif, Arg, Dest);
        false ->
            op_gc_bif1_default(MMod, MSt0, FailLabel, Live, Bif, unwrap_typed(Arg), Dest)
    end.

op_gc_bif1_neg_runtime(MMod, MSt0, FailLabel, Live, Bif, Arg, Dest) ->
    UArg = unwrap_typed(Arg),
    {MSt1, R} = MMod:move_to_native_register(MSt0, UArg),
    Fallback = fun(BSt0) ->
        BSt1 = MMod:free_native_registers(BSt0, [R]),
        op_gc_bif1_default(MMod, BSt1, FailLabel, Live, Bif, UArg, Dest)
    end,
    MMod:if_else_block(
        MSt1,
        {R, '&', ?TERM_IMMED_TAG_MASK, '!=', ?TERM_INTEGER_TAG},
        Fallback,
        fun(BSt0) ->
            %% Compute into a temp so the operand register keeps its (possibly
            %% cached) value; the overflow fallback re-reads the VM operand.
            {BSt1, TmpReg} = MMod:move_to_native_register(BSt0, 2 * ?TERM_INTEGER_TAG),
            BSt2 = MMod:sub_overflow(BSt1, TmpReg, R),
            BSt3 = MMod:free_native_registers(BSt2, [R]),
            MMod:if_else_block(
                BSt3,
                overflow_set,
                fun(CSt0) ->
                    CSt1 = MMod:free_native_registers(CSt0, [TmpReg]),
                    op_gc_bif1_default(MMod, CSt1, FailLabel, Live, Bif, UArg, Dest)
                end,
                fun(CSt0) ->
                    CSt1 = MMod:move_to_vm_register(CSt0, TmpReg, Dest),
                    MMod:free_native_registers(CSt1, [TmpReg, Dest])
                end
            )
        end
    ).

is_known_tuple({typed, _Arg, t_tuple}) -> true;
is_known_tuple(_) -> false.

op_gc_bif1_default(MMod, MSt0, FailLabel, Live, Bif, Arg, Dest) ->
    {MSt3, FuncPtr} = resolve_gcbif_func_ptr(MMod, MSt0, Live, Bif),
    {MSt4, ResultReg} = MMod:call_func_ptr(MSt3, {free, FuncPtr}, [
        ctx, FailLabel, live_roots(Live), {free, Arg}
    ]),
    bif_faillabel_test(FailLabel, MMod, MSt4, {free, ResultReg}, {free, Dest}).

% Inline byte_size for a known binary
% Binary layout: boxed_value[0] = header, boxed_value[1] = byte size (raw integer)
op_gc_bif1_byte_size_binary(MMod, MSt0, Arg, Dest) ->
    {MSt1, Reg} = MMod:move_to_native_register(MSt0, Arg),
    % Strip primary tag to get raw pointer
    {MSt2, Reg} = MMod:and_(MSt1, {free, Reg}, ?TERM_PRIMARY_CLEAR_MASK),
    % Read byte size from boxed_value[1]
    MSt3 = MMod:move_array_element(MSt2, Reg, 1, Reg),
    % Encode as tagged integer: (size << 4) | 0xF
    MSt4 = MMod:shift_left(MSt3, Reg, 4),
    MSt5 = tag_to_vm_register(MMod, MSt4, Reg, ?TERM_INTEGER_TAG, Dest),
    MMod:free_native_registers(MSt5, [Dest]).

is_known_binary(_MMod, _MSt, {typed, _Arg, {t_bs_matchable, Unit}}) when Unit rem 8 =:= 0 ->
    true;
is_known_binary(_MMod, _MSt, _) ->
    false.

%% Inline erlang:map_size/1 on a value the type proves is a map. Mirrors
%% term_get_map_size. The size of a flat map is in its header, which counts the
%% keys tuple and the values:
%%   header = ((1 + Size) bsl 6) bor ?TERM_BOXED_MAP
%% As the two low bits are not needed, a shift by 2 puts the size where a small
%% integer has it, and a subtraction removes the count of the keys tuple and
%% changes the tag, whatever the size of words:
%%   header bsr 2 = (Size bsl 4) + 16 + (?TERM_BOXED_MAP bsr 2)
%% The header of a map backed by a trie is also read, for nothing. Its size is
%% already a small integer. The word at TERM_MAP_KEYS_OFFSET tells such a map: it
%% is nil, whose lowest bit is set, instead of a boxed keys tuple.
op_gc_bif1_map_size(MMod, MSt0, Arg, Dest) ->
    {MSt2, MapReg} = boxed_ptr_to_native_register(MMod, MSt0, Arg),
    {MSt3, ResultReg} = MMod:get_array_element(MSt2, MapReg, 0),
    {MSt4, KeysReg} = MMod:get_array_element(MSt3, MapReg, ?TERM_MAP_KEYS_OFFSET),
    {MSt5, ResultReg} = MMod:shift_right(MSt4, {free, ResultReg}, 2),
    MSt6 = MMod:sub(MSt5, ResultReg, 16 + (?TERM_BOXED_MAP bsr 2) - ?TERM_INTEGER_TAG),
    MSt7 = MMod:if_block(MSt6, {{free, KeysReg}, '&', 1, '!=', 0}, fun(BSt0) ->
        MMod:move_array_element(BSt0, MapReg, ?TERM_MAP_HASH_SIZE_INDEX, ResultReg)
    end),
    MSt8 = MMod:free_native_registers(MSt7, [MapReg]),
    MSt9 = MMod:move_to_vm_register(MSt8, ResultReg, Dest),
    MMod:free_native_registers(MSt9, [ResultReg, Dest]).

op_gc_bif2(
    MMod,
    MSt0,
    FailLabel,
    Live,
    Bif,
    erlang,
    '+',
    {typed, Arg1, {t_integer, Range1}},
    {typed, Arg2, {t_integer, Range2}},
    Dest
) ->
    op_gc_bif2_add(MMod, MSt0, FailLabel, Live, Bif, Arg1, Arg2, Dest, Range1, Range2);
op_gc_bif2(
    MMod, MSt0, FailLabel, Live, Bif, erlang, '+', {typed, Arg1, {t_integer, Range1}}, Arg2, Dest
) when is_integer(Arg2), Arg2 band ?TERM_IMMED_TAG_MASK =:= ?TERM_INTEGER_TAG ->
    % Arg2 is a small integer literal, extract its value and create a range
    Arg2Value = Arg2 bsr 4,
    Range2 = {Arg2Value, Arg2Value},
    op_gc_bif2_add(MMod, MSt0, FailLabel, Live, Bif, Arg1, Arg2, Dest, Range1, Range2);
op_gc_bif2(
    MMod,
    MSt0,
    FailLabel,
    Live,
    Bif,
    erlang,
    '-',
    {typed, Arg1, {t_integer, Range1}},
    {typed, Arg2, {t_integer, Range2}},
    Dest
) ->
    op_gc_bif2_sub(MMod, MSt0, FailLabel, Live, Bif, Arg1, Arg2, Dest, Range1, Range2);
op_gc_bif2(
    MMod, MSt0, FailLabel, Live, Bif, erlang, '-', {typed, Arg1, {t_integer, Range1}}, Arg2, Dest
) when is_integer(Arg2), Arg2 band ?TERM_IMMED_TAG_MASK =:= ?TERM_INTEGER_TAG ->
    % Arg2 is a small integer literal, extract its value and create a range
    Arg2Value = Arg2 bsr 4,
    Range2 = {Arg2Value, Arg2Value},
    op_gc_bif2_sub(MMod, MSt0, FailLabel, Live, Bif, Arg1, Arg2, Dest, Range1, Range2);
% band - both typed integers with range: inline if proven small
op_gc_bif2(
    MMod,
    MSt0,
    FailLabel,
    Live,
    Bif,
    erlang,
    'band',
    {typed, Arg1, {t_integer, Range1}},
    {typed, Arg2, {t_integer, Range2}},
    Dest
) ->
    op_gc_bif2_band(MMod, MSt0, FailLabel, Live, Bif, Arg1, Arg2, Dest, Range1, Range2);
op_gc_bif2(
    MMod,
    MSt0,
    FailLabel,
    Live,
    Bif,
    erlang,
    'band',
    {typed, Arg1, {t_integer, Range1}},
    Arg2,
    Dest
) when is_integer(Arg2), Arg2 band ?TERM_IMMED_TAG_MASK =:= ?TERM_INTEGER_TAG ->
    Arg2Value = Arg2 bsr 4,
    Range2 = {Arg2Value, Arg2Value},
    op_gc_bif2_band(MMod, MSt0, FailLabel, Live, Bif, Arg1, Arg2, Dest, Range1, Range2);
% bor - both typed integers with range: inline if proven small
op_gc_bif2(
    MMod,
    MSt0,
    FailLabel,
    Live,
    Bif,
    erlang,
    'bor',
    {typed, Arg1, {t_integer, Range1}},
    {typed, Arg2, {t_integer, Range2}},
    Dest
) ->
    op_gc_bif2_bor(MMod, MSt0, FailLabel, Live, Bif, Arg1, Arg2, Dest, Range1, Range2);
op_gc_bif2(
    MMod,
    MSt0,
    FailLabel,
    Live,
    Bif,
    erlang,
    'bor',
    {typed, Arg1, {t_integer, Range1}},
    Arg2,
    Dest
) when is_integer(Arg2), Arg2 band ?TERM_IMMED_TAG_MASK =:= ?TERM_INTEGER_TAG ->
    Arg2Value = Arg2 bsr 4,
    Range2 = {Arg2Value, Arg2Value},
    op_gc_bif2_bor(MMod, MSt0, FailLabel, Live, Bif, Arg1, Arg2, Dest, Range1, Range2);
% bxor - both typed integers with range: inline if proven small, XOR zeroes tag
op_gc_bif2(
    MMod,
    MSt0,
    FailLabel,
    Live,
    Bif,
    erlang,
    'bxor',
    {typed, Arg1, {t_integer, Range1}},
    {typed, Arg2, {t_integer, Range2}},
    Dest
) ->
    op_gc_bif2_bxor(MMod, MSt0, FailLabel, Live, Bif, Arg1, Arg2, Dest, Range1, Range2);
op_gc_bif2(
    MMod,
    MSt0,
    FailLabel,
    Live,
    Bif,
    erlang,
    'bxor',
    {typed, Arg1, {t_integer, Range1}},
    Arg2,
    Dest
) when is_integer(Arg2), Arg2 band ?TERM_IMMED_TAG_MASK =:= ?TERM_INTEGER_TAG ->
    Arg2Value = Arg2 bsr 4,
    Range2 = {Arg2Value, Arg2Value},
    op_gc_bif2_bxor(MMod, MSt0, FailLabel, Live, Bif, Arg1, Arg2, Dest, Range1, Range2);
% mul - both typed integers with range: inline if proven small
op_gc_bif2(
    MMod,
    MSt0,
    FailLabel,
    Live,
    Bif,
    erlang,
    '*',
    {typed, Arg1, {t_integer, Range1}},
    {typed, Arg2, {t_integer, Range2}},
    Dest
) ->
    op_gc_bif2_mul(MMod, MSt0, FailLabel, Live, Bif, Arg1, Arg2, Dest, Range1, Range2);
op_gc_bif2(
    MMod,
    MSt0,
    FailLabel,
    Live,
    Bif,
    erlang,
    '*',
    {typed, Arg1, {t_integer, Range1}},
    Arg2,
    Dest
) when is_integer(Arg2), Arg2 band ?TERM_IMMED_TAG_MASK =:= ?TERM_INTEGER_TAG ->
    Arg2Value = Arg2 bsr 4,
    Range2 = {Arg2Value, Arg2Value},
    op_gc_bif2_mul(MMod, MSt0, FailLabel, Live, Bif, Arg1, Arg2, Dest, Range1, Range2);
% div - both typed integers: inline if divisor provably non-zero and result fits
op_gc_bif2(
    MMod,
    MSt0,
    FailLabel,
    Live,
    Bif,
    erlang,
    'div',
    {typed, Arg1, {t_integer, Range1}},
    {typed, Arg2, {t_integer, Range2}},
    Dest
) ->
    op_gc_bif2_div(MMod, MSt0, FailLabel, Live, Bif, Arg1, Arg2, Dest, Range1, Range2);
op_gc_bif2(
    MMod, MSt0, FailLabel, Live, Bif, erlang, 'div', {typed, Arg1, {t_integer, Range1}}, Arg2, Dest
) when is_integer(Arg2), Arg2 band ?TERM_IMMED_TAG_MASK =:= ?TERM_INTEGER_TAG ->
    Arg2Value = Arg2 bsr 4,
    Range2 = {Arg2Value, Arg2Value},
    op_gc_bif2_div(MMod, MSt0, FailLabel, Live, Bif, Arg1, Arg2, Dest, Range1, Range2);
% rem - both typed integers: inline if divisor provably non-zero and result fits
op_gc_bif2(
    MMod,
    MSt0,
    FailLabel,
    Live,
    Bif,
    erlang,
    'rem',
    {typed, Arg1, {t_integer, Range1}},
    {typed, Arg2, {t_integer, Range2}},
    Dest
) ->
    op_gc_bif2_rem(MMod, MSt0, FailLabel, Live, Bif, Arg1, Arg2, Dest, Range1, Range2);
op_gc_bif2(
    MMod, MSt0, FailLabel, Live, Bif, erlang, 'rem', {typed, Arg1, {t_integer, Range1}}, Arg2, Dest
) when is_integer(Arg2), Arg2 band ?TERM_IMMED_TAG_MASK =:= ?TERM_INTEGER_TAG ->
    Arg2Value = Arg2 bsr 4,
    Range2 = {Arg2Value, Arg2Value},
    op_gc_bif2_rem(MMod, MSt0, FailLabel, Live, Bif, Arg1, Arg2, Dest, Range1, Range2);
% bsl - typed integer with literal shift amount: inline if result fits
op_gc_bif2(
    MMod,
    MSt0,
    FailLabel,
    Live,
    Bif,
    erlang,
    'bsl',
    {typed, Arg1, {t_integer, Range1}},
    Arg2,
    Dest
) when is_integer(Arg2), Arg2 band ?TERM_IMMED_TAG_MASK =:= ?TERM_INTEGER_TAG ->
    Arg2Value = Arg2 bsr 4,
    op_gc_bif2_bsl(MMod, MSt0, FailLabel, Live, Bif, Arg1, Arg2, Dest, Range1, Arg2Value);
% bsr - typed integer with literal shift amount: inline if non-negative and small
op_gc_bif2(
    MMod,
    MSt0,
    FailLabel,
    Live,
    Bif,
    erlang,
    'bsr',
    {typed, Arg1, {t_integer, Range1}},
    Arg2,
    Dest
) when is_integer(Arg2), Arg2 band ?TERM_IMMED_TAG_MASK =:= ?TERM_INTEGER_TAG ->
    Arg2Value = Arg2 bsr 4,
    op_gc_bif2_bsr(MMod, MSt0, FailLabel, Live, Bif, Arg1, Arg2, Dest, Range1, Arg2Value);
% Runtime small-integer fast path for + and - on operands not statically known
% to be small. Only when the backend exposes overflow-checked arithmetic and
% both operands are reloadable VM locations/literals (so the fallback can
% re-read them); otherwise the default BIF call.
op_gc_bif2(MMod, MSt0, FailLabel, Live, Bif, erlang, Op, Arg1, Arg2, Dest) when
    (Op =:= '+' orelse Op =:= '-')
->
    op_gc_bif2_addsub_fallback(MMod, MSt0, FailLabel, Live, Bif, Op, Arg1, Arg2, Dest);
% Runtime small-integer fast path for *. Same gating as +/-; the backend
% mul_overflow op computes the tagged product and flags whether it overflowed
% the small-integer range.
op_gc_bif2(MMod, MSt0, FailLabel, Live, Bif, erlang, '*', Arg1, Arg2, Dest) ->
    op_gc_bif2_mul_fallback(MMod, MSt0, FailLabel, Live, Bif, Arg1, Arg2, Dest);
% Runtime small-integer fast path for div/rem by a POSITIVE small-int literal,
% when the dividend's type is not known to be a small integer.
op_gc_bif2(MMod, MSt0, FailLabel, Live, Bif, erlang, Op, Arg1, Arg2, Dest) when
    (Op =:= 'div' orelse Op =:= 'rem'),
    is_integer(Arg2),
    Arg2 band ?TERM_IMMED_TAG_MASK =:= ?TERM_INTEGER_TAG,
    (Arg2 bsr 4) >= 1
->
    BackendOp =
        case Op of
            'div' -> div_;
            'rem' -> rem_
        end,
    %% A power-of-two divisor is strength-reduced to shifts, so the fast path
    %% applies whether or not the backend has a hardware divide.
    IsPow2 = pow2_divisor_shift(Arg2 bsr 4, MMod) =/= error,
    case (IsPow2 orelse MMod:supports_div(MSt0)) andalso addsub_fastpath_reloadable(Arg1) of
        true ->
            op_gc_bif2_divrem_lit_runtime(
                MMod, MSt0, FailLabel, Live, Bif, BackendOp, Arg1, Arg2, Dest
            );
        false ->
            op_gc_bif2_default(MMod, MSt0, FailLabel, Live, Bif, unwrap_typed(Arg1), Arg2, Dest)
    end;
% Runtime small-integer fast path for bsl/bsr by a small non-negative literal
% shift, when the operand's type is not statically known. The tag check is
% inline; bsr can never leave the small range so its body is 3 ALU ops, and
% bsl gets a shift-back overflow check with the BIF as fallback.
op_gc_bif2(MMod, MSt0, FailLabel, Live, Bif, erlang, Op, Arg1, Arg2, Dest) when
    (Op =:= 'bsl' orelse Op =:= 'bsr'),
    is_integer(Arg2),
    Arg2 band ?TERM_IMMED_TAG_MASK =:= ?TERM_INTEGER_TAG,
    (Arg2 bsr 4) >= 1,
    (Arg2 bsr 4) =< 59
->
    case MMod:word_size() =:= 8 andalso addsub_fastpath_reloadable(Arg1) of
        true ->
            op_gc_bif2_shift_lit_runtime(MMod, MSt0, FailLabel, Live, Bif, Op, Arg1, Arg2, Dest);
        false ->
            op_gc_bif2_default(MMod, MSt0, FailLabel, Live, Bif, unwrap_typed(Arg1), Arg2, Dest)
    end;
% Runtime small-integer fast path for bsl/bsr by a runtime amount.
op_gc_bif2(MMod, MSt0, FailLabel, Live, Bif, erlang, Op, Arg1, Arg2, Dest) when
    Op =:= 'bsl' orelse Op =:= 'bsr'
->
    op_gc_bif2_shift_reg_fallback(MMod, MSt0, FailLabel, Live, Bif, Op, Arg1, Arg2, Dest);
% Default case
op_gc_bif2(
    MMod, MSt0, FailLabel, Live, Bif, _Module, _Function, {typed, Arg1, _}, {typed, Arg2, _}, Dest
) ->
    op_gc_bif2_default(MMod, MSt0, FailLabel, Live, Bif, Arg1, Arg2, Dest);
op_gc_bif2(MMod, MSt0, FailLabel, Live, Bif, _Module, _Function, {typed, Arg1, _}, Arg2, Dest) ->
    op_gc_bif2_default(MMod, MSt0, FailLabel, Live, Bif, Arg1, Arg2, Dest);
op_gc_bif2(MMod, MSt0, FailLabel, Live, Bif, _Module, _Function, Arg1, {typed, Arg2, _}, Dest) ->
    op_gc_bif2_default(MMod, MSt0, FailLabel, Live, Bif, Arg1, Arg2, Dest);
op_gc_bif2(MMod, MSt0, FailLabel, Live, Bif, _Module, _Function, Arg1, Arg2, Dest) ->
    op_gc_bif2_default(MMod, MSt0, FailLabel, Live, Bif, Arg1, Arg2, Dest).

%% Runtime small-integer fast-path dispatch for + and -, used both when no
%% compile-time type information is available and when the range-based
%% inlining could not prove the absence of overflow (e.g. an unbounded
%% t_integer range). Backends with flag-based overflow detection
%% (aarch64/x86_64/arm32/armv6m) implement add_overflow/3; flagless backends
%% (riscv/wasm/xtensa) implement add_overflow_check/3. Without either, or with
%% non-reloadable operands, fall back to the plain BIF call.
%% `Lit + X` is commutative: normalize to `X + Lit` so the literal fast
%% path below applies (OTP only guarantees literal-second for is_eq_exact,
%% not for gc_bifs — `1 + f(N)` compiles with the literal first).
op_gc_bif2_addsub_fallback(MMod, MSt0, FailLabel, Live, Bif, '+', Arg1, Arg2, Dest) when
    is_integer(Arg1), not is_integer(Arg2)
->
    op_gc_bif2_addsub_fallback(MMod, MSt0, FailLabel, Live, Bif, '+', Arg2, Arg1, Dest);
op_gc_bif2_addsub_fallback(MMod, MSt0, FailLabel, Live, Bif, Op, Arg1, Arg2, Dest) ->
    LitImmediate =
        is_integer(Arg2) andalso
            (Arg2 band ?TERM_IMMED_TAG_MASK) =:= ?TERM_INTEGER_TAG andalso
            abs(Arg2 - ?TERM_INTEGER_TAG) =< 4095 andalso
            erlang:function_exported(MMod, allocate_frame_fast, 2),
    case
        LitImmediate andalso addsub_fastpath_reloadable(Arg1) andalso
            erlang:function_exported(MMod, add_overflow, 3)
    of
        true ->
            %% Literal operand: statically a small int (no tag check) whose
            %% stripped value fits an immediate adds/subs — one flag-setting
            %% ALU op instead of load+check+strip+reg-op.
            op_gc_bif2_addsub_lit_runtime(MMod, MSt0, FailLabel, Live, Bif, Op, Arg1, Arg2, Dest);
        false ->
            op_gc_bif2_addsub_fallback0(MMod, MSt0, FailLabel, Live, Bif, Op, Arg1, Arg2, Dest)
    end.

op_gc_bif2_addsub_fallback0(MMod, MSt0, FailLabel, Live, Bif, Op, Arg1, Arg2, Dest) ->
    Reloadable = addsub_fastpath_reloadable(Arg1) andalso addsub_fastpath_reloadable(Arg2),
    case Reloadable andalso erlang:function_exported(MMod, add_overflow, 3) of
        true ->
            op_gc_bif2_addsub_runtime(MMod, MSt0, FailLabel, Live, Bif, Op, Arg1, Arg2, Dest);
        false ->
            case Reloadable andalso erlang:function_exported(MMod, add_overflow_check, 3) of
                true ->
                    op_gc_bif2_addsub_runtime_nf(
                        MMod, MSt0, FailLabel, Live, Bif, Op, Arg1, Arg2, Dest
                    );
                false ->
                    op_gc_bif2_default(
                        MMod,
                        MSt0,
                        FailLabel,
                        Live,
                        Bif,
                        unwrap_typed(Arg1),
                        unwrap_typed(Arg2),
                        Dest
                    )
            end
    end.

%% Same dispatch for *: runtime fast path if the backend supports it,
%% plain BIF call otherwise.
op_gc_bif2_mul_fallback(MMod, MSt0, FailLabel, Live, Bif, Arg1, Arg2, Dest) ->
    Reloadable = addsub_fastpath_reloadable(Arg1) andalso addsub_fastpath_reloadable(Arg2),
    case Reloadable andalso erlang:function_exported(MMod, mul_overflow, 3) of
        true ->
            op_gc_bif2_mul_runtime(MMod, MSt0, FailLabel, Live, Bif, Arg1, Arg2, Dest);
        false ->
            case Reloadable andalso erlang:function_exported(MMod, mul_overflow_check, 3) of
                true ->
                    op_gc_bif2_mul_runtime_nf(MMod, MSt0, FailLabel, Live, Bif, Arg1, Arg2, Dest);
                false ->
                    op_gc_bif2_default(
                        MMod,
                        MSt0,
                        FailLabel,
                        Live,
                        Bif,
                        unwrap_typed(Arg1),
                        unwrap_typed(Arg2),
                        Dest
                    )
            end
    end.

op_gc_bif2_default(MMod, MSt0, FailLabel, Live, Bif, Arg1, Arg2, Dest) ->
    op_gc_bif2_default(MMod, MSt0, FailLabel, Live, Bif, Arg1, Arg2, Dest, offset).

op_gc_bif2_default(MMod, MSt0, FailLabel, Live, Bif, Arg1, Arg2, Dest, SiteOffset) ->
    {MSt3, FuncPtr} = resolve_gcbif_func_ptr(MMod, MSt0, Live, Bif),
    {MSt4, ResultReg} = MMod:call_func_ptr(MSt3, {free, FuncPtr}, [
        ctx, FailLabel, live_roots(Live), {free, Arg1}, {free, Arg2}
    ]),
    bif_faillabel_test(FailLabel, MMod, MSt4, {free, ResultReg}, {free, Dest}, SiteOffset).

%% Whether the cold arm of a small-integer fast path can be moved out of line.
%% Needs a backend that can defer a block to the module tail and that can branch
%% to a label on a condition, and a destination the outlined block can still
%% address (an extended register lives in a native register the block no longer
%% has).
outline_cold_arm(MMod, Dest) ->
    (element(1, Dest) =:= x_reg orelse element(1, Dest) =:= y_reg) andalso
        erlang:function_exported(MMod, add_deferred_stub, 2).

%% Emit a fast path whose cold arm lives at the module tail.
%%
%% HotFn is given a `Cold' label to branch to; every condition that selects the
%% cold arm becomes one forward branch, so the block is emitted once however
%% many of them there are (a two-operand small-integer test has three: two tag
%% checks and the overflow check). ColdFn's block runs there and branches back
%% to the join.
%%
%% The block is entered with a fresh register state, so it must not depend on
%% anything the hot path loaded -- it re-reads its operands from their VM
%% registers, which is what the reloadable test above guarantees. Both arms
%% leave every native register free, and the join label invalidates the register
%% cache, which is what merging an arm that called a BIF used to yield anyway.
outlined_cold_arm(MMod, MSt0, ColdFn, HotFn) ->
    JoinRef = make_ref(),
    SiteOffset = site_offset(MMod, MSt0),
    {MSt1, ColdRef} = MMod:add_deferred_stub(MSt0, fun(BSt0) ->
        MMod:jump_to_label(ColdFn(BSt0, SiteOffset), JoinRef)
    end),
    MSt2 = HotFn(MSt1, ColdRef),
    MMod:add_label(MSt2, JoinRef).

%% An operand is "reloadable" for the add/sub fast path if its source can be
%% read again (for the BIF fallback) after we have loaded it: VM registers and
%% small-integer literals qualify; transient {free, _} temporaries do not.
addsub_fastpath_reloadable({typed, Arg, _}) -> addsub_fastpath_reloadable(Arg);
addsub_fastpath_reloadable({x_reg, _}) -> true;
addsub_fastpath_reloadable({y_reg, _}) -> true;
addsub_fastpath_reloadable(Arg) when is_integer(Arg) -> true;
addsub_fastpath_reloadable(_) -> false.

%% Runtime small-integer fast path for + / -. See the dispatch clause above.
%% Register ownership: R1/R2 hold the loaded operands and are freed on EVERY
%% path exactly once (so the if_else_block merge is consistent). The inline
%% computation uses private copies (Res/Tmp) freed within the inline path. The
%% fallback re-reads the original VM operands (Arg1/Arg2 are reloadable).
%%
%% Correctness of the tagged arithmetic: small ints are (v << 4) |
%% TERM_INTEGER_TAG. Strip the second operand's tag and add/subtract into a copy
%% of the first (which keeps its tag), giving a correctly tagged result. Signed
%% overflow of the tagged op (V flag) occurs exactly when the untagged result
%% leaves the small-integer range, selecting the bignum fallback.
op_gc_bif2_addsub_runtime(MMod, MSt0, FailLabel, Live, Bif, Op, Arg1, Arg2, Dest) ->
    UArg1 = unwrap_typed(Arg1),
    UArg2 = unwrap_typed(Arg2),
    case outline_cold_arm(MMod, Dest) of
        true ->
            outlined_cold_arm(
                MMod,
                MSt0,
                fun(CSt, Site) ->
                    op_gc_bif2_default(
                        MMod, CSt, FailLabel, Live, Bif, UArg1, UArg2, Dest, Site
                    )
                end,
                fun(HSt0, Cold) ->
                    op_gc_bif2_addsub_hot(MMod, HSt0, Op, UArg1, UArg2, Dest, Cold)
                end
            );
        false ->
            op_gc_bif2_addsub_runtime_inline(
                MMod, MSt0, FailLabel, Live, Bif, Op, UArg1, UArg2, Dest
            )
    end.

%% Hot arm of the runtime + / - fast path.
%%
%% A backend that can fold the two tag tests and the overflow test into a single
%% branch (addsub_smallint_fused) gets that form: the operands are only read, so
%% no unaliasing copy is needed either. Otherwise the tests are three separate
%% branches to the same cold arm, computing in place on the tagged first operand
%% (see the correctness note above).
op_gc_bif2_addsub_hot(MMod, MSt0, Op, UArg1, UArg2, Dest, Cold) ->
    case erlang:function_exported(MMod, addsub_smallint_fused, 4) of
        true ->
            {MSt1, R1} = MMod:move_to_native_register(MSt0, UArg1),
            {MSt2, R2} = MMod:move_to_native_register(MSt1, UArg2),
            {MSt3, Res} = MMod:addsub_smallint_fused(MSt2, Op, R1, R2),
            MSt4 = MMod:free_native_registers(MSt3, [R1, R2]),
            MSt5 = cond_jump_to_label(smallint_fused_fail, Cold, MMod, MSt4),
            MSt6 = MMod:move_to_vm_register(MSt5, Res, Dest),
            MMod:free_native_registers(MSt6, [Res, Dest]);
        false ->
            op_gc_bif2_addsub_hot_split(MMod, MSt0, Op, UArg1, UArg2, Dest, Cold)
    end.

op_gc_bif2_addsub_hot_split(MMod, MSt0, Op, UArg1, UArg2, Dest, Cold) ->
    {MSt1, R1} = MMod:move_to_native_register(MSt0, UArg1),
    {MSt2a, R2a} = MMod:move_to_native_register(MSt1, UArg2),
    {MSt2, R2} =
        case R2a of
            R1 -> MMod:copy_to_native_register(MSt2a, R2a);
            _ -> {MSt2a, R2a}
        end,
    MSt4 = both_small_ints_or_jump(MMod, MSt2, R1, R2, Cold),
    {MSt5, TmpS} = MMod:and_(MSt4, {free, R2}, bnot (?TERM_IMMED_TAG_MASK)),
    MSt6 =
        case Op of
            '+' -> MMod:add_overflow(MSt5, R1, TmpS);
            '-' -> MMod:sub_overflow(MSt5, R1, TmpS)
        end,
    MSt7 = MMod:free_native_registers(MSt6, [TmpS]),
    MSt8 = cond_jump_to_label(overflow_set, Cold, MMod, MSt7),
    MSt9 = MMod:move_to_vm_register(MSt8, R1, Dest),
    MMod:free_native_registers(MSt9, [R1, Dest]).

%% One test for both tags instead of one each: TERM_INTEGER_TAG is all ones
%% in the tag field, so `R1 band R2' has a full tag field exactly when both
%% operands do, and no other term type has one. Backends without conditional
%% execution still get one branch here rather than two.
%% Reg1 and Reg2 are left untouched.
both_small_ints_or_jump(MMod, MSt0, Reg1, Reg2, Label) ->
    {MSt1, Folded0} = MMod:copy_to_native_register(MSt0, Reg1),
    {MSt2, Folded} = MMod:and_(MSt1, {free, Folded0}, Reg2),
    cond_jump_to_label(
        {{free, Folded}, '&', ?TERM_IMMED_TAG_MASK, '!=', ?TERM_INTEGER_TAG}, Label, MMod, MSt2
    ).

%% Interleaved form, for backends without deferred blocks: the fallback is
%% emitted at each of the three sites that select it.
op_gc_bif2_addsub_runtime_inline(MMod, MSt0, FailLabel, Live, Bif, Op, UArg1, UArg2, Dest) ->
    {MSt1, R1} = MMod:move_to_native_register(MSt0, UArg1),
    {MSt2a, R2a} = MMod:move_to_native_register(MSt1, UArg2),
    %% When both operands are the same VM location (e.g. `B + B`), the second
    %% move returns the same cached native register as the first; the in-place
    %% tag-strip/arith below would then corrupt the shared register (producing
    %% an untagged result). Compute on an unaliased copy instead.
    {MSt2, R2} =
        case R2a of
            R1 -> MMod:copy_to_native_register(MSt2a, R2a);
            _ -> {MSt2a, R2a}
        end,
    %% Free the loaded operand registers, then re-read the originals for the BIF.
    Fallback = fun(BSt0) ->
        BSt1 = MMod:free_native_registers(BSt0, [R1, R2]),
        op_gc_bif2_default(MMod, BSt1, FailLabel, Live, Bif, UArg1, UArg2, Dest)
    end,
    MMod:if_else_block(
        MSt2,
        {R1, '&', ?TERM_IMMED_TAG_MASK, '!=', ?TERM_INTEGER_TAG},
        Fallback,
        fun(BSt0) ->
            MMod:if_else_block(
                BSt0,
                {R2, '&', ?TERM_IMMED_TAG_MASK, '!=', ?TERM_INTEGER_TAG},
                Fallback,
                fun(BSt1) ->
                    %% Compute in place into R1 so the result ends up in the
                    %% same register the non-fast path would use (downstream
                    %% code may read the result register directly). Strip
                    %% operand 2's tag in place with {free, R2}: this both frees
                    %% R2 and invalidates any VM-location it was caching. That
                    %% invalidation is essential when Arg2 aliases Dest (e.g.
                    %% `X = A - X`): once the result overwrites Dest, R2 would
                    %% otherwise stay cached as that VM register while holding
                    %% the stale pre-op value, and a later read would pick it up.
                    %% R1 keeps its tag so the result is correctly tagged. On
                    %% overflow R1 is clobbered, but the fallback re-reads the
                    %% original VM operands (it does not need R1/R2's values).
                    {BSt3, TmpS} = MMod:and_(BSt1, {free, R2}, bnot (?TERM_IMMED_TAG_MASK)),
                    BSt4 =
                        case Op of
                            '+' -> MMod:add_overflow(BSt3, R1, TmpS);
                            '-' -> MMod:sub_overflow(BSt3, R1, TmpS)
                        end,
                    BSt5 = MMod:free_native_registers(BSt4, [TmpS]),
                    MMod:if_else_block(
                        BSt5,
                        overflow_set,
                        %% Overflow: R1 clobbered; fallback re-reads VM operands.
                        Fallback,
                        %% In range: R1 holds the tagged result; store to Dest.
                        fun(NSt0) ->
                            NSt1 = MMod:move_to_vm_register(NSt0, R1, Dest),
                            MMod:free_native_registers(NSt1, [R1, Dest])
                        end
                    )
                end
            )
        end
    ).

%% Literal-operand variant of op_gc_bif2_addsub_runtime: Arg2 is a tagged
%% small-int literal, so its tag check disappears and the tag-preserving
%% delta (value * 16) folds into one immediate adds/subs on the tagged Arg1.
op_gc_bif2_addsub_lit_runtime(MMod, MSt0, FailLabel, Live, Bif, Op, Arg1, Arg2Tagged, Dest) ->
    UArg1 = unwrap_typed(Arg1),
    Delta0 = Arg2Tagged - ?TERM_INTEGER_TAG,
    {EffOp, Mag} =
        case Op of
            '+' when Delta0 >= 0 -> {add, Delta0};
            '+' -> {sub, -Delta0};
            '-' when Delta0 >= 0 -> {sub, Delta0};
            '-' -> {add, -Delta0}
        end,
    case outline_cold_arm(MMod, Dest) of
        true ->
            outlined_cold_arm(
                MMod,
                MSt0,
                fun(CSt, Site) ->
                    op_gc_bif2_default(
                        MMod, CSt, FailLabel, Live, Bif, UArg1, Arg2Tagged, Dest, Site
                    )
                end,
                fun(HSt0, Cold) ->
                    {HSt1, R1} = MMod:move_to_native_register(HSt0, UArg1),
                    HSt2 = cond_jump_to_label(
                        {R1, '&', ?TERM_IMMED_TAG_MASK, '!=', ?TERM_INTEGER_TAG},
                        Cold,
                        MMod,
                        HSt1
                    ),
                    HSt3 =
                        case EffOp of
                            add -> MMod:add_overflow(HSt2, R1, Mag);
                            sub -> MMod:sub_overflow(HSt2, R1, Mag)
                        end,
                    HSt4 = cond_jump_to_label(overflow_set, Cold, MMod, HSt3),
                    HSt5 = MMod:move_to_vm_register(HSt4, R1, Dest),
                    MMod:free_native_registers(HSt5, [R1, Dest])
                end
            );
        false ->
            op_gc_bif2_addsub_lit_runtime_inline(
                MMod, MSt0, FailLabel, Live, Bif, EffOp, Mag, UArg1, Arg2Tagged, Dest
            )
    end.

op_gc_bif2_addsub_lit_runtime_inline(
    MMod, MSt0, FailLabel, Live, Bif, EffOp, Mag, UArg1, Arg2Tagged, Dest
) ->
    {MSt1, R1} = MMod:move_to_native_register(MSt0, UArg1),
    Fallback = fun(BSt0) ->
        BSt1 = MMod:free_native_registers(BSt0, [R1]),
        op_gc_bif2_default(MMod, BSt1, FailLabel, Live, Bif, UArg1, Arg2Tagged, Dest)
    end,
    MMod:if_else_block(
        MSt1,
        {R1, '&', ?TERM_IMMED_TAG_MASK, '!=', ?TERM_INTEGER_TAG},
        Fallback,
        fun(BSt0) ->
            BSt1 =
                case EffOp of
                    add -> MMod:add_overflow(BSt0, R1, Mag);
                    sub -> MMod:sub_overflow(BSt0, R1, Mag)
                end,
            MMod:if_else_block(
                BSt1,
                overflow_set,
                %% Overflow: R1 clobbered; fallback re-reads the VM operand.
                Fallback,
                fun(NSt0) ->
                    NSt1 = MMod:move_to_vm_register(NSt0, R1, Dest),
                    MMod:free_native_registers(NSt1, [R1, Dest])
                end
            )
        end
    ).

%% Flagless variant of op_gc_bif2_addsub_runtime for backends without hardware
%% condition flags (riscv/wasm/xtensa). add_overflow_check/sub_overflow_check
%% leave the result shifted into the value field of R1 (untagged) and return a
%% CheckReg that is nonzero iff the result left the small-integer range; the
%% overflow is then branched on with the existing {CheckReg, '!=', 0} condition.
op_gc_bif2_addsub_runtime_nf(MMod, MSt0, FailLabel, Live, Bif, Op, Arg1, Arg2, Dest) ->
    UArg1 = unwrap_typed(Arg1),
    UArg2 = unwrap_typed(Arg2),
    case outline_cold_arm(MMod, Dest) of
        true ->
            outlined_cold_arm(
                MMod,
                MSt0,
                fun(CSt, Site) ->
                    op_gc_bif2_default(
                        MMod, CSt, FailLabel, Live, Bif, UArg1, UArg2, Dest, Site
                    )
                end,
                fun(HSt0, Cold) ->
                    op_gc_bif2_addsub_hot_nf(MMod, HSt0, Op, UArg1, UArg2, Dest, Cold)
                end
            );
        false ->
            op_gc_bif2_addsub_runtime_nf_inline(
                MMod, MSt0, FailLabel, Live, Bif, Op, UArg1, UArg2, Dest
            )
    end.

%% Hot arm of the flagless runtime + / - fast path (see the flag-based
%% op_gc_bif2_addsub_hot): the overflow check is a computed value rather than a
%% flag, so it becomes one more branch to the same outlined cold arm.
op_gc_bif2_addsub_hot_nf(MMod, MSt0, Op, UArg1, UArg2, Dest, Cold) ->
    {MSt1, R1} = MMod:move_to_native_register(MSt0, UArg1),
    {MSt2a, R2a} = MMod:move_to_native_register(MSt1, UArg2),
    {MSt2, R2} =
        case R2a of
            R1 -> MMod:copy_to_native_register(MSt2a, R2a);
            _ -> {MSt2a, R2a}
        end,
    MSt4 = both_small_ints_or_jump(MMod, MSt2, R1, R2, Cold),
    {MSt5, CheckReg} =
        case Op of
            '+' -> MMod:add_overflow_check(MSt4, R1, R2);
            '-' -> MMod:sub_overflow_check(MSt4, R1, R2)
        end,
    MSt6 = cond_jump_to_label({{free, CheckReg}, '!=', 0}, Cold, MMod, MSt5),
    MSt7 = MMod:or_(MSt6, R1, ?TERM_INTEGER_TAG),
    MSt8 = MMod:move_to_vm_register(MSt7, R1, Dest),
    MMod:free_native_registers(MSt8, [R1, R2, Dest]).

op_gc_bif2_addsub_runtime_nf_inline(MMod, MSt0, FailLabel, Live, Bif, Op, UArg1, UArg2, Dest) ->
    {MSt1, R1} = MMod:move_to_native_register(MSt0, UArg1),
    {MSt2a, R2a} = MMod:move_to_native_register(MSt1, UArg2),
    %% When both operands are the same VM location (e.g. `B + B`), the second
    %% move returns the same cached native register as the first; the in-place
    %% tag-strip/arith below would then corrupt the shared register (producing
    %% an untagged result). Compute on an unaliased copy instead.
    {MSt2, R2} =
        case R2a of
            R1 -> MMod:copy_to_native_register(MSt2a, R2a);
            _ -> {MSt2a, R2a}
        end,
    Fallback = fun(BSt0) ->
        BSt1 = MMod:free_native_registers(BSt0, [R1, R2]),
        op_gc_bif2_default(MMod, BSt1, FailLabel, Live, Bif, UArg1, UArg2, Dest)
    end,
    MMod:if_else_block(
        MSt2,
        {R1, '&', ?TERM_IMMED_TAG_MASK, '!=', ?TERM_INTEGER_TAG},
        Fallback,
        fun(BSt0) ->
            MMod:if_else_block(
                BSt0,
                {R2, '&', ?TERM_IMMED_TAG_MASK, '!=', ?TERM_INTEGER_TAG},
                Fallback,
                fun(BSt1) ->
                    %% R1 := (R1 Op R2) shifted into the value field (untagged);
                    %% CheckReg != 0 iff the result overflows the small range.
                    {BSt2, CheckReg} =
                        case Op of
                            '+' -> MMod:add_overflow_check(BSt1, R1, R2);
                            '-' -> MMod:sub_overflow_check(BSt1, R1, R2)
                        end,
                    MMod:if_else_block(
                        BSt2,
                        {{free, CheckReg}, '!=', 0},
                        %% Overflow: R1 clobbered; fallback re-reads VM operands.
                        Fallback,
                        %% In range: add the small-integer tag and store to Dest.
                        fun(NSt0) ->
                            NSt1 = MMod:or_(NSt0, R1, ?TERM_INTEGER_TAG),
                            NSt2 = MMod:move_to_vm_register(NSt1, R1, Dest),
                            MMod:free_native_registers(NSt2, [R1, R2, Dest])
                        end
                    )
                end
            )
        end
    ).

%% Flagless variant of op_gc_bif2_mul_runtime (riscv: has a high-multiply).
%% mul_overflow_check leaves the product shifted into the value field of R1
%% (untagged) and returns CheckReg != 0 iff it overflowed the small range.
op_gc_bif2_mul_runtime_nf(MMod, MSt0, FailLabel, Live, Bif, Arg1, Arg2, Dest) ->
    UArg1 = unwrap_typed(Arg1),
    UArg2 = unwrap_typed(Arg2),
    {MSt1, R1} = MMod:move_to_native_register(MSt0, UArg1),
    {MSt2a, R2a} = MMod:move_to_native_register(MSt1, UArg2),
    %% When both operands are the same VM location (e.g. `B + B`), the second
    %% move returns the same cached native register as the first; the in-place
    %% tag-strip/arith below would then corrupt the shared register (producing
    %% an untagged result). Compute on an unaliased copy instead.
    {MSt2, R2} =
        case R2a of
            R1 -> MMod:copy_to_native_register(MSt2a, R2a);
            _ -> {MSt2a, R2a}
        end,
    Fallback = fun(BSt0) ->
        BSt1 = MMod:free_native_registers(BSt0, [R1, R2]),
        op_gc_bif2_default(MMod, BSt1, FailLabel, Live, Bif, UArg1, UArg2, Dest)
    end,
    MMod:if_else_block(
        MSt2,
        {R1, '&', ?TERM_IMMED_TAG_MASK, '!=', ?TERM_INTEGER_TAG},
        Fallback,
        fun(BSt0) ->
            MMod:if_else_block(
                BSt0,
                {R2, '&', ?TERM_IMMED_TAG_MASK, '!=', ?TERM_INTEGER_TAG},
                Fallback,
                fun(BSt1) ->
                    {BSt2, CheckReg} = MMod:mul_overflow_check(BSt1, R1, R2),
                    MMod:if_else_block(
                        BSt2,
                        {{free, CheckReg}, '!=', 0},
                        Fallback,
                        fun(NSt0) ->
                            NSt1 = MMod:or_(NSt0, R1, ?TERM_INTEGER_TAG),
                            NSt2 = MMod:move_to_vm_register(NSt1, R1, Dest),
                            MMod:free_native_registers(NSt2, [R1, R2, Dest])
                        end
                    )
                end
            )
        end
    ).

%% Runtime small-integer fast path for *. Mirrors op_gc_bif2_addsub_runtime:
%% load both operands, check both small, then mul_overflow computes the tagged
%% product in place in R1 and flags whether it overflowed the small range. On
%% overflow R1 is clobbered, so the fallback re-reads the original VM operands.
op_gc_bif2_mul_runtime(MMod, MSt0, FailLabel, Live, Bif, Arg1, Arg2, Dest) ->
    UArg1 = unwrap_typed(Arg1),
    UArg2 = unwrap_typed(Arg2),
    {MSt1, R1} = MMod:move_to_native_register(MSt0, UArg1),
    {MSt2a, R2a} = MMod:move_to_native_register(MSt1, UArg2),
    %% When both operands are the same VM location (e.g. `B + B`), the second
    %% move returns the same cached native register as the first; the in-place
    %% tag-strip/arith below would then corrupt the shared register (producing
    %% an untagged result). Compute on an unaliased copy instead.
    {MSt2, R2} =
        case R2a of
            R1 -> MMod:copy_to_native_register(MSt2a, R2a);
            _ -> {MSt2a, R2a}
        end,
    Fallback = fun(BSt0) ->
        BSt1 = MMod:free_native_registers(BSt0, [R1, R2]),
        op_gc_bif2_default(MMod, BSt1, FailLabel, Live, Bif, UArg1, UArg2, Dest)
    end,
    MMod:if_else_block(
        MSt2,
        {R1, '&', ?TERM_IMMED_TAG_MASK, '!=', ?TERM_INTEGER_TAG},
        Fallback,
        fun(BSt0) ->
            MMod:if_else_block(
                BSt0,
                {R2, '&', ?TERM_IMMED_TAG_MASK, '!=', ?TERM_INTEGER_TAG},
                Fallback,
                fun(BSt1) ->
                    %% R1 = (R1 * R2) shifted into the value field (not yet
                    %% tagged); flags set so mul_overflow_set is true iff the
                    %% product does not fit in a small integer.
                    BSt2 = MMod:mul_overflow(BSt1, R1, R2),
                    MMod:if_else_block(
                        BSt2,
                        mul_overflow_set,
                        %% Overflow: R1 clobbered; fallback re-reads VM operands.
                        Fallback,
                        %% In range: add the small-integer tag, store to Dest.
                        fun(NSt0) ->
                            NSt1 = MMod:or_(NSt0, R1, ?TERM_INTEGER_TAG),
                            NSt2 = MMod:move_to_vm_register(NSt1, R1, Dest),
                            MMod:free_native_registers(NSt2, [R1, R2, Dest])
                        end
                    )
                end
            )
        end
    ).

%% Runtime small-integer fast path for `div'/`rem' by a positive small-int
%% literal Arg2Tagged. If the dividend is a small integer, untag it IN PLACE in
%% R1, do the native signed div/rem by the (untagged) literal divisor, re-tag in
%% place, and store to Dest. The result is left in R1 (the register the
%% non-fast path would use) so downstream code that reads the result register
%% directly sees the right value. On the not-small path R1 is untouched and the
%% BIF re-reads the original VM dividend (so the positive literal divisor still
%% guarantees no divide-by-zero / MIN-by-(-1) overflow on the small path).
op_gc_bif2_divrem_lit_runtime(MMod, MSt0, FailLabel, Live, Bif, BackendOp, Arg1, Arg2Tagged, Dest) ->
    UArg1 = unwrap_typed(Arg1),
    DivisorValue = Arg2Tagged bsr 4,
    case outline_cold_arm(MMod, Dest) of
        true ->
            outlined_cold_arm(
                MMod,
                MSt0,
                fun(CSt, Site) ->
                    op_gc_bif2_default(
                        MMod, CSt, FailLabel, Live, Bif, UArg1, Arg2Tagged, Dest, Site
                    )
                end,
                fun(HSt0, Cold) ->
                    {HSt1, R1} = MMod:move_to_native_register(HSt0, UArg1),
                    HSt2 = cond_jump_to_label(
                        {R1, '&', ?TERM_IMMED_TAG_MASK, '!=', ?TERM_INTEGER_TAG},
                        Cold,
                        MMod,
                        HSt1
                    ),
                    divrem_lit_smallint_body(MMod, HSt2, BackendOp, R1, DivisorValue, Dest)
                end
            );
        false ->
            op_gc_bif2_divrem_lit_runtime_inline(
                MMod, MSt0, FailLabel, Live, Bif, BackendOp, UArg1, Arg2Tagged, DivisorValue, Dest
            )
    end.

%% Untag the dividend in place, divide by the literal, re-tag into Dest.
%% A power-of-two divisor is strength-reduced to shifts (see
%% divrem_lit_pow2_body): the dividend's sign is unknown here, so the hardware
%% divide is otherwise the only correct form, and on x86_64 that is a 64-bit
%% idiv (tens of cycles) bracketed by a push/pop of rdx.
divrem_lit_smallint_body(MMod, MSt0, BackendOp, R1, DivisorValue, Dest) ->
    case pow2_divisor_shift(DivisorValue, MMod) of
        {ok, Shift} ->
            divrem_lit_pow2_body(MMod, MSt0, BackendOp, R1, Shift, Dest);
        error ->
            divrem_lit_divide_body(MMod, MSt0, BackendOp, R1, DivisorValue, Dest)
    end.

%% A positive power-of-two literal divisor, small enough that the bias shift
%% below stays within the word and the rem mask stays a 32-bit immediate.
pow2_divisor_shift(DivisorValue, MMod) when
    is_integer(DivisorValue), DivisorValue >= 2, DivisorValue band (DivisorValue - 1) =:= 0
->
    Shift = log2_pow2(DivisorValue),
    case Shift =< min(31, MMod:word_size() * 8 - 5) of
        true -> {ok, Shift};
        false -> error
    end;
pow2_divisor_shift(_DivisorValue, _MMod) ->
    error.

%% `div'/`rem' by 2^Shift without a hardware divide, for a dividend of unknown
%% sign. An arithmetic shift floors while Erlang's `div' truncates toward zero,
%% so a negative dividend is biased by 2^Shift-1 first:
%%
%%   Bias = (V bsr (Bits-1)) bsr-logical (Bits-Shift)   % 2^Shift-1 iff V < 0
%%   div:  (V + Bias) bsr Shift
%%   rem:  V - ((V + Bias) band bnot (2^Shift-1))
%%
%% (-7 div 2 = -3 and -7 rem 2 = -1, matching the BIF the cold arm calls.)
divrem_lit_pow2_body(MMod, MSt0, BackendOp, R1, Shift, Dest) ->
    Bits = MMod:word_size() * 8,
    {MSt1, V} = MMod:shift_right_arith(MSt0, {free, R1}, 4),
    {MSt2, Sign0} = MMod:copy_to_native_register(MSt1, V),
    {MSt3, Sign1} = MMod:shift_right_arith(MSt2, {free, Sign0}, Bits - 1),
    {MSt4, Bias} = MMod:shift_right(MSt3, {free, Sign1}, Bits - Shift),
    case BackendOp of
        div_ ->
            MSt5 = MMod:add(MSt4, V, Bias),
            MSt6 = MMod:free_native_registers(MSt5, [Bias]),
            {MSt7, Quotient} = MMod:shift_right_arith(MSt6, {free, V}, Shift),
            MSt8 = divrem_lit_retag(MMod, MSt7, Quotient, Dest),
            MMod:free_native_registers(MSt8, [V]);
        rem_ ->
            {MSt5, Trunc0} = MMod:copy_to_native_register(MSt4, V),
            MSt6 = MMod:add(MSt5, Trunc0, Bias),
            MSt7 = MMod:free_native_registers(MSt6, [Bias]),
            %% (V + Bias) band bnot (2^Shift-1) is the quotient shifted back up,
            %% so subtracting it from V leaves the remainder.
            {MSt8, Trunc} = MMod:and_(MSt7, {free, Trunc0}, bnot ((1 bsl Shift) - 1)),
            MSt9 = MMod:sub(MSt8, V, Trunc),
            MSt10 = MMod:free_native_registers(MSt9, [Trunc]),
            divrem_lit_retag(MMod, MSt10, V, Dest)
    end.

divrem_lit_retag(MMod, MSt0, Reg, Dest) ->
    MSt1 = MMod:shift_left(MSt0, Reg, 4),
    MSt2 = tag_to_vm_register(MMod, MSt1, Reg, ?TERM_INTEGER_TAG, Dest),
    MMod:free_native_registers(MSt2, [Dest]).

divrem_lit_divide_body(MMod, MSt0, BackendOp, R1, DivisorValue, Dest) ->
    {MSt1, R1} = MMod:shift_right_arith(MSt0, {free, R1}, 4),
    {MSt2, Divisor} = MMod:move_to_native_register(MSt1, DivisorValue),
    {MSt3, ResReg} = MMod:BackendOp(MSt2, R1, Divisor),
    MSt4 = MMod:shift_left(MSt3, ResReg, 4),
    MSt5 = MMod:or_(MSt4, ResReg, ?TERM_INTEGER_TAG),
    MSt6 = MMod:move_to_vm_register(MSt5, ResReg, Dest),
    %% R1 is not consumed by the backend div/rem (the result may land in a
    %% different register); leaving it allocated leaked a register per emitted
    %% div/rem -- harmless while the old call_ext_last emission reset the masks
    %% at every external call, fatal (mask exhaustion at OP_RETURN) once direct
    %% dispatch preserved them. Freeing R1 twice when the backend returns the
    %% dividend register itself is a no-op.
    MMod:free_native_registers(MSt6, [ResReg, R1, Divisor, Dest]).

op_gc_bif2_divrem_lit_runtime_inline(
    MMod, MSt0, FailLabel, Live, Bif, BackendOp, UArg1, Arg2Tagged, DivisorValue, Dest
) ->
    {MSt1, R1} = MMod:move_to_native_register(MSt0, UArg1),
    MMod:if_else_block(
        MSt1,
        {R1, '&', ?TERM_IMMED_TAG_MASK, '!=', ?TERM_INTEGER_TAG},
        %% Not a small integer: re-read the original dividend for the BIF.
        fun(BSt0) ->
            BSt1 = MMod:free_native_registers(BSt0, [R1]),
            op_gc_bif2_default(MMod, BSt1, FailLabel, Live, Bif, UArg1, Arg2Tagged, Dest)
        end,
        %% Small integer: untag R1 in place, native div/rem, re-tag in place.
        fun(BSt0) ->
            divrem_lit_smallint_body(MMod, BSt0, BackendOp, R1, DivisorValue, Dest)
        end
    ).

%% Resolve the imported gc_bif function pointer. Backends may inline the
%% resolution (avoiding the out-of-line PRIM_GET_IMPORTED_GCBIF call) by
%% exporting move_imported_gcbif_to_native_register/3; otherwise fall back to
%% the primitive.
resolve_gcbif_func_ptr(MMod, MSt0, Live, Bif) ->
    case erlang:function_exported(MMod, move_imported_gcbif_to_native_register, 3) of
        true ->
            MMod:move_imported_gcbif_to_native_register(MSt0, Live, Bif);
        false ->
            MMod:call_primitive(MSt0, ?PRIM_GET_IMPORTED_GCBIF, [ctx, jit_state, Live, Bif])
    end.

%% OP_TEST_HEAP. The primitive is needed when there is not enough room, but also
%% to ask the growth strategy whether to shrink the heap, or to merge heap
%% fragments. It only does so when more than 64 times HeapNeed is free, once
%% after a collection or when a fragment is attached.
%%
%% ctx->heap_slack_limit is what can be free besides HeapNeed without calling
%% the primitive. When there is not enough room, the difference is negative,
%% that is above the limit as both are compared as unsigned integers. The
%% primitive is called from the module tail: a backend that exports
%% read_avail_heap_memory/1 must have add_deferred_stub/2.
%%
%% A backend that can subtract HeapNeed in one of the instructions that it uses to
%% get what is free exports read_avail_heap_memory/2, and has the condition
%% {avail_heap_memory, '<', Bytes} for op_allocate/5.
op_test_heap(MMod, MSt0, HeapNeed, Live) when is_integer(HeapNeed) ->
    case erlang:function_exported(MMod, read_avail_heap_memory, 1) of
        true ->
            outlined_cold_arm(
                MMod,
                MSt0,
                fun(CSt, Site) -> op_test_heap_call(MMod, CSt, HeapNeed, Live, Site) end,
                fun(HSt0, Cold) ->
                    HeapNeedBytes = HeapNeed * MMod:word_size(),
                    {HSt2, AvailReg} =
                        case erlang:function_exported(MMod, read_avail_heap_memory, 2) of
                            true ->
                                MMod:read_avail_heap_memory(HSt0, HeapNeedBytes);
                            false ->
                                {HSt1, Reg} = MMod:read_avail_heap_memory(HSt0),
                                {MMod:sub(HSt1, Reg, HeapNeedBytes), Reg}
                        end,
                    cond_jump_to_label(
                        {{free, AvailReg}, '(uint)>=', heap_slack_limit}, Cold, MMod, HSt2
                    )
                end
            );
        false ->
            op_test_heap_call(MMod, MSt0, HeapNeed, Live, offset)
    end;
op_test_heap(MMod, MSt0, HeapNeed, Live) ->
    op_test_heap_call(MMod, MSt0, HeapNeed, Live, offset).

%% Emit OP_RETURN from the continuation in the context.
op_return(MMod, MSt0, #state{tail_cache = TC} = State0) ->
    % Optimized return: check if returning within the same module, in which case
    % we jump directly to the continuation rather than going through PRIM_RETURN.
    MSt5T =
        case erlang:function_exported(MMod, return_to_cp_address, 1) of
            true ->
                %% The cp's low word is the native resume address: the backend
                %% emits the whole return inline, falling through to the tail
                %% below only when the target module is emulated.
                {MMod:return_to_cp_address(MSt0), undefined};
            false ->
                op_return_same_module(MMod, MSt0)
        end,
    MSt5 =
        case MSt5T of
            {MSt5a, undefined} -> MSt5a;
            {MSt5a, CpReg} -> MMod:free_native_registers(MSt5a, [CpReg])
        end,
    % Different module: resolve through the return primitive; backends with
    % direct dispatch branch straight to the caller's native code instead of
    % round-tripping through the scheduler loop. This is position-independent
    % and register-deterministic (all-free invariant at OP_RETURN), so it is
    % emitted once and shared through the tail cache.
    TailCacheKey = {call_primitive_last, ?PRIM_RETURN},
    case tail_cache_find(TailCacheKey, TC) of
        false ->
            Offset = MMod:offset(MSt5),
            MSt6 =
                case erlang:function_exported(MMod, call_primitive_direct, 3) of
                    true ->
                        MMod:call_primitive_direct(MSt5, ?PRIM_RETURN_DIRECT, [ctx, jit_state]);
                    false ->
                        MMod:call_primitive_last(MSt5, ?PRIM_RETURN, [ctx, jit_state])
                end,
            State1 = State0#state{tail_cache = tail_cache_store(TailCacheKey, Offset, TC)};
        {TailCacheKey, Offset} ->
            MSt6 = MMod:jump_to_offset(MSt5, Offset),
            State1 = State0
    end,
    {MSt6, State1}.

%% Emit OP_RETURN's intra-module fast path for backends whose cp stores a code
%% offset: compare the cp's module against the executing one and, when they
%% match, jump straight to the continuation. Returns the cp register (64-bit, to
%% be freed) or undefined.
op_return_same_module(MMod, MSt0) ->
    case MMod:word_size() of
        8 ->
            % 64-bit: cp packs (module_index << 24) | (offset << 2) in one word.
            {MSt1, CpReg0} = MMod:move_to_native_register(MSt0, cp),
            {MSt2, ModuleIndexReg} = MMod:get_module_index(MSt1),
            % Extract module index from cp (upper 8 bits: cp >> 24)
            {MSt3, CpReg1} = MMod:shift_right(MSt2, CpReg0, 24),
            % Compare extracted module index with current module index
            MSt4 = MMod:if_block(
                MSt3,
                {{free, CpReg1}, '==', {free, ModuleIndexReg}},
                % Same module: fast intra-module return
                fun(BSt0) ->
                    % The offset is bits 23..2 of the cp: mask then shift
                    {BSt1, CpMasked} = MMod:and_(BSt0, {free, CpReg0}, 16#FFFFFF),
                    {BSt2, CPReg1} = MMod:shift_right(BSt1, {free, CpMasked}, 2),
                    % Jump to continuation (this is a tail call)
                    MMod:jump_to_continuation(BSt2, {free, CPReg1})
                end
            ),
            {MSt4, CpReg0};
        4 ->
            % 32-bit: cp spans two words, the Module pointer (?CP_MODULE) and
            % the offset << 2 (?CP_OFFSET). Compare the saved Module pointer
            % with the current module pointer (jit_state->module).
            {MSt1, CpModReg} = MMod:get_cp_module(MSt0),
            {MSt2, CurModReg} = MMod:get_module(MSt1),
            MSt3 = MMod:if_block(
                MSt2,
                {{free, CpModReg}, '==', {free, CurModReg}},
                % Same module: fast intra-module return
                fun(BSt0) ->
                    {BSt1, OffReg} = MMod:get_cp_offset(BSt0),
                    {BSt2, OffReg2} = MMod:shift_right(BSt1, {free, OffReg}, 2),
                    % Jump to continuation (this is a tail call)
                    MMod:jump_to_continuation(BSt2, {free, OffReg2})
                end
            ),
            {MSt3, undefined}
    end.

%% External calls: backends that export call_import/2 and call_import_last/3
%% branch to the address that is in the slot of the imported function, whatever
%% it is.
call_ext_with_cp(MMod, MSt0, Arity, Index, NWords) ->
    case erlang:function_exported(MMod, call_import, 2) of
        true -> MMod:call_import(MSt0, Index);
        false -> call_ext_with_cp_primitive(MMod, MSt0, Arity, Index, NWords)
    end.

call_ext_last(MMod, MSt0, Arity, Index, NWords, #state{import_resolver = ImportResolver}) ->
    case erlang:function_exported(MMod, call_import_last, 3) of
        true when NWords >= 0 ->
            FrameWords =
                case is_exit_bif(ImportResolver(Index)) of
                    true -> ?CALL_EXT_NO_DEALLOC;
                    false -> NWords
                end,
            MMod:call_import_last(MSt0, Index, FrameWords);
        true ->
            MMod:call_import_last(MSt0, Index, NWords);
        false ->
            call_ext_last_primitive(MMod, MSt0, Arity, Index, NWords)
    end.

%% The functions that never return, those of erl_bifs:is_exit_bif/3 of the
%% compiler of OTP. The number of words that is to be deallocated after them can
%% be larger than the stack frame, as nothing should use it: see
%% validate_tail_call/4 in beam_validator.erl, and OTP issue 7152. The number is
%% right for the other functions, including those that are known to fail.
is_exit_bif({erlang, error, 1}) -> true;
is_exit_bif({erlang, error, 2}) -> true;
is_exit_bif({erlang, exit, 1}) -> true;
is_exit_bif({erlang, throw, 1}) -> true;
is_exit_bif(_) -> false.

%% Backends with the *_direct dispatch branch straight to the resolved
%% continuation (BIF/NIF returns and cross-module targets) instead of
%% round-tripping through the scheduler loop.
call_ext_with_cp_primitive(MMod, MSt0, Arity, Index, NWords) ->
    case erlang:function_exported(MMod, call_ext_with_cp_direct, 4) of
        true ->
            %% Backends with the inline fast path branch straight to an
            %% already-resolved native target in generated code.
            MMod:call_ext_with_cp_direct(MSt0, ?PRIM_CALL_EXT_DIRECT, Index, [
                ctx, jit_state, offset, Arity, Index, NWords
            ]);
        false ->
            MMod:call_primitive_with_cp(MSt0, ?PRIM_CALL_EXT, [
                ctx, jit_state, offset, Arity, Index, NWords
            ])
    end.

call_ext_last_primitive(MMod, MSt0, Arity, Index, NWords) ->
    case erlang:function_exported(MMod, call_ext_last_direct, 5) of
        true ->
            %% Backends with the inline fast path branch straight to an
            %% already-resolved native target in generated code.
            MMod:call_ext_last_direct(MSt0, ?PRIM_CALL_EXT_DIRECT, Index, NWords, [
                ctx, jit_state, offset, Arity, Index, NWords
            ]);
        false ->
            case erlang:function_exported(MMod, call_primitive_direct, 3) of
                true ->
                    MMod:call_primitive_direct(MSt0, ?PRIM_CALL_EXT_DIRECT, [
                        ctx, jit_state, offset, Arity, Index, NWords
                    ]);
                false ->
                    MMod:call_primitive_last(MSt0, ?PRIM_CALL_EXT, [
                        ctx, jit_state, offset, Arity, Index, NWords
                    ])
            end
    end.

%% OP_CALL_FUN / OP_CALL_FUN2 common tail: backends with an inline local-fun
%% fast path (call_fun_with_cp_direct) resolve the fun and branch to its native
%% entry in generated code; otherwise the call bounces through the scheduler
%% loop.
op_call_fun(MMod, MSt0, Reg, ArgsCount) ->
    case erlang:function_exported(MMod, call_fun_with_cp_direct, 3) of
        true ->
            MMod:call_fun_with_cp_direct(MSt0, ?PRIM_CALL_FUN_DIRECT, [
                ctx, jit_state, offset, {free, Reg}, ArgsCount
            ]);
        false ->
            MMod:call_primitive_with_cp(MSt0, ?PRIM_CALL_FUN, [
                ctx, jit_state, offset, {free, Reg}, ArgsCount
            ])
    end.

op_test_heap_call(MMod, MSt0, HeapNeed, Live, SiteOffset) ->
    {MSt1, ResultReg} = MMod:call_primitive(MSt0, ?PRIM_TEST_HEAP, [
        ctx, jit_state, HeapNeed, Live
    ]),
    handle_error_if({'(bool)', {free, ResultReg}, '==', false}, MMod, MSt1, SiteOffset).

%% Whether the backend can build a term of Words words with build_term/4. This
%% function does not call C, so it takes operands that are all decoded: what needs
%% a call, like a literal that is not built yet, is in a native register before the
%% first word is stored.
can_build_term(MMod, Words) ->
    erlang:function_exported(MMod, build_term, 4) andalso
        Words =< MMod:build_term_max_words().

%% Number of operands, among the first Count ones, that decode_compact_term/4 may
%% load to a native register.
loaded_operands(_Rest, 0, _State) ->
    0;
loaded_operands(Rest, Count, State) ->
    loaded_operand(Rest, State) + loaded_operands(skip_compact_term(Rest), Count - 1, State).

%% Same for the values of Count updates of a record.
loaded_updates(_Rest, 0, _State) ->
    0;
loaded_updates(Rest0, Count, State) ->
    {_Index, Rest1} = decode_literal(Rest0),
    loaded_operand(Rest1, State) + loaded_updates(skip_compact_term(Rest1), Count - 1, State).

loaded_operand(<<?COMPACT_EXTENDED_TYPED_REGISTER, Rest/binary>>, State) ->
    loaded_operand(Rest, State);
loaded_operand(<<_:4, ?COMPACT_XREG:4, _/binary>>, _State) ->
    0;
loaded_operand(<<_:4, ?COMPACT_YREG:4, _/binary>>, _State) ->
    0;
loaded_operand(<<_:3, 0:1, ?COMPACT_LARGE_YREG:4, _/binary>>, _State) ->
    0;
loaded_operand(<<_:4, ?COMPACT_INTEGER:4, _/binary>>, _State) ->
    0;
loaded_operand(<<_:3, ?COMPACT_LARGE_INTEGER_11BITS:5, _/binary>>, _State) ->
    0;
loaded_operand(<<0:4, ?COMPACT_ATOM:4, _/binary>>, _State) ->
    0;
loaded_operand(<<_:4, Tag:4, _/binary>> = Bin, #state{atom_resolver = Resolver}) when
    Tag =:= ?COMPACT_ATOM; Tag =:= ?COMPACT_LARGE_ATOM
->
    {AtomIndex, _} = decode_value64(Bin),
    case maps:is_key(Resolver(AtomIndex), ?DEFAULT_ATOMS) of
        true -> 0;
        false -> 1
    end;
loaded_operand(_, _State) ->
    1.

%% Decode Count operands, and return them as a list.
decode_compact_terms(Rest, 0, _MMod, MSt, _State) ->
    {MSt, [], Rest};
decode_compact_terms(Rest0, Count, MMod, MSt0, State) ->
    {MSt1, Term, Rest1} = decode_compact_term(Rest0, MMod, MSt0, State),
    ?TRACE("~p,", [Term]),
    {MSt2, Terms, Rest2} = decode_compact_terms(Rest1, Count - 1, MMod, MSt1, State),
    {MSt2, [Term | Terms], Rest2}.

%% Decode Count updates of a record, and return them as a list of {Index, Value}.
decode_updates(Rest, 0, _MMod, MSt, _State) ->
    {MSt, [], Rest};
decode_updates(Rest0, Count, MMod, MSt0, State) ->
    {Index, Rest1} = decode_literal(Rest0),
    {MSt1, Value, Rest2} = decode_compact_term(Rest1, MMod, MSt0, State),
    ?TRACE("(~p,~p),", [Index, Value]),
    {MSt2, Updates, Rest3} = decode_updates(Rest2, Count - 1, MMod, MSt1, State),
    {MSt2, [{Index, Value} | Updates], Rest3}.

%% Build a list cell on a backend that does not have build_term/4.
put_list(MMod, MSt0, Head, Tail, Dest) ->
    case erlang:function_exported(MMod, heap_bump_alloc, 2) of
        true ->
            %% The cons space is reserved by the preceding test_heap /
            %% allocate_heap (BEAM bytecode guarantees it), so put_list
            %% is a pure bump allocation plus two stores: inline it
            %% instead of paying a primitive call per cons.
            {MSt1, Ptr} = MMod:heap_bump_alloc(MSt0, 2),
            %% The tail sits at slot 0 and the head at slot 1, so the two
            %% stores are adjacent and go out as one paired store where the
            %% backend has one.
            MSt2 =
                case erlang:function_exported(MMod, move_to_array_elements_pair, 5) of
                    true ->
                        MMod:move_to_array_elements_pair(
                            MSt1, Tail, Head, Ptr, ?LIST_TAIL_INDEX
                        );
                    false ->
                        MSt2a = MMod:move_to_array_element(
                            MSt1, Tail, Ptr, ?LIST_TAIL_INDEX
                        ),
                        MMod:move_to_array_element(MSt2a, Head, Ptr, ?LIST_HEAD_INDEX)
                end,
            MSt3 = MMod:free_native_registers(MSt2, [Head, Tail]),
            MSt4 = tag_to_vm_register(MMod, MSt3, Ptr, ?TERM_PRIMARY_LIST, Dest),
            MMod:free_native_registers(MSt4, [Dest]);
        false ->
            {MSt1, ResultReg} = MMod:call_primitive(MSt0, ?PRIM_PUT_LIST, [
                ctx, {free, Head}, {free, Tail}
            ]),
            MSt2 = MMod:move_to_vm_register(MSt1, ResultReg, Dest),
            MSt3 = MMod:free_native_registers(MSt2, [ResultReg]),
            MMod:free_native_registers(MSt3, [Dest])
    end.

%% Allocate a Size-element tuple, returning the UNTAGGED boxed pointer in a
%% native register; the caller stores elements 1..Size and re-tags. The tuple
%% space is reserved by the preceding test_heap (BEAM bytecode guarantees it),
%% so on backends with heap_bump_alloc this is a pure bump allocation plus a
%% constant header store — inlined like put_list instead of paying a primitive
%% call per tuple (put_tuple2 is as frequent as put_list in compiler output).
alloc_tuple(MMod, MSt0, Size) ->
    case erlang:function_exported(MMod, heap_bump_alloc, 2) of
        true ->
            {MSt1, Ptr} = MMod:heap_bump_alloc(MSt0, Size + 1),
            MSt2 = MMod:move_to_array_element(
                MSt1, (Size bsl 6) bor ?TERM_BOXED_TUPLE, Ptr, 0
            ),
            {MSt2, Ptr};
        false ->
            {MSt1, ResultReg} = MMod:call_primitive(MSt0, ?PRIM_TERM_ALLOC_TUPLE, [ctx, Size]),
            MMod:and_(MSt1, {free, ResultReg}, ?TERM_PRIMARY_CLEAR_MASK)
    end.

%% OP_ALLOCATE / OP_ALLOCATE_HEAP. On aarch64 the room check and frame push
%% are inlined; the primitive is only called when a GC is actually needed,
%% from the module tail: a backend that exports allocate_frame_fast/2 must have
%% add_deferred_stub/2. The inline fast path intentionally skips the C version's
%% eager heap-fragment compaction, which keeps the check a single compare. The
%% fragments are merged by the next garbage collection, by a receive, or where
%% the process runs out of reductions (see jit_merge_fragments in jit.c).
%%
%% Rest is what follows the instruction. The stores to the y registers of the frame
%% that it starts with are also done here, as they are adjacent to the one of the
%% continuation. The frame is then complete on both paths, but for this store, that
%% is done where they meet: the primitive has stored the continuation too, and the
%% register that has it is the same after the call.
op_allocate(MMod, MSt0, StackNeed, HeapNeed, Live, Rest0, State) ->
    {Stores, Rest1} =
        case erlang:function_exported(MMod, store_y_registers, 3) of
            true -> collect_y_stores(Rest0, State, []);
            false -> {[], Rest0}
        end,
    WithContinuation =
        inline_allocate(MMod, StackNeed, HeapNeed) andalso
            lists:keymember(StackNeed - 1, 1, Stores),
    MSt1 = op_allocate(MMod, MSt0, StackNeed, HeapNeed, Live, WithContinuation),
    MSt2 = set_frame_state(MMod, MSt1, framed),
    MSt3 =
        case Stores of
            [] -> MSt2;
            _ when WithContinuation -> MMod:store_y_registers(MSt2, Stores, StackNeed);
            _ -> MMod:store_y_registers(MSt2, Stores, none)
        end,
    {MSt3, Rest1}.

inline_allocate(MMod, StackNeed, HeapNeed) ->
    is_integer(HeapNeed) andalso StackNeed < 500 andalso
        erlang:function_exported(MMod, allocate_frame_fast, 2).

op_allocate(MMod, MSt0, StackNeed, HeapNeed, Live, WithContinuation) ->
    case inline_allocate(MMod, StackNeed, HeapNeed) of
        true when HeapNeed =:= 0 ->
            case erlang:function_exported(MMod, try_push_frame, 3) of
                true ->
                    op_allocate_frame(MMod, MSt0, StackNeed, Live, WithContinuation);
                false ->
                    op_allocate_room(MMod, MSt0, StackNeed, HeapNeed, Live, WithContinuation)
            end;
        true ->
            op_allocate_room(MMod, MSt0, StackNeed, HeapNeed, Live, WithContinuation);
        false ->
            op_allocate_call(MMod, MSt0, StackNeed, HeapNeed, Live, offset)
    end.

%% A frame alone: it is pushed first, and there is room for it if it does not overlap
%% the heap. Otherwise it is popped before the primitive is called.
op_allocate_frame(MMod, MSt0, StackNeed, Live, WithContinuation) ->
    outlined_cold_arm(
        MMod,
        MSt0,
        fun(CSt0, Site) ->
            CSt1 = MMod:undo_push_frame(CSt0, StackNeed),
            op_allocate_call(MMod, CSt1, StackNeed, 0, Live, Site)
        end,
        fun(HSt0, Cold) ->
            HSt1 = MMod:try_push_frame(HSt0, StackNeed, Cold),
            case WithContinuation of
                true -> HSt1;
                false -> MMod:store_continuation(HSt1, StackNeed)
            end
        end
    ).

op_allocate_room(MMod, MSt0, StackNeed, HeapNeed, Live, WithContinuation) ->
    WordSize = MMod:word_size(),
    NeedBytes = (StackNeed + cp_size_in_terms(MMod) + HeapNeed) * WordSize,
    outlined_cold_arm(
        MMod,
        MSt0,
        fun(CSt, Site) ->
            op_allocate_call(MMod, CSt, StackNeed, HeapNeed, Live, Site)
        end,
        fun(HSt0, Cold) ->
            {HSt1, Room} =
                case erlang:function_exported(MMod, read_avail_heap_memory, 2) of
                    true ->
                        {HSt0, avail_heap_memory};
                    false ->
                        {HSt01, AvailReg} = MMod:read_avail_heap_memory(HSt0),
                        {HSt01, {free, AvailReg}}
                end,
            HSt2 = cond_jump_to_label({Room, '<', NeedBytes}, Cold, MMod, HSt1),
            case WithContinuation of
                true -> MMod:push_frame(HSt2, StackNeed);
                false -> MMod:allocate_frame_fast(HSt2, StackNeed)
            end
        end
    ).

%% Remove a frame of NWords y registers and restore the continuation pointer that is
%% after them. A backend that has pop_frame/2 always loads it there.
pop_frame(MMod, MSt0, NWords, State0) ->
    case erlang:function_exported(MMod, pop_frame, 2) of
        true ->
            #state{continuation_loaded = false} = State0,
            {MMod:pop_frame(MSt0, NWords), State0};
        false ->
            {MSt1, State1} = pop_continuation(MMod, MSt0, NWords, State0),
            {MMod:increment_sp(MSt1, NWords + cp_size_in_terms(MMod)), State1}
    end.

%% Stack slots of a continuation pointer, CP_SIZE_IN_TERMS in module.h. It has 64 bits,
%% unless the backend gives another size.
cp_size_in_terms(MMod) ->
    case erlang:function_exported(MMod, cp_size_in_terms, 0) of
        true -> MMod:cp_size_in_terms();
        false -> 8 div MMod:word_size()
    end.

op_allocate_call(MMod, MSt0, StackNeed, HeapNeed, Live, SiteOffset) ->
    {MSt1, ResultReg} = MMod:call_primitive(MSt0, ?PRIM_ALLOCATE, [
        ctx, jit_state, StackNeed, HeapNeed, Live
    ]),
    handle_error_if({'(bool)', {free, ResultReg}, '==', false}, MMod, MSt1, SiteOffset).

% Platform-specific bounds for small integers
-spec small_integer_bounds(module()) -> {integer(), integer()}.
small_integer_bounds(MMod) ->
    case MMod:word_size() of
        % 32-bit
        4 -> {-(1 bsl 27), (1 bsl 27) - 1};
        % 64-bit
        8 -> {-(1 bsl 59), (1 bsl 59) - 1}
    end.

% Check if addition can overflow based on type ranges
% Returns true if the result is guaranteed to fit in a small integer
can_inline_add(Range1, Range2, MMod) ->
    {MinSafe, MaxSafe} = small_integer_bounds(MMod),
    case {Range1, Range2} of
        {{Min1, Max1}, {Min2, Max2}} when
            is_integer(Min1),
            is_integer(Max1),
            is_integer(Min2),
            is_integer(Max2)
        ->
            % Calculate min and max possible results
            MinResult = Min1 + Min2,
            MaxResult = Max1 + Max2,
            MinResult >= MinSafe andalso MaxResult =< MaxSafe;
        _ ->
            false
    end.

% Optimized addition with compile-time range checking
op_gc_bif2_add(MMod, MSt0, FailLabel, Live, Bif, Arg1, Arg2, Dest, Range1, Range2) when
    is_integer(Arg2)
->
    case can_inline_add(Range1, Range2, MMod) of
        true ->
            % Safe to inline - no overflow possible
            {MSt1, Reg} = MMod:move_to_native_register(MSt0, Arg1),
            MSt2 = MMod:add(MSt1, Reg, Arg2 band (bnot (?TERM_IMMED_TAG_MASK))),
            MSt3 = MMod:move_to_vm_register(MSt2, Reg, Dest),
            MMod:free_native_registers(MSt3, [Reg, Dest]);
        false ->
            % Cannot prove the result stays small: try the runtime
            % overflow-checked fast path before the BIF call.
            op_gc_bif2_addsub_fallback(MMod, MSt0, FailLabel, Live, Bif, '+', Arg1, Arg2, Dest)
    end;
op_gc_bif2_add(MMod, MSt0, FailLabel, Live, Bif, Arg1, Arg2, Dest, Range1, Range2) ->
    case can_inline_add(Range1, Range2, MMod) of
        true ->
            % Safe to inline both arguments
            {MSt1, Reg1} = MMod:move_to_native_register(MSt0, Arg1),
            {MSt2, Reg2} = MMod:move_to_native_register(MSt1, Arg2),
            % Strip tag from Reg2 using AND, then add to Reg1 (Reg1 keeps its tag)
            {MSt3, Reg2Stripped} = MMod:and_(MSt2, {free, Reg2}, bnot (?TERM_IMMED_TAG_MASK)),
            MSt4 = MMod:add(MSt3, Reg1, Reg2Stripped),
            MSt5 = MMod:move_to_vm_register(MSt4, Reg1, Dest),
            MMod:free_native_registers(MSt5, [Reg1, Reg2Stripped, Dest]);
        false ->
            % Cannot prove the result stays small: try the runtime
            % overflow-checked fast path before the BIF call.
            op_gc_bif2_addsub_fallback(MMod, MSt0, FailLabel, Live, Bif, '+', Arg1, Arg2, Dest)
    end.

% Check if subtraction can overflow based on type ranges
% Returns true if the result is guaranteed to fit in a small integer
can_inline_sub(Range1, Range2, MMod) ->
    {MinSafe, MaxSafe} = small_integer_bounds(MMod),
    case {Range1, Range2} of
        {{Min1, Max1}, {Min2, Max2}} when
            is_integer(Min1),
            is_integer(Max1),
            is_integer(Min2),
            is_integer(Max2)
        ->
            % Min result: Min1 - Max2, Max result: Max1 - Min2
            MinResult = Min1 - Max2,
            MaxResult = Max1 - Min2,
            MinResult >= MinSafe andalso MaxResult =< MaxSafe;
        _ ->
            false
    end.

% Optimized subtraction with compile-time range checking
op_gc_bif2_sub(MMod, MSt0, FailLabel, Live, Bif, Arg1, Arg2, Dest, Range1, Range2) when
    is_integer(Arg2)
->
    case can_inline_sub(Range1, Range2, MMod) of
        true ->
            % Safe to inline - no overflow possible
            {MSt1, Reg} = MMod:move_to_native_register(MSt0, Arg1),
            MSt2 = MMod:sub(MSt1, Reg, Arg2 band (bnot (?TERM_IMMED_TAG_MASK))),
            MSt3 = MMod:move_to_vm_register(MSt2, Reg, Dest),
            MMod:free_native_registers(MSt3, [Reg, Dest]);
        false ->
            % Cannot prove the result stays small: try the runtime
            % overflow-checked fast path before the BIF call.
            op_gc_bif2_addsub_fallback(MMod, MSt0, FailLabel, Live, Bif, '-', Arg1, Arg2, Dest)
    end;
op_gc_bif2_sub(MMod, MSt0, FailLabel, Live, Bif, Arg1, Arg2, Dest, Range1, Range2) ->
    case can_inline_sub(Range1, Range2, MMod) of
        true ->
            % Safe to inline both arguments
            {MSt1, Reg1} = MMod:move_to_native_register(MSt0, Arg1),
            {MSt2, Reg2} = MMod:move_to_native_register(MSt1, Arg2),
            % Strip tag from Reg2 using AND, then subtract from Reg1 (Reg1 keeps its tag)
            {MSt3, Reg2Stripped} = MMod:and_(MSt2, {free, Reg2}, bnot (?TERM_IMMED_TAG_MASK)),
            MSt4 = MMod:sub(MSt3, Reg1, Reg2Stripped),
            MSt5 = MMod:move_to_vm_register(MSt4, Reg1, Dest),
            MMod:free_native_registers(MSt5, [Reg1, Reg2Stripped, Dest]);
        false ->
            % Cannot prove the result stays small: try the runtime
            % overflow-checked fast path before the BIF call.
            op_gc_bif2_addsub_fallback(MMod, MSt0, FailLabel, Live, Bif, '-', Arg1, Arg2, Dest)
    end.

% Check if both ranges are guaranteed to be small integers
% Sufficient for bitwise ops where result magnitude cannot exceed input magnitudes
-spec is_small_integer_range(term(), term(), module()) -> boolean().
is_small_integer_range(Range1, Range2, MMod) ->
    {MinSafe, MaxSafe} = small_integer_bounds(MMod),
    case {Range1, Range2} of
        {{Min1, Max1}, {Min2, Max2}} when
            is_integer(Min1),
            is_integer(Max1),
            is_integer(Min2),
            is_integer(Max2)
        ->
            Min1 >= MinSafe andalso Max1 =< MaxSafe andalso
                Min2 >= MinSafe andalso Max2 =< MaxSafe;
        _ ->
            false
    end.

op_gc_bif2_band(MMod, MSt0, FailLabel, Live, Bif, Arg1, Arg2, Dest, Range1, Range2) when
    is_integer(Arg2)
->
    case is_small_integer_range(Range1, Range2, MMod) of
        true ->
            {MSt1, Reg1} = MMod:move_to_native_register(MSt0, Arg1),
            {MSt2, Reg1} = MMod:and_(MSt1, {free, Reg1}, Arg2),
            MSt3 = MMod:move_to_vm_register(MSt2, Reg1, Dest),
            MMod:free_native_registers(MSt3, [Reg1, Dest]);
        false ->
            op_gc_bif2_default(MMod, MSt0, FailLabel, Live, Bif, Arg1, Arg2, Dest)
    end;
op_gc_bif2_band(MMod, MSt0, FailLabel, Live, Bif, Arg1, Arg2, Dest, Range1, Range2) ->
    case is_small_integer_range(Range1, Range2, MMod) of
        true ->
            {MSt1, Reg1} = MMod:move_to_native_register(MSt0, Arg1),
            {MSt2, Reg2} = MMod:move_to_native_register(MSt1, Arg2),
            {MSt3, Reg1} = MMod:and_(MSt2, {free, Reg1}, Reg2),
            MSt4 = MMod:move_to_vm_register(MSt3, Reg1, Dest),
            MMod:free_native_registers(MSt4, [Reg1, Reg2, Dest]);
        false ->
            op_gc_bif2_default(MMod, MSt0, FailLabel, Live, Bif, Arg1, Arg2, Dest)
    end.

op_gc_bif2_bor(MMod, MSt0, FailLabel, Live, Bif, Arg1, Arg2, Dest, Range1, Range2) when
    is_integer(Arg2)
->
    case is_small_integer_range(Range1, Range2, MMod) of
        true ->
            {MSt1, Reg1} = MMod:move_to_native_register(MSt0, Arg1),
            MSt2 = MMod:or_(MSt1, Reg1, Arg2),
            MSt3 = MMod:move_to_vm_register(MSt2, Reg1, Dest),
            MMod:free_native_registers(MSt3, [Reg1, Dest]);
        false ->
            op_gc_bif2_default(MMod, MSt0, FailLabel, Live, Bif, Arg1, Arg2, Dest)
    end;
op_gc_bif2_bor(MMod, MSt0, FailLabel, Live, Bif, Arg1, Arg2, Dest, Range1, Range2) ->
    case is_small_integer_range(Range1, Range2, MMod) of
        true ->
            {MSt1, Reg1} = MMod:move_to_native_register(MSt0, Arg1),
            {MSt2, Reg2} = MMod:move_to_native_register(MSt1, Arg2),
            MSt3 = MMod:or_(MSt2, Reg1, Reg2),
            MSt4 = MMod:move_to_vm_register(MSt3, Reg1, Dest),
            MMod:free_native_registers(MSt4, [Reg1, Reg2, Dest]);
        false ->
            op_gc_bif2_default(MMod, MSt0, FailLabel, Live, Bif, Arg1, Arg2, Dest)
    end.

op_gc_bif2_bxor(MMod, MSt0, FailLabel, Live, Bif, Arg1, Arg2, Dest, Range1, Range2) when
    is_integer(Arg2)
->
    case is_small_integer_range(Range1, Range2, MMod) of
        true ->
            %% XOR with tag-stripped literal preserves Arg1's tag bits in one op:
            %% (a*16+15) XOR (b*16) = (a XOR b)*16 + 15.
            {MSt1, Reg1} = MMod:move_to_native_register(MSt0, Arg1),
            MSt2 = MMod:xor_(MSt1, Reg1, Arg2 band (bnot (?TERM_IMMED_TAG_MASK))),
            MSt3 = MMod:move_to_vm_register(MSt2, Reg1, Dest),
            MMod:free_native_registers(MSt3, [Reg1, Dest]);
        false ->
            op_gc_bif2_default(MMod, MSt0, FailLabel, Live, Bif, Arg1, Arg2, Dest)
    end;
op_gc_bif2_bxor(MMod, MSt0, FailLabel, Live, Bif, Arg1, Arg2, Dest, Range1, Range2) ->
    case is_small_integer_range(Range1, Range2, MMod) of
        true ->
            {MSt1, Reg1} = MMod:move_to_native_register(MSt0, Arg1),
            {MSt2, Reg2} = MMod:move_to_native_register(MSt1, Arg2),
            MSt3 = MMod:xor_(MSt2, Reg1, Reg2),
            MSt4 = MMod:or_(MSt3, Reg1, ?TERM_INTEGER_TAG),
            MSt5 = MMod:move_to_vm_register(MSt4, Reg1, Dest),
            MMod:free_native_registers(MSt5, [Reg1, Reg2, Dest]);
        false ->
            op_gc_bif2_default(MMod, MSt0, FailLabel, Live, Bif, Arg1, Arg2, Dest)
    end.

% Check if multiplication can be inlined based on type ranges
% Returns true if the result is guaranteed to fit in a small integer
can_inline_mul(Range1, Range2, MMod) ->
    {MinSafe, MaxSafe} = small_integer_bounds(MMod),
    case {Range1, Range2} of
        {{Min1, Max1}, {Min2, Max2}} when
            is_integer(Min1),
            is_integer(Max1),
            is_integer(Min2),
            is_integer(Max2)
        ->
            % For multiplication, all four corner products must be checked
            Products = [Min1 * Min2, Min1 * Max2, Max1 * Min2, Max1 * Max2],
            MinResult = lists:min(Products),
            MaxResult = lists:max(Products),
            MinResult >= MinSafe andalso MaxResult =< MaxSafe;
        _ ->
            false
    end.

% Optimized multiplication with compile-time range checking
op_gc_bif2_mul(MMod, MSt0, FailLabel, Live, Bif, Arg1, Arg2, Dest, Range1, Range2) when
    is_integer(Arg2)
->
    case can_inline_mul(Range1, Range2, MMod) of
        true ->
            Arg2Value = Arg2 bsr 4,
            case Arg2Value of
                C when C > 1 ->
                    %% Multiply the tagged value by C, then subtract 15*(C-1)
                    %% to fix the tag bits in one step.
                    %%   (a*16+15) * C = (a*C)*16 + 15*C
                    %%   target        = (a*C)*16 + 15
                    %%   diff          = 15*(C - 1)
                    {MSt1, Reg} = MMod:move_to_native_register(MSt0, Arg1),
                    MSt2 = MMod:mul(MSt1, Reg, C),
                    Diff = ?TERM_IMMED_TAG_MASK * (C - 1),
                    MSt3 = MMod:sub(MSt2, Reg, Diff),
                    MSt4 = MMod:move_to_vm_register(MSt3, Reg, Dest),
                    MMod:free_native_registers(MSt4, [Reg, Dest]);
                _ ->
                    % 0 or 1 would need special handling (0 produces wrong
                    % tag, 1 is identity), and negative constants require
                    % sign-aware logic. The compiler typically folds these,
                    % but fall back defensively.
                    op_gc_bif2_mul_fallback(MMod, MSt0, FailLabel, Live, Bif, Arg1, Arg2, Dest)
            end;
        false ->
            % Cannot prove the result stays small: try the runtime
            % overflow-checked fast path before the BIF call.
            op_gc_bif2_mul_fallback(MMod, MSt0, FailLabel, Live, Bif, Arg1, Arg2, Dest)
    end;
op_gc_bif2_mul(MMod, MSt0, FailLabel, Live, Bif, Arg1, Arg2, Dest, Range1, Range2) ->
    case can_inline_mul(Range1, Range2, MMod) of
        true ->
            % Both operands in registers. Untag each operand with an arithmetic
            % shift (preserving the sign of negative small integers), multiply,
            % then shift the product back into the value field and add the tag.
            {MSt1, Reg1} = MMod:move_to_native_register(MSt0, Arg1),
            {MSt2, Reg2} = MMod:move_to_native_register(MSt1, Arg2),
            {MSt5, ResReg, FreeRegs} =
                case Reg1 =:= Reg2 of
                    true ->
                        % Same VM register on both sides (e.g. X * X): untag the
                        % single register ONCE, then square it. Untagging twice
                        % (or untagging one side and shifting the other) would
                        % shift the same register repeatedly and corrupt it.
                        {MSt3, Reg1} = MMod:shift_right_arith(MSt2, {free, Reg1}, 4),
                        MSt4 = MMod:mul(MSt3, Reg1, Reg1),
                        {MSt4, Reg1, [Reg1, Dest]};
                    false ->
                        % Distinct registers: untag both, then multiply.
                        {MSt3, Reg1} = MMod:shift_right_arith(MSt2, {free, Reg1}, 4),
                        {MSt4, Reg2} = MMod:shift_right_arith(MSt3, {free, Reg2}, 4),
                        {MMod:mul(MSt4, Reg1, Reg2), Reg1, [Reg1, Reg2, Dest]}
                end,
            % Shift the product into the value field and add the tag:
            % ResReg = (value1 * value2) << 4 | TERM_INTEGER_TAG
            MSt6 = MMod:shift_left(MSt5, ResReg, 4),
            MSt7 = MMod:or_(MSt6, ResReg, ?TERM_INTEGER_TAG),
            MSt8 = MMod:move_to_vm_register(MSt7, ResReg, Dest),
            MMod:free_native_registers(MSt8, FreeRegs);
        false ->
            % Cannot prove the result stays small: try the runtime
            % overflow-checked fast path before the BIF call.
            op_gc_bif2_mul_fallback(MMod, MSt0, FailLabel, Live, Bif, Arg1, Arg2, Dest)
    end.

% Check if left shift can be inlined based on type range and shift amount
can_inline_bsl(Range1, ShiftAmount, MMod) ->
    {MinSafe, MaxSafe} = small_integer_bounds(MMod),
    case Range1 of
        {Min1, Max1} when
            is_integer(Min1),
            is_integer(Max1),
            ShiftAmount >= 0
        ->
            MinResult = Min1 bsl ShiftAmount,
            MaxResult = Max1 bsl ShiftAmount,
            MinResult >= MinSafe andalso MaxResult =< MaxSafe;
        _ ->
            false
    end.

% Optimized bsl with compile-time range checking
op_gc_bif2_bsl(MMod, MSt0, FailLabel, Live, Bif, Arg1, Arg2, Dest, Range1, ShiftAmount) ->
    case can_inline_bsl(Range1, ShiftAmount, MMod) of
        true ->
            case ShiftAmount of
                0 ->
                    % No shift - just copy
                    {MSt1, Reg} = MMod:move_to_native_register(MSt0, Arg1),
                    MSt2 = MMod:move_to_vm_register(MSt1, Reg, Dest),
                    MMod:free_native_registers(MSt2, [Reg, Dest]);
                _ ->
                    % Shift tagged value left, then subtract 15*(2^N - 1) to fix
                    % the tag bits. Saves the explicit tag-strip:
                    %   (a*16+15) << N = (a<<N)*16 + 15*2^N
                    %   target = (a<<N)*16 + 15
                    %   diff = 15*(2^N - 1)
                    %
                    % This is 2 instructions (lsl + sub) vs 3 (and + lsl + orr)
                    % for small N where the immediate fits. For large N or
                    % unencodable immediates, op_imm falls back to mov+sub which
                    % matches the original count.
                    {MSt1, Reg} = MMod:move_to_native_register(MSt0, Arg1),
                    MSt2 = MMod:shift_left(MSt1, Reg, ShiftAmount),
                    Diff = ?TERM_IMMED_TAG_MASK * ((1 bsl ShiftAmount) - 1),
                    MSt3 = MMod:sub(MSt2, Reg, Diff),
                    MSt4 = MMod:move_to_vm_register(MSt3, Reg, Dest),
                    MMod:free_native_registers(MSt4, [Reg, Dest])
            end;
        false ->
            op_gc_bif2_shift_fallback(MMod, MSt0, FailLabel, Live, Bif, 'bsl', Arg1, Arg2, Dest)
    end.

%% Typed range could not prove the inline shift safe: try the runtime
%% tag-checked fast path before the plain BIF call.
op_gc_bif2_shift_fallback(MMod, MSt0, FailLabel, Live, Bif, Op, Arg1, Arg2, Dest) when
    is_integer(Arg2),
    Arg2 band ?TERM_IMMED_TAG_MASK =:= ?TERM_INTEGER_TAG,
    (Arg2 bsr 4) >= 1,
    (Arg2 bsr 4) =< 59
->
    case MMod:word_size() =:= 8 andalso addsub_fastpath_reloadable(Arg1) of
        true ->
            op_gc_bif2_shift_lit_runtime(MMod, MSt0, FailLabel, Live, Bif, Op, Arg1, Arg2, Dest);
        false ->
            op_gc_bif2_default(MMod, MSt0, FailLabel, Live, Bif, unwrap_typed(Arg1), Arg2, Dest)
    end;
op_gc_bif2_shift_fallback(MMod, MSt0, FailLabel, Live, Bif, Op, Arg1, Arg2, Dest) ->
    op_gc_bif2_shift_reg_fallback(MMod, MSt0, FailLabel, Live, Bif, Op, Arg1, Arg2, Dest).

%% Runtime shift amount: tag-check both operands and bound the amount to
%% [0, 59] inline (larger/negative amounts and bignums go to the BIF), then
%% a variable hardware shift. bsr cannot overflow; bsl shift-back checks.
op_gc_bif2_shift_reg_fallback(MMod, MSt0, FailLabel, Live, Bif, Op, Arg1, Arg2, Dest) ->
    case
        erlang:function_exported(MMod, shift_right_arith_reg, 3) andalso
            MMod:word_size() =:= 8 andalso
            addsub_fastpath_reloadable(Arg1) andalso
            addsub_fastpath_reloadable(Arg2)
    of
        true ->
            op_gc_bif2_shift_reg_runtime(MMod, MSt0, FailLabel, Live, Bif, Op, Arg1, Arg2, Dest);
        false ->
            op_gc_bif2_default(
                MMod, MSt0, FailLabel, Live, Bif, unwrap_typed(Arg1), unwrap_typed(Arg2), Dest
            )
    end.

op_gc_bif2_shift_reg_runtime(MMod, MSt0, FailLabel, Live, Bif, Op, Arg1, Arg2, Dest) ->
    UArg1 = unwrap_typed(Arg1),
    UArg2 = unwrap_typed(Arg2),
    {MSt1, R1} = MMod:move_to_native_register(MSt0, UArg1),
    {MSt2a, R2a} = MMod:move_to_native_register(MSt1, UArg2),
    %% Unalias (`B bsl B`), as in the addsub runtime path.
    {MSt2, R2} =
        case R2a of
            R1 -> MMod:copy_to_native_register(MSt2a, R2a);
            _ -> {MSt2a, R2a}
        end,
    Fallback = fun(BSt0) ->
        BSt1 = MMod:free_native_registers(BSt0, [R1, R2]),
        op_gc_bif2_default(MMod, BSt1, FailLabel, Live, Bif, UArg1, UArg2, Dest)
    end,
    MMod:if_else_block(
        MSt2,
        {R1, '&', ?TERM_IMMED_TAG_MASK, '!=', ?TERM_INTEGER_TAG},
        Fallback,
        fun(ASt0) ->
            MMod:if_else_block(
                ASt0,
                {R2, '&', ?TERM_IMMED_TAG_MASK, '!=', ?TERM_INTEGER_TAG},
                Fallback,
                fun(BSt0) ->
                    op_gc_bif2_shift_reg_runtime2(
                        MMod, BSt0, Op, R1, R2, Dest, Fallback
                    )
                end
            )
        end
    ).

op_gc_bif2_shift_reg_runtime2(MMod, BSt0, Op, R1, R2, Dest, Fallback) ->
    %% The hardware shift needs a small-int amount in [0, 59]: as a tagged
    %% word, R2 - tag(0) must be (unsigned) at most tag(59) - tag(0)
    %% (negative amounts wrap huge and fail the compare). A bsr by a larger
    %% non-negative amount saturates to 0 / -1 inline; everything else
    %% (negative amounts, bsl overflow range) goes to the BIF.
    {BSt1, SCheck} = MMod:copy_to_native_register(BSt0, R2),
    BSt2 = MMod:sub(BSt1, SCheck, ?TERM_INTEGER_TAG),
    MMod:if_else_block(
        BSt2,
        {SCheck, '(uint)>', 59 * 16},
        fun(OSt0) ->
            case Op of
                'bsr' ->
                    MMod:if_else_block(
                        OSt0,
                        {{free, SCheck}, '<', 0},
                        Fallback,
                        fun(SSt0) ->
                            {SSt1, Res0} = MMod:copy_to_native_register(SSt0, R1),
                            {SSt2, Res} = MMod:shift_right_arith(SSt1, {free, Res0}, 63),
                            SSt3 = MMod:or_(SSt2, Res, ?TERM_INTEGER_TAG),
                            SSt4 = MMod:free_native_registers(SSt3, [R1, R2]),
                            SSt5 = MMod:move_to_vm_register(SSt4, Res, Dest),
                            MMod:free_native_registers(SSt5, [Res, Dest])
                        end
                    );
                'bsl' ->
                    OSt1 = MMod:free_native_registers(OSt0, [SCheck]),
                    Fallback(OSt1)
            end
        end,
        fun(CSt00) ->
            CSt0 = MMod:free_native_registers(CSt00, [SCheck]),
            %% SReg = untagged amount; bsl adds 4 to it so the same shift
            %% also strips and retags R1's tag bits.
            {CSt1, SCopy} = MMod:copy_to_native_register(CSt0, R2),
            {CSt2, SReg} = MMod:shift_right_arith(CSt1, {free, SCopy}, 4),
            case Op of
                'bsr' ->
                    %% Shift the tagged word directly, as in the literal
                    %% path: the tag bits dragged into the low four are
                    %% rewritten by the or.
                    {CSt4, Res} = MMod:copy_to_native_register(CSt2, R1),
                    CSt5 = MMod:shift_right_arith_reg(CSt4, Res, SReg),
                    CSt6 = MMod:or_(CSt5, Res, ?TERM_INTEGER_TAG),
                    CSt7 = MMod:free_native_registers(CSt6, [SReg, R1, R2]),
                    CSt8 = MMod:move_to_vm_register(CSt7, Res, Dest),
                    MMod:free_native_registers(CSt8, [Res, Dest]);
                'bsl' ->
                    CSt3 = MMod:add(CSt2, SReg, 4),
                    {CSt4, A0} = MMod:copy_to_native_register(CSt3, R1),
                    {CSt5, A} = MMod:shift_right_arith(CSt4, {free, A0}, 4),
                    {CSt6, V} = MMod:copy_to_native_register(CSt5, A),
                    CSt7 = MMod:shift_left_reg(CSt6, V, SReg),
                    {CSt8, Chk0} = MMod:copy_to_native_register(CSt7, V),
                    CSt9 = MMod:shift_right_arith_reg(CSt8, Chk0, SReg),
                    CSt10 = MMod:free_native_registers(CSt9, [SReg]),
                    MMod:if_else_block(
                        CSt10,
                        {{free, Chk0}, '==', {free, A}},
                        fun(NSt0) ->
                            NSt1 = MMod:or_(NSt0, V, ?TERM_INTEGER_TAG),
                            NSt2 = MMod:free_native_registers(NSt1, [R1, R2]),
                            NSt3 = MMod:move_to_vm_register(NSt2, V, Dest),
                            MMod:free_native_registers(NSt3, [V, Dest])
                        end,
                        fun(NSt0) ->
                            NSt1 = MMod:free_native_registers(NSt0, [V]),
                            Fallback(NSt1)
                        end
                    )
            end
        end
    ).

%% Runtime tag-checked shift by a literal amount. bsr of a small int always
%% stays small, so after the tag check it is asr/lsl/orr in place. bsl needs
%% an overflow check: a << S fits the small range iff shifting the tagged
%% payload back down recovers the untagged value.
op_gc_bif2_shift_lit_runtime(MMod, MSt0, FailLabel, Live, Bif, Op, Arg1, Arg2Tagged, Dest) ->
    UArg1 = unwrap_typed(Arg1),
    S = Arg2Tagged bsr 4,
    {MSt1, R1} = MMod:move_to_native_register(MSt0, UArg1),
    MMod:if_else_block(
        MSt1,
        {R1, '&', ?TERM_IMMED_TAG_MASK, '!=', ?TERM_INTEGER_TAG},
        fun(BSt0) ->
            BSt1 = MMod:free_native_registers(BSt0, [R1]),
            op_gc_bif2_default(MMod, BSt1, FailLabel, Live, Bif, UArg1, Arg2Tagged, Dest)
        end,
        fun(BSt0) ->
            case Op of
                'bsr' ->
                    %% Shift the tagged word itself: asr drops S bits of
                    %% payload and drags the tag bits down into the low
                    %% four, which the or restores.  asr keeps the sign so
                    %% negative operands are handled (unlike the
                    %% range-typed inline path, which requires Min >= 0).
                    {BSt1, Res} = MMod:shift_right_arith(BSt0, {free, R1}, S),
                    BSt2 = MMod:or_(BSt1, Res, ?TERM_INTEGER_TAG),
                    BSt3 = MMod:move_to_vm_register(BSt2, Res, Dest),
                    MMod:free_native_registers(BSt3, [Res, Dest]);
                'bsl' ->
                    %% A = untagged value; V = A << (S+4) is the shifted
                    %% tagged payload; in range iff (V asr (S+4)) == A.
                    {BSt1, A0} = MMod:copy_to_native_register(BSt0, R1),
                    {BSt2, A} = MMod:shift_right_arith(BSt1, {free, A0}, 4),
                    {BSt3, V} = MMod:copy_to_native_register(BSt2, A),
                    BSt4 = MMod:shift_left(BSt3, V, S + 4),
                    {BSt5, Chk0} = MMod:copy_to_native_register(BSt4, V),
                    {BSt6, Chk} = MMod:shift_right_arith(BSt5, {free, Chk0}, S + 4),
                    MMod:if_else_block(
                        BSt6,
                        {{free, Chk}, '==', {free, A}},
                        fun(NSt0) ->
                            NSt1 = MMod:or_(NSt0, V, ?TERM_INTEGER_TAG),
                            NSt2 = MMod:free_native_registers(NSt1, [R1]),
                            NSt3 = MMod:move_to_vm_register(NSt2, V, Dest),
                            MMod:free_native_registers(NSt3, [V, Dest])
                        end,
                        fun(NSt0) ->
                            NSt1 = MMod:free_native_registers(NSt0, [V, R1]),
                            op_gc_bif2_default(
                                MMod, NSt1, FailLabel, Live, Bif, UArg1, Arg2Tagged, Dest
                            )
                        end
                    )
            end
        end
    ).

% Check if right shift can be inlined
% Only safe for non-negative inputs (the generated native code uses logical
% shift right, which does not preserve sign for negative values)
can_inline_bsr(Range1, ShiftAmount, MMod) ->
    {_MinSafe, MaxSafe} = small_integer_bounds(MMod),
    % Ensure (ShiftAmount + 4) does not exceed register width
    % (would be undefined behavior in native shift)
    WordBits = MMod:word_size() * 8,
    case Range1 of
        {Min1, Max1} when
            is_integer(Min1),
            is_integer(Max1),
            Min1 >= 0,
            ShiftAmount >= 0,
            ShiftAmount + 4 < WordBits
        ->
            % Non-negative input: right shift can only reduce magnitude
            Max1 =< MaxSafe;
        _ ->
            false
    end.

% Optimized bsr with compile-time range checking
op_gc_bif2_bsr(MMod, MSt0, FailLabel, Live, Bif, Arg1, Arg2, Dest, Range1, ShiftAmount) ->
    case can_inline_bsr(Range1, ShiftAmount, MMod) of
        true ->
            case ShiftAmount of
                0 ->
                    % No shift - just copy
                    {MSt1, Reg} = MMod:move_to_native_register(MSt0, Arg1),
                    MSt2 = MMod:move_to_vm_register(MSt1, Reg, Dest),
                    MMod:free_native_registers(MSt2, [Reg, Dest]);
                _ ->
                    % Shift the tagged word itself by S and restore the tag:
                    % with t = v*16+15 and v = q*2^S + r, t >> S is
                    % q*16 + (16*r + 15) div 2^S, whose second term is in
                    % [0, 15], so the or rewrites it to the tag.
                    {MSt1, Reg} = MMod:move_to_native_register(MSt0, Arg1),
                    {MSt2, Reg} = MMod:shift_right(MSt1, {free, Reg}, ShiftAmount),
                    MSt3 = MMod:or_(MSt2, Reg, ?TERM_INTEGER_TAG),
                    MSt4 = MMod:move_to_vm_register(MSt3, Reg, Dest),
                    MMod:free_native_registers(MSt4, [Reg, Dest])
            end;
        false ->
            op_gc_bif2_shift_fallback(MMod, MSt0, FailLabel, Live, Bif, 'bsr', Arg1, Arg2, Dest)
    end.

can_inline_div(Range1, Range2, MMod, MSt) ->
    case MMod:supports_div(MSt) of
        false ->
            false;
        true ->
            {MinSafe, MaxSafe} =
                case MMod:word_size() of
                    4 -> {-(1 bsl 27), (1 bsl 27) - 1};
                    8 -> {-(1 bsl 59), (1 bsl 59) - 1}
                end,
            case {Range1, Range2} of
                {{Min1, Max1}, {Min2, Max2}} when
                    is_integer(Min1),
                    is_integer(Max1),
                    is_integer(Min2),
                    is_integer(Max2),
                    Min1 >= MinSafe,
                    Max1 =< MaxSafe,
                    Min2 >= MinSafe,
                    Max2 =< MaxSafe,
                    (Min2 > 0 orelse Max2 < 0)
                ->
                    % Guard against MinSafe div -1 = -MinSafe which overflows
                    not (Min1 =:= MinSafe andalso Min2 =< -1 andalso Max2 >= -1);
                _ ->
                    false
            end
    end.

% Compute log2 of a power of 2
log2_pow2(1) -> 0;
log2_pow2(N) when N > 0 -> 1 + log2_pow2(N bsr 1).

% Check if we can use power-of-2 shift optimization for div
% Requires: divisor is power of 2, dividend is non-negative, fits in small integer
can_inline_pow2_div({Min1, Max1}, Arg2Value, MMod) when
    is_integer(Min1),
    is_integer(Max1),
    Min1 >= 0,
    is_integer(Arg2Value),
    Arg2Value > 0,
    Arg2Value band (Arg2Value - 1) =:= 0
->
    {_MinSafe, MaxSafe} = small_integer_bounds(MMod),
    Max1 =< MaxSafe;
can_inline_pow2_div(_, _, _) ->
    false.

% Check if we can use power-of-2 AND optimization for rem
% Same requirements as pow2 div
can_inline_pow2_rem({Min1, Max1}, Arg2Value, MMod) when
    is_integer(Min1),
    is_integer(Max1),
    Min1 >= 0,
    is_integer(Arg2Value),
    Arg2Value > 0,
    Arg2Value band (Arg2Value - 1) =:= 0
->
    {_MinSafe, MaxSafe} = small_integer_bounds(MMod),
    Max1 =< MaxSafe;
can_inline_pow2_rem(_, _, _) ->
    false.

% A power-of-2 divisor with a dividend proven to be a small integer but of
% unknown sign: the shift form still applies, with the bias that turns the
% flooring shift into Erlang's truncation toward zero (divrem_lit_pow2_body).
% This needs no runtime tag test, unlike the untyped fast path.
can_inline_pow2_divrem_signed({Min1, Max1}, Arg2Value, MMod) when
    is_integer(Min1), is_integer(Max1)
->
    {MinSafe, MaxSafe} = small_integer_bounds(MMod),
    Min1 >= MinSafe andalso Max1 =< MaxSafe andalso
        pow2_divisor_shift(Arg2Value, MMod) =/= error;
can_inline_pow2_divrem_signed(_, _, _) ->
    false.

%% Shift-form div/rem for a proven small-integer dividend of unknown sign.
op_gc_bif2_divrem_pow2_signed(MMod, MSt0, BackendOp, Arg1, Arg2Value, Dest) ->
    {ok, Shift} = pow2_divisor_shift(Arg2Value, MMod),
    {MSt1, Reg1} = MMod:move_to_native_register(MSt0, Arg1),
    divrem_lit_pow2_body(MMod, MSt1, BackendOp, Reg1, Shift, Dest).

op_gc_bif2_div(MMod, MSt0, FailLabel, Live, Bif, Arg1, Arg2, Dest, Range1, Range2) when
    is_integer(Arg2)
->
    Arg2Value = Arg2 bsr 4,
    case can_inline_pow2_div(Range1, Arg2Value, MMod) of
        true ->
            % Power-of-2 division: X div 2^k = X >> k for non-negative X
            % The shift by (4+Shift) discards both the 4 tag bits and applies
            % the division shift in one operation, so no AND to strip tags is needed.
            Shift = log2_pow2(Arg2Value),
            {MSt1, Reg1} = MMod:move_to_native_register(MSt0, Arg1),
            {MSt2, Reg1} = MMod:shift_right_arith(MSt1, {free, Reg1}, 4 + Shift),
            MSt3 = MMod:shift_left(MSt2, Reg1, 4),
            MSt4 = MMod:or_(MSt3, Reg1, ?TERM_INTEGER_TAG),
            MSt5 = MMod:move_to_vm_register(MSt4, Reg1, Dest),
            MMod:free_native_registers(MSt5, [Reg1, Dest]);
        false ->
            case can_inline_pow2_divrem_signed(Range1, Arg2Value, MMod) of
                true ->
                    op_gc_bif2_divrem_pow2_signed(MMod, MSt0, div_, Arg1, Arg2Value, Dest);
                false ->
                    case can_inline_div(Range1, Range2, MMod, MSt0) of
                        true ->
                            {MSt1, Reg1} = MMod:move_to_native_register(MSt0, Arg1),
                            % Shift right by 4 discards the tag bits
                            {MSt2, Reg1} = MMod:shift_right_arith(MSt1, {free, Reg1}, 4),
                            {MSt3, Reg2} = MMod:move_to_native_register(MSt2, Arg2Value),
                            {MSt4, QuotientReg} = MMod:div_(MSt3, Reg1, Reg2),
                            MSt5 = MMod:shift_left(MSt4, QuotientReg, 4),
                            MSt6 = MMod:or_(MSt5, QuotientReg, ?TERM_INTEGER_TAG),
                            MSt7 = MMod:move_to_vm_register(MSt6, QuotientReg, Dest),
                            MMod:free_native_registers(MSt7, [QuotientReg, Reg1, Reg2, Dest]);
                        false ->
                            op_gc_bif2_divrem_lit_fallback(
                                div_, MMod, MSt0, FailLabel, Live, Bif, Arg1, Arg2, Arg2Value, Dest
                            )
                    end
            end
    end;
op_gc_bif2_div(MMod, MSt0, FailLabel, Live, Bif, Arg1, Arg2, Dest, Range1, Range2) ->
    case can_inline_div(Range1, Range2, MMod, MSt0) of
        true ->
            {MSt1, Reg1} = MMod:move_to_native_register(MSt0, Arg1),
            {MSt2, Reg2} = MMod:move_to_native_register(MSt1, Arg2),
            % Shift right by 4 discards the tag bits
            {MSt3, Reg1} = MMod:shift_right_arith(MSt2, {free, Reg1}, 4),
            {MSt4, Reg2} = MMod:shift_right_arith(MSt3, {free, Reg2}, 4),
            {MSt5, QuotientReg} = MMod:div_(MSt4, Reg1, Reg2),
            MSt6 = MMod:shift_left(MSt5, QuotientReg, 4),
            MSt7 = MMod:or_(MSt6, QuotientReg, ?TERM_INTEGER_TAG),
            MSt8 = MMod:move_to_vm_register(MSt7, QuotientReg, Dest),
            MMod:free_native_registers(MSt8, [QuotientReg, Reg1, Reg2, Dest]);
        false ->
            op_gc_bif2_div_rem_guarded(
                div_, MMod, MSt0, FailLabel, Live, Bif, Arg1, Arg2, Dest, Range1, Range2
            )
    end.

op_gc_bif2_rem(MMod, MSt0, FailLabel, Live, Bif, Arg1, Arg2, Dest, Range1, Range2) when
    is_integer(Arg2)
->
    Arg2Value = Arg2 bsr 4,
    case can_inline_pow2_rem(Range1, Arg2Value, MMod) of
        true ->
            % Power-of-2 remainder: X rem 2^k = X AND (2^k - 1) for non-negative X
            % Applied directly on tagged value: AND with ((2^k - 1) << 4 | tag)
            Mask = ((Arg2Value - 1) bsl 4) bor ?TERM_INTEGER_TAG,
            {MSt1, Reg1} = MMod:move_to_native_register(MSt0, Arg1),
            {MSt2, Reg1} = MMod:and_(MSt1, {free, Reg1}, Mask),
            MSt3 = MMod:move_to_vm_register(MSt2, Reg1, Dest),
            MMod:free_native_registers(MSt3, [Reg1, Dest]);
        false ->
            case can_inline_pow2_divrem_signed(Range1, Arg2Value, MMod) of
                true ->
                    op_gc_bif2_divrem_pow2_signed(MMod, MSt0, rem_, Arg1, Arg2Value, Dest);
                false ->
                    case can_inline_div(Range1, Range2, MMod, MSt0) of
                        true ->
                            {MSt1, Reg1} = MMod:move_to_native_register(MSt0, Arg1),
                            % Shift right by 4 discards the tag bits
                            {MSt2, Reg1} = MMod:shift_right_arith(MSt1, {free, Reg1}, 4),
                            {MSt3, Reg2} = MMod:move_to_native_register(MSt2, Arg2Value),
                            {MSt4, RemReg} = MMod:rem_(MSt3, Reg1, Reg2),
                            MSt5 = MMod:shift_left(MSt4, RemReg, 4),
                            MSt6 = MMod:or_(MSt5, RemReg, ?TERM_INTEGER_TAG),
                            MSt7 = MMod:move_to_vm_register(MSt6, RemReg, Dest),
                            MMod:free_native_registers(MSt7, [RemReg, Reg1, Reg2, Dest]);
                        false ->
                            op_gc_bif2_divrem_lit_fallback(
                                rem_, MMod, MSt0, FailLabel, Live, Bif, Arg1, Arg2, Arg2Value, Dest
                            )
                    end
            end
    end;
op_gc_bif2_rem(MMod, MSt0, FailLabel, Live, Bif, Arg1, Arg2, Dest, Range1, Range2) ->
    case can_inline_div(Range1, Range2, MMod, MSt0) of
        true ->
            {MSt1, Reg1} = MMod:move_to_native_register(MSt0, Arg1),
            {MSt2, Reg2} = MMod:move_to_native_register(MSt1, Arg2),
            % Shift right by 4 discards the tag bits
            {MSt3, Reg1} = MMod:shift_right_arith(MSt2, {free, Reg1}, 4),
            {MSt4, Reg2} = MMod:shift_right_arith(MSt3, {free, Reg2}, 4),
            {MSt5, RemReg} = MMod:rem_(MSt4, Reg1, Reg2),
            MSt6 = MMod:shift_left(MSt5, RemReg, 4),
            MSt7 = MMod:or_(MSt6, RemReg, ?TERM_INTEGER_TAG),
            MSt8 = MMod:move_to_vm_register(MSt7, RemReg, Dest),
            MMod:free_native_registers(MSt8, [RemReg, Reg1, Reg2, Dest]);
        false ->
            op_gc_bif2_div_rem_guarded(
                rem_, MMod, MSt0, FailLabel, Live, Bif, Arg1, Arg2, Dest, Range1, Range2
            )
    end.

%% A literal divisor whose dividend the compiler could not pin down well enough
%% to inline unguarded. This is the same situation the untyped dispatch clause
%% handles, so use the same emitter: knowing the type is an integer must never
%% produce worse code than not knowing it at all. Falls back to the plain BIF
%% call only when the runtime path does not apply.
op_gc_bif2_divrem_lit_fallback(
    BackendOp, MMod, MSt0, FailLabel, Live, Bif, Arg1, Arg2, Arg2Value, Dest
) ->
    %% A power-of-two divisor needs no hardware divide at all, so the fast path
    %% is worth taking even on a backend without one.
    HasDivide = MMod:supports_div(MSt0),
    IsPow2 = pow2_divisor_shift(Arg2Value, MMod) =/= error,
    case
        Arg2Value >= 1 andalso (IsPow2 orelse HasDivide) andalso
            addsub_fastpath_reloadable(Arg1)
    of
        true ->
            op_gc_bif2_divrem_lit_runtime(
                MMod, MSt0, FailLabel, Live, Bif, BackendOp, Arg1, Arg2, Dest
            );
        false ->
            op_gc_bif2_default(MMod, MSt0, FailLabel, Live, Bif, Arg1, Arg2, Dest)
    end.

%% @doc Inline div/rem when both operands are proven integers (any range) and
%% the divisor is proven positive (so it is never 0 and never -1, ruling out
%% div-by-zero and the MIN div -1 overflow). The operands may still be bignums
%% at runtime, so guard on both having the small-integer tag: if both are small
%% the inline native sdiv/rem path runs, otherwise fall back to the BIF (which
%% handles bignums). This removes the out-of-line call from the common small-int
%% case (e.g. `X rem I` in a loop where the compiler proves I >= 1 but unbounded
%% above). Op is rem_ or div_.
op_gc_bif2_div_rem_guarded(Op, MMod, MSt0, FailLabel, Live, Bif, Arg1, Arg2, Dest, Range1, Range2) ->
    Outline =
        outline_cold_arm(MMod, Dest) andalso addsub_fastpath_reloadable(Arg1) andalso
            addsub_fastpath_reloadable(Arg2),
    case can_inline_div_guarded(Range1, Range2, MMod, MSt0) of
        true when Outline ->
            outlined_cold_arm(
                MMod,
                MSt0,
                fun(CSt, Site) ->
                    op_gc_bif2_default(MMod, CSt, FailLabel, Live, Bif, Arg1, Arg2, Dest, Site)
                end,
                fun(HSt0, Cold) ->
                    op_gc_bif2_div_rem_hot(Op, MMod, HSt0, Arg1, Arg2, Dest, Cold)
                end
            );
        true ->
            {MSt1, Reg1} = MMod:move_to_native_register(MSt0, Arg1),
            {MSt2, Reg2} = MMod:move_to_native_register(MSt1, Arg2),
            %% Both small ints iff (Reg1 band Reg2) has all tag bits set, since
            %% the small-integer tag is all four low bits (?TERM_INTEGER_TAG).
            {MSt3, TagReg} = MMod:copy_to_native_register(MSt2, Reg1),
            {MSt4, TagReg} = MMod:and_(MSt3, {free, TagReg}, Reg2),
            %% The masked-compare condition only supports '!=', so the TRUE
            %% block is the bignum (slow) path and the FALSE block is the
            %% both-small (fast) path.
            MSt5 = MMod:if_else_block(
                MSt4,
                {{free, TagReg}, '&', ?TERM_IMMED_TAG_MASK, '!=', ?TERM_INTEGER_TAG},
                fun(BSt0) ->
                    %% Slow path: at least one bignum. Call the BIF.
                    op_gc_bif2_default(MMod, BSt0, FailLabel, Live, Bif, Arg1, Arg2, Dest)
                end,
                fun(BSt0) ->
                    div_rem_smallint_body(Op, MMod, BSt0, Reg1, Reg2, Dest)
                end
            ),
            MMod:free_native_registers(MSt5, [Reg1, Reg2, Dest]);
        false ->
            op_gc_bif2_default(MMod, MSt0, FailLabel, Live, Bif, Arg1, Arg2, Dest)
    end.

%% Hot arm of the guarded div/rem: branch to Cold unless both operands are small
%% integers, then divide natively.
op_gc_bif2_div_rem_hot(Op, MMod, MSt0, Arg1, Arg2, Dest, Cold) ->
    {MSt1, Reg1} = MMod:move_to_native_register(MSt0, Arg1),
    {MSt2, Reg2} = MMod:move_to_native_register(MSt1, Arg2),
    MSt3 = both_small_ints_or_jump(MMod, MSt2, Reg1, Reg2, Cold),
    MSt4 = div_rem_smallint_body(Op, MMod, MSt3, Reg1, Reg2, Dest),
    MMod:free_native_registers(MSt4, [Reg1, Reg2, Dest]).

%% Untag both operands, divide natively, retag into Dest. Reg1 and Reg2 are left
%% alone, so the caller can still hand the originals to the BIF.
div_rem_smallint_body(Op, MMod, MSt0, Reg1, Reg2, Dest) ->
    {MSt1, R1} = MMod:copy_to_native_register(MSt0, Reg1),
    {MSt2, R1} = MMod:shift_right_arith(MSt1, {free, R1}, 4),
    {MSt3, R2} = MMod:copy_to_native_register(MSt2, Reg2),
    {MSt4, R2} = MMod:shift_right_arith(MSt3, {free, R2}, 4),
    {MSt5, ResReg} = MMod:Op(MSt4, R1, R2),
    MSt6 = MMod:shift_left(MSt5, ResReg, 4),
    MSt7 = MMod:or_(MSt6, ResReg, ?TERM_INTEGER_TAG),
    MSt8 = MMod:move_to_vm_register(MSt7, ResReg, Dest),
    MMod:free_native_registers(MSt8, [ResReg, R1, R2]).

%% @doc Like can_inline_div but for the runtime-guarded path: requires the
%% backend to support native div, and the divisor range to prove the divisor is
%% strictly positive (Min2 >= 1). The dividend may be any integer (the small-int
%% guard at runtime catches bignums); we only need to rule out divide-by-zero
%% and the MIN/-1 overflow, both of which a positive divisor guarantees.
can_inline_div_guarded(_Range1, Range2, MMod, MSt) ->
    case MMod:supports_div(MSt) of
        false ->
            false;
        true ->
            case Range2 of
                {Min2, _Max2} when is_integer(Min2), Min2 >= 1 -> true;
                _ -> false
            end
    end.

% Helper to unwrap typed arguments
unwrap_typed({typed, Arg, _Type}) -> Arg;
unwrap_typed(Arg) -> Arg.

% Optimized >= comparison for typed integers
% Test if Arg1 >= Arg2, jump to Label if false (i.e., if Arg1 < Arg2)
op_is_ge(
    MMod,
    MSt0,
    Label,
    {typed, Arg1, {t_integer, Range1}},
    {typed, Arg2, {t_integer, Range2}}
) ->
    case is_small_integer_range(Range1, Range2, MMod) of
        true ->
            %% Both known small integers: tagged-value comparison works because
            %% both have the same tag bits (15) in the low 4 positions, so the
            %% relative order matches the integer order.
            jump_to_label_if_words(MMod, MSt0, Label, Arg1, '<', Arg2);
        false ->
            op_is_ge_default(MMod, MSt0, Label, Arg1, Arg2)
    end;
op_is_ge(MMod, MSt0, Label, Arg1, {typed, Arg2, {t_integer, _Range}}) when is_integer(Arg1) ->
    % Arg1 is integer literal (already tagged by decode_compact_term), Arg2 is typed integer
    % If Arg2 is boxed (bignum), the comparison result depends on the sign
    compare_integer_with_literal(MMod, MSt0, Label, Arg2, '==', fun(BSt0, Op) ->
        % Arg1 is already tagged, use it directly
        cond_jump_to_label({Arg1, '<', Op}, Label, MMod, BSt0)
    end);
op_is_ge(MMod, MSt0, Label, {typed, Arg1, {t_integer, _Range}}, Arg2) when is_integer(Arg2) ->
    % Arg1 is typed integer, Arg2 is integer literal (already tagged by decode_compact_term)
    % If Arg1 is boxed (bignum), the comparison result depends on the sign
    compare_integer_with_literal(MMod, MSt0, Label, Arg1, '!=', fun(BSt0, Op) ->
        % Arg2 is already tagged, use it directly
        cond_jump_to_label({Op, '<', Arg2}, Label, MMod, BSt0)
    end);
% Fallback: use term_compare
op_is_ge(MMod, MSt0, Label, Arg1, Arg2) ->
    op_is_ge_default(MMod, MSt0, Label, Arg1, Arg2).

%% Arg is an integer: a large one is less or greater than any literal depending on
%% its sign only, and jumps to Label if it is positive (JumpIfPositive is '==') or
%% negative ('!='). Compare emits the comparison of a small one.
compare_integer_with_literal(MMod, MSt0, Label, Arg, JumpIfPositive, Compare) ->
    {MSt1, Op, Own} = test_operand(MMod, MSt0, Arg),
    MSt2 = MMod:if_else_block(
        MSt1,
        {Op, '&', ?TERM_IMMED_TAG_MASK, '!=', ?TERM_INTEGER_TAG},
        fun(BSt0) ->
            {BSt1, BoxedReg} = untagged_copy(MMod, BSt0, Op),
            BSt2 = MMod:move_array_element(BSt1, BoxedReg, 0, BoxedReg),
            {BSt3, TagReg} = MMod:and_(BSt2, {free, BoxedReg}, ?TERM_BOXED_TAG_MASK),
            cond_jump_to_label(
                {{free, TagReg}, JumpIfPositive, ?TERM_BOXED_POSITIVE_INTEGER}, Label, MMod, BSt3
            )
        end,
        fun(BSt0) -> Compare(BSt0, Op) end
    ),
    release_test_operand(MMod, MSt2, Op, Own).

op_is_ge_default(MMod, MSt0, Label, Arg1, Arg2) ->
    %% is_ge jumps to Label when Arg1 < Arg2 (i.e. NOT >=).
    emit_term_comparison(MMod, MSt0, Label, Arg1, '<', Arg2, fun() ->
        emit_smallint_compare_fastpath(
            MMod,
            MSt0,
            Label,
            Arg1,
            Arg2,
            ?TERM_COMPARE_NO_OPTS,
            fun(BSt0, A1, A2) -> cond_jump_to_label({A1, '<', A2}, Label, MMod, BSt0) end,
            ?TERM_LESS_THAN
        )
    end).

%% Optimized < comparison for typed integers.
%% Semantic: jump to Label if Arg1 >= Arg2 (i.e., NOT(Arg1 < Arg2)).
%%
%% Both-small-integer case: tagged cmp + if_else_block to invert.
op_is_lt(
    MMod,
    MSt0,
    Label,
    {typed, Arg1, {t_integer, Range1}},
    {typed, Arg2, {t_integer, Range2}}
) ->
    case is_small_integer_range(Range1, Range2, MMod) of
        true ->
            jump_to_label_if_words(MMod, MSt0, Label, Arg1, '>=', Arg2);
        false ->
            op_is_lt_default(MMod, MSt0, Label, Arg1, Arg2)
    end;
%% Fallback: use term_compare. The literal-first and typed-literal-second
%% cases never reach here: OTP's beam_jump rewrites `is_lt` with a typed
%% integer arg and an integer literal arg to `is_ge` with args swapped.
op_is_lt(MMod, MSt0, Label, Arg1, Arg2) ->
    op_is_lt_default(MMod, MSt0, Label, Arg1, Arg2).

op_is_lt_default(MMod, MSt0, Label, Arg1, Arg2) ->
    %% is_lt jumps to Label when Arg1 >= Arg2 (i.e. NOT <). There is no direct
    %% ">=" condition, so express it as if_else_block on "<": the false branch
    %% (Arg1 >= Arg2) jumps.
    emit_term_comparison(MMod, MSt0, Label, Arg1, '>=', Arg2, fun() ->
        emit_smallint_compare_fastpath(
            MMod,
            MSt0,
            Label,
            Arg1,
            Arg2,
            ?TERM_COMPARE_NO_OPTS,
            fun(BSt0, A1, A2) ->
                MMod:if_else_block(
                    BSt0,
                    {A1, '<', A2},
                    fun(B0) -> B0 end,
                    fun(B0) -> MMod:jump_to_label(B0, Label) end
                )
            end,
            ?TERM_GREATER_THAN + ?TERM_EQUALS
        )
    end).

op_is_not_equal(MMod, MSt0, Label, Arg1, Arg2) ->
    %% is_not_equal (/=) jumps to Label when the operands ARE equal. Mirror of
    %% op_is_equal: for two small integers /= agrees with =/=, so the tagged
    %% compare is valid, and identical operands are equal whatever their type.
    emit_term_comparison(MMod, MSt0, Label, Arg1, '==', Arg2, fun() ->
        emit_smallint_compare_fastpath(
            MMod,
            MSt0,
            Label,
            Arg1,
            Arg2,
            ?TERM_COMPARE_EQUAL_ONLY,
            fun(BSt0, A1, A2) -> cond_jump_to_label({A1, '==', A2}, Label, MMod, BSt0) end,
            ?TERM_EQUALS
        )
    end).

%% Optimized =:= comparison for typed args.
%% is_eq_exact Label, Arg1, Arg2: jump to Label if Arg1 =/= Arg2.
%%
%% For typed small-int + typed small-int (both ranges fit small_integer_bounds),
%% inline as a direct cmp on tagged values: equal iff tagged values equal.
op_is_eq_exact(
    MMod, MSt0, Label, {typed, Arg1, {t_integer, Range1}}, {typed, Arg2, {t_integer, Range2}}
) ->
    case is_small_integer_range(Range1, Range2, MMod) of
        true ->
            jump_to_label_if_words(MMod, MSt0, Label, Arg1, '!=', Arg2);
        false ->
            op_is_eq_exact_default(MMod, MSt0, Label, Arg1, Arg2)
    end;
%% No literal-first clause: OTP's beam_ssa_codegen always emits is_eq_exact
%% with the literal as the second argument.
op_is_eq_exact(MMod, MSt0, Label, Arg1, Arg2) when is_integer(Arg2) ->
    %% Immediate Arg2 (small int literal): a single tagged cmp is exact for
    %% ANY Arg1, no type test needed — an immediate's low tag bits (1111)
    %% can never appear in a boxed/list pointer word, and boxed integers
    %% are normalized so a bignum is never =:= to a small literal.
    %% The compare only reads Arg1, so name it where it already lives.
    {MSt1, Op, Own} = single_test_operand(MMod, MSt0, unwrap_typed(Arg1)),
    cond_jump_to_label({test_operand_arg(Op, Own), '!=', Arg2}, Label, MMod, MSt1);
op_is_eq_exact(MMod, MSt0, Label, Arg1, Arg2) ->
    %% Either operand's type proves it is a non-boxed immediate (see
    %% is_immediate_type/1): exact equality is then a single native word
    %% compare, with no runtime tag test and no term_compare fallback. Unlike
    %% the small-integer clause above this needs no range check — every atom is
    %% immediate.
    case is_immediate_typed(Arg1) orelse is_immediate_typed(Arg2) of
        true ->
            op_is_exact_eq_immediate(MMod, MSt0, Label, Arg1, Arg2, '!=');
        false ->
            op_is_eq_exact_default(MMod, MSt0, Label, Arg1, Arg2)
    end.

%% Single native word compare for exact (in)equality when one operand carries a
%% provably-immediate type. Correct because an immediate term (atom, nil) is
%% =:= to another term iff their tagged words are bit-identical: two distinct
%% immediates differ in their words, and a boxed term's word (a tagged pointer)
%% never collides with an immediate's word. JumpCond is '!=' for is_eq_exact
%% (jump to Label when NOT equal) or '==' for is_ne_exact (jump when equal).
op_is_exact_eq_immediate(MMod, MSt0, Label, Arg1, Arg2, JumpCond) ->
    jump_to_label_if_words(MMod, MSt0, Label, Arg1, JumpCond, Arg2).

%% Jump to Label if the comparison of the words of Arg1 and Arg2 holds, Op being '<', '>=',
%% '==' or '!='. A backend that can compare a register with memory exports
%% jump_to_label_if_words/3. Others have both in registers.
jump_to_label_if_words(MMod, MSt0, Label, Arg1, Op, Arg2) ->
    Value1 = unwrap_typed(Arg1),
    Value2 = unwrap_typed(Arg2),
    case erlang:function_exported(MMod, jump_to_label_if_words, 3) of
        true ->
            MMod:jump_to_label_if_words(MSt0, {Value1, Op, Value2}, Label);
        false ->
            {MSt1, Op1, Own1} = test_operand(MMod, MSt0, Value1),
            {MSt2, Op2, Own2} = test_operand(MMod, MSt1, Value2),
            Left = test_operand_arg(Op1, Own1),
            MSt3 =
                case Op of
                    '>=' ->
                        MMod:if_else_block(
                            MSt2,
                            {Left, '<', Op2},
                            fun(BSt0) -> BSt0 end,
                            fun(BSt0) -> MMod:jump_to_label(BSt0, Label) end
                        );
                    _ ->
                        cond_jump_to_label({Left, Op, Op2}, Label, MMod, MSt2)
                end,
            release_test_operand(MMod, MSt3, Op2, Own2)
    end.

%% A decoded operand that is an immediate, or whose static type proves it is one.
is_immediate_typed({typed, _Arg, Type}) -> is_immediate_type(Type);
is_immediate_typed(Arg) when is_integer(Arg) -> true;
is_immediate_typed(_) -> false.

%% Types whose every inhabitant is a non-boxed immediate term. `t_atom' (all
%% atoms are immediates) and `nil' (the empty list) qualify. Small integers are
%% immediate too but a `t_integer' range may include bignums, so they are
%% handled by the range-based clauses. `pid'/`port' are excluded because
%% external pids/ports are boxed.
is_immediate_type(t_atom) -> true;
is_immediate_type(nil) -> true;
is_immediate_type(_) -> false.

op_is_eq_exact_default(MMod, MSt0, Label, Arg1, Arg2) ->
    %% is_eq_exact jumps to Label when the operands are NOT equal.
    emit_term_comparison(MMod, MSt0, Label, Arg1, '=/=', Arg2, fun() ->
        emit_exact_equality_fastpath(MMod, MSt0, Label, Arg1, Arg2, not_equal)
    end).

%% Exact (=:=) equality needs no ordering: identical terms are equal, and a
%% term with an immediate primary tag (atom, small integer, nil, local
%% pid/port) is equal only to itself -- boxed integers are normalized, so no
%% boxed term is exactly equal to an immediate. Inline:
%%   if A == B                  -> equal
%%   else if A or B immediate   -> not equal
%%   else                       -> term_compare fallback
%% JumpOn selects whether Label is taken on equal (is_ne_exact) or not_equal
%% (is_eq_exact).
emit_exact_equality_fastpath(MMod, MSt0, Label, Arg1, Arg2, JumpOn) ->
    {MSt1, Arg1Reg, Own1} = test_operand(MMod, MSt0, unwrap_typed(Arg1)),
    {MSt2, Arg2Reg, Own2} = test_operand(MMod, MSt1, unwrap_typed(Arg2)),
    JumpMask =
        case JumpOn of
            not_equal -> ?TERM_LESS_THAN + ?TERM_GREATER_THAN;
            equal -> ?TERM_EQUALS
        end,
    Fallback = fun(BSt0) ->
        {BSt1, ResultReg} = MMod:call_primitive(BSt0, ?PRIM_TERM_COMPARE, [
            ctx,
            jit_state,
            test_operand_arg(Arg1Reg, Own1),
            test_operand_arg(Arg2Reg, Own2),
            ?TERM_COMPARE_EXACT bor ?TERM_COMPARE_EQUAL_ONLY
        ]),
        BSt2 = handle_error_if(
            {'(int)', ResultReg, '==', ?TERM_COMPARE_MEMORY_ALLOC_FAIL}, MMod, BSt1
        ),
        cond_jump_to_label({{free, ResultReg}, '&', JumpMask, '!=', 0}, Label, MMod, BSt2)
    end,
    Equal = fun(BSt0) ->
        BSt1 = MMod:free_native_registers(BSt0, [Arg1Reg, Arg2Reg]),
        case JumpOn of
            equal -> MMod:jump_to_label(BSt1, Label);
            not_equal -> BSt1
        end
    end,
    Unequal = fun(BSt0) ->
        BSt1 = MMod:free_native_registers(BSt0, [Arg1Reg, Arg2Reg]),
        case JumpOn of
            not_equal -> MMod:jump_to_label(BSt1, Label);
            equal -> BSt1
        end
    end,
    %% Backends exporting supports_inline_tuple2_eq/0 also resolve the
    %% pervasive 2-tuple-record shape (#b_var{} and friends) inline; other
    %% shapes still fall back to the C comparator.
    Deep =
        case erlang:function_exported(MMod, supports_inline_tuple2_eq, 0) of
            true ->
                fun(N1) ->
                    emit_tuple2_exact_eq(
                        MMod, N1, Arg1Reg, Arg2Reg, Label, JumpOn, Fallback
                    )
                end;
            false ->
                Fallback
        end,
    MMod:if_else_block(
        MSt2,
        {Arg1Reg, '==', Arg2Reg},
        Equal,
        fun(NeSt0) ->
            MMod:if_else_block(
                NeSt0,
                {Arg1Reg, '&', ?TERM_PRIMARY_MASK, '!=', ?TERM_PRIMARY_IMMED},
                fun(N0) ->
                    MMod:if_else_block(
                        N0,
                        {Arg2Reg, '&', ?TERM_PRIMARY_MASK, '!=', ?TERM_PRIMARY_IMMED},
                        Deep,
                        Unequal
                    )
                end,
                Unequal
            )
        end
    ).

%% Inline exact (in)equality for two non-immediate operands, resolving the
%% 2-tuple-of-scalars shape without the C comparator:
%%   - different primary tags (list vs boxed): never exactly equal
%%   - both boxed, first is a 2-tuple: a boxed term with a different header
%%     is never exactly equal to it (tuple headers encode arity; no other
%%     boxed type shares the tuple header)
%%   - element pairs that are identical are equal; unequal pairs that are
%%     BOTH immediates are unequal; anything else defers to the fallback
%% The equal/unequal outcomes do NOT free the operand registers (the shared
%% fallback stub still consumes them); they are freed once at the join.
emit_tuple2_exact_eq(MMod, MSt0, Arg1Reg, Arg2Reg, Label, JumpOn, Fallback) ->
    Tuple2Header = (2 bsl 6) bor ?TERM_BOXED_TUPLE,
    ANotBoxedRef = make_ref(),
    UneqRef = make_ref(),
    FallRef = make_ref(),
    DoneRef = make_ref(),
    Eq1Ref = make_ref(),
    Eq2Ref = make_ref(),
    M1 = cond_jump_to_label(
        {Arg1Reg, '&', ?TERM_PRIMARY_MASK, '!=', ?TERM_PRIMARY_BOXED}, ANotBoxedRef, MMod, MSt0
    ),
    %% Arg1 boxed; a non-boxed Arg2 (list) is never exactly equal.
    M2 = cond_jump_to_label(
        {Arg2Reg, '&', ?TERM_PRIMARY_MASK, '!=', ?TERM_PRIMARY_BOXED}, UneqRef, MMod, M1
    ),
    {M3, P1} = untagged_copy(MMod, M2, Arg1Reg),
    {M4, H1} = MMod:get_array_element(M3, P1, 0),
    M5 = cond_jump_to_label({{free, H1}, '!=', Tuple2Header}, FallRef, MMod, M4),
    {M6, P2} = untagged_copy(MMod, M5, Arg2Reg),
    {M7, H2} = MMod:get_array_element(M6, P2, 0),
    M8 = cond_jump_to_label({{free, H2}, '!=', Tuple2Header}, UneqRef, MMod, M7),
    %% element 0
    {M9, E1a} = MMod:get_array_element(M8, P1, 1),
    {M10, E2a} = MMod:get_array_element(M9, P2, 1),
    M11 = cond_jump_to_label({E1a, '==', E2a}, Eq1Ref, MMod, M10),
    %% unequal words: both immediate -> unequal, else fallback
    {M12, TandA} = MMod:and_(M11, {free, E1a}, E2a),
    M13 = MMod:free_native_registers(M12, [E2a]),
    M14 = cond_jump_to_label(
        {{free, TandA}, '&', ?TERM_PRIMARY_MASK, '!=', ?TERM_PRIMARY_IMMED}, FallRef, MMod, M13
    ),
    M15 = MMod:jump_to_label(M14, UneqRef),
    M16 = MMod:add_label(M15, Eq1Ref),
    %% element 1
    {M17, E1b} = MMod:get_array_element(M16, P1, 2),
    {M18, E2b} = MMod:get_array_element(M17, P2, 2),
    M19 = MMod:free_native_registers(M18, [P1, P2]),
    M20 = cond_jump_to_label({E1b, '==', E2b}, Eq2Ref, MMod, M19),
    {M21, TandB} = MMod:and_(M20, {free, E1b}, E2b),
    M22 = MMod:free_native_registers(M21, [E2b]),
    M23 = cond_jump_to_label(
        {{free, TandB}, '&', ?TERM_PRIMARY_MASK, '!=', ?TERM_PRIMARY_IMMED}, FallRef, MMod, M22
    ),
    M24 = MMod:jump_to_label(M23, UneqRef),
    M25 = MMod:add_label(M24, Eq2Ref),
    %% EQUAL outcome (operand registers freed at the join)
    M26 =
        case JumpOn of
            equal -> MMod:jump_to_label(M25, Label);
            not_equal -> M25
        end,
    M27 = MMod:jump_to_label(M26, DoneRef),
    %% Arg1 not boxed (list): a boxed Arg2 is never exactly equal; two lists
    %% defer to the fallback.
    M28 = MMod:add_label(M27, ANotBoxedRef),
    M29 = cond_jump_to_label(
        {Arg2Reg, '&', ?TERM_PRIMARY_MASK, '!=', ?TERM_PRIMARY_BOXED}, FallRef, MMod, M28
    ),
    %% fall through: list vs boxed -> unequal
    M30 = MMod:add_label(M29, UneqRef),
    M31 =
        case JumpOn of
            not_equal -> MMod:jump_to_label(M30, Label);
            equal -> M30
        end,
    M32 = MMod:jump_to_label(M31, DoneRef),
    %% shared fallback stub (consumes the operand registers)
    M33 = MMod:add_label(M32, FallRef),
    M34 = Fallback(M33),
    M35 = MMod:add_label(M34, DoneRef),
    MMod:free_native_registers(M35, [Arg1Reg, Arg2Reg]).

%% Jump to Label if the comparison of Arg1 with Arg2 holds, Op being '<', '>=', '==', '!=',
%% '=:=' or '=/='. A backend that has jump_to_label_if_terms/3 has its own code for this,
%% which has to give the same results as term_compare() for all terms. Others get the one
%% that Default emits.
emit_term_comparison(MMod, MSt0, Label, Arg1, Op, Arg2, Default) ->
    case erlang:function_exported(MMod, jump_to_label_if_terms, 3) of
        true ->
            MMod:jump_to_label_if_terms(
                MSt0, {unwrap_typed(Arg1), Op, unwrap_typed(Arg2)}, Label
            );
        false ->
            Default()
    end.

%% Emit a runtime small-integer fast path wrapping a term_compare fallback,
%% mirroring how BEAM's JIT inlines tagged-small-int comparison before calling
%% the generic comparator. If BOTH operands carry the small-integer tag at
%% runtime, FastFn emits the native tagged comparison; otherwise term_compare
%% is called and the result is masked with JumpMask to decide the jump.
%%
%% Correctness: two small integers are encoded as (v << 4) | TERM_INTEGER_TAG
%% with TERM_INTEGER_TAG == TERM_IMMED_TAG_MASK, so a signed comparison of the
%% tagged values has the same ordering as the integers, and they are equal iff
%% the tagged values are equal. For any other type combination we must use the
%% full comparator. FastFn is called with (State, Arg1, Arg2), which are operands
%% of a condition, and frees Arg1.
emit_smallint_compare_fastpath(MMod, MSt0, Label, Arg1, Arg2, CompareOpts, FastFn, JumpMask) ->
    {MSt1, Arg1Reg, Own1} = test_operand(MMod, MSt0, unwrap_typed(Arg1)),
    {MSt2, Arg2Reg, Own2} = test_operand(MMod, MSt1, unwrap_typed(Arg2)),
    %% Outer test on Arg1's tag; inner test on Arg2's tag. Only when both are
    %% small integers do we reach FastFn; every other path uses term_compare.
    Fallback = fun(BSt0) ->
        {BSt1, ResultReg} = MMod:call_primitive(BSt0, ?PRIM_TERM_COMPARE, [
            ctx,
            jit_state,
            test_operand_arg(Arg1Reg, Own1),
            test_operand_arg(Arg2Reg, Own2),
            CompareOpts
        ]),
        BSt2 = handle_error_if(
            {'(int)', ResultReg, '==', ?TERM_COMPARE_MEMORY_ALLOC_FAIL}, MMod, BSt1
        ),
        cond_jump_to_label({{free, ResultReg}, '&', JumpMask, '!=', 0}, Label, MMod, BSt2)
    end,
    %% Backends with the factorized compare stub resolve the common
    %% orderable shapes (lists with scalar heads, tuples by arity and
    %% leftmost scalar-unequal element, small int vs other immediate,
    %% immediate vs list) in one per-module stub before the C comparator;
    %% its verdict is consumed with the same JumpMask as the C result.
    NotSmallInt =
        case erlang:function_exported(MMod, compare_stub_call, 3) of
            true ->
                fun(N1) ->
                    {N2, StatusReg} = MMod:compare_stub_call(N1, Arg1Reg, Arg2Reg),
                    MMod:if_else_block(
                        N2,
                        {StatusReg, '==', 0},
                        fun(CSt0) ->
                            CSt1 = MMod:free_native_registers(CSt0, [StatusReg]),
                            Fallback(CSt1)
                        end,
                        fun(CSt0) ->
                            CSt1 = MMod:free_native_registers(CSt0, [Arg1Reg, Arg2Reg]),
                            cond_jump_to_label(
                                {{free, StatusReg}, '&', JumpMask, '!=', 0}, Label, MMod, CSt1
                            )
                        end
                    )
                end;
            false ->
                Fallback
        end,
    %% Identical operands (same immediate or same boxed pointer) compare
    %% equal for every ordering/equality op, so FastFn on the equal pair
    %% decides without the C comparator. Identical small-int pairs already
    %% resolve in the both-small-int branch below, so the check only pays
    %% on the not-small-int path — where compiler workloads compare shared
    %% subterms (atoms under ==, common list/tuple structure) constantly:
    %% ~16% of the compare-op calls reaching C on the OTP corpus have
    %% identical operands. Gated with the tuple2 machinery to keep other
    %% backends' generated code unchanged.
    NotSmallIntWithIdentity =
        case erlang:function_exported(MMod, supports_inline_tuple2_eq, 0) of
            true ->
                fun(ISt0) ->
                    MMod:if_else_block(
                        ISt0,
                        %% '(wide)': the guarded block is the whole
                        %% not-identical subtree, far past the short-branch
                        %% range of backends that have one.
                        {'(wide)', {Arg1Reg, '!=', Arg2Reg}},
                        NotSmallInt,
                        fun(BSt1) ->
                            BSt2 = FastFn(BSt1, test_operand_arg(Arg1Reg, Own1), Arg2Reg),
                            MMod:free_native_registers(BSt2, [Arg2Reg])
                        end
                    )
                end;
            false ->
                NotSmallInt
        end,
    MMod:if_else_block(
        MSt2,
        {Arg1Reg, '&', ?TERM_IMMED_TAG_MASK, '!=', ?TERM_INTEGER_TAG},
        %% Arg1 not a small integer: identity, then the tuple2 shape, then
        %% the fallback.
        NotSmallIntWithIdentity,
        %% Arg1 is a small integer: test Arg2.
        fun(BSt0) ->
            MMod:if_else_block(
                BSt0,
                {Arg2Reg, '&', ?TERM_IMMED_TAG_MASK, '!=', ?TERM_INTEGER_TAG},
                %% Arg2 not a small integer: fall back.
                Fallback,
                %% Both small integers: native tagged comparison.
                fun(BSt1) ->
                    BSt2 = FastFn(BSt1, test_operand_arg(Arg1Reg, Own1), Arg2Reg),
                    MMod:free_native_registers(BSt2, [Arg2Reg])
                end
            )
        end
    ).

%% Optimized =/= comparison for typed args. Mirror of op_is_eq_exact.
op_is_not_eq_exact(
    MMod, MSt0, Label, {typed, Arg1, {t_integer, Range1}}, {typed, Arg2, {t_integer, Range2}}
) ->
    case is_small_integer_range(Range1, Range2, MMod) of
        true ->
            jump_to_label_if_words(MMod, MSt0, Label, Arg1, '==', Arg2);
        false ->
            op_is_not_eq_exact_default(MMod, MSt0, Label, Arg1, Arg2)
    end;
%% No literal-first clause: OTP's beam_ssa_codegen always emits is_ne_exact
%% with the literal as the second argument.
op_is_not_eq_exact(MMod, MSt0, Label, Arg1, Arg2) when is_integer(Arg2) ->
    %% Single tagged cmp is exact for any Arg1: see op_is_eq_exact.
    {MSt1, Op, Own} = single_test_operand(MMod, MSt0, unwrap_typed(Arg1)),
    cond_jump_to_label({test_operand_arg(Op, Own), '==', Arg2}, Label, MMod, MSt1);
op_is_not_eq_exact(MMod, MSt0, Label, Arg1, Arg2) ->
    %% Immediate-typed operand: single native word compare (see op_is_eq_exact).
    case is_immediate_typed(Arg1) orelse is_immediate_typed(Arg2) of
        true ->
            op_is_exact_eq_immediate(MMod, MSt0, Label, Arg1, Arg2, '==');
        false ->
            op_is_not_eq_exact_default(MMod, MSt0, Label, Arg1, Arg2)
    end.

op_is_not_eq_exact_default(MMod, MSt0, Label, Arg1, Arg2) ->
    %% is_ne_exact jumps to Label when the operands ARE equal.
    emit_term_comparison(MMod, MSt0, Label, Arg1, '=:=', Arg2, fun() ->
        emit_exact_equality_fastpath(MMod, MSt0, Label, Arg1, Arg2, equal)
    end).

op_is_equal(MMod, MSt0, Label, Arg1, Arg2) ->
    %% is_equal (==) jumps to Label when the operands are NOT equal. For two
    %% small integers == agrees with =:=, so the tagged compare is valid.
    emit_term_comparison(MMod, MSt0, Label, Arg1, '!=', Arg2, fun() ->
        emit_smallint_compare_fastpath(
            MMod,
            MSt0,
            Label,
            Arg1,
            Arg2,
            ?TERM_COMPARE_EQUAL_ONLY,
            fun(BSt0, A1, A2) -> cond_jump_to_label({A1, '!=', A2}, Label, MMod, BSt0) end,
            ?TERM_LESS_THAN + ?TERM_GREATER_THAN
        )
    end).

%% OP_SELECT_VAL loop: emit a chain of cmp/branch comparisons. When both
%% sides are statically known to be immediates (atoms/small ints), we can
%% compare tagged values directly with cmp + b.eq. Otherwise fall back to
%% PRIM_TERM_COMPARE.
op_select_val_loop(MMod, MSt0, SrcValue, Rest0, N, State) when N > 0 ->
    case can_inline_select_val_src(SrcValue) of
        true ->
            op_select_val_inline_loop(MMod, MSt0, SrcValue, Rest0, N, State);
        false ->
            op_select_val_default_loop(MMod, MSt0, SrcValue, Rest0, N, State)
    end;
op_select_val_loop(_MMod, MSt0, _SrcValue, Rest, 0, _State) ->
    {MSt0, Rest}.

op_select_val_inline_loop(_MMod, MSt0, _SrcValue, Rest, 0, _State) ->
    {MSt0, Rest};
op_select_val_inline_loop(MMod, MSt0, SrcValue, Rest0, N, State) ->
    %% Load SrcValue ONCE and keep the register reserved across the whole
    %% chain. Re-materializing per iteration is incorrect for extended
    %% x-registers: they decode to {ptr, Reg} and move_to_native_register on
    %% a {ptr, _} is a destructive in-place dereference, so a second
    %% materialization would dereference the already-loaded value.
    {MSt1, SrcOp, Own} = test_operand(MMod, MSt0, unwrap_typed(SrcValue)),
    {MSt2, Rest} = op_select_val_inline_loop0(MMod, MSt1, SrcOp, Rest0, N, State),
    {release_test_operand(MMod, MSt2, SrcOp, Own), Rest}.

op_select_val_inline_loop0(_MMod, MSt0, _SrcReg, Rest, 0, _State) ->
    {MSt0, Rest};
op_select_val_inline_loop0(MMod, MSt0, SrcReg, Rest0, N, State) ->
    {MSt1, CmpValue, Rest1} = decode_compact_term(Rest0, MMod, MSt0, State),
    {JmpLabel, Rest2} = decode_label(Rest1),
    ?TRACE(", ~p => ~p", [CmpValue, JmpLabel]),
    MSt3 =
        case CmpValue of
            Imm when is_integer(Imm) ->
                cond_jump_to_label({SrcReg, '==', Imm}, JmpLabel, MMod, MSt1);
            _ ->
                Cmp = unwrap_typed(CmpValue),
                {MSt2a, CmpReg} = MMod:move_to_native_register(MSt1, Cmp),
                cond_jump_to_label({{free, CmpReg}, '==', SrcReg}, JmpLabel, MMod, MSt2a)
        end,
    op_select_val_inline_loop0(MMod, MSt3, SrcReg, Rest2, N - 1, State).

op_select_val_default_loop(_MMod, MSt0, _SrcValue, Rest, 0, _State) ->
    {MSt0, Rest};
op_select_val_default_loop(MMod, MSt0, SrcValue, Rest0, N, State) ->
    {MSt1, CmpValue, Rest1} = decode_compact_term(Rest0, MMod, MSt0, State),
    {JmpLabel, Rest2} = decode_label(Rest1),
    ?TRACE(", ~p => ~p", [CmpValue, JmpLabel]),
    {MSt2, ResultReg} = MMod:call_primitive(MSt1, ?PRIM_TERM_COMPARE, [
        ctx,
        jit_state,
        {free, unwrap_typed(CmpValue)},
        unwrap_typed(SrcValue),
        ?TERM_COMPARE_EXACT bor ?TERM_COMPARE_EQUAL_ONLY
    ]),
    MSt3 = handle_error_if(
        {'(int)', ResultReg, '==', ?TERM_COMPARE_MEMORY_ALLOC_FAIL}, MMod, MSt2
    ),
    MSt4 = cond_jump_to_label(
        {'(int)', {free, ResultReg}, '==', ?TERM_EQUALS}, JmpLabel, MMod, MSt3
    ),
    op_select_val_default_loop(MMod, MSt4, SrcValue, Rest2, N - 1, State).

%% A SrcValue is select_val-inline-able when it's known to be an immediate
%% term (atom, pid, or a small integer). Bignums use a boxed representation
%% so tagged-value comparison is not safe — fall back to PRIM_TERM_COMPARE.
can_inline_select_val_src({typed, _, t_atom}) -> true;
can_inline_select_val_src({typed, _, pid}) -> true;
can_inline_select_val_src(_) -> false.

%% Pure pre-scan of a select_val case list: succeeds iff every case value is
%% a static small-integer literal (no code emission happens for those, so
%% the scan can be discarded without corrupting backend state). Returns the
%% entries as {TaggedWord, Label} with the tagged word canonicalized to the
%% unsigned word representation, which is what the emitted unsigned cmp
%% sees at runtime (negative values become large unsigned words).
scan_select_val_int_entries(Rest, 0, _MMod, Acc) ->
    {ok, lists:reverse(Acc), Rest};
scan_select_val_int_entries(Bin, N, MMod, Acc) ->
    {MinSafe, MaxSafe} = small_integer_bounds(MMod),
    WordMask = (1 bsl (MMod:word_size() * 8)) - 1,
    case scan_int_compact_term(Bin) of
        {ok, Value, Rest1} when Value >= MinSafe, Value =< MaxSafe ->
            {Label, Rest2} = decode_label(Rest1),
            Tagged = term_from_int(Value) band WordMask,
            scan_select_val_int_entries(Rest2, N - 1, MMod, [{Tagged, Label} | Acc]);
        _ ->
            nomatch
    end.

%% Pure scan: true iff every case value in a select_val list is a
%% compact-term immediate — an atom (nil included) or a small-in-range
%% integer. Word comparison against such values is exact for any source
%% term, so the inline cmp loop applies without a source type gate.
scan_select_val_all_immediates(_Rest, 0, _MMod) ->
    true;
scan_select_val_all_immediates(Bin, N, MMod) ->
    Skipped =
        case Bin of
            <<_:4, ?COMPACT_ATOM:4, _/binary>> ->
                {_, RestA} = decode_value64(Bin),
                {ok, RestA};
            <<_:4, ?COMPACT_LARGE_ATOM:4, _/binary>> ->
                {_, RestA} = decode_value64(Bin),
                {ok, RestA};
            _ ->
                {MinSafe, MaxSafe} = small_integer_bounds(MMod),
                case scan_int_compact_term(Bin) of
                    {ok, Value, RestI} when Value >= MinSafe, Value =< MaxSafe ->
                        {ok, RestI};
                    _ ->
                        nomatch
                end
        end,
    case Skipped of
        {ok, Rest1} ->
            {_Label, Rest2} = decode_label(Rest1),
            scan_select_val_all_immediates(Rest2, N - 1, MMod);
        nomatch ->
            false
    end.

scan_int_compact_term(<<_:4, ?COMPACT_INTEGER:4, _/binary>> = Bin) ->
    {Value, Rest} = decode_value64(Bin),
    {ok, Value, Rest};
scan_int_compact_term(<<Val:3, ?COMPACT_LARGE_INTEGER_11BITS:5, NextByte, Rest/binary>>) ->
    {ok, (Val bsl 8) bor NextByte, Rest};
scan_int_compact_term(
    <<Size0:3, ?COMPACT_LARGE_INTEGER_NBITS:5, Value:(8 * (Size0 + 2))/signed, Rest/binary>>
) when Size0 =/= 7 ->
    {ok, Value, Rest};
scan_int_compact_term(_) ->
    nomatch.

%% Dense value sets become a computed-branch jump table (range check +
%% indexed br into a row of b instructions, O(1) like BeamAsm); sparse ones
%% a balanced binary-search tree.
op_select_val_int_dispatch(MMod, MSt0, SrcValue, Sorted, Runs, DefaultLabel) ->
    case select_val_ranges_supported(MMod, Runs, Sorted) of
        true ->
            op_select_val_int_ranges(MMod, MSt0, SrcValue, Runs, DefaultLabel);
        false ->
            op_select_val_int_dispatch0(MMod, MSt0, SrcValue, Sorted, DefaultLabel)
    end.

%% A few coalesced ranges replace at least twice as many compares with a
%% subtract and an unsigned bound test, which a backend advertising
%% supports_select_val_ranges/0 can emit whether or not it has a jump table.
select_val_ranges_supported(MMod, Runs, Sorted) ->
    erlang:function_exported(MMod, supports_select_val_ranges, 0) andalso
        select_val_ranges_fit(Runs, Sorted).

select_val_ranges_fit(Runs, Sorted) ->
    length(Runs) =< 4 andalso 2 * length(Runs) =< length(Sorted) andalso
        lists:all(fun({Min, Max, _}) -> Max - Min =< 4095 end, Runs).

select_val_int_runs([], Acc) ->
    lists:reverse(Acc);
select_val_int_runs([{Value, Label} | Rest], [{Min, Max, Label} | Acc]) when
    Value =:= Max + 16
->
    select_val_int_runs(Rest, [{Min, Value, Label} | Acc]);
select_val_int_runs([{Value, Label} | Rest], Acc) ->
    select_val_int_runs(Rest, [{Value, Value, Label} | Acc]).

select_val_check_small_integer(MMod, MSt, {typed, _, {t_integer, Range}}, Reg, Default) ->
    case is_small_integer_range(Range, {0, 0}, MMod) of
        true -> MSt;
        false -> select_val_check_small_integer(MMod, MSt, untyped, Reg, Default)
    end;
select_val_check_small_integer(MMod, MSt, _Src, Reg, Default) ->
    cond_jump_to_label(
        {Reg, '&', ?TERM_IMMED_TAG_MASK, '!=', ?TERM_INTEGER_TAG}, Default, MMod, MSt
    ).

%% Consecutive values sharing a target need one range check, not one table
%% entry each. Subtraction and an unsigned bound also cover negative words.
op_select_val_int_ranges(MMod, MSt0, SrcValue, Runs, Default) ->
    {MSt1, Reg, Own} = test_operand(MMod, MSt0, unwrap_typed(SrcValue)),
    MSt2 = select_val_check_small_integer(MMod, MSt1, SrcValue, Reg, Default),
    MSt3 = lists:foldl(
        fun
            ({Value, Value, Label}, S0) ->
                cond_jump_to_label({Reg, '==', Value}, Label, MMod, S0);
            ({Min, Max, Label}, S0) ->
                case select_val_known_lower_bound(SrcValue, Min, Max, MMod) of
                    true ->
                        cond_jump_to_label({Reg, '<', Max + 1}, Label, MMod, S0);
                    false ->
                        {S1, Diff} = MMod:copy_to_native_register(S0, Reg),
                        S2 = MMod:sub(S1, Diff, Min),
                        MMod:if_else_block(
                            S2,
                            {{free, Diff}, '(uint)>', Max - Min},
                            fun(S) -> S end,
                            fun(S) -> MMod:jump_to_label(S, Label) end
                        )
                end
        end,
        MSt2,
        Runs
    ),
    release_test_operand(MMod, MSt3, Reg, Own).

%% A bounded nonnegative input may already imply a run's lower bound.
%% Its tagged word then needs only the signed upper-bound comparison.
select_val_known_lower_bound({typed, _, {t_integer, {Low, _} = Range}}, Min, Max, MMod) when
    is_integer(Low), Low >= 0, Max < 4095
->
    term_from_int(Low) >= Min andalso is_small_integer_range(Range, {0, 0}, MMod);
select_val_known_lower_bound(_, _, _, _) ->
    false.

op_select_val_int_dispatch0(MMod, MSt0, SrcValue, Sorted, DefaultLabel) ->
    [{MinTagged, _} | _] = Sorted,
    {MaxTagged, _} = lists:last(Sorted),
    N = length(Sorted),
    Span = (MaxTagged - MinTagged) div 16 + 1,
    case
        erlang:function_exported(MMod, jump_table_dispatch, 1) andalso
            N >= 8 andalso
            %% Sorted by unsigned word, so a small MaxTagged implies all
            %% values are non-negative and the range is contiguous.
            MaxTagged =< 16#FFFFFF andalso
            Span =< 2 * N andalso Span =< 256
    of
        true ->
            {MSt1a, SrcReg} = MMod:move_to_native_register(MSt0, unwrap_typed(SrcValue)),
            MSt1 = select_val_check_small_integer(MMod, MSt1a, SrcValue, SrcReg, DefaultLabel),
            MSt2 = MMod:jump_table_range_check(MSt1, SrcReg, MinTagged, (Span - 1) * 16),
            MSt3 = MMod:jump_to_label(MSt2, DefaultLabel),
            MSt4 = MMod:jump_table_dispatch(MSt3),
            LabelMap = maps:from_list(Sorted),
            MSt5 = lists:foldl(
                fun(I, AccMSt) ->
                    Slot = maps:get(MinTagged + I * 16, LabelMap, DefaultLabel),
                    MMod:jump_to_label(AccMSt, Slot)
                end,
                MSt4,
                lists:seq(0, Span - 1)
            ),
            MMod:free_native_registers(MSt5, [SrcReg]);
        false ->
            op_select_val_int_tree(MMod, MSt0, SrcValue, Sorted)
    end.

%% Emit a balanced binary-search dispatch over sorted (unsigned tagged word,
%% label) entries: each node is one equality exit plus an unsigned
%% above/below split; small partitions degrade to a short linear chain.
op_select_val_int_tree(MMod, MSt0, SrcValue, Sorted) ->
    {MSt1, SrcOp, Own} = test_operand(MMod, MSt0, unwrap_typed(SrcValue)),
    MSt2 = emit_select_val_tree(MMod, MSt1, SrcOp, Sorted),
    release_test_operand(MMod, MSt2, SrcOp, Own).

emit_select_val_tree(MMod, MSt0, SrcReg, Entries) when length(Entries) =< 4 ->
    lists:foldl(
        fun({Tagged, Label}, AccMSt) ->
            cond_jump_to_label({SrcReg, '==', Tagged}, Label, MMod, AccMSt)
        end,
        MSt0,
        Entries
    );
emit_select_val_tree(MMod, MSt0, SrcReg, Entries) ->
    {Left, [{MidTagged, MidLabel} | Right]} = lists:split(length(Entries) div 2, Entries),
    MSt1 = cond_jump_to_label({SrcReg, '==', MidTagged}, MidLabel, MMod, MSt0),
    MMod:if_else_block(
        MSt1,
        {SrcReg, '(uint)>', MidTagged},
        fun(BSt0) -> emit_select_val_tree(MMod, BSt0, SrcReg, Right) end,
        fun(BSt0) -> emit_select_val_tree(MMod, BSt0, SrcReg, Left) end
    ).

%% bs_get_integer2: extraction through the C primitive, updating the match
%% state offset and storing the result on success.
op_bs_get_integer2_prim(Fail, NumBits, FlagsValue, MatchStateRegPtr, Dest, MMod, MSt0) ->
    {MSt2, BSBinaryReg, BSOffsetReg} = get_array_element_pair(MMod, MSt0, MatchStateRegPtr, 1),
    {MSt3, Result} = MMod:call_primitive(MSt2, ?PRIM_BITSTRING_EXTRACT_INTEGER, [
        ctx, jit_state, {free, BSBinaryReg}, BSOffsetReg, NumBits, {free, FlagsValue}
    ]),
    MSt4 = handle_error_if({Result, '==', 0}, MMod, MSt3),
    MSt5 = cond_jump_to_label({Result, '==', ?FALSE_ATOM}, Fail, MMod, MSt4),
    MSt6 = MMod:add(MSt5, BSOffsetReg, NumBits),
    MSt7 = MMod:free_native_registers(MSt6, [NumBits]),
    MSt8 = MMod:move_to_array_element(MSt7, BSOffsetReg, MatchStateRegPtr, 2),
    MSt9 = MMod:free_native_registers(MSt8, [BSOffsetReg, MatchStateRegPtr]),
    MSt10 = MMod:move_to_vm_register(MSt9, Result, Dest),
    MMod:free_native_registers(MSt10, [Result, Dest]).

%% bs_get_integer2 inline fast path: byte-aligned unsigned big-endian
%% extraction of a constant 8/16/32 bits from a heap binary or a refc binary.
%% Sub binaries, resource-managed refc binaries and unaligned offsets fall
%% back to the primitive; running out of bits jumps to the fail label.
op_bs_get_integer2_inline(Fail, NumBits, MatchStateRegPtr, Dest, MMod, MSt0) ->
    {MSt2, BSBinaryReg, BSOffsetReg} = get_array_element_pair(MMod, MSt0, MatchStateRegPtr, 1),
    MMod:if_else_block(
        MSt2,
        {BSOffsetReg, '&', 16#7, '!=', 0},
        fun(FSt0) ->
            FSt1 = MMod:free_native_registers(FSt0, [BSBinaryReg, BSOffsetReg]),
            op_bs_get_integer2_prim(Fail, NumBits, 0, MatchStateRegPtr, Dest, MMod, FSt1)
        end,
        fun(BSt0) ->
            {BSt1, BinPtr} = MMod:and_(BSt0, {free, BSBinaryReg}, ?TERM_PRIMARY_CLEAR_MASK),
            % running out of bits is a match failure; the size in bytes is at
            % index 1 for all binary types
            {BSt2, SizeReg} = MMod:get_array_element(BSt1, BinPtr, 1),
            BSt3 = MMod:shift_left(BSt2, SizeReg, 3),
            BSt4 = MMod:sub(BSt3, SizeReg, BSOffsetReg),
            BSt5 = cond_jump_to_label({SizeReg, '<', NumBits}, Fail, MMod, BSt4),
            BSt6 = MMod:free_native_registers(BSt5, [SizeReg]),
            {BSt7, HdrReg} = MMod:get_array_element(BSt6, BinPtr, 0),
            {BSt8, HdrReg} = MMod:and_(BSt7, {free, HdrReg}, ?TERM_BOXED_TAG_MASK),
            MMod:if_else_block(
                BSt8,
                {'(int)', HdrReg, '==', ?TERM_BOXED_HEAP_BINARY},
                fun(HSt0) ->
                    HSt1 = MMod:free_native_registers(HSt0, [HdrReg]),
                    HSt2 = MMod:add(HSt1, BinPtr, 2 * MMod:word_size()),
                    op_bs_get_integer2_inline_extract(
                        NumBits, BinPtr, BSOffsetReg, MatchStateRegPtr, Dest, MMod, HSt2
                    )
                end,
                fun(ESt0) ->
                    % the '&' condition form emits a rel32 skip: the refc arm
                    % below is far larger than a rel8 displacement allows
                    MMod:if_else_block(
                        ESt0,
                        {{free, HdrReg}, '&', ?TERM_BOXED_TAG_MASK, '!=', ?TERM_BOXED_REFC_BINARY},
                        fun(FSt0) ->
                            FSt1 = MMod:free_native_registers(FSt0, [BinPtr, BSOffsetReg]),
                            op_bs_get_integer2_prim(
                                Fail, NumBits, 0, MatchStateRegPtr, Dest, MMod, FSt1
                            )
                        end,
                        fun(RSt0) ->
                            {RSt1, FlagsReg} = MMod:get_array_element(RSt0, BinPtr, 2),
                            MMod:if_else_block(
                                RSt1,
                                {FlagsReg, '&', ?REFC_BINARY_IS_RESOURCE_MANAGED, '!=', 0},
                                fun(FSt0) ->
                                    FSt1 = MMod:free_native_registers(FSt0, [
                                        FlagsReg, BinPtr, BSOffsetReg
                                    ]),
                                    op_bs_get_integer2_prim(
                                        Fail, NumBits, 0, MatchStateRegPtr, Dest, MMod, FSt1
                                    )
                                end,
                                fun(DSt0) ->
                                    % data pointer for const refc binaries,
                                    % RefcBinary pointer otherwise
                                    DSt1 = MMod:move_array_element(DSt0, BinPtr, 3, BinPtr),
                                    DSt2 = MMod:if_block(
                                        DSt1,
                                        {
                                            {free, FlagsReg},
                                            '&',
                                            ?REFC_BINARY_IS_CONST,
                                            '!=',
                                            ?REFC_BINARY_IS_CONST
                                        },
                                        fun(CSt0) ->
                                            MMod:add(
                                                CSt0,
                                                BinPtr,
                                                ?REFC_BINARY_DATA_OFFSET_WORDS * MMod:word_size()
                                            )
                                        end
                                    ),
                                    op_bs_get_integer2_inline_extract(
                                        NumBits,
                                        BinPtr,
                                        BSOffsetReg,
                                        MatchStateRegPtr,
                                        Dest,
                                        MMod,
                                        DSt2
                                    )
                                end
                            )
                        end
                    )
                end
            )
        end
    ).

%% Common tail of the inline fast path: DataReg points at the binary data and
%% BSOffsetReg holds the byte-aligned bit offset; both are consumed.
op_bs_get_integer2_inline_extract(
    NumBits, DataReg, BSOffsetReg, MatchStateRegPtr, Dest, MMod, MSt0
) ->
    {MSt1, BSOffsetReg} = MMod:shift_right(MSt0, {free, BSOffsetReg}, 3),
    MSt2 = MMod:add(MSt1, DataReg, BSOffsetReg),
    MSt3 = MMod:load_be_unsigned(MSt2, DataReg, NumBits),
    % tag as small integer
    MSt4 = MMod:shift_left(MSt3, DataReg, 4),
    MSt5 = MMod:or_(MSt4, DataReg, ?TERM_INTEGER_TAG),
    % new bit offset: the byte offset back to bits, plus NumBits
    MSt6 = MMod:shift_left(MSt5, BSOffsetReg, 3),
    MSt7 = MMod:add(MSt6, BSOffsetReg, NumBits),
    MSt8 = MMod:move_to_array_element(MSt7, BSOffsetReg, MatchStateRegPtr, 2),
    MSt9 = MMod:free_native_registers(MSt8, [BSOffsetReg, MatchStateRegPtr]),
    MSt10 = MMod:move_to_vm_register(MSt9, DataReg, Dest),
    MMod:free_native_registers(MSt10, [DataReg, Dest]).

%% Src is known to be boxed (a binary or a match state): callers either
%% verified it or the compiler guarantees it (bs_start_match4 no_fail/resume).
%% Match contexts are used linearly (beam_ssa_bsm), so an existing match state
%% is reused in place like BEAM does instead of allocating a copy: per-byte
%% matching loops would otherwise allocate (and GC) a match state per byte.
%%
%% DestRest is the instruction from its destination operand on, see
%% store_result/4.
term_alloc_bin_match_state(Live, Src, DestRest, MMod, MSt0) ->
    {MSt1, TagReg} = MMod:copy_to_native_register(MSt0, Src),
    {MSt2, TagReg} = MMod:and_(MSt1, {free, TagReg}, ?TERM_PRIMARY_CLEAR_MASK),
    MSt3 = MMod:move_array_element(MSt2, TagReg, 0, TagReg),
    {MSt4, TagReg} = MMod:and_(MSt3, {free, TagReg}, ?TERM_BOXED_TAG_MASK),
    MMod:if_else_block(
        MSt4,
        {'(int)', {free, TagReg}, '==', ?TERM_BOXED_BIN_MATCH_STATE},
        fun(BSt0) ->
            {BSt1, _} = store_result(Src, DestRest, MMod, BSt0),
            BSt1
        end,
        fun(BSt0) ->
            % Write Src to x_reg to have it as a gc root
            {BSt3, NewSrc} = trim_and_ensure_free_with_extra_root(
                Src, Live, ?TERM_BOXED_BIN_MATCH_STATE_SIZE, MMod, BSt0
            ),
            {BSt4, AllocMatchStateReg} = MMod:call_primitive(
                BSt3, ?PRIM_TERM_ALLOC_BIN_MATCH_STATE, [ctx, NewSrc, 0]
            ),
            {BSt5, _} = store_result(AllocMatchStateReg, DestRest, MMod, BSt4),
            MMod:free_native_registers(BSt5, [NewSrc])
        end
    ).

%% Copy a run of consecutive words from one boxed term into another.
%%
%% update_record's non-inplace path rebuilds the whole record, so this run is
%% the record's own size: a census over the OTP-29 corpus finds 7989 such sites
%% copying 121837 words, with sizes commonly between 12 and 62. One word at a
%% time costs an ldr and an str each; a backend that can move a register pair
%% halves that, which is what BEAM does here (with vector registers, four words
%% at a time -- `ldp/stp q30, q31' in emit_copy_words_increment).
%%
%% Unlike init_yregs, the runs here are long enough that the wider store pays.
copy_array_elements(MMod, MSt0, SrcReg, DestReg, From, Count) ->
    case erlang:function_exported(MMod, copy_array_elements, 5) of
        true -> MMod:copy_array_elements(MSt0, SrcReg, DestReg, From, Count);
        false -> copy_array_elements_loop(MMod, MSt0, SrcReg, DestReg, From, Count)
    end.

copy_array_elements_loop(_MMod, MSt, _SrcReg, _DestReg, _Index, Count) when Count =< 0 ->
    MSt;
copy_array_elements_loop(MMod, MSt0, SrcReg, DestReg, Index, Count) ->
    {MSt1, SrcValue} = MMod:get_array_element(MSt0, SrcReg, Index),
    MSt2 = MMod:move_to_array_element(MSt1, SrcValue, DestReg, Index),
    MSt3 = MMod:free_native_registers(MSt2, [SrcValue]),
    copy_array_elements_loop(MMod, MSt3, SrcReg, DestReg, Index + 1, Count - 1).

%% Read two consecutive array elements, as one paired load where the backend
%% has one. Ten sites want this shape: the module/index pair an external call
%% resolves, and the binary/offset pair every bitstring match state carries.
get_array_element_pair(MMod, MSt0, Reg, Index) ->
    case erlang:function_exported(MMod, get_array_elements_pair, 3) of
        true ->
            MMod:get_array_elements_pair(MSt0, Reg, Index);
        false ->
            {MSt1, R1} = MMod:get_array_element(MSt0, Reg, Index),
            {MSt2, R2} = MMod:get_array_element(MSt1, Reg, Index + 1),
            {MSt2, R1, R2}
    end.

%% Reserve the cells for a put_tuple2 without writing the header yet.
%%
%% Returns the first slot still to be written and the values already queued for
%% it. On the inline path the header is left unwritten so it can pair with the
%% first element; the primitive path writes it itself, so only the elements are
%% left, starting at slot 1.
alloc_tuple_cells(MMod, MSt0, Size) ->
    case erlang:function_exported(MMod, heap_bump_alloc, 2) of
        true ->
            {MSt1, Ptr} = MMod:heap_bump_alloc(MSt0, Size + 1),
            Header = (Size bsl 6) bor ?TERM_BOXED_TUPLE,
            case
                erlang:function_exported(MMod, pairs_memory_adjacent_only, 0) andalso
                    MMod:pairs_memory_adjacent_only()
            of
                false ->
                    %% The header is a register operand like any other, so it
                    %% pairs with the first element for free.
                    {MSt1, Ptr, 0, [Header]};
                true ->
                    %% Pairing needs both sources adjacent in memory, which an
                    %% immediate never is. Writing the header on its own keeps
                    %% the elements paired with each other instead of the first
                    %% one being spent on it.
                    MSt2 = MMod:move_to_array_element(MSt1, Header, Ptr, 0),
                    {MSt2, Ptr, 1, []}
            end;
        false ->
            {MSt1, ResultReg} = MMod:call_primitive(MSt0, ?PRIM_TERM_ALLOC_TUPLE, [ctx, Size]),
            {MSt2, Ptr} = MMod:and_(MSt1, {free, ResultReg}, ?TERM_PRIMARY_CLEAR_MASK),
            {MSt2, Ptr, 1, []}
    end.

%% Write a run of values into consecutive array slots, decoding the ones that
%% still have to come off the instruction stream.
%%
%% Adjacent slots share a single paired store where the backend has one, which
%% is what BEAM's emit_put_tuple2 does with stp. Elements are decoded only as
%% each pair needs them and flushed as soon as both halves are in hand, so at
%% most two are ever live: decoding a wide tuple up front would exhaust the
%% register file on the narrower backends.
emit_array_words(MMod, MSt0, Rest0, State, Reg, Index, Queued, Remaining) ->
    Paired = erlang:function_exported(MMod, move_to_array_elements_pair, 5),
    emit_array_words(MMod, MSt0, Rest0, State, Reg, Index, Queued, Remaining, Paired).

emit_array_words(_MMod, MSt, Rest, _State, _Reg, _Index, [], 0, _Paired) ->
    {MSt, Rest};
emit_array_words(MMod, MSt0, Rest0, State, Reg, Index, [V1, V2], Remaining, true) ->
    MSt1 = MMod:move_to_array_elements_pair(MSt0, V1, V2, Reg, Index),
    MSt2 = MMod:free_native_registers(MSt1, [V1]),
    MSt3 = MMod:free_native_registers(MSt2, [V2]),
    emit_array_words(MMod, MSt3, Rest0, State, Reg, Index + 2, [], Remaining, true);
emit_array_words(MMod, MSt0, Rest0, State, Reg, Index, [Value | Queued], Remaining, Paired) when
    Remaining =:= 0 orelse not Paired
->
    MSt1 = MMod:move_to_array_element(MSt0, Value, Reg, Index),
    MSt2 = MMod:free_native_registers(MSt1, [Value]),
    emit_array_words(MMod, MSt2, Rest0, State, Reg, Index + 1, Queued, Remaining, Paired);
emit_array_words(MMod, MSt0, Rest0, State, Reg, Index, Queued, Remaining, Paired) when
    Remaining > 0
->
    {MSt1, Element, Rest1} = decode_compact_term(Rest0, MMod, MSt0, State),
    ?TRACE("~p,", [Element]),
    emit_array_words(
        MMod, MSt1, Rest1, State, Reg, Index, Queued ++ [Element], Remaining - 1, Paired
    ).

%% Emit init_yregs: set a list of stack slots to NIL.
%%
%% Done one slot at a time this costs two instructions each, because the
%% constant is re-materialised for every store. Loading NIL once and reusing it
%% removes half of them on every backend, and where the backend can store a
%% register pair, consecutive slots go two at a time.
%%
%% BeamAsm reaches for a vector register here (`movi v0.2d, -1' then
%% `stp q0, q0'), which fills four slots per instruction. That does not pay for
%% us: a census of init_yregs over the OTP-29 corpus finds 27740 runs of a
%% single slot against 1040 of four or more, so the extra setup instruction per
%% site costs more than the wider store saves -- q registers score 108133
%% instructions against 79120 for plain paired stores (118290 before). BEAM can
%% afford the setup because its NIL is all-ones, so `movi' alone builds it;
%% AtomVM's NIL is 0x3b and would need a `dup' from a general register too.
emit_init_yregs(_MMod, MSt, []) ->
    MSt;
emit_init_yregs(MMod, MSt0, [Dest]) ->
    MSt1 = MMod:move_to_vm_register(MSt0, ?TERM_NIL, Dest),
    MMod:free_native_registers(MSt1, [Dest]);
emit_init_yregs(MMod, MSt0, Dests0) when length(Dests0) > 1 ->
    case
        erlang:function_exported(MMod, constants_are_free, 0) andalso
            MMod:constants_are_free()
    of
        true -> emit_init_yregs_plain(MMod, MSt0, Dests0);
        false -> emit_init_yregs_hoisted(MMod, MSt0, Dests0)
    end.

emit_init_yregs_plain(_MMod, MSt, []) ->
    MSt;
emit_init_yregs_plain(MMod, MSt0, [Dest | Tail]) ->
    MSt1 = MMod:move_to_vm_register(MSt0, ?TERM_NIL, Dest),
    MSt2 = MMod:free_native_registers(MSt1, [Dest]),
    emit_init_yregs_plain(MMod, MSt2, Tail).

emit_init_yregs_hoisted(MMod, MSt0, Dests0) ->
    %% Every store writes the same value to a distinct slot, so sorting only
    %% changes which of them end up adjacent -- and adjacency is what pairs.
    Dests =
        case
            lists:all(
                fun
                    ({y_reg, Y}) -> is_integer(Y);
                    (_) -> false
                end,
                Dests0
            )
        of
            true -> lists:sort(Dests0);
            false -> Dests0
        end,
    {MSt1, NilReg} = MMod:move_to_native_register(MSt0, ?TERM_NIL),
    Paired = erlang:function_exported(MMod, move_to_vm_registers_pair, 4),
    MSt2 = emit_init_yregs_stores(MMod, MSt1, NilReg, Dests, Paired),
    MMod:free_native_registers(MSt2, [NilReg]).

emit_init_yregs_stores(_MMod, MSt, _NilReg, [], _Paired) ->
    MSt;
emit_init_yregs_stores(
    MMod, MSt0, NilReg, [{y_reg, Y1} = D1, {y_reg, Y2} = D2 | Tail], true
) when
    is_integer(Y1), Y2 =:= Y1 + 1
->
    MSt1 = MMod:move_to_vm_registers_pair(MSt0, NilReg, D1, D2),
    emit_init_yregs_stores(MMod, MSt1, NilReg, Tail, true);
emit_init_yregs_stores(MMod, MSt0, NilReg, [Dest | Tail], Paired) ->
    MSt1 = MMod:move_to_vm_register(MSt0, NilReg, Dest),
    MSt2 = MMod:free_native_registers(MSt1, [Dest]),
    emit_init_yregs_stores(MMod, MSt2, NilReg, Tail, Paired).

%% Emit a run of reads from one tuple, pairing adjacent fields into a single
%% two-word load where the backend has one (aarch64's ldp -- BEAM calls the
%% fused form get_two_tuple_elements). The pair needs consecutive fields and
%% distinct x-register destinations; anything else falls back to one load each.
emit_tuple_element_run(MMod, MSt, Reg, Elements) ->
    Paired =
        erlang:function_exported(MMod, move_array_elements_pair, 5),
    emit_tuple_element_run(MMod, MSt, Reg, Elements, Paired).

emit_tuple_element_run(_MMod, MSt, _Reg, [], _Paired) ->
    MSt;
emit_tuple_element_run(
    MMod, MSt0, Reg, [{E1, {x_reg, X1} = D1}, {E2, {x_reg, X2} = D2} | Tail], true
) when
    E2 =:= E1 + 1, X1 =/= X2, is_integer(X1), is_integer(X2)
->
    MSt1 = MMod:move_array_elements_pair(MSt0, Reg, E1 + 1, D1, D2),
    MSt2 = MMod:free_native_registers(MSt1, [D1]),
    MSt3 = MMod:free_native_registers(MSt2, [D2]),
    emit_tuple_element_run(MMod, MSt3, Reg, Tail, true);
emit_tuple_element_run(MMod, MSt0, Reg, [{Element, Dest} | Tail], Paired) ->
    MSt1 = MMod:move_array_element(MSt0, Reg, Element + 1, Dest),
    MSt2 = MMod:free_native_registers(MSt1, [Dest]),
    emit_tuple_element_run(MMod, MSt2, Reg, Tail, Paired).

%% Operand for a read-only condition test.
%%
%% Backends that can test a value where it already lives -- an x0-x3 home
%% register on aarch64 -- take the VM register as-is and emit nothing. The rest
%% get a materialized copy, which the caller owns and must release. That copy
%% is what every type test of x0-x3 used to pay for.
test_operand(MMod, MSt0, Value0) ->
    %% Type information is only a hint to the frontend; what the backend needs
    %% to recognise is the register underneath it.
    Value = unwrap_typed(Value0),
    case
        erlang:function_exported(MMod, can_test_in_place, 1) andalso
            MMod:can_test_in_place(Value)
    of
        true ->
            {MSt0, Value, borrowed};
        false ->
            {MSt1, Reg} = MMod:move_to_native_register(MSt0, Value0),
            {MSt1, Reg, owned}
    end.

%% Same as test_operand/3 for a value that nothing reads after the condition, which
%% only compares it with an integer or tests its primary tag. A backend that keeps VM
%% registers in memory can do it there, but would load a value that is read again.
single_test_operand(MMod, MSt, Value0) ->
    Value = unwrap_typed(Value0),
    case
        erlang:function_exported(MMod, can_test_in_memory, 1) andalso
            MMod:can_test_in_memory(Value)
    of
        true -> {MSt, Value, borrowed};
        false -> test_operand(MMod, MSt, Value0)
    end.

%% Same as test_operand/3, but a native register is copied: the caller still uses
%% it.
kept_test_operand(MMod, MSt0, Value) ->
    case
        erlang:function_exported(MMod, can_test_in_place, 1) andalso
            MMod:can_test_in_place(Value)
    of
        true ->
            {MSt0, Value, borrowed};
        false ->
            {MSt1, Reg} = MMod:copy_to_native_register(MSt0, Value),
            {MSt1, Reg, owned}
    end.

%% The pointer of a boxed term or of a list that test_operand/3 returned, in
%% another register: the operand is still used after that.
untagged_copy(MMod, MSt, Op) when is_atom(Op) ->
    MMod:and_(MSt, Op, ?TERM_PRIMARY_CLEAR_MASK);
untagged_copy(MMod, MSt, Op) ->
    boxed_ptr_to_native_register(MMod, MSt, Op).

%% Set the tag of the pointer, or of the value, in Reg and store it to Dest. Reg is
%% freed. A backend that keeps some x registers in native registers computes the
%% result there.
tag_to_vm_register(MMod, MSt0, Reg, Tag, Dest) ->
    case erlang:function_exported(MMod, or_to_vm_register, 4) of
        true ->
            MMod:or_to_vm_register(MSt0, {free, Reg}, Tag, Dest);
        false ->
            MSt1 = MMod:or_(MSt0, Reg, Tag),
            MSt2 = MMod:move_to_vm_register(MSt1, Reg, Dest),
            MMod:free_native_registers(MSt2, [Reg])
    end.

%% Same as test_operand/3 for the second operand of a condition, which can be an
%% immediate.
second_test_operand(_MMod, MSt, Value) when is_integer(Value) ->
    {MSt, Value, borrowed};
second_test_operand(MMod, MSt, Value) ->
    test_operand(MMod, MSt, Value).

%% The operand as the condition should name it: an owned register is consumed
%% by the test, a borrowed one is only read.
test_operand_arg(Operand, owned) -> {free, Operand};
test_operand_arg(Operand, borrowed) -> Operand.

%% Release a test operand: an owned register was materialised for the test and
%% is ours to free, a borrowed one belongs to whoever already held the value.
release_test_operand(MMod, MSt, Reg, owned) -> MMod:free_native_registers(MSt, [Reg]);
release_test_operand(_MMod, MSt, _Reg, borrowed) -> MSt.

%% Strip the boxed tag straight after a type test.
%%
%% When the test materialized its operand, mask that register in place -- which
%% is exactly what this code did before the operand indirection existed, and
%% avoids re-deriving the value from the VM register, which can cost a reload
%% if the test invalidated the cache. When the operand was borrowed, nothing
%% was materialized and the three-operand form reads the home directly.
untag_after_test(MMod, MSt, Op, owned, _Value) ->
    MMod:and_(MSt, {free, Op}, ?TERM_PRIMARY_CLEAR_MASK);
untag_after_test(MMod, MSt, _Op, borrowed, Value) ->
    boxed_ptr_to_native_register(MMod, MSt, Value).

%% Fresh native register holding Value with its boxed tag stripped.
%%
%% Backends exporting and_to_native_register/3 do this with one three-operand
%% instruction and leave the source register alone; the rest copy the value out
%% and mask it in place, which costs an extra instruction whenever the source
%% already sits in a register (an x0-x3 home on aarch64, or anything the
%% register cache is holding).
boxed_ptr_to_native_register(MMod, MSt0, Value) ->
    case erlang:function_exported(MMod, and_to_native_register, 3) of
        true ->
            MMod:and_to_native_register(MSt0, Value, ?TERM_PRIMARY_CLEAR_MASK);
        false ->
            {MSt1, Reg} = MMod:move_to_native_register(MSt0, Value),
            MMod:and_(MSt1, {free, Reg}, ?TERM_PRIMARY_CLEAR_MASK)
    end.

%% What get_array_element/3 and move_array_element/4 take to read the words of the
%% boxed term Value, up to MaxIndex: the pointer without its tag or, for a backend
%% that has loads for any offset, the term itself. free_base/3 releases it.
boxed_base(MMod, MSt0, Value, MaxIndex) ->
    case supports_boxed_base(MMod, MaxIndex) of
        true ->
            {MSt1, Op, _Own} = test_operand(MMod, MSt0, unwrap_typed(Value)),
            {MSt1, {boxed, Op}};
        false ->
            boxed_ptr_to_native_register(MMod, MSt0, Value)
    end.

%% Same as boxed_base/4 for the two cells of a list. A backend that loads them
%% through the term gets {list, Op}.
list_base(MMod, MSt0, Value) ->
    case erlang:function_exported(MMod, supports_list_base, 0) of
        true ->
            {MSt1, Op, _Own} = test_operand(MMod, MSt0, unwrap_typed(Value)),
            {MSt1, {list, Op}};
        false ->
            boxed_ptr_to_native_register(MMod, MSt0, Value)
    end.

%% Same as boxed_base/4 for the operand that test_operand/3 returned.
boxed_base_after_test(MMod, MSt, Op, Own, Value, MaxIndex) ->
    case supports_boxed_base(MMod, MaxIndex) of
        true -> {MSt, {boxed, Op}};
        false -> untag_after_test(MMod, MSt, Op, Own, Value)
    end.

supports_boxed_base(MMod, MaxIndex) ->
    erlang:function_exported(MMod, supports_boxed_base, 1) andalso
        MMod:supports_boxed_base(MaxIndex).

%% Load the last word that is read through a base, which is released: a pointer is
%% replaced by the word.
last_element_of_base(MMod, MSt, {boxed, _Op} = Base, Index) ->
    MMod:get_array_element(MSt, {free, Base}, Index);
last_element_of_base(MMod, MSt, Reg, Index) ->
    {MMod:move_array_element(MSt, Reg, Index, Reg), Reg}.

%% Freeing the home of an x register does nothing.
free_base(MMod, MSt, {boxed, Op}) -> MMod:free_native_registers(MSt, [Op]);
free_base(MMod, MSt, {list, Op}) -> MMod:free_native_registers(MSt, [Op]);
free_base(MMod, MSt, Reg) -> MMod:free_native_registers(MSt, [Reg]).

%% Index of the last word that is_tuple&test_arity or is_tagged_tuple read, with the
%% get_tuple_element that are fused with them: at least that of the first element.
max_element_index(GetElements) ->
    lists:max([1 | [Element + 1 || {Element, _Dest} <- GetElements]]).

term_from_catch_label(Dest, Label, MMod, MSt0) ->
    {MSt1, Reg} = MMod:get_module_catch_labels_base(MSt0),
    MSt2 = MMod:add(MSt1, Reg, Label),
    MSt3 = MMod:shift_left(MSt2, Reg, ?TERM_IMMED2_TAG_SIZE),
    MSt4 = MMod:or_(MSt3, Reg, ?TERM_IMMED2_CATCH),
    MSt5 = MMod:move_to_vm_register(MSt4, Reg, Dest),
    MMod:free_native_registers(MSt5, [Reg, Dest]).

term_is_boxed_with_tag_and_get_ptr(Label, Arg1, BoxedTag, MMod, MSt1) ->
    {MSt2, Op, Own} = test_operand(MMod, MSt1, Arg1),
    MSt3a = cond_jump_to_label(
        {Op, '&', ?TERM_PRIMARY_MASK, '!=', ?TERM_PRIMARY_BOXED}, Label, MMod, MSt2
    ),
    {MSt4, Reg} = untag_after_test(MMod, MSt3a, Op, Own, Arg1),
    {MSt5, BoxTagReg} = MMod:get_array_element(MSt4, Reg, 0),
    MSt6 = cond_jump_to_label(
        {{free, BoxTagReg}, '&', ?TERM_BOXED_TAG_MASK, '!=', BoxedTag}, Label, MMod, MSt5
    ),
    {MSt6, Reg}.

%%-----------------------------------------------------------------------------
%% @doc Raise tuple {badfun, Arg} if Arg is not a function
%% @param Arg element to test
%% @param MMod backend module
%% @param MSt0 backend state
%% @return new backend state
%%-----------------------------------------------------------------------------
verify_is_function({typed, Func, t_fun}, MMod, MSt0) ->
    MMod:move_to_native_register(MSt0, Func);
verify_is_function({typed, Func, any}, MMod, MSt0) ->
    verify_is_function(Func, MMod, MSt0);
verify_is_function({typed, Func, _Other}, MMod, MSt0) ->
    {MSt1, Reg} = MMod:move_to_native_register(MSt0, Func),
    MSt2 = MMod:call_primitive_last(MSt1, ?PRIM_RAISE_ERROR_TUPLE, [
        ctx, jit_state, offset, ?BADFUN_ATOM, Reg
    ]),
    {MSt2, Reg};
verify_is_function(Func, MMod, MSt0) ->
    {MSt1, Reg} = MMod:move_to_native_register(MSt0, Func),
    MSt2 = MMod:if_block(MSt1, {Reg, '&', ?TERM_PRIMARY_MASK, '!=', ?TERM_PRIMARY_BOXED}, fun(BSt0) ->
        MMod:call_primitive_last(BSt0, ?PRIM_RAISE_ERROR_TUPLE, [
            ctx, jit_state, offset, ?BADFUN_ATOM, Reg
        ])
    end),
    {MSt3, BoxedPtrReg} = MMod:and_(MSt2, Reg, ?TERM_PRIMARY_CLEAR_MASK),
    MSt4 = MMod:move_array_element(MSt3, BoxedPtrReg, 0, BoxedPtrReg),
    MSt5 = MMod:if_block(
        MSt4, {BoxedPtrReg, '&', ?TERM_BOXED_TAG_MASK, '!=', ?TERM_BOXED_FUN}, fun(BSt0) ->
            MMod:call_primitive_last(BSt0, ?PRIM_RAISE_ERROR_TUPLE, [
                ctx, jit_state, offset, ?BADFUN_ATOM, Reg
            ])
        end
    ),
    MSt6 = MMod:free_native_registers(MSt5, [BoxedPtrReg]),
    {MSt6, Reg}.

verify_is_binary_or_match_state(Label, Src, MMod, MSt0) ->
    {MSt1, Op, Own} = kept_test_operand(MMod, MSt0, Src),
    MSt2 = verify_is_boxed(MMod, MSt1, Op, Label),
    {MSt3, Reg} = untag_after_test(MMod, MSt2, Op, Own, Src),
    MSt4 = MMod:move_array_element(MSt3, Reg, 0, Reg),
    {MSt5, Reg} = MMod:and_(MSt4, {free, Reg}, ?TERM_BOXED_TAG_MASK),
    MSt6 = cond_raise_badarg_or_jump_to_fail_label(
        {'and', [
            {Reg, '!=', ?TERM_BOXED_REFC_BINARY},
            {Reg, '!=', ?TERM_BOXED_HEAP_BINARY},
            {Reg, '!=', ?TERM_BOXED_SUB_BINARY},
            {Reg, '!=', ?TERM_BOXED_BIN_MATCH_STATE}
        ]},
        Label,
        MMod,
        MSt5
    ),
    MMod:free_native_registers(MSt6, [Reg]).

verify_is_boxed_with_tag(Label, FreeArg, BoxedTag, MMod, MSt0) ->
    verify_is_boxed_with_tag(Label, FreeArg, ?TERM_BOXED_TAG_MASK, BoxedTag, MMod, MSt0).

%% The argument is always consumed: it may be a native register, when it is a
%% literal.
verify_is_boxed_with_tag(Label, {free, Arg}, BoxedMask, BoxedTag, MMod, MSt0) ->
    {MSt1, Op, Own} = test_operand(MMod, MSt0, Arg),
    MSt2 = verify_is_boxed(MMod, MSt1, Op, Label),
    {MSt3, Base} = boxed_base_after_test(MMod, MSt2, Op, Own, Arg, 0),
    {MSt4, Reg} = last_element_of_base(MMod, MSt3, Base, 0),
    cond_raise_badarg_or_jump_to_fail_label(
        {{free, Reg}, '&', BoxedMask, '!=', BoxedTag}, Label, MMod, MSt4
    ).

verify_is_boxed(MMod, MSt0, Reg) ->
    verify_is_boxed(MMod, MSt0, Reg, 0).

verify_is_boxed(MMod, MSt0, Reg, FailLabel) ->
    cond_raise_badarg_or_jump_to_fail_label(
        {Reg, '&', ?TERM_PRIMARY_MASK, '!=', ?TERM_PRIMARY_BOXED}, FailLabel, MMod, MSt0
    ).

%% Extended registers that the get_tuple_element instructions fused with another
%% one can write to: the address of each is in a native register until its element
%% is written. With 3, is_tagged_tuple runs out of registers on armv6m.
-define(MAX_FUSED_EXTENDED_DESTS, 2).

%% Fuse is_tuple + test_arity + get_tuple_element(s) on the same register.
%% Avoids redundant register loads, tag stripping, and header loading.
%%
%% The next instructions are only decoded once it is known that they are fused:
%% decoding an extended register emits code. Nothing removes this code from a
%% stream that changes in place, like those of code that is compiled at run time,
%% and the state from before does not know which registers it writes to.
try_fuse_tuple_ops(<<?OP_TEST_ARITY, Rest0/binary>>, Arg1, IsTupleLabel, MMod, MSt0) ->
    {TestArityLabel, Rest1} = decode_label(Rest0),
    case peek_vm_reg(Rest1) of
        {Arg1, Rest2} ->
            {Arity, Rest3} = decode_literal(Rest2),
            ?TRACE("FUSE: is_tuple + test_arity ~p, ~p\n", [TestArityLabel, Arity]),
            {GetElements, Rest4, MSt1} = collect_get_tuple_elements(Rest3, Arg1, MMod, MSt0),
            MStFused = emit_fused_tuple_ops(
                IsTupleLabel, TestArityLabel, Arg1, Arity, GetElements, MMod, MSt1
            ),
            {fused, MStFused, Rest4};
        {_OtherReg, _Rest2} ->
            not_fused
    end;
try_fuse_tuple_ops(_Rest, _Arg1, _IsTupleLabel, _MMod, _MSt) ->
    not_fused.

%% Several moves in a row between x and y registers, starting with the one whose
%% operands Bin starts with, for a backend that loads and stores registers by pairs.
%% Only instructions that directly follow each other are considered, so there is no
%% label nor branch between them.
%%
%% As they all read registers of one kind and write different registers of the other
%% kind, none of them changes what another one reads, and the order does not matter.
collect_stack_moves(Bin, MMod, State) ->
    case erlang:function_exported(MMod, store_y_registers, 3) of
        true ->
            case peek_move(<<?OP_MOVE, Bin/binary>>, State) of
                {{x_reg, _}, {y_reg, _}, _} ->
                    case collect_y_stores(<<?OP_MOVE, Bin/binary>>, State, []) of
                        {[_, _ | _] = Stores, Rest} -> {stores, Stores, Rest};
                        _ -> false
                    end;
                {{y_reg, _}, {x_reg, _}, _} ->
                    {Loads, Rest} = collect_y_loads(<<?OP_MOVE, Bin/binary>>, State, []),
                    case {Loads, popped_continuation_slot(Rest, State)} of
                        {_, Slot} when is_integer(Slot) ->
                            case lists:keymember(Slot - 1, 1, Loads) of
                                true -> {loads, Loads, Slot, Rest};
                                false when length(Loads) > 1 -> {loads, Loads, none, Rest};
                                false -> false
                            end;
                        {[_, _ | _], none} ->
                            {loads, Loads, none, Rest};
                        _ ->
                            false
                    end;
                _ ->
                    false
            end;
        false ->
            false
    end.

%% Stores to y registers of x registers, and of nil by init_yregs.
collect_y_stores(<<?OP_INIT_YREGS, Rest0/binary>> = Bin, State, Stores) ->
    {Count, Rest1} = decode_extended_list_header(Rest0),
    case collect_init_yregs(Rest1, Count, Stores) of
        false -> {Stores, Bin};
        {Stores1, Rest2} -> collect_y_stores(Rest2, State, Stores1)
    end;
collect_y_stores(Bin, State, Stores) ->
    case peek_move(Bin, State) of
        {{x_reg, _} = Source, {y_reg, Y}, Rest} ->
            case lists:keymember(Y, 1, Stores) of
                true -> {Stores, Bin};
                false -> collect_y_stores(Rest, State, [{Y, Source} | Stores])
            end;
        _ ->
            {Stores, Bin}
    end.

collect_init_yregs(Rest, 0, Stores) ->
    {Stores, Rest};
collect_init_yregs(Rest0, Count, Stores) ->
    {{y_reg, Y}, Rest1} = peek_vm_reg(Rest0),
    case lists:keymember(Y, 1, Stores) of
        true -> false;
        false -> collect_init_yregs(Rest1, Count - 1, [{Y, ?TERM_NIL} | Stores])
    end.

%% Loads of y registers to x registers.
collect_y_loads(Bin, State, Loads) ->
    case peek_move(Bin, State) of
        {{y_reg, Y}, {x_reg, _} = Dest, Rest} ->
            case lists:keymember(Dest, 2, Loads) of
                true -> {Loads, Bin};
                false -> collect_y_loads(Rest, State, [{Y, Dest} | Loads])
            end;
        _ ->
            {Loads, Bin}
    end.

%% The operands of a move, as peek_vm_reg/1 returns them, or `none' for another
%% instruction or for a move that is not to be emitted.
peek_move(<<?OP_MOVE, Rest0/binary>>, #state{dead_moves = DeadMoves, code_size = CodeSize}) ->
    case is_map_key(CodeSize - byte_size(Rest0) - 1, DeadMoves) of
        true ->
            none;
        false ->
            {Source, Rest1} = peek_vm_reg(Rest0),
            {Dest, Rest2} = peek_vm_reg(Rest1),
            {Source, Dest, Rest2}
    end;
peek_move(_, _State) ->
    none.

%% The slot of the continuation, if the next instruction starts with loading it. The
%% code of call_last can be shared, and what jumps to it has not loaded anything,
%% unless the backend is one for which it is not.
popped_continuation_slot(<<?OP_DEALLOCATE, Rest/binary>>, _State) ->
    {NWords, _} = decode_literal(Rest),
    NWords;
popped_continuation_slot(<<?OP_CALL_LAST, Rest0/binary>>, #state{hot_capable = true}) ->
    {_Arity, Rest1} = decode_literal(Rest0),
    {_Label, Rest2} = decode_label(Rest1),
    {NWords, _} = decode_literal(Rest2),
    NWords;
popped_continuation_slot(_, _State) ->
    none.

%% Load the continuation of the function from the frame that is to be popped, unless
%% the previous instruction did it.
pop_continuation(MMod, MSt, _NWords, #state{continuation_loaded = true} = State) ->
    {set_frame_state(MMod, MSt, frameless), State#state{continuation_loaded = false}};
pop_continuation(MMod, MSt, NWords, State) ->
    {MMod:move_to_cp(MSt, {y_reg, NWords}), State}.

collect_get_tuple_elements(Rest, SrcArg, MMod, MSt) ->
    collect_get_tuple_elements(Rest, SrcArg, ?MAX_FUSED_EXTENDED_DESTS, MMod, MSt).

collect_get_tuple_elements(
    <<?OP_GET_TUPLE_ELEMENT, Rest0/binary>> = FullBin, SrcArg, ExtendedDests, MMod, MSt0
) ->
    case peek_get_tuple_element(Rest0) of
        {SrcArg, _Element, none, _Rest1} when ExtendedDests =:= 0 ->
            {[], FullBin, MSt0};
        {SrcArg, Element, PeekedDest, Rest1} ->
            {MSt1, Dest, Rest2} = decode_dest(Rest1, MMod, MSt0),
            ?TRACE("FUSE: + get_tuple_element ~p, ~p, ~p\n", [SrcArg, Element, Dest]),
            case Dest =:= SrcArg of
                true ->
                    %% This get_tuple_element overwrites the source register.
                    %% Include it but stop collecting: subsequent get_tuple_elements
                    %% would read from the new value, not the original tuple.
                    {[{Element, Dest}], Rest2, MSt1};
                false ->
                    ExtendedDests1 =
                        case PeekedDest of
                            none -> ExtendedDests - 1;
                            _ -> ExtendedDests
                        end,
                    {MoreElements, RestN, MStN} =
                        collect_get_tuple_elements(Rest2, SrcArg, ExtendedDests1, MMod, MSt1),
                    {[{Element, Dest} | MoreElements], RestN, MStN}
            end;
        {_OtherReg, _Element, _Dest, _Rest1} ->
            {[], FullBin, MSt0}
    end;
collect_get_tuple_elements(Rest, _SrcArg, _ExtendedDests, _MMod, MSt) ->
    {[], Rest, MSt}.

%% The operands of get_tuple_element, without emitting code: the registers are as
%% peek_vm_reg/1 returns them, and what is returned last starts with the destination.
peek_get_tuple_element(Bin) ->
    {Source, Rest1} = peek_vm_reg(Bin),
    {Element, Rest2} = decode_literal(Rest1),
    {Dest, _Rest3} = peek_vm_reg(Rest2),
    {Source, Element, Dest, Rest2}.

%% The x or y register that a compact term is, without emitting code: `none' for an
%% extended register, or for anything else.
peek_vm_reg(<<?COMPACT_EXTENDED_TYPED_REGISTER, Rest0/binary>>) ->
    {Reg, Rest1} = peek_vm_reg(Rest0),
    {_Type, Rest2} = decode_literal(Rest1),
    {Reg, Rest2};
peek_vm_reg(Bin) ->
    case peek_reg(Bin) of
        {{x, X}, Rest} when X < ?MAX_REG -> {{x_reg, X}, Rest};
        {{y, Y}, Rest} -> {{y_reg, Y}, Rest};
        {_, Rest} -> {none, Rest}
    end.

emit_fused_tuple_ops(IsTupleLabel, TestArityLabel, Arg1, Arity, GetElements, MMod, MSt0) ->
    %% The BEAM Types chunk (versions 2-4, up to OTP 29) does not encode tuple
    %% arity, so {typed, _, t_tuple} never carries an arity to specialize on.
    {MSt1, Op, Own} = test_operand(MMod, MSt0, Arg1),
    MSt2a = cond_jump_to_label(
        {Op, '&', ?TERM_PRIMARY_MASK, '!=', ?TERM_PRIMARY_BOXED},
        IsTupleLabel,
        MMod,
        MSt1
    ),
    {MSt3, Base} = boxed_base_after_test(
        MMod, MSt2a, Op, Own, Arg1, max_element_index(GetElements)
    ),
    {MSt4, HeaderReg} = MMod:get_array_element(MSt3, Base, 0),
    %% A tuple header IS the arity shifted up, since ?TERM_BOXED_TUPLE is 0, so
    %% "is it a tuple" and "is its arity N" are one comparison against
    %% ?TUPLE_HEADER(N) -- provided both tests fail to the same place. When they
    %% do not (a `case' with several tuple patterns), they have to stay apart to
    %% branch to their own labels, which is why BEAM keeps an
    %% i_is_tuple_of_arity_ff alongside its i_is_tuple_of_arity.
    MSt5 =
        case IsTupleLabel =:= TestArityLabel of
            true ->
                cond_jump_to_label(
                    {{free, HeaderReg}, '!=', ?TUPLE_HEADER(Arity)}, IsTupleLabel, MMod, MSt4
                );
            false ->
                MSt4a = cond_jump_to_label(
                    {HeaderReg, '&', ?TERM_BOXED_TAG_MASK, '!=', ?TERM_BOXED_TUPLE},
                    IsTupleLabel,
                    MMod,
                    MSt4
                ),
                cond_jump_to_label(
                    {{free, HeaderReg}, '!=', ?TUPLE_HEADER(Arity)}, TestArityLabel, MMod, MSt4a
                )
        end,
    MSt8 = lists:foldl(
        fun({Element, Dest}, AccMSt0) ->
            AccMSt1 = MMod:move_array_element(AccMSt0, Base, Element + 1, Dest),
            MMod:free_native_registers(AccMSt1, [Dest])
        end,
        MSt5,
        GetElements
    ),
    MSt9 = free_base(MMod, MSt8, Base),
    ?ASSERT_ALL_NATIVE_FREE(MSt9),
    MSt9.

%% Fuse is_tagged_tuple + get_tuple_element* on the same register.
%%
%% BEAM's ops.tab defines an is_tuple + is_tagged_tuple fusion, but OTP already
%% lowers record matches to a bare is_tagged_tuple (no preceding is_tuple), so
%% that pattern never reaches AtomVM. What does follow is_tagged_tuple is the
%% record field reads (get_tuple_element). is_tagged_tuple already loads and
%% tag-strips the boxed pointer to validate the record; the following
%% get_tuple_element ops otherwise reload the source and re-strip it. Fusing
%% keeps the stripped pointer and reads the fields directly -- the same payoff
%% as the is_tuple + test_arity + get_tuple_element fusion.
try_fuse_tagged_tuple_ops(Rest0, Arg1, Label, Arity, AtomIndex, MMod, MSt0, State0) ->
    SrcArg = unwrap_typed(Arg1),
    case collect_get_tuple_elements(Rest0, SrcArg, MMod, MSt0) of
        {[], _Rest, _MSt} ->
            not_fused;
        {GetElements, Rest1, MSt1} ->
            ?TRACE("FUSE: is_tagged_tuple ~p + get_tuple_element ~p\n", [Label, GetElements]),
            MStFused = emit_fused_tagged_tuple_ops(
                Label, Arg1, Arity, AtomIndex, GetElements, MMod, MSt1, State0
            ),
            {fused, MStFused, Rest1}
    end.

emit_fused_tagged_tuple_ops(
    Label, Arg1, Arity, AtomIndex, GetElements, MMod, MSt0, #state{atom_resolver = AtomResolver}
) ->
    %% Resolve the expected record tag atom FIRST, before the tuple pointer is
    %% live: the resolution allocates a scratch register, so doing it now keeps
    %% the register pressure of the tuple-matching sequence flat.
    {MSt1, AtomReg} =
        case maps:find(AtomResolver(AtomIndex), ?DEFAULT_ATOMS) of
            error ->
                MMod:get_module_atom_term(MSt0, AtomIndex);
            {ok, Val} ->
                {MSt0, Val}
        end,
    KnownTuple = is_known_tuple(Arg1),
    {MSt4, Base} = record_base(
        MMod, MSt1, unwrap_typed(Arg1), KnownTuple, Label, max_element_index(GetElements)
    ),
    MSt9 = jump_unless_tuple_arity(MMod, MSt4, Base, Arity, Label),
    %% Read the record tag atom (tuple element 0, at word 1) into a SEPARATE
    %% register so that the pointer to the tuple is still there for the fields.
    {MSt10, AtomElemReg} = MMod:get_array_element(MSt9, Base, 1),
    MSt11 = cond_jump_to_label({AtomElemReg, '!=', AtomReg}, Label, MMod, MSt10),
    MSt12 = MMod:free_native_registers(MSt11, [AtomElemReg]),
    MSt13 = MMod:free_native_registers(MSt12, [AtomReg]),
    MSt14 = lists:foldl(
        fun({Element, Dest}, AccMSt0) ->
            AccMSt1 = MMod:move_array_element(AccMSt0, Base, Element + 1, Dest),
            MMod:free_native_registers(AccMSt1, [Dest])
        end,
        MSt13,
        GetElements
    ),
    MSt15 = free_base(MMod, MSt14, Base),
    ?ASSERT_ALL_NATIVE_FREE(MSt15),
    MSt15.

%% @doc verify_match_state and return the term_ptr for Reg.
%% Actually, this means Reg isn't restored with OR ?TERM_PRIMARY_BOXED
verify_is_match_state_and_get_ptr(MMod, MSt0, {typed, Src, {t_bs_matchable, _Unit}}) ->
    %% If Src is of type t_bs_matchable, it means it's boxed but we need to check
    %% if it is a bin_match_state (OTP27 type had a bs_context type but it's
    %% gone with OTP28)
    {MSt1, SrcReg} = MMod:move_to_native_register(MSt0, Src),
    verify_is_match_state_and_get_ptr0(MMod, MSt1, SrcReg);
verify_is_match_state_and_get_ptr(MMod, MSt0, {typed, Src, _}) ->
    verify_is_match_state_and_get_ptr(MMod, MSt0, Src);
verify_is_match_state_and_get_ptr(MMod, MSt0, Src) ->
    % Default case is to check it's boxed
    {MSt1, Reg} = MMod:move_to_native_register(MSt0, Src),
    MSt2 = verify_is_boxed(MMod, MSt1, Reg),
    verify_is_match_state_and_get_ptr0(MMod, MSt2, Reg).

verify_is_match_state_and_get_ptr0(MMod, MSt0, Reg) ->
    {MSt1, Reg} = MMod:and_(MSt0, {free, Reg}, ?TERM_PRIMARY_CLEAR_MASK),
    {MSt2, BoxTag} = MMod:get_array_element(MSt1, Reg, 0),
    MSt3 = cond_raise_badarg(
        {{free, BoxTag}, '&', ?TERM_BOXED_TAG_MASK, '!=', ?TERM_BOXED_BIN_MATCH_STATE}, MMod, MSt2
    ),
    {MSt3, Reg}.

verify_is_immediate(Arg1, ImmediateTag, FailLabel, MMod, MSt0) ->
    verify_is_immediate(Arg1, ?TERM_IMMED_TAG_MASK, ImmediateTag, FailLabel, MMod, MSt0).

verify_is_immediate(Arg1, ImmediateMask, ImmediateTag, _FailLabel, _MMod, MSt0) when
    is_integer(Arg1) andalso Arg1 band ImmediateMask =:= ImmediateTag
->
    MSt0;
verify_is_immediate(Arg1, ImmediateMask, ImmediateTag, 0, MMod, MSt0) ->
    {MSt1, Op, Own} = kept_test_operand(MMod, MSt0, Arg1),
    cond_raise_badarg(
        {test_operand_arg(Op, Own), '&', ImmediateMask, '!=', ImmediateTag}, MMod, MSt1
    );
verify_is_immediate(Arg1, ImmediateMask, ImmediateTag, FailLabel, MMod, MSt0) ->
    {MSt1, Op, Own} = kept_test_operand(MMod, MSt0, Arg1),
    cond_jump_to_label(
        {test_operand_arg(Op, Own), '&', ImmediateMask, '!=', ImmediateTag}, FailLabel, MMod, MSt1
    ).

verify_is_integer(Arg1, Fail, MMod, MSt0) ->
    verify_is_immediate(Arg1, ?TERM_INTEGER_TAG, Fail, MMod, MSt0).

verify_is_atom(Arg1, Fail, MMod, MSt0) ->
    verify_is_immediate(Arg1, ?TERM_IMMED2_TAG_MASK, ?TERM_IMMED2_ATOM, Fail, MMod, MSt0).

verify_is_immediate_or_boxed(Arg1, ImmediateTag, BoxedTag, FailLabel, MMod, MSt0) ->
    verify_is_immediate_or_boxed(
        Arg1, ImmediateTag, ?TERM_BOXED_TAG_MASK, BoxedTag, FailLabel, MMod, MSt0
    ).

verify_is_immediate_or_boxed(
    Arg1, ImmediateTag, _BoxedMask, _BoxedTag, _FailLabel, _MMod, MSt0
) when
    is_integer(Arg1) andalso Arg1 band ?TERM_IMMED_TAG_MASK =:= ImmediateTag
->
    MSt0;
verify_is_immediate_or_boxed(
    {free, Arg1}, ImmediateTag, _BoxedMask, _BoxedTag, _FailLabel, _MMod, MSt0
) when
    is_integer(Arg1) andalso Arg1 band ?TERM_IMMED_TAG_MASK =:= ImmediateTag
->
    MSt0;
verify_is_immediate_or_boxed(
    ArgOrTuple, ImmediateTag, BoxedMask, BoxedTag, Label, MMod, MSt0
) ->
    {MSt1, Op, Own} =
        case ArgOrTuple of
            {free, Arg} -> test_operand(MMod, MSt0, Arg);
            _ -> kept_test_operand(MMod, MSt0, ArgOrTuple)
        end,
    MSt2 = MMod:if_block(MSt1, {Op, '&', ?TERM_IMMED_TAG_MASK, '!=', ImmediateTag}, fun(BSt0) ->
        verify_is_boxed_with_tag(Label, {free, Op}, BoxedMask, BoxedTag, MMod, BSt0)
    end),
    release_test_operand(MMod, MSt2, Op, Own).

verify_is_any_integer(Arg1, Fail, MMod, MSt0) ->
    verify_is_immediate_or_boxed(
        Arg1,
        ?TERM_INTEGER_TAG,
        ?TERM_BOXED_TAG_MASK_NO_SIGN,
        ?TERM_BOXED_POSITIVE_INTEGER,
        Fail,
        MMod,
        MSt0
    ).

verify_is_number(Arg1, Fail, MMod, MSt0) ->
    {MSt1, Reg} = MMod:copy_to_native_register(MSt0, Arg1),
    {MSt2, IsNumber} = MMod:call_primitive(MSt1, ?PRIM_TERM_IS_NUMBER, [{free, Reg}]),
    cond_raise_badarg_or_jump_to_fail_label(
        {'(bool)', {free, IsNumber}, '==', false}, Fail, MMod, MSt2
    ).

%%-----------------------------------------------------------------------------
%% @doc Test if Arg1 is a binary, jump to FailLabel if it isn't or raise
%% badarg if FailLabel is 0
%% @param Arg1 element to test
%% @param FailLabel label to jump to if Arg1 is not a binary or 0 to raise
%% @param MMod backend module
%% @param MSt0 backend state
%% @return new backend state
%%-----------------------------------------------------------------------------
verify_is_bitstring(Arg1, FailLabel, MMod, MSt0) ->
    {MSt1, Op, Own} = kept_test_operand(MMod, MSt0, Arg1),
    MSt2 = verify_is_boxed(MMod, MSt1, Op, FailLabel),
    {MSt3, Reg} = untag_after_test(MMod, MSt2, Op, Own, Arg1),
    MSt4 = MMod:move_array_element(MSt3, Reg, 0, Reg),
    {MSt5, Reg} = MMod:and_(MSt4, {free, Reg}, ?TERM_BOXED_TAG_MASK),
    MSt6 = cond_raise_badarg_or_jump_to_fail_label(
        {'and', [
            {Reg, '!=', ?TERM_BOXED_REFC_BINARY},
            {Reg, '!=', ?TERM_BOXED_HEAP_BINARY},
            {Reg, '!=', ?TERM_BOXED_SUB_BINARY}
        ]},
        FailLabel,
        MMod,
        MSt5
    ),
    MMod:free_native_registers(MSt6, [Reg]).

cond_raise_badarg(Cond, MMod, MSt0) ->
    cond_raise_error(Cond, ?BADARG_ATOM, MMod, MSt0).

cond_raise_error(Cond, Reason, MMod, MSt0) ->
    case supports_deferred_raise(MMod) of
        true ->
            cond_raise_outlined(Cond, ?PRIM_RAISE_ERROR, [Reason], MMod, MSt0);
        false ->
            MMod:if_block(MSt0, Cond, fun(BlockSt) ->
                MMod:call_primitive_last(BlockSt, ?PRIM_RAISE_ERROR, [
                    ctx, jit_state, offset, Reason
                ])
            end)
    end.

%% Whether the backend can outline raise blocks to the module tail (see
%% cond_raise_outlined/5 and flush_deferred_raises/2).
supports_deferred_raise(MMod) ->
    erlang:function_exported(MMod, add_deferred_raise, 5).

%% Emit a conditionally-taken raise whose body is deferred to the module tail:
%% the site only branches to a fresh stub label when the error condition holds,
%% so the happy path is not interleaved with the (cold) raise setup. The stub
%% and its dedup are emitted later by flush_deferred_raises/2. SiteOffset is
%% captured here so the outlined raise reports the site's line, not the tail's.
cond_raise_outlined(Cond, Prim, ExtraArgs, MMod, MSt0) ->
    cond_raise_outlined(Cond, Prim, ExtraArgs, MMod, MSt0, site_offset(MMod, MSt0)).

%% Same, for a site whose offset is not the current one: code outlined to the
%% module tail must still report the offset of the opcode it belongs to, or the
%% stacktrace names whatever the tail happens to sit after.
cond_raise_outlined(Cond, Prim, ExtraArgs, MMod, MSt0, SiteOffset) ->
    StubRef = make_ref(),
    MSt1 = cond_jump_to_label(Cond, StubRef, MMod, MSt0),
    MMod:add_deferred_raise(MSt1, StubRef, SiteOffset, Prim, ExtraArgs).

%% Emit the deferred raise stubs at the module tail. Blocks with the same
%% {Frame, Prim, ExtraArgs} are shared: the per-site offset is reloaded into a
%% fresh register (deterministic, since reset_regs_fresh gives an identical state),
%% then the first occurrence emits the tail-calling raise and later ones branch
%% to it. ctx/jit_state are pinned, so the shared body only reads that register.
%% One key of OP_GET_MAP_ELEMENTS. The primitive returns the value, or one of two
%% words that are not terms. Neither the map nor the key is needed after the call,
%% unless there are other keys.
get_map_element(MMod, MSt0, Map, Key, Dest, Label) ->
    {MSt1, ValueReg} = MMod:call_primitive(MSt0, ?PRIM_TERM_GET_MAP_ASSOC, [
        ctx, Map, {free, Key}
    ]),
    MSt2 = cond_jump_to_label({ValueReg, '==', ?TERM_MAP_LOOKUP_NOT_FOUND}, Label, MMod, MSt1),
    MSt3 = cond_raise_error(
        {ValueReg, '==', ?TERM_MAP_LOOKUP_OUT_OF_MEMORY}, ?OUT_OF_MEMORY_ATOM, MMod, MSt2
    ),
    MSt4 = MMod:move_to_vm_register(MSt3, ValueReg, Dest),
    MMod:free_native_registers(MSt4, [ValueReg, Dest]).

%% Emit the bodies of the per-module callable stubs registered by
%% MMod:stub_ref/3 (factorized inline sequences shared by many sites; see
%% compare_stub_call in the aarch64 backend). Loops in case a body
%% registers another stub.
flush_deferred_stubs(MMod, MSt0) ->
    case erlang:function_exported(MMod, take_deferred_stubs, 1) of
        false ->
            MSt0;
        true ->
            case MMod:take_deferred_stubs(MSt0) of
                {[], MSt1} ->
                    MSt1;
                {Stubs, MSt1} ->
                    MStN = lists:foldl(
                        fun({Ref, BodyFun}, MStA) ->
                            MStB = MMod:add_label(MStA, Ref),
                            MStC = MMod:reset_regs_fresh(MStB),
                            BodyFun(MStC)
                        end,
                        MSt1,
                        Stubs
                    ),
                    flush_deferred_stubs(MMod, MStN)
            end
    end.

flush_deferred_raises(MMod, MSt0) ->
    case erlang:function_exported(MMod, take_deferred_raises, 1) of
        false ->
            MSt0;
        true ->
            {Deferred, MSt1} = MMod:take_deferred_raises(MSt0),
            {_Cache, MStN} = lists:foldl(
                fun({StubRef, SiteOffset, Prim, ExtraArgs}, {Cache, MStA}) ->
                    MStB = MMod:add_label(MStA, StubRef),
                    {MStC, Frame} = enter_site(MMod, MMod:reset_regs_fresh(MStB), SiteOffset),
                    {MStD, SiteReg} = move_exit_site_to_native_register(MMod, MStC, SiteOffset),
                    Key = {Frame, Prim, ExtraArgs},
                    case Cache of
                        #{Key := SharedExit0} ->
                            {MStE, SharedExit1} = jump_to_shared_exit(
                                MMod, MStD, SiteReg, SharedExit0
                            ),
                            {
                                Cache#{Key := SharedExit1},
                                MMod:free_native_registers(MStE, [SiteReg])
                            };
                        _ ->
                            {MStE, SharedExit} = enter_shared_exit(MMod, MStD, SiteReg),
                            MStF = MMod:call_primitive_last(MStE, Prim, [
                                ctx, jit_state, {free, SiteReg} | ExtraArgs
                            ]),
                            {Cache#{Key => SharedExit}, MStF}
                    end
                end,
                {#{}, MSt1},
                Deferred
            ),
            MStN
    end.

%% A backend that has these functions has its own form for the outlined exits, that
%% share the code that calls the primitive: what identifies the site in a register,
%% what that code starts with, and the jump to it.
move_exit_site_to_native_register(MMod, MSt, SiteOffset) ->
    case erlang:function_exported(MMod, move_exit_site_to_native_register, 2) of
        true -> MMod:move_exit_site_to_native_register(MSt, SiteOffset);
        false -> move_site_to_native_register(MMod, MSt, SiteOffset)
    end.

enter_shared_exit(MMod, MSt, SiteReg) ->
    case erlang:function_exported(MMod, enter_shared_exit, 2) of
        true -> MMod:enter_shared_exit(MSt, SiteReg);
        false -> {MSt, MMod:offset(MSt)}
    end.

jump_to_shared_exit(MMod, MSt, SiteReg, SharedExit) ->
    case erlang:function_exported(MMod, jump_to_shared_exit, 3) of
        true -> MMod:jump_to_shared_exit(MSt, SiteReg, SharedExit);
        false -> {MMod:jump_to_offset(MSt, SharedExit), SharedExit}
    end.

cond_raise_badarg_or_jump_to_fail_label(Cond, 0, MMod, MSt0) ->
    cond_raise_badarg(Cond, MMod, MSt0);
cond_raise_badarg_or_jump_to_fail_label(Cond, FailLabel, MMod, MSt0) when FailLabel > 0 ->
    cond_jump_to_label(Cond, FailLabel, MMod, MSt0).

scale_size_by_unit(SizeReg, Unit, Fail, MMod, MSt0) ->
    MSt1 = cond_jump_to_label({SizeReg, '<', 0}, Fail, MMod, MSt0),
    {_MinSmall, MaxSmall} = small_integer_bounds(MMod),
    % leave two bits of headroom so that adding the match offset cannot overflow
    MaxSize = (1 bsl (MMod:word_size() * 8 - 2)) div max(Unit, 1),
    MSt2 =
        if
            MaxSize >= MaxSmall ->
                % the size is a small integer, so it can never exceed MaxSize
                MSt1;
            true ->
                {MSt1a, MaxReg} = MMod:move_to_native_register(MSt1, MaxSize),
                cond_jump_to_label({{free, MaxReg}, '<', SizeReg}, Fail, MMod, MSt1a)
        end,
    MMod:mul(MSt2, SizeReg, Unit).

%% @doc Get the value of the size of a segment that is constructed. If it is not a
%% small integer, jump to the fail label or raise an error.
segment_size_to_int(Size, Fail, MMod, MSt0) when is_integer(Size) ->
    MSt1 = verify_is_integer(Size, Fail, MMod, MSt0),
    term_to_int(Size, Fail, MMod, MSt1);
segment_size_to_int(Size, Fail, MMod, MSt0) when Fail > 0 ->
    term_to_int(Size, Fail, MMod, MSt0);
segment_size_to_int(Size, 0, MMod, MSt0) ->
    {MSt1, Reg} = MMod:move_to_native_register(MSt0, Size),
    MSt2 = MMod:if_block(
        MSt1, {Reg, '&', ?TERM_IMMED_TAG_MASK, '!=', ?TERM_INTEGER_TAG}, fun(BSt0) ->
            raise_segment_size_error(Reg, MMod, BSt0)
        end
    ),
    MMod:shift_right_arith(MSt2, {free, Reg}, 4).

%% @doc As above, for a size in a native register that can also be the atom all.
verify_is_segment_size_or_all(Reg, Fail, MMod, MSt0) ->
    MMod:if_block(
        MSt0, {Reg, '&', ?TERM_IMMED_TAG_MASK, '!=', ?TERM_INTEGER_TAG}, fun(BSt0) ->
            case Fail of
                0 ->
                    MMod:if_block(BSt0, {Reg, '!=', ?ALL_ATOM}, fun(BSt1) ->
                        raise_segment_size_error(Reg, MMod, BSt1)
                    end);
                _ ->
                    cond_jump_to_label({Reg, '!=', ?ALL_ATOM}, Fail, MMod, BSt0)
            end
        end
    ).

%% @doc Raise the error for a size of a segment that is not a small integer:
%% system_limit if it is a larger one, as no binary can have this size, and badarg
%% otherwise. Reg is modified.
raise_segment_size_error(Reg, MMod, MSt0) ->
    MSt1 = cond_raise_badarg(
        {Reg, '&', ?TERM_PRIMARY_MASK, '!=', ?TERM_PRIMARY_BOXED}, MMod, MSt0
    ),
    {MSt2, Reg} = MMod:and_(MSt1, {free, Reg}, ?TERM_PRIMARY_CLEAR_MASK),
    MSt3 = MMod:move_array_element(MSt2, Reg, 0, Reg),
    {MSt4, Reg} = MMod:and_(MSt3, {free, Reg}, ?TERM_BOXED_TAG_MASK),
    MSt5 = cond_raise_error(
        {Reg, '==', ?TERM_BOXED_POSITIVE_INTEGER}, ?SYSTEM_LIMIT_ATOM, MMod, MSt4
    ),
    MMod:call_primitive_last(MSt5, ?PRIM_RAISE_ERROR, [ctx, jit_state, offset, ?BADARG_ATOM]).

% As scale_size_by_unit, but raising badarg for negative and system_limit for overflow.
scale_size_by_unit_raising(SizeReg, Unit, Fail, MMod, MSt0) ->
    MSt1 = cond_raise_badarg_or_jump_to_fail_label({SizeReg, '<', 0}, Fail, MMod, MSt0),
    {_MinSmall, MaxSmall} = small_integer_bounds(MMod),
    MaxSize = (1 bsl (MMod:word_size() * 8 - 2)) div max(Unit, 1),
    MSt2 =
        if
            MaxSize >= MaxSmall ->
                MSt1;
            true ->
                {MSt1a, MaxReg} = MMod:move_to_native_register(MSt1, MaxSize),
                TooLarge = {{free, MaxReg}, '<', SizeReg},
                case Fail of
                    0 -> cond_raise_error(TooLarge, ?SYSTEM_LIMIT_ATOM, MMod, MSt1a);
                    _ -> cond_jump_to_label(TooLarge, Fail, MMod, MSt1a)
                end
        end,
    MMod:mul(MSt2, SizeReg, Unit).

% Like term_to_int/4 but for utf segment sources, which must be integer code
% points. term_to_int's first clause assumes a bare-integer argument is an
% already-tagged integer term and just shifts it, but decode_compact_term
% returns the term value of a constant non-integer (e.g. the atom 'false',
% folded from a boolean expression) as a bare integer too. Shifting that
% silently turns its tag bits into a bogus code point (the JIT-only bug). Here
% a constant term that is not integer-tagged is a compile-time type error:
% raise badarg / jump to the fail label, matching the emulator's
% VERIFY_IS_INTEGER. All other source shapes (registers, typed registers,
% literals) reuse term_to_int, whose register path already type-checks.
utf_term_to_int(Term, _FailLabel, _MMod, MSt0) when
    is_integer(Term), Term band ?TERM_IMMED_TAG_MASK =:= ?TERM_INTEGER_TAG
->
    {MSt0, Term bsr 4};
utf_term_to_int(Term, FailLabel, MMod, MSt0) when is_integer(Term) ->
    % Constant non-integer term value (e.g. the atom 'false'): materialize it
    % and run the same tag check as the register path below, which always fails
    % here and raises badarg / jumps to the fail label.
    {MSt1, Reg} = MMod:move_to_native_register(MSt0, Term),
    MSt2 = cond_raise_badarg_or_jump_to_fail_label(
        {Reg, '&', ?TERM_IMMED_TAG_MASK, '!=', ?TERM_INTEGER_TAG}, FailLabel, MMod, MSt1
    ),
    {MSt3, IntReg} = MMod:shift_right(MSt2, {free, Reg}, 4),
    {MSt3, IntReg};
utf_term_to_int(Term, FailLabel, MMod, MSt0) ->
    term_to_int(Term, FailLabel, MMod, MSt0).

term_to_int(Term, _FailLabel, _MMod, MSt0) when is_integer(Term) ->
    {MSt0, Term bsr 4};
term_to_int({literal, Val}, _FailLabel, _MMod, MSt0) when is_integer(Val) ->
    {MSt0, Val};
% Optimized case: when we have type information showing this is an integer small enough, skip the type check
term_to_int({typed, Term, {t_integer, Range}}, FailLabel, MMod, MSt0) ->
    case is_small_integer_range(Range, Range, MMod) of
        true ->
            {MSt1, Reg} = MMod:move_to_native_register(MSt0, Term),
            {MSt2, IntReg} = MMod:shift_right_arith(MSt1, {free, Reg}, 4),
            {MSt2, IntReg};
        false ->
            term_to_int(Term, FailLabel, MMod, MSt0)
    end;
term_to_int({typed, Term, _NonIntegerType}, FailLabel, MMod, MSt0) ->
    % Type information shows it's not an integer, fall back to generic path
    term_to_int(Term, FailLabel, MMod, MSt0);
term_to_int(Term, FailLabel, MMod, MSt0) ->
    {MSt1, Reg} = MMod:move_to_native_register(MSt0, Term),
    MSt2 = cond_raise_badarg_or_jump_to_fail_label(
        {Reg, '&', ?TERM_IMMED_TAG_MASK, '!=', ?TERM_INTEGER_TAG}, FailLabel, MMod, MSt1
    ),
    {MSt3, IntReg} = MMod:shift_right_arith(MSt2, {free, Reg}, 4),
    {MSt3, IntReg}.

%% @doc Peek at the OP_PUT_RECORD `Id' argument and try to resolve it to a
%% record defined in the current module. Returns `{ok, RecInfo, Rest}' on
%% success, where `Rest' points past the consumed Id bytes, or `not_local' if
%% the id is unresolvable or points to a record defined elsewhere.
peek_local_record_id(<<0:4, ?COMPACT_ATOM:4, _/binary>>, _State) ->
    %% Atom index 0 is NIL — never a record id.
    not_local;
peek_local_record_id(<<_:4, ?COMPACT_ATOM:4, _/binary>> = Bin, #state{
    atom_resolver = AR, record_resolver = RR
}) ->
    {AtomIndex, Rest} = decode_atom(Bin),
    case RR(AR(AtomIndex)) of
        undefined -> not_local;
        Info -> {ok, Info, Rest}
    end;
peek_local_record_id(<<_:4, ?COMPACT_LARGE_ATOM:4, _/binary>> = Bin, #state{
    atom_resolver = AR, record_resolver = RR
}) ->
    {AtomIndex, Rest} = decode_atom(Bin),
    case RR(AR(AtomIndex)) of
        undefined -> not_local;
        Info -> {ok, Info, Rest}
    end;
peek_local_record_id(<<?COMPACT_EXTENDED_LITERAL, Rest0/binary>>, #state{
    literal_resolver = LR, record_resolver = RR
}) ->
    {LitIndex, Rest} = decode_literal(Rest0),
    case LR(LitIndex) of
        Atom when is_atom(Atom) ->
            case RR(Atom) of
                undefined -> not_local;
                Info -> {ok, Info, Rest}
            end;
        % A {Module, Name} id is checked at run time (the record must be
        % exported and the fields are not validated by the compiler).
        _ ->
            not_local
    end;
peek_local_record_id(_Bin, _State) ->
    not_local.

get_record_elements(Fail, RecInfo0, Rest1, MMod, MSt0, State0) ->
    {MSt1, Src, Rest2} = decode_compact_term(Rest1, MMod, MSt0, State0),
    {ListLen, Rest3} = decode_extended_list_header(Rest2),
    ?TRACE("OP_GET_RECORD_ELEMENTS ~p, ~p, ~p\n", [Fail, Src, ListLen]),
    NumPairs = ListLen div 2,
    RecInfo =
        case RecInfo0 of
            undefined -> MMod:get_vm_record_type(MSt1, Src);
            _ -> RecInfo0
        end,
    case RecInfo of
        #{fields := FieldAtoms} ->
            get_record_elements_resolved(
                Src, FieldAtoms, Fail, NumPairs, Rest3, MMod, MSt1, State0
            );
        undefined ->
            get_record_elements_generic(
                Src, Fail, NumPairs, Rest3, MMod, MSt1, State0
            )
    end.

put_record(Fail, Rest1, MMod, MSt0, State0) ->
    case peek_local_record_id(Rest1, State0) of
        {ok, RecInfo, Rest2Local} ->
            put_record_resolved(Fail, Rest2Local, RecInfo, MMod, MSt0, State0);
        not_local ->
            put_record_generic(Fail, Rest1, MMod, MSt0, State0)
    end.

peek_local_atom_record_id(<<_:4, Tag:4, _/binary>> = Bin, State) when
    Tag =:= ?COMPACT_ATOM; Tag =:= ?COMPACT_LARGE_ATOM
->
    peek_local_record_id(Bin, State);
peek_local_atom_record_id(_Bin, _State) ->
    not_local.

%% Jump to Fail if set, else raise via handle_error.
handle_error_or_jump_if(Cond, 0, MMod, MSt) ->
    handle_error_if(Cond, MMod, MSt);
handle_error_or_jump_if(Cond, Fail, MMod, MSt) ->
    cond_jump_to_label(Cond, Fail, MMod, MSt).

%% @doc Single-key OP_PUT_MAP_ASSOC: DestRest is the instruction from its
%% destination operand on, KVRest from its key on.
%%
%% The primitive may collect, so it takes the key and the value as roots along
%% with the source and the live registers, and they are decoded before the call.
%% The destination is decoded after it, see store_result/4.
put_map_assoc_one(Src, DestRest, Live, KVRest, MMod, MSt0, State0) ->
    {MSt1, Key, Rest1} = decode_compact_term(KVRest, MMod, MSt0, State0),
    {MSt2, Value, Rest2} = decode_compact_term(Rest1, MMod, MSt1, State0),
    ?TRACE("(~p,~p),]\n", [Key, Value]),
    {MSt3, ResultReg} = MMod:call_primitive(MSt2, ?PRIM_PUT_MAP_ASSOC_ONE_GC, [
        ctx, jit_state, {free, Src}, {free, Key}, {free, Value}, Live
    ]),
    MSt4 = handle_error_if({ResultReg, '==', 0}, MMod, MSt3),
    put_map_one_store_result(ResultReg, DestRest, Rest2, MMod, MSt4, State0).

%% @doc Single-key OP_PUT_MAP_EXACT. As put_map_assoc_one/7, except that a
%% missing key is reported by the primitive: it fails the guard when a fail
%% label is set (Label /= 0), and only raises badarg in body context.
%%
%% One bit tells a map from both failures, so the path that succeeds makes a
%% single test and they are told apart behind it.
put_map_exact_one(Label, Src, DestRest, Live, KVRest, MMod, MSt0, State0) ->
    {MSt1, Key, Rest1} = decode_compact_term(KVRest, MMod, MSt0, State0),
    {MSt2, Value, Rest2} = decode_compact_term(Rest1, MMod, MSt1, State0),
    ?TRACE("(~p,~p),]\n", [Key, Value]),
    {MSt3, ResultReg} = MMod:call_primitive(MSt2, ?PRIM_PUT_MAP_EXACT_ONE_GC, [
        ctx, jit_state, {free, Src}, {free, Key}, {free, Value}, Live
    ]),
    MSt4 = MMod:if_block(MSt3, {ResultReg, '&', ?PUT_MAP_EXACT_FAILED_MASK, '!=', 0}, fun(BSt0) ->
        BSt1 = cond_raise_badarg_or_jump_to_fail_label(
            {ResultReg, '==', ?PUT_MAP_EXACT_KEY_NOT_FOUND}, Label, MMod, BSt0
        ),
        MMod:call_primitive_last(BSt1, ?PRIM_HANDLE_ERROR, [ctx, jit_state, offset])
    end),
    put_map_one_store_result(ResultReg, DestRest, Rest2, MMod, MSt4, State0).

put_map_one_store_result(ResultReg, DestRest, Rest, MMod, MSt0, State0) ->
    {MSt1, _} = store_result(ResultReg, DestRest, MMod, MSt0),
    ?ASSERT_ALL_NATIVE_FREE(MSt1),
    emit_pass(Rest, MMod, MSt1, State0).

%% @doc Specialized OP_PUT_RECORD path for records defined in the current
%% module. The record-def lookup and per-field name-scan are resolved at JIT
%% compile time; the runtime only sees a primitive call that takes the record
%% index and a (position, value) array.
put_record_resolved(Fail, Rest2, #{index := RecIdx, fields := FieldAtoms}, MMod, MSt0, State0) ->
    NumFields = length(FieldAtoms),
    HeapNeed = NumFields + 2,
    FieldPos = field_position_map(FieldAtoms),

    {MSt1, Src, Rest3} = decode_compact_term(Rest2, MMod, MSt0, State0),
    {Live, Rest5} = decode_literal(skip_dest(Rest3)),
    {ListLen, Rest6} = decode_extended_list_header(Rest5),
    ?TRACE("OP_PUT_RECORD (resolved idx=~p) Src=~p Live=~p\n", [RecIdx, Src, Live]),
    NumPairs = ListLen div 2,

    {MSt5, NewSrc} = trim_and_ensure_free_with_extra_root(Src, Live, HeapNeed, MMod, MSt1),
    {MSt6, KVReg} =
        if
            NumPairs > 0 ->
                MMod:call_primitive(MSt5, ?PRIM_MALLOC, [
                    ctx, jit_state, NumPairs * 2 * MMod:word_size()
                ]);
            true ->
                MMod:move_to_native_register(MSt5, 0)
        end,
    MSt7 =
        if
            NumPairs > 0 -> handle_error_if({KVReg, '==', 0}, MMod, MSt6);
            true -> MSt6
        end,
    {MSt8, Rest7} = lists:foldl(
        fun(Index, {ASt0, ARest0}) ->
            {KeyAtomIndex, ARest1} = decode_atom(ARest0),
            #state{atom_resolver = AR} = State0,
            KeyAtom = AR(KeyAtomIndex),
            Position =
                case maps:find(KeyAtom, FieldPos) of
                    {ok, Pos} -> Pos;
                    error -> error({jit, unknown_record_field, KeyAtom})
                end,
            {ASt1, Value, ARest2} = decode_compact_term(ARest1, MMod, ASt0, State0),
            ASt2 = MMod:move_to_array_element(ASt1, Position, KVReg, Index * 2),
            ASt3 = MMod:move_to_array_element(ASt2, Value, KVReg, (Index * 2) + 1),
            ASt4 = MMod:free_native_registers(ASt3, [Value]),
            {ASt4, ARest2}
        end,
        {MSt7, Rest6},
        lists:seq(0, NumPairs - 1)
    ),
    {MSt9, ResultReg} = MMod:call_primitive(MSt8, ?PRIM_PUT_RECORD_RESOLVED, [
        ctx, jit_state, RecIdx, {free, NewSrc}, (NumPairs bsl 1) bor fail_flag(Fail), KVReg
    ]),
    MSt10 =
        if
            NumPairs > 0 ->
                {Ms, FreeReg} = MMod:call_primitive(MSt9, ?PRIM_FREE, [{free, KVReg}]),
                MMod:free_native_registers(Ms, [FreeReg]);
            true ->
                MMod:free_native_registers(MSt9, [KVReg])
        end,
    MSt11 = handle_error_or_jump_if({ResultReg, '==', 0}, Fail, MMod, MSt10),
    {MSt12, _} = store_result(ResultReg, Rest3, MMod, MSt11),
    ?ASSERT_ALL_NATIVE_FREE(MSt12),
    emit_pass(Rest7, MMod, MSt12, State0).

%% @doc Specialized OP_GET_RECORD_ELEMENTS — src is known to be a record of a
%% module-local type, so every field name resolves to a JIT-time-known boxed
%% offset and the per-field PRIM_RECORD_FIELD_POS call is eliminated.
%%
%% A pre-pass validates that every requested field exists in the tracked
%% record's layout. If any doesn't (the tracking was stale — src was rewritten
%% with a different record type between IS_NATIVE_RECORD and here), fall back
%% to the generic primitive path which does its own runtime type check.
get_record_elements_resolved(
    Src,
    FieldAtoms,
    Fail,
    NumPairs,
    Rest3,
    MMod,
    MSt0,
    #state{atom_resolver = AR} = State0
) ->
    FieldPos = field_position_map(FieldAtoms),
    case resolve_field_positions(NumPairs, Rest3, AR, FieldPos, []) of
        {ok, Positions, RestAfterList} ->
            emit_get_record_elements_resolved(
                Src, NumPairs, Rest3, Positions, RestAfterList, MMod, MSt0, State0
            );
        stale ->
            get_record_elements_generic(
                Src, Fail, NumPairs, Rest3, MMod, MSt0, State0
            )
    end.

%% Walk the field-name list at JIT time, resolving each to its boxed position
%% via the tracked record's layout. Returns `{ok, [Pos], RestAfterList}' on
%% success, or `stale' if any field isn't in the tracked layout.
resolve_field_positions(0, Rest, _AR, _FieldPos, Acc) ->
    {ok, lists:reverse(Acc), Rest};
resolve_field_positions(N, Bin0, AR, FieldPos, Acc) ->
    {AtomIndex, Bin1} = decode_atom(Bin0),
    %% Skip the dest register slot — we'll re-decode it during emission.
    Bin2 = skip_dest(Bin1),
    case maps:find(AR(AtomIndex), FieldPos) of
        {ok, P} ->
            resolve_field_positions(N - 1, Bin2, AR, FieldPos, [P | Acc]);
        error ->
            stale
    end.

%% Skip past one DEST register encoding.
%%-----------------------------------------------------------------------------
%% Forwarding receives.
%%
%% A clause that consumes a message and immediately sends it on can hand the
%% incoming message block to the next process instead of sizing and copying the
%% term into a fresh one, provided the outgoing message is the incoming one with
%% only immediate words changed (checked at run time by ?PRIM_FORWARD_MESSAGE)
%% and nothing that survives the clause still points into the block (decided
%% here).
%%
%% The walk starts at OP_LOOP_REC, tracks which registers hold a value derived
%% from the message, and stops at the first label -- so every offset it reports
%% is reached only along this one straight-line path. A clause qualifies when it
%% ends in a tail call or a return with no message-derived value among the
%% registers that leaves live; those are the only places a pointer into the
%% handed-over block could survive. Any opcode the walk does not model ends it,
%% so coverage can grow opcode by opcode without ever being wrong.
%%-----------------------------------------------------------------------------

%% @returns the byte offset of the OP_REMOVE_MESSAGE that may keep its block,
%% or `none'.
forward_analysis(<<?OP_LOOP_REC, Rest0/binary>>, CodeSize) ->
    Rest1 = skip_compact_term(Rest0),
    case peek_reg(Rest1) of
        {none, _} -> none;
        {Dst, Rest2} -> fa_walk(Rest2, CodeSize, #{Dst => true}, none)
    end.

fa_walk(<<>>, _CodeSize, _Derived, _Remove) ->
    none;
fa_walk(<<Op, Rest0/binary>> = Bin, CodeSize, Derived, Remove) ->
    case Op of
        ?OP_LINE ->
            {_Line, Rest1} = decode_literal(Rest0),
            fa_walk(Rest1, CodeSize, Derived, Remove);
        ?OP_MOVE ->
            {Src, Rest1} = peek_reg(Rest0),
            {Dst, Rest2} = peek_reg(Rest1),
            fa_walk(Rest2, CodeSize, fa_set(Dst, fa_is(Src, Derived), Derived), Remove);
        ?OP_GET_TUPLE_ELEMENT ->
            {Src, Rest1} = peek_reg(Rest0),
            {_Index, Rest2} = decode_literal(Rest1),
            {Dst, Rest3} = peek_reg(Rest2),
            fa_walk(Rest3, CodeSize, fa_set(Dst, fa_is(Src, Derived), Derived), Remove);
        ?OP_GET_HD ->
            fa_unary(Rest0, CodeSize, Derived, Remove);
        ?OP_GET_TL ->
            fa_unary(Rest0, CodeSize, Derived, Remove);
        ?OP_GET_LIST ->
            {Src, Rest1} = peek_reg(Rest0),
            {Hd, Rest2} = peek_reg(Rest1),
            {Tl, Rest3} = peek_reg(Rest2),
            Is = fa_is(Src, Derived),
            fa_walk(Rest3, CodeSize, fa_set(Tl, Is, fa_set(Hd, Is, Derived)), Remove);
        ?OP_PUT_LIST ->
            {Hd, Rest1} = peek_reg(Rest0),
            {Tl, Rest2} = peek_reg(Rest1),
            {Dst, Rest3} = peek_reg(Rest2),
            Is = fa_is(Hd, Derived) orelse fa_is(Tl, Derived),
            fa_walk(Rest3, CodeSize, fa_set(Dst, Is, Derived), Remove);
        ?OP_PUT_TUPLE2 ->
            {Dst, Rest1} = peek_reg(Rest0),
            {ListSize, Rest2} = decode_extended_list_header(Rest1),
            {Is, Rest3} = fa_elements(ListSize, Rest2, Derived, false),
            fa_walk(Rest3, CodeSize, fa_set(Dst, Is, Derived), Remove);
        ?OP_BIF0 ->
            {_Bif, Rest1} = decode_literal(Rest0),
            {Dst, Rest2} = peek_reg(Rest1),
            fa_walk(Rest2, CodeSize, fa_set(Dst, false, Derived), Remove);
        ?OP_TEST_HEAP ->
            case skip_allocator_list(Rest0) of
                none ->
                    none;
                Rest1 ->
                    {_Live, Rest2} = decode_literal(Rest1),
                    fa_walk(Rest2, CodeSize, Derived, Remove)
            end;
        ?OP_REMOVE_MESSAGE when Remove =:= none ->
            %% offset of this opcode in the code chunk
            fa_walk(Rest0, CodeSize, Derived, CodeSize - byte_size(Bin));
        ?OP_SEND when Remove =/= none ->
            %% send reads x0 (recipient) and x1 (message) and leaves the
            %% message in x0
            Derived1 = fa_set({x, 0}, fa_is({x, 1}, Derived), Derived),
            fa_tail(Rest0, Derived1, Remove);
        _ ->
            case fa_test_args(Op) of
                false -> none;
                NArgs -> fa_skip_test(NArgs, Rest0, CodeSize, Derived, Remove)
            end
    end.

%% Everything the clause could still be holding once it leaves: a tail call
%% leaves x0..x[Arity-1] live and drops the frame, a return leaves x0.
fa_tail(<<?OP_LINE, Rest0/binary>>, Derived, Remove) ->
    {_Line, Rest1} = decode_literal(Rest0),
    fa_tail(Rest1, Derived, Remove);
fa_tail(<<?OP_MOVE, Rest0/binary>>, Derived, Remove) ->
    {Src, Rest1} = peek_reg(Rest0),
    {Dst, Rest2} = peek_reg(Rest1),
    fa_tail(Rest2, fa_set(Dst, fa_is(Src, Derived), Derived), Remove);
fa_tail(<<?OP_CALL_LAST, Rest0/binary>>, Derived, Remove) ->
    {Arity, _Rest1} = decode_literal(Rest0),
    fa_live_clean(Arity, Derived, Remove);
fa_tail(<<?OP_CALL_ONLY, Rest0/binary>>, Derived, Remove) ->
    {Arity, _Rest1} = decode_literal(Rest0),
    fa_live_clean(Arity, Derived, Remove);
fa_tail(<<?OP_RETURN, _Rest/binary>>, Derived, Remove) ->
    fa_live_clean(1, Derived, Remove);
fa_tail(_Bin, _Derived, _Remove) ->
    none.

fa_live_clean(Arity, Derived, Remove) ->
    Live = [{x, N} || N <- lists:seq(0, Arity - 1)],
    case lists:any(fun(Reg) -> maps:is_key(Reg, Derived) end, Live) of
        true -> none;
        false -> Remove
    end.

fa_unary(Rest0, CodeSize, Derived, Remove) ->
    {Src, Rest1} = peek_reg(Rest0),
    {Dst, Rest2} = peek_reg(Rest1),
    fa_walk(Rest2, CodeSize, fa_set(Dst, fa_is(Src, Derived), Derived), Remove).

fa_elements(0, Rest, _Derived, Acc) ->
    {Acc, Rest};
fa_elements(N, Rest0, Derived, Acc) ->
    {Reg, Rest1} = peek_reg(Rest0),
    fa_elements(N - 1, Rest1, Derived, Acc orelse fa_is(Reg, Derived)).

fa_skip_test(0, Rest, CodeSize, Derived, Remove) ->
    fa_walk(Rest, CodeSize, Derived, Remove);
fa_skip_test(N, Rest0, CodeSize, Derived, Remove) ->
    fa_skip_test(N - 1, skip_compact_term(Rest0), CodeSize, Derived, Remove).

fa_is(none, _Derived) -> false;
fa_is(Reg, Derived) -> maps:is_key(Reg, Derived).

fa_set(none, _Is, Derived) -> Derived;
fa_set(Reg, true, Derived) -> Derived#{Reg => true};
fa_set(Reg, false, Derived) -> maps:remove(Reg, Derived).

%% Tests write no register; the count is the number of compact terms after the
%% failure label. An unlisted test ends the walk.
fa_test_args(?OP_IS_TUPLE) -> 2;
fa_test_args(?OP_IS_INTEGER) -> 2;
fa_test_args(?OP_IS_ATOM) -> 2;
fa_test_args(?OP_IS_PID) -> 2;
fa_test_args(?OP_IS_REFERENCE) -> 2;
fa_test_args(?OP_IS_NIL) -> 2;
fa_test_args(?OP_IS_BINARY) -> 2;
fa_test_args(?OP_IS_LIST) -> 2;
fa_test_args(?OP_IS_NONEMPTY_LIST) -> 2;
fa_test_args(?OP_IS_MAP) -> 2;
fa_test_args(?OP_IS_EQ_EXACT) -> 3;
fa_test_args(?OP_TEST_ARITY) -> 3;
fa_test_args(?OP_IS_TAGGED_TUPLE) -> 4;
fa_test_args(_Op) -> false.

%% Pure counterpart of decode_allocator_list/2: `none' when the shape is one
%% the walk does not model.
skip_allocator_list(<<?COMPACT_EXTENDED_ALLOCATION_LIST, Rest0/binary>>) ->
    {ListSize, Rest1} = decode_literal(Rest0),
    lists:foldl(
        fun
            (_Index, none) ->
                none;
            (_Index, Acc) ->
                {_Type, Acc1} = decode_literal(Acc),
                {_Count, Acc2} = decode_literal(Acc1),
                Acc2
        end,
        Rest1,
        lists:seq(1, ListSize)
    );
skip_allocator_list(Bin) ->
    {_HeapNeed, Rest} = decode_literal(Bin),
    Rest.

%% A compact term that is a register, or `none' for anything else (a literal,
%% an atom, the empty list): only registers can carry a message-derived value.
peek_reg(<<RegIndex:4, ?COMPACT_XREG:4, Rest/binary>>) ->
    {{x, RegIndex}, Rest};
peek_reg(<<RegIndex:4, ?COMPACT_YREG:4, Rest/binary>>) ->
    {{y, RegIndex}, Rest};
peek_reg(<<RegIndexH:3, 0:1, ?COMPACT_LARGE_XREG:4, RegIndexL, Rest/binary>>) ->
    {{x, (RegIndexH bsl 8) bor RegIndexL}, Rest};
peek_reg(<<RegIndexH:3, 0:1, ?COMPACT_LARGE_YREG:4, RegIndexL, Rest/binary>>) ->
    {{y, (RegIndexH bsl 8) bor RegIndexL}, Rest};
peek_reg(Bin) ->
    {none, skip_compact_term(Bin)}.

skip_dest(<<_RegIndex:4, ?COMPACT_XREG:4, Rest/binary>>) -> Rest;
skip_dest(<<_RegIndex:4, ?COMPACT_YREG:4, Rest/binary>>) -> Rest;
skip_dest(<<_:3, 0:1, ?COMPACT_LARGE_XREG:4, _, Rest/binary>>) -> Rest;
skip_dest(<<_:3, 0:1, ?COMPACT_LARGE_YREG:4, _, Rest/binary>>) -> Rest.

emit_get_record_elements_resolved(
    Src,
    NumPairs,
    Rest3,
    Positions,
    RestAfterList,
    MMod,
    MSt0,
    State0
) ->
    {MSt1, SrcReg} = MMod:move_to_native_register(MSt0, Src),
    {MSt2, SrcPtrReg} = MMod:copy_to_native_register(MSt1, SrcReg),
    {MSt3, SrcPtrReg} = MMod:and_(MSt2, {free, SrcPtrReg}, ?TERM_PRIMARY_CLEAR_MASK),
    {MSt4, _} = lists:foldl(
        fun({_Idx, Position}, {ASt0, ARest0}) ->
            {_AtomIndex, ARest1} = decode_atom(ARest0),
            {ASt1, Dest, ARest2} = decode_dest(ARest1, MMod, ASt0),
            ASt2 = MMod:move_array_element(ASt1, SrcPtrReg, Position, Dest),
            ASt3 = MMod:free_native_registers(ASt2, [Dest]),
            {ASt3, ARest2}
        end,
        {MSt3, Rest3},
        lists:zip(lists:seq(1, NumPairs), Positions)
    ),
    MSt5 = MMod:free_native_registers(MSt4, [SrcReg, SrcPtrReg]),
    ?ASSERT_ALL_NATIVE_FREE(MSt5),
    emit_pass(RestAfterList, MMod, MSt5, State0).

%% @doc Generic OP_GET_RECORD_ELEMENTS — src record type isn't tracked, so
%% each field name is resolved at runtime via PRIM_RECORD_FIELD_POS and the
%% bytecode-supplied fail label is used for missing-field errors.
get_record_elements_generic(
    Src,
    Fail,
    NumPairs,
    Rest3,
    MMod,
    MSt0,
    #state{atom_resolver = AtomResolver} = State0
) ->
    {MSt1, SrcReg} = MMod:move_to_native_register(MSt0, Src),
    {MSt2, SrcPtrReg} = MMod:copy_to_native_register(MSt1, SrcReg),
    {MSt3, SrcPtrReg} = MMod:and_(MSt2, {free, SrcPtrReg}, ?TERM_PRIMARY_CLEAR_MASK),
    {MSt4, Rest4} = lists:foldl(
        fun(_Idx, {ASt0, ARest0}) ->
            {AtomIndex, ARest1} = decode_atom(ARest0),
            {ASt1, Dest, ARest2} = decode_dest(ARest1, MMod, ASt0),
            ASt2 = MMod:free_native_registers(ASt1, [Dest]),
            {ASt3, FieldName} =
                case maps:find(AtomResolver(AtomIndex), ?DEFAULT_ATOMS) of
                    error ->
                        MMod:call_primitive(
                            ASt2, ?PRIM_MODULE_GET_ATOM_TERM_BY_ID, [jit_state, AtomIndex]
                        );
                    {ok, Val} ->
                        {ASt2, Val}
                end,
            {ASt4, PosReg} = MMod:call_primitive(ASt3, ?PRIM_RECORD_FIELD_POS, [
                SrcReg, {free, FieldName}
            ]),
            ASt5 = record_elements_fail_if({{free, PosReg}, '==', 0}, Fail, SrcReg, MMod, ASt4),
            {ASt5, ARest2}
        end,
        {MSt3, Rest3},
        lists:seq(1, NumPairs)
    ),
    {MSt5, _} = lists:foldl(
        fun(_Idx, {ASt0, ARest0}) ->
            {AtomIndex, ARest1} = decode_atom(ARest0),
            {ASt1, Dest, ARest2} = decode_dest(ARest1, MMod, ASt0),
            {ASt2, FieldName} =
                case maps:find(AtomResolver(AtomIndex), ?DEFAULT_ATOMS) of
                    error ->
                        MMod:call_primitive(
                            ASt1, ?PRIM_MODULE_GET_ATOM_TERM_BY_ID, [jit_state, AtomIndex]
                        );
                    {ok, Val} ->
                        {ASt1, Val}
                end,
            {ASt3, PosReg} = MMod:call_primitive(ASt2, ?PRIM_RECORD_FIELD_POS, [
                SrcReg, {free, FieldName}
            ]),
            ASt4 = MMod:move_array_element(ASt3, SrcPtrReg, {free, PosReg}, Dest),
            ASt5 = MMod:free_native_registers(ASt4, [Dest]),
            {ASt5, ARest2}
        end,
        {MSt4, Rest3},
        lists:seq(1, NumPairs)
    ),
    MSt6 = MMod:free_native_registers(MSt5, [SrcReg, SrcPtrReg]),
    ?ASSERT_ALL_NATIVE_FREE(MSt6),
    emit_pass(Rest4, MMod, MSt6, State0).

record_elements_fail_if(Cond, 0, SrcReg, MMod, MSt) ->
    MMod:if_block(MSt, Cond, fun(BSt) ->
        MMod:call_primitive_last(BSt, ?PRIM_RAISE_ERROR_TUPLE, [
            ctx, jit_state, offset, ?BADRECORD_ATOM, SrcReg
        ])
    end);
record_elements_fail_if(Cond, Fail, _SrcReg, MMod, MSt) ->
    cond_jump_to_label(Cond, Fail, MMod, MSt).

%% Record the assertion that `Src' holds a value of the module-local record
%% type identified by `(ModAtomIndex, NameAtomIndex)'. The backend's jit_regs
%% state holds the assertion and invalidates it on writes to Src, on C calls
%% clobbering x regs, and at labels.
maybe_track_record_type({x_reg, _} = Src, ModAtomIndex, NameAtomIndex, AR, RR, MMod, MSt) ->
    track_if_local(Src, ModAtomIndex, NameAtomIndex, AR, RR, MMod, MSt);
maybe_track_record_type({y_reg, _} = Src, ModAtomIndex, NameAtomIndex, AR, RR, MMod, MSt) ->
    track_if_local(Src, ModAtomIndex, NameAtomIndex, AR, RR, MMod, MSt);
maybe_track_record_type(_Src, _ModAtomIndex, _NameAtomIndex, _AR, _RR, _MMod, MSt) ->
    MSt.

track_if_local(Src, ModAtomIndex, NameAtomIndex, AR, RR, MMod, MSt) ->
    ModAtom = AR(ModAtomIndex),
    case AR(1) of
        ModAtom ->
            case RR(AR(NameAtomIndex)) of
                undefined ->
                    MSt;
                Info ->
                    MMod:set_vm_record_type(MSt, Src, Info#{name => AR(NameAtomIndex)})
            end;
        _ ->
            MSt
    end.

%% Build {FieldAtom => Position} where Position is the 1-based boxed-array
%% index (counting the def-pointer slot), matching jit_record_field_pos return
%% values: first declared field is position 2.
field_position_map(FieldAtoms) ->
    {Map, _} = lists:foldl(
        fun(Atom, {Acc, Pos}) -> {Acc#{Atom => Pos}, Pos + 1} end,
        {#{}, 2},
        FieldAtoms
    ),
    Map.

fail_flag(0) -> 0;
fail_flag(_) -> 1.

%% @doc Generic OP_PUT_RECORD path (cross-module records or records not
%% resolvable at JIT compile time). Falls back to runtime def lookup via
%% PRIM_RECORD_DEF_ARITY + PRIM_PUT_RECORD.
put_record_generic(Fail, Rest1, MMod, MSt0, State0) ->
    {MSt1, Id, Rest2} = decode_compact_term(Rest1, MMod, MSt0, State0),
    {MSt2, Src, Rest3} = decode_compact_term(Rest2, MMod, MSt1, State0),
    {Live, Rest5} = decode_literal(skip_dest(Rest3)),
    {ListLen, Rest6} = decode_extended_list_header(Rest5),
    ?TRACE("OP_PUT_RECORD ~p, ~p, ~p\n", [Id, Src, Live]),
    NumPairs = ListLen div 2,
    {MSt4, ArityReg} = MMod:call_primitive(MSt2, ?PRIM_RECORD_DEF_ARITY, [
        ctx, jit_state, {free, Id}, Src
    ]),
    MSt6 = MMod:add(MSt4, ArityReg, 2),
    {MSt8a, NewSrc} = trim_and_ensure_free_with_extra_root(
        Src, Live, {free, ArityReg}, MMod, MSt6
    ),
    {MSt9, NewId, _} = decode_compact_term(Rest1, MMod, MSt8a, State0),
    {MSt10, KVReg} =
        if
            NumPairs > 0 ->
                MMod:call_primitive(MSt9, ?PRIM_MALLOC, [
                    ctx, jit_state, NumPairs * 2 * MMod:word_size()
                ]);
            true ->
                MMod:move_to_native_register(MSt9, 0)
        end,
    MSt11 =
        if
            NumPairs > 0 -> handle_error_if({KVReg, '==', 0}, MMod, MSt10);
            true -> MSt10
        end,
    {MSt12, Rest7} = lists:foldl(
        fun(Index, {ASt0, ARest0}) ->
            {ASt1, Key, ARest1} = decode_compact_term(ARest0, MMod, ASt0, State0),
            {ASt2, Value, ARest2} = decode_compact_term(ARest1, MMod, ASt1, State0),
            ASt3 = MMod:move_to_array_element(ASt2, Key, KVReg, Index * 2),
            ASt4 = MMod:move_to_array_element(ASt3, Value, KVReg, (Index * 2) + 1),
            ASt5 = MMod:free_native_registers(ASt4, [Key, Value]),
            {ASt5, ARest2}
        end,
        {MSt11, Rest6},
        lists:seq(0, NumPairs - 1)
    ),
    {MSt13, ResultReg} = MMod:call_primitive(MSt12, ?PRIM_PUT_RECORD, [
        ctx, jit_state, {free, NewId}, {free, NewSrc}, (NumPairs bsl 1) bor fail_flag(Fail), KVReg
    ]),
    MSt14 =
        if
            NumPairs > 0 ->
                {Ms, FreeReg} = MMod:call_primitive(MSt13, ?PRIM_FREE, [{free, KVReg}]),
                MMod:free_native_registers(Ms, [FreeReg]);
            true ->
                MMod:free_native_registers(MSt13, [KVReg])
        end,
    MSt15 = handle_error_or_jump_if({ResultReg, '==', 0}, Fail, MMod, MSt14),
    {MSt16, _} = store_result(ResultReg, Rest3, MMod, MSt15),
    ?ASSERT_ALL_NATIVE_FREE(MSt16),
    emit_pass(Rest7, MMod, MSt16, State0).

%% OP_FCONV: convert a term to a double in fr[FPRegIndex], raising badarith if
%% the term is not a number.
%%
%% Type information from the compiler lets us specialise: an integer- or
%% number-typed source is provably a number, so the runtime term_is_number
%% guard is unnecessary. On FPU backends an integer-typed source additionally
%% gets an inline fast path for the common small-immediate-integer case
%% (untag + int->double), only calling the C term_conv_to_float for boxed
%% integers / bignums.
op_fconv(MMod, MSt0, {typed, Term, {t_integer, _Range}}, FPRegIndex) ->
    %% Provably an integer (small immediate or bignum). On FPU backends inline
    %% the common immediate-integer case; otherwise use the C conversion.
    case MMod:supports_fp(MSt0) of
        true -> op_fconv_int_inline(MMod, MSt0, Term, FPRegIndex);
        false -> op_fconv_number(MMod, MSt0, Term, FPRegIndex)
    end;
op_fconv(MMod, MSt0, {typed, Term, {t_number, _Range}}, FPRegIndex) ->
    %% Provably a number (integer or float). On FPU backends inline both the
    %% immediate-integer case and the boxed-float unbox (float accumulator
    %% loops convert a boxed float on every iteration); only bignums go
    %% through the C conversion.
    case MMod:supports_fp(MSt0) of
        true -> op_fconv_number_inline(MMod, MSt0, Term, FPRegIndex);
        false -> op_fconv_number(MMod, MSt0, Term, FPRegIndex)
    end;
op_fconv(MMod, MSt0, {typed, Term, {t_float, _Range}}, FPRegIndex) ->
    %% Provably a float, hence always a boxed float: unbox inline on FPU backends.
    case MMod:supports_fp(MSt0) of
        true ->
            {MSt1, Reg} = MMod:move_to_native_register(MSt0, Term),
            MSt2 = ensure_fpregs(MMod, MSt1),
            MMod:float_conv_float(MSt2, {free, Reg}, FPRegIndex);
        false ->
            op_fconv_number(MMod, MSt0, Term, FPRegIndex)
    end;
op_fconv(MMod, MSt0, {typed, Term, _OtherType}, FPRegIndex) ->
    %% A non-number static type would be a badarith at runtime; keep the guarded
    %% generic path rather than assuming.
    op_fconv_guarded(MMod, MSt0, Term, FPRegIndex);
op_fconv(MMod, MSt0, SrcValue, FPRegIndex) ->
    op_fconv_guarded(MMod, MSt0, SrcValue, FPRegIndex).

%% Inline conversion of an integer-typed source: immediate small integer is
%% untagged and converted in registers; a boxed integer / bignum falls back to
%% the C term_conv_to_float.
op_fconv_int_inline(MMod, MSt0, Term, FPRegIndex) ->
    {MSt1, Reg} = MMod:move_to_native_register(MSt0, Term),
    MSt2 = ensure_fpregs(MMod, MSt1),
    %% Test the immediate tag with '!=' (the only '&'-mask form the backends
    %% support), so the boxed/bignum fallback is the "then" branch and the
    %% inline immediate-int conversion is the "else".
    MSt3 = MMod:if_else_block(
        MSt2,
        {Reg, '&', ?TERM_IMMED_TAG_MASK, '!=', ?TERM_INTEGER_TAG},
        %% Boxed integer / bignum: fall back to the C conversion.
        fun(BSt0) ->
            {BSt1, ConvReg} = MMod:call_primitive(BSt0, ?PRIM_TERM_CONV_TO_FLOAT, [
                jit_state, Reg, FPRegIndex
            ]),
            MMod:free_native_registers(BSt1, [ConvReg])
        end,
        %% Immediate small integer: untag (arithmetic shift to preserve the sign
        %% of negative values) and convert inline.
        fun(BSt0) ->
            {BSt1, IntReg} = MMod:shift_right_arith(BSt0, Reg, 4),
            BSt2 = MMod:float_conv_int(BSt1, IntReg, FPRegIndex),
            MMod:free_native_registers(BSt2, [IntReg])
        end
    ),
    MMod:free_native_registers(MSt3, [Reg]).

%% Inline conversion of a number-typed source: an immediate small integer is
%% untagged and converted in registers; a boxed float (the hot case in float
%% accumulator loops, where the accumulator is reconverted on every
%% iteration) is unboxed inline; only boxed integers / bignums fall back to
%% the C term_conv_to_float.
op_fconv_number_inline(MMod, MSt0, Term, FPRegIndex) ->
    {MSt1, Reg} = MMod:move_to_native_register(MSt0, Term),
    MSt2 = ensure_fpregs(MMod, MSt1),
    MSt3 = MMod:if_else_block(
        MSt2,
        {Reg, '&', ?TERM_IMMED_TAG_MASK, '!=', ?TERM_INTEGER_TAG},
        %% Boxed number: float or integer/bignum, dispatch on the boxed tag.
        fun(BSt0) ->
            {BSt1, PtrReg} = MMod:and_(BSt0, {free, Reg}, ?TERM_PRIMARY_CLEAR_MASK),
            {BSt2, HeaderReg} = MMod:get_array_element(BSt1, PtrReg, 0),
            MMod:if_else_block(
                BSt2,
                {{free, HeaderReg}, '&', ?TERM_BOXED_TAG_MASK, '!=', ?TERM_BOXED_FLOAT},
                %% Boxed integer / bignum: re-tag the pointer and call the C
                %% conversion.
                fun(CSt0) ->
                    CSt1 = MMod:or_(CSt0, PtrReg, ?TERM_PRIMARY_BOXED),
                    {CSt2, ConvReg} = MMod:call_primitive(CSt1, ?PRIM_TERM_CONV_TO_FLOAT, [
                        jit_state, {free, PtrReg}, FPRegIndex
                    ]),
                    MMod:free_native_registers(CSt2, [ConvReg])
                end,
                %% Boxed float: unbox inline (the untag inside is a no-op on
                %% the already-untagged pointer).
                fun(CSt0) ->
                    MMod:float_conv_float(CSt0, {free, PtrReg}, FPRegIndex)
                end
            )
        end,
        %% Immediate small integer: untag and convert inline.
        fun(BSt0) ->
            {BSt1, IntReg} = MMod:shift_right_arith(BSt0, {free, Reg}, 4),
            BSt2 = MMod:float_conv_int(BSt1, IntReg, FPRegIndex),
            MMod:free_native_registers(BSt2, [IntReg])
        end
    ),
    MSt3.

%% Ensure the fp register array is allocated. The ensure_fpregs primitive only
%% does a lazy malloc on the first call, so on FPU backends test jit_state->fr
%% inline and
%% make the C call (with its register spill) only when the array has not been
%% allocated yet; in the steady state (the array already exists) this is just a
%% load + branch. Backends without inline FP support call the primitive
%% directly.
ensure_fpregs(MMod, MSt0) ->
    case MMod:supports_fp(MSt0) of
        true ->
            {MSt1, FpRegsPtr} = MMod:read_fp_regs_ptr(MSt0),
            MMod:if_block(MSt1, {{free, FpRegsPtr}, '==', 0}, fun(BSt0) ->
                {BSt1, EnsureReg} = MMod:call_primitive(BSt0, ?PRIM_ENSURE_FPREGS, [jit_state]),
                MMod:free_native_registers(BSt1, [EnsureReg])
            end);
        false ->
            {MSt1, EnsureReg} = MMod:call_primitive(MSt0, ?PRIM_ENSURE_FPREGS, [jit_state]),
            MMod:free_native_registers(MSt1, [EnsureReg])
    end.

%% Convert a value already known to be a number (no term_is_number guard) using
%% the C term_conv_to_float, which handles small int, boxed int/bignum and float.
op_fconv_number(MMod, MSt0, Term, FPRegIndex) ->
    {MSt1, Reg} = MMod:move_to_native_register(MSt0, Term),
    MSt2 = ensure_fpregs(MMod, MSt1),
    {MSt3, ConvReg} = MMod:call_primitive(MSt2, ?PRIM_TERM_CONV_TO_FLOAT, [
        jit_state, {free, Reg}, FPRegIndex
    ]),
    MMod:free_native_registers(MSt3, [ConvReg]).

%% Generic path with the runtime term_is_number check (raises badarith on a
%% non-number), used when no type information proves the source is a number.
op_fconv_guarded(MMod, MSt0, SrcValue, FPRegIndex) ->
    {MSt1, Reg} = MMod:move_to_native_register(MSt0, SrcValue),
    {MSt2, IsNumber} = MMod:call_primitive(MSt1, ?PRIM_TERM_IS_NUMBER, [Reg]),
    MSt3 = MMod:if_block(MSt2, {'(bool)', {free, IsNumber}, '==', false}, fun(BlockSt) ->
        MMod:call_primitive_last(BlockSt, ?PRIM_RAISE_ERROR, [
            ctx, jit_state, offset, ?BADARITH_ATOM
        ])
    end),
    MSt4 = ensure_fpregs(MMod, MSt3),
    {MSt5, ConvReg} = MMod:call_primitive(MSt4, ?PRIM_TERM_CONV_TO_FLOAT, [
        jit_state, {free, Reg}, FPRegIndex
    ]),
    MMod:free_native_registers(MSt5, [ConvReg]).

emit_pass_float3(Primitive, Rest0, MMod, MSt0, State0) ->
    %% The Erlang compiler always emits fadd/fsub/fmul/fdiv with fail label 0
    %% (beam_validator asserts ?EXCEPTION_LABEL = Fail), and the BEAM loader's
    %% ops.tab rewrites only match the `p` (label-0) form. A non-zero fail
    %% label is therefore unreachable from any loadable BEAM file.
    {0, Rest1} = decode_label(Rest0),
    {{fp_reg, FPRegIndex1}, Rest2} = decode_fp_register(Rest1),
    {{fp_reg, FPRegIndex2}, Rest3} = decode_fp_register(Rest2),
    {{fp_reg, FPRegIndex3}, Rest4} = decode_fp_register(Rest3),
    ?TRACE("OP_F3*~p ~p, ~p, ~p\n", [
        Primitive, {fp_reg, FPRegIndex1}, {fp_reg, FPRegIndex2}, {fp_reg, FPRegIndex3}
    ]),
    %% Backends with a hardware FPU inline the operation and a finiteness check;
    %% the others fall back to the C primitive. Both yield a register that is
    %% false (0) iff the result is non-finite, so badarith handling is shared.
    {MSt1, Reg} =
        case MMod:supports_fp(MSt0) of
            true ->
                MMod:float_op(MSt0, Primitive, FPRegIndex1, FPRegIndex2, FPRegIndex3);
            false ->
                MMod:call_primitive(MSt0, Primitive, [
                    jit_state, FPRegIndex1, FPRegIndex2, FPRegIndex3
                ])
        end,
    MSt2 = MMod:if_block(MSt1, {'(bool)', {free, Reg}, '==', false}, fun(BlockSt) ->
        MMod:call_primitive_last(BlockSt, ?PRIM_RAISE_ERROR, [
            ctx, jit_state, offset, ?BADARITH_ATOM
        ])
    end),
    ?ASSERT_ALL_NATIVE_FREE(MSt2),
    emit_pass(Rest4, MMod, MSt2, State0).

bif_faillabel_test(FailLabel, MMod, MSt0, Result, Dest) ->
    bif_faillabel_test(FailLabel, MMod, MSt0, Result, Dest, offset).

bif_faillabel_test(FailLabel, MMod, MSt0, {free, ResultReg}, {free, Dest}, _SiteOffset) when
    FailLabel > 0
->
    MSt1 = cond_jump_to_label({ResultReg, '==', 0}, FailLabel, MMod, MSt0),
    MSt2 = MMod:move_to_vm_register(MSt1, ResultReg, Dest),
    MMod:free_native_registers(MSt2, [ResultReg, Dest]);
bif_faillabel_test(0, MMod, MSt0, {free, ResultReg}, {free, Dest}, SiteOffset) ->
    MSt1 = handle_error_if({ResultReg, '==', 0}, MMod, MSt0, SiteOffset),
    MSt2 = MMod:move_to_vm_register(MSt1, ResultReg, Dest),
    MMod:free_native_registers(MSt2, [ResultReg, Dest]).

%% The roots of a garbage collection are the first terms of ctx->x, and it is
%% given their number. This array has ?MAX_REG + 1 terms, the last of them being a
%% spare slot, and is followed by fields of the context that are not roots. Hence
%% this invariant, for every primitive that is given a number of roots:
%%
%% - At most ?MAX_REG live registers are counted, see live_roots/1. Those from
%%   ?MAX_REG on are extended registers, which the collector finds by itself.
%% - There is at most one other root. It is parked in the slot that follows the
%%   ones that are counted, see extra_root_reg/1, so that the number of roots is
%%   at most ?MAX_REG + 1.
%% - The spare slot is counted only if a root was just parked in it. Otherwise it
%%   may have a term that no longer exists.
%%
%% The primitives that are given a number of live registers, and that trim the
%% extended ones, count the roots by themselves (TRIM_LIVE_REGS in jit.c).
live_roots(Live) -> min(Live, ?MAX_REG).

extra_root_reg(Live) when Live < ?MAX_REG -> {x_reg, Live};
extra_root_reg(_Live) -> {x_reg, extra}.

%% @doc As memory_ensure_free_with_extra_root/5, trimming the extended registers
%% that are not live first. ?PRIM_MEMORY_ENSURE_FREE_WITH_ROOTS does both when
%% told to, which saves a transition to C.
%%
%% What the primitive trims to is the number of roots, and that is Live + 1 when
%% the extra root was parked after the live registers. Extended registers start
%% at ?MAX_REG, so up to there they are all trimmed either way. Beyond, one too
%% many would be kept, and the two calls remain.
trim_and_ensure_free_with_extra_root(ExtraRoot, Live, Size, MMod, MSt0) when Live < ?MAX_REG ->
    memory_ensure_free_with_extra_root(
        ExtraRoot, Live, Size, ?MEMORY_CAN_SHRINK bor ?MEMORY_TRIM_LIVE_REGS, MMod, MSt0
    );
trim_and_ensure_free_with_extra_root(ExtraRoot, Live, Size, MMod, MSt0) ->
    {MSt1, TrimResultReg} = MMod:call_primitive(MSt0, ?PRIM_TRIM_LIVE_REGS, [ctx, Live]),
    MSt2 = MMod:free_native_registers(MSt1, [TrimResultReg]),
    memory_ensure_free_with_extra_root(ExtraRoot, Live, Size, MMod, MSt2).

memory_ensure_free_with_extra_root(ExtraRoot, Live, Size, MMod, MSt0) ->
    memory_ensure_free_with_extra_root(ExtraRoot, Live, Size, ?MEMORY_CAN_SHRINK, MMod, MSt0).

memory_ensure_free_with_extra_root({x_reg, N} = ExtraRoot, Live, Size, Flags, MMod, MSt0) when
    N < Live
->
    {MSt1, MemoryEnsureFreeReg} = MMod:call_primitive(MSt0, ?PRIM_MEMORY_ENSURE_FREE_WITH_ROOTS, [
        ctx, jit_state, Size, live_roots(Live), Flags
    ]),
    MSt2 = handle_error_if({'(bool)', {free, MemoryEnsureFreeReg}, '==', false}, MMod, MSt1),
    {MSt2, ExtraRoot};
memory_ensure_free_with_extra_root(ExtraRoot, Live, Size, Flags, MMod, MSt0) when
    is_atom(ExtraRoot)
->
    ExtraRootXReg = extra_root_reg(Live),
    MSt1 = MMod:move_to_vm_register(MSt0, ExtraRoot, ExtraRootXReg),
    MSt2 = MMod:free_native_registers(MSt1, [ExtraRoot]),
    {MSt3, MemoryEnsureFreeReg} = MMod:call_primitive(MSt2, ?PRIM_MEMORY_ENSURE_FREE_WITH_ROOTS, [
        ctx, jit_state, Size, live_roots(Live) + 1, Flags
    ]),
    MSt4 = handle_error_if({'(bool)', {free, MemoryEnsureFreeReg}, '==', false}, MMod, MSt3),
    MMod:move_to_native_register(MSt4, ExtraRootXReg);
memory_ensure_free_with_extra_root(ExtraRoot, Live, Size, Flags, MMod, MSt0) when
    is_integer(ExtraRoot)
->
    {MSt1, MemoryEnsureFreeReg} = MMod:call_primitive(MSt0, ?PRIM_MEMORY_ENSURE_FREE_WITH_ROOTS, [
        ctx, jit_state, Size, live_roots(Live), Flags
    ]),
    MSt2 = handle_error_if({'(bool)', {free, MemoryEnsureFreeReg}, '==', false}, MMod, MSt1),
    {MSt2, ExtraRoot};
memory_ensure_free_with_extra_root(ExtraRoot, Live, Size, Flags, MMod, MSt0) when
    is_tuple(ExtraRoot)
->
    ExtraRootXReg = extra_root_reg(Live),
    MSt1 = MMod:move_to_vm_register(MSt0, ExtraRoot, ExtraRootXReg),
    {MSt2, MemoryEnsureFreeReg} = MMod:call_primitive(MSt1, ?PRIM_MEMORY_ENSURE_FREE_WITH_ROOTS, [
        ctx, jit_state, Size, live_roots(Live) + 1, Flags
    ]),
    MSt3 = handle_error_if({'(bool)', {free, MemoryEnsureFreeReg}, '==', false}, MMod, MSt2),
    MSt4 = MMod:move_to_vm_register(MSt3, ExtraRootXReg, ExtraRoot),
    {MSt4, ExtraRoot}.

%% Record the current line at the current offset, so that continuation labels
%% created by function-splitting operations (WASM) have line info.
%% On native backends this is a no-op as the offset is within the existing range.
record_continuation_line(_MMod, _MSt, #state{current_line = undefined} = State) ->
    State;
record_continuation_line(MMod, MSt, #state{current_line = Line, line_offsets = AccLines} = State) ->
    Offset = MMod:offset(MSt),
    State#state{line_offsets = [{Line, Offset} | AccLines]}.

finalize_pass(MMod, MSt0, #state{line_offsets = Lines}) ->
    ?TRACE("SECOND PASS -- ~B lines\n", [length(Lines)]),
    % Emit the outlined tails before the label/line metadata function, so their
    % branches resolve in update_branches. Stubs first: an outlined cold arm
    % ends in the ordinary error test, which registers a deferred raise, so the
    % raises must be taken after the stub bodies have been emitted. A raise body
    % only tail-calls, hence one more stub round is enough to reach the fixpoint.
    MStF0 = flush_deferred_stubs(MMod, MSt0),
    MStF1 = flush_deferred_raises(MMod, MStF0),
    MStF = flush_deferred_stubs(MMod, MStF1),
    % Add extra function that returns labels and line information
    MSt1 = MMod:add_label(MStF, 0),
    SortedLines = lists:keysort(2, Lines),
    MSt2 = MMod:return_labels_and_lines(MSt1, SortedLines),
    MMod:update_branches(MSt2).

decode_literal(<<_Value:5, ?COMPACT_LITERAL:3, _Rest/binary>> = Binary) ->
    decode_value64(Binary);
decode_literal(<<_:4, ?COMPACT_LARGE_LITERAL:4, _Rest/binary>> = Bin) ->
    decode_value64(Bin).

decode_label(<<_Value:5, ?COMPACT_LABEL:3, _Rest/binary>> = Binary) ->
    decode_value64(Binary).

decode_atom(<<_Value:5, ?COMPACT_ATOM:3, _Rest/binary>> = Binary) ->
    decode_value64(Binary).

decode_atom_or_label(<<_Value:5, ?COMPACT_ATOM:3, _Rest/binary>> = Binary, #state{
    atom_resolver = AtomResolver
}) ->
    {AtomIndex, Rest1} = decode_value64(Binary),
    {AtomResolver(AtomIndex), Rest1};
decode_atom_or_label(Binary, _State0) ->
    decode_label(Binary).

decode_nil(<<0:4, ?COMPACT_ATOM:4, Rest/binary>>) ->
    Rest.

-spec decode_value64(binary()) -> {non_neg_integer(), binary()}.
decode_value64(<<Val:4, 0:1, _:3, Rest/binary>>) -> {Val, Rest};
decode_value64(<<Val:3, 1:2, _:3, NextByte, Rest/binary>>) -> {(Val bsl 8) bor NextByte, Rest};
decode_value64(<<Size0:3, 3:2, _:3, Value:(8 * (Size0 + 2)), Rest/binary>>) -> {Value, Rest}.

% @doc Decode a compact term to an integer or to a register tuple, building
% code if it needs to be decoded at runtime.
-spec decode_compact_term(binary(), module(), any(), #state{}) ->
    {
        any(),
        integer()
        | {x_reg, non_neg_integer()}
        | {y_reg, non_neg_integer()}
        | {atom, integer(), atom()}
        | {ptr, any()},
        binary()
    }.
decode_compact_term(<<_:4, ?COMPACT_INTEGER:4, _Rest/binary>> = Bin, _MMod, MSt, _State) ->
    {Value, Rest} = decode_value64(Bin),
    {MSt, term_from_int(Value), Rest};
decode_compact_term(
    <<Val:3, ?COMPACT_LARGE_INTEGER_11BITS:5, NextByte, Rest/binary>>, _MMod, MSt, _State
) ->
    {MSt, term_from_int((Val bsl 8) bor NextByte), Rest};
decode_compact_term(
    <<7:3, ?COMPACT_LARGE_INTEGER_NBITS:5, Rest/binary>>,
    MMod,
    MSt,
    _State
) ->
    {DecodedLen, Rest1} = decode_literal(Rest),
    % 7 actually means 7 + 2, that means an integer that is >= 9 bytes
    IntegerByteLen = DecodedLen + 9,
    <<Value:(IntegerByteLen * 8)/signed-big-integer, Rest2/binary>> = Rest1,
    decode_compact_term_big_integer(Value, MMod, MSt, Rest2);
decode_compact_term(
    <<Size0:3, ?COMPACT_LARGE_INTEGER_NBITS:5, Value:(8 * (Size0 + 2))/signed, Rest/binary>>,
    MMod,
    MSt,
    _State
) ->
    decode_compact_term_integer(Value, MMod, MSt, Rest);
decode_compact_term(<<0:4, ?COMPACT_ATOM:4, Rest/binary>>, _MMod, MSt, _State) ->
    {MSt, ?TERM_NIL, Rest};
decode_compact_term(<<_:4, ?COMPACT_ATOM:4, _Rest/binary>> = Bin, MMod, MSt, State) ->
    {Value, Rest} = decode_value64(Bin),
    decode_compact_term_atom(Value, MMod, MSt, Rest, State);
decode_compact_term(<<_:4, ?COMPACT_LARGE_ATOM:4, _Rest/binary>> = Bin, MMod, MSt, State) ->
    {Value, Rest} = decode_value64(Bin),
    decode_compact_term_atom(Value, MMod, MSt, Rest, State);
decode_compact_term(<<?COMPACT_EXTENDED_LITERAL, Rest0/binary>>, MMod, MSt, _State) ->
    {Value, Rest1} = decode_literal(Rest0),
    decode_compact_term_module_literal(Value, MMod, MSt, Rest1);
decode_compact_term(<<?COMPACT_EXTENDED_TYPED_REGISTER, Rest0/binary>>, MMod, MSt0, _State) ->
    {MSt1, Dest, Rest1} = decode_dest(Rest0, MMod, MSt0),
    {_Type, Rest2} = decode_literal(Rest1),
    {MSt1, Dest, Rest2};
decode_compact_term(<<_Value:5, ?COMPACT_LABEL:3, _Rest/binary>> = Binary, _MMod, MSt0, _State) ->
    {Value, Rest} = decode_label(Binary),
    {MSt0, {label, Value}, Rest};
decode_compact_term(<<_Value:5, ?COMPACT_LITERAL:3, _Rest/binary>> = Binary, _MMod, MSt0, _State) ->
    {Value, Rest} = decode_value64(Binary),
    {MSt0, {literal, Value}, Rest};
decode_compact_term(Other, MMod, MSt, _State) ->
    decode_dest(Other, MMod, MSt).

% Decode compact term with type information awareness
decode_typed_compact_term(<<?COMPACT_EXTENDED_TYPED_REGISTER, Rest0/binary>>, MMod, MSt0, #state{
    type_resolver = TypeResover
}) ->
    {MSt1, Dest, Rest1} = decode_dest(Rest0, MMod, MSt0),
    {TypeIx, Rest2} = decode_literal(Rest1),
    Type = TypeResover(TypeIx),
    {MSt1, {typed, Dest, Type}, Rest2};
decode_typed_compact_term(Other, MMod, MSt, State) ->
    decode_compact_term(Other, MMod, MSt, State).

%% Masks of live x registers for ?PRIM_SCHEDULE_NEXT_CP. A collection takes these
%% registers as roots, so each of them must have been stored. The masks of
%% jit_liveness are not enough for that: when in doubt, they include a register.
%% They are only used to exclude arguments here, as all arguments are written by
%% the caller.
live_args(Count) ->
    ((1 bsl Count) - 1) band ?LIVE_MASK.

%% An argument that is not read from the label on may not have been stored.
live_at_label(Label, Arity, #state{live_masks = Masks}) ->
    maps:get(Label, Masks, ?LIVE_MASK) band live_args(Arity).

live_operand(<<?COMPACT_EXTENDED_TYPED_REGISTER, Rest/binary>>) ->
    live_operand(Rest);
live_operand(<<RegIndex:4, ?COMPACT_XREG:4, _Rest/binary>>) ->
    1 bsl RegIndex;
live_operand(_YRegisterOrLiteral) ->
    0.

%% Decode an operand of an exact comparison. Type information is for registers:
%% an atom that is loaded from the table of the module is in a native register,
%% like any other term, unless it is given its type here.
decode_exact_operand(<<_:4, ?COMPACT_ATOM:4, _/binary>> = Bin, MMod, MSt, State) ->
    decode_atom_operand(Bin, MMod, MSt, State);
decode_exact_operand(<<_:4, ?COMPACT_LARGE_ATOM:4, _/binary>> = Bin, MMod, MSt, State) ->
    decode_atom_operand(Bin, MMod, MSt, State);
decode_exact_operand(Other, MMod, MSt, State) ->
    decode_typed_compact_term(Other, MMod, MSt, State).

decode_atom_operand(Bin, MMod, MSt0, State) ->
    case decode_compact_term(Bin, MMod, MSt0, State) of
        {MSt1, Atom, Rest} when is_integer(Atom) -> {MSt1, Atom, Rest};
        {MSt1, Reg, Rest} -> {MSt1, {typed, Reg, t_atom}, Rest}
    end.

skip_compact_term(<<_:4, ?COMPACT_INTEGER:4, _Rest/binary>> = Bin) ->
    {_Value, Rest} = decode_value64(Bin),
    Rest;
skip_compact_term(<<_Val:3, ?COMPACT_LARGE_INTEGER_11BITS:5, _NextByte, Rest/binary>>) ->
    Rest;
skip_compact_term(<<7:3, ?COMPACT_LARGE_INTEGER_NBITS:5, Rest0/binary>>) ->
    {DecodedLen, Rest1} = decode_literal(Rest0),
    % 7 actually means 7 + 2, that means an integer that is >= 9 bytes
    IntegerByteLen = DecodedLen + 9,
    <<_Value:IntegerByteLen/binary, Rest/binary>> = Rest1,
    Rest;
skip_compact_term(
    <<Size0:3, ?COMPACT_LARGE_INTEGER_NBITS:5, _Value:(8 * (Size0 + 2))/signed, Rest/binary>>
) ->
    Rest;
skip_compact_term(<<0:4, ?COMPACT_ATOM:4, Rest/binary>>) ->
    Rest;
skip_compact_term(<<_:4, ?COMPACT_ATOM:4, _Rest/binary>> = Bin) ->
    {_Value, Rest} = decode_value64(Bin),
    Rest;
skip_compact_term(<<_:4, ?COMPACT_LARGE_ATOM:4, _Rest/binary>> = Bin) ->
    {_Value, Rest} = decode_value64(Bin),
    Rest;
skip_compact_term(<<?COMPACT_EXTENDED_LITERAL, Rest0/binary>>) ->
    {_Value, Rest1} = decode_literal(Rest0),
    Rest1;
skip_compact_term(<<?COMPACT_EXTENDED_TYPED_REGISTER, Rest0/binary>>) ->
    Rest1 = skip_compact_term(Rest0),
    {_TypeIndex, Rest2} = decode_literal(Rest1),
    Rest2;
skip_compact_term(<<_ValueH:5, ?COMPACT_LABEL:3, _Rest/binary>> = Binary) ->
    {_Value, Rest} = decode_label(Binary),
    Rest;
skip_compact_term(<<_ValueH:5, ?COMPACT_LITERAL:3, _Rest/binary>> = Binary) ->
    {_Value, Rest} = decode_value64(Binary),
    Rest;
skip_compact_term(<<_RegIndex:4, ?COMPACT_XREG:4, Rest/binary>>) ->
    Rest;
skip_compact_term(<<_RegIndex:4, ?COMPACT_YREG:4, Rest/binary>>) ->
    Rest;
skip_compact_term(<<_RegIndexH:3, 0:1, ?COMPACT_LARGE_XREG:4, _RegIndexL, Rest/binary>>) ->
    Rest;
skip_compact_term(<<_RegIndexH:3, 0:1, ?COMPACT_LARGE_YREG:4, _RegIndexL, Rest/binary>>) ->
    Rest.

decode_compile_time_literal(<<0:4, ?COMPACT_ATOM:4, Rest/binary>>, _State) ->
    {[], Rest};
decode_compile_time_literal(<<?COMPACT_EXTENDED_LITERAL, Rest0/binary>>, #state{
    literal_resolver = Resolver
}) ->
    {LiteralIndex, Rest1} = decode_literal(Rest0),
    LiteralTerm = Resolver(LiteralIndex),
    {LiteralTerm, Rest1}.

decode_flags_list(L, _MMod, MSt) when is_list(L) ->
    % compile time decoding
    Value = decode_flags_list0(L, 0),
    {MSt, Value};
decode_flags_list(L, MMod, MSt0) ->
    % run-time decoding
    {MSt1, FlagsValue} = MMod:call_primitive(MSt0, ?PRIM_DECODE_FLAGS_LIST, [ctx, jit_state, L]),
    MSt2 = MMod:if_block(MSt1, {FlagsValue, '<', 0}, fun(BlockSt) ->
        MMod:call_primitive_last(BlockSt, ?PRIM_HANDLE_ERROR, [
            ctx, jit_state, offset
        ])
    end),
    {MSt2, FlagsValue}.

decode_flags_list0([], Val) ->
    Val;
decode_flags_list0([little | T], Val) ->
    decode_flags_list0(T, Val bor ?BITSTRING_FLAG_LITTLE_ENDIAN);
decode_flags_list0([signed | T], Val) ->
    decode_flags_list0(T, Val bor ?BITSTRING_FLAG_SIGNED);
decode_flags_list0([native | T], Val) ->
    decode_flags_list0(T, Val bor ?BITSTRING_FLAG_NATIVE_ENDIAN).

decode_compact_term_atom(AtomIndex, MMod, MSt0, Rest, #state{atom_resolver = Resolver}) ->
    Atom = Resolver(AtomIndex),
    case maps:find(Atom, ?DEFAULT_ATOMS) of
        error ->
            {MSt1, Reg} = MMod:get_module_atom_term(MSt0, AtomIndex),
            ?TRACE("(get_atom_term_by_id(~p) => ~p)", [AtomIndex, Reg]),
            {MSt1, Reg, Rest};
        {ok, DefaultAtomIndex} ->
            {MSt0, DefaultAtomIndex, Rest}
    end.

decode_compact_term_module_literal(LiteralIndex, MMod, MSt0, Rest) ->
    {MSt1, Reg} = get_module_literal(MMod, MSt0, LiteralIndex),
    ?TRACE("(module_load_literal(~p) => ~p)", [LiteralIndex, Reg]),
    {MSt1, Reg, Rest}.

%% Load a literal of the module, returning {State, Reg}. A literal is built once
%% per module and only read from then on. A backend exports either
%% get_module_literal/2, that does it all, or get_module_literal_if_loaded/2, that
%% gets 0 for one that is not built yet.
get_module_literal(MMod, MSt0, LiteralIndex) ->
    case erlang:function_exported(MMod, get_module_literal, 2) of
        true ->
            MMod:get_module_literal(MSt0, LiteralIndex);
        false ->
            {MSt1, Reg} = MMod:get_module_literal_if_loaded(MSt0, LiteralIndex),
            MSt2 = MMod:if_block(MSt1, {Reg, '==', 0}, fun(BSt0) ->
                BSt1 = MMod:free_native_registers(BSt0, [Reg]),
                case
                    MMod:call_primitive(BSt1, ?PRIM_MODULE_LOAD_LITERAL, [
                        ctx, jit_state, LiteralIndex
                    ])
                of
                    {BSt2, Reg} ->
                        BSt2;
                    {BSt2, LiteralReg} ->
                        BSt3 = MMod:move_to_native_register(BSt2, LiteralReg, Reg),
                        MMod:free_native_registers(BSt3, [LiteralReg])
                end
            end),
            {MSt2, Reg}
    end.

decode_compact_term_integer(Value, _MMod, MSt, Rest) when
    Value >= (?INT32_MIN bsr 4) andalso Value =< (?INT32_MAX bsr 4)
->
    {MSt, term_from_int(Value), Rest};
decode_compact_term_integer(Value, MMod, MSt0, Rest) when
    Value >= (?INT64_MIN bsr 4) andalso Value =< (?INT64_MAX bsr 4)
->
    case MMod:word_size() of
        4 ->
            {MSt1, Reg} = MMod:call_primitive(
                MSt0, ?PRIM_ALLOC_BOXED_INTEGER_FRAGMENT, [ctx, {avm_int64_t, Value}]
            ),
            ?TRACE("(alloc_boxed_integer_fragment(~p) => ~p)", [Value, Reg]),
            {MSt1, Reg, Rest};
        8 ->
            {MSt0, term_from_int(Value), Rest}
    end;
decode_compact_term_integer(Value, MMod, MSt0, Rest) ->
    {MSt1, Reg} = MMod:call_primitive(
        MSt0, ?PRIM_ALLOC_BOXED_INTEGER_FRAGMENT, [ctx, {avm_int64_t, Value}]
    ),
    ?TRACE("(alloc_boxed_integer_fragment(~p) => ~p)", [Value, Reg]),
    {MSt1, Reg, Rest}.

decode_compact_term_big_integer(Value, MMod, MSt0, Rest) ->
    Sign =
        case Value of
            Pos when Pos >= 0 -> ?TERM_POSITIVE_INTEGER;
            _Neg -> ?TERM_NEGATIVE_INTEGER
        end,
    AbsValue = abs(Value),
    % Len is in intn_digit_t units, not words/term unit
    Len = count_big_int_digits(AbsValue, 0),
    {MSt1, Reg} = MMod:call_primitive(
        MSt0, ?PRIM_ALLOC_BIG_INTEGER_FRAGMENT, [ctx, Len, Sign]
    ),
    {MSt2, Reg} = MMod:and_(MSt1, {free, Reg}, ?TERM_PRIMARY_CLEAR_MASK),
    WordSize = MMod:word_size(),
    % Do not write at Index 0, since it contains boxed header, start from 1 instead
    MSt3 = put_digits(AbsValue, 1, MSt2, Reg, WordSize, MMod),
    MSt4 = MMod:or_(MSt3, Reg, ?TERM_PRIMARY_BOXED),
    {MSt4, Reg, Rest}.

% Assuming 32-bit digits, this code has to be kept in sync when changing intn_digit_t size.
count_big_int_digits(0, Acc) ->
    Acc;
count_big_int_digits(N, Acc) ->
    count_big_int_digits(N bsr 32, Acc + 1).

% put_digits puts 32-bit digits (intn_digit_t) inside a boxed big integer.
%
% Big integers are encoded starting from the least significant digit to the most significant digit.
% Each 32-bit digit is a regular native integer internally encoded with native endianess,
% but since digits order is from least to most significant, it means that we can cast a pair of
% digits to uint64 only on little endian platforms.
%
% After the most significant there might be an additional 0 (as padding) on 64-bit platforms.
%
% Value must be an absolute value, sign is kept in boxed header.
%
% This code has to be kept in sync when changing intn_digit_t size.
put_digits(0, _Index, Mst0, _Reg, _WordSize, _MMod) ->
    Mst0;
put_digits(Value, Index, MSt0, Reg, 4, MMod) ->
    Digit = Value band 16#FFFFFFFF,
    MSt1 = MMod:move_to_array_element(MSt0, Digit, Reg, Index),
    put_digits(Value bsr 32, Index + 1, MSt1, Reg, 4, MMod);
put_digits(Value, Index, MSt0, Reg, 8, MMod) ->
    % Assuming little endian, see above for more info about encoding
    Word = Value band 16#FFFFFFFFFFFFFFFF,
    MSt1 = MMod:move_to_array_element(MSt0, Word, Reg, Index),
    put_digits(Value bsr 64, Index + 1, MSt1, Reg, 8, MMod).

decode_dest(<<RegIndex:4, ?COMPACT_XREG:4, Rest/binary>>, _MMod, MSt) ->
    {MSt, {x_reg, RegIndex}, Rest};
decode_dest(<<RegIndex:4, ?COMPACT_YREG:4, Rest/binary>>, _MMod, MSt) ->
    {MSt, {y_reg, RegIndex}, Rest};
decode_dest(<<RegIndexH:3, 0:1, ?COMPACT_LARGE_XREG:4, RegIndexL, Rest/binary>>, MMod, MSt0) ->
    RegIndex = (RegIndexH bsl 8) bor RegIndexL,
    if
        RegIndex < ?MAX_REG ->
            {MSt0, {x_reg, RegIndex}, Rest};
        true ->
            {MSt1, Reg} = MMod:call_primitive(
                MSt0, ?PRIM_EXTENDED_REGISTER_PTR, [ctx, RegIndex]
            ),
            ?TRACE("(extended_register_ptr(~p) => ~p)", [RegIndex, Reg]),
            {MSt1, {ptr, Reg}, Rest}
    end;
decode_dest(<<RegIndexH:3, 0:1, ?COMPACT_LARGE_YREG:4, RegIndexL, Rest/binary>>, _MMod, MSt) ->
    {MSt, {y_reg, (RegIndexH bsl 8) bor RegIndexL}, Rest}.

%% @doc Store the result of an instruction, DestRest being the instruction from
%% its destination operand on, and free the register it is in.
%%
%% An instruction that trims the extended registers must not decode its
%% destination before: an extended register is decoded to a pointer to a block,
%% that the trim frees when the register is not live yet.
store_result(Result, DestRest, MMod, MSt0) ->
    {MSt1, Dest, Rest} = decode_dest(DestRest, MMod, MSt0),
    MSt2 = MMod:move_to_vm_register(MSt1, Result, Dest),
    {MMod:free_native_registers(MSt2, [Result, Dest]), Rest}.

%% @doc Destination of a gc_bif. It is passed down to where the result is known,
%% which can be inline or after a trim, on several paths. As it would then be too
%% early to decode an extended register (see store_result/4), the result goes
%% through the extra x register and store_gc_bif_result/4 moves it from there.
decode_gc_bif_dest(<<_:3, 0:1, ?COMPACT_LARGE_XREG:4, _/binary>> = DestRest, _MMod, MSt) ->
    {MSt, {x_reg, extra}, skip_dest(DestRest)};
decode_gc_bif_dest(DestRest, MMod, MSt) ->
    decode_dest(DestRest, MMod, MSt).

store_gc_bif_result({x_reg, extra} = Dest, DestRest, MMod, MSt0) ->
    {MSt1, ResultReg} = MMod:move_to_native_register(MSt0, Dest),
    {MSt2, _} = store_result(ResultReg, DestRest, MMod, MSt1),
    MSt2;
store_gc_bif_result(_Dest, _DestRest, _MMod, MSt) ->
    MSt.

decode_fp_register(<<?COMPACT_EXTENDED_FP_REGISTER, Rest0/binary>>) ->
    {FPRegIndex, Rest1} = decode_literal(Rest0),
    {{fp_reg, FPRegIndex}, Rest1}.

read_any_xreg(RegIndex, _MMod, MSt0) when RegIndex < ?MAX_REG ->
    {MSt0, {x_reg, RegIndex}};
read_any_xreg(RegIndex, MMod, MSt0) ->
    {MSt1, Reg} = MMod:call_primitive(
        MSt0, ?PRIM_EXTENDED_REGISTER_PTR, [ctx, RegIndex]
    ),
    ?TRACE("extended_register_ptr(~p) => ~p\n", [RegIndex, Reg]),
    {MSt1, {ptr, Reg}}.

decode_extended_list_header(<<?COMPACT_EXTENDED_LIST, Rest0/binary>>) ->
    decode_literal(Rest0).

decode_allocator_list(MMod, <<?COMPACT_EXTENDED_ALLOCATION_LIST, Rest0/binary>>) ->
    {ListSize, Rest1} = decode_literal(Rest0),
    decode_allocator_list0(MMod, 0, ListSize, Rest1);
decode_allocator_list(_MMod, Bin) ->
    decode_literal(Bin).

decode_allocator_list0(_MMod, Need, 0, Rest) ->
    {Need, Rest};
decode_allocator_list0(MMod, AccNeed, Remaining, Rest0) ->
    {AllocatorTag, Rest1} = decode_literal(Rest0),
    {AllocatorSize, Rest2} = decode_literal(Rest1),
    NeedIncrement =
        case AllocatorTag of
            ?COMPACT_EXTENDED_ALLOCATOR_LIST_TAG_FLOATS ->
                case MMod:word_size() of
                    4 ->
                        AllocatorSize * ?FLOAT_SIZE_32;
                    8 ->
                        AllocatorSize * ?FLOAT_SIZE_64
                end;
            ?COMPACT_EXTENDED_ALLOCATOR_LIST_TAG_FUNS ->
                AllocatorSize * ?BOXED_FUN_SIZE;
            ?COMPACT_EXTENDED_ALLOCATOR_LIST_TAG_RECORDS ->
                %% Fields are counted as words: add header and def
                AllocatorSize * 2;
            _ ->
                AllocatorSize
        end,
    decode_allocator_list0(MMod, AccNeed + NeedIncrement, Remaining - 1, Rest2).

term_from_int(Int) when is_integer(Int) ->
    (Int bsl 4) bor ?TERM_INTEGER_TAG.

term_from_int(Reg, MMod, MSt0) when is_atom(Reg) ->
    MSt1 = MMod:shift_left(MSt0, Reg, 4),
    MSt2 = MMod:or_(MSt1, Reg, ?TERM_INTEGER_TAG),
    {MSt2, Reg}.

%% The base to read the header and the elements, up to MaxIndex, of what may be a
%% record. When the Type chunk proves that Arg is a tuple, there is nothing to test
%% first.
record_base(MMod, MSt0, Arg, true, _Label, MaxIndex) ->
    boxed_base(MMod, MSt0, Arg, MaxIndex);
record_base(MMod, MSt0, Arg, false, Label, MaxIndex) ->
    {MSt1, Op, Own} = test_operand(MMod, MSt0, Arg),
    MSt2 = cond_jump_to_label(
        {Op, '&', ?TERM_PRIMARY_MASK, '!=', ?TERM_PRIMARY_BOXED}, Label, MMod, MSt1
    ),
    boxed_base_after_test(MMod, MSt2, Op, Own, Arg, MaxIndex).

%% Jump to Label unless the boxed term at Base is a tuple of this arity, which is one
%% comparison: see ?TUPLE_HEADER.
jump_unless_tuple_arity(MMod, MSt0, Base, Arity, Label) ->
    {MSt1, HeaderReg} = MMod:get_array_element(MSt0, Base, 0),
    cond_jump_to_label({{free, HeaderReg}, '!=', ?TUPLE_HEADER(Arity)}, Label, MMod, MSt1).

handle_error_if(Cond, MMod, MSt0) ->
    handle_error_if(Cond, MMod, MSt0, offset).

%% SiteOffset is the symbolic `offset' (the current one) or the integer offset
%% of the site this code was outlined from.
handle_error_if(Cond, MMod, MSt0, SiteOffset) ->
    case supports_deferred_raise(MMod) of
        true when SiteOffset =:= offset ->
            cond_raise_outlined(Cond, ?PRIM_HANDLE_ERROR, [], MMod, MSt0);
        true ->
            cond_raise_outlined(Cond, ?PRIM_HANDLE_ERROR, [], MMod, MSt0, SiteOffset);
        false ->
            MMod:if_block(MSt0, Cond, fun(BSt0) ->
                MMod:call_primitive_last(BSt0, ?PRIM_HANDLE_ERROR, [ctx, jit_state, SiteOffset])
            end)
    end.

cond_jump_to_label(Cond, Label, MMod, MSt0) ->
    case erlang:function_exported(MMod, jump_to_label_cond, 3) of
        true ->
            %% Backends with fused conditional jumps emit a single jcc to the
            %% label for the supported condition shapes (and fall back to the
            %% if_block form themselves for the rest).
            MMod:jump_to_label_cond(MSt0, Cond, Label);
        false ->
            MMod:if_block(MSt0, Cond, fun(BSt0) ->
                MMod:jump_to_label(BSt0, Label)
            end)
    end.

%% Largest binary size in bytes, matching TERM_MAX_BINARY_SIZE in term.h: a
%% sub-binary packs its byte offset shifted left by 3, so a larger offset would
%% be truncated.
max_binary_size_in_bytes(MMod) ->
    (1 bsl (MMod:word_size() * 8 - 3)) - 1.

%% Raise system_limit unconditionally, for a size known at compile time to be
%% unrepresentable.
raise_system_limit(MMod, MSt0) ->
    MMod:call_primitive_last(MSt0, ?PRIM_RAISE_ERROR, [
        ctx, jit_state, offset, ?SYSTEM_LIMIT_ATOM
    ]).

%% Accumulate a segment bit size held in a register into the running total,
%% rejecting a total that no longer fits in a machine word.
%%
%% An unsigned addition wraps exactly when the result is below either operand,
%% which is the same test the interpreter performs as
%% `binary_size > SIZE_MAX - segment_bits`. Without it the total would silently
%% wrap, the binary would be allocated too small, and the segments would be
%% written past its end.
accumulate_segment_size(undefined, SizeReg, _MMod, MSt0) ->
    {MSt0, SizeReg};
accumulate_segment_size(AccSizeReg, SizeReg, MMod, MSt0) ->
    MSt1 = MMod:add(MSt0, AccSizeReg, SizeReg),
    MSt2 = MMod:if_block(MSt1, {'(unsigned)', AccSizeReg, '<', SizeReg}, fun(BSt0) ->
        raise_system_limit(MMod, BSt0)
    end),
    {MMod:free_native_registers(MSt2, [SizeReg]), AccSizeReg}.

%% Reserving heap words does not reserve the buffer of a refc binary, which is
%% allocated separately and may still fail.
raise_out_of_memory_if_invalid(Reg, MMod, MSt0) ->
    MMod:if_block(MSt0, {Reg, '==', ?TERM_INVALID_TERM}, fun(BSt0) ->
        MMod:call_primitive_last(BSt0, ?PRIM_RAISE_ERROR, [
            ctx, jit_state, offset, ?OUT_OF_MEMORY_ATOM
        ])
    end).

%% Field width in bits of a legacy bit-syntax segment: a literal size folds at
%% compile time, a register one is scaled in place.
scale_bits(_MMod, MSt0, SizeValue, Unit) when is_integer(SizeValue) ->
    {MSt0, SizeValue * Unit};
scale_bits(MMod, MSt0, SizeReg, Unit) ->
    {MMod:mul(MSt0, SizeReg, Unit), SizeReg}.

%% Size of a legacy binary segment as a term, the shape the copy primitive
%% expects: `all\' passes through, a literal folds at compile time, and anything
%% else is untagged, scaled by the unit and re-tagged.
%% OTP 27 (and 26) only: the checks the emulator's OP_BS_PUT_BINARY makes
%% before copying. The source is a bitstring; `all' takes all of it, which must
%% then be a multiple of Unit bits; an explicit size is non-negative and no
%% larger than the source.
legacy_put_binary_check(Src, ?ALL_ATOM, Unit, Fail, MMod, MSt0) ->
    MSt1 = verify_is_bitstring(Src, Fail, MMod, MSt0),
    case Unit of
        0 ->
            raise_badarg_or_jump_to_fail_label(Fail, MMod, MSt1);
        _ ->
            {MSt2, Reg0} = MMod:copy_to_native_register(MSt1, Src),
            {MSt3, Bits} = term_bit_size({free, Reg0}, MMod, MSt2),
            MSt4 = bs_fail_or_badarg_unless_multiple_of_unit(Bits, Unit, Fail, MMod, MSt3),
            MMod:free_native_registers(MSt4, [Bits])
    end;
legacy_put_binary_check(Src, Size, Unit, Fail, MMod, MSt0) when
    is_integer(Size), Size band 16#F =:= ?TERM_INTEGER_TAG
->
    MSt1 = verify_is_bitstring(Src, Fail, MMod, MSt0),
    case Size bsr 4 of
        N when N < 0 ->
            raise_badarg_or_jump_to_fail_label(Fail, MMod, MSt1);
        N ->
            {MSt2, Reg0} = MMod:copy_to_native_register(MSt1, Src),
            {MSt3, Bits} = term_bit_size({free, Reg0}, MMod, MSt2),
            cond_raise_badarg_or_jump_to_fail_label(
                {{free, Bits}, '<', N * Unit}, Fail, MMod, MSt3
            )
    end;
legacy_put_binary_check(Src, Size, Unit, Fail, MMod, MSt0) ->
    MSt1 = verify_is_bitstring(Src, Fail, MMod, MSt0),
    {MSt2, SizeReg} = term_to_int(Size, Fail, MMod, MSt1),
    MSt3 = cond_raise_badarg_or_jump_to_fail_label({SizeReg, '<', 0}, Fail, MMod, MSt2),
    MSt4 = MMod:mul(MSt3, SizeReg, Unit),
    {MSt5, Reg0} = MMod:copy_to_native_register(MSt4, Src),
    {MSt6, Bits} = term_bit_size({free, Reg0}, MMod, MSt5),
    MSt7 = cond_raise_badarg_or_jump_to_fail_label({{free, Bits}, '<', SizeReg}, Fail, MMod, MSt6),
    MMod:free_native_registers(MSt7, [SizeReg]).

legacy_segment_size_term(_MMod, MSt0, ?ALL_ATOM, _Unit, _Fail) ->
    {MSt0, ?ALL_ATOM};
legacy_segment_size_term(_MMod, MSt0, Size, Unit, _Fail) when
    is_integer(Size), Size band 16#F =:= ?TERM_INTEGER_TAG
->
    {MSt0, term_from_int(Unit * (Size bsr 4))};
legacy_segment_size_term(MMod, MSt0, Size, Unit, Fail) ->
    {MSt1, SizeReg} = term_to_int(Size, Fail, MMod, MSt0),
    MSt2 = MMod:mul(MSt1, SizeReg, Unit),
    {MSt3, SizeReg} = term_from_int(SizeReg, MMod, MSt2),
    {MSt3, {free, SizeReg}}.

%% OTP 27 (and 26) only, see OP_BS_ADD: bs_append and bs_private_append both grow
%% an existing bitstring by Size bits: the source bit size must be a multiple of
%% Unit, the result is the source content followed by Size uninitialised bits,
%% and ctx->bs / ctx->bs_offset are left pointing just past the carried-over
%% content. They differ only in how the storage is obtained -- a fresh binary the
%% source is copied into, or the source's own storage grown in place when it owns
%% whole bytes.
%%
%% bs_append may collect, and the source is then a root that has to survive it.
emit_pass_bs_append(legacy_append, MMod, MSt0, Size, Extra, Unit, Live, Src, Dest, Fail) ->
    {MSt5, SrcBits0, SizeBits} = emit_pass_bs_append_sizes(MMod, MSt0, Size, Unit, Src, Fail),
    %% Heap need: the binary itself plus, unconditionally, room for the
    %% sub-binary a non-byte-aligned total needs -- the total is only known at
    %% run time and PRIM_BS_CREATE_BIN_WRAP allocates nothing when it is aligned.
    MSt6 = MMod:add(MSt5, SrcBits0, SizeBits),
    {MSt7, ByteSize0} = MMod:copy_to_native_register(MSt6, SrcBits0),
    MSt8 = MMod:add(MSt7, ByteSize0, 7),
    {MSt9, ByteSize1} = MMod:shift_right(MSt8, {free, ByteSize0}, 3),
    {MSt10, HeapSize} = term_binary_heap_size({free, ByteSize1}, MMod, MSt9),
    MSt11 = MMod:add(MSt10, HeapSize, ?TERM_BOXED_SUB_BINARY_SIZE + Extra),
    MSt12 = MMod:free_native_registers(MSt11, [SrcBits0]),
    {MSt13, Src1} = memory_ensure_free_with_extra_root(Src, Live, {free, HeapSize}, MMod, MSt12),
    %% A garbage collection may have moved the source, so everything is
    %% recomputed from the (reloaded) source term.
    {MSt14, TotalBits} = term_bit_size(Src1, MMod, MSt13),
    MSt15 = MMod:add(MSt14, TotalBits, SizeBits),
    MSt16 = free_if_reg_registers(MMod, MSt15, SizeBits),
    {MSt17, ByteSize} = MMod:copy_to_native_register(MSt16, TotalBits),
    MSt18 = MMod:add(MSt17, ByteSize, 7),
    {MSt19, ByteSize2} = MMod:shift_right(MSt18, {free, ByteSize}, 3),
    {MSt20, CreatedBin} = MMod:call_primitive(MSt19, ?PRIM_TERM_CREATE_EMPTY_BINARY, [
        ctx, {free, ByteSize2}
    ]),
    MSt21 = raise_out_of_memory_if_invalid(CreatedBin, MMod, MSt20),
    {MSt22, CopiedBits} = MMod:call_primitive(MSt21, ?PRIM_BITSTRING_COPY_BINARY, [
        CreatedBin, 0, Src1, ?ALL_ATOM
    ]),
    MSt23 = MMod:set_bs(MSt22, CreatedBin),
    MSt24 = MMod:set_bs_offset(MSt23, CopiedBits),
    MSt25 = MMod:free_native_registers(MSt24, [CopiedBits]),
    {MSt26, Result} = MMod:call_primitive(MSt25, ?PRIM_BS_CREATE_BIN_WRAP, [
        ctx, {free, CreatedBin}, {free, TotalBits}
    ]),
    MSt27 = MMod:move_to_vm_register(MSt26, Result, Dest),
    MMod:free_native_registers(MSt27, [Result, Dest]);
%% bs_private_append has no live registers operand and never collects: the
%% primitive finds the room it needs, and sets ctx->bs and ctx->bs_offset.
emit_pass_bs_append(private_append, MMod, MSt0, Size, _Extra, Unit, _Live, Src, Dest, Fail) ->
    {MSt1, TotalBits, SizeBits} = emit_pass_bs_append_sizes(MMod, MSt0, Size, Unit, Src, Fail),
    MSt2 = MMod:add(MSt1, TotalBits, SizeBits),
    MSt3 = free_if_reg_registers(MMod, MSt2, SizeBits),
    {MSt4, Result} = MMod:call_primitive(MSt3, ?PRIM_BS_PRIVATE_APPEND, [
        ctx, {free, Src}, {free, TotalBits}
    ]),
    MSt5 = raise_out_of_memory_if_invalid(Result, MMod, MSt4),
    MSt6 = MMod:move_to_vm_register(MSt5, Result, Dest),
    MMod:free_native_registers(MSt6, [Result, Dest]).

%% Check the operands of bs_append and bs_private_append. Returns the size of the
%% source in bits, in a native register, and Size, that can be an integer.
emit_pass_bs_append_sizes(MMod, MSt0, Size, Unit, Src, Fail) ->
    MSt1 = verify_is_bitstring(Src, Fail, MMod, MSt0),
    {MSt2, SizeBits} = term_to_int(Size, Fail, MMod, MSt1),
    MSt3 =
        if
            %% A negative size, or a unit the source cannot be a multiple of,
            %% is rejected outright.
            (is_integer(SizeBits) andalso SizeBits < 0) orelse Unit =:= 0 ->
                raise_badarg_or_jump_to_fail_label(Fail, MMod, MSt2);
            is_integer(SizeBits) ->
                MSt2;
            true ->
                cond_raise_badarg_or_jump_to_fail_label({SizeBits, '<', 0}, Fail, MMod, MSt2)
        end,
    {MSt4, SrcBits} = term_bit_size(Src, MMod, MSt3),
    MSt5 =
        case Unit of
            0 -> MSt4;
            _ -> bs_fail_or_badarg_unless_multiple_of_unit(SrcBits, Unit, Fail, MMod, MSt4)
        end,
    {MSt5, SrcBits, SizeBits}.

%% Free a value that may be either a native register or a compile-time constant.
free_if_reg_registers(_MMod, MSt0, Value) when is_integer(Value) -> MSt0;
free_if_reg_registers(MMod, MSt0, Reg) -> MMod:free_native_registers(MSt0, [Reg]).

%% Unconditional badarg, or a jump to the opcode's fail label when it has one.
raise_badarg_or_jump_to_fail_label(0, MMod, MSt0) ->
    MMod:call_primitive_last(MSt0, ?PRIM_RAISE_ERROR, [ctx, jit_state, offset, ?BADARG_ATOM]);
raise_badarg_or_jump_to_fail_label(Fail, MMod, MSt0) ->
    MMod:jump_to_label(MSt0, Fail).

%% Size operand of a legacy float segment: `nil\' means the default 64 bits, see
%% OP_BS_PUT_FLOAT in the emulator.
float_segment_size(?TERM_NIL, _Fail, _MMod, MSt0) ->
    {MSt0, 64};
float_segment_size(Size, Fail, MMod, MSt0) ->
    term_to_int(Size, Fail, MMod, MSt0).

%% Advance ctx->bs_offset by a segment width in bits, after the segment has been
%% written. The offset is re-read rather than kept live across the insert call:
%% the register-poor backends cannot shuffle one more argument.
advance_bs_offset(MMod, MSt0, Bits) ->
    {MSt1, OffsetReg} = MMod:get_bs_offset(MSt0),
    MSt2 = MMod:add(MSt1, OffsetReg, Bits),
    MSt3 = MMod:set_bs_offset(MSt2, OffsetReg),
    MMod:free_native_registers(MSt3, [OffsetReg, Bits]).

%% bs_utf8_size / bs_utf16_size: encoded size in bytes of a code point, as a
%% small integer in the destination register.
emit_pass_bs_utf_size(Primitive, Rest0, MMod, MSt0, State0) ->
    ?ASSERT_ALL_NATIVE_FREE(MSt0),
    {Fail, Rest1} = decode_label(Rest0),
    {MSt1, Src, Rest2} = decode_typed_compact_term(Rest1, MMod, MSt0, State0),
    {MSt2, Dest, Rest3} = decode_dest(Rest2, MMod, MSt1),
    ?TRACE("OP_BS_UTF_SIZE ~p,~p,~p\n", [Fail, Src, Dest]),
    {MSt3, SrcValue} = term_to_int(Src, Fail, MMod, MSt2),
    {MSt4, SizeReg} = MMod:call_primitive(MSt3, Primitive, [free_if_reg(SrcValue)]),
    MSt5 = cond_raise_badarg_or_jump_to_fail_label({SizeReg, '==', 0}, Fail, MMod, MSt4),
    {MSt6, SizeReg} = term_from_int(SizeReg, MMod, MSt5),
    MSt7 = MMod:move_to_vm_register(MSt6, SizeReg, Dest),
    MSt8 = MMod:free_native_registers(MSt7, [SizeReg, Dest]),
    ?ASSERT_ALL_NATIVE_FREE(MSt8),
    emit_pass(Rest3, MMod, MSt8, State0).

%% Mark a primitive argument as consumed only when it is a register.
free_if_reg(Value) when is_integer(Value) -> Value;
free_if_reg(Reg) -> {free, Reg}.

%% OTP 27 (and 26) only, see OP_BS_ADD: allocate the binary the legacy bs_put_*
%% opcodes fill in place. Mirrors the emulator's OP_BS_INIT_BITS: whole bytes in
%% a binary recorded in ctx->bs (with a zero bit offset), and a sub-binary
%% carrying the trailing bits handed to the destination register.
emit_pass_bs_init_bits(MMod, MSt0, TotalBits, Words, Live, Dest) when is_integer(TotalBits) ->
    ByteSize = (TotalBits + 7) div 8,
    Trailing = TotalBits rem 8,
    Extra =
        case Trailing of
            0 -> 0;
            _ -> ?TERM_BOXED_SUB_BINARY_SIZE
        end,
    HeapSize = Words + term_binary_heap_size(ByteSize, MMod) + Extra,
    {MSt1, MemoryEnsureFreeReg} = MMod:call_primitive(
        MSt0, ?PRIM_MEMORY_ENSURE_FREE_WITH_ROOTS, [
            ctx, jit_state, HeapSize, live_roots(Live), ?MEMORY_CAN_SHRINK
        ]
    ),
    MSt2 = handle_error_if({'(bool)', {free, MemoryEnsureFreeReg}, '==', false}, MMod, MSt1),
    {MSt3, CreatedBin} = MMod:call_primitive(MSt2, ?PRIM_TERM_CREATE_EMPTY_BINARY, [ctx, ByteSize]),
    MSt4 = raise_out_of_memory_if_invalid(CreatedBin, MMod, MSt3),
    MSt5 = MMod:set_bs(MSt4, CreatedBin),
    {MSt6, Result} =
        case Trailing of
            0 ->
                {MSt5, CreatedBin};
            _ ->
                MMod:call_primitive(MSt5, ?PRIM_BS_CREATE_BIN_WRAP, [
                    ctx, {free, CreatedBin}, TotalBits
                ])
        end,
    MSt7 = MMod:move_to_vm_register(MSt6, Result, Dest),
    MMod:free_native_registers(MSt7, [Result, Dest]);
emit_pass_bs_init_bits(MMod, MSt0, TotalBitsReg, Words, Live, Dest) ->
    %% Dynamic size: round up to whole bytes for the allocation, and reserve the
    %% sub-binary unconditionally -- the trailing bit count is only known at run
    %% time, and PRIM_BS_CREATE_BIN_WRAP returns the binary itself when the total
    %% is byte aligned.
    {MSt1, BitsCopy} = MMod:copy_to_native_register(MSt0, TotalBitsReg),
    MSt2 = MMod:add(MSt1, BitsCopy, 7),
    {MSt3, ByteSizeReg} = MMod:shift_right(MSt2, {free, BitsCopy}, 3),
    {MSt4, ByteSizeCopy} = MMod:copy_to_native_register(MSt3, ByteSizeReg),
    {MSt5, HeapSizeReg} = term_binary_heap_size({free, ByteSizeCopy}, MMod, MSt4),
    MSt6 = MMod:add(MSt5, HeapSizeReg, Words + ?TERM_BOXED_SUB_BINARY_SIZE),
    {MSt7, MemoryEnsureFreeReg} = MMod:call_primitive(
        MSt6, ?PRIM_MEMORY_ENSURE_FREE_WITH_ROOTS, [
            ctx, jit_state, {free, HeapSizeReg}, live_roots(Live), ?MEMORY_CAN_SHRINK
        ]
    ),
    MSt8 = handle_error_if({'(bool)', {free, MemoryEnsureFreeReg}, '==', false}, MMod, MSt7),
    {MSt9, CreatedBin} = MMod:call_primitive(MSt8, ?PRIM_TERM_CREATE_EMPTY_BINARY, [
        ctx, {free, ByteSizeReg}
    ]),
    MSt10 = raise_out_of_memory_if_invalid(CreatedBin, MMod, MSt9),
    MSt11 = MMod:set_bs(MSt10, CreatedBin),
    {MSt12, Result} = MMod:call_primitive(MSt11, ?PRIM_BS_CREATE_BIN_WRAP, [
        ctx, {free, CreatedBin}, {free, TotalBitsReg}
    ]),
    MSt13 = MMod:move_to_vm_register(MSt12, Result, Dest),
    MMod:free_native_registers(MSt13, [Result, Dest]).

term_binary_heap_size(Size, MMod) when is_integer(Size) ->
    case MMod:word_size() of
        4 when Size < ?REFC_BINARY_MIN_32 ->
            ((Size + 3) bsr 2) + 1 + ?BINARY_HEADER_SIZE;
        8 when Size < ?REFC_BINARY_MIN_64 ->
            ((Size + 7) bsr 3) + 1 + ?BINARY_HEADER_SIZE;
        _ ->
            ?TERM_BOXED_REFC_BINARY_SIZE
    end.

term_binary_heap_size({free, Immediate}, MMod, MSt0) when is_integer(Immediate) ->
    {MSt0, term_binary_heap_size(Immediate, MMod)};
term_binary_heap_size({free, Reg}, MMod, MSt0) ->
    MSt1 =
        case MMod:word_size() of
            4 ->
                MMod:if_else_block(
                    MSt0,
                    {Reg, '<', ?REFC_BINARY_MIN_32},
                    fun(BSt0) ->
                        BSt1 = MMod:add(BSt0, Reg, 3),
                        {BSt2, Reg} = MMod:shift_right(BSt1, {free, Reg}, 2),
                        MMod:add(BSt2, Reg, 1 + ?BINARY_HEADER_SIZE)
                    end,
                    fun(BSt0) ->
                        % pretty sure  + ?BINARY_HEADER_SIZE is too much, same issue in opcodeswitch
                        MMod:move_to_native_register(
                            BSt0, ?TERM_BOXED_REFC_BINARY_SIZE + ?BINARY_HEADER_SIZE, Reg
                        )
                    end
                );
            8 ->
                MMod:if_else_block(
                    MSt0,
                    {Reg, '<', ?REFC_BINARY_MIN_64},
                    fun(BSt0) ->
                        BSt1 = MMod:add(BSt0, Reg, 7),
                        {BSt2, Reg} = MMod:shift_right(BSt1, {free, Reg}, 3),
                        MMod:add(BSt2, Reg, 1 + ?BINARY_HEADER_SIZE)
                    end,
                    fun(BSt0) ->
                        MMod:move_to_native_register(
                            BSt0, ?TERM_BOXED_REFC_BINARY_SIZE + ?BINARY_HEADER_SIZE, Reg
                        )
                    end
                )
        end,
    {MSt1, Reg}.

%% Total bit size = binary_size * 8 + sub-binary trailing bit count.
%% {free, BinReg} takes a tagged boxed term and consumes it; {ptr, PtrReg}
%% takes an already-tag-cleared pointer and leaves it allocated for the caller;
%% any other source is copied first and left untouched.
term_bit_size({free, BinReg}, MMod, MSt0) ->
    {MSt1, PtrReg} = MMod:and_(MSt0, {free, BinReg}, ?TERM_PRIMARY_CLEAR_MASK),
    {MSt2, BitsReg} = term_bit_size({ptr, PtrReg}, MMod, MSt1),
    MSt3 = MMod:free_native_registers(MSt2, [PtrReg]),
    {MSt3, BitsReg};
term_bit_size({ptr, PtrReg}, MMod, MSt0) ->
    {MSt1, BitsReg} = MMod:get_array_element(MSt0, PtrReg, 1),
    MSt2 = MMod:shift_left(MSt1, BitsReg, 3),
    {MSt3, TagReg} = MMod:get_array_element(MSt2, PtrReg, 0),
    {MSt4, TagReg} = MMod:and_(MSt3, {free, TagReg}, ?TERM_BOXED_TAG_MASK),
    MSt5 = MMod:if_block(MSt4, {{free, TagReg}, '==', ?TERM_BOXED_SUB_BINARY}, fun(BSt0) ->
        {BSt1, TrailReg} = MMod:get_array_element(BSt0, PtrReg, 2),
        {BSt2, TrailReg} = MMod:and_(BSt1, {free, TrailReg}, 16#7),
        BSt3 = MMod:add(BSt2, BitsReg, TrailReg),
        MMod:free_native_registers(BSt3, [TrailReg])
    end),
    {MSt5, BitsReg};
term_bit_size(Src, MMod, MSt0) ->
    {MSt1, SrcReg} = MMod:copy_to_native_register(MSt0, Src),
    term_bit_size({free, SrcReg}, MMod, MSt1).

bs_fail_or_badarg_unless_multiple_of_unit(_BitsReg, 1, _Fail, _MMod, MSt0) ->
    MSt0;
bs_fail_or_badarg_unless_multiple_of_unit(BitsReg, Unit, Fail, MMod, MSt0) when
    Unit band (Unit - 1) =:= 0
->
    cond_raise_badarg_or_jump_to_fail_label(
        {BitsReg, '&', Unit - 1, '!=', 0}, Fail, MMod, MSt0
    );
bs_fail_or_badarg_unless_multiple_of_unit(BitsReg, Unit, Fail, MMod, MSt0) ->
    {MSt1, ResultReg} = MMod:call_primitive(MSt0, ?PRIM_BITSTRING_IS_MULTIPLE_OF, [
        BitsReg, Unit
    ]),
    cond_raise_badarg_or_jump_to_fail_label(
        {'(bool)', {free, ResultReg}, '==', false}, Fail, MMod, MSt1
    ).

%% @doc Get the stream module
%% @return The stream module for jit on this platform
-spec stream_module() -> module().
stream_module() ->
    erlang:nif_error(undefined).

%% @doc Return a new stream for this platform
%% @param MaxSize estimation of the maximum size of the stream
%% @param ConstantsCounts numbers of constants of the module, see jit_constants
%% @return A tuple with the stream module and the stream resource for this platform
-spec stream(MaxSize :: pos_integer(), ConstantsCounts :: jit_constants:counts()) ->
    {module(), stream()}.
stream(MaxSize, ConstantsCounts) ->
    case ?MODULE:stream_module() of
        jit_stream_mmap ->
            % Some architectures have the constants just before the code
            BackendModule = ?MODULE:backend_module(),
            ConstantsSize = jit_constants:size_before_code(
                ConstantsCounts, BackendModule:word_size()
            ),
            {jit_stream_mmap, jit_stream_mmap:new(MaxSize, ConstantsSize)};
        StreamModule ->
            {StreamModule, StreamModule:new(MaxSize)}
    end.

%% @doc Get the backend module
%% @return The backend module for jit on this platform
-spec backend_module() -> module().
backend_module() ->
    erlang:nif_error(undefined).

%% @doc Get the JIT variant suitable for runtime compilation
%% @return The JIT variant for this platform and float precision
-spec variant() -> non_neg_integer().
variant() ->
    erlang:nif_error(undefined).

%% @doc Instantiate backend for this platform
%% @return A tuple with the backend module and the backend state for this platform
-spec backend(module(), stream(), jit_constants:counts()) -> {module(), term()}.
backend(StreamModule, Stream, ConstantsCounts) ->
    BackendModule = ?MODULE:backend_module(),
    Variant = ?MODULE:variant(),
    BackendState0 = BackendModule:new(Variant, StreamModule, Stream),
    BackendState = BackendModule:set_constants_counts(BackendState0, ConstantsCounts),
    {BackendModule, BackendState}.
