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

-module(jit_tests).

-ifdef(TEST).
-include_lib("eunit/include/eunit.hrl").
-endif.

-include("jit/include/jit.hrl").
-include("jit/src/term.hrl").
-include("jit/src/default_atoms.hrl").
-include("jit/src/opcodes.hrl").
-include("jit/src/primitives.hrl").
-include("jit_tests_common.hrl").

%% Called with the name of the module, for the compiler not to know the result
-export([opaque/1]).

-define(CODE_CHUNK_0,
    <<0, 0, 0, 16, 0, 0, 0, 0, 0, 0, 0, 177, 0, 0, 0, 7, 0, 0, 0, 3, 1, 16, 153, 16, 2, 18, 34, 0,
        1, 32, 64, 50, 3, 19, 1, 48, 153, 0, 2, 18, 66, 0, 1, 64, 64, 18, 3, 78, 16, 0, 1, 80, 153,
        0, 2, 18, 66, 16, 1, 96, 64, 3, 19, 64, 18, 3, 78, 32, 16, 3>>
).

% Code chunk with typed register from test_term_to_int.erl
% Contains bs_get_binary2 opcode with typed register that uses term_to_int optimization
-define(CODE_CHUNK_1,
    <<0, 0, 0, 16, 0, 0, 0, 0, 0, 0, 0, 182, 0, 0, 0, 4, 0, 0, 0, 1, 1, 16, 153, 16, 2, 18, 34, 32,
        1, 32, 45, 21, 19, 166, 53, 3, 32, 35, 117, 53, 87, 35, 16, 48, 87, 19, 32, 16, 0, 19, 182,
        53, 35, 23, 32, 50, 0, 64, 19, 3, 19, 1, 48, 153, 32, 72, 3, 3>>
).
-define(ATU8_CHUNK_1,
    <<255, 255, 255, 253, 8, 16, 116, 101, 115, 116, 95, 116, 101, 114, 109, 95, 116, 111, 95, 105,
        110, 116, 144, 101, 120, 116, 114, 97, 99, 116, 95, 105, 224, 101, 110, 115, 117, 114, 101,
        95, 101, 120, 97, 99, 116, 108, 121>>
).
-define(TYPE_CHUNK_1,
    <<0, 0, 0, 3, 0, 0, 0, 3, 15, 255, 0, 2, 0, 32>>
).

% Code chunk with typed register from test_call_simple.erl
% Contains call_fun2 opcode with typed register that uses verify_is_function optimization
-define(CODE_CHUNK_2,
    <<0, 0, 0, 16, 0, 0, 0, 0, 0, 0, 0, 178, 0, 0, 0, 3, 0, 0, 0, 1, 1, 16, 153, 16, 2, 18, 34, 32,
        1, 32, 77, 21, 19, 12, 0, 32, 153, 32, 178, 50, 16, 87, 19, 16, 18, 0, 19, 3>>
).
-define(ATU8_CHUNK_2,
    <<255, 255, 255, 253, 8, 16, 116, 101, 115, 116, 95, 99, 97, 108, 108, 95, 115, 105, 109, 112,
        108, 101, 144, 116, 101, 115, 116, 95, 99, 97, 108, 108, 96, 117, 110, 115, 97, 102, 101>>
).
-define(TYPE_CHUNK_2,
    <<0, 0, 0, 3, 0, 0, 0, 2, 15, 255, 0, 16>>
).

% Code chunk from bool_min2.erl - tests tail-call cache optimization
% This module has multiple return opcodes which trigger the tail-call cache:
% - The first return creates a cached implementation
% - Subsequent returns use jump_to_offset to jump back to the cached code
-define(CODE_CHUNK_3,
    <<16#00, 16#00, 16#00, 16#10, 16#00, 16#00, 16#00, 16#00, 16#00, 16#00, 16#00, 16#B2, 16#00,
        16#00, 16#00, 16#09, 16#00, 16#00, 16#00, 16#03, 16#01, 16#10, 16#99, 16#10, 16#02, 16#12,
        16#22, 16#00, 16#01, 16#20, 16#0C, 16#10, 16#00, 16#AC, 16#17, 16#10, 16#04, 16#40, 16#32,
        16#23, 16#40, 16#32, 16#33, 16#40, 16#32, 16#13, 16#40, 16#42, 16#43, 16#40, 16#32, 16#03,
        16#99, 16#20, 16#04, 16#50, 16#45, 16#04, 16#10, 16#65, 16#40, 16#03, 16#04, 16#40, 16#42,
        16#23, 16#40, 16#42, 16#33, 16#40, 16#32, 16#13, 16#40, 16#42, 16#43, 16#40, 16#42, 16#03,
        16#99, 16#30, 16#04, 16#50, 16#45, 16#04, 16#10, 16#65, 16#99, 16#20, 16#7D, 16#05, 16#10,
        16#00, 16#57, 16#04, 16#10, 16#57, 16#03, 16#10, 16#03, 16#12, 16#10, 16#13, 16#01, 16#30,
        16#99, 16#40, 16#02, 16#12, 16#72, 16#50, 16#01, 16#40, 16#99, 16#50, 16#0B, 16#05, 16#10,
        16#03, 16#13, 16#03, 16#0B, 16#05, 16#10, 16#23, 16#33, 16#13, 16#0B, 16#05, 16#20, 16#57,
        16#03, 16#20, 16#57, 16#13, 16#20, 16#03, 16#0A, 16#05, 16#30, 16#43, 16#13, 16#0B, 16#05,
        16#20, 16#57, 16#03, 16#20, 16#57, 16#13, 16#20, 16#03, 16#13, 16#01, 16#50, 16#99, 16#60,
        16#02, 16#12, 16#B2, 16#10, 16#01, 16#60, 16#3B, 16#03, 16#55, 16#17, 16#40, 16#32, 16#85,
        16#42, 16#75, 16#01, 16#70, 16#40, 16#11, 16#03, 16#13, 16#01, 16#80, 16#40, 16#01, 16#03,
        16#13, 16#03>>
).
-define(ATU8_CHUNK_3,
    <<16#FF, 16#FF, 16#FF, 16#F5, 16#90, 16#62, 16#6F, 16#6F, 16#6C, 16#5F, 16#6D, 16#69, 16#6E,
        16#32, 16#50, 16#73, 16#74, 16#61, 16#72, 16#74, 16#50, 16#66, 16#61, 16#6C, 16#73, 16#65,
        16#40, 16#74, 16#72, 16#75, 16#65, 16#60, 16#65, 16#72, 16#6C, 16#61, 16#6E, 16#67, 16#10,
        16#2B, 16#10, 16#66, 16#30, 16#61, 16#6E, 16#64, 16#20, 16#6F, 16#72, 16#30, 16#6E, 16#6F,
        16#74, 16#B0, 16#6F, 16#6E, 16#65, 16#5F, 16#69, 16#66, 16#5F, 16#74, 16#72, 16#75, 16#65>>
).
-define(TYPE_CHUNK_3,
    <<16#00, 16#00, 16#00, 16#03, 16#00, 16#00, 16#00, 16#03, 16#0F, 16#FF, 16#30, 16#20, 16#00,
        16#00, 16#00, 16#00, 16#00, 16#00, 16#00, 16#00, 16#00, 16#00, 16#00, 16#00, 16#00, 16#00,
        16#00, 16#01, 16#00, 16#01>>
).
-define(LINE_CHUNK_3,
    <<16#00, 16#00, 16#00, 16#00, 16#00, 16#00, 16#00, 16#00, 16#00, 16#00, 16#00, 16#07, 16#00,
        16#00, 16#00, 16#06, 16#00, 16#00, 16#00, 16#00, 16#41, 16#51, 16#61, 16#81, 16#91, 16#B1>>
).

% Code + atom chunks from test_eq_exact_atom.erl:
%   both(A, B) when is_atom(A), is_atom(B) ->
%       if A =:= B -> same; true -> different end.
% The is_eq_exact operands are typed registers annotated t_atom, exercising the
% immediate-typed exact-equality optimization (single native word compare).
-define(CODE_CHUNK_EQ_EXACT_ATOM,
    <<0, 0, 0, 16, 0, 0, 0, 0, 0, 0, 0, 178, 0, 0, 0, 8, 0, 0, 0, 3, 1, 16, 153, 16, 2, 18, 34, 32,
        1, 32, 48, 21, 3, 48, 21, 19, 43, 53, 87, 3, 16, 87, 19, 16, 64, 50, 3, 19, 1, 48, 64, 66,
        3, 19, 1, 64, 153, 0, 2, 18, 82, 0, 1, 80, 64, 18, 3, 78, 16, 0, 1, 96, 153, 0, 2, 18, 82,
        16, 1, 112, 64, 3, 19, 64, 18, 3, 78, 32, 16, 3>>
).
-define(ATU8_CHUNK_EQ_EXACT_ATOM,
    <<0, 0, 0, 7, 18, 116, 101, 115, 116, 95, 101, 113, 95, 101, 120, 97, 99, 116, 95, 97, 116, 111,
        109, 4, 98, 111, 116, 104, 4, 115, 97, 109, 101, 9, 100, 105, 102, 102, 101, 114, 101, 110,
        116, 11, 109, 111, 100, 117, 108, 101, 95, 105, 110, 102, 111, 6, 101, 114, 108, 97, 110,
        103, 15, 103, 101, 116, 95, 109, 111, 100, 117, 108, 101, 95, 105, 110, 102, 111>>
).
% Synthetic v4 Type chunk: two entries, both BEAM_TYPE_ATOM (0x0001) -> t_atom,
% so whichever type index the typed operands reference resolves to t_atom.
-define(TYPE_CHUNK_ALL_ATOM,
    <<4:32, 2:32, 16#00, 16#01, 16#00, 16#01>>
).

% Code + atom + import chunks from test_map_size.erl:
%   sz(M) when is_map(M) -> map_size(M).
% The map_size gc_bif operand is a typed register annotated t_map, exercising
% the inline map_size optimization.
-define(CODE_CHUNK_MAP_SIZE,
    <<0, 0, 0, 16, 0, 0, 0, 0, 0, 0, 0, 181, 0, 0, 0, 7, 0, 0, 0, 3, 1, 16, 153, 16, 2, 18, 34, 16,
        1, 32, 156, 21, 3, 124, 5, 16, 0, 87, 3, 16, 3, 19, 1, 48, 153, 0, 2, 18, 82, 0, 1, 64, 64,
        18, 3, 78, 16, 16, 1, 80, 153, 0, 2, 18, 82, 16, 1, 96, 64, 3, 19, 64, 18, 3, 78, 32, 32,
        3>>
).
-define(ATU8_CHUNK_MAP_SIZE,
    <<255, 255, 255, 250, 208, 116, 101, 115, 116, 95, 109, 97, 112, 95, 115, 105, 122, 101, 32,
        115, 122, 96, 101, 114, 108, 97, 110, 103, 128, 109, 97, 112, 95, 115, 105, 122, 101, 176,
        109, 111, 100, 117, 108, 101, 95, 105, 110, 102, 111, 240, 103, 101, 116, 95, 109, 111, 100,
        117, 108, 101, 95, 105, 110, 102, 111>>
).
-define(IMPT_CHUNK_MAP_SIZE,
    <<0, 0, 0, 3, 0, 0, 0, 3, 0, 0, 0, 4, 0, 0, 0, 1, 0, 0, 0, 3, 0, 0, 0, 6, 0, 0, 0, 1, 0, 0, 0,
        3, 0, 0, 0, 6, 0, 0, 0, 2>>
).
% Real v4 Type chunk from that module: index 1 = BEAM_TYPE_MAP (0x0040) -> t_map.
-define(TYPE_CHUNK_MAP,
    <<0, 0, 0, 4, 0, 0, 0, 2, 16#1F, 16#FF, 16#00, 16#40>>
).

% Code + atom + import chunks from test_bif_eq.erl:
%   f(X, Y) when is_atom(X) -> X =:= Y.
%   g(X, Y) when is_atom(X) -> X =/= Y.
% Both comparisons are value-context bif2 calls whose first operand is a typed
% register annotated {t_atom, any}, exercising the immediate-typed inline.
-define(CODE_CHUNK_BIF_EQ,
    <<0, 0, 0, 16, 0, 0, 0, 0, 0, 0, 0, 181, 0, 0, 0, 9, 0, 0, 0, 4, 1, 16, 153, 16, 2, 18, 34, 32,
        1, 32, 48, 21, 3, 11, 5, 0, 87, 3, 16, 19, 3, 19, 1, 48, 153, 32, 2, 18, 82, 32, 1, 64, 48,
        53, 3, 11, 5, 16, 87, 3, 16, 19, 3, 19, 1, 80, 153, 0, 2, 18, 114, 0, 1, 96, 64, 18, 3, 78,
        16, 32, 1, 112, 153, 0, 2, 18, 114, 16, 1, 128, 64, 3, 19, 64, 18, 3, 78, 32, 48, 3>>
).
-define(ATU8_CHUNK_BIF_EQ,
    <<255, 255, 255, 248, 176, 116, 101, 115, 116, 95, 98, 105, 102, 95, 101, 113, 16, 102, 96, 101,
        114, 108, 97, 110, 103, 48, 61, 58, 61, 16, 103, 48, 61, 47, 61, 176, 109, 111, 100, 117,
        108, 101, 95, 105, 110, 102, 111, 240, 103, 101, 116, 95, 109, 111, 100, 117, 108, 101, 95,
        105, 110, 102, 111>>
).
-define(IMPT_CHUNK_BIF_EQ,
    <<0, 0, 0, 4, 0, 0, 0, 3, 0, 0, 0, 4, 0, 0, 0, 2, 0, 0, 0, 3, 0, 0, 0, 6, 0, 0, 0, 2, 0, 0, 0,
        3, 0, 0, 0, 8, 0, 0, 0, 1, 0, 0, 0, 3, 0, 0, 0, 8, 0, 0, 0, 2>>
).
% Real v4 Type chunk from that module: index 1 = BEAM_TYPE_ATOM (0x0001) -> t_atom.
-define(TYPE_CHUNK_BIF_EQ,
    <<0, 0, 0, 4, 0, 0, 0, 2, 16#1F, 16#FF, 16#00, 16#01>>
).

-ifdef(JIT_DWARF).
compile_stream_setup(CodeChunk) ->
    compile_stream_setup_for_backend(jit_x86_64, CodeChunk).

compile_stream_setup_for_backend(Backend, CodeChunk) ->
    Arch = backend_to_arch(Backend),
    Stream0 = jit_dwarf:new(Backend, test_module, jit_stream_binary, 0),
    <<16:32, 0:32, _OpcodeMax:32, LabelsCount:32, _FunctionsCount:32, _Opcodes/binary>> = CodeChunk,
    Stream1 = jit_dwarf:append(
        Stream0,
        jit:beam_chunk_header(
            LabelsCount, Arch, jit_tests_common:variant(Backend), ?CONSTANTS_COUNTS
        )
    ),
    Stream2 = Backend:set_constants_counts(
        Backend:new(jit_tests_common:variant(Backend), jit_dwarf, Stream1), ?CONSTANTS_COUNTS
    ),
    {LabelsCount, Stream2}.

compile_stream_finalize(Stream3) ->
    compile_stream_finalize_for_backend(jit_x86_64, Stream3).

compile_stream_finalize_for_backend(Backend, Stream3) ->
    DwarfStream = Backend:stream(Stream3),
    jit_dwarf:stream(DwarfStream).
-else.
compile_stream_setup(CodeChunk) ->
    compile_stream_setup_for_backend(jit_x86_64, CodeChunk).

compile_stream_setup_for_backend(Backend, CodeChunk) ->
    Arch = backend_to_arch(Backend),
    Stream0 = jit_stream_binary:new(0),
    <<16:32, 0:32, _OpcodeMax:32, LabelsCount:32, _FunctionsCount:32, _Opcodes/binary>> = CodeChunk,
    Stream1 = jit_stream_binary:append(
        Stream0,
        jit:beam_chunk_header(
            LabelsCount, Arch, jit_tests_common:variant(Backend), ?CONSTANTS_COUNTS
        )
    ),
    Stream2 = Backend:set_constants_counts(
        Backend:new(jit_tests_common:variant(Backend), jit_stream_binary, Stream1),
        ?CONSTANTS_COUNTS
    ),
    {LabelsCount, Stream2}.

compile_stream_finalize(Stream3) ->
    compile_stream_finalize_for_backend(jit_x86_64, Stream3).

compile_stream_finalize_for_backend(Backend, Stream3) ->
    Backend:stream(Stream3).
-endif.

compile_minimal_x86_64_test() ->
    {LabelsCount, Stream2} = compile_stream_setup(?CODE_CHUNK_0),
    {_LabelsCount, Stream3} = jit:compile(
        ?CODE_CHUNK_0,
        fun(_) -> undefined end,
        fun(_) -> undefined end,
        fun(_) -> any end,
        fun(_) -> undefined end,
        fun(_) -> false end,
        fun(_) -> undefined end,
        jit_x86_64,
        Stream2
    ),
    Stream4 = compile_stream_finalize(Stream3),
    <<28:32, LabelsCount:32, ?JIT_FORMAT_VERSION:16, 1:16, ?JIT_ARCH_X86_64:16, ?JIT_VARIANT_PIC:16,
        0:32, _ConstantsCounts:12/binary, Code/binary>> = Stream4,
    {JumpTable, _} = split_binary(Code, (LabelsCount + 1) * 5),
    ok = check_x86_64_jt(JumpTable),
    <<16#E9, LabelsLinesTable0:32/little, _/binary>> = JumpTable,
    {_, LabelsLinesCode0} = split_binary(Code, LabelsLinesTable0 + 5),
    {LabelsLinesCode, LabelsLinesTable} = split_binary(LabelsLinesCode0, 8),
    % 48 8d 05 01 00 00 00 	lea    0x1(%rip),%rax
    % c3                   	retq
    <<16#48, 16#8D, 16#05, 1:32/little, 16#C3>> = LabelsLinesCode,
    {ok, LinesTable} = check_labels_table(LabelsCount, LabelsLinesTable),
    ok = check_lines_table(LinesTable),
    ok.

check_x86_64_jt(<<>>) -> ok;
check_x86_64_jt(<<16#e9, _Offset:32/little, Tail/binary>>) -> check_x86_64_jt(Tail);
check_x86_64_jt(Bin) -> {unexpected, Bin}.

check_labels_table(LabelsCount, <<LabelsCount:16, Labels:(LabelsCount * 6)/binary, Rest/binary>>) ->
    ok = check_labels_table0(1, Labels),
    {ok, Rest}.

check_labels_table0(_, <<>>) -> ok;
check_labels_table0(N, <<N:16, _Offset:32, Rest/binary>>) -> check_labels_table0(N + 1, Rest).

check_lines_table(<<LinesCount:16, _Lines:(LinesCount * 6)/binary>>) -> ok.

backend_to_arch(jit_x86_64) -> ?JIT_ARCH_X86_64;
backend_to_arch(jit_aarch64) -> ?JIT_ARCH_AARCH64;
backend_to_arch(jit_armv6m) -> ?JIT_ARCH_ARMV6M;
backend_to_arch(jit_riscv32) -> ?JIT_ARCH_RISCV32;
backend_to_arch(jit_riscv64) -> ?JIT_ARCH_RISCV64;
backend_to_arch(jit_arm32) -> ?JIT_ARCH_ARM32;
backend_to_arch(jit_wasm32) -> ?JIT_ARCH_WASM32;
backend_to_arch(jit_xtensa) -> ?JIT_ARCH_XTENSA.

compile_stream_for_backend(Backend, CodeChunk, AtomChunk, TypeChunk) ->
    compile_stream_for_backend(Backend, CodeChunk, AtomChunk, TypeChunk, fun(_) ->
        {test, test, 2}
    end).

compile_stream_for_backend(Backend, CodeChunk, AtomChunk, TypeChunk, ImportResolver) ->
    {LabelsCount, Stream2} = compile_stream_setup_for_backend(Backend, CodeChunk),

    AtomResolver = jit_precompile:atom_resolver(AtomChunk),
    LiteralResolver = fun(_) -> test_literal end,
    TypeResolver = jit_precompile:type_resolver(TypeChunk),
    DebugResolver = fun(_) -> false end,

    RecordResolver = fun(_) -> undefined end,

    % Compile with typed register support
    {LabelsCount, Stream3} = jit:compile(
        CodeChunk,
        AtomResolver,
        LiteralResolver,
        TypeResolver,
        ImportResolver,
        DebugResolver,
        RecordResolver,
        Backend,
        Stream2
    ),
    compile_stream_finalize_for_backend(Backend, Stream3).

term_to_int_verify_is_match_state_typed_optimization_x86_64_test() ->
    CompiledCode = compile_stream_for_backend(
        jit_x86_64, ?CODE_CHUNK_1, ?ATU8_CHUNK_1, ?TYPE_CHUNK_1
    ),

    % The size is typed as an unbounded integer (possibly a bignum), so
    % term_to_int does NOT blindly untag x[1]; that unsafe optimized form,
    % emitted only for a small-integer range, would be:
    % 15c:	4c 8b 5f 60          	mov    0x60(%rdi),%r11
    % 160:	49 c1 fb 04          	sar    $0x4,%r11

    % Instead it keeps the immediate-tag check and untags with an arithmetic
    % shift (sar), so a negative size stays negative. ctx is pinned in r14,
    % and the tag-test's conditional jump to the fail label is fused into a
    % single jne rel32:
    % 15c:	4d 8b 5e 60          	mov    0x60(%r14),%r11
    % 160:	4d 8d 53 f1          	lea    -0xf(%r11),%r10
    % 164:	41 f6 c2 0f          	test   $0xf,%r10b
    % 168:	0f 85 xx xx xx xx    	jne    <fail>
    % 16e:	49 c1 fb 04          	sar    $0x4,%r11
    ?assertMatch(
        {_, _},
        binary:match(
            CompiledCode,
            <<16#4d, 16#8b, 16#5e, 16#60, 16#4d, 16#8d, 16#53, 16#f1, 16#41, 16#f6, 16#c2, 16#0f,
                16#0f, 16#85>>
        )
    ),
    % the untag is an arithmetic shift (sar), not a logical one (shr)
    ?assertMatch({_, _}, binary:match(CompiledCode, <<16#49, 16#c1, 16#fb, 16#04>>)),
    ?assertEqual(nomatch, binary:match(CompiledCode, <<16#49, 16#c1, 16#eb, 16#04>>)),

    % Check bs_start_match3 emits the match-state reuse fast path: load the
    % boxed header tag of the source and, when it already is a match state,
    % store the source itself to the destination, skipping the allocation.
    %   48 8b 47 58          	mov    0x58(%rdi),%rax
    %   48 83 e0 fc          	and    $0xfffffffffffffffc,%rax
    %   48 8b 00             	mov    (%rax),%rax
    %   83 e0 3f             	and    $0x3f,%eax
    %   83 f8 04             	cmp    $0x4,%eax
    %   75 0d                	jne    <alloc path>
    %   48 8b 47 58          	mov    0x58(%rdi),%rax
    %   48 89 47 68          	mov    %rax,0x68(%rdi)
    ?assertMatch(
        {_, 27},
        binary:match(
            CompiledCode,
            <<16#49, 16#8b, 16#46, 16#58, 16#48, 16#83, 16#e0, 16#fc, 16#48, 16#8b, 16#00, 16#83,
                16#e0, 16#3f, 16#83, 16#f8, 16#04, 16#75, 16#0d, 16#49, 16#8b, 16#46, 16#58, 16#49,
                16#89, 16#46, 16#68>>
        )
    ),

    % The allocation fallback is still emitted: call to term_alloc_bin_match_state
    % with the source as a gc-rooted argument, storing the result to the
    % destination.
    %   49 8b 7e 58          	mov    0x58(%r14),%rdi   (src = x[0])
    %   31 f6                	xor    %esi,%esi         (slots = 0)
    %   4d 89 66 18          	mov    %r12,0x18(%r14)   (write back hp)
    %   4d 89 7e 50          	mov    %r15,0x50(%r14)   (write back e)
    %   48 8b 83 68 01 00 00 	mov    0x168(%rbx),%rax  (term_alloc_bin_match_state)
    %   ff d0                	callq  *%rax
    %   41 5b                	pop    %r11
    %   4d 8b 66 18          	mov    0x18(%r14),%r12   (reload hp)
    %   4d 8b 7e 50          	mov    0x50(%r14),%r15   (reload e)
    %   49 89 46 68          	mov    %rax,0x68(%r14)   (result to x[2])
    ?assertMatch(
        {_, 37},
        binary:match(
            CompiledCode,
            <<16#49, 16#8b, 16#7e, 16#58, 16#31, 16#f6, 16#4d, 16#89, 16#66, 16#18, 16#4d, 16#89,
                16#7e, 16#50, 16#48, 16#8b, 16#83, 16#68, 16#01, 16#00, 16#00, 16#ff, 16#d0, 16#41,
                16#5b, 16#4d, 16#8b, 16#66, 16#18, 16#4d, 16#8b, 16#7e, 16#50, 16#49, 16#89, 16#46,
                16#68>>
        )
    ),

    ok.

verify_is_function_typed_optimization_x86_64_test() ->
    CompiledCode = compile_stream_for_backend(
        jit_x86_64, ?CODE_CHUNK_2, ?ATU8_CHUNK_2, ?TYPE_CHUNK_2
    ),

    % Check that call to allocate is directly followed by the building the cp
    % for call
    % b6:	ff 62 10             	jmp    *0x10(%rdx)
    % b9:	48 8b 47 60          	mov    0x60(%rdi),%rax
    % bd:	4c 8d 1d xx xx xx xx 	lea    xx(%rip),%r11
    % ...

    % As opposed to:
    % b6:	48 8b 42 10          	mov    0x10(%rdx),%rax
    % ba:	ff e0                	jmpq   *%rax
    % bc:	48 8b 47 60          	mov    0x60(%rdi),%rax
    % c0:	49 89 c3             	mov    %rax,%r11
    % c3:	4d 89 da             	mov    %r11,%r10
    % c6:	41 80 e2 03          	and    $0x3,%r10b
    % ca:	41 80 fa 02          	cmp    $0x2,%r10b
    % ce:	74 1a                	je     0xea
    % d0:	48 8b 82 98 00 00 00 	mov    0x98(%rdx),%rax
    % d7:	48 c7 c2 d7 00 00 00 	mov    $0xd7,%rdx
    % de:	48 c7 c1 8b 01 00 00 	mov    $0x18b,%rcx
    % e5:	4d 89 d8             	mov    %r11,%r8
    % e8:	ff e0                	jmpq   *%rax
    % ea:	49 83 e3 fc          	and    $0xfffffffffffffffc,%r11
    % ee:	4d 8b 1b             	mov    (%r11),%r11
    % f1:	4d 89 da             	mov    %r11,%r10
    % f4:	41 80 e2 3f          	and    $0x3f,%r10b
    % f8:	41 80 fa 14          	cmp    $0x14,%r10b
    % fc:	74 1a                	je     0x118
    % fe:	48 8b 82 98 00 00 00 	mov    0x98(%rdx),%rax
    % 105:	48 c7 c2 05 01 00 00 	mov    $0x105,%rdx
    % 10c:	48 c7 c1 8b 01 00 00 	mov    $0x18b,%rcx
    % 113:	4d 89 d8             	mov    %r11,%r8
    % 116:	ff e0                	jmpq   *%rax
    % 118:	4c 8d 1d xx xx xx xx 	lea    xx(%rip),%r11
    % ...

    ?assertMatch(
        {_, 10},
        binary:match(
            CompiledCode,
            <<16#ff, 16#63, 16#10, 16#49, 16#8b, 16#46, 16#60, 16#4c, 16#8d, 16#1d>>
        )
    ),
    ok.

%% is_eq_exact with an operand typed as an immediate (t_atom) compiles to a
%% single native word compare, skipping the runtime immediate-tag test and the
%% term_compare fallback of the untyped path. Verified by shrinkage: the typed
%% compile is strictly smaller than the untyped one. Runs across the backends
%% this module can target (see backend_to_arch/1) so the optimization is
%% exercised in more than one code generator. The is_ne_exact clause shares the
%% same helper (op_is_exact_eq_immediate).
is_eq_exact_atom_typed_optimization_test_() ->
    [
        {atom_to_list(Backend), fun() ->
            Untyped = compile_stream_for_backend(
                Backend, ?CODE_CHUNK_EQ_EXACT_ATOM, ?ATU8_CHUNK_EQ_EXACT_ATOM, <<>>
            ),
            Typed = compile_stream_for_backend(
                Backend, ?CODE_CHUNK_EQ_EXACT_ATOM, ?ATU8_CHUNK_EQ_EXACT_ATOM, ?TYPE_CHUNK_ALL_ATOM
            ),
            ?assert(byte_size(Typed) < byte_size(Untyped))
        end}
     || Backend <- [jit_x86_64, jit_aarch64, jit_armv6m]
    ].

%% map_size/1 on a value the Type chunk proves is a map compiles to an inline
%% size read (handling both the flat and tree map representations) instead of a
%% BIF call. Verified by shrinkage: the typed compile is strictly smaller than
%% the untyped one, but on wasm32 where they have the same size.
map_size_typed_optimization_test_() ->
    ImportResolver = jit_precompile:import_resolver(
        ?IMPT_CHUNK_MAP_SIZE, jit_precompile:atom_resolver(?ATU8_CHUNK_MAP_SIZE)
    ),
    [
        {atom_to_list(Backend), fun() ->
            Untyped = compile_stream_for_backend(
                Backend, ?CODE_CHUNK_MAP_SIZE, ?ATU8_CHUNK_MAP_SIZE, <<>>, ImportResolver
            ),
            Typed = compile_stream_for_backend(
                Backend, ?CODE_CHUNK_MAP_SIZE, ?ATU8_CHUNK_MAP_SIZE, ?TYPE_CHUNK_MAP, ImportResolver
            ),
            ?assert(byte_size(Typed) < byte_size(Untyped))
        end}
     || Backend <- [
            jit_x86_64,
            jit_aarch64,
            jit_arm32,
            jit_armv6m,
            jit_riscv32,
            jit_riscv64,
            jit_xtensa
        ]
    ].

%% The size of a flat map is computed from its header alone, which holds the size
%% plus one above 6 bits of tag: shifted by 2 it is the tagged size plus 12,
%% whatever the size of a word. The two instructions follow each other. The wasm32
%% backend has no debug information.
-ifdef(JIT_DWARF).
-define(MAP_SIZE_FROM_HEADER_WASM32, []).
-else.
%% local.get, i32.const 2, i32.shr_u, local.set, local.get, i32.const 12, i32.sub
-define(MAP_SIZE_FROM_HEADER_WASM32, [
    {jit_wasm32, <<16#20, 4, 16#41, 2, 16#76, 16#21, 4, 16#20, 4, 16#41, 12, 16#6B>>}
]).
-endif.
map_size_from_header_test_() ->
    ImportResolver = jit_precompile:import_resolver(
        ?IMPT_CHUNK_MAP_SIZE, jit_precompile:atom_resolver(?ATU8_CHUNK_MAP_SIZE)
    ),
    [
        {atom_to_list(Backend), fun() ->
            Pattern = iolist_to_binary(Instructions),
            Typed = compile_stream_for_backend(
                Backend, ?CODE_CHUNK_MAP_SIZE, ?ATU8_CHUNK_MAP_SIZE, ?TYPE_CHUNK_MAP, ImportResolver
            ),
            ?assertMatch({_, _}, binary:match(Typed, Pattern)),
            Untyped = compile_stream_for_backend(
                Backend, ?CODE_CHUNK_MAP_SIZE, ?ATU8_CHUNK_MAP_SIZE, <<>>, ImportResolver
            ),
            ?assertEqual(nomatch, binary:match(Untyped, Pattern))
        end}
     || {Backend, Instructions} <- [
            {jit_x86_64, [jit_x86_64_asm:shrq(2, r11), jit_x86_64_asm:subq(12, r11)]},
            {jit_aarch64, [jit_aarch64_asm:lsr(r8, r8, 2), jit_aarch64_asm:sub(r8, r8, 12)]},
            {jit_arm32, [jit_arm32_asm:lsr(al, r6, r6, 2), jit_arm32_asm:sub(al, r6, r6, 12)]},
            {jit_armv6m, [jit_armv6m_asm:lsrs(r6, r6, 2), jit_armv6m_asm:subs(r6, 12)]},
            {jit_riscv32, [jit_riscv32_asm:srli(t5, t5, 2), jit_riscv32_asm:addi(t5, t5, -12)]},
            {jit_riscv64, [jit_riscv64_asm:srli(t5, t5, 2), jit_riscv64_asm:addi(t5, t5, -12)]},
            {jit_xtensa, [jit_xtensa_asm:srli(a14, a14, 2), jit_xtensa_asm:addi(a14, a14, -12)]}
            | ?MAP_SIZE_FROM_HEADER_WASM32
        ]
    ].

%% Value-context '=:='/'=/=' (bif2) with an operand the Type chunk proves is an
%% atom compiles to an inline word compare selecting true/false instead of the
%% BIF call. Verified by shrinkage: the typed compile is strictly smaller than
%% the untyped one across the backends this module can target.
bif_eq_exact_atom_typed_optimization_test_() ->
    ImportResolver = jit_precompile:import_resolver(
        ?IMPT_CHUNK_BIF_EQ, jit_precompile:atom_resolver(?ATU8_CHUNK_BIF_EQ)
    ),
    [
        {atom_to_list(Backend), fun() ->
            Untyped = compile_stream_for_backend(
                Backend, ?CODE_CHUNK_BIF_EQ, ?ATU8_CHUNK_BIF_EQ, <<>>, ImportResolver
            ),
            Typed = compile_stream_for_backend(
                Backend, ?CODE_CHUNK_BIF_EQ, ?ATU8_CHUNK_BIF_EQ, ?TYPE_CHUNK_BIF_EQ, ImportResolver
            ),
            ?assert(byte_size(Typed) < byte_size(Untyped))
        end}
     || Backend <- [jit_x86_64, jit_aarch64, jit_armv6m]
    ].

tail_call_cache_armv6m_test() ->
    CompiledCode = compile_stream_for_backend(
        jit_armv6m, ?CODE_CHUNK_3, ?ATU8_CHUNK_3, ?TYPE_CHUNK_3
    ),

    % PRIM_RETURN (primitive index 1) tail call pattern on armv6m:
    %   ldr  r7, [r2, #4]   ; load PRIM_RETURN function pointer
    %   ldr  r6, [sp, #20]  ; load saved LR
    %   str  r7, [sp, #20]  ; store function ptr as return address
    %   mov  lr, r6         ; restore LR
    %   pop  {r1,r4,r5,r6,r7,pc}  ; tail call via popped PC
    ReturnPattern =
        <<16#6857:16/little, 16#9e05:16/little, 16#9705:16/little, 16#46b6:16/little,
            16#bdf2:16/little>>,

    % The PRIM_RETURN pattern must appear exactly once in the compiled code.
    % The module has multiple OP_RETURN opcodes, so if caching works,
    % subsequent returns jump back to the first instance instead of
    % duplicating the tail call sequence.
    {Pos, Len} = binary:match(CompiledCode, ReturnPattern),
    % Verify there is no second occurrence after the first one
    ?assertEqual(
        nomatch,
        binary:match(CompiledCode, ReturnPattern, [
            {scope, {Pos + Len, byte_size(CompiledCode) - Pos - Len}}
        ])
    ),
    ok.

small_integer_bounds_test_() ->
    [
        ?_assertEqual({-(1 bsl 59), (1 bsl 59) - 1}, jit:small_integer_bounds(jit_x86_64)),
        ?_assertEqual({-(1 bsl 27), (1 bsl 27) - 1}, jit:small_integer_bounds(jit_armv6m))
    ].

%% BEAM types format version 3 (OTP < 29). Bound/unit flags live at bits
%% 12/13/14; type bits are 0..11.
type_resolver_v3_test_() ->
    IntLowerBoundEntry = <<((1 bsl 5) bor (1 bsl 12)):16, 2:64/signed>>,
    Chunk = <<3:32, 1:32, IntLowerBoundEntry/binary>>,
    R = jit_precompile:type_resolver(Chunk),
    [?_assertEqual({t_integer, {2, '+inf'}}, R(0))].

%% BEAM types format version 4 (OTP >= 29). v4 inserts BEAM_TYPE_RECORD at bit
%% 12, pushing the bound/unit flags up to bits 13/14/15; type bits are 0..12.
%% Mirrors src/libAtomVM/module.c which already handles both versions.
type_resolver_v4_test_() ->
    %% t_integer with lower bound 2, no upper bound.
    IntLowerBound = <<((1 bsl 5) bor (1 bsl 13)):16, 2:64/signed>>,
    %% t_integer with both bounds {2, 100}.
    IntBothBounds = <<((1 bsl 5) bor (1 bsl 13) bor (1 bsl 14)):16, 2:64/signed, 100:64/signed>>,
    %% t_bitstring with unit (HAS_UNIT at bit 15), unit byte stores unit-1.
    BitstringUnit = <<((1 bsl 1) bor (1 bsl 15)):16, 0:8>>,
    %% Plain atom, no extra bytes.
    AtomEntry = <<(1 bsl 0):16>>,
    Chunk =
        <<4:32, 4:32, IntLowerBound/binary, IntBothBounds/binary, BitstringUnit/binary,
            AtomEntry/binary>>,
    R = jit_precompile:type_resolver(Chunk),
    [
        ?_assertEqual({t_integer, {2, '+inf'}}, R(0)),
        ?_assertEqual({t_integer, {2, 100}}, R(1)),
        ?_assertEqual({t_bs_matchable, 1}, R(2)),
        ?_assertEqual(t_atom, R(3))
    ].

is_small_integer_range_test_() ->
    [
        % Both ranges within 32-bit small integer bounds
        ?_assert(jit:is_small_integer_range({0, 100}, {-50, 50}, jit_armv6m)),
        % Both ranges within 64-bit small integer bounds
        ?_assert(jit:is_small_integer_range({0, 100}, {-50, 50}, jit_x86_64)),
        % At the exact boundary for 32-bit
        ?_assert(
            jit:is_small_integer_range(
                {-(1 bsl 27), (1 bsl 27) - 1}, {0, 0}, jit_armv6m
            )
        ),
        % Exceeding boundary for 32-bit
        ?_assertNot(
            jit:is_small_integer_range(
                {-(1 bsl 27) - 1, 0}, {0, 0}, jit_armv6m
            )
        ),
        ?_assertNot(
            jit:is_small_integer_range(
                {0, (1 bsl 27)}, {0, 0}, jit_armv6m
            )
        ),
        % Second range exceeding boundary
        ?_assertNot(
            jit:is_small_integer_range(
                {0, 0}, {0, (1 bsl 27)}, jit_armv6m
            )
        ),
        % Unbounded range (atom bounds like '-inf'/'+inf')
        ?_assertNot(jit:is_small_integer_range({'-inf', 100}, {0, 50}, jit_x86_64)),
        ?_assertNot(jit:is_small_integer_range({0, '+inf'}, {0, 50}, jit_x86_64)),
        % At the exact boundary for 64-bit
        ?_assert(
            jit:is_small_integer_range(
                {-(1 bsl 59), (1 bsl 59) - 1}, {0, 0}, jit_x86_64
            )
        ),
        ?_assertNot(
            jit:is_small_integer_range(
                {-(1 bsl 59) - 1, 0}, {0, 0}, jit_x86_64
            )
        )
    ].

% Code chunk for byte_size inline test.
% Equivalent to: f(X) when is_binary(X) -> byte_size(X).
%
% Bytecodes:
%   label 1
%   line 0
%   func_info atom_1, atom_2, 1
%   label 2
%   is_binary label_1, x[0]
%   gc_bif1 label_0, 1, 0, typed_x[0]:t_bitstring(8), x[0]
%   return
%   int_call_end
-define(CODE_CHUNK_4,
    <<0, 0, 0, 16, 0, 0, 0, 0, 0, 0, 0, 182, 0, 0, 0, 2, 0, 0, 0, 1, 1, 16, 153, 0, 2, 18, 34, 16,
        1, 32, 53, 21, 3, 124, 5, 16, 0, 16#57, 3, 0, 3, 19, 3>>
).
-define(ATU8_CHUNK_4,
    <<255, 255, 255, 254, 224, 116, 101, 115, 116, 95, 98, 121, 116, 101, 95, 115, 105, 122, 101,
        16, 102>>
).
% Type chunk for byte_size inline test.
% Version 3, 1 entry: t_bitstring with unit=8
-define(TYPE_CHUNK_4,
    <<0, 0, 0, 3, 0, 0, 0, 1, 16#40, 16#02, 7>>
).

byte_size_inline_binary_x86_64_test() ->
    CompiledCode = compile_stream_for_backend(
        jit_x86_64,
        ?CODE_CHUNK_4,
        ?ATU8_CHUNK_4,
        ?TYPE_CHUNK_4,
        fun(_) -> {erlang, byte_size, 1} end
    ),

    % When is_binary guard precedes gc_bif1 byte_size, the JIT inlines
    % the operation. The inline code:
    %   1. Strips the primary tag (and $0xfc)
    %   2. Reads boxed_value[1] (the byte size)
    %   3. Encodes as tagged integer (shl $4, or $0xf)
    %
    % The shl $4 + or $0xf pattern is distinctive to the inline path.
    % In the non-inlined path, a function pointer call would appear instead.
    %
    % Inline sequence on rax:
    %   48 83 e0 fc    and    $0xfffffffffffffffc,%rax
    %   48 8b 40 08    mov    0x8(%rax),%rax
    %   48 c1 e0 04    shl    $0x4,%rax
    %   48 83 c8 0f    or     $0xf,%rax
    ?assertMatch(
        {_, 16},
        binary:match(
            CompiledCode,
            <<16#48, 16#83, 16#e0, 16#fc, 16#48, 16#8b, 16#40, 16#08, 16#48, 16#c1, 16#e0, 16#04,
                16#48, 16#83, 16#c8, 16#0f>>
        )
    ),
    ok.

%% The runtime-guarded div/rem inline path fires when both operands are proven
%% integers and the divisor is proven strictly positive (Min >= 1), so it is
%% never 0 and never -1 (ruling out divide-by-zero and the MIN div -1 overflow).
%% A positive lower bound with an unbounded upper bound ({2, '+inf'}) is the
%% common loop case the static is_small_integer_range path rejects.
can_inline_div_guarded_test_() ->
    [
        % Divisor proven >= 1, dividend any range: guarded inline allowed.
        ?_assert(jit:can_inline_div_guarded({'-inf', '+inf'}, {2, '+inf'}, jit_x86_64, undefined)),
        ?_assert(jit:can_inline_div_guarded({0, 100}, {1, '+inf'}, jit_x86_64, undefined)),
        % Divisor lower bound 0 (could be zero): not allowed.
        ?_assertNot(jit:can_inline_div_guarded({2, '+inf'}, {0, '+inf'}, jit_x86_64, undefined)),
        % Divisor could be negative (could be -1: overflow risk): not allowed.
        ?_assertNot(jit:can_inline_div_guarded({2, '+inf'}, {-1, '+inf'}, jit_x86_64, undefined)),
        ?_assertNot(
            jit:can_inline_div_guarded({2, '+inf'}, {'-inf', '+inf'}, jit_x86_64, undefined)
        )
    ].

%%-----------------------------------------------------------------------------
%% Tuple fusion tests
%%
%% Test that is_tuple + test_arity + get_tuple_element sequences are fused
%% into a single operation that loads the register, strips the tag, and loads
%% the header only once.
%%
%% The distinctive fused pattern on x86_64 is:
%%   48 83 e0 fc    and  $-4,%rax           (strip tag)
%%   4c 8b 18       mov  (%rax),%r11        (header into separate register)
%%
%% In the unfused code, move_array_element loads the header into the SAME
%% register as the pointer:
%%   48 83 e0 fc    and  $-4,%rax
%%   48 8b 00       mov  (%rax),%rax        (header overwrites pointer)
%%-----------------------------------------------------------------------------

% is_tuple + test_arity + single get_tuple_element
% f({A, _B}) -> A.
-define(FUSE_CODE_1,
    <<16#00, 16#00, 16#00, 16#10, 16#00, 16#00, 16#00, 16#00, 16#00, 16#00, 16#00, 16#B1, 16#00,
        16#00, 16#00, 16#03, 16#00, 16#00, 16#00, 16#01, 16#01, 16#10, 16#02, 16#12, 16#22, 16#10,
        16#01, 16#20, 16#39, 16#15, 16#03, 16#3A, 16#15, 16#03, 16#20, 16#42, 16#03, 16#00, 16#03,
        16#13, 16#03>>
).
-define(FUSE_ATU8_1,
    <<16#FF, 16#FF, 16#FF, 16#FE, 16#A0, 16#74, 16#65, 16#73, 16#74, 16#5F, 16#66, 16#75, 16#73,
        16#65, 16#31, 16#10, 16#66>>
).

% is_tuple + test_arity + multiple get_tuple_elements
% f({A, B, C}) -> {C, B, A}. (just the destructuring part)
-define(FUSE_CODE_2,
    <<16#00, 16#00, 16#00, 16#10, 16#00, 16#00, 16#00, 16#00, 16#00, 16#00, 16#00, 16#B1, 16#00,
        16#00, 16#00, 16#03, 16#00, 16#00, 16#00, 16#01, 16#01, 16#10, 16#02, 16#12, 16#22, 16#10,
        16#01, 16#20, 16#39, 16#15, 16#03, 16#3A, 16#15, 16#03, 16#30, 16#42, 16#03, 16#00, 16#13,
        16#42, 16#03, 16#10, 16#23, 16#42, 16#03, 16#20, 16#03, 16#13, 16#03>>
).
-define(FUSE_ATU8_2,
    <<16#FF, 16#FF, 16#FF, 16#FE, 16#A0, 16#74, 16#65, 16#73, 16#74, 16#5F, 16#66, 16#75, 16#73,
        16#65, 16#32, 16#10, 16#66>>
).

% is_tuple + test_arity only (no get_tuple_element)
-define(FUSE_CODE_3,
    <<16#00, 16#00, 16#00, 16#10, 16#00, 16#00, 16#00, 16#00, 16#00, 16#00, 16#00, 16#B1, 16#00,
        16#00, 16#00, 16#03, 16#00, 16#00, 16#00, 16#01, 16#01, 16#10, 16#02, 16#12, 16#22, 16#10,
        16#01, 16#20, 16#39, 16#15, 16#03, 16#3A, 16#15, 16#03, 16#20, 16#13, 16#03>>
).
-define(FUSE_ATU8_3,
    <<16#FF, 16#FF, 16#FF, 16#FE, 16#A0, 16#74, 16#65, 16#73, 16#74, 16#5F, 16#66, 16#75, 16#73,
        16#65, 16#33, 16#10, 16#66>>
).

% is_tuple + test_arity with different fail labels + get_tuple_element
-define(FUSE_CODE_4,
    <<16#00, 16#00, 16#00, 16#10, 16#00, 16#00, 16#00, 16#00, 16#00, 16#00, 16#00, 16#B1, 16#00,
        16#00, 16#00, 16#04, 16#00, 16#00, 16#00, 16#01, 16#01, 16#10, 16#02, 16#12, 16#22, 16#10,
        16#01, 16#20, 16#39, 16#15, 16#03, 16#3A, 16#35, 16#03, 16#20, 16#42, 16#03, 16#00, 16#03,
        16#13, 16#01, 16#30, 16#40, 16#32, 16#03, 16#13, 16#03>>
).
-define(FUSE_ATU8_4,
    <<16#FF, 16#FF, 16#FF, 16#FD, 16#A0, 16#74, 16#65, 16#73, 16#74, 16#5F, 16#66, 16#75, 16#73,
        16#65, 16#34, 16#10, 16#66, 16#50, 16#66, 16#61, 16#6C, 16#73, 16#65>>
).

% is_tuple alone (no test_arity follows) - should NOT fuse
-define(FUSE_CODE_5,
    <<16#00, 16#00, 16#00, 16#10, 16#00, 16#00, 16#00, 16#00, 16#00, 16#00, 16#00, 16#B1, 16#00,
        16#00, 16#00, 16#03, 16#00, 16#00, 16#00, 16#01, 16#01, 16#10, 16#02, 16#12, 16#22, 16#10,
        16#01, 16#20, 16#39, 16#15, 16#03, 16#13, 16#03>>
).
-define(FUSE_ATU8_5,
    <<16#FF, 16#FF, 16#FF, 16#FE, 16#A0, 16#74, 16#65, 16#73, 16#74, 16#5F, 16#66, 16#75, 16#73,
        16#65, 16#35, 16#10, 16#66>>
).

%% The header and the elements are read through the term, at offsets from which its tag,
%% 2, is subtracted. Only the fused form compares the whole header without testing its
%% tag first.
%%   4c 8b 58 fe             mov  -0x2(%rax),%r11
%%   49 81 fb 80 00 00 00    cmp  $0x80,%r11         (arity 2)
%%   49 81 fb c0 00 00 00    cmp  $0xc0,%r11         (arity 3)
-define(FUSED_HEADER_X86_64(Header),
    <<16#4c, 16#8b, 16#58, 16#fe, 16#49, 16#81, 16#fb, Header:32/little>>
).
%%   49 8b 46 58             mov  0x58(%r14),%rax
-define(LOAD_X0_X86_64, <<16#49, 16#8b, 16#46, 16#58>>).

fuse_tuple_single_get_x86_64_test() ->
    CompiledCode = compile_stream_for_backend(
        jit_x86_64, ?FUSE_CODE_1, ?FUSE_ATU8_1, <<>>
    ),
    ?assertMatch({_, _}, binary:match(CompiledCode, ?FUSED_HEADER_X86_64(16#80))),
    % Fused: element 0 read through the same term, that is loaded once
    %   4c 8b 58 06    mov  0x6(%rax),%r11
    ?assertMatch({_, _}, binary:match(CompiledCode, <<16#4c, 16#8b, 16#58, 16#06>>)),
    ?assertMatch([_], binary:matches(CompiledCode, ?LOAD_X0_X86_64)),
    ok.

fuse_tuple_multi_get_x86_64_test() ->
    CompiledCode = compile_stream_for_backend(
        jit_x86_64, ?FUSE_CODE_2, ?FUSE_ATU8_2, <<>>
    ),
    ?assertMatch({_, _}, binary:match(CompiledCode, ?FUSED_HEADER_X86_64(16#C0))),
    % All three elements read through the same term. Asserted one load at a time
    % rather than as one run: what sits between them depends on whether the
    % write-through store to each x register survives, and x[1] and x[2] are dead
    % at the return that follows, so theirs are nopped out.
    %   4c 8b 58 06    mov  0x6(%rax),%r11     (element 0 -> x[1])
    %   4c 8b 58 0e    mov  0xe(%rax),%r11     (element 1 -> x[2])
    %   4c 8b 58 16    mov  0x16(%rax),%r11    (element 2 -> x[0])
    ?assertMatch({_, _}, binary:match(CompiledCode, <<16#4c, 16#8b, 16#58, 16#06>>)),
    ?assertMatch({_, _}, binary:match(CompiledCode, <<16#4c, 16#8b, 16#58, 16#0e>>)),
    ?assertMatch({_, _}, binary:match(CompiledCode, <<16#4c, 16#8b, 16#58, 16#16>>)),
    ?assertMatch([_], binary:matches(CompiledCode, ?LOAD_X0_X86_64)),
    ok.

fuse_tuple_arity_only_x86_64_test() ->
    CompiledCode = compile_stream_for_backend(
        jit_x86_64, ?FUSE_CODE_3, ?FUSE_ATU8_3, <<>>
    ),
    % Fused even without get_tuple_element
    ?assertMatch({_, _}, binary:match(CompiledCode, ?FUSED_HEADER_X86_64(16#80))),
    ok.

%% The header is read once for both labels
%%   4c 8b 58 fe             mov  -0x2(%rax),%r11
%%   41 f6 c3 3f             test $0x3f,%r11b
%%   75 c4                   jne  (label of is_tuple)
%%   49 81 fb 80 00 00 00    cmp  $0x80,%r11
fuse_tuple_diff_labels_x86_64_test() ->
    CompiledCode = compile_stream_for_backend(
        jit_x86_64, ?FUSE_CODE_4, ?FUSE_ATU8_4, <<>>
    ),
    ?assertMatch(
        {_, _},
        binary:match(
            CompiledCode,
            <<16#4c, 16#8b, 16#58, 16#fe, 16#41, 16#f6, 16#c3, 16#3f, 16#75, 16#c4, 16#49, 16#81,
                16#fb, 16#80:32/little>>
        )
    ),
    ok.

no_fuse_tuple_alone_x86_64_test() ->
    CompiledCode = compile_stream_for_backend(
        jit_x86_64, ?FUSE_CODE_5, ?FUSE_ATU8_5, <<>>
    ),
    % Only the tag of the header is tested
    %   4c 8b 58 fe    mov  -0x2(%rax),%r11
    %   41 f6 c3 3f    test $0x3f,%r11b
    ?assertMatch(
        {_, _},
        binary:match(CompiledCode, <<16#4c, 16#8b, 16#58, 16#fe, 16#41, 16#f6, 16#c3, 16#3f>>)
    ),
    % There is no arity to compare
    %   49 81 fb       cmp  $...,%r11
    ?assertEqual(nomatch, binary:match(CompiledCode, <<16#49, 16#81, 16#fb>>)),
    ok.

fuse_tuple_armv6m_test() ->
    CompiledCode = compile_stream_for_backend(
        jit_armv6m, ?FUSE_CODE_1, ?FUSE_ATU8_1, <<>>
    ),
    % Fused: header loaded into r6 while r7 keeps the untagged pointer
    %   43b7    bics  r7, r6       (strip tag, r7 = untagged ptr)
    %   683e    ldr   r6, [r7, #0] (header into r6)
    ?assertMatch(
        {_, _},
        binary:match(CompiledCode, <<16#b7, 16#43, 16#3e, 16#68>>)
    ),
    % Element loaded using kept r7
    %   687e    ldr   r6, [r7, #4]
    ?assertMatch(
        {_, _},
        binary:match(CompiledCode, <<16#7e, 16#68>>)
    ),
    ok.

%% Every backend must be able to emit an unsigned comparison. This is the
%% condition bs_create_bin uses to detect that a bit size accumulation wrapped,
%% and a backend that cannot encode it fails at code generation time, not at
%% compile time: jit_tests has no bs_create_bin coverage, so nothing else here
%% would catch it.
if_block_unsigned_less_than_test_() ->
    Backends = [
        jit_aarch64,
        jit_x86_64,
        jit_riscv32,
        jit_riscv64,
        jit_arm32,
        jit_armv6m,
        jit_xtensa,
        jit_wasm32
    ],
    [
        {atom_to_list(Backend), fun() ->
            State0 = Backend:new(
                jit_tests_common:variant(Backend), jit_stream_binary, jit_stream_binary:new(0)
            ),
            {State1, RegA} = Backend:move_to_native_register(State0, {x_reg, 0}),
            {State2, RegB} = Backend:move_to_native_register(State1, {x_reg, 1}),
            %% Emitting is the assertion: a backend that cannot encode this
            %% condition raises function_clause here rather than returning.
            State3 = Backend:if_block(State2, {'(unsigned)', RegA, '<', RegB}, fun(BSt0) ->
                Backend:move_to_vm_register(BSt0, 0, {x_reg, 2})
            end),
            ?assert(is_tuple(State3))
        end}
     || Backend <- Backends
    ].

%%-----------------------------------------------------------------------------
%% Tagged-tuple (record) fusion tests
%%
%% OTP lowers record matches to a bare is_tagged_tuple followed by
%% get_tuple_element reads. is_tagged_tuple already loads and tag-strips the
%% boxed pointer to validate the record; the following get_tuple_element ops
%% otherwise reload the source and re-strip it. Fusing keeps the stripped
%% pointer and reads the fields directly.
%%
%% The expected record tag atom is resolved FIRST (before the tuple pointer is
%% loaded) so nothing needs to be preserved across the resolver call. On x86_64
%% the fused form then keeps the stripped pointer in %r11 and reads the fields
%% directly from it:
%%   48 8b 42 18    mov  0x18(%rdx),%rax   (resolver primitive, resolved first)
%%   ...            call, then load+check the pointer into %r11
%%   4d 8b 53 08    mov  0x8(%r11),%r10    (tag atom into scratch, %r11 kept)
%%   49 8b 43 10    mov  0x10(%r11),%rax   (field 1, no reload)
%%
%% Unfused, each get_tuple_element reloads and re-strips the source:
%%   48 8b 47 58    mov  <src>,%rax
%%   48 83 e0 fc    and  $-4,%rax
%%-----------------------------------------------------------------------------

% is_tagged_tuple + single get_tuple_element
% f({tag, X}) -> X.
-define(FUSE_TT_SINGLE_CODE,
    <<16#00, 16#00, 16#00, 16#10, 16#00, 16#00, 16#00, 16#00, 16#00, 16#00, 16#00, 16#B5, 16#00,
        16#00, 16#00, 16#07, 16#00, 16#00, 16#00, 16#03, 16#01, 16#10, 16#02, 16#12, 16#22, 16#10,
        16#01, 16#20, 16#9F, 16#15, 16#03, 16#20, 16#32, 16#42, 16#03, 16#10, 16#03, 16#13, 16#01,
        16#30, 16#02, 16#12, 16#42, 16#00, 16#01, 16#40, 16#40, 16#12, 16#03, 16#4E, 16#10, 16#00,
        16#01, 16#50, 16#02, 16#12, 16#42, 16#10, 16#01, 16#60, 16#40, 16#03, 16#13, 16#40, 16#12,
        16#03, 16#4E, 16#20, 16#10, 16#03>>
).
-define(FUSE_TT_SINGLE_ATU8,
    <<16#FF, 16#FF, 16#FF, 16#FA, 16#A0, 16#65, 16#74, 16#74, 16#5F, 16#73, 16#69, 16#6E, 16#67,
        16#6C, 16#65, 16#10, 16#66, 16#30, 16#74, 16#61, 16#67, 16#B0, 16#6D, 16#6F, 16#64, 16#75,
        16#6C, 16#65, 16#5F, 16#69, 16#6E, 16#66, 16#6F, 16#60, 16#65, 16#72, 16#6C, 16#61, 16#6E,
        16#67, 16#F0, 16#67, 16#65, 16#74, 16#5F, 16#6D, 16#6F, 16#64, 16#75, 16#6C, 16#65, 16#5F,
        16#69, 16#6E, 16#66, 16#6F>>
).

% is_tagged_tuple + two get_tuple_element
% f({point, X, Y}) -> g(X, Y).
-define(FUSE_TT_MULTI_CODE,
    <<16#00, 16#00, 16#00, 16#10, 16#00, 16#00, 16#00, 16#00, 16#00, 16#00, 16#00, 16#B5, 16#00,
        16#00, 16#00, 16#09, 16#00, 16#00, 16#00, 16#04, 16#01, 16#10, 16#02, 16#12, 16#22, 16#10,
        16#01, 16#20, 16#9F, 16#15, 16#03, 16#30, 16#32, 16#42, 16#03, 16#10, 16#13, 16#42, 16#03,
        16#20, 16#03, 16#A9, 16#03, 16#13, 16#06, 16#20, 16#45, 16#01, 16#30, 16#02, 16#12, 16#42,
        16#20, 16#01, 16#40, 16#40, 16#52, 16#03, 16#13, 16#01, 16#50, 16#02, 16#12, 16#62, 16#00,
        16#01, 16#60, 16#40, 16#12, 16#03, 16#4E, 16#10, 16#00, 16#01, 16#70, 16#02, 16#12, 16#62,
        16#10, 16#01, 16#80, 16#40, 16#03, 16#13, 16#40, 16#12, 16#03, 16#4E, 16#20, 16#10, 16#03>>
).
-define(FUSE_TT_MULTI_ATU8,
    <<16#FF, 16#FF, 16#FF, 16#F8, 16#90, 16#65, 16#74, 16#74, 16#5F, 16#6D, 16#75, 16#6C, 16#74,
        16#69, 16#10, 16#66, 16#50, 16#70, 16#6F, 16#69, 16#6E, 16#74, 16#10, 16#67, 16#20, 16#6F,
        16#6B, 16#B0, 16#6D, 16#6F, 16#64, 16#75, 16#6C, 16#65, 16#5F, 16#69, 16#6E, 16#66, 16#6F,
        16#60, 16#65, 16#72, 16#6C, 16#61, 16#6E, 16#67, 16#F0, 16#67, 16#65, 16#74, 16#5F, 16#6D,
        16#6F, 16#64, 16#75, 16#6C, 16#65, 16#5F, 16#69, 16#6E, 16#66, 16#6F>>
).

%% The tag atom is read into a scratch register, and the first field just after it is
%% compared, through the same term: it is not loaded again.
%%   4d 8b 53 06    mov  0x6(%r11),%r10
%%   49 39 c2       cmp  %rax,%r10
%%   75 b0          jne  (label)
%%   49 8b 43 0e    mov  0xe(%r11),%rax
-define(FUSE_TT_X86_64_TAG_AND_FIELD,
    <<16#4d, 16#8b, 16#53, 16#06, 16#49, 16#39, 16#c2, 16#75, 16#b0, 16#49, 16#8b, 16#43, 16#0e>>
).

fuse_tagged_tuple_single_x86_64_test() ->
    CompiledCode = compile_stream_for_backend(
        jit_x86_64, ?FUSE_TT_SINGLE_CODE, ?FUSE_TT_SINGLE_ATU8, <<>>
    ),
    ?assertMatch({_, _}, binary:match(CompiledCode, ?FUSE_TT_X86_64_TAG_AND_FIELD)),
    ok.

fuse_tagged_tuple_multi_x86_64_test() ->
    CompiledCode = compile_stream_for_backend(
        jit_x86_64, ?FUSE_TT_MULTI_CODE, ?FUSE_TT_MULTI_ATU8, <<>>
    ),
    % The first field is written to x[1], and the second one read after that
    %   49 89 46 60    mov  %rax,0x60(%r14)
    %   49 8b 43 16    mov  0x16(%r11),%rax
    ?assertMatch(
        {_, _},
        binary:match(
            CompiledCode,
            <<?FUSE_TT_X86_64_TAG_AND_FIELD/binary, 16#49, 16#89, 16#46, 16#60, 16#49, 16#8b, 16#43,
                16#16>>
        )
    ),
    ok.

fuse_tagged_tuple_single_aarch64_test() ->
    CompiledCode = compile_stream_for_backend(
        jit_aarch64, ?FUSE_TT_SINGLE_CODE, ?FUSE_TT_SINGLE_ATU8, <<>>
    ),
    % Fused: the tag atom is read into scratch x8 and the field straight into x0's
    % home register, both through the tagged pointer that is there.
    %   28 63 40 f8    ldur  x8,  [x25, #6]
    %   39 e3 40 f8    ldur  x25, [x25, #14]
    ?assertMatch({_, _}, binary:match(CompiledCode, <<16#28, 16#63, 16#40, 16#f8>>)),
    ?assertMatch({_, _}, binary:match(CompiledCode, <<16#39, 16#e3, 16#40, 16#f8>>)),
    ok.

%%-----------------------------------------------------------------------------
%% Bit-syntax fixed-size fusion test (bs_match offset writeback)
%%
%% A fixed-field binary decoder (`<<A:8, B:8, C:16, D:32>>`) lowers to one
%% ensure command followed by a run of integer reads. The bit offset stays in a
%% register across the whole command sequence and every sub-command reads it
%% from there, so writing it back to match_state[2] after each command is a dead
%% store. The offset is now committed once, after the command sequence, instead
%% of after every command.
%%
%% On x86_64 the offset writeback is `mov %r9,0x10(%r11)` (store the offset to
%% word 2 of the stripped match-state pointer). Without the fusion it appears
%% once per command (5x: one ensure + four integer reads); with it, once.
%%-----------------------------------------------------------------------------

% f(<<A:8, B:8, C:16, D:32>>) -> {A, B, C, D}; f(_) -> error.
-define(FUSE_BS_CODE,
    <<16#00, 16#00, 16#00, 16#10, 16#00, 16#00, 16#00, 16#00, 16#00, 16#00, 16#00, 16#B6, 16#00,
        16#00, 16#00, 16#08, 16#00, 16#00, 16#00, 16#03, 16#01, 16#10, 16#02, 16#12, 16#22, 16#10,
        16#01, 16#20, 16#A6, 16#35, 16#03, 16#10, 16#03, 16#B6, 16#35, 16#03, 16#17, 16#08, 16#1A,
        16#32, 16#08, 16#40, 16#42, 16#10, 16#02, 16#80, 16#10, 16#13, 16#42, 16#20, 16#02, 16#80,
        16#10, 16#23, 16#42, 16#30, 16#02, 16#08, 16#10, 16#10, 16#33, 16#42, 16#40, 16#02, 16#08,
        16#20, 16#10, 16#43, 16#10, 16#50, 16#50, 16#A4, 16#03, 16#17, 16#40, 16#13, 16#23, 16#33,
        16#43, 16#13, 16#01, 16#30, 16#40, 16#52, 16#03, 16#13, 16#01, 16#40, 16#02, 16#12, 16#62,
        16#00, 16#01, 16#50, 16#40, 16#12, 16#03, 16#4E, 16#10, 16#00, 16#01, 16#60, 16#02, 16#12,
        16#62, 16#10, 16#01, 16#70, 16#40, 16#03, 16#13, 16#40, 16#12, 16#03, 16#4E, 16#20, 16#10,
        16#03>>
).
-define(FUSE_BS_ATU8,
    <<16#FF, 16#FF, 16#FF, 16#F8, 16#30, 16#62, 16#73, 16#64, 16#30, 16#68, 16#64, 16#72, 16#E0,
        16#65, 16#6E, 16#73, 16#75, 16#72, 16#65, 16#5F, 16#65, 16#78, 16#61, 16#63, 16#74, 16#6C,
        16#79, 16#70, 16#69, 16#6E, 16#74, 16#65, 16#67, 16#65, 16#72, 16#50, 16#65, 16#72, 16#72,
        16#6F, 16#72, 16#B0, 16#6D, 16#6F, 16#64, 16#75, 16#6C, 16#65, 16#5F, 16#69, 16#6E, 16#66,
        16#6F, 16#60, 16#65, 16#72, 16#6C, 16#61, 16#6E, 16#67, 16#F0, 16#67, 16#65, 16#74, 16#5F,
        16#6D, 16#6F, 16#64, 16#75, 16#6C, 16#65, 16#5F, 16#69, 16#6E, 16#66, 16#6F>>
).
-define(FUSE_BS_TYPE,
    <<16#00, 16#00, 16#00, 16#04, 16#00, 16#00, 16#00, 16#01, 16#1F, 16#FF>>
).

count_matches(Bin, Pattern) ->
    count_matches(Bin, Pattern, 0, 0).
count_matches(Bin, Pattern, Start, Acc) ->
    case binary:match(Bin, Pattern, [{scope, {Start, byte_size(Bin) - Start}}]) of
        {Pos, Len} -> count_matches(Bin, Pattern, Pos + Len, Acc + 1);
        nomatch -> Acc
    end.

fuse_bs_match_offset_writeback_x86_64_test() ->
    CompiledCode = compile_stream_for_backend(
        jit_x86_64, ?FUSE_BS_CODE, ?FUSE_BS_ATU8, ?FUSE_BS_TYPE
    ),
    % The offset writeback `mov %r9,0x10(%r11)` is committed once (after the
    % whole command run) instead of after each of the 5 commands.
    ?assertEqual(1, count_matches(CompiledCode, <<16#4d, 16#89, 16#4b, 16#10>>)),
    ok.

%%-----------------------------------------------------------------------------
%% Typed integer optimization tests
%%
%% These tests verify that comparison and arithmetic operations on registers
%% whose types are known (via the Type chunk) take the fast inline path instead
%% of falling back to term_compare / BIF calls.
%%
%% Source patterns and expected OTP bytecodes:
%%
%% typed_is_lt_both:
%%   f(A, B) when is_list(A), is_list(B) -> N = length(A), M = length(B),
%%     if N < M -> less; true -> not_less end.
%%   => is_lt {tr,x0,{t_integer,{0,MaxSmi}}}, {tr,x1,{t_integer,{0,MaxSmi}}}
%%
%% typed_is_ge_typed_lit:
%%   f(A, B) when is_list(A), is_list(B), length(A) >= length(B) -> ge; f(_,_) -> lt.
%%   => is_ge {tr,x0,{t_integer,{0,MaxSmi}}}, {tr,x1,{t_integer,{0,MaxSmi}}}
%%
%% typed_is_ge_lit_typed:
%%   f(List) when is_list(List) -> if length(List) >= 10 -> large; true -> small end.
%%   => is_ge {tr,x0,{t_integer,{0,MaxSmi}}}, {integer,10}  (literal second arg)
%%
%% typed_is_eq_exact_both:
%%   f(A, B) when is_list(A), is_list(B), length(A) =:= length(B) -> equal; f(_,_) -> ne.
%%   => is_eq_exact {tr,x0,...}, {tr,x1,...}
%%
%% typed_is_eq_exact_typed_lit:
%%   f(A) when is_list(A), length(A) =:= 5 -> five; f(_) -> other.
%%   => is_eq_exact {tr,x0,...}, {integer,5}
%%
%% typed_is_not_eq_exact_both:
%%   f(A, B) when is_list(A), is_list(B), length(A) =/= length(B) -> not_equal; ...
%%   => is_ne_exact {tr,x0,...}, {tr,x1,...}
%%
%% typed_is_not_eq_exact_typed_lit:
%%   f(A) when is_list(A), length(A) =/= 5 -> not_five; f(_) -> other.
%%   => is_ne_exact {tr,x0,...}, {integer,5}
%%
%% typed_tuple_size:
%%   f(T) when is_tuple(T) -> tuple_size(T).
%%   => gc_bif tuple_size {tr,x0,t_tuple}  -> inline (skip is_tuple primitive check)
%%
%% typed_select_val_int:
%%   f(List) when is_list(List) -> N = length(List), case N of 0->zero; 1->one; ... end.
%%   => select_val {tr,x0,{t_integer,{0,MaxSmi}}}, ...  (typed source)
%%-----------------------------------------------------------------------------

% typed_is_lt_both: is_lt with two bounded typed integers
% f(A, B) when is_list(A), is_list(B) ->
%     N = length(A), M = length(B),
%     if N < M -> less; true -> not_less end.
-define(CODE_TYPED_IS_LT_BOTH,
    <<0, 0, 0, 16, 0, 0, 0, 0, 0, 0, 0, 178, 0, 0, 0, 8, 0, 0, 0, 3, 1, 16, 153, 16, 2, 18, 34, 32,
        1, 32, 55, 21, 3, 55, 21, 19, 153, 32, 124, 5, 32, 0, 87, 3, 16, 3, 124, 5, 32, 0, 87, 19,
        16, 19, 39, 53, 87, 3, 32, 87, 19, 32, 64, 82, 3, 19, 1, 48, 64, 98, 3, 19, 1, 64, 153, 0,
        2, 18, 114, 0, 1, 80, 64, 18, 3, 78, 16, 16, 1, 96, 153, 0, 2, 18, 114, 16, 1, 112, 64, 3,
        19, 64, 18, 3, 78, 32, 32, 3>>
).
-define(ATU8_TYPED_IS_LT_BOTH,
    <<255, 255, 255, 248, 8, 16, 116, 121, 112, 101, 100, 95, 105, 115, 95, 108, 116, 95, 98, 111,
        116, 104, 16, 102, 96, 101, 114, 108, 97, 110, 103, 96, 108, 101, 110, 103, 116, 104, 64,
        108, 101, 115, 115, 128, 110, 111, 116, 95, 108, 101, 115, 115, 176, 109, 111, 100, 117,
        108, 101, 95, 105, 110, 102, 111, 240, 103, 101, 116, 95, 109, 111, 100, 117, 108, 101, 95,
        105, 110, 102, 111>>
).
% Type chunk: version=3, 3 entries: any, {t_integer,{0,2^58-1}}, {t_integer,{0,2^58-1}}
-define(TYPE_TYPED_IS_LT_BOTH,
    <<0, 0, 0, 3, 0, 0, 0, 3, 15, 255, 0, 132, 48, 32, 0, 0, 0, 0, 0, 0, 0, 0, 3, 255, 255, 255,
        255, 255, 255, 255>>
).

% typed_is_ge_typed_lit: is_ge with two bounded typed integers
% f(A, B) when is_list(A), is_list(B), length(A) >= length(B) -> ge; f(_,_) -> lt.
-define(CODE_TYPED_IS_GE_TYPED_LIT,
    <<0, 0, 0, 16, 0, 0, 0, 0, 0, 0, 0, 178, 0, 0, 0, 8, 0, 0, 0, 3, 1, 16, 153, 16, 2, 18, 34, 32,
        1, 32, 55, 53, 3, 55, 53, 19, 124, 53, 32, 0, 87, 3, 16, 3, 124, 53, 32, 0, 87, 19, 16, 19,
        40, 53, 87, 3, 32, 87, 19, 32, 64, 82, 3, 19, 1, 48, 64, 98, 3, 19, 1, 64, 153, 0, 2, 18,
        114, 0, 1, 80, 64, 18, 3, 78, 16, 16, 1, 96, 153, 0, 2, 18, 114, 16, 1, 112, 64, 3, 19, 64,
        18, 3, 78, 32, 32, 3>>
).
-define(ATU8_TYPED_IS_GE_TYPED_LIT,
    <<255, 255, 255, 248, 8, 21, 116, 121, 112, 101, 100, 95, 105, 115, 95, 103, 101, 95, 116, 121,
        112, 101, 100, 95, 108, 105, 116, 16, 102, 96, 101, 114, 108, 97, 110, 103, 96, 108, 101,
        110, 103, 116, 104, 32, 103, 101, 32, 108, 116, 176, 109, 111, 100, 117, 108, 101, 95, 105,
        110, 102, 111, 240, 103, 101, 116, 95, 109, 111, 100, 117, 108, 101, 95, 105, 110, 102,
        111>>
).
-define(TYPE_TYPED_IS_GE_TYPED_LIT, ?TYPE_TYPED_IS_LT_BOTH).

% typed_is_ge_lit_typed: is_ge with literal first arg, typed second arg
% f(List) when is_list(List) -> if length(List) >= 10 -> large; true -> small end.
-define(CODE_TYPED_IS_GE_LIT_TYPED,
    <<0, 0, 0, 16, 0, 0, 0, 0, 0, 0, 0, 178, 0, 0, 0, 8, 0, 0, 0, 3, 1, 16, 153, 16, 2, 18, 34, 16,
        1, 32, 55, 21, 3, 124, 53, 16, 0, 87, 3, 16, 3, 40, 53, 87, 3, 32, 161, 64, 82, 3, 19, 1,
        48, 64, 98, 3, 19, 1, 64, 153, 0, 2, 18, 114, 0, 1, 80, 64, 18, 3, 78, 16, 16, 1, 96, 153,
        0, 2, 18, 114, 16, 1, 112, 64, 3, 19, 64, 18, 3, 78, 32, 32, 3>>
).
-define(ATU8_TYPED_IS_GE_LIT_TYPED,
    <<255, 255, 255, 248, 8, 21, 116, 121, 112, 101, 100, 95, 105, 115, 95, 103, 101, 95, 108, 105,
        116, 95, 116, 121, 112, 101, 100, 16, 102, 96, 101, 114, 108, 97, 110, 103, 96, 108, 101,
        110, 103, 116, 104, 80, 108, 97, 114, 103, 101, 80, 115, 109, 97, 108, 108, 176, 109, 111,
        100, 117, 108, 101, 95, 105, 110, 102, 111, 240, 103, 101, 116, 95, 109, 111, 100, 117, 108,
        101, 95, 105, 110, 102, 111>>
).
-define(TYPE_TYPED_IS_GE_LIT_TYPED, ?TYPE_TYPED_IS_LT_BOTH).

% typed_is_eq_exact_both: is_eq_exact with two bounded typed integers
% f(A, B) when is_list(A), is_list(B), length(A) =:= length(B) -> equal; f(_,_) -> not_equal.
-define(CODE_TYPED_IS_EQ_EXACT_BOTH,
    <<0, 0, 0, 16, 0, 0, 0, 0, 0, 0, 0, 178, 0, 0, 0, 8, 0, 0, 0, 3, 1, 16, 153, 16, 2, 18, 34, 32,
        1, 32, 55, 53, 3, 55, 53, 19, 124, 53, 32, 0, 87, 3, 16, 3, 124, 53, 32, 0, 87, 19, 16, 19,
        43, 53, 87, 3, 32, 87, 19, 32, 64, 82, 3, 19, 1, 48, 64, 98, 3, 19, 1, 64, 153, 0, 2, 18,
        114, 0, 1, 80, 64, 18, 3, 78, 16, 16, 1, 96, 153, 0, 2, 18, 114, 16, 1, 112, 64, 3, 19, 64,
        18, 3, 78, 32, 32, 3>>
).
-define(ATU8_TYPED_IS_EQ_EXACT_BOTH,
    <<255, 255, 255, 248, 8, 22, 116, 121, 112, 101, 100, 95, 105, 115, 95, 101, 113, 95, 101, 120,
        97, 99, 116, 95, 98, 111, 116, 104, 16, 102, 96, 101, 114, 108, 97, 110, 103, 96, 108, 101,
        110, 103, 116, 104, 80, 101, 113, 117, 97, 108, 144, 110, 111, 116, 95, 101, 113, 117, 97,
        108, 176, 109, 111, 100, 117, 108, 101, 95, 105, 110, 102, 111, 240, 103, 101, 116, 95, 109,
        111, 100, 117, 108, 101, 95, 105, 110, 102, 111>>
).
-define(TYPE_TYPED_IS_EQ_EXACT_BOTH, ?TYPE_TYPED_IS_LT_BOTH).

% typed_is_eq_exact_typed_lit: is_eq_exact with bounded typed first arg and literal second arg
% f(A) when is_list(A), length(A) =:= 5 -> five; f(_) -> other.
-define(CODE_TYPED_IS_EQ_EXACT_TYPED_LIT,
    <<0, 0, 0, 16, 0, 0, 0, 0, 0, 0, 0, 178, 0, 0, 0, 8, 0, 0, 0, 3, 1, 16, 153, 16, 2, 18, 34, 16,
        1, 32, 55, 53, 3, 124, 53, 16, 0, 87, 3, 16, 3, 43, 53, 87, 3, 32, 81, 64, 82, 3, 19, 1, 48,
        64, 98, 3, 19, 1, 64, 153, 0, 2, 18, 114, 0, 1, 80, 64, 18, 3, 78, 16, 16, 1, 96, 153, 0, 2,
        18, 114, 16, 1, 112, 64, 3, 19, 64, 18, 3, 78, 32, 32, 3>>
).
-define(ATU8_TYPED_IS_EQ_EXACT_TYPED_LIT,
    <<255, 255, 255, 248, 8, 27, 116, 121, 112, 101, 100, 95, 105, 115, 95, 101, 113, 95, 101, 120,
        97, 99, 116, 95, 116, 121, 112, 101, 100, 95, 108, 105, 116, 16, 102, 96, 101, 114, 108, 97,
        110, 103, 96, 108, 101, 110, 103, 116, 104, 64, 102, 105, 118, 101, 80, 111, 116, 104, 101,
        114, 176, 109, 111, 100, 117, 108, 101, 95, 105, 110, 102, 111, 240, 103, 101, 116, 95, 109,
        111, 100, 117, 108, 101, 95, 105, 110, 102, 111>>
).
-define(TYPE_TYPED_IS_EQ_EXACT_TYPED_LIT, ?TYPE_TYPED_IS_LT_BOTH).

% typed_is_not_eq_exact_both: is_ne_exact (OP 44) with two bounded typed integers
% f(A, B) when is_list(A), is_list(B), length(A) =/= length(B) -> not_equal; f(_,_) -> equal.
-define(CODE_TYPED_IS_NOT_EQ_EXACT_BOTH,
    <<0, 0, 0, 16, 0, 0, 0, 0, 0, 0, 0, 178, 0, 0, 0, 8, 0, 0, 0, 3, 1, 16, 153, 16, 2, 18, 34, 32,
        1, 32, 55, 53, 3, 55, 53, 19, 124, 53, 32, 0, 87, 3, 16, 3, 124, 53, 32, 0, 87, 19, 16, 19,
        44, 53, 87, 3, 32, 87, 19, 32, 64, 82, 3, 19, 1, 48, 64, 98, 3, 19, 1, 64, 153, 0, 2, 18,
        114, 0, 1, 80, 64, 18, 3, 78, 16, 16, 1, 96, 153, 0, 2, 18, 114, 16, 1, 112, 64, 3, 19, 64,
        18, 3, 78, 32, 32, 3>>
).
-define(ATU8_TYPED_IS_NOT_EQ_EXACT_BOTH,
    <<255, 255, 255, 248, 8, 26, 116, 121, 112, 101, 100, 95, 105, 115, 95, 110, 111, 116, 95, 101,
        113, 95, 101, 120, 97, 99, 116, 95, 98, 111, 116, 104, 16, 102, 96, 101, 114, 108, 97, 110,
        103, 96, 108, 101, 110, 103, 116, 104, 144, 110, 111, 116, 95, 101, 113, 117, 97, 108, 80,
        101, 113, 117, 97, 108, 176, 109, 111, 100, 117, 108, 101, 95, 105, 110, 102, 111, 240, 103,
        101, 116, 95, 109, 111, 100, 117, 108, 101, 95, 105, 110, 102, 111>>
).
-define(TYPE_TYPED_IS_NOT_EQ_EXACT_BOTH, ?TYPE_TYPED_IS_LT_BOTH).

% typed_is_not_eq_exact_typed_lit: is_ne_exact with bounded typed first arg and literal second arg
% f(A) when is_list(A), length(A) =/= 5 -> not_five; f(_) -> other.
-define(CODE_TYPED_IS_NOT_EQ_EXACT_TYPED_LIT,
    <<0, 0, 0, 16, 0, 0, 0, 0, 0, 0, 0, 178, 0, 0, 0, 8, 0, 0, 0, 3, 1, 16, 153, 16, 2, 18, 34, 16,
        1, 32, 55, 53, 3, 124, 53, 16, 0, 87, 3, 16, 3, 44, 53, 87, 3, 32, 81, 64, 82, 3, 19, 1, 48,
        64, 98, 3, 19, 1, 64, 153, 0, 2, 18, 114, 0, 1, 80, 64, 18, 3, 78, 16, 16, 1, 96, 153, 0, 2,
        18, 114, 16, 1, 112, 64, 3, 19, 64, 18, 3, 78, 32, 32, 3>>
).
-define(ATU8_TYPED_IS_NOT_EQ_EXACT_TYPED_LIT,
    <<255, 255, 255, 248, 8, 31, 116, 121, 112, 101, 100, 95, 105, 115, 95, 110, 111, 116, 95, 101,
        113, 95, 101, 120, 97, 99, 116, 95, 116, 121, 112, 101, 100, 95, 108, 105, 116, 16, 102, 96,
        101, 114, 108, 97, 110, 103, 96, 108, 101, 110, 103, 116, 104, 128, 110, 111, 116, 95, 102,
        105, 118, 101, 80, 111, 116, 104, 101, 114, 176, 109, 111, 100, 117, 108, 101, 95, 105, 110,
        102, 111, 240, 103, 101, 116, 95, 109, 111, 100, 117, 108, 101, 95, 105, 110, 102, 111>>
).
-define(TYPE_TYPED_IS_NOT_EQ_EXACT_TYPED_LIT, ?TYPE_TYPED_IS_LT_BOTH).

% typed_tuple_size: gc_bif tuple_size on typed t_tuple arg (skips is_tuple primitive check)
% f(T) when is_tuple(T) -> tuple_size(T).
-define(CODE_TYPED_TUPLE_SIZE,
    <<0, 0, 0, 16, 0, 0, 0, 0, 0, 0, 0, 178, 0, 0, 0, 7, 0, 0, 0, 3, 1, 16, 153, 16, 2, 18, 34, 16,
        1, 32, 57, 21, 3, 10, 5, 0, 87, 3, 16, 3, 19, 1, 48, 153, 0, 2, 18, 82, 0, 1, 64, 64, 18, 3,
        78, 16, 16, 1, 80, 153, 0, 2, 18, 82, 16, 1, 96, 64, 3, 19, 64, 18, 3, 78, 32, 32, 3>>
).
-define(ATU8_TYPED_TUPLE_SIZE,
    <<255, 255, 255, 250, 8, 16, 116, 121, 112, 101, 100, 95, 116, 117, 112, 108, 101, 95, 115, 105,
        122, 101, 16, 102, 96, 101, 114, 108, 97, 110, 103, 160, 116, 117, 112, 108, 101, 95, 115,
        105, 122, 101, 176, 109, 111, 100, 117, 108, 101, 95, 105, 110, 102, 111, 240, 103, 101,
        116, 95, 109, 111, 100, 117, 108, 101, 95, 105, 110, 102, 111>>
).
% Type chunk: version=3, 2 entries: any, t_tuple
-define(TYPE_TYPED_TUPLE_SIZE, <<0, 0, 0, 3, 0, 0, 0, 2, 15, 255, 8, 0>>).

% typed_select_val_int: select_val on typed integer (from length/1 result)
% f(List) when is_list(List) -> N = length(List),
%     case N of 0 -> zero; 1 -> one; 2 -> two; _ -> other end.
-define(CODE_TYPED_SELECT_VAL_INT,
    <<0, 0, 0, 16, 0, 0, 0, 0, 0, 0, 0, 178, 0, 0, 0, 11, 0, 0, 0, 3, 1, 16, 153, 16, 2, 18, 34, 16,
        1, 32, 55, 21, 3, 153, 32, 124, 5, 16, 0, 87, 3, 16, 3, 59, 87, 3, 32, 101, 23, 96, 1, 85,
        17, 69, 33, 53, 1, 48, 64, 82, 3, 19, 1, 64, 64, 98, 3, 19, 1, 80, 64, 114, 3, 19, 1, 96,
        64, 130, 3, 19, 1, 112, 153, 0, 2, 18, 146, 0, 1, 128, 64, 18, 3, 78, 16, 16, 1, 144, 153,
        0, 2, 18, 146, 16, 1, 160, 64, 3, 19, 64, 18, 3, 78, 32, 32, 3>>
).
-define(ATU8_TYPED_SELECT_VAL_INT,
    <<255, 255, 255, 246, 8, 20, 116, 121, 112, 101, 100, 95, 115, 101, 108, 101, 99, 116, 95, 118,
        97, 108, 95, 105, 110, 116, 16, 102, 96, 101, 114, 108, 97, 110, 103, 96, 108, 101, 110,
        103, 116, 104, 48, 116, 119, 111, 48, 111, 110, 101, 64, 122, 101, 114, 111, 80, 111, 116,
        104, 101, 114, 176, 109, 111, 100, 117, 108, 101, 95, 105, 110, 102, 111, 240, 103, 101,
        116, 95, 109, 111, 100, 117, 108, 101, 95, 105, 110, 102, 111>>
).
-define(TYPE_TYPED_SELECT_VAL_INT, ?TYPE_TYPED_IS_LT_BOTH).

% Import resolver for modules using erlang:length/1 as import index 0.
length_import_resolver(0) -> {erlang, length, 1};
length_import_resolver(1) -> {erlang, get_module_info, 1};
length_import_resolver(2) -> {erlang, get_module_info, 2}.

% Import resolver for modules using erlang:tuple_size/1 as import index 0.
tuple_size_import_resolver(0) -> {erlang, tuple_size, 1};
tuple_size_import_resolver(1) -> {erlang, get_module_info, 1};
tuple_size_import_resolver(2) -> {erlang, get_module_info, 2}.

typed_is_lt_both_x86_64_test() ->
    % is_lt with both-typed bounded integers should compile without error.
    % Fast path: direct register compare, no term_compare call.
    % Compared with empty type chunk, typed code is shorter (no PRIM_TERM_COMPARE call).
    TypedCode = compile_stream_for_backend(
        jit_x86_64,
        ?CODE_TYPED_IS_LT_BOTH,
        ?ATU8_TYPED_IS_LT_BOTH,
        ?TYPE_TYPED_IS_LT_BOTH,
        fun length_import_resolver/1
    ),
    UntypedCode = compile_stream_for_backend(
        jit_x86_64,
        ?CODE_TYPED_IS_LT_BOTH,
        ?ATU8_TYPED_IS_LT_BOTH,
        <<>>,
        fun length_import_resolver/1
    ),
    ?assert(byte_size(TypedCode) < byte_size(UntypedCode)),
    ok.

typed_is_ge_both_x86_64_test() ->
    % is_ge with both typed bounded integers: fast inline path.
    TypedCode = compile_stream_for_backend(
        jit_x86_64,
        ?CODE_TYPED_IS_GE_TYPED_LIT,
        ?ATU8_TYPED_IS_GE_TYPED_LIT,
        ?TYPE_TYPED_IS_GE_TYPED_LIT,
        fun length_import_resolver/1
    ),
    UntypedCode = compile_stream_for_backend(
        jit_x86_64,
        ?CODE_TYPED_IS_GE_TYPED_LIT,
        ?ATU8_TYPED_IS_GE_TYPED_LIT,
        <<>>,
        fun length_import_resolver/1
    ),
    ?assert(byte_size(TypedCode) < byte_size(UntypedCode)),
    ok.

typed_is_ge_lit_typed_x86_64_test() ->
    % is_ge with typed first arg and literal second arg: bignum-aware inline path.
    % Emits more code than term_compare call but avoids dynamic dispatch.
    % Just verify compilation succeeds without error.
    _TypedCode = compile_stream_for_backend(
        jit_x86_64,
        ?CODE_TYPED_IS_GE_LIT_TYPED,
        ?ATU8_TYPED_IS_GE_LIT_TYPED,
        ?TYPE_TYPED_IS_GE_LIT_TYPED,
        fun length_import_resolver/1
    ),
    ok.

typed_is_eq_exact_both_x86_64_test() ->
    % is_eq_exact with both bounded typed integers: fast inline path.
    TypedCode = compile_stream_for_backend(
        jit_x86_64,
        ?CODE_TYPED_IS_EQ_EXACT_BOTH,
        ?ATU8_TYPED_IS_EQ_EXACT_BOTH,
        ?TYPE_TYPED_IS_EQ_EXACT_BOTH,
        fun length_import_resolver/1
    ),
    UntypedCode = compile_stream_for_backend(
        jit_x86_64,
        ?CODE_TYPED_IS_EQ_EXACT_BOTH,
        ?ATU8_TYPED_IS_EQ_EXACT_BOTH,
        <<>>,
        fun length_import_resolver/1
    ),
    ?assert(byte_size(TypedCode) < byte_size(UntypedCode)),
    ok.

typed_is_eq_exact_typed_lit_x86_64_test() ->
    % is_eq_exact with typed first arg and integer literal second: bignum-aware inline path.
    % Emits more code than term_compare call but avoids dynamic dispatch.
    % Just verify compilation succeeds without error.
    _TypedCode = compile_stream_for_backend(
        jit_x86_64,
        ?CODE_TYPED_IS_EQ_EXACT_TYPED_LIT,
        ?ATU8_TYPED_IS_EQ_EXACT_TYPED_LIT,
        ?TYPE_TYPED_IS_EQ_EXACT_TYPED_LIT,
        fun length_import_resolver/1
    ),
    ok.

%% Untyped (no type chunk) comparison default path: the operands' types are
%% unknown at compile time, so the JIT cannot take the typed bare-cmp path.
%% Instead it emits a *runtime* small-integer fast path (tag-check both
%% operands, native tagged compare) wrapping the term_compare fallback. This
%% guards that the default path is more than a bare term_compare call: it must
%% be larger than the typed inline path (which is a single cmp) yet still
%% compile correctly on every backend. Verified end-to-end correct by
%% test-erlang and the comparison edge-case checks; here we lock in that the
%% fast path is emitted for the untyped default path on each backend.
untyped_is_eq_exact_fastpath_test_() ->
    [
        {atom_to_list(Backend), fun() ->
            Typed = compile_stream_for_backend(
                Backend,
                ?CODE_TYPED_IS_EQ_EXACT_BOTH,
                ?ATU8_TYPED_IS_EQ_EXACT_BOTH,
                ?TYPE_TYPED_IS_EQ_EXACT_BOTH,
                fun length_import_resolver/1
            ),
            Untyped = compile_stream_for_backend(
                Backend,
                ?CODE_TYPED_IS_EQ_EXACT_BOTH,
                ?ATU8_TYPED_IS_EQ_EXACT_BOTH,
                <<>>,
                fun length_import_resolver/1
            ),
            % The runtime fast path (tag tests + native cmp + term_compare
            % fallback) is strictly larger than the typed bare-cmp path.
            ?assert(byte_size(Untyped) > byte_size(Typed))
        end}
     || Backend <- [jit_x86_64, jit_aarch64]
    ].

untyped_is_lt_fastpath_test_() ->
    [
        {atom_to_list(Backend), fun() ->
            Typed = compile_stream_for_backend(
                Backend,
                ?CODE_TYPED_IS_LT_BOTH,
                ?ATU8_TYPED_IS_LT_BOTH,
                ?TYPE_TYPED_IS_LT_BOTH,
                fun length_import_resolver/1
            ),
            Untyped = compile_stream_for_backend(
                Backend,
                ?CODE_TYPED_IS_LT_BOTH,
                ?ATU8_TYPED_IS_LT_BOTH,
                <<>>,
                fun length_import_resolver/1
            ),
            ?assert(byte_size(Untyped) > byte_size(Typed))
        end}
     || Backend <- [jit_x86_64, jit_aarch64]
    ].

typed_is_not_eq_exact_both_x86_64_test() ->
    % is_ne_exact (OP_IS_NOT_EQ_EXACT) with both bounded typed integers: fast inline path.
    TypedCode = compile_stream_for_backend(
        jit_x86_64,
        ?CODE_TYPED_IS_NOT_EQ_EXACT_BOTH,
        ?ATU8_TYPED_IS_NOT_EQ_EXACT_BOTH,
        ?TYPE_TYPED_IS_NOT_EQ_EXACT_BOTH,
        fun length_import_resolver/1
    ),
    UntypedCode = compile_stream_for_backend(
        jit_x86_64,
        ?CODE_TYPED_IS_NOT_EQ_EXACT_BOTH,
        ?ATU8_TYPED_IS_NOT_EQ_EXACT_BOTH,
        <<>>,
        fun length_import_resolver/1
    ),
    ?assert(byte_size(TypedCode) < byte_size(UntypedCode)),
    ok.

typed_is_not_eq_exact_typed_lit_x86_64_test() ->
    % is_ne_exact with typed first arg and integer literal second: bignum-aware inline path.
    % Emits more code than term_compare call but avoids dynamic dispatch.
    % Just verify compilation succeeds without error.
    _TypedCode = compile_stream_for_backend(
        jit_x86_64,
        ?CODE_TYPED_IS_NOT_EQ_EXACT_TYPED_LIT,
        ?ATU8_TYPED_IS_NOT_EQ_EXACT_TYPED_LIT,
        ?TYPE_TYPED_IS_NOT_EQ_EXACT_TYPED_LIT,
        fun length_import_resolver/1
    ),
    ok.

typed_tuple_size_x86_64_test() ->
    % OTP always emits bif tuple_size (OP_BIF1), not gc_bif1 (OP_GC_BIF1),
    % because tuple_size always returns a small integer. The is_known_tuple
    % optimization in op_gc_bif1 is therefore not reachable from OTP-compiled
    % code. This test verifies BIF1 tuple_size compiles correctly with a
    % typed t_tuple argument.
    _CompiledCode = compile_stream_for_backend(
        jit_x86_64,
        ?CODE_TYPED_TUPLE_SIZE,
        ?ATU8_TYPED_TUPLE_SIZE,
        ?TYPE_TYPED_TUPLE_SIZE,
        fun tuple_size_import_resolver/1
    ),
    ok.

typed_select_val_int_x86_64_test() ->
    % select_val on a typed integer source uses the inline chain path
    % (can_inline_select_val_src returns true for typed integer).
    TypedCode = compile_stream_for_backend(
        jit_x86_64,
        ?CODE_TYPED_SELECT_VAL_INT,
        ?ATU8_TYPED_SELECT_VAL_INT,
        ?TYPE_TYPED_SELECT_VAL_INT,
        fun length_import_resolver/1
    ),
    UntypedCode = compile_stream_for_backend(
        jit_x86_64,
        ?CODE_TYPED_SELECT_VAL_INT,
        ?ATU8_TYPED_SELECT_VAL_INT,
        <<>>,
        fun length_import_resolver/1
    ),
    ?assert(byte_size(TypedCode) =< byte_size(UntypedCode)),
    ok.

%%-----------------------------------------------------------------------------
%% Runtime small-integer fast path on unprovable ranges
%%
%% A gc_bif + whose typed argument has an UNBOUNDED t_integer range cannot be
%% inlined by the compile-time range check, but must still use the runtime
%% overflow-checked small-integer fast path — i.e. compile to exactly the same
%% code as the untyped case — rather than falling back to the BIF call.
%%
%% Chunk: label 1 ; gc_bif2 fail=0 live=2 bif=0 <arg1> <int 2> x[1] ;
%% int_call_end. <arg1> is x[0]: typed (16#57 16#03 16#10, type index 1) or
%% untyped (16#03).
%%-----------------------------------------------------------------------------
gc_bif_add_unbounded_range_runtime_fastpath_test_() ->
    [
        ?_test(gc_bif_add_unbounded_range_runtime_fastpath(Backend))
     || Backend <- [jit_x86_64, jit_aarch64]
    ].

%% Two-pass flash compile: the sizing pass (counting stream) converges the
%% fused-branch size hints, then a single emission pass with those hints runs
%% on a flash-like stream (held window, flush horizon, bit-clear-only below
%% it -- all enforced strictly by jit_stream_flash_mock). The result must be
%% byte-identical to the plain buffered-stream compile.
sizing_emit_flash_identity_test() ->
    Backend = jit_riscv32,
    Chunk =
        <<16:32, 0:32, 125:32, 1:32, 1:32, 1, 16#10, 125, 16#05, 16#20, 16#00, 16#03, 16#21, 16#13,
            3>>,
    Nil = fun(_) -> undefined end,
    AnyType = fun(_) -> any end,
    NoDebug = fun(_) -> false end,
    ImportResolver = fun(0) -> {erlang, '+', 2} end,
    Reference = jit_tests_common:compile_chunk(
        Backend, Chunk, Nil, Nil, AnyType, ImportResolver, NoDebug
    ),
    <<16:32, 0:32, _:32, LabelsCount:32, _:32, _/binary>> = Chunk,
    Header = jit:beam_chunk_header(
        LabelsCount,
        jit_tests_common:backend_to_arch(Backend),
        jit_tests_common:variant(Backend),
        ?CONSTANTS_COUNTS
    ),
    %% Pass 1: sizing on the counting stream. It must start at the same base
    %% offset as the emission stream (label offsets are absolute).
    SizeState = Backend:set_constants_counts(
        Backend:new(jit_tests_common:variant(Backend), jit_stream_size, jit_stream_size:new(0)),
        ?CONSTANTS_COUNTS
    ),
    {LabelsCount, Plan} = jit:compile_sizing(
        Chunk, Nil, Nil, AnyType, ImportResolver, NoDebug, Nil, Backend, SizeState
    ),
    ?assertMatch(#{hints := _, labels := Labels} when is_map(Labels), Plan),
    %% Pass 2: single emission with the plan on the flash-like stream. The
    %% preset labels let it emit final jump-table entries (write-once) and
    %% flush eagerly, so the mock's bit-clear discipline below the advancing
    %% horizon is actually exercised.
    EmitState0 = Backend:set_constants_counts(
        Backend:new(
            jit_tests_common:variant(Backend), jit_stream_flash_mock, jit_stream_flash_mock:new(0)
        ),
        ?CONSTANTS_COUNTS
    ),
    {LabelsCount, EmitState1} = jit:compile_emit(
        Chunk, Nil, Nil, AnyType, ImportResolver, NoDebug, Nil, Backend, EmitState0, Plan
    ),
    %% Eager flushing must have advanced the horizon during emission.
    ?assert(jit_stream_flash_mock:committed_offset(Backend:stream(EmitState1)) > 0),
    {Bytes, _Horizon} = jit_stream_flash_mock:flush(Backend:stream(EmitState1)),
    ?assertEqual(Reference, <<Header/binary, Bytes/binary>>).

%% A gc_bif div by a literal whose typed dividend has an UNBOUNDED t_integer
%% range: neither the shift-by-power-of-two form nor the unguarded inline divide
%% applies, so it must fall back to the same runtime small-integer fast path the
%% untyped case uses, not to the BIF call. Knowing an operand is an integer must
%% never produce worse code than not knowing it at all.
gc_bif_div_unbounded_range_runtime_fastpath_test_() ->
    [
        ?_test(gc_bif_div_unbounded_range_runtime_fastpath(Backend))
     || Backend <- [jit_x86_64, jit_aarch64]
    ].

gc_bif_div_unbounded_range_runtime_fastpath(Backend) ->
    gc_bif_unbounded_range_runtime_fastpath(Backend, {erlang, 'div', 2}, {t_integer, any}).

%% Generated code calls a primitive with its number as an index in the table of the
%% target it runs on. jit.c asserts the size of this table, on each target.
primitive_numbers_match_native_interface_test() ->
    case erlang:system_info(machine) of
        "BEAM" -> primitive_numbers_check();
        _ -> ok
    end.

primitive_numbers_check() ->
    {ok, Header} = file:read_file(jit_header_path()),
    {ok, Primitives} = file:read_file(source_path("libs/jit/src/primitives.hrl")),
    {match, [Count]} = re:run(
        Header, "\n#define JIT_PRIMITIVES_COUNT (\\d+)\n", [{capture, all_but_first, list}]
    ),
    {match, Numbers} = re:run(
        Primitives, "\n-define\\(PRIM_\\w+, *(\\d+)\\)", [global, {capture, all_but_first, list}]
    ),
    Expected = lists:seq(0, list_to_integer(Count) - 1),
    ?assertEqual(Expected, [list_to_integer(N) || [N] <- Numbers]),
    ?assertEqual(Expected, [I || {I, _} <- native_interface_members(Header)]).

%% The version that the compiler writes in native code is the only one that the
%% virtual machine of the same sources accepts.
format_version_matches_header_test() ->
    case erlang:system_info(machine) of
        "BEAM" -> format_version_check();
        _ -> ok
    end.

format_version_check() ->
    {ok, Header} = file:read_file(jit_header_path()),
    {match, [Version]} = re:run(
        Header, "\n#define JIT_FORMAT_VERSION (\\d+)\n", [{capture, all_but_first, list}]
    ),
    ?assertEqual(?JIT_FORMAT_VERSION, list_to_integer(Version)).

%% jit_wasm32:primitive_returns_void/1 has to agree with the C
%% ModuleNativeInterface, member for member: wasm call_indirect carries the
%% signature, so calling a void primitive through the i32-returning type traps
%% the whole generated module at runtime with "null function or function
%% signature mismatch". Four receive-marker primitives were added to the C
%% interface and not to that table, which broke every wasm32 JIT run for six
%% weeks without any build failing.
wasm32_void_primitives_match_native_interface_test() ->
    case erlang:system_info(machine) of
        "BEAM" ->
            %% Reads the C header with filelib/re, which AtomVM does not have.
            wasm32_void_primitives_check();
        _ ->
            ok
    end.

wasm32_void_primitives_check() ->
    {ok, Header} = file:read_file(jit_header_path()),
    Members = native_interface_members(Header),
    ?assert(length(Members) > 50),
    Expected = [I || {I, <<"void">>} <- Members],
    Actual = [I || {I, _} <- Members, jit_wasm32:primitive_returns_void(I)],
    ?assertEqual(Expected, Actual).

%% Nothing tells primitives which module calls them on aarch64 and x86_64: generated
%% code gives its own to those that have it as a parameter (MODP_ in jit.h), before
%% the others.
primitives_with_module_match_native_interface_test() ->
    case erlang:system_info(machine) of
        "BEAM" -> primitives_with_module_check();
        _ -> ok
    end.

primitives_with_module_check() ->
    {ok, Header} = file:read_file(jit_header_path()),
    Members = native_interface_members(Header),
    {match, Matches} = re:run(
        native_interface_body(Header), "\\(\\*\\w+\\)\\(([^;]*)\\);", [
            global, {capture, all_but_first, binary}
        ]
    ),
    Parameters = [P || [P] <- Matches],
    ?assertEqual(length(Members), length(Parameters)),
    Expected = [
        I
     || {I, P} <- lists:zip(lists:seq(0, length(Parameters) - 1), Parameters),
        re:run(P, "MODP_|CTX_JS_MOD_PARAMS") =/= nomatch
    ],
    ?assert(length(Expected) > 10),
    [
        ?assertEqual({Backend, Expected}, {Backend, [I || {I, _} <- Members, GetsModule(I)]})
     || {Backend, GetsModule} <- [
            {jit_aarch64, fun aarch64_primitive_gets_module/1},
            {jit_x86_64, fun x86_64_primitive_gets_module/1}
        ]
    ].

%% The check that jit_tests_common makes on the dumps of other tests
wrong_branch_targets_test() ->
    case erlang:system_info(machine) of
        "BEAM" -> wrong_branch_targets_check();
        _ -> ok
    end.

wrong_branch_targets_check() ->
    X86 = <<
        "   0:	74 03                	je     0x5\n"
        "   2:	75 04                	jne    0x8\n"
        "   4:	48 8d 05 f8 ff ff ff 	lea    -0x8(%rip),%rax        # 0x3\n"
        "   b:	e8 f0 ff ff ff       	call   0x0\n"
        "  10:	eb fe                	jmp    0x10"
    >>,
    ?assertEqual(
        [
            {"0", "je     0x5"},
            {"2", "jne    0x8"},
            {"4", "lea    -0x8(%rip),%rax        # 0x3"}
        ],
        jit_tests_common:wrong_branch_targets(x86_64, X86)
    ),
    AArch64 = <<
        "   0:	54000040 	b.eq	0x8\n"
        "   4:	5000003e 	adr	x30, 0xa\n"
        "   8:	3707ffc7 	tbnz	w7, #0, 0x0\n"
        "   c:	30ffffbe 	adr	x30, 0x1\n"
        "  10:	d503201f 	nop"
    >>,
    ?assertEqual(
        [{"4", "adr\tx30, 0xa"}],
        jit_tests_common:wrong_branch_targets(aarch64, AArch64)
    ).

%% The loader makes the slots of imported functions point into the code of
%% import_stubs/1, with offsets that are in jit.h.
import_stubs_match_offsets_test() ->
    case erlang:system_info(machine) of
        "BEAM" -> import_stubs_check();
        _ -> ok
    end.

import_stubs_check() ->
    {ok, Header} = file:read_file(jit_header_path()),
    Names = ["NIF_CALL", "NIF_TAIL_CALL", "IMPORT_CALL", "IMPORT_TAIL_CALL"],
    AArch64Variant = jit_tests_common:variant(jit_aarch64),
    AArch64 = [
        jit_aarch64_asm:stp(r1, r30, {sp, -16}, '!'),
        jit_aarch64_asm:ldr_w(r3, {r2, 0}),
        jit_aarch64_asm:mov(r2, 0),
        jit_aarch64_asm:mov(r3, ?NIF_NOT_CALLED)
    ],
    [
        begin
            [_, AfterTarget] = binary:split(
                Header, <<"#define JIT_ARCH_TARGET ", Target/binary, "\n">>
            ),
            %% With two definitions, the second one is for the VM that is built with
            %% AVM_JIT_POISON_X_REGS
            [Definitions, _] = binary:split(AfterTarget, <<"\n#endif">>),
            State = Backend:import_stubs(
                Backend:set_constants_counts(
                    Backend:new(Variant, jit_stream_binary, jit_stream_binary:new(0)),
                    {2, 3, 1}
                )
            ),
            Code = Backend:stream(State),
            [
                begin
                    {match, Offsets} = re:run(
                        Definitions,
                        "\n#define JIT_" ++ Name ++ "_STUB_OFFSET (\\d+)",
                        [global, {capture, all_but_first, list}]
                    ),
                    Offset =
                        case Variant band ?JIT_VARIANT_POISON_X_REGS of
                            0 -> hd(hd(Offsets));
                            _ -> hd(lists:last(Offsets))
                        end,
                    ?assertEqual(
                        {Backend, Variant, Name, First},
                        {Backend, Variant, Name,
                            binary:part(Code, list_to_integer(Offset), byte_size(First))}
                    )
                end
             || {Name, First} <- lists:zip(Names, FirstInstructions)
            ]
        end
     || {Backend, Variant, Target, FirstInstructions} <- [
            {jit_aarch64, AArch64Variant, <<"JIT_ARCH_AARCH64">>, AArch64},
            {jit_aarch64, AArch64Variant bor ?JIT_VARIANT_POISON_X_REGS, <<"JIT_ARCH_AARCH64">>,
                AArch64},
            {jit_x86_64, ?JIT_VARIANT_PIC, <<"JIT_ARCH_X86_64">>, [
                jit_x86_64_asm:movq({16#E0, r14}, rcx),
                jit_x86_64_asm:movslq({-4, rsi}, rax),
                jit_x86_64_asm:xorl(rsi, rsi),
                jit_x86_64_asm:movl(?NIF_NOT_CALLED, rdx)
            ]}
        ]
    ].

%% On x86_64, the exits for errors, at the end of a module, share the code that calls the
%% primitive: they are read here as they are run. Each must get there, with two jumps at
%% most, and give the offset of the instruction that fails, which is here the first one of
%% a line, in the first function, in the last one, and in those in between.
x86_64_error_exits_test() ->
    FunctionsCount = 100,
    Lines = lists:seq(1, FunctionsCount),
    %% In each function: label, line, x[2] = x[0] + x[1], return
    Opcodes = <<
        <<?OP_LABEL, (compact_literal(N))/binary, ?OP_LINE, (compact_literal(N))/binary,
            ?OP_GC_BIF2, 16#05, 16#20, 16#00, 16#03, 16#13, 16#23,
            ?OP_RETURN>>
     || N <- Lines
    >>,
    Stream = jit_tests_common:compile_chunk(
        jit_x86_64,
        <<16:32, 0:32, 0:32, FunctionsCount:32, FunctionsCount:32, Opcodes/binary,
            ?OP_INT_CALL_END>>,
        fun(_) -> undefined end,
        fun(_) -> undefined end,
        fun(_) -> any end,
        fun(0) -> {erlang, '+', 2} end,
        fun(_) -> false end
    ),
    <<InfoSize:32, _:InfoSize/binary, Code/binary>> = Stream,
    %% The first exit is just before the shared code
    [FirstExit] = [
        Offset
     || Offset <- lists:seq(0, byte_size(Code) - 15),
        is_x86_64_exit_with_shared_code(binary:part(Code, Offset, 15))
    ],
    {SharedOffset, Exits} = x86_64_read_exits(Code, FirstExit, undefined, []),
    LinesTable = x86_64_lines_table(Code),
    ?assertEqual(Lines, [Line || {Line, _} <- LinesTable]),
    ?assertEqual(
        [Offset || {_, Offset} <- LinesTable], lists:sort([Site || {Site, _, _} <- Exits])
    ),
    Jumps = #{Offset => Target || {_, Offset, Target} <- Exits, Target =/= shared},
    Counts = [count_jumps(Target, SharedOffset, Jumps, 1) || Target <- maps:values(Jumps)],
    ?assertEqual([1, 2], lists:usort(Counts)).

%% mov $site, %eax; lea start(%rip), %r11; add %r11, %rax
is_x86_64_exit_with_shared_code(
    <<16#B8, _:32, 16#4C, 16#8D, 16#1D, _:32, 16#4C, 16#01, 16#D8>>
) ->
    true;
is_x86_64_exit_with_shared_code(_) ->
    false.

%% Return the offset of the shared code, and the site, the offset of the jump and its
%% target for each exit
x86_64_read_exits(Code, Offset, SharedOffset, Acc) ->
    <<_:Offset/binary, Exit/binary>> = Code,
    case Exit of
        <<16#B8, Site:32/little, 16#4C, 16#8D, 16#1D, Distance:32/little-signed, 16#4C, 16#01,
            16#D8, Shared/binary>> ->
            undefined = SharedOffset,
            ?assertEqual(0, Offset + 5 + 7 + Distance),
            {JumpToPrimitive, Size} = binary:match(
                Shared, jit_x86_64_asm:jmpq({?PRIM_HANDLE_ERROR * 8, rbx})
            ),
            x86_64_read_exits(Code, Offset + 15 + JumpToPrimitive + Size, Offset + 5, [
                {Site, Offset + 5, shared} | Acc
            ]);
        <<16#B8, Site:32/little, 16#EB, Distance:8/signed, _/binary>> ->
            x86_64_read_exits(Code, Offset + 7, SharedOffset, [
                {Site, Offset + 5, Offset + 7 + Distance} | Acc
            ]);
        <<16#B8, Site:32/little, 16#E9, Distance:32/little-signed, _/binary>> ->
            x86_64_read_exits(Code, Offset + 10, SharedOffset, [
                {Site, Offset + 5, Offset + 10 + Distance} | Acc
            ]);
        _ ->
            {SharedOffset, Acc}
    end.

%% Every jump lands on the shared code or on the jump of another exit
count_jumps(SharedOffset, SharedOffset, _Jumps, Count) ->
    Count;
count_jumps(Offset, SharedOffset, Jumps, Count) ->
    count_jumps(map_get(Offset, Jumps), SharedOffset, Jumps, Count + 1).

%% The first jump of the jump table goes to code that returns the address of the tables
x86_64_lines_table(<<16#E9, Distance:32/little-signed, _/binary>> = Code) ->
    Offset = 5 + Distance,
    <<_:Offset/binary, 16#48, 16#8D, 16#05, 1:32/little, 16#C3, LabelsCount:16, Tables/binary>> =
        Code,
    LabelsSize = LabelsCount * 6,
    <<_:LabelsSize/binary, LinesCount:16, AfterCount/binary>> = Tables,
    LinesTable = binary:part(AfterCount, 0, LinesCount * 6),
    [{Line, LineOffset} || <<Line:16, LineOffset:32>> <= LinesTable].

%% Whether the code of a call loads the address of the module to r0 first
aarch64_primitive_gets_module(Primitive) ->
    State0 = jit_aarch64:new(
        jit_tests_common:variant(jit_aarch64), jit_stream_binary, jit_stream_binary:new(0)
    ),
    %% The numbers of live registers are some of the arguments
    State1 = jit_aarch64:call_primitive_last(State0, Primitive, [ctx, jit_state, 0, 0, 0, 0]),
    LoadModule = jit_aarch64_asm:ldr_literal(
        r0, jit_constants:code_module_offset(module, 8) - 4
    ),
    <<_LoadPrimitive:4/binary, First:4/binary, _/binary>> = jit_aarch64:stream(State1),
    First =:= LoadModule.

%% Same, to rdi
x86_64_primitive_gets_module(Primitive) ->
    State0 = jit_x86_64:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    State1 = jit_x86_64:call_primitive_last(State0, Primitive, [ctx, jit_state]),
    LoadModule = jit_x86_64_asm:movq(
        {rip, jit_constants:code_module_offset(module, 8) - 7}, rdi
    ),
    binary:longest_common_prefix([LoadModule, jit_x86_64:stream(State1)]) =:=
        byte_size(LoadModule).

%% The struct member list, as {Index, ReturnType}, in declaration order --
%% which is the primitive numbering in jit/src/primitives.hrl.
native_interface_members(Header) ->
    case
        re:run(native_interface_body(Header), "\n\\s*([A-Za-z_][\\w \\*]*?)\\s*\\(\\*\\w+\\)\\(", [
            global, {capture, all_but_first, binary}
        ])
    of
        {match, Matches} ->
            lists:zip(
                lists:seq(0, length(Matches) - 1),
                [string:trim(Ret) || [Ret] <- Matches]
            );
        nomatch ->
            []
    end.

native_interface_body(Header) ->
    [Body | _] = binary:split(
        element(2, split_after(Header, <<"struct ModuleNativeInterface\n{">>)), <<"\n};">>
    ),
    Body.

split_after(Bin, Needle) ->
    case binary:split(Bin, Needle) of
        [_, After] -> {ok, After};
        [_] -> {error, not_found}
    end.

%% The header of the source tree of this file, wherever the test runs. The other
%% paths are for a file that was compiled without its path. Not finding any is a
%% failure: nothing would be checked.
jit_header_path() ->
    source_path("src/libAtomVM/jit.h").

source_path(File) ->
    SourceTree = filename:join([filename:dirname(?FILE), "..", "..", ".."]),
    Candidates = [
        filename:join(Dir, File)
     || Dir <- [SourceTree, ".", "..", "../..", "../../.."]
    ],
    case [P || P <- Candidates, filelib:is_regular(P)] of
        [Path | _] -> Path;
        [] -> error({not_found, Candidates})
    end.

%% `/=' must inline the same small-integer fast path `==' does. Both test the
%% same two tags and then compare tagged words; only the branch polarity and
%% the comparator mask differ, so the two emissions must be the same size.
%% Before this was fixed, `/=' always called the C comparator, which cost a
%% call per guard in ordinary pattern-matching code (estone's pat_loop3).
is_not_equal_inlines_like_is_equal_test_() ->
    [
        ?_assertEqual(
            byte_size(compare_op_code(Backend, ?OP_IS_EQUAL)),
            byte_size(compare_op_code(Backend, ?OP_IS_NOT_EQUAL))
        )
     || Backend <- [jit_x86_64, jit_aarch64]
    ].

%% <op> fail=0, x[0], x[1]; untyped.
compare_op_code(Backend, Opcode) ->
    Chunk = <<16:32, 0:32, 125:32, 1:32, 1:32, 1, 16#10, Opcode, 16#05, 16#03, 16#13, 3>>,
    jit_tests_common:compile_chunk(
        Backend,
        Chunk,
        fun(_) -> undefined end,
        fun(_) -> undefined end,
        fun(_) -> any end,
        fun(_) -> {erlang, '==', 2} end,
        fun(_) -> false end
    ).

%% `X div 2^k' / `X rem 2^k' with a literal divisor and an UNTYPED dividend
%% must not emit a hardware divide. The runtime small-integer fast path
%% strength-reduces a power-of-two divisor to shifts with a sign correction
%% (Erlang truncates toward zero), which is worth having on every backend and
%% is worth a lot on x86_64, where a 64-bit idiv costs tens of cycles and is
%% bracketed by a push/pop of rdx. A non-power-of-two divisor still divides:
%% that is the control proving these assertions can fail.
gc_bif_divrem_pow2_literal_no_hardware_divide_test_() ->
    [
        ?_test(divrem_pow2_no_hardware_divide(Backend, Op, Divisor))
     || Backend <- [jit_x86_64, jit_aarch64],
        Op <- ['div', 'rem'],
        Divisor <- [2, 4, 8]
    ] ++
        [
            ?_test(divrem_non_pow2_still_divides(Backend, Op))
         || Backend <- [jit_x86_64, jit_aarch64], Op <- ['div', 'rem']
        ].

%% Same strength reduction when the dividend's type is known but its range
%% spans negatives: the sign correction makes the shift form valid there too,
%% and knowing the operand is an integer must not produce worse code than not
%% knowing it (it used to emit the hardware divide).
gc_bif_divrem_pow2_signed_range_no_hardware_divide_test_() ->
    [
        ?_test(divrem_pow2_signed_range_no_hardware_divide(Backend, Op, Divisor))
     || Backend <- [jit_x86_64, jit_aarch64],
        Op <- ['div', 'rem'],
        Divisor <- [2, 8]
    ].

divrem_pow2_signed_range_no_hardware_divide(Backend, Op, Divisor) ->
    Code = divrem_literal_code(Backend, Op, Divisor, {t_integer, {-100, 100}}),
    ?assertEqual(false, has_hardware_divide(Backend, Code)).

divrem_pow2_no_hardware_divide(Backend, Op, Divisor) ->
    Code = divrem_literal_code(Backend, Op, Divisor),
    ?assertEqual(false, has_hardware_divide(Backend, Code)).

divrem_non_pow2_still_divides(Backend, Op) ->
    Code = divrem_literal_code(Backend, Op, 3),
    ?assertEqual(true, has_hardware_divide(Backend, Code)).

%% gc_bif2 fail=0 live=2 bif=0, x[0], int Divisor, x[1]; untyped.
divrem_literal_code(Backend, Op, Divisor) ->
    Chunk =
        <<16:32, 0:32, 125:32, 1:32, 1:32, 1, 16#10, 125, 16#05, 16#20, 16#00, 16#03,
            ((Divisor bsl 4) bor 1), 16#13, 3>>,
    divrem_literal_code(Backend, Op, Chunk, fun(_) -> any end).

%% Same site with the dividend carrying a type (typed register, type index 1).
divrem_literal_code(Backend, Op, Divisor, Type) when is_integer(Divisor) ->
    Chunk =
        <<16:32, 0:32, 125:32, 1:32, 1:32, 1, 16#10, 125, 16#05, 16#20, 16#00, 16#57, 16#03, 16#10,
            ((Divisor bsl 4) bor 1), 16#13, 3>>,
    divrem_literal_code(Backend, Op, Chunk, fun(1) -> Type end);
divrem_literal_code(Backend, Op, Chunk, TypeResolver) ->
    jit_tests_common:compile_chunk(
        Backend,
        Chunk,
        fun(_) -> undefined end,
        fun(_) -> undefined end,
        TypeResolver,
        fun(0) -> {erlang, Op, 2} end,
        fun(_) -> false end
    ).

%% x86_64 signs-extends into rdx:rax with cqo before idiv; aarch64 emits sdiv
%% (msub for rem, which follows an sdiv).
has_hardware_divide(jit_x86_64, Code) ->
    binary:match(Code, jit_x86_64_asm:cqo()) =/= nomatch;
has_hardware_divide(jit_aarch64, Code) ->
    aarch64_has_sdiv(Code).

aarch64_has_sdiv(<<Word:32/little, Rest/binary>>) ->
    case Word band 16#FFE0FC00 of
        16#9AC00C00 -> true;
        _ -> aarch64_has_sdiv(Rest)
    end;
aarch64_has_sdiv(_) ->
    false.

gc_bif_add_unbounded_range_runtime_fastpath(Backend) ->
    gc_bif_unbounded_range_runtime_fastpath(Backend, {erlang, '+', 2}, {t_integer, {0, '+inf'}}).

gc_bif_unbounded_range_runtime_fastpath(Backend, MFA, Type) ->
    TypedChunk =
        <<16:32, 0:32, 125:32, 1:32, 1:32,
            %% label 1
            1, 16#10,
            %% gc_bif2 fail=0 live=2 bif=0, typed x[0] (type 1), int 2, x[1]
            125, 16#05, 16#20, 16#00, 16#57, 16#03, 16#10, 16#21, 16#13,
            %% int_call_end
            3>>,
    UntypedChunk =
        <<16:32, 0:32, 125:32, 1:32, 1:32, 1, 16#10, 125, 16#05, 16#20, 16#00, 16#03, 16#21, 16#13,
            3>>,
    ImportResolver = fun(0) -> MFA end,
    TypedCode = jit_tests_common:compile_chunk(
        Backend,
        TypedChunk,
        fun(_) -> undefined end,
        fun(_) -> undefined end,
        fun(1) -> Type end,
        ImportResolver,
        fun(_) -> false end
    ),
    UntypedCode = jit_tests_common:compile_chunk(
        Backend,
        UntypedChunk,
        fun(_) -> undefined end,
        fun(_) -> undefined end,
        fun(_) -> any end,
        ImportResolver,
        fun(_) -> false end
    ),
    ?assertEqual(UntypedCode, TypedCode).

-define(PRECOMPILED_TARGETS, [
    "x86_64", "aarch64", "armv6m", "arm32", "riscv32", "riscv64", "xtensa"
]).

is_function2_typed_register_arity_test_() ->
    %% OP_IS_FUNCTION2 with the arity in a typed integer register (e.g.
    %% `f(F, N) when is_integer(N), N >= 0, is_function(F, N)`) makes jit.erl
    %% emit an '(int)' '!=' condition with a *register* right-hand side
    %% (the fun arity loaded from the boxed fun vs the arity register).
    %% Every backend must accept that condition form; this is a regression
    %% test for jit_aarch64 crashing with function_clause on it (hit by
    %% beam_ssa_type.beam from the OTP compiler application).
    case erlang:system_info(machine) of
        "ATOM" ->
            %% Compiling the reproducer needs the host toolchain
            %% (compile:file, os:cmd); covered on BEAM only.
            [];
        "BEAM" ->
            is_function2_typed_register_arity_tests()
    end.

is_function2_typed_register_arity_tests() ->
    precompiled_module_tests(
        "isfun2_typed",
        "-module(isfun2_typed).\n"
        "-export([check/2]).\n"
        "check(F, N) when is_integer(N), N >= 0, is_function(F, N) -> yes;\n"
        "check(_, _) -> no.\n",
        ?PRECOMPILED_TARGETS,
        fun(_Target, _BeamPath, _PrecompiledPath) -> ok end
    ).

%% Tests that precompile a module for targets, and give the target and the paths of the
%% module and of the precompiled one to a function that checks it. For BEAM only.
precompiled_module_tests(Name, Source, Targets, Check) ->
    {setup,
        fun() ->
            Dir = string:trim(os:cmd("mktemp -d")),
            SrcPath = filename:join(Dir, Name ++ ".erl"),
            ok = file:write_file(SrcPath, Source),
            {ok, _Module, BeamBin} = compile:file(SrcPath, [binary, return_errors]),
            BeamPath = filename:join(Dir, Name ++ ".beam"),
            ok = file:write_file(BeamPath, BeamBin),
            {Dir, BeamPath}
        end,
        fun({Dir, _}) ->
            os:cmd("rm -rf " ++ Dir)
        end,
        fun({Dir, BeamPath}) ->
            [
                {Target,
                    ?_test(begin
                        OutDir = filename:join(Dir, Target) ++ "/",
                        ok = filelib:ensure_path(OutDir),
                        ok = jit_precompile:compile(Target, OutDir, false, BeamPath),
                        Check(Target, BeamPath, OutDir ++ Name ++ ".beam")
                    end)}
             || Target <- Targets
            ]
        end}.

%% wasm32 has no DWARF support: see jit_wasm32_tests
-ifdef(JIT_DWARF).
-define(PRECOMPILED_TARGETS_WITHOUT_DWARF, []).
-else.
-define(PRECOMPILED_TARGETS_WITHOUT_DWARF, ["wasm32"]).
-endif.

%% The code of a precompiled module is the same as if it was compiled at run time, with a
%% header before it: offsets in the code and in its tables of labels and lines do not
%% count the header.
precompiled_code_after_header_test_() ->
    case erlang:system_info(machine) of
        "ATOM" ->
            [];
        "BEAM" ->
            precompiled_module_tests(
                "code_after_header",
                "-module(code_after_header).\n"
                "-export([f/1]).\n"
                "f(X) ->\n"
                "    g(X),\n"
                "    Y = g(X) + 1,\n"
                "    {Y, g(Y)}.\n"
                "g(X) ->\n"
                "    [lists:reverse(X)].\n",
                ["armv6m+thumb2" | ?PRECOMPILED_TARGETS] ++ ?PRECOMPILED_TARGETS_WITHOUT_DWARF,
                fun check_code_after_header/3
            )
    end.

check_code_after_header(Target, BeamPath, PrecompiledPath) ->
    [Arch | _] = string:split(Target, "+"),
    Backend = list_to_atom("jit_" ++ Arch),
    {ok, _, Chunks} = beam_lib:all_chunks(BeamPath),
    {ok, _, PrecompiledChunks} = beam_lib:all_chunks(PrecompiledPath),
    {_, CodeChunk} = lists:keyfind("Code", 1, Chunks),
    {_, AtomChunk} = lists:keyfind("AtU8", 1, Chunks),
    {_, ImportsChunk} = lists:keyfind("ImpT", 1, Chunks),
    TypesChunk =
        case lists:keyfind("Type", 1, Chunks) of
            {_, TypesChunk0} -> TypesChunk0;
            false -> <<>>
        end,
    {_, NativeChunk} = lists:keyfind("avmN", 1, PrecompiledChunks),
    <<InfoSize:32, Info:InfoSize/binary, NativeCode/binary>> = NativeChunk,
    <<_LabelsCount:32, _Version:16, 1:16, _Arch:16, Variant:16, _:32, AtomsCount:32,
        ImportsCount:32, LiteralsCount:32>> = Info,
    AtomResolver = jit_precompile:atom_resolver(AtomChunk),
    State0 = Backend:set_constants_counts(
        Backend:new(Variant, jit_stream_binary, jit_stream_binary:new(0)),
        {AtomsCount, ImportsCount, LiteralsCount}
    ),
    {_, State1} = jit:compile(
        CodeChunk,
        AtomResolver,
        fun(_) -> undefined end,
        jit_precompile:type_resolver(TypesChunk),
        jit_precompile:import_resolver(ImportsChunk, AtomResolver),
        fun(_) -> false end,
        fun(_) -> undefined end,
        Backend,
        State0
    ),
    ?assertEqual(Backend:stream(State1), NativeCode).

%% A v4 record type is encoded as BEAM_TYPE_TUPLE bor BEAM_TYPE_RECORD (bits
%% 11 and 12). Record matches -- the common is_tagged_tuple case -- must decode
%% to t_tuple so the boxed tag checks are elided; regression for treating the
%% record bit as `any'.
type_resolver_v4_record_is_tuple_test() ->
    %% v4 header: <<HasUnit:1, HasUpper:1, HasLower:1, TypeBits:13>>.
    Tuple = (1 bsl 11),
    Record = (1 bsl 11) bor (1 bsl 12),
    Chunk = <<4:32, 2:32, (0 bor Tuple):16, (0 bor Record):16>>,
    Resolver = jit_precompile:type_resolver(Chunk),
    ?assertEqual(t_tuple, Resolver(0)),
    ?assertEqual(t_tuple, Resolver(1)).

%% jit.erl calls MMod:get_vm_record_type/2 and MMod:set_vm_record_type/3
%% unconditionally on the OTP-29 native-record opcodes (no function_exported
%% guard), so a backend missing them crashes with undef when compiling any
%% module carrying a Recs chunk -- which is exactly what happened to xtensa.
%% Every backend must implement the pair, and the type recorded for a VM
%% register must read back, except on wasm32: it does not track writes to VM
%% registers, so a recorded type could outlive the value and is not kept.
backends_track_record_types_test_() ->
    [
        {atom_to_list(Backend), fun() ->
            State0 = Backend:new(
                jit_tests_common:variant(Backend), jit_stream_binary, jit_stream_binary:new(0)
            ),
            ?assertEqual(undefined, Backend:get_vm_record_type(State0, {x_reg, 0})),
            Info = #{index => 3, fields => [a, b], is_exported => false},
            State1 = Backend:set_vm_record_type(State0, {x_reg, 0}, Info),
            Expected =
                case Backend of
                    jit_wasm32 -> undefined;
                    _ -> Info
                end,
            ?assertEqual(Expected, Backend:get_vm_record_type(State1, {x_reg, 0})),
            ?assertEqual(undefined, Backend:get_vm_record_type(State1, {x_reg, 1}))
        end}
     || Backend <- [
            jit_x86_64,
            jit_aarch64,
            jit_arm32,
            jit_armv6m,
            jit_riscv32,
            jit_riscv64,
            jit_wasm32,
            jit_xtensa
        ]
    ].

%% Trimming the stack renumbers the y registers: whatever a backend remembered
%% about {y_reg, N} describes another slot afterwards, so reading {y_reg, N}
%% again must reload it. Two registers are cached, as some backends use the first
%% free one to compute the new stack pointer. wasm32 is left out: it does not
%% cache VM registers nor track their types.
backends_forget_y_regs_on_trim_test_() ->
    [
        {atom_to_list(Backend), fun() ->
            State0 = Backend:new(
                jit_tests_common:variant(Backend), jit_stream_binary, jit_stream_binary:new(0)
            ),
            Info = #{index => 3, fields => [a, b], is_exported => false},
            State1 = Backend:set_vm_record_type(State0, {y_reg, 1}, Info),
            {State2, Reg1} = Backend:move_to_native_register(State1, {y_reg, 1}),
            {State3, Reg2} = Backend:move_to_native_register(State2, {y_reg, 2}),
            State4 = Backend:free_native_registers(State3, [Reg1, Reg2]),
            State5 = Backend:increment_sp(State4, 1),
            ?assertEqual(undefined, Backend:get_vm_record_type(State5, {y_reg, 1})),
            lists:foreach(
                fun(Y) ->
                    {State6, _Reg} = Backend:move_to_native_register(State5, {y_reg, Y}),
                    ?assert(Backend:offset(State6) > Backend:offset(State5))
                end,
                [1, 2]
            )
        end}
     || Backend <- [
            jit_x86_64,
            jit_aarch64,
            jit_arm32,
            jit_armv6m,
            jit_riscv32,
            jit_riscv64,
            jit_xtensa
        ]
    ].

%% OTP 27 (and 26) only: those releases emit the legacy binary construction
%% family (bs_add, bs_init_bits, bs_append, bs_put_*) in place of bs_create_bin
%% when a module is compiled with `no_bs_create_bin'; OTP 28+ never emit it.
%% AtomVM's own test_no_bs_create_bin is compiled that way on OTP =< 27, so a JIT
%% build on OTP 27 stops at the precompile step on any opcode of the family the
%% JIT does not implement -- hence this fixture, which is version independent.
%%
%% Synthetic chunk: label 1, bs_add {f,0} x0 x1 unit=1 -> x2, return, int_code_end.
%% (label operands are u-encoded, hence 16 for label 1 and 5 for {f,0})
-define(CODE_BS_ADD,
    <<0, 0, 0, 16, 0, 0, 0, 0, 0, 0, 0, 180, 0, 0, 0, 2, 0, 0, 0, 1, 1, 16, 111, 5, 3, 19, 16, 35,
        19, 3>>
).

bs_add_test_() ->
    [
        {atom_to_list(Backend), fun() ->
            Stream = compile_stream_for_backend(
                Backend, ?CODE_BS_ADD, <<0, 0, 0, 0>>, <<>>
            ),
            ?assert(byte_size(Stream) > 0)
        end}
     || Backend <- [
            jit_aarch64,
            jit_x86_64,
            jit_arm32,
            jit_armv6m,
            jit_riscv32,
            jit_riscv64,
            jit_xtensa
            %% wasm32 is excluded: it has no DWARF support and this suite is
            %% built with -DJIT_DWARF
        ]
    ].

%% Same family, next opcode: bs_init_bits allocates the binary the bs_put_*
%% opcodes then fill. Synthetic chunk: label 1,
%% bs_init_bits {f,0} x0 words=0 live=1 flags=0 -> x1, return, int_code_end.
-define(CODE_BS_INIT_BITS,
    <<0, 0, 0, 16, 0, 0, 0, 0, 0, 0, 0, 180, 0, 0, 0, 2, 0, 0, 0, 1, 1, 16, 137, 5, 3, 0, 16, 0, 19,
        19, 3>>
).

%% Same, with a literal size (33 bits: not byte aligned, so the result is wrapped
%% in a sub-binary), which takes the compile-time sizing path instead.
-define(CODE_BS_INIT_BITS_LITERAL,
    <<0, 0, 0, 16, 0, 0, 0, 0, 0, 0, 0, 180, 0, 0, 0, 2, 0, 0, 0, 1, 1, 16, 137, 5, 9, 33, 0, 16, 0,
        19, 19, 3>>
).

bs_init_bits_test_() ->
    [
        {atom_to_list(Backend) ++ " " ++ Label, fun() ->
            Stream = compile_stream_for_backend(Backend, Code, <<0, 0, 0, 0>>, <<>>),
            ?assert(byte_size(Stream) > 0)
        end}
     || {Label, Code} <- [
            {"dynamic size", ?CODE_BS_INIT_BITS},
            {"literal size", ?CODE_BS_INIT_BITS_LITERAL}
        ],
        Backend <- [
            jit_aarch64,
            jit_x86_64,
            jit_arm32,
            jit_armv6m,
            jit_riscv32,
            jit_riscv64,
            jit_xtensa
        ]
    ].

%% Same family: bs_put_integer writes a segment into the binary bs_init_bits
%% allocated, at ctx->bs_offset, and advances that offset. Synthetic chunk:
%% label 1, bs_init_bits {f,0} x0 words=0 live=1 flags=0 -> x1,
%% bs_put_integer {f,0} size=x2 unit=1 flags=0 src=x3, return, int_code_end.
-define(CODE_BS_PUT_INTEGER,
    <<0, 0, 0, 16, 0, 0, 0, 0, 0, 0, 0, 180, 0, 0, 0, 2, 0, 0, 0, 1, 1, 16, 137, 5, 3, 0, 16, 0, 19,
        89, 5, 35, 16, 0, 51, 19, 3>>
).

bs_put_integer_test_() ->
    [
        {atom_to_list(Backend), fun() ->
            Stream = compile_stream_for_backend(
                Backend, ?CODE_BS_PUT_INTEGER, <<0, 0, 0, 0>>, <<>>
            ),
            ?assert(byte_size(Stream) > 0)
        end}
     || Backend <- [
            jit_aarch64,
            jit_x86_64,
            jit_arm32,
            jit_armv6m,
            jit_riscv32,
            jit_riscv64,
            jit_xtensa
        ]
    ].

%% Same family: bs_put_string copies a literal from the module string table into
%% the binary at ctx->bs_offset. Synthetic chunk: label 1, bs_init_bits, then
%% bs_put_string size=2 offset=0, return, int_code_end.
-define(CODE_BS_PUT_STRING,
    <<0, 0, 0, 16, 0, 0, 0, 0, 0, 0, 0, 180, 0, 0, 0, 2, 0, 0, 0, 1, 1, 16, 137, 5, 3, 0, 16, 0, 19,
        92, 32, 0, 19, 3>>
).

bs_put_string_test_() ->
    [
        {atom_to_list(Backend), fun() ->
            Stream = compile_stream_for_backend(
                Backend, ?CODE_BS_PUT_STRING, <<0, 0, 0, 0>>, <<>>
            ),
            ?assert(byte_size(Stream) > 0)
        end}
     || Backend <- [
            jit_aarch64,
            jit_x86_64,
            jit_arm32,
            jit_armv6m,
            jit_riscv32,
            jit_riscv64,
            jit_xtensa
        ]
    ].

%% Same family: bs_put_float writes a float segment into the binary at
%% ctx->bs_offset. Synthetic chunk: label 1, bs_init_bits, then
%% bs_put_float {f,0} size=x2 unit=1 flags=0 src=x3, return, int_code_end.
-define(CODE_BS_PUT_FLOAT,
    <<0, 0, 0, 16, 0, 0, 0, 0, 0, 0, 0, 180, 0, 0, 0, 2, 0, 0, 0, 1, 1, 16, 137, 5, 3, 0, 16, 0, 19,
        91, 5, 35, 16, 0, 51, 19, 3>>
).

%% Same, with the size operand left as `nil', which the emulator reads as the
%% default 64 bits.
-define(CODE_BS_PUT_FLOAT_NIL_SIZE,
    <<0, 0, 0, 16, 0, 0, 0, 0, 0, 0, 0, 180, 0, 0, 0, 2, 0, 0, 0, 1, 1, 16, 137, 5, 3, 0, 16, 0, 19,
        91, 5, 2, 16, 0, 51, 19, 3>>
).

bs_put_float_test_() ->
    [
        {atom_to_list(Backend) ++ " " ++ Label, fun() ->
            Stream = compile_stream_for_backend(Backend, Code, <<0, 0, 0, 0>>, <<>>),
            ?assert(byte_size(Stream) > 0)
        end}
     || {Label, Code} <- [
            {"dynamic size", ?CODE_BS_PUT_FLOAT},
            {"nil size", ?CODE_BS_PUT_FLOAT_NIL_SIZE}
        ],
        Backend <- [
            jit_aarch64,
            jit_x86_64,
            jit_arm32,
            jit_armv6m,
            jit_riscv32,
            jit_riscv64,
            jit_xtensa
        ]
    ].

%% Same family: the utf opcodes. bs_utf8_size / bs_utf16_size size a code point
%% ahead of the matching put, and bs_put_utf8 / bs_put_utf16 / bs_put_utf32
%% encode it into the binary at ctx->bs_offset. Synthetic chunks: label 1,
%% bs_init_bits, then the opcode, return, int_code_end.
-define(CODE_BS_UTF8_SIZE,
    <<0, 0, 0, 16, 0, 0, 0, 0, 0, 0, 0, 180, 0, 0, 0, 2, 0, 0, 0, 1, 1, 16, 137, 5, 3, 0, 16, 0, 19,
        144, 5, 3, 35, 19, 3>>
).
-define(CODE_BS_UTF16_SIZE,
    <<0, 0, 0, 16, 0, 0, 0, 0, 0, 0, 0, 180, 0, 0, 0, 2, 0, 0, 0, 1, 1, 16, 137, 5, 3, 0, 16, 0, 19,
        146, 5, 3, 35, 19, 3>>
).
-define(CODE_BS_PUT_UTF8,
    <<0, 0, 0, 16, 0, 0, 0, 0, 0, 0, 0, 180, 0, 0, 0, 2, 0, 0, 0, 1, 1, 16, 137, 5, 3, 0, 16, 0, 19,
        145, 5, 0, 35, 19, 3>>
).
-define(CODE_BS_PUT_UTF16,
    <<0, 0, 0, 16, 0, 0, 0, 0, 0, 0, 0, 180, 0, 0, 0, 2, 0, 0, 0, 1, 1, 16, 137, 5, 3, 0, 16, 0, 19,
        147, 5, 0, 35, 19, 3>>
).
-define(CODE_BS_PUT_UTF32,
    <<0, 0, 0, 16, 0, 0, 0, 0, 0, 0, 0, 180, 0, 0, 0, 2, 0, 0, 0, 1, 1, 16, 137, 5, 3, 0, 16, 0, 19,
        148, 5, 0, 35, 19, 3>>
).

bs_utf_test_() ->
    [
        {atom_to_list(Backend) ++ " " ++ Label, fun() ->
            Stream = compile_stream_for_backend(Backend, Code, <<0, 0, 0, 0>>, <<>>),
            ?assert(byte_size(Stream) > 0)
        end}
     || {Label, Code} <- [
            {"bs_utf8_size", ?CODE_BS_UTF8_SIZE},
            {"bs_utf16_size", ?CODE_BS_UTF16_SIZE},
            {"bs_put_utf8", ?CODE_BS_PUT_UTF8},
            {"bs_put_utf16", ?CODE_BS_PUT_UTF16},
            {"bs_put_utf32", ?CODE_BS_PUT_UTF32}
        ],
        Backend <- [
            jit_aarch64,
            jit_x86_64,
            jit_arm32,
            jit_armv6m,
            jit_riscv32,
            jit_riscv64,
            jit_xtensa
        ]
    ].

%% Same family: bs_append and bs_private_append start a binary that carries over
%% the bits of an existing one. The two bs_append variants differ in whether the
%% source register is already covered by the live count, which decides whether it
%% has to be saved across the collection.
%% Synthetic chunk: label 1,
%% bs_append {f,0} size=x2 extra=0 live=1 unit=8 src=x0 flags=0 -> x1,
%% return, int_code_end.
-define(CODE_BS_APPEND,
    <<0, 0, 0, 16, 0, 0, 0, 0, 0, 0, 0, 180, 0, 0, 0, 2, 0, 0, 0, 1, 1, 16, 134, 5, 35, 0, 16, 128,
        3, 0, 19, 19, 3>>
).
%% Same, with the source in x2, past the live count, so it is saved and reloaded.
-define(CODE_BS_APPEND_SRC_ABOVE_LIVE,
    <<0, 0, 0, 16, 0, 0, 0, 0, 0, 0, 0, 180, 0, 0, 0, 2, 0, 0, 0, 1, 1, 16, 134, 5, 51, 0, 16, 128,
        35, 0, 19, 19, 3>>
).
%% bs_private_append {f,0} size=x2 unit=8 src=x0 flags=0 -> x1.
-define(CODE_BS_PRIVATE_APPEND,
    <<0, 0, 0, 16, 0, 0, 0, 0, 0, 0, 0, 180, 0, 0, 0, 2, 0, 0, 0, 1, 1, 16, 135, 5, 35, 128, 3, 0,
        19, 19, 3>>
).
%% Same, with a literal size, which folds the negative-size check away.
-define(CODE_BS_PRIVATE_APPEND_LITERAL,
    <<0, 0, 0, 16, 0, 0, 0, 0, 0, 0, 0, 180, 0, 0, 0, 2, 0, 0, 0, 1, 1, 16, 135, 5, 9, 8, 128, 3, 0,
        19, 19, 3>>
).

bs_append_test_() ->
    [
        {atom_to_list(Backend) ++ " " ++ Label, fun() ->
            Stream = compile_stream_for_backend(Backend, Code, <<0, 0, 0, 0>>, <<>>),
            ?assert(byte_size(Stream) > 0)
        end}
     || {Label, Code} <- [
            {"bs_append", ?CODE_BS_APPEND},
            {"bs_append src above live", ?CODE_BS_APPEND_SRC_ABOVE_LIVE},
            {"bs_private_append", ?CODE_BS_PRIVATE_APPEND},
            {"bs_private_append literal size", ?CODE_BS_PRIVATE_APPEND_LITERAL}
        ],
        Backend <- [
            jit_aarch64,
            jit_x86_64,
            jit_arm32,
            jit_armv6m,
            jit_riscv32,
            jit_riscv64,
            jit_xtensa
        ]
    ].

%% Same family: bs_put_binary copies a bitstring segment into the binary at
%% ctx->bs_offset. Synthetic chunk: label 1, bs_init_bits, then
%% bs_put_binary {f,0} size=8 unit=1 flags=0 src=x2, return, int_code_end.
-define(CODE_BS_PUT_BINARY,
    <<0, 0, 0, 16, 0, 0, 0, 0, 0, 0, 0, 180, 0, 0, 0, 2, 0, 0, 0, 1, 1, 16, 137, 5, 3, 0, 16, 0, 19,
        90, 5, 9, 8, 16, 0, 35, 19, 3>>
).

bs_put_binary_test_() ->
    [
        {atom_to_list(Backend), fun() ->
            Stream = compile_stream_for_backend(
                Backend, ?CODE_BS_PUT_BINARY, <<0, 0, 0, 0>>, <<>>
            ),
            ?assert(byte_size(Stream) > 0)
        end}
     || Backend <- [
            jit_aarch64,
            jit_x86_64,
            jit_arm32,
            jit_armv6m,
            jit_riscv32,
            jit_riscv64,
            jit_xtensa
        ]
    ].

%% Where the address to return to is depends on whether the function has a
%% stack frame. Synthetic chunk of a function of arity 0, with two labels;
%% call 0 {f,2} needs a frame, and return needs no frame.
-define(CODE_FUNCTION(Body),
    <<0, 0, 0, 16, 0, 0, 0, 0, 0, 0, 0, 180, 0, 0, 0, 3, 0, 0, 0, 1, 1, 16, 2, 18, 34, 0, 1, 32,
        Body/binary, 3>>
).

%% The atoms that func_info names, the module and the function: a compiler built
%% with JIT_DWARF resolves the second one.
-define(ATOMS_FUNCTION, <<-2:32/signed, 16#40, "test", 16#10, "f">>).

compile_function(Body) ->
    compile_stream_for_backend(jit_x86_64, ?CODE_FUNCTION(Body), ?ATOMS_FUNCTION, <<>>).

%% Code that is compiled at run time is the same as the one that is compiled before:
%% compile_chunk/7 compares both. The wasm32 backend has no debug information.
-ifdef(JIT_DWARF).
-define(IN_PLACE_BACKENDS, [
    jit_aarch64, jit_arm32, jit_armv6m, jit_riscv32, jit_riscv64, jit_x86_64, jit_xtensa
]).
-else.
-define(IN_PLACE_BACKENDS, [
    jit_aarch64,
    jit_arm32,
    jit_armv6m,
    jit_riscv32,
    jit_riscv64,
    jit_wasm32,
    jit_x86_64,
    jit_xtensa
]).
-endif.

%% allocate 0 1, call_ext 1 0, call_fun 1, call 1 1, call_ext_last 1 0 0
calls_in_place_test_() ->
    in_place_tests(<<12, 0, 16, 7, 16, 0, 75, 16, 4, 16, 21, 8, 16, 0, 0>>).

%% Decoding an extended register, like x17 here, emits code: the compiler must not
%% do it for the instructions that it looks at but does not fuse with the current
%% one. In each function, the last instruction before return is one of these.
extended_register_not_fused_in_place_test_() ->
    IsTaggedTuple = <<159, 21, 16#53, 16#20, 16#12>>,
    IsTuple = <<57, 21, 16#53>>,
    TestArity = <<58, 21, 16#53, 16#20>>,
    TestArityX17 = <<58, 21, 16#0B, 17, 16#20>>,
    GetElement = <<66, 16#53, 16#00, 16#13>>,
    GetElementX17 = <<66, 16#0B, 17, 16#10, 16#03>>,
    GetElementX17X17 = <<66, 16#0B, 17, 16#10, 16#0B, 17>>,
    GetElementX3X17 = <<66, 16#33, 16#10, 16#0B, 17>>,
    IsTupleX17 = <<57, 21, 16#0B, 17>>,
    [
        in_place_tests(<<Body/binary, 19>>)
     || Body <- [
            <<IsTaggedTuple/binary, GetElementX17/binary>>,
            <<IsTaggedTuple/binary, GetElement/binary, GetElementX17/binary>>,
            <<IsTuple/binary, TestArityX17/binary>>,
            <<IsTuple/binary, TestArity/binary, GetElementX17/binary>>,
            <<GetElement/binary, GetElementX17/binary>>,
            <<IsTaggedTuple/binary, GetElementX3X17/binary>>,
            <<IsTuple/binary, TestArity/binary, GetElementX3X17/binary>>,
            <<GetElement/binary, GetElementX3X17/binary>>,
            % Here x17 is not the same tuple after the first get_tuple_element
            <<GetElementX17X17/binary, GetElementX17/binary>>,
            <<IsTupleX17/binary, TestArityX17/binary, GetElementX17X17/binary,
                GetElementX17/binary>>
        ]
    ].

-define(ATOMS_BS_MATCH, <<-3:32/signed, 16#40, "test", 16#10, "f", 16#30, "=:=">>).

%% {bs_match,{f,1},{x,0},{commands,[{'=:=',nil,Size,Literal}, ...]}}
bs_match_literals(Literals) ->
    Commands = <<
        case Size of
            31 -> <<16#32, 16#02, 16#08, Size, 16#58, Literal:32>>;
            _ -> <<16#32, 16#02, 16#08, Size, 16#D8, Literal:64>>
        end
     || {Size, Literal} <- Literals
    >>,
    <<182, 21, 16#03, 16#17, (length(Literals) bsl 6), Commands/binary, 19>>.

%% The literal is an immediate integer or not on 32 bits, and so are the bits that
%% are compared with it: these are only read from memory if they are boxed.
bs_match_literal_in_place_test_() ->
    [
        in_place_tests(bs_match_literals([{31, Literal}]), ?ATOMS_BS_MATCH)
     || Literal <- [16#7FFFFFF, 16#8000000, 16#7FFFFFFF]
    ].

%% The OTP compiler splits literals in groups of 31 bits: larger ones are matched
%% as if it did.
bs_match_large_literal_test_() ->
    [
        {
            atom_to_list(Backend),
            ?_assertEqual(
                compile_in_place(
                    Backend, bs_match_literals([{31, High}, {31, Low}]), ?ATOMS_BS_MATCH
                ),
                compile_in_place(
                    Backend, bs_match_literals([{62, High bsl 31 bor Low}]), ?ATOMS_BS_MATCH
                )
            )
        }
     || Backend <- ?IN_PLACE_BACKENDS,
        {High, Low} <- [{16#7FFFFFFF, 16#7FFFFFFF}, {16#1000000, 16#1000001}]
    ].

% The address of an extended register is in a native register when an element of
% the tuple is written there: these are too many for all to be computed first.
many_extended_registers_test_() ->
    IsTaggedTuple = <<159, 21, 16#53, 16#A0, 16#12>>,
    IsTuple = <<57, 21, 16#53>>,
    TestArity = <<58, 21, 16#53, 16#A0>>,
    TestArityOtherLabel = <<58, 37, 16#53, 16#A0>>,
    GetElement = <<66, 16#53, 16#00, 16#13>>,
    GetElements = <<
        <<66, 16#53, (Element bsl 4), 16#0B, (15 + Element)>>
     || Element <- lists:seq(1, 9)
    >>,
    [
        in_place_tests(<<Body/binary, GetElements/binary, 19>>)
     || Body <- [
            IsTaggedTuple,
            <<IsTuple/binary, TestArity/binary>>,
            <<IsTuple/binary, TestArityOtherLabel/binary>>,
            GetElement,
            <<>>
        ]
    ].

many_extended_registers_run_test() ->
    Tuple = list_to_tuple(lists:seq(0, 35)),
    ?assertEqual(ok, elements_to_x35(?MODULE:opaque(Tuple))).

elements_to_x35(
    {X0, X1, X2, X3, X4, X5, X6, X7, X8, X9, X10, X11, X12, X13, X14, X15, X16, X17, X18, X19, X20,
        X21, X22, X23, X24, X25, X26, X27, X28, X29, X30, X31, X32, X33, X34, X35}
) ->
    all_x35(
        X0,
        X1,
        X2,
        X3,
        X4,
        X5,
        X6,
        X7,
        X8,
        X9,
        X10,
        X11,
        X12,
        X13,
        X14,
        X15,
        X16,
        X17,
        X18,
        X19,
        X20,
        X21,
        X22,
        X23,
        X24,
        X25,
        X26,
        X27,
        X28,
        X29,
        X30,
        X31,
        X32,
        X33,
        X34,
        X35
    ).

all_x35(
    0,
    1,
    2,
    3,
    4,
    5,
    6,
    7,
    8,
    9,
    10,
    11,
    12,
    13,
    14,
    15,
    16,
    17,
    18,
    19,
    20,
    21,
    22,
    23,
    24,
    25,
    26,
    27,
    28,
    29,
    30,
    31,
    32,
    33,
    34,
    35
) ->
    ok.

%% The layout of the record is known, and the field is in it or not: if not, the
%% instruction is compiled as if the layout was not known. The compiler of OTP
%% refuses this for the records of the module, which are the ones it is known for.
get_record_field_in_place_test_() ->
    Atoms = <<
        -5:32/signed, 16#40, "test", 16#10, "f", 16#30, "rec", 16#50, "field", 16#50, "other"
    >>,
    RecordResolver = fun(rec) -> #{fields => [field]} end,
    % {is_native_record,{f,1},{x,5},{atom,test},{atom,rec}}
    IsNativeRecord = <<187, 21, 16#53, 16#12, 16#32>>,
    [
        in_place_tests(
            % {get_record_field,{f,0},{x,5},{atom,rec},{atom,Field},{x,17}}
            <<IsNativeRecord/binary, 191, 5, 16#53, 16#32, Field, 16#0B, 17, 19>>,
            Atoms,
            RecordResolver
        )
     || Field <- [16#42, 16#52]
    ].

in_place_tests(Body) ->
    in_place_tests(Body, ?ATOMS_FUNCTION).

in_place_tests(Body, Atoms) ->
    in_place_tests(Body, Atoms, fun(_) -> undefined end).

in_place_tests(Body, Atoms, RecordResolver) ->
    [
        {
            atom_to_list(Backend),
            ?_assert(is_binary(compile_in_place(Backend, Body, Atoms, RecordResolver)))
        }
     || Backend <- ?IN_PLACE_BACKENDS
    ].

compile_in_place(Backend, Body, Atoms) ->
    compile_in_place(Backend, Body, Atoms, fun(_) -> undefined end).

compile_in_place(Backend, Body, Atoms, RecordResolver) ->
    jit_tests_common:compile_chunk(
        Backend,
        ?CODE_FUNCTION(Body),
        jit_precompile:atom_resolver(Atoms),
        fun(_) -> test_literal end,
        jit_precompile:type_resolver(<<>>),
        fun(0) -> {test, test, 1} end,
        fun(_) -> false end,
        RecordResolver
    ).

%% The same with code that runs. This module is compiled at run time when AtomVM
%% runs these tests, unless it was compiled before. T5, that is in x5, is already
%% in a native register for the second test, and the element of T17, in x17, is only
%% read after it.
extended_register_not_fused_run_test_() ->
    A = ?MODULE:opaque({a, 5}),
    B = ?MODULE:opaque({b, 42}),
    [
        ?_assertEqual(
            42, tagged_x5_x17(0, 1, 2, 3, 4, A, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, B)
        ),
        ?_assertEqual(
            42, tuple_x5_x17(0, 1, 2, 3, 4, A, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, B)
        ),
        ?_assertEqual(
            42, nested_x17(0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, nested(41, 42))
        )
    ].

opaque(X) -> X.

tagged_x5_x17(_, _, _, _, _, T5, _, _, _, _, _, _, _, _, _, _, _, {b, Y}) when T5 =/= nothing ->
    case T5 of
        {a, _} -> Y;
        _ -> {other, T5}
    end;
tagged_x5_x17(_, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _) ->
    none.

tuple_x5_x17(_, _, _, _, _, T5, _, _, _, _, _, _, _, _, _, _, _, {_, Y}) when T5 =/= nothing ->
    case T5 of
        {_, _} -> Y;
        _ -> {other, T5}
    end;
tuple_x5_x17(_, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _) ->
    none.

nested(X, Y) -> {?MODULE:opaque(X), {X, ?MODULE:opaque(Y)}}.

%% The type of the last argument is known: the function is two get_tuple_element
%% instructions that read from x17 and write to x17, without any test.
nested_x17(X0, X1, X2, X3, X4, X5, X6, X7, X8, X9, X10, X11, X12, X13, X14, X15, X16, {_, {_, Y}}) ->
    last_x17(X0, X1, X2, X3, X4, X5, X6, X7, X8, X9, X10, X11, X12, X13, X14, X15, X16, Y).

last_x17(0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, Y) -> Y.

stack_frame_state_test() ->
    Allocate = <<12, 0, 0>>,
    Call = <<4, 0, 37>>,
    Deallocate = <<18, 0>>,
    Return = <<19>>,
    ?assert(
        is_binary(
            compile_function(<<Allocate/binary, Call/binary, Deallocate/binary, Return/binary>>)
        )
    ),
    ?assertError(
        {unexpected_stack_frame_state, frameless, framed},
        compile_function(<<Call/binary, Return/binary>>)
    ),
    ?assertError(
        {unexpected_stack_frame_state, framed, frameless},
        compile_function(<<Allocate/binary, Call/binary, Return/binary>>)
    ).

function_code(Backend, Body, Range) ->
    function_code(Backend, Body, ?ATOMS_FUNCTION, <<>>, Range).

function_code(Backend, Body, AtomChunk, TypeChunk, {Start, End}) ->
    Stream = function_stream(Backend, Body, AtomChunk, TypeChunk),
    <<InfoSize:32, _Info:InfoSize/binary, _:Start/binary, Code:(End - Start)/binary, _/binary>> =
        Stream,
    Code.

%% The stream is not one that records DWARF, even if the compiler can: on such a
%% stream the backends do not fuse forward branches, and the code is not the same.
%% There must be at least two atoms, see ?ATOMS_FUNCTION.
function_stream(Backend, Body, AtomChunk, TypeChunk) ->
    jit_tests_common:compile_chunk(
        Backend,
        ?CODE_FUNCTION(Body),
        jit_precompile:atom_resolver(AtomChunk),
        fun(_) -> test_literal end,
        jit_precompile:type_resolver(TypeChunk),
        fun(_) -> {test, test, 2} end,
        fun(_) -> false end
    ).

%% allocate 0 1, call_ext_last 1 0 0. The frame is not popped before a function
%% that never returns, as its size can be wrong.
call_ext_last_exit_bif_test_() ->
    PopAarch64 = jit_aarch64_asm:add(r23, r23, 8),
    PopX86_64 = jit_x86_64_asm:addq(8, r15),
    [
        {
            lists:flatten(io_lib:format("~s ~p:~p/~p", [Backend, M, F, A])),
            fun() ->
                Stream = jit_tests_common:compile_chunk(
                    Backend,
                    ?CODE_FUNCTION(<<12, 0, 16, 8, 16, 0, 0>>),
                    jit_precompile:atom_resolver(?ATOMS_FUNCTION),
                    fun(_) -> test_literal end,
                    jit_precompile:type_resolver(<<>>),
                    fun(0) -> {M, F, A} end,
                    fun(_) -> false end
                ),
                ?assertEqual(AllocatePops + Pops, length(binary:matches(Stream, Pop)))
            end
        }
     || {Backend, Pop, AllocatePops} <- [{jit_aarch64, PopAarch64, 1}, {jit_x86_64, PopX86_64, 0}],
        {M, F, A, Pops} <- [
            {erlang, error, 1, 0},
            {erlang, error, 2, 0},
            {erlang, exit, 1, 0},
            {erlang, throw, 1, 0},
            {erlang, exit, 2, 1},
            {test, error, 1, 1}
        ]
    ].

%% allocate 1 0, deallocate 1, return: the hot path is contiguous, up to the
%% code of return. The branch is to the call of the primitive that collects
%% garbage, at the end of the module.
stack_frame_hot_path_test_() ->
    [
        {atom_to_list(Backend), fun() ->
            ?assertStream(
                Arch, Dump, function_code(Backend, <<12, 16, 0, 18, 16, 19>>, Range)
            )
        end}
     || {Backend, Arch, Range, Dump} <- [
            {jit_aarch64, aarch64, {16#18c, 16#1a4}, stack_frame_hot_path_aarch64()},
            {jit_arm32, arm32, {16#38, 16#60}, stack_frame_hot_path_arm32()},
            {jit_x86_64, x86_64, {16#14c, 16#177}, stack_frame_hot_path_x86_64()}
        ]
    ].

stack_frame_hot_path_aarch64() ->
    <<
        "   0:	d10042f7 	sub	x23, x23, #0x10\n"
        "   4:	eb1602ff 	cmp	x23, x22\n"
        "   8:	54000503 	b.cc	0xa8\n"
        "   c:	f90006fe 	str	x30, [x23, #8]\n"
        "  10:	f94006fe 	ldr	x30, [x23, #8]\n"
        "  14:	910042f7 	add	x23, x23, #0x10"
    >>.

stack_frame_hot_path_arm32() ->
    <<
        "   0:	e599600c 	ldr	r6, [r9, #12]\n"
        "   4:	e0486006 	sub	r6, r8, r6\n"
        "   8:	e356000c 	cmp	r6, #12\n"
        "   c:	ba00001d 	blt	0x88\n"
        "  10:	e1c907d0 	ldrd	r0, [r9, #112]	@ 0x70\n"
        "  14:	e9280003 	stmdb	r8!, {r0, r1}\n"
        "  18:	e2488004 	sub	r8, r8, #4\n"
        "  1c:	e2888004 	add	r8, r8, #4\n"
        "  20:	e8b80003 	ldm	r8!, {r0, r1}\n"
        "  24:	e1c907f0 	strd	r0, [r9, #112]	@ 0x70"
    >>.

stack_frame_hot_path_x86_64() ->
    <<
        "   0:	49 8d 47 f0          	lea    -0x10(%r15),%rax\n"
        "   4:	4c 39 e0             	cmp    %r12,%rax\n"
        "   7:	0f 8c 60 00 00 00    	jl     0x6d\n"
        "   d:	49 83 ef 10          	sub    $0x10,%r15\n"
        "  11:	49 8b 86 e0 00 00 00 	mov    0xe0(%r14),%rax\n"
        "  18:	49 89 47 08          	mov    %rax,0x8(%r15)\n"
        "  1c:	49 8b 47 08          	mov    0x8(%r15),%rax\n"
        "  20:	49 89 86 e0 00 00 00 	mov    %rax,0xe0(%r14)\n"
        "  27:	49 83 c7 10          	add    $0x10,%r15"
    >>.

%% allocate 1 0, a type test of literal 0 and call_ext. The literal is loaded in a
%% native register, which is tested without copying it and is free afterwards: it
%% is not saved around the call.
type_test_of_literal_test_() ->
    [
        {Name, fun() ->
            Body = type_test_of_literal_body(Op),
            Stream = function_stream(jit_aarch64, Body, ?ATOMS_FUNCTION, <<>>),
            Save = jit_aarch64_asm:str(r7, {sp, -16}, '!'),
            ?assertEqual(nomatch, binary:match(Stream, Save))
        end}
     || {Name, Op} <- [
            {"is_float", ?OP_IS_FLOAT},
            {"is_tuple", ?OP_IS_TUPLE},
            {"is_function", ?OP_IS_FUNCTION},
            {"is_map", ?OP_IS_MAP}
        ]
    ].

type_test_of_literal_dump_test() ->
    Code = function_code(jit_aarch64, type_test_of_literal_body(?OP_IS_MAP), {16#19c, 16#1c0}),
    Dump =
        <<
            "   0:	58fa15e7 	ldr	x7, 0xffffffffffff42bc\n"
            "   4:	b4000c47 	cbz	x7, 0x18c\n"
            "   8:	3707fd67 	tbnz	w7, #0, 0xffffffffffffffb4\n"
            "   c:	f85fe0e8 	ldur	x8, [x7, #-2]\n"
            "  10:	92401510 	and	x16, x8, #0x3f\n"
            "  14:	f100b21f 	cmp	x16, #0x2c\n"
            "  18:	54fffce1 	b.ne	0xffffffffffffffb4\n"
            "  1c:	f1000718 	subs	x24, x24, #0x1\n"
            "  20:	54000141 	b.ne	0x48"
        >>,
    ?assertStream(aarch64, Dump, Code).

type_test_of_literal_body(Op) ->
    <<12, 16, 0, Op, 21, 71, 0, 7, 0, 48, 18, 16, 19>>.

%% A loop: is_nonempty_list {f,1} {x,0}, get_tl {x,0} {x,0} and call_only of the
%% function itself. x0-x3 are in registers at every label and are not copied to
%% other ones. x4 is loaded before the loop, in a register that its instructions
%% do not take, and the branch is to the instruction after it.
loop_registers_test_() ->
    [
        {integer_to_list(Arity) ++ " arguments", fun() ->
            Body =
                <<?OP_IS_NONEMPTY_LIST, 21, 3, ?OP_GET_TL, 3, 3, ?OP_CALL_ONLY, Arity:4, 0:4, 37>>,
            ?assertStream(aarch64, Dump, function_code(jit_aarch64, Body, {16#18c, End}))
        end}
     || {Arity, End, Dump} <- [
            {2, 16#1a0, <<
                "   0:	370ffe39 	tbnz	w25, #1, 0xffffffffffffffc4\n"
                "   4:	927ef727 	and	x7, x25, #0xfffffffffffffffc\n"
                "   8:	f94000f9 	ldr	x25, [x7]\n"
                "   c:	f1000718 	subs	x24, x24, #0x1\n"
                "  10:	54ffff81 	b.ne	0x0"
            >>},
            {5, 16#1a4, <<
                "   0:	f9403eab 	ldr	x11, [x21, #120]\n"
                "   4:	370ffe19 	tbnz	w25, #1, 0xffffffffffffffc4\n"
                "   8:	927ef727 	and	x7, x25, #0xfffffffffffffffc\n"
                "   c:	f94000f9 	ldr	x25, [x7]\n"
                "  10:	f1000718 	subs	x24, x24, #0x1\n"
                "  14:	54ffff81 	b.ne	0x4"
            >>}
        ]
    ].

%% allocate 2 2, move {x,0} {y,0}, move {x,1} {y,1}, move {y,1} {x,1},
%% swap {x,0} {x,1}, put_list {y,1} {x,1} {x,2}, put_list {x,0} {x,2} {x,0},
%% deallocate 2 and return. The register of x1 has y1 before the swap and not after:
%% the head of the first list is loaded from the stack.
overwritten_register_dump_test() ->
    Body =
        <<?OP_ALLOCATE, 16#20, 16#20, ?OP_MOVE, 16#03, 16#04, ?OP_MOVE, 16#13, 16#14, ?OP_MOVE,
            16#14, 16#13, ?OP_SWAP, 16#03, 16#13, ?OP_PUT_LIST, 16#14, 16#13, 16#23, ?OP_PUT_LIST,
            16#03, 16#23, 16#03, ?OP_DEALLOCATE, 16#20, 19>>,
    AtomChunk = <<-2:32/signed, 16#40, "test", 16#10, "f">>,
    ?assertStream(
        aarch64,
        overwritten_register_aarch64(),
        function_code(jit_aarch64, Body, AtomChunk, <<>>, {16#1a4, 16#1bc})
    ).

overwritten_register_aarch64() ->
    <<
        "   0:	aa1903e7 	mov	x7, x25\n"
        "   4:	aa1a03f9 	mov	x25, x26\n"
        "   8:	aa0703fa 	mov	x26, x7\n"
        "   c:	f94006e7 	ldr	x7, [x23, #8]\n"
        "  10:	a8811eda 	stp	x26, x7, [x22], #16\n"
        "  14:	d1003edb 	sub	x27, x22, #0xf"
    >>.

%% Moves between x and y registers that follow each other are done by pairs of
%% adjacent slots, with the address to return to if it is next to them. There is no
%% pair of a slot that is accessed before a label or a branch with one that is after.
stack_pairs_dump_test_() ->
    AtomChunk = <<-2:32/signed, 16#40, "test", 16#10, "f">>,
    [
        {Name, fun() ->
            Code = function_code(jit_aarch64, Body, AtomChunk, <<>>, {16#18c, 16#18c + Size}),
            ?assertStream(aarch64, Dump, Code)
        end}
     || {Name, Body, Size, Dump} <- [
            {"a frame whose slots are all written, and all read before a call",
                <<?OP_ALLOCATE, 16#30, 16#30, ?OP_MOVE, 16#03, 16#24, ?OP_MOVE, 16#13, 16#14,
                    ?OP_MOVE, 16#23, 16#04, ?OP_CALL, 0, 37, ?OP_MOVE, 16#04, 16#23, ?OP_MOVE,
                    16#14, 16#13, ?OP_MOVE, 16#24, 16#03, ?OP_CALL_LAST, 16#30, 37, 16#30>>,
                16#2c, stack_pairs_frame_aarch64()},
            {"slots that are initialized",
                <<?OP_ALLOCATE, 16#40, 16#10, ?OP_MOVE, 16#03, 16#14, ?OP_INIT_YREGS, 16#17, 16#30,
                    16#34, 16#24, 16#04, ?OP_CALL, 0, 37, ?OP_MOVE, 16#14, 16#13, ?OP_MOVE, 16#34,
                    16#03, ?OP_CALL_LAST, 16#20, 37, 16#40>>,
                16#34, stack_pairs_nil_aarch64()},
            {"labels between adjacent slots",
                <<?OP_ALLOCATE, 16#20, 16#20, ?OP_MOVE, 16#03, 16#14, ?OP_LABEL, 16#40, ?OP_MOVE,
                    16#13, 16#04, ?OP_CALL, 0, 37, ?OP_MOVE, 16#14, 16#13, ?OP_LABEL, 16#50,
                    ?OP_MOVE, 16#04, 16#03, ?OP_CALL_LAST, 16#20, 37, 16#20>>,
                16#30, stack_pairs_label_aarch64()},
            {"branches between adjacent slots",
                <<?OP_ALLOCATE, 16#20, 16#20, ?OP_MOVE, 16#03, 16#04, ?OP_IS_LIST, 21, 16#03,
                    ?OP_MOVE, 16#13, 16#14, ?OP_CALL, 0, 37, ?OP_MOVE, 16#04, 16#13, ?OP_IS_LIST,
                    21, 16#13, ?OP_MOVE, 16#14, 16#03, ?OP_CALL_LAST, 16#20, 37, 16#20>>,
                16#4c, stack_pairs_branch_aarch64()},
            {"slots that are written several times",
                <<?OP_ALLOCATE, 16#20, 16#20, ?OP_INIT_YREGS, 16#17, 16#20, 16#04, 16#14, ?OP_MOVE,
                    16#03, 16#14, ?OP_MOVE, 16#13, 16#14, ?OP_MOVE, 16#13, 16#04, ?OP_CALL, 0, 37,
                    ?OP_MOVE, 16#04, 16#03, ?OP_MOVE, 16#14, 16#03, ?OP_CALL_LAST, 16#10, 37,
                    16#20>>,
                16#30, stack_pairs_twice_aarch64()},
            {"slots that are too far for a pair",
                <<?OP_ALLOCATE_HEAP, 8, 65, 16#20, 16#30, ?OP_MOVE, 16#03, 12, 64, ?OP_MOVE, 16#13,
                    12, 63, ?OP_MOVE, 16#23, 12, 62, ?OP_CALL, 0, 37, ?OP_MOVE, 12, 62, 16#03,
                    ?OP_MOVE, 12, 63, 16#23, ?OP_MOVE, 12, 64, 16#13, ?OP_CALL_LAST, 16#30, 37, 8,
                    65>>,
                16#34, stack_pairs_far_aarch64()}
        ]
    ].

stack_pairs_frame_aarch64() ->
    <<
        "   0:	d10082f7 	sub	x23, x23, #0x20\n"
        "   4:	eb1602ff 	cmp	x23, x22\n"
        "   8:	54000723 	b.cc	0xec\n"
        "   c:	a9017af9 	stp	x25, x30, [x23, #16]\n"
        "  10:	a9006afb 	stp	x27, x26, [x23]\n"
        "  14:	f1000718 	subs	x24, x24, #0x1\n"
        "  18:	540008e0 	b.eq	0x134\n"
        "  1c:	97fffff9 	bl	0x0\n"
        "  20:	a9417af9 	ldp	x25, x30, [x23, #16]\n"
        "  24:	a9406afb 	ldp	x27, x26, [x23]\n"
        "  28:	910082f7 	add	x23, x23, #0x20"
    >>.

stack_pairs_nil_aarch64() ->
    <<
        "   0:	d100a2f7 	sub	x23, x23, #0x28\n"
        "   4:	eb1602ff 	cmp	x23, x22\n"
        "   8:	54000743 	b.cc	0xf0\n"
        "   c:	d2800767 	mov	x7, #0x3b\n"
        "  10:	a901fae7 	stp	x7, x30, [x23, #24]\n"
        "  14:	a9009ef9 	stp	x25, x7, [x23, #8]\n"
        "  18:	f90002e7 	str	x7, [x23]\n"
        "  1c:	f1000718 	subs	x24, x24, #0x1\n"
        "  20:	54000880 	b.eq	0x130\n"
        "  24:	97fffff7 	bl	0x0\n"
        "  28:	a941faf9 	ldp	x25, x30, [x23, #24]\n"
        "  2c:	f94006fa 	ldr	x26, [x23, #8]\n"
        "  30:	9100a2f7 	add	x23, x23, #0x28"
    >>.

stack_pairs_label_aarch64() ->
    <<
        "   0:	d10062f7 	sub	x23, x23, #0x18\n"
        "   4:	eb1602ff 	cmp	x23, x22\n"
        "   8:	54000723 	b.cc	0xec\n"
        "   c:	a900faf9 	stp	x25, x30, [x23, #8]\n"
        "  10:	f90002fa 	str	x26, [x23]\n"
        "  14:	f1000718 	subs	x24, x24, #0x1\n"
        "  18:	540008a0 	b.eq	0x12c\n"
        "  1c:	97fffff9 	bl	0x0\n"
        "  20:	f94006fa 	ldr	x26, [x23, #8]\n"
        "  24:	f94002f9 	ldr	x25, [x23]\n"
        "  28:	f9400afe 	ldr	x30, [x23, #16]\n"
        "  2c:	910062f7 	add	x23, x23, #0x18"
    >>.

stack_pairs_branch_aarch64() ->
    <<
        "   0:	d10062f7 	sub	x23, x23, #0x18\n"
        "   4:	eb1602ff 	cmp	x23, x22\n"
        "   8:	54000823 	b.cc	0x10c\n"
        "   c:	f9000afe 	str	x30, [x23, #16]\n"
        "  10:	f90002f9 	str	x25, [x23]\n"
        "  14:	f100ef3f 	cmp	x25, #0x3b\n"
        "  18:	54000060 	b.eq	0x24\n"
        "  1c:	36080059 	tbz	w25, #1, 0x24\n"
        "  20:	17ffffe9 	b	0xffffffffffffffc4\n"
        "  24:	f90006fa 	str	x26, [x23, #8]\n"
        "  28:	f1000718 	subs	x24, x24, #0x1\n"
        "  2c:	54000900 	b.eq	0x14c\n"
        "  30:	97fffff4 	bl	0x0\n"
        "  34:	f94002fa 	ldr	x26, [x23]\n"
        "  38:	f100ef5f 	cmp	x26, #0x3b\n"
        "  3c:	54000060 	b.eq	0x48\n"
        "  40:	3608005a 	tbz	w26, #1, 0x48\n"
        "  44:	17ffffe0 	b	0xffffffffffffffc4\n"
        "  48:	a940faf9 	ldp	x25, x30, [x23, #8]"
    >>.

stack_pairs_twice_aarch64() ->
    <<
        "   0:	d10062f7 	sub	x23, x23, #0x18\n"
        "   4:	eb1602ff 	cmp	x23, x22\n"
        "   8:	54000743 	b.cc	0xf0\n"
        "   c:	d2800767 	mov	x7, #0x3b\n"
        "  10:	a900fae7 	stp	x7, x30, [x23, #8]\n"
        "  14:	f90002e7 	str	x7, [x23]\n"
        "  18:	f90006f9 	str	x25, [x23, #8]\n"
        "  1c:	a9006afa 	stp	x26, x26, [x23]\n"
        "  20:	f1000718 	subs	x24, x24, #0x1\n"
        "  24:	54000860 	b.eq	0x130\n"
        "  28:	97fffff6 	bl	0x0\n"
        "  2c:	a940faf9 	ldp	x25, x30, [x23, #8]"
    >>.

stack_pairs_far_aarch64() ->
    <<
        "   0:	cb1602e7 	sub	x7, x23, x22\n"
        "   4:	f10880ff 	cmp	x7, #0x220\n"
        "   8:	5400078b 	b.lt	0xf8\n"
        "   c:	d10842f7 	sub	x23, x23, #0x210\n"
        "  10:	f90106fe 	str	x30, [x23, #520]\n"
        "  14:	a91fe6fa 	stp	x26, x25, [x23, #504]\n"
        "  18:	f900fafb 	str	x27, [x23, #496]\n"
        "  1c:	f1000718 	subs	x24, x24, #0x1\n"
        "  20:	540008e0 	b.eq	0x13c\n"
        "  24:	97fffff7 	bl	0x0\n"
        "  28:	f94106fe 	ldr	x30, [x23, #520]\n"
        "  2c:	a95feafb 	ldp	x27, x26, [x23, #504]\n"
        "  30:	f940faf9 	ldr	x25, [x23, #496]"
    >>.

%% A frame is pushed before there is known to be room for it. The only instructions
%% between are the comparison with the heap pointer and the branch, and what it
%% branches to starts with popping the frame, before the call of the primitive.
%%
%% The code depends on the size of the frame in one place only: from 500 y registers
%% it calls the primitive, that pushes the frame (see inline_allocate/3 in jit.erl).
%% Below, each instruction that has the size as an immediate is only one instruction:
%% the first that does not fit is the sub of a frame of 511 y registers.
allocate_pushes_first_test_() ->
    [
        {integer_to_list(StackNeed) ++ " y registers", fun() ->
            Size = (StackNeed + 1) * 8,
            Push = jit_aarch64_asm:sub(r23, r23, Size),
            allocate_pushes_first(Where, Push, Size, allocate_code_aarch64(StackNeed))
        end}
     || {StackNeed, Where} <- [
            % No y register: the frame only has the continuation pointer
            {0, inline},
            {1, inline},
            % The limit, and what is next to it
            {498, inline},
            {499, inline},
            {500, primitive},
            {501, primitive},
            % The size does not fit in one instruction
            {1000, primitive}
        ]
    ].

allocate_code_aarch64(StackNeed) ->
    AtomChunk = <<-2:32/signed, 16#40, "test", 16#10, "f">>,
    Need = <<(StackNeed bsr 8):3, 8:5, StackNeed>>,
    Body = <<?OP_ALLOCATE, Need/binary, 0, ?OP_CALL, 0, 37, ?OP_DEALLOCATE, Need/binary, 19>>,
    <<InfoSize:32, _:InfoSize/binary, _:16#18c/binary, Code/binary>> = function_stream(
        jit_aarch64, Body, AtomChunk, <<>>
    ),
    Code.

allocate_pushes_first(inline, Push, Size, Code) ->
    Compare = jit_aarch64_asm:cmp(r23, r22),
    Store = jit_aarch64_asm:str(r30, {r23, Size - 8}),
    <<Push:4/binary, Compare:4/binary, Branch:32/little, Store:4/binary, _/binary>> = Code,
    %% b.lo
    <<16#54, Offset:19/signed, 0:1, 3:4>> = <<Branch:32>>,
    ?assert(Offset > 0),
    Pop = jit_aarch64_asm:add(r23, r23, Size),
    ?assertEqual(Pop, binary:part(Code, 8 + Offset * 4, 4));
allocate_pushes_first(primitive, Push, _Size, Code) ->
    ?assertEqual(nomatch, binary:match(Code, Push)).

%% update_record {atom,Hint} 3 {x,0} {x,1} {list,[2,{x,2}]} and return. With the
%% reuse hint, the word in the source is compared before a tuple is allocated.
%% With the copy hint there is nothing to compare.
update_record_dump_test_() ->
    [
        {atom_to_list(Backend) ++ " " ++ atom_to_list(Hint), fun() ->
            Body =
                <<?OP_UPDATE_RECORD, Atom:4, 2:4, 16#30, 3, 16#13, 16#17, 16#20, 16#20, 16#23, 19>>,
            AtomChunk = <<-2:32/signed, 16#50, "reuse", 16#40, "copy">>,
            ?assertStream(Arch, Dump, function_code(Backend, Body, AtomChunk, <<>>, Range))
        end}
     || {Backend, Arch, Hint, Atom, Range, Dump} <- [
            {jit_aarch64, aarch64, reuse, 1, {16#18c, 16#1c0}, update_record_reuse_aarch64()},
            {jit_aarch64, aarch64, copy, 2, {16#18c, 16#1a8}, update_record_copy_aarch64()},
            {jit_arm32, arm32, reuse, 1, {16#38, 16#94}, update_record_reuse_arm32()},
            {jit_arm32, arm32, copy, 2, {16#38, 16#74}, update_record_copy_arm32()},
            {jit_x86_64, x86_64, reuse, 1, {16#14c, 16#1a0}, update_record_reuse_x86_64()},
            {jit_x86_64, x86_64, copy, 2, {16#14c, 16#18a}, update_record_copy_x86_64()}
        ]
    ].

update_record_reuse_aarch64() ->
    <<
        "   0:	927ef727 	and	x7, x25, #0xfffffffffffffffc\n"
        "   4:	f94008e8 	ldr	x8, [x7, #16]\n"
        "   8:	eb1b011f 	cmp	x8, x27\n"
        "   c:	54000081 	b.ne	0x1c\n"
        "  10:	b27f00e7 	orr	x7, x7, #0x2\n"
        "  14:	aa0703fa 	mov	x26, x7\n"
        "  18:	14000007 	b	0x34\n"
        "  1c:	d2801808 	mov	x8, #0xc0\n"
        "  20:	f94004e9 	ldr	x9, [x7, #8]\n"
        "  24:	a88226c8 	stp	x8, x9, [x22], #32\n"
        "  28:	f9400ce8 	ldr	x8, [x7, #24]\n"
        "  2c:	a93f22db 	stp	x27, x8, [x22, #-16]\n"
        "  30:	d1007ada 	sub	x26, x22, #0x1e"
    >>.

update_record_copy_aarch64() ->
    <<
        "   0:	927ef727 	and	x7, x25, #0xfffffffffffffffc\n"
        "   4:	d2801808 	mov	x8, #0xc0\n"
        "   8:	f94004e9 	ldr	x9, [x7, #8]\n"
        "   c:	a88226c8 	stp	x8, x9, [x22], #32\n"
        "  10:	f9400ce8 	ldr	x8, [x7, #24]\n"
        "  14:	a93f22db 	stp	x27, x8, [x22, #-16]\n"
        "  18:	d1007ada 	sub	x26, x22, #0x1e"
    >>.

update_record_reuse_arm32() ->
    <<
        "   0:	e599602c 	ldr	r6, [r9, #44]	@ 0x2c\n"
        "   4:	e3c65003 	bic	r5, r6, #3\n"
        "   8:	e5996034 	ldr	r6, [r9, #52]	@ 0x34\n"
        "   c:	e5954008 	ldr	r4, [r5, #8]\n"
        "  10:	e1540006 	cmp	r4, r6\n"
        "  14:	1a000002 	bne	0x24\n"
        "  18:	e3855002 	orr	r5, r5, #2\n"
        "  1c:	e5895030 	str	r5, [r9, #48]	@ 0x30\n"
        "  20:	ea00000d 	b	0x5c\n"
        "  24:	e599400c 	ldr	r4, [r9, #12]\n"
        "  28:	e284c010 	add	ip, r4, #16\n"
        "  2c:	e589c00c 	str	ip, [r9, #12]\n"
        "  30:	e3a030c0 	mov	r3, #192	@ 0xc0\n"
        "  34:	e5843000 	str	r3, [r4]\n"
        "  38:	e2853004 	add	r3, r5, #4\n"
        "  3c:	e2842004 	add	r2, r4, #4\n"
        "  40:	e8b30003 	ldm	r3!, {r0, r1}\n"
        "  44:	e8a20003 	stmia	r2!, {r0, r1}\n"
        "  48:	e5931000 	ldr	r1, [r3]\n"
        "  4c:	e5821000 	str	r1, [r2]\n"
        "  50:	e5846008 	str	r6, [r4, #8]\n"
        "  54:	e3844002 	orr	r4, r4, #2\n"
        "  58:	e5894030 	str	r4, [r9, #48]	@ 0x30"
    >>.

update_record_copy_arm32() ->
    <<
        "   0:	e599602c 	ldr	r6, [r9, #44]	@ 0x2c\n"
        "   4:	e3c65003 	bic	r5, r6, #3\n"
        "   8:	e599600c 	ldr	r6, [r9, #12]\n"
        "   c:	e286c010 	add	ip, r6, #16\n"
        "  10:	e589c00c 	str	ip, [r9, #12]\n"
        "  14:	e3a040c0 	mov	r4, #192	@ 0xc0\n"
        "  18:	e5864000 	str	r4, [r6]\n"
        "  1c:	e2854004 	add	r4, r5, #4\n"
        "  20:	e2863004 	add	r3, r6, #4\n"
        "  24:	e8b40007 	ldm	r4!, {r0, r1, r2}\n"
        "  28:	e8a30007 	stmia	r3!, {r0, r1, r2}\n"
        "  2c:	e5994034 	ldr	r4, [r9, #52]	@ 0x34\n"
        "  30:	e5864008 	str	r4, [r6, #8]\n"
        "  34:	e3866002 	orr	r6, r6, #2\n"
        "  38:	e320f000 	nop	{0}"
    >>.

update_record_reuse_x86_64() ->
    <<
        "   0:	49 8b 46 58          	mov    0x58(%r14),%rax\n"
        "   4:	48 83 e0 fc          	and    $0xfffffffffffffffc,%rax\n"
        "   8:	4d 8b 5e 68          	mov    0x68(%r14),%r11\n"
        "   c:	4c 8b 50 10          	mov    0x10(%rax),%r10\n"
        "  10:	4d 39 da             	cmp    %r11,%r10\n"
        "  13:	75 0d                	jne    0x22\n"
        "  15:	48 83 c8 02          	or     $0x2,%rax\n"
        "  19:	49 89 46 60          	mov    %rax,0x60(%r14)\n"
        "  1d:	e9 32 00 00 00       	jmp    0x54\n"
        "  22:	4d 89 e2             	mov    %r12,%r10\n"
        "  25:	49 83 c4 20          	add    $0x20,%r12\n"
        "  29:	49 c7 02 c0 00 00 00 	movq   $0xc0,(%r10)\n"
        "  30:	4c 8b 48 08          	mov    0x8(%rax),%r9\n"
        "  34:	4d 89 4a 08          	mov    %r9,0x8(%r10)\n"
        "  38:	4c 8b 48 10          	mov    0x10(%rax),%r9\n"
        "  3c:	4d 89 4a 10          	mov    %r9,0x10(%r10)\n"
        "  40:	4c 8b 48 18          	mov    0x18(%rax),%r9\n"
        "  44:	4d 89 4a 18          	mov    %r9,0x18(%r10)\n"
        "  48:	4d 89 5a 10          	mov    %r11,0x10(%r10)\n"
        "  4c:	49 83 ca 02          	or     $0x2,%r10\n"
        "  50:	4d 89 56 60          	mov    %r10,0x60(%r14)"
    >>.

update_record_copy_x86_64() ->
    <<
        "   0:	49 8b 46 58          	mov    0x58(%r14),%rax\n"
        "   4:	48 83 e0 fc          	and    $0xfffffffffffffffc,%rax\n"
        "   8:	4d 89 e3             	mov    %r12,%r11\n"
        "   b:	49 83 c4 20          	add    $0x20,%r12\n"
        "   f:	49 c7 03 c0 00 00 00 	movq   $0xc0,(%r11)\n"
        "  16:	4c 8b 50 08          	mov    0x8(%rax),%r10\n"
        "  1a:	4d 89 53 08          	mov    %r10,0x8(%r11)\n"
        "  1e:	4c 8b 50 10          	mov    0x10(%rax),%r10\n"
        "  22:	4d 89 53 10          	mov    %r10,0x10(%r11)\n"
        "  26:	4c 8b 50 18          	mov    0x18(%rax),%r10\n"
        "  2a:	4d 89 53 18          	mov    %r10,0x18(%r11)\n"
        "  2e:	4d 8b 56 68          	mov    0x68(%r14),%r10\n"
        "  32:	4d 89 53 10          	mov    %r10,0x10(%r11)\n"
        "  36:	49 83 cb 02          	or     $0x2,%r11\n"
        "  3a:	0f 1f 40 00          	nopl   0x0(%rax)"
    >>.

%% Tests of a value where it is: in memory, for x0, x15 and y1, or in the native register
%% that has it after a move. The address of x17 has to be read first, so x17 is loaded.
%% is_nil, is_nonempty_list, is_list, is_eq_exact and is_ne_exact with the integer 1, that
%% all jump to {f,1}.
-define(TESTS_IN_PLACE(Value),
    <<?OP_IS_NIL, 21, Value/binary, ?OP_IS_NONEMPTY_LIST, 21, Value/binary, ?OP_IS_LIST, 21,
        Value/binary, ?OP_IS_EQ_EXACT, 21, Value/binary, 16#11, ?OP_IS_NOT_EQ_EXACT, 21,
        Value/binary, 16#11>>
).

tests_in_place_dump_test_() ->
    [
        {Name, fun() ->
            ?assertStream(
                x86_64, Dump, function_code(jit_x86_64, <<Body/binary, 19>>, {16#14c, End})
            )
        end}
     || {Name, Body, End, Dump} <- [
            {"x0", ?TESTS_IN_PLACE(<<16#03>>), 16#176, tests_in_place_x0()},
            {"x15", ?TESTS_IN_PLACE(<<16#F3>>), 16#188, tests_in_place_x15()},
            {"y1", ?TESTS_IN_PLACE(<<16#14>>), 16#176, tests_in_place_y1()},
            {"x17", ?TESTS_IN_PLACE(<<16#0B, 17>>), 16#1d8, tests_in_place_x17()},
            % move x0 to y1, and y1 to y2
            {"x0, known", <<?OP_MOVE, 16#03, 16#14, (?TESTS_IN_PLACE(<<16#03>>))/binary>>, 16#174,
                tests_in_place_known_x0()},
            {"y1, known", <<?OP_MOVE, 16#14, 16#24, (?TESTS_IN_PLACE(<<16#14>>))/binary>>, 16#174,
                tests_in_place_known_y1()}
        ]
    ].

tests_in_place_x0() ->
    <<
        "   0:	49 83 7e 58 3b       	cmpq   $0x3b,0x58(%r14)\n"
        "   5:	75 d2                	jne    0xffffffffffffffd9\n"
        "   7:	41 f6 46 58 02       	testb  $0x2,0x58(%r14)\n"
        "   c:	75 cb                	jne    0xffffffffffffffd9\n"
        "   e:	49 83 7e 58 3b       	cmpq   $0x3b,0x58(%r14)\n"
        "  13:	74 07                	je     0x1c\n"
        "  15:	41 f6 46 58 02       	testb  $0x2,0x58(%r14)\n"
        "  1a:	75 bd                	jne    0xffffffffffffffd9\n"
        "  1c:	49 83 7e 58 1f       	cmpq   $0x1f,0x58(%r14)\n"
        "  21:	75 b6                	jne    0xffffffffffffffd9\n"
        "  23:	49 83 7e 58 1f       	cmpq   $0x1f,0x58(%r14)\n"
        "  28:	74 af                	je     0xffffffffffffffd9"
    >>.

tests_in_place_x15() ->
    <<
        "   0:	49 83 be d0 00 00 00 3b 	cmpq   $0x3b,0xd0(%r14)\n"
        "   8:	75 cf                	jne    0xffffffffffffffd9\n"
        "   a:	41 f6 86 d0 00 00 00 02 	testb  $0x2,0xd0(%r14)\n"
        "  12:	75 c5                	jne    0xffffffffffffffd9\n"
        "  14:	49 83 be d0 00 00 00 3b 	cmpq   $0x3b,0xd0(%r14)\n"
        "  1c:	74 0a                	je     0x28\n"
        "  1e:	41 f6 86 d0 00 00 00 02 	testb  $0x2,0xd0(%r14)\n"
        "  26:	75 b1                	jne    0xffffffffffffffd9\n"
        "  28:	49 83 be d0 00 00 00 1f 	cmpq   $0x1f,0xd0(%r14)\n"
        "  30:	75 a7                	jne    0xffffffffffffffd9\n"
        "  32:	49 83 be d0 00 00 00 1f 	cmpq   $0x1f,0xd0(%r14)\n"
        "  3a:	74 9d                	je     0xffffffffffffffd9"
    >>.

tests_in_place_y1() ->
    <<
        "   0:	49 83 7f 08 3b       	cmpq   $0x3b,0x8(%r15)\n"
        "   5:	75 d2                	jne    0xffffffffffffffd9\n"
        "   7:	41 f6 47 08 02       	testb  $0x2,0x8(%r15)\n"
        "   c:	75 cb                	jne    0xffffffffffffffd9\n"
        "   e:	49 83 7f 08 3b       	cmpq   $0x3b,0x8(%r15)\n"
        "  13:	74 07                	je     0x1c\n"
        "  15:	41 f6 47 08 02       	testb  $0x2,0x8(%r15)\n"
        "  1a:	75 bd                	jne    0xffffffffffffffd9\n"
        "  1c:	49 83 7f 08 1f       	cmpq   $0x1f,0x8(%r15)\n"
        "  21:	75 b6                	jne    0xffffffffffffffd9\n"
        "  23:	49 83 7f 08 1f       	cmpq   $0x1f,0x8(%r15)\n"
        "  28:	74 af                	je     0xffffffffffffffd9"
    >>.

tests_in_place_x17() ->
    <<
        "   0:	50                   	push   %rax\n"
        "   1:	bf 11 00 00 00       	mov    $0x11,%edi\n"
        "   6:	48 8b 83 90 00 00 00 	mov    0x90(%rbx),%rax\n"
        "   d:	ff d0                	call   *%rax\n"
        "   f:	41 5b                	pop    %r11\n"
        "  11:	48 8b 00             	mov    (%rax),%rax\n"
        "  14:	48 83 f8 3b          	cmp    $0x3b,%rax\n"
        "  18:	75 bf                	jne    0xffffffffffffffd9\n"
        "  1a:	50                   	push   %rax\n"
        "  1b:	bf 11 00 00 00       	mov    $0x11,%edi\n"
        "  20:	48 8b 83 90 00 00 00 	mov    0x90(%rbx),%rax\n"
        "  27:	ff d0                	call   *%rax\n"
        "  29:	41 5b                	pop    %r11\n"
        "  2b:	48 8b 00             	mov    (%rax),%rax\n"
        "  2e:	a8 02                	test   $0x2,%al\n"
        "  30:	75 a7                	jne    0xffffffffffffffd9\n"
        "  32:	50                   	push   %rax\n"
        "  33:	bf 11 00 00 00       	mov    $0x11,%edi\n"
        "  38:	48 8b 83 90 00 00 00 	mov    0x90(%rbx),%rax\n"
        "  3f:	ff d0                	call   *%rax\n"
        "  41:	41 5b                	pop    %r11\n"
        "  43:	48 8b 00             	mov    (%rax),%rax\n"
        "  46:	48 83 f8 3b          	cmp    $0x3b,%rax\n"
        "  4a:	74 04                	je     0x50\n"
        "  4c:	a8 02                	test   $0x2,%al\n"
        "  4e:	75 89                	jne    0xffffffffffffffd9\n"
        "  50:	50                   	push   %rax\n"
        "  51:	bf 11 00 00 00       	mov    $0x11,%edi\n"
        "  56:	48 8b 83 90 00 00 00 	mov    0x90(%rbx),%rax\n"
        "  5d:	ff d0                	call   *%rax\n"
        "  5f:	41 5b                	pop    %r11\n"
        "  61:	48 8b 00             	mov    (%rax),%rax\n"
        "  64:	48 83 f8 1f          	cmp    $0x1f,%rax\n"
        "  68:	0f 85 6b ff ff ff    	jne    0xffffffffffffffd9\n"
        "  6e:	50                   	push   %rax\n"
        "  6f:	bf 11 00 00 00       	mov    $0x11,%edi\n"
        "  74:	48 8b 83 90 00 00 00 	mov    0x90(%rbx),%rax\n"
        "  7b:	ff d0                	call   *%rax\n"
        "  7d:	41 5b                	pop    %r11\n"
        "  7f:	48 8b 00             	mov    (%rax),%rax\n"
        "  82:	48 83 f8 1f          	cmp    $0x1f,%rax\n"
        "  86:	0f 84 4d ff ff ff    	je     0xffffffffffffffd9"
    >>.

tests_in_place_known_x0() ->
    <<
        "   0:	49 8b 46 58          	mov    0x58(%r14),%rax\n"
        "   4:	49 89 47 08          	mov    %rax,0x8(%r15)\n"
        "   8:	48 83 f8 3b          	cmp    $0x3b,%rax\n"
        "   c:	75 cb                	jne    0xffffffffffffffd9\n"
        "   e:	a8 02                	test   $0x2,%al\n"
        "  10:	75 c7                	jne    0xffffffffffffffd9\n"
        "  12:	48 83 f8 3b          	cmp    $0x3b,%rax\n"
        "  16:	74 04                	je     0x1c\n"
        "  18:	a8 02                	test   $0x2,%al\n"
        "  1a:	75 bd                	jne    0xffffffffffffffd9\n"
        "  1c:	48 83 f8 1f          	cmp    $0x1f,%rax\n"
        "  20:	75 b7                	jne    0xffffffffffffffd9\n"
        "  22:	48 83 f8 1f          	cmp    $0x1f,%rax\n"
        "  26:	74 b1                	je     0xffffffffffffffd9"
    >>.

tests_in_place_known_y1() ->
    <<
        "   0:	49 8b 47 08          	mov    0x8(%r15),%rax\n"
        "   4:	49 89 47 10          	mov    %rax,0x10(%r15)\n"
        "   8:	48 83 f8 3b          	cmp    $0x3b,%rax\n"
        "   c:	75 cb                	jne    0xffffffffffffffd9\n"
        "   e:	a8 02                	test   $0x2,%al\n"
        "  10:	75 c7                	jne    0xffffffffffffffd9\n"
        "  12:	48 83 f8 3b          	cmp    $0x3b,%rax\n"
        "  16:	74 04                	je     0x1c\n"
        "  18:	a8 02                	test   $0x2,%al\n"
        "  1a:	75 bd                	jne    0xffffffffffffffd9\n"
        "  1c:	48 83 f8 1f          	cmp    $0x1f,%rax\n"
        "  20:	75 b7                	jne    0xffffffffffffffd9\n"
        "  22:	48 83 f8 1f          	cmp    $0x1f,%rax\n"
        "  26:	74 b1                	je     0xffffffffffffffd9"
    >>.

%% The same code is made at run time, by every backend.
tests_in_place_in_place_test_() ->
    [
        in_place_tests(<<Body/binary, 19>>)
     || Value <- [<<16#03>>, <<16#F3>>, <<16#14>>, <<16#0B, 17>>],
        Tests <- [?TESTS_IN_PLACE(Value)],
        Body <- [
            Tests,
            <<?OP_MOVE, Value/binary, 16#24, Tests/binary>>,
            <<Tests/binary, ?OP_MOVE, Value/binary, 16#24>>
        ]
    ].

%% is_eq_exact {f,1} {x,0} {atom,1} and is_ne_exact {f,1} {x,1} {atom,1}: the type of
%% the registers is not known, but an atom is only equal to the same word.
exact_compare_atom_dump_test_() ->
    Body = <<?OP_IS_EQ_EXACT, 21, 3, 16#12, ?OP_IS_NOT_EQ_EXACT, 21, 16#13, 16#12, 19>>,
    [
        {atom_to_list(Backend), fun() ->
            ?assertStream(
                Arch,
                Dump,
                function_code(
                    Backend, Body, <<-2:32/signed, 16#30, "foo", 16#10, "f">>, <<>>, Range
                )
            )
        end}
     || {Backend, Arch, Range, Dump} <- [
            {jit_aarch64, aarch64, {16#18c, 16#1b0}, exact_compare_atom_aarch64()},
            {jit_arm32, arm32, {16#38, 16#58}, exact_compare_atom_arm32()},
            {jit_x86_64, x86_64, {16#14c, 16#164}, exact_compare_atom_x86_64()}
        ]
    ].

exact_compare_atom_aarch64() ->
    <<
        "   0:	18f9ee47 	ldr	w7, 0xffffffffffff3dc8\n"
        "   4:	eb07033f 	cmp	x25, x7\n"
        "   8:	54fffde1 	b.ne	0xffffffffffffffc4\n"
        "   c:	18f9ede7 	ldr	w7, 0xffffffffffff3dc8\n"
        "  10:	eb07035f 	cmp	x26, x7\n"
        "  14:	54fffd80 	b.eq	0xffffffffffffffc4\n"
        "  18:	b7fff9fe 	tbnz	x30, #63, 0xffffffffffffff54\n"
        "  1c:	d65f03c0 	ret\n"
        "  20:	f9402a87 	ldr	x7, [x20, #80]"
    >>.

exact_compare_atom_arm32() ->
    <<
        "   0:	e24f6a05 	sub	r6, pc, #20480	@ 0x5000\n"
        "   4:	e5166edc 	ldr	r6, [r6, #-3804]	@ 0xfffff124\n"
        "   8:	e599502c 	ldr	r5, [r9, #44]	@ 0x2c\n"
        "   c:	e1550006 	cmp	r5, r6\n"
        "  10:	1afffff0 	bne	0xffffffd8\n"
        "  14:	e24f6a05 	sub	r6, pc, #20480	@ 0x5000\n"
        "  18:	e5166ef0 	ldr	r6, [r6, #-3824]	@ 0xfffff110\n"
        "  1c:	e5995030 	ldr	r5, [r9, #48]	@ 0x30"
    >>.

exact_compare_atom_x86_64() ->
    <<
        "   0:	8b 05 02 3e ff ff    	mov    -0xc1fe(%rip),%eax        # 0xffffffffffff3e08\n"
        "   6:	49 3b 46 58          	cmp    0x58(%r14),%rax\n"
        "   a:	75 cd                	jne    0xffffffffffffffd9\n"
        "   c:	8b 05 f6 3d ff ff    	mov    -0xc20a(%rip),%eax        # 0xffffffffffff3e08\n"
        "  12:	49 3b 46 60          	cmp    0x60(%r14),%rax\n"
        "  16:	74 c1                	je     0xffffffffffffffd9"
    >>.

%% is_tagged_tuple {f,1} {x,0} 3 {atom,1} and select_tuple_arity {x,1} {f,1} with the
%% arities 2 and 3: the header is compared as a whole.
tuple_header_dump_test_() ->
    Body =
        <<?OP_IS_TAGGED_TUPLE, 21, 3, 16#30, 16#12, ?OP_SELECT_TUPLE_ARITY, 16#13, 21, 16#17, 16#40,
            16#20, 21, 16#30, 21, 19>>,
    [
        {atom_to_list(Backend), fun() ->
            ?assertStream(
                Arch,
                Dump,
                function_code(
                    Backend, Body, <<-2:32/signed, 16#30, "foo", 16#10, "f">>, <<>>, Range
                )
            )
        end}
     || {Backend, Arch, Range, Dump} <- [
            {jit_aarch64, aarch64, {16#18c, 16#1cc}, tuple_header_aarch64()},
            {jit_arm32, arm32, {16#38, 16#7c}, tuple_header_arm32()},
            {jit_x86_64, x86_64, {16#14c, 16#19e}, tuple_header_x86_64()}
        ]
    ].

tuple_header_aarch64() ->
    <<
        "   0:	3707fe39 	tbnz	w25, #0, 0xffffffffffffffc4\n"
        "   4:	f85fe327 	ldur	x7, [x25, #-2]\n"
        "   8:	f10300ff 	cmp	x7, #0xc0\n"
        "   c:	54fffdc1 	b.ne	0xffffffffffffffc4\n"
        "  10:	f8406327 	ldur	x7, [x25, #6]\n"
        "  14:	18f9eda8 	ldr	w8, 0xffffffffffff3dc8\n"
        "  18:	eb0800ff 	cmp	x7, x8\n"
        "  1c:	54fffd41 	b.ne	0xffffffffffffffc4\n"
        "  20:	f85fe347 	ldur	x7, [x26, #-2]\n"
        "  24:	f10200ff 	cmp	x7, #0x80\n"
        "  28:	54fffce0 	b.eq	0xffffffffffffffc4\n"
        "  2c:	f10300ff 	cmp	x7, #0xc0\n"
        "  30:	54fffca0 	b.eq	0xffffffffffffffc4\n"
        "  34:	17ffffe4 	b	0xffffffffffffffc4\n"
        "  38:	b7fff8fe 	tbnz	x30, #63, 0xffffffffffffff54\n"
        "  3c:	d65f03c0 	ret"
    >>.

tuple_header_arm32() ->
    <<
        "   0:	e599602c 	ldr	r6, [r9, #44]	@ 0x2c\n"
        "   4:	e3160001 	tst	r6, #1\n"
        "   8:	1afffff2 	bne	0xffffffd8\n"
        "   c:	e5165002 	ldr	r5, [r6, #-2]\n"
        "  10:	e35500c0 	cmp	r5, #192	@ 0xc0\n"
        "  14:	1affffef 	bne	0xffffffd8\n"
        "  18:	e5965002 	ldr	r5, [r6, #2]\n"
        "  1c:	e24f6a05 	sub	r6, pc, #20480	@ 0x5000\n"
        "  20:	e5166ef8 	ldr	r6, [r6, #-3832]	@ 0xfffff108\n"
        "  24:	e1550006 	cmp	r5, r6\n"
        "  28:	1affffea 	bne	0xffffffd8\n"
        "  2c:	e5996030 	ldr	r6, [r9, #48]	@ 0x30\n"
        "  30:	e5165002 	ldr	r5, [r6, #-2]\n"
        "  34:	e3550080 	cmp	r5, #128	@ 0x80\n"
        "  38:	0affffe6 	beq	0xffffffd8\n"
        "  3c:	e35500c0 	cmp	r5, #192	@ 0xc0\n"
        "  40:	0affffe4 	beq	0xffffffd8"
    >>.

tuple_header_x86_64() ->
    <<
        "   0:	49 8b 46 58          	mov    0x58(%r14),%rax\n"
        "   4:	a8 01                	test   $0x1,%al\n"
        "   6:	75 d1                	jne    0xffffffffffffffd9\n"
        "   8:	4c 8b 58 fe          	mov    -0x2(%rax),%r11\n"
        "   c:	49 81 fb c0 00 00 00 	cmp    $0xc0,%r11\n"
        "  13:	75 c4                	jne    0xffffffffffffffd9\n"
        "  15:	4c 8b 58 06          	mov    0x6(%rax),%r11\n"
        "  19:	8b 05 e9 3d ff ff    	mov    -0xc217(%rip),%eax\n"
        "  1f:	49 39 c3             	cmp    %rax,%r11\n"
        "  22:	75 b5                	jne    0xffffffffffffffd9\n"
        "  24:	49 8b 46 60          	mov    0x60(%r14),%rax\n"
        "  28:	4c 8b 58 fe          	mov    -0x2(%rax),%r11\n"
        "  2c:	49 81 fb 80 00 00 00 	cmp    $0x80,%r11\n"
        "  33:	74 a4                	je     0xffffffffffffffd9\n"
        "  35:	49 81 fb c0 00 00 00 	cmp    $0xc0,%r11\n"
        "  3c:	74 9b                	je     0xffffffffffffffd9\n"
        "  3e:	eb 99                	jmp    0xffffffffffffffd9\n"
        "  40:	49 8b 86 e0 00 00 00 	mov    0xe0(%r14),%rax\n"
        "  47:	48 85 c0             	test   %rax,%rax\n"
        "  4a:	0f 8c 0d 00 00 00    	jl     0x5d\n"
        "  50:	ff e0                	jmp    *%rax"
    >>.

%% is_ge {f,1} {tr,{x,0},integer} {integer,3} and is_ge {f,1} {integer,3} {tr,{x,1},integer}:
%% the sign of a large integer tells the result, and there is nothing else to compare.
integer_and_literal_dump_test_() ->
    Body = <<?OP_IS_GE, 21, 16#57, 3, 0, 16#31, ?OP_IS_GE, 21, 16#31, 16#57, 16#13, 0, 19>>,
    [
        {atom_to_list(Backend), fun() ->
            ?assertStream(
                Arch,
                Dump,
                function_code(Backend, Body, ?ATOMS_FUNCTION, <<3:32, 1:32, 0, 32>>, Range)
            )
        end}
     || {Backend, Arch, Range, Dump} <- [
            {jit_aarch64, aarch64, {16#18c, 16#1e4}, integer_and_literal_aarch64()},
            {jit_arm32, arm32, {16#38, 16#98}, integer_and_literal_arm32()},
            {jit_x86_64, x86_64, {16#14c, 16#1b2}, integer_and_literal_x86_64()}
        ]
    ].

integer_and_literal_aarch64() ->
    <<
        "   0:	92400f27 	and	x7, x25, #0xf\n"
        "   4:	f1003cff 	cmp	x7, #0xf\n"
        "   8:	540000e0 	b.eq	0x24\n"
        "   c:	927ef727 	and	x7, x25, #0xfffffffffffffffc\n"
        "  10:	f94000e7 	ldr	x7, [x7]\n"
        "  14:	924014e7 	and	x7, x7, #0x3f\n"
        "  18:	f10020ff 	cmp	x7, #0x8\n"
        "  1c:	54fffd41 	b.ne	0xffffffffffffffc4\n"
        "  20:	14000003 	b	0x2c\n"
        "  24:	f100ff3f 	cmp	x25, #0x3f\n"
        "  28:	54fffceb 	b.lt	0xffffffffffffffc4\n"
        "  2c:	92400f47 	and	x7, x26, #0xf\n"
        "  30:	f1003cff 	cmp	x7, #0xf\n"
        "  34:	540000e0 	b.eq	0x50\n"
        "  38:	927ef747 	and	x7, x26, #0xfffffffffffffffc\n"
        "  3c:	f94000e7 	ldr	x7, [x7]\n"
        "  40:	924014e7 	and	x7, x7, #0x3f\n"
        "  44:	f10020ff 	cmp	x7, #0x8\n"
        "  48:	54fffbe0 	b.eq	0xffffffffffffffc4\n"
        "  4c:	14000003 	b	0x58\n"
        "  50:	f100ff5f 	cmp	x26, #0x3f\n"
        "  54:	54fffb8c 	b.gt	0xffffffffffffffc4"
    >>.

integer_and_literal_arm32() ->
    <<
        "   0:	e599602c 	ldr	r6, [r9, #44]	@ 0x2c\n"
        "   4:	e206c00f 	and	ip, r6, #15\n"
        "   8:	e35c000f 	cmp	ip, #15\n"
        "   c:	0a000005 	beq	0x28\n"
        "  10:	e3c65003 	bic	r5, r6, #3\n"
        "  14:	e5955000 	ldr	r5, [r5]\n"
        "  18:	e205503f 	and	r5, r5, #63	@ 0x3f\n"
        "  1c:	e3550008 	cmp	r5, #8\n"
        "  20:	1affffec 	bne	0xffffffd8\n"
        "  24:	ea000001 	b	0x30\n"
        "  28:	e356003f 	cmp	r6, #63	@ 0x3f\n"
        "  2c:	baffffe9 	blt	0xffffffd8\n"
        "  30:	e5996030 	ldr	r6, [r9, #48]	@ 0x30\n"
        "  34:	e206c00f 	and	ip, r6, #15\n"
        "  38:	e35c000f 	cmp	ip, #15\n"
        "  3c:	0a000005 	beq	0x58\n"
        "  40:	e3c65003 	bic	r5, r6, #3\n"
        "  44:	e5955000 	ldr	r5, [r5]\n"
        "  48:	e205503f 	and	r5, r5, #63	@ 0x3f\n"
        "  4c:	e3550008 	cmp	r5, #8\n"
        "  50:	0affffe0 	beq	0xffffffd8\n"
        "  54:	ea000001 	b	0x60\n"
        "  58:	e356003f 	cmp	r6, #63	@ 0x3f\n"
        "  5c:	caffffdd 	bgt	0xffffffd8"
    >>.

integer_and_literal_x86_64() ->
    <<
        "   0:	49 8b 46 58          	mov    0x58(%r14),%rax\n"
        "   4:	4c 8d 58 f1          	lea    -0xf(%rax),%r11\n"
        "   8:	41 f6 c3 0f          	test   $0xf,%r11b\n"
        "   c:	0f 84 19 00 00 00    	je     0x2b\n"
        "  12:	49 89 c3             	mov    %rax,%r11\n"
        "  15:	49 83 e3 fc          	and    $0xfffffffffffffffc,%r11\n"
        "  19:	4d 8b 1b             	mov    (%r11),%r11\n"
        "  1c:	41 83 e3 3f          	and    $0x3f,%r11d\n"
        "  20:	49 83 fb 08          	cmp    $0x8,%r11\n"
        "  24:	75 b3                	jne    0xffffffffffffffd9\n"
        "  26:	e9 06 00 00 00       	jmp    0x31\n"
        "  2b:	48 83 f8 3f          	cmp    $0x3f,%rax\n"
        "  2f:	7c a8                	jl     0xffffffffffffffd9\n"
        "  31:	49 8b 46 60          	mov    0x60(%r14),%rax\n"
        "  35:	4c 8d 58 f1          	lea    -0xf(%rax),%r11\n"
        "  39:	41 f6 c3 0f          	test   $0xf,%r11b\n"
        "  3d:	0f 84 19 00 00 00    	je     0x5c\n"
        "  43:	49 89 c3             	mov    %rax,%r11\n"
        "  46:	49 83 e3 fc          	and    $0xfffffffffffffffc,%r11\n"
        "  4a:	4d 8b 1b             	mov    (%r11),%r11\n"
        "  4d:	41 83 e3 3f          	and    $0x3f,%r11d\n"
        "  51:	49 83 fb 08          	cmp    $0x8,%r11\n"
        "  55:	74 82                	je     0xffffffffffffffd9\n"
        "  57:	e9 0a 00 00 00       	jmp    0x66\n"
        "  5c:	48 83 f8 3f          	cmp    $0x3f,%rax\n"
        "  60:	0f 8f 73 ff ff ff    	jg     0xffffffffffffffd9"
    >>.

%% is_ge {f,1} {x,0} {x,1}: the operands are tested and compared where they are.
operands_in_registers_dump_test_() ->
    Body = <<?OP_IS_GE, 21, 3, 16#13, 19>>,
    [
        {atom_to_list(Backend), fun() ->
            ?assertStream(Arch, Dump, function_code(Backend, Body, ?ATOMS_FUNCTION, <<>>, Range))
        end}
     || {Backend, Arch, Range, Dump} <- [
            {jit_aarch64, aarch64, {16#18c, 16#1bc}, operands_in_registers_aarch64()}
        ]
    ].

operands_in_registers_aarch64() ->
    <<
        "   0:	8a1a0331 	and	x17, x25, x26\n"
        "   4:	92400e31 	and	x17, x17, #0xf\n"
        "   8:	f1003e3f 	cmp	x17, #0xf\n"
        "   c:	540000e0 	b.eq	0x28\n"
        "  10:	aa1903e0 	mov	x0, x25\n"
        "  14:	aa1a03e1 	mov	x1, x26\n"
        "  18:	f90072be 	str	x30, [x21, #224]\n"
        "  1c:	94000029 	bl	0xc0\n"
        "  20:	f94072be 	ldr	x30, [x21, #224]\n"
        "  24:	14000002 	b	0x2c\n"
        "  28:	eb1a033f 	cmp	x25, x26\n"
        "  2c:	54fffccb 	b.lt	0xffffffffffffffc4"
    >>.

%% is_map {f,1} {x,0}, put_list {x,0} {x,1} {x,2} and put_tuple2 {x,1} {list,[{x,0},{x,2}]}:
%% on aarch64, the operand is tested where it is and the tagged pointers are written to
%% the registers of the results.
results_in_registers_dump_test_() ->
    Body =
        <<?OP_IS_MAP, 21, 3, ?OP_PUT_LIST, 3, 16#13, 16#23, ?OP_PUT_TUPLE2, 16#13, 16#17, 16#20, 3,
            16#23, 19>>,
    [
        {atom_to_list(Backend), fun() ->
            ?assertStream(Arch, Dump, function_code(Backend, Body, ?ATOMS_FUNCTION, <<>>, Range))
        end}
     || {Backend, Arch, Range, Dump} <- [
            {jit_aarch64, aarch64, {16#18c, 16#1b8}, results_in_registers_aarch64()}
        ]
    ].

results_in_registers_aarch64() ->
    <<
        "   0:	3707fe39 	tbnz	w25, #0, 0xffffffffffffffc4\n"
        "   4:	f85fe327 	ldur	x7, [x25, #-2]\n"
        "   8:	924014f0 	and	x16, x7, #0x3f\n"
        "   c:	f100b21f 	cmp	x16, #0x2c\n"
        "  10:	54fffda1 	b.ne	0xffffffffffffffc4\n"
        "  14:	a88166da 	stp	x26, x25, [x22], #16\n"
        "  18:	d1003edb 	sub	x27, x22, #0xf\n"
        "  1c:	d2801007 	mov	x7, #0x80\n"
        "  20:	a881e6c7 	stp	x7, x25, [x22], #24\n"
        "  24:	f81f82db 	stur	x27, [x22, #-8]\n"
        "  28:	d1005ada 	sub	x26, x22, #0x16"
    >>.

%% On aarch64, the first store of a term advances the heap pointer (x22), and the last
%% instruction computes the term from it. Between them there must be no call, hence no
%% branch: what a call gives has to be loaded before.
built_terms_test_() ->
    X0 = <<16#03>>,
    X1 = <<16#13>>,
    X5 = <<16#53>>,
    X17 = <<16#0B, 17>>,
    Y1 = <<16#14>>,
    Atom = <<16#12>>,
    Bignum = <<16#D9, 16#7FFFFFFFFFFFFFFF:64>>,
    Literal = fun(Index) -> <<16#47, (Index bsl 4)>> end,
    Tuple = fun(Dest, Elements) ->
        <<?OP_PUT_TUPLE2, Dest/binary, 16#17, (compact_literal(length(Elements)))/binary,
            (iolist_to_binary(Elements))/binary>>
    end,
    Update = fun(Size, Updates) ->
        <<?OP_UPDATE_RECORD, 16#22, (compact_literal(Size))/binary, X0/binary, X1/binary, 16#17,
            (compact_literal(2 * length(Updates)))/binary,
            <<
                <<(compact_literal(Index))/binary, Value/binary>>
             || {Index, Value} <- Updates
            >>/binary>>
    end,
    Around = fun(Before, Term, After) ->
        lists:duplicate(Before, X0) ++ [Term] ++ lists:duplicate(After, X5)
    end,
    [
        {
            lists:flatten(io_lib:format("~s ~p", [Name, Words])),
            ?_assertEqual(Words, built_term_words(Body))
        }
     || {Name, Words, Body} <-
            [
                {"list", 2, <<?OP_PUT_LIST, Head/binary, Tail/binary, X1/binary>>}
             || Head <- [X0, Y1, X17, Atom, Literal(0), Bignum],
                Tail <- [X0, X5, X17, Literal(1), Bignum]
            ] ++
                [
                    {"tuple", Before + 1 + After + 1, Tuple(Dest, Around(Before, Term, After))}
                 || Before <- [0, 1, 2, 3],
                    After <- [0, 1, 2, 3],
                    Term <- [X0, X17, Y1, Atom, Literal(0), Bignum],
                    Dest <- [X0, X5, X17, Y1]
                ] ++
                [
                    {"tuple of literals", Size + 1,
                        Tuple(X0, [Literal(Index) || Index <- lists:seq(1, Size)])}
                 || Size <- lists:seq(1, 8)
                ] ++
                [
                    {"wide tuple", Size + 1, Tuple(X1, Around(Size - 1, Literal(0), 0))}
                 || Size <- [30, 31, 32, 61, 62]
                ] ++
                %% These are not built by build_term/4
                [
                    {"wide tuple", none, Tuple(X1, Around(Size - 1, Literal(0), 0))}
                 || Size <- [63, 64, 600]
                ] ++
                [
                    {"tuple of literals", none,
                        Tuple(X0, [Literal(Index) || Index <- lists:seq(1, Size)])}
                 || Size <- [9, 15]
                ] ++
                [
                    {"record", Size + 1, Update(Size, [{Index, Value} || Index <- Indexes])}
                 || Size <- [2, 3, 4, 5, 62],
                    Value <- [X0, Literal(0), Bignum],
                    Indexes <- [[1], [2], [Size], [1, 2]]
                ] ++
                [{"record", none, Update(63, [{2, X0}])}]
    ].

compact_literal(Value) when Value < 16 -> <<Value:4, 0:4>>;
compact_literal(Value) when Value < 2048 -> <<(Value bsr 8):3, 1:2, 0:3, (Value band 16#FF)>>.

%% The number of words of the term that Body builds, a single one
built_term_words(Body) ->
    Stream = function_stream(jit_aarch64, <<Body/binary, 19>>, ?ATOMS_FUNCTION, <<>>),
    <<InfoSize:32, _Info:InfoSize/binary, Code/binary>> = Stream,
    Instructions = [I || <<I:32/little>> <= binary:part(Code, 0, byte_size(Code) band (bnot 3))],
    case lists:dropwhile(fun(I) -> advance(I) =:= false end, Instructions) of
        [First | Tail] ->
            {Between, [Last | Tail1]} = lists:splitwith(
                fun(I) -> I band 16#FFC003E0 =/= 16#D10002C0 end, Tail
            ),
            %% Branches and calls
            [] = [I || I <- Between, (I bsr 26) band 7 =:= 5],
            [] = [I || I <- Between ++ Tail1, advance(I) =/= false],
            Bytes = advance(First),
            %% The tag is 1 for a list and 2 for the others
            Tag = Bytes - ((Last bsr 10) band 16#FFF),
            true = Tag =:= 1 orelse Tag =:= 2,
            %% Two words with an stp, one with the stur that ends a term of an odd size
            Pairs = length([I || I <- [First | Between], I band 16#FE4003E0 =:= 16#A80002C0]),
            Singles = length([I || I <- Between, I band 16#FFE00FE0 =:= 16#F80002C0]),
            Bytes = (2 * Pairs + Singles) * 8,
            Bytes div 8;
        [] ->
            none
    end.

%% The bytes that a post-indexed stp adds to x22
advance(I) when I band 16#FFC003E0 =:= 16#A88002C0 -> ((I bsr 15) band 16#7F) * 8;
advance(_) -> false.
