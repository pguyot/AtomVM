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

-module(jit_riscv32_tests).

-include_lib("eunit/include/eunit.hrl").

-include("jit/include/jit.hrl").
-include("jit/src/term.hrl").
-include("jit/src/default_atoms.hrl").
-include("jit/src/primitives.hrl").
-include("jit_tests_common.hrl").

-define(BACKEND, jit_riscv32).

% disassembly obtained with:
% arm-elf-objdump -b binary -D dump.bin -M arm

call_primitive_0_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    {State1, ResultReg} = ?BACKEND:call_primitive(State0, 0, [ctx, jit_state]),
    ?assertEqual(t6, ResultReg),
    Stream = ?BACKEND:stream(State1),
    Dump =
        <<
            "   0:	0009af83          	lw	t6,0(s3)\n"
            "   4:	1141                	addi	sp,sp,-16\n"
            "   6:	c006                	sw	ra,0(sp)\n"
            "   8:	0344a423          	sw	s4,40(s1)\n"
            "   c:	9f82                	jalr	t6\n"
            "   e:	8faa                	mv	t6,a0\n"
            "  10:	4082                	lw	ra,0(sp)\n"
            "  12:	0141                	addi	sp,sp,16\n"
            "  14:	0284aa03          	lw	s4,40(s1)"
        >>,
    ?assertStream(riscv32, Dump, Stream).

call_primitive_1_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    {State1, ResultReg} = ?BACKEND:call_primitive(State0, 1, [ctx, jit_state]),
    ?assertEqual(t6, ResultReg),
    Stream = ?BACKEND:stream(State1),
    Dump =
        <<
            "   0:	0049af83          	lw	t6,4(s3)\n"
            "   4:	1141                	addi	sp,sp,-16\n"
            "   6:	c006                	sw	ra,0(sp)\n"
            "   8:	0344a423          	sw	s4,40(s1)\n"
            "   c:	9f82                	jalr	t6\n"
            "   e:	8faa                	mv	t6,a0\n"
            "  10:	4082                	lw	ra,0(sp)\n"
            "  12:	0141                	addi	sp,sp,16\n"
            "  14:	0284aa03          	lw	s4,40(s1)"
        >>,
    ?assertStream(riscv32, Dump, Stream).

call_primitive_2_args_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    {State1, ResultReg} = ?BACKEND:call_primitive(State0, 2, [ctx, 42, 43, 44]),
    ?assertEqual(t6, ResultReg),
    Stream = ?BACKEND:stream(State1),
    Dump =
        <<
            "   0:	0089af83          	lw	t6,8(s3)\n"
            "   4:	1141                	addi	sp,sp,-16\n"
            "   6:	c006                	sw	ra,0(sp)\n"
            "   8:	02a00513          	li	a0,42\n"
            "   c:	02b00593          	li	a1,43\n"
            "  10:	02c00613          	li	a2,44\n"
            "  14:	0344a423          	sw	s4,40(s1)\n"
            "  18:	9f82                	jalr	t6\n"
            "  1a:	8faa                	mv	t6,a0\n"
            "  1c:	4082                	lw	ra,0(sp)\n"
            "  1e:	0141                	addi	sp,sp,16\n"
            "  20:	0284aa03          	lw	s4,40(s1)"
        >>,
    ?assertStream(riscv32, Dump, Stream).

call_primitive_5_args_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    State1 = ?BACKEND:call_primitive_last(State0, ?PRIM_ALLOCATE, [ctx, jit_state, 16, 32, 2]),
    Stream = ?BACKEND:stream(State1),
    Dump =
        <<
            "   0:	0149af83          	lw	t6,20(s3)\n"
            "   4:	4541                	li	a0,16\n"
            "   6:	02000593          	li	a1,32\n"
            "   a:	4609                	li	a2,2\n"
            "   c:	0344a423          	sw	s4,40(s1)\n"
            "  10:	8f82                	jr	t6"
        >>,
    ?assertStream(riscv32, Dump, Stream).

call_primitive_6_args_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    % Get bin_ptr from x_reg 0 (similar to get_list_test pattern)
    {State1, RegA} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
    {State2, RegA} = ?BACKEND:and_(State1, {free, RegA}, ?TERM_PRIMARY_CLEAR_MASK),
    % Get another register for the last parameter to test {free, Reg} handling
    {State3, OtherReg} = ?BACKEND:move_to_native_register(State2, {x_reg, 1}),
    % Call PRIM_BITSTRING_EXTRACT_INTEGER with 6 arguments
    {State4, _ResultReg} = ?BACKEND:call_primitive(State3, ?PRIM_BITSTRING_EXTRACT_INTEGER, [
        ctx, jit_state, {free, RegA}, 64, 8, {free, OtherReg}
    ]),
    Stream = ?BACKEND:stream(State4),
    Dump =
        <<
            "   0:	02c4af83          	lw	t6,44(s1)\n"
            "   4:	ffcfff93          	andi	t6,t6,-4\n"
            "   8:	0304af03          	lw	t5,48(s1)\n"
            "   c:	0b800e93          	li	t4,184\n"
            "  10:	9ece                	add	t4,t4,s3\n"
            "  12:	000eae83          	lw	t4,0(t4)\n"
            "  16:	1141                	addi	sp,sp,-16\n"
            "  18:	c006                	sw	ra,0(sp)\n"
            "  1a:	857e                	mv	a0,t6\n"
            "  1c:	04000593          	li	a1,64\n"
            "  20:	4621                	li	a2,8\n"
            "  22:	86fa                	mv	a3,t5\n"
            "  24:	0344a423          	sw	s4,40(s1)\n"
            "  28:	9e82                	jalr	t4\n"
            "  2a:	8eaa                	mv	t4,a0\n"
            "  2c:	4082                	lw	ra,0(sp)\n"
            "  2e:	0141                	addi	sp,sp,16\n"
            "  30:	0284aa03          	lw	s4,40(s1)"
        >>,
    ?assertStream(riscv32, Dump, Stream).

call_primitive_extended_regs_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    {State1, RegA} = ?BACKEND:call_primitive(State0, ?PRIM_EXTENDED_REGISTER_PTR, [ctx, 19]),
    {State2, RegB} = ?BACKEND:call_primitive(State1, ?PRIM_EXTENDED_REGISTER_PTR, [ctx, 20]),
    {State3, RegC} = ?BACKEND:call_primitive(State2, ?PRIM_EXTENDED_REGISTER_PTR, [ctx, 19]),
    {State4, ResultReg} = ?BACKEND:call_primitive(State3, ?PRIM_PUT_LIST, [
        ctx, {free, {ptr, RegA}}, {free, {ptr, RegB}}
    ]),
    State5 = ?BACKEND:move_to_vm_register(State4, ResultReg, {ptr, RegC}),
    State6 = ?BACKEND:free_native_registers(State5, [ResultReg, {ptr, RegC}]),
    ?BACKEND:assert_all_native_free(State6),
    Stream = ?BACKEND:stream(State6),
    Dump = <<
        "   0:	0489af83          	lw	t6,72(s3)\n"
        "   4:	1141                	addi	sp,sp,-16\n"
        "   6:	c006                	sw	ra,0(sp)\n"
        "   8:	454d                	li	a0,19\n"
        "   a:	9f82                	jalr	t6\n"
        "   c:	8faa                	mv	t6,a0\n"
        "   e:	4082                	lw	ra,0(sp)\n"
        "  10:	0141                	addi	sp,sp,16\n"
        "  12:	0489af03          	lw	t5,72(s3)\n"
        "  16:	1141                	addi	sp,sp,-16\n"
        "  18:	c006                	sw	ra,0(sp)\n"
        "  1a:	c27e                	sw	t6,4(sp)\n"
        "  1c:	4551                	li	a0,20\n"
        "  1e:	9f02                	jalr	t5\n"
        "  20:	8f2a                	mv	t5,a0\n"
        "  22:	4082                	lw	ra,0(sp)\n"
        "  24:	4f92                	lw	t6,4(sp)\n"
        "  26:	0141                	addi	sp,sp,16\n"
        "  28:	0489ae83          	lw	t4,72(s3)\n"
        "  2c:	1141                	addi	sp,sp,-16\n"
        "  2e:	c006                	sw	ra,0(sp)\n"
        "  30:	c27e                	sw	t6,4(sp)\n"
        "  32:	c47a                	sw	t5,8(sp)\n"
        "  34:	454d                	li	a0,19\n"
        "  36:	9e82                	jalr	t4\n"
        "  38:	8eaa                	mv	t4,a0\n"
        "  3a:	4082                	lw	ra,0(sp)\n"
        "  3c:	4f92                	lw	t6,4(sp)\n"
        "  3e:	4f22                	lw	t5,8(sp)\n"
        "  40:	0141                	addi	sp,sp,16\n"
        "  42:	0349ae03          	lw	t3,52(s3)\n"
        "  46:	1141                	addi	sp,sp,-16\n"
        "  48:	c006                	sw	ra,0(sp)\n"
        "  4a:	c276                	sw	t4,4(sp)\n"
        "  4c:	000fa503          	lw	a0,0(t6)\n"
        "  50:	000f2583          	lw	a1,0(t5)\n"
        "  54:	0344a423          	sw	s4,40(s1)\n"
        "  58:	9e02                	jalr	t3\n"
        "  5a:	8e2a                	mv	t3,a0\n"
        "  5c:	4082                	lw	ra,0(sp)\n"
        "  5e:	4e92                	lw	t4,4(sp)\n"
        "  60:	0141                	addi	sp,sp,16\n"
        "  62:	0284aa03          	lw	s4,40(s1)\n"
        "  66:	01cea023          	sw	t3,0(t4)"
    >>,
    ?assertStream(riscv32, Dump, Stream).

call_primitive_few_free_regs_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    {State1, t6} = ?BACKEND:move_to_native_register(State0, 1),
    {State2, t5} = ?BACKEND:move_to_native_register(State1, 2),
    {State3, t4} = ?BACKEND:move_to_native_register(State2, 3),
    {State4, t3} = ?BACKEND:move_to_native_register(State3, 4),
    {State5, t2} = ?BACKEND:move_to_native_register(State4, 5),
    {State6, ResultReg} = ?BACKEND:call_primitive(State5, ?PRIM_BITSTRING_INSERT_INTEGER, [
        t5, t6, {free, t3}, t4, {free, t2}
    ]),
    State7 = ?BACKEND:free_native_registers(State6, [ResultReg, t5, t6, t4]),
    ?BACKEND:assert_all_native_free(State7),
    Stream = ?BACKEND:stream(State7),
    Dump = <<
        "   0:	4f85                	li	t6,1\n"
        "   2:	4f09                	li	t5,2\n"
        "   4:	4e8d                	li	t4,3\n"
        "   6:	4e11                	li	t3,4\n"
        "   8:	4395                	li	t2,5\n"
        "   a:	0e400313          	li	t1,228\n"
        "   e:	934e                	add	t1,t1,s3\n"
        "  10:	00032303          	lw	t1,0(t1)\n"
        "  14:	1141                	addi	sp,sp,-16\n"
        "  16:	c006                	sw	ra,0(sp)\n"
        "  18:	c27e                	sw	t6,4(sp)\n"
        "  1a:	c47a                	sw	t5,8(sp)\n"
        "  1c:	c676                	sw	t4,12(sp)\n"
        "  1e:	857a                	mv	a0,t5\n"
        "  20:	85fe                	mv	a1,t6\n"
        "  22:	8672                	mv	a2,t3\n"
        "  24:	86f6                	mv	a3,t4\n"
        "  26:	871e                	mv	a4,t2\n"
        "  28:	0344a423          	sw	s4,40(s1)\n"
        "  2c:	9302                	jalr	t1\n"
        "  2e:	832a                	mv	t1,a0\n"
        "  30:	4082                	lw	ra,0(sp)\n"
        "  32:	4f92                	lw	t6,4(sp)\n"
        "  34:	4f22                	lw	t5,8(sp)\n"
        "  36:	4eb2                	lw	t4,12(sp)\n"
        "  38:	0141                	addi	sp,sp,16\n"
        "  3a:	0284aa03          	lw	s4,40(s1)"
    >>,
    ?assertStream(riscv32, Dump, Stream).

call_ext_only_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    State1 = ?BACKEND:decrement_reductions_and_maybe_schedule_next(State0, 2#1),
    State2 = ?BACKEND:call_primitive_last(State1, ?PRIM_CALL_EXT, [ctx, jit_state, offset, 2, 2, -1]),
    Stream = ?BACKEND:stream(State2),
    Dump = <<
        "   0:	00892f83          	lw	t6,8(s2)\n"
        "   4:	1ffd                	addi	t6,t6,-1\n"
        "   6:	01f92423          	sw	t6,8(s2)\n"
        "   a:	000f9e63          	bnez	t6,0x26\n"
        "   e:	00000f97          	auipc	t6,0x0\n"
        "  12:	0fe1                	addi	t6,t6,24 # 0x26\n"
        "  14:	0001                	nop\n"
        "  16:	01f92223          	sw	t6,4(s2)\n"
        "  1a:	0089af83          	lw	t6,8(s3)\n"
        "  1e:	4505                	li	a0,1\n"
        "  20:	0344a423          	sw	s4,40(s1)\n"
        "  24:	8f82                	jr	t6\n"
        "  26:	0109af83          	lw	t6,16(s3)\n"
        "  2a:	02a00513          	li	a0,42\n"
        "  2e:	4589                	li	a1,2\n"
        "  30:	4609                	li	a2,2\n"
        "  32:	56fd                	li	a3,-1\n"
        "  34:	0344a423          	sw	s4,40(s1)\n"
        "  38:	8f82                	jr	t6"
    >>,
    ?assertStream(riscv32, Dump, Stream).

call_primitive_last_5_args_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    {State1, RegA} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
    State2 = ?BACKEND:call_primitive_last(State1, ?PRIM_RAISE_ERROR_TUPLE, [
        ctx, jit_state, offset, ?CASE_CLAUSE_ATOM, {free, RegA}
    ]),
    Stream = ?BACKEND:stream(State2),
    Dump = <<
        "   0:	02c4af83          	lw	t6,44(s1)\n"
        "   4:	04c9af03          	lw	t5,76(s3)\n"
        "   8:	4521                	li	a0,8\n"
        "   a:	2cb00593          	li	a1,715\n"
        "   e:	867e                	mv	a2,t6\n"
        "  10:	0344a423          	sw	s4,40(s1)\n"
        "  14:	8f02                	jr	t5"
    >>,
    ?assertStream(riscv32, Dump, Stream).

call_ext_last_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    State1 = ?BACKEND:decrement_reductions_and_maybe_schedule_next(State0, 2#1),
    State2 = ?BACKEND:call_primitive_last(State1, ?PRIM_CALL_EXT, [ctx, jit_state, offset, 2, 2, 10]),
    Stream = ?BACKEND:stream(State2),
    Dump = <<
        "   0:	00892f83          	lw	t6,8(s2)\n"
        "   4:	1ffd                	addi	t6,t6,-1\n"
        "   6:	01f92423          	sw	t6,8(s2)\n"
        "   a:	000f9e63          	bnez	t6,0x26\n"
        "   e:	00000f97          	auipc	t6,0x0\n"
        "  12:	0fe1                	addi	t6,t6,24 # 0x26\n"
        "  14:	0001                	nop\n"
        "  16:	01f92223          	sw	t6,4(s2)\n"
        "  1a:	0089af83          	lw	t6,8(s3)\n"
        "  1e:	4505                	li	a0,1\n"
        "  20:	0344a423          	sw	s4,40(s1)\n"
        "  24:	8f82                	jr	t6\n"
        "  26:	0109af83          	lw	t6,16(s3)\n"
        "  2a:	02a00513          	li	a0,42\n"
        "  2e:	4589                	li	a1,2\n"
        "  30:	4609                	li	a2,2\n"
        "  32:	46a9                	li	a3,10\n"
        "  34:	0344a423          	sw	s4,40(s1)\n"
        "  38:	8f82                	jr	t6"
    >>,
    ?assertStream(riscv32, Dump, Stream).

call_primitive_last_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    State1 = ?BACKEND:call_primitive_last(State0, 0, [ctx, jit_state, 42]),
    Stream = ?BACKEND:stream(State1),
    Dump =
        <<
            "   0:	0009af83          	lw	t6,0(s3)\n"
            "   4:	02a00513          	li	a0,42\n"
            "   8:	0344a423          	sw	s4,40(s1)\n"
            "   c:	8f82                	jr	t6"
        >>,
    ?assertStream(riscv32, Dump, Stream).

return_if_not_equal_to_ctx_test_() ->
    {setup,
        fun() ->
            ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0))
        end,
        fun(State0) ->
            [
                ?_test(begin
                    {State1, ResultReg} = ?BACKEND:call_primitive(
                        State0, ?PRIM_PROCESS_SIGNAL_MESSAGES, [
                            ctx, jit_state
                        ]
                    ),
                    ?assertEqual(t6, ResultReg),
                    State2 = ?BACKEND:return_if_not_equal_to_ctx(State1, {free, ResultReg}),
                    Stream = ?BACKEND:stream(State2),
                    Dump =
                        <<
                            "   0:	0549af83          	lw	t6,84(s3)\n"
                            "   4:	1141                	addi	sp,sp,-16\n"
                            "   6:	c006                	sw	ra,0(sp)\n"
                            "   8:	0344a423          	sw	s4,40(s1)\n"
                            "   c:	9f82                	jalr	t6\n"
                            "   e:	8faa                	mv	t6,a0\n"
                            "  10:	4082                	lw	ra,0(sp)\n"
                            "  12:	0141                	addi	sp,sp,16\n"
                            "  14:	0284aa03          	lw	s4,40(s1)\n"
                            "  18:	009f8463          	beq	t6,s1,0x20\n"
                            "  1c:	857e                	mv	a0,t6\n"
                            "  1e:	8082                	ret"
                        >>,
                    ?assertStream(riscv32, Dump, Stream)
                end),
                ?_test(begin
                    {State1, ResultReg} = ?BACKEND:call_primitive(
                        State0, ?PRIM_PROCESS_SIGNAL_MESSAGES, [
                            ctx, jit_state
                        ]
                    ),
                    ?assertEqual(t6, ResultReg),
                    {State2, OtherReg} = ?BACKEND:copy_to_native_register(State1, ResultReg),
                    ?assertEqual(t5, OtherReg),
                    State3 = ?BACKEND:return_if_not_equal_to_ctx(State2, {free, OtherReg}),
                    Stream = ?BACKEND:stream(State3),
                    Dump =
                        <<
                            "   0:	0549af83          	lw	t6,84(s3)\n"
                            "   4:	1141                	addi	sp,sp,-16\n"
                            "   6:	c006                	sw	ra,0(sp)\n"
                            "   8:	0344a423          	sw	s4,40(s1)\n"
                            "   c:	9f82                	jalr	t6\n"
                            "   e:	8faa                	mv	t6,a0\n"
                            "  10:	4082                	lw	ra,0(sp)\n"
                            "  12:	0141                	addi	sp,sp,16\n"
                            "  14:	0284aa03          	lw	s4,40(s1)\n"
                            "  18:	8f7e                	mv	t5,t6\n"
                            "  1a:	009f0463          	beq	t5,s1,0x22\n"
                            "  1e:	857a                	mv	a0,t5\n"
                            "  20:	8082                	ret"
                        >>,
                    ?assertStream(riscv32, Dump, Stream)
                end)
            ]
        end}.

move_to_cp_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    State1 = ?BACKEND:move_to_cp(State0, {y_reg, 0}),
    Stream = ?BACKEND:stream(State1),
    Dump =
        <<
            "   0:	000a2f83          	lw	t6,0(s4)\n"
            "   4:	07f4a823          	sw	t6,112(s1)\n"
            "   8:	004a2f83          	lw	t6,4(s4)\n"
            "   c:	07f4aa23          	sw	t6,116(s1)"
        >>,
    ?assertStream(riscv32, Dump, Stream).

increment_sp_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    State1 = ?BACKEND:increment_sp(State0, 7),
    Stream = ?BACKEND:stream(State1),
    Dump =
        <<
            "   0:	0a71                	addi	s4,s4,28"
        >>,
    ?assertStream(riscv32, Dump, Stream).

call_primitive_direct_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    State1 = ?BACKEND:call_primitive_direct(State0, 7, [ctx, jit_state, 3]),
    Dump = <<
        "   0:\t01c9af83          \tlw\tt6,28(s3)\n"
        "   4:\t1141                \taddi\tsp,sp,-16\n"
        "   6:\tc006                \tsw\tra,0(sp)\n"
        "   8:\t450d                \tli\ta0,3\n"
        "   a:\t0344a423          \tsw\ts4,40(s1)\n"
        "   e:\t9f82                \tjalr\tt6\n"
        "  10:\t8faa                \tmv\tt6,a0\n"
        "  12:\t4082                \tlw\tra,0(sp)\n"
        "  14:\t0141                \taddi\tsp,sp,16\n"
        "  16:\t001fff13          \tandi\tt5,t6,1\n"
        "  1a:\t000f1463          \tbnez\tt5,0x22\n"
        "  1e:\t857e                \tmv\ta0,t6\n"
        "  20:\t8082                \tret\n"
        "  22:\t0284aa03          \tlw\ts4,40(s1)\n"
        "  26:\t01892a83          \tlw\ts5,24(s2)\n"
        "  2a:\tffefff93          \tandi\tt6,t6,-2\n"
        "  2e:\t8f82                \tjr\tt6"
    >>,
    ?assertStream(riscv32, Dump, ?BACKEND:stream(State1)).

call_ext_last_direct_test() ->
    State0 = ?BACKEND:set_constants_counts(
        ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
        ?CONSTANTS_COUNTS
    ),
    State1 = ?BACKEND:call_ext_last_direct(State0, 7, 3, 2, [ctx, jit_state, 0, 1, 3, 2]),
    Dump =
        <<"   0:	060aaf83          	lw	t6,96(s5)\n   4:	000faf03          	lw	t5,0(t6)\n   8:	ff9f0e93          	addi	t4,t5,-7\n   c:	020e9963          	bnez	t4,0x3e\n  10:	000f7f13          	andi	t5,t5,0\n  14:	9ffa                	add	t6,t6,t5\n  16:	01e92223          	sw	t5,4(s2)\n  1a:	008a2e83          	lw	t4,8(s4)\n  1e:	07d4a823          	sw	t4,112(s1)\n  22:	00ca2e83          	lw	t4,12(s4)\n  26:	07d4aa23          	sw	t4,116(s1)\n  2a:	0a41                	addi	s4,s4,16\n  2c:	004faf03          	lw	t5,4(t6)\n  30:	008faf83          	lw	t6,8(t6)\n  34:	01e92023          	sw	t5,0(s2)\n  38:	044f2a83          	lw	s5,68(t5)\n  3c:	8f82                	jr	t6\n  3e:	01c9af83          	lw	t6,28(s3)\n  42:	1141                	addi	sp,sp,-16\n  44:	c006                	sw	ra,0(sp)\n  46:	4501                	li	a0,0\n  48:	4585                	li	a1,1\n  4a:	460d                	li	a2,3\n  4c:	4689                	li	a3,2\n  4e:	0344a423          	sw	s4,40(s1)\n  52:	9f82                	jalr	t6\n  54:	8faa                	mv	t6,a0\n  56:	4082                	lw	ra,0(sp)\n  58:	0141                	addi	sp,sp,16\n  5a:	001fff13          	andi	t5,t6,1\n  5e:	000f1463          	bnez	t5,0x66\n  62:	857e                	mv	a0,t6\n  64:	8082                	ret\n  66:	0284aa03          	lw	s4,40(s1)\n  6a:	01892a83          	lw	s5,24(s2)\n  6e:	ffefff93          	andi	t6,t6,-2\n  72:	8f82                	jr	t6">>,
    ?assertStream(riscv32, Dump, ?BACKEND:stream(State1)).

call_ext_only_direct_test() ->
    State0 = ?BACKEND:set_constants_counts(
        ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
        ?CONSTANTS_COUNTS
    ),
    State1 = ?BACKEND:call_ext_last_direct(State0, 7, 3, -1, [ctx, jit_state, 0, 1, 3, -1]),
    Dump =
        <<"   0:	060aaf83          	lw	t6,96(s5)\n   4:	000faf03          	lw	t5,0(t6)\n   8:	ff9f0e93          	addi	t4,t5,-7\n   c:	020e9063          	bnez	t4,0x2c\n  10:	000f7f13          	andi	t5,t5,0\n  14:	9ffa                	add	t6,t6,t5\n  16:	01e92223          	sw	t5,4(s2)\n  1a:	004faf03          	lw	t5,4(t6)\n  1e:	008faf83          	lw	t6,8(t6)\n  22:	01e92023          	sw	t5,0(s2)\n  26:	044f2a83          	lw	s5,68(t5)\n  2a:	8f82                	jr	t6\n  2c:	01c9af83          	lw	t6,28(s3)\n  30:	1141                	addi	sp,sp,-16\n  32:	c006                	sw	ra,0(sp)\n  34:	4501                	li	a0,0\n  36:	4585                	li	a1,1\n  38:	460d                	li	a2,3\n  3a:	56fd                	li	a3,-1\n  3c:	0344a423          	sw	s4,40(s1)\n  40:	9f82                	jalr	t6\n  42:	8faa                	mv	t6,a0\n  44:	4082                	lw	ra,0(sp)\n  46:	0141                	addi	sp,sp,16\n  48:	001fff13          	andi	t5,t6,1\n  4c:	000f1463          	bnez	t5,0x54\n  50:	857e                	mv	a0,t6\n  52:	8082                	ret\n  54:	0284aa03          	lw	s4,40(s1)\n  58:	01892a83          	lw	s5,24(s2)\n  5c:	ffefff93          	andi	t6,t6,-2\n  60:	8f82                	jr	t6">>,
    ?assertStream(riscv32, Dump, ?BACKEND:stream(State1)).

call_ext_with_cp_direct_test() ->
    State0 = ?BACKEND:set_constants_counts(
        ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
        ?CONSTANTS_COUNTS
    ),
    State1 = ?BACKEND:call_ext_with_cp_direct(State0, 7, 3, [ctx, jit_state, 0, 1, 3, -2]),
    Dump =
        <<"   0:	00092f83          	lw	t6,0(s2)\n   4:	07f4aa23          	sw	t6,116(s1)\n   8:	1f800f93          	li	t6,504\n   c:	00000013          	nop\n  10:	07f4a823          	sw	t6,112(s1)\n  14:	060aaf83          	lw	t6,96(s5)\n  18:	000faf03          	lw	t5,0(t6)\n  1c:	ff9f0e93          	addi	t4,t5,-7\n  20:	020e9063          	bnez	t4,0x40\n  24:	000f7f13          	andi	t5,t5,0\n  28:	9ffa                	add	t6,t6,t5\n  2a:	01e92223          	sw	t5,4(s2)\n  2e:	004faf03          	lw	t5,4(t6)\n  32:	008faf83          	lw	t6,8(t6)\n  36:	01e92023          	sw	t5,0(s2)\n  3a:	044f2a83          	lw	s5,68(t5)\n  3e:	8f82                	jr	t6\n  40:	01c9af83          	lw	t6,28(s3)\n  44:	1141                	addi	sp,sp,-16\n  46:	c006                	sw	ra,0(sp)\n  48:	4501                	li	a0,0\n  4a:	4585                	li	a1,1\n  4c:	460d                	li	a2,3\n  4e:	56f9                	li	a3,-2\n  50:	0344a423          	sw	s4,40(s1)\n  54:	9f82                	jalr	t6\n  56:	8faa                	mv	t6,a0\n  58:	4082                	lw	ra,0(sp)\n  5a:	0141                	addi	sp,sp,16\n  5c:	001fff13          	andi	t5,t6,1\n  60:	000f1463          	bnez	t5,0x68\n  64:	857e                	mv	a0,t6\n  66:	8082                	ret\n  68:	0284aa03          	lw	s4,40(s1)\n  6c:	ffdf8f13          	addi	t5,t6,-3\n  70:	000f0763          	beqz	t5,0x7e\n  74:	01892a83          	lw	s5,24(s2)\n  78:	ffefff93          	andi	t6,t6,-2\n  7c:	8f82                	jr	t6">>,
    ?assertStream(riscv32, Dump, ?BACKEND:stream(State1)).

call_fun_with_cp_direct_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    {State1, Reg} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
    State2 = ?BACKEND:call_fun_with_cp_direct(State1, 7, [ctx, jit_state, 0, {free, Reg}, 1]),
    Dump =
        <<"   0:	02c4af83          	lw	t6,44(s1)\n   4:	00092f03          	lw	t5,0(s2)\n   8:	07e4aa23          	sw	t5,116(s1)\n   c:	13000f13          	li	t5,304\n  10:	00000013          	nop\n  14:	07e4a823          	sw	t5,112(s1)\n  18:	01c9af03          	lw	t5,28(s3)\n  1c:	1141                	addi	sp,sp,-16\n  1e:	c006                	sw	ra,0(sp)\n  20:	4501                	li	a0,0\n  22:	85fe                	mv	a1,t6\n  24:	4605                	li	a2,1\n  26:	0344a423          	sw	s4,40(s1)\n  2a:	9f02                	jalr	t5\n  2c:	8f2a                	mv	t5,a0\n  2e:	4082                	lw	ra,0(sp)\n  30:	0141                	addi	sp,sp,16\n  32:	001f7f93          	andi	t6,t5,1\n  36:	000f9463          	bnez	t6,0x3e\n  3a:	857a                	mv	a0,t5\n  3c:	8082                	ret\n  3e:	0284aa03          	lw	s4,40(s1)\n  42:	01892a83          	lw	s5,24(s2)\n  46:	ffef7f13          	andi	t5,t5,-2\n  4a:	8f02                	jr	t5">>,
    ?assertStream(riscv32, Dump, ?BACKEND:stream(State2)).

get_list_head_tail_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    {State1, Reg} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
    State2 = ?BACKEND:get_list_head_tail(State1, {free, Reg}, {x_reg, 1}, {x_reg, 2}),
    Dump = <<
        "   0:\t02c4af83          \tlw\tt6,44(s1)\n"
        "   4:\t004faf03          \tlw\tt5,4(t6)\n"
        "   8:\t000fae83          \tlw\tt4,0(t6)\n"
        "   c:\t03e4a823          \tsw\tt5,48(s1)\n"
        "  10:\t03d4aa23          \tsw\tt4,52(s1)"
    >>,
    ?assertStream(riscv32, Dump, ?BACKEND:stream(State2)),
    %% Both cells are tracked but neither register stays allocated.
    ?assertEqual([], ?BACKEND:used_regs(State2)).

read_avail_heap_memory_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    {State1, _Reg} = ?BACKEND:read_avail_heap_memory(State0),
    Dump = <<
        "   0:\t00c4af83          \tlw\tt6,12(s1)\n"
        "   4:\t41fa0fb3          \tsub\tt6,s4,t6"
    >>,
    ?assertStream(riscv32, Dump, ?BACKEND:stream(State1)).

%% test_heap 2 1: ctx->heap_slack_limit is compared with what is free besides
%% the 2 words, and the call of the primitive is after the function. The code
%% after the branch is the handler of the final OP_INT_CALL_END.
test_heap_test() ->
    Code = jit_tests_common:compile_opcodes(?BACKEND, ?TEST_HEAP_OPCODES),
    Dump =
        <<
            "   0:\t00c4af83          \tlw\tt6,12(s1)\n"
            "   4:\t41fa0fb3          \tsub\tt6,s4,t6\n"
            "   8:\t1fe1              \taddi\tt6,t6,-8\n"
            "   a:\t0dc4af03          \tlw\tt5,220(s1)\n"
            "   e:\t01eff763          \tbgeu\tt6,t5,0x1c\n"
            "  12:\t0289af83          \tlw\tt6,40(s3)\n"
            "  16:\t0344a423          \tsw\ts4,40(s1)\n"
            "  1a:\t8f82              \tjr\tt6\n"
            "  1c:\t0309af83          \tlw\tt6,48(s3)\n"
            "  20:\t1141              \taddi\tsp,sp,-16\n"
            "  22:\tc006              \tsw\tra,0(sp)\n"
            "  24:\t4509              \tli\ta0,2\n"
            "  26:\t4585              \tli\ta1,1\n"
            "  28:\t0344a423          \tsw\ts4,40(s1)\n"
            "  2c:\t9f82              \tjalr\tt6\n"
            "  2e:\t8faa              \tmv\tt6,a0\n"
            "  30:\t4082              \tlw\tra,0(sp)\n"
            "  32:\t0141              \taddi\tsp,sp,16\n"
            "  34:\t0284aa03          \tlw\ts4,40(s1)\n"
            "  38:\t01ff9f13          \tslli\tt5,t6,0x1f\n"
            "  3c:\t000f4963          \tbltz\tt5,0x4e\n"
            "  40:\t0189af83          \tlw\tt6,24(s3)\n"
            "  44:\t03800513          \tli\ta0,56\n"
            "  48:\t0344a423          \tsw\ts4,40(s1)\n"
            "  4c:\t8f82              \tjr\tt6\n"
            "  4e:\tb7d1              \tj\t0x12"
        >>,
    ?assertStream(riscv32, Dump, Code).

if_block_uint_above_test_() ->
    {setup,
        fun() ->
            State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
            {State1, RegA} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
            {State1, RegA}
        end,
        fun({State0, RegA}) ->
            [
                %% Skip the block when the register is zero.
                ?_test(begin
                    State1 = ?BACKEND:if_block(
                        State0,
                        {RegA, '(uint)>', 0},
                        fun(BSt0) -> ?BACKEND:add(BSt0, RegA, 1) end
                    ),
                    Dump = <<
                        "   0:\t02c4af83          \tlw\tt6,44(s1)\n"
                        "   4:\t000f8363          \tbeqz\tt6,0xa\n"
                        "   8:\t0f85                \taddi\tt6,t6,1"
                    >>,
                    ?assertStream(riscv32, Dump, ?BACKEND:stream(State1))
                end),
                %% Skip the block when the register is <= 63 unsigned, which is
                %% `bltu Reg, 64'.
                ?_test(begin
                    State1 = ?BACKEND:if_block(
                        State0,
                        {RegA, '(uint)>', 63},
                        fun(BSt0) -> ?BACKEND:add(BSt0, RegA, 1) end
                    ),
                    Dump = <<
                        "   0:\t02c4af83          \tlw\tt6,44(s1)\n"
                        "   4:\t04000f13          \tli\tt5,64\n"
                        "   8:\t01efe363          \tbltu\tt6,t5,0xe\n"
                        "   c:\t0f85                \taddi\tt6,t6,1"
                    >>,
                    ?assertStream(riscv32, Dump, ?BACKEND:stream(State1))
                end)
            ]
        end}.

if_block_test_() ->
    {setup,
        fun() ->
            State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
            {State1, RegA} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
            {State2, RegB} = ?BACKEND:move_to_native_register(State1, {x_reg, 1}),
            {State2, RegA, RegB}
        end,
        fun({State0, RegA, RegB}) ->
            [
                ?_test(begin
                    State1 = ?BACKEND:if_block(
                        State0,
                        {RegA, '<', 0},
                        fun(BSt0) ->
                            ?BACKEND:add(BSt0, RegB, 2)
                        end
                    ),
                    Stream = ?BACKEND:stream(State1),
                    Dump = <<
                        "   0:	02c4af83          	lw	t6,44(s1)\n"
                        "   4:	0304af03          	lw	t5,48(s1)\n"
                        "   8:	000fd363          	bgez	t6,0xe\n"
                        "   c:	0f09                	addi	t5,t5,2"
                    >>,
                    ?assertStream(riscv32, Dump, Stream),
                    ?assertEqual([RegA, RegB], ?BACKEND:used_regs(State1))
                end),
                ?_test(begin
                    State1 = ?BACKEND:if_block(
                        State0,
                        {RegA, '<', RegB},
                        fun(BSt0) ->
                            ?BACKEND:add(BSt0, RegB, 2)
                        end
                    ),
                    Stream = ?BACKEND:stream(State1),
                    Dump = <<
                        "   0:	02c4af83          	lw	t6,44(s1)\n"
                        "   4:	0304af03          	lw	t5,48(s1)\n"
                        "   8:	01efd363          	bge	t6,t5,0xe\n"
                        "   c:	0f09                	addi	t5,t5,2"
                    >>,
                    ?assertStream(riscv32, Dump, Stream),
                    ?assertEqual([RegA, RegB], ?BACKEND:used_regs(State1))
                end),
                ?_test(begin
                    State1 = ?BACKEND:if_block(
                        State0,
                        {RegA, '<', 42},
                        fun(BSt0) ->
                            ?BACKEND:add(BSt0, RegB, 2)
                        end
                    ),
                    Stream = ?BACKEND:stream(State1),
                    Dump = <<
                        "   0:	02c4af83          	lw	t6,44(s1)\n"
                        "   4:	0304af03          	lw	t5,48(s1)\n"
                        "   8:	02a00e93          	li	t4,42\n"
                        "   c:	01dfd363          	bge	t6,t4,0x12\n"
                        "  10:	0f09                	addi	t5,t5,2"
                    >>,
                    ?assertStream(riscv32, Dump, Stream),
                    ?assertEqual([RegA, RegB], ?BACKEND:used_regs(State1))
                end),
                ?_test(begin
                    State1 = ?BACKEND:if_block(
                        State0,
                        {RegA, '<', 1024},
                        fun(BSt0) ->
                            ?BACKEND:add(BSt0, RegB, 2)
                        end
                    ),
                    State2 = ?BACKEND:jump_to_offset(State1, 16#100),
                    Stream = ?BACKEND:stream(State2),
                    Dump = <<
                        "   0:	02c4af83          	lw	t6,44(s1)\n"
                        "   4:	0304af03          	lw	t5,48(s1)\n"
                        "   8:	40000e93          	li	t4,1024\n"
                        "   c:	01dfd363          	bge	t6,t4,0x12\n"
                        "  10:	0f09                	addi	t5,t5,2\n"
                        "  12:	a0fd                	j	0x100"
                    >>,
                    ?assertStream(riscv32, Dump, Stream),
                    ?assertEqual([RegA, RegB], ?BACKEND:used_regs(State1))
                end),
                ?_test(begin
                    State1 = ?BACKEND:if_block(
                        State0,
                        {RegA, '==', 0},
                        fun(BSt0) ->
                            ?BACKEND:add(BSt0, RegB, 2)
                        end
                    ),
                    Stream = ?BACKEND:stream(State1),
                    Dump = <<
                        "   0:	02c4af83          	lw	t6,44(s1)\n"
                        "   4:	0304af03          	lw	t5,48(s1)\n"
                        "   8:	000f9363          	bnez	t6,0xe\n"
                        "   c:	0f09                	addi	t5,t5,2"
                    >>,
                    ?assertStream(riscv32, Dump, Stream),
                    ?assertEqual([RegA, RegB], ?BACKEND:used_regs(State1))
                end),
                ?_test(begin
                    State1 = ?BACKEND:if_block(
                        State0,
                        {{free, RegA}, '==', 0},
                        fun(BSt0) ->
                            ?BACKEND:add(BSt0, RegB, 2)
                        end
                    ),
                    Stream = ?BACKEND:stream(State1),
                    Dump = <<
                        "   0:	02c4af83          	lw	t6,44(s1)\n"
                        "   4:	0304af03          	lw	t5,48(s1)\n"
                        "   8:	000f9363          	bnez	t6,0xe\n"
                        "   c:	0f09                	addi	t5,t5,2"
                    >>,
                    ?assertStream(riscv32, Dump, Stream),
                    ?assertEqual([RegB], ?BACKEND:used_regs(State1))
                end),
                ?_test(begin
                    State1 = ?BACKEND:if_block(
                        State0,
                        {RegA, '==', -1},
                        fun(BSt0) ->
                            ?BACKEND:add(BSt0, RegB, 2)
                        end
                    ),
                    Stream = ?BACKEND:stream(State1),
                    Dump = <<
                        "   0:	02c4af83          	lw	t6,44(s1)\n"
                        "   4:	0304af03          	lw	t5,48(s1)\n"
                        "   8:	5efd                	li	t4,-1\n"
                        "   a:	01df9363          	bne	t6,t4,0x10\n"
                        "   e:	0f09                	addi	t5,t5,2"
                    >>,
                    ?assertStream(riscv32, Dump, Stream),
                    ?assertEqual([RegA, RegB], ?BACKEND:used_regs(State1))
                end),
                ?_test(begin
                    State1 = ?BACKEND:if_block(
                        State0,
                        {'(int)', RegA, '==', 0},
                        fun(BSt0) ->
                            ?BACKEND:add(BSt0, RegB, 2)
                        end
                    ),
                    Stream = ?BACKEND:stream(State1),
                    Dump = <<
                        "   0:	02c4af83          	lw	t6,44(s1)\n"
                        "   4:	0304af03          	lw	t5,48(s1)\n"
                        "   8:	000f9363          	bnez	t6,0xe\n"
                        "   c:	0f09                	addi	t5,t5,2"
                    >>,
                    ?assertStream(riscv32, Dump, Stream),
                    ?assertEqual([RegA, RegB], ?BACKEND:used_regs(State1))
                end),
                ?_test(begin
                    State1 = ?BACKEND:if_block(
                        State0,
                        {'(int)', {free, RegA}, '==', 0},
                        fun(BSt0) ->
                            ?BACKEND:add(BSt0, RegB, 2)
                        end
                    ),
                    Stream = ?BACKEND:stream(State1),
                    Dump = <<
                        "   0:	02c4af83          	lw	t6,44(s1)\n"
                        "   4:	0304af03          	lw	t5,48(s1)\n"
                        "   8:	000f9363          	bnez	t6,0xe\n"
                        "   c:	0f09                	addi	t5,t5,2"
                    >>,
                    ?assertStream(riscv32, Dump, Stream),
                    ?assertEqual([RegB], ?BACKEND:used_regs(State1))
                end),
                ?_test(begin
                    State1 = ?BACKEND:if_block(
                        State0,
                        {RegA, '!=', 0},
                        fun(BSt0) ->
                            ?BACKEND:add(BSt0, RegB, 2)
                        end
                    ),
                    Stream = ?BACKEND:stream(State1),
                    Dump = <<
                        "   0:	02c4af83          	lw	t6,44(s1)\n"
                        "   4:	0304af03          	lw	t5,48(s1)\n"
                        "   8:	000f8363          	beqz	t6,0xe\n"
                        "   c:	0f09                	addi	t5,t5,2"
                    >>,
                    ?assertStream(riscv32, Dump, Stream),
                    ?assertEqual([RegA, RegB], ?BACKEND:used_regs(State1))
                end),
                ?_test(begin
                    State1 = ?BACKEND:if_block(
                        State0,
                        {'(int)', {free, RegA}, '!=', 0},
                        fun(BSt0) ->
                            ?BACKEND:add(BSt0, RegB, 2)
                        end
                    ),
                    Stream = ?BACKEND:stream(State1),
                    Dump = <<
                        "   0:	02c4af83          	lw	t6,44(s1)\n"
                        "   4:	0304af03          	lw	t5,48(s1)\n"
                        "   8:	000f8363          	beqz	t6,0xe\n"
                        "   c:	0f09                	addi	t5,t5,2"
                    >>,
                    ?assertStream(riscv32, Dump, Stream),
                    ?assertEqual([RegB], ?BACKEND:used_regs(State1))
                end),
                ?_test(begin
                    State1 = ?BACKEND:if_block(
                        State0,
                        {RegA, '!=', ?TERM_NIL},
                        fun(BSt0) ->
                            ?BACKEND:add(BSt0, RegB, 2)
                        end
                    ),
                    Stream = ?BACKEND:stream(State1),
                    Dump = <<
                        "   0:	02c4af83          	lw	t6,44(s1)\n"
                        "   4:	0304af03          	lw	t5,48(s1)\n"
                        "   8:	03b00e93          	li	t4,59\n"
                        "   c:	01df8363          	beq	t6,t4,0x12\n"
                        "  10:	0f09                	addi	t5,t5,2"
                    >>,
                    ?assertStream(riscv32, Dump, Stream),
                    ?assertEqual([RegA, RegB], ?BACKEND:used_regs(State1))
                end),
                ?_test(begin
                    State1 = ?BACKEND:if_block(
                        State0,
                        {{free, RegA}, '!=', ?TERM_NIL},
                        fun(BSt0) ->
                            ?BACKEND:add(BSt0, RegB, 2)
                        end
                    ),
                    Stream = ?BACKEND:stream(State1),
                    Dump = <<
                        "   0:	02c4af83          	lw	t6,44(s1)\n"
                        "   4:	0304af03          	lw	t5,48(s1)\n"
                        "   8:	03b00e93          	li	t4,59\n"
                        "   c:	01df8363          	beq	t6,t4,0x12\n"
                        "  10:	0f09                	addi	t5,t5,2"
                    >>,
                    ?assertStream(riscv32, Dump, Stream),
                    ?assertEqual([RegB], ?BACKEND:used_regs(State1))
                end),
                ?_test(begin
                    State1 = ?BACKEND:if_block(
                        State0,
                        {'(int)', RegA, '!=', 42},
                        fun(BSt0) ->
                            ?BACKEND:add(BSt0, RegB, 2)
                        end
                    ),
                    Stream = ?BACKEND:stream(State1),
                    Dump = <<
                        "   0:	02c4af83          	lw	t6,44(s1)\n"
                        "   4:	0304af03          	lw	t5,48(s1)\n"
                        "   8:	02a00e93          	li	t4,42\n"
                        "   c:	01df8363          	beq	t6,t4,0x12\n"
                        "  10:	0f09                	addi	t5,t5,2"
                    >>,
                    ?assertStream(riscv32, Dump, Stream),
                    ?assertEqual([RegA, RegB], ?BACKEND:used_regs(State1))
                end),
                ?_test(begin
                    % Test large immediate (1995) that requires temporary register
                    State1 = ?BACKEND:if_block(
                        State0,
                        {RegA, '!=', 1995},
                        fun(BSt0) ->
                            ?BACKEND:add(BSt0, RegB, 1)
                        end
                    ),
                    State2 = ?BACKEND:jump_to_offset(State1, 16#100),
                    Stream = ?BACKEND:stream(State2),
                    Dump = <<
                        "   0:	02c4af83          	lw	t6,44(s1)\n"
                        "   4:	0304af03          	lw	t5,48(s1)\n"
                        "   8:	7cb00e93          	li	t4,1995\n"
                        "   c:	01df8363          	beq	t6,t4,0x12\n"
                        "  10:	0f05                	addi	t5,t5,1\n"
                        "  12:	a0fd                	j	0x100"
                    >>,
                    ?assertStream(riscv32, Dump, Stream)
                end),
                ?_test(begin
                    State1 = ?BACKEND:if_block(
                        State0,
                        {'(int)', {free, RegA}, '!=', 42},
                        fun(BSt0) ->
                            ?BACKEND:add(BSt0, RegB, 2)
                        end
                    ),
                    Stream = ?BACKEND:stream(State1),
                    Dump = <<
                        "   0:	02c4af83          	lw	t6,44(s1)\n"
                        "   4:	0304af03          	lw	t5,48(s1)\n"
                        "   8:	02a00e93          	li	t4,42\n"
                        "   c:	01df8363          	beq	t6,t4,0x12\n"
                        "  10:	0f09                	addi	t5,t5,2"
                    >>,
                    ?assertStream(riscv32, Dump, Stream),
                    ?assertEqual([RegB], ?BACKEND:used_regs(State1))
                end),
                ?_test(begin
                    State1 = ?BACKEND:if_block(
                        State0,
                        {RegA, '==', ?TERM_NIL},
                        fun(BSt0) ->
                            ?BACKEND:add(BSt0, RegB, 2)
                        end
                    ),
                    Stream = ?BACKEND:stream(State1),
                    Dump = <<
                        "   0:	02c4af83          	lw	t6,44(s1)\n"
                        "   4:	0304af03          	lw	t5,48(s1)\n"
                        "   8:	03b00e93          	li	t4,59\n"
                        "   c:	01df9363          	bne	t6,t4,0x12\n"
                        "  10:	0f09                	addi	t5,t5,2"
                    >>,
                    ?assertStream(riscv32, Dump, Stream),
                    ?assertEqual([RegA, RegB], ?BACKEND:used_regs(State1))
                end),
                ?_test(begin
                    State1 = ?BACKEND:if_block(
                        State0,
                        {{free, RegA}, '==', ?TERM_NIL},
                        fun(BSt0) ->
                            ?BACKEND:add(BSt0, RegB, 2)
                        end
                    ),
                    Stream = ?BACKEND:stream(State1),
                    Dump = <<
                        "   0:	02c4af83          	lw	t6,44(s1)\n"
                        "   4:	0304af03          	lw	t5,48(s1)\n"
                        "   8:	03b00e93          	li	t4,59\n"
                        "   c:	01df9363          	bne	t6,t4,0x12\n"
                        "  10:	0f09                	addi	t5,t5,2"
                    >>,
                    ?assertStream(riscv32, Dump, Stream),
                    ?assertEqual([RegB], ?BACKEND:used_regs(State1))
                end),
                ?_test(begin
                    State1 = ?BACKEND:if_block(
                        State0,
                        {'(int)', RegA, '==', 42},
                        fun(BSt0) ->
                            ?BACKEND:add(BSt0, RegB, 2)
                        end
                    ),
                    Stream = ?BACKEND:stream(State1),
                    Dump = <<
                        "   0:	02c4af83          	lw	t6,44(s1)\n"
                        "   4:	0304af03          	lw	t5,48(s1)\n"
                        "   8:	02a00e93          	li	t4,42\n"
                        "   c:	01df9363          	bne	t6,t4,0x12\n"
                        "  10:	0f09                	addi	t5,t5,2"
                    >>,
                    ?assertStream(riscv32, Dump, Stream),
                    ?assertEqual([RegA, RegB], ?BACKEND:used_regs(State1))
                end),
                ?_test(begin
                    State1 = ?BACKEND:if_block(
                        State0,
                        {'(int)', {free, RegA}, '==', 42},
                        fun(BSt0) ->
                            ?BACKEND:add(BSt0, RegB, 2)
                        end
                    ),
                    Stream = ?BACKEND:stream(State1),
                    Dump = <<
                        "   0:	02c4af83          	lw	t6,44(s1)\n"
                        "   4:	0304af03          	lw	t5,48(s1)\n"
                        "   8:	02a00e93          	li	t4,42\n"
                        "   c:	01df9363          	bne	t6,t4,0x12\n"
                        "  10:	0f09                	addi	t5,t5,2"
                    >>,
                    ?assertStream(riscv32, Dump, Stream),
                    ?assertEqual([RegB], ?BACKEND:used_regs(State1))
                end),
                ?_test(begin
                    State1 = ?BACKEND:if_block(
                        State0,
                        {'(bool)', RegA, '==', false},
                        fun(BSt0) ->
                            ?BACKEND:add(BSt0, RegB, 2)
                        end
                    ),
                    Stream = ?BACKEND:stream(State1),
                    Dump = <<
                        "   0:	02c4af83          	lw	t6,44(s1)\n"
                        "   4:	0304af03          	lw	t5,48(s1)\n"
                        "   8:	01ff9e93          	slli	t4,t6,0x1f\n"
                        "   c:	000ec363          	bltz	t4,0x12\n"
                        "  10:	0f09                	addi	t5,t5,2"
                    >>,
                    ?assertStream(riscv32, Dump, Stream),
                    ?assertEqual([RegA, RegB], ?BACKEND:used_regs(State1))
                end),
                ?_test(begin
                    State1 = ?BACKEND:if_block(
                        State0,
                        {'(bool)', {free, RegA}, '==', false},
                        fun(BSt0) ->
                            ?BACKEND:add(BSt0, RegB, 2)
                        end
                    ),
                    Stream = ?BACKEND:stream(State1),
                    Dump = <<
                        "   0:	02c4af83          	lw	t6,44(s1)\n"
                        "   4:	0304af03          	lw	t5,48(s1)\n"
                        "   8:	01ff9e93          	slli	t4,t6,0x1f\n"
                        "   c:	000ec363          	bltz	t4,0x12\n"
                        "  10:	0f09                	addi	t5,t5,2"
                    >>,
                    ?assertStream(riscv32, Dump, Stream),
                    ?assertEqual([RegB], ?BACKEND:used_regs(State1))
                end),
                ?_test(begin
                    State1 = ?BACKEND:if_block(
                        State0,
                        {'(bool)', RegA, '!=', false},
                        fun(BSt0) ->
                            ?BACKEND:add(BSt0, RegB, 2)
                        end
                    ),
                    Stream = ?BACKEND:stream(State1),
                    Dump = <<
                        "   0:	02c4af83          	lw	t6,44(s1)\n"
                        "   4:	0304af03          	lw	t5,48(s1)\n"
                        "   8:	01ff9e93          	slli	t4,t6,0x1f\n"
                        "   c:	000ed363          	bgez	t4,0x12\n"
                        "  10:	0f09                	addi	t5,t5,2"
                    >>,
                    ?assertStream(riscv32, Dump, Stream),
                    ?assertEqual([RegA, RegB], ?BACKEND:used_regs(State1))
                end),
                ?_test(begin
                    State1 = ?BACKEND:if_block(
                        State0,
                        {'(bool)', {free, RegA}, '!=', false},
                        fun(BSt0) ->
                            ?BACKEND:add(BSt0, RegB, 2)
                        end
                    ),
                    Stream = ?BACKEND:stream(State1),
                    Dump = <<
                        "   0:	02c4af83          	lw	t6,44(s1)\n"
                        "   4:	0304af03          	lw	t5,48(s1)\n"
                        "   8:	01ff9e93          	slli	t4,t6,0x1f\n"
                        "   c:	000ed363          	bgez	t4,0x12\n"
                        "  10:	0f09                	addi	t5,t5,2"
                    >>,
                    ?assertStream(riscv32, Dump, Stream),
                    ?assertEqual([RegB], ?BACKEND:used_regs(State1))
                end),
                ?_test(begin
                    State1 = ?BACKEND:if_block(
                        State0,
                        {RegA, '&', 16#7, '!=', 0},
                        fun(BSt0) ->
                            ?BACKEND:add(BSt0, RegB, 2)
                        end
                    ),
                    Stream = ?BACKEND:stream(State1),
                    Dump = <<
                        "   0:	02c4af83          	lw	t6,44(s1)\n"
                        "   4:	0304af03          	lw	t5,48(s1)\n"
                        "   8:	007ffe93          	andi	t4,t6,7\n"
                        "   c:	000e8363          	beqz	t4,0x12\n"
                        "  10:	0f09                	addi	t5,t5,2"
                    >>,
                    ?assertStream(riscv32, Dump, Stream),
                    ?assertEqual([RegA, RegB], ?BACKEND:used_regs(State1))
                end),
                ?_test(begin
                    State1 = ?BACKEND:if_block(
                        State0,
                        {RegA, '&', 16#5, '!=', 0},
                        fun(BSt0) ->
                            ?BACKEND:add(BSt0, RegB, 2)
                        end
                    ),
                    Stream = ?BACKEND:stream(State1),
                    Dump = <<
                        "   0:	02c4af83          	lw	t6,44(s1)\n"
                        "   4:	0304af03          	lw	t5,48(s1)\n"
                        "   8:	005ffe93          	andi	t4,t6,5\n"
                        "   c:	000e8363          	beqz	t4,0x12\n"
                        "  10:	0f09                	addi	t5,t5,2"
                    >>,
                    ?assertStream(riscv32, Dump, Stream),
                    ?assertEqual([RegA, RegB], ?BACKEND:used_regs(State1))
                end),
                ?_test(begin
                    State1 = ?BACKEND:if_block(
                        State0,
                        {{free, RegA}, '&', 16#7, '!=', 0},
                        fun(BSt0) ->
                            ?BACKEND:add(BSt0, RegB, 2)
                        end
                    ),
                    Stream = ?BACKEND:stream(State1),
                    Dump = <<
                        "   0:	02c4af83          	lw	t6,44(s1)\n"
                        "   4:	0304af03          	lw	t5,48(s1)\n"
                        "   8:	007ffe93          	andi	t4,t6,7\n"
                        "   c:	000e8363          	beqz	t4,0x12\n"
                        "  10:	0f09                	addi	t5,t5,2"
                    >>,
                    ?assertStream(riscv32, Dump, Stream),
                    ?assertEqual([RegB], ?BACKEND:used_regs(State1))
                end),
                ?_test(begin
                    State1 = ?BACKEND:if_block(
                        State0,
                        {RegA, '&', ?TERM_IMMED_TAG_MASK, '!=', ?TERM_INTEGER_TAG},
                        fun(BSt0) ->
                            ?BACKEND:add(BSt0, RegB, 2)
                        end
                    ),
                    Stream = ?BACKEND:stream(State1),
                    Dump = <<
                        "   0:	02c4af83          	lw	t6,44(s1)\n"
                        "   4:	0304af03          	lw	t5,48(s1)\n"
                        "   8:	ffffce93          	not	t4,t6\n"
                        "   c:	0ef2                	slli	t4,t4,0x1c\n"
                        "   e:	000e8363          	beqz	t4,0x14\n"
                        "  12:	0f09                	addi	t5,t5,2"
                    >>,
                    ?assertStream(riscv32, Dump, Stream),
                    ?assertEqual([RegA, RegB], ?BACKEND:used_regs(State1))
                end),
                ?_test(begin
                    State1 = ?BACKEND:if_block(
                        State0,
                        {{free, RegA}, '&', ?TERM_IMMED_TAG_MASK, '!=', ?TERM_INTEGER_TAG},
                        fun(BSt0) ->
                            ?BACKEND:add(BSt0, RegB, 2)
                        end
                    ),
                    Stream = ?BACKEND:stream(State1),
                    Dump = <<
                        "   0:	02c4af83          	lw	t6,44(s1)\n"
                        "   4:	0304af03          	lw	t5,48(s1)\n"
                        "   8:	ffffcf93          	not	t6,t6\n"
                        "   c:	0ff2                	slli	t6,t6,0x1c\n"
                        "   e:	000f8363          	beqz	t6,0x14\n"
                        "  12:	0f09                	addi	t5,t5,2"
                    >>,
                    ?assertStream(riscv32, Dump, Stream),
                    ?assertEqual([RegB], ?BACKEND:used_regs(State1))
                end),
                ?_test(begin
                    State1 = ?BACKEND:if_block(
                        State0,
                        {RegA, '&', ?TERM_BOXED_TAG_MASK, '!=', ?TERM_BOXED_POSITIVE_INTEGER},
                        fun(BSt0) ->
                            ?BACKEND:add(BSt0, RegB, 2)
                        end
                    ),
                    Stream = ?BACKEND:stream(State1),
                    Dump = <<
                        "   0:	02c4af83          	lw	t6,44(s1)\n"
                        "   4:	0304af03          	lw	t5,48(s1)\n"
                        "   8:	8efe                	mv	t4,t6\n"
                        "   a:	03fefe93          	andi	t4,t4,63\n"
                        "   e:	4e21                	li	t3,8\n"
                        "  10:	01ce8363          	beq	t4,t3,0x16\n"
                        "  14:	0f09                	addi	t5,t5,2"
                    >>,
                    ?assertStream(riscv32, Dump, Stream),
                    ?assertEqual([RegA, RegB], ?BACKEND:used_regs(State1))
                end),
                ?_test(begin
                    State1 = ?BACKEND:if_block(
                        State0,
                        {{free, RegA}, '<', RegB},
                        fun(BSt0) ->
                            ?BACKEND:add(BSt0, RegB, 2)
                        end
                    ),
                    Stream = ?BACKEND:stream(State1),
                    Dump = <<
                        "   0:	02c4af83          	lw	t6,44(s1)\n"
                        "   4:	0304af03          	lw	t5,48(s1)\n"
                        "   8:	01efd363          	bge	t6,t5,0xe\n"
                        "   c:	0f09                	addi	t5,t5,2"
                    >>,
                    ?assertStream(riscv32, Dump, Stream),
                    ?assertEqual([RegB], ?BACKEND:used_regs(State1))
                end),
                ?_test(begin
                    State1 = ?BACKEND:if_block(
                        State0,
                        {
                            {free, RegA},
                            '&',
                            ?TERM_BOXED_TAG_MASK,
                            '!=',
                            ?TERM_BOXED_POSITIVE_INTEGER
                        },
                        fun(BSt0) ->
                            ?BACKEND:add(BSt0, RegB, 2)
                        end
                    ),
                    Stream = ?BACKEND:stream(State1),
                    Dump = <<
                        "   0:	02c4af83          	lw	t6,44(s1)\n"
                        "   4:	0304af03          	lw	t5,48(s1)\n"
                        "   8:	03ffff93          	andi	t6,t6,63\n"
                        "   c:	4ea1                	li	t4,8\n"
                        "   e:	01df8363          	beq	t6,t4,0x14\n"
                        "  12:	0f09                	addi	t5,t5,2"
                    >>,
                    ?assertStream(riscv32, Dump, Stream),
                    ?assertEqual([RegB], ?BACKEND:used_regs(State1))
                end),
                %% Test {RegA, '&', 16#3, '!=', 0} using ANDI instruction
                ?_test(begin
                    State1 = ?BACKEND:if_block(
                        State0,
                        {RegA, '&', 16#3, '!=', 0},
                        fun(BSt0) ->
                            ?BACKEND:add(BSt0, RegB, 2)
                        end
                    ),
                    Stream = ?BACKEND:stream(State1),
                    Dump = <<
                        "   0:	02c4af83          	lw	t6,44(s1)\n"
                        "   4:	0304af03          	lw	t5,48(s1)\n"
                        "   8:	003ffe93          	andi	t4,t6,3\n"
                        "   c:	000e8363          	beqz	t4,0x12\n"
                        "  10:	0f09                	addi	t5,t5,2"
                    >>,
                    ?assertStream(riscv32, Dump, Stream),
                    ?assertEqual([RegA, RegB], ?BACKEND:used_regs(State1))
                end),
                ?_test(begin
                    State1 = ?BACKEND:if_block(
                        State0,
                        {100, '<', RegA},
                        fun(BSt0) ->
                            ?BACKEND:add(BSt0, RegB, 2)
                        end
                    ),
                    Stream = ?BACKEND:stream(State1),
                    Dump = <<
                        "   0:	02c4af83          	lw	t6,44(s1)\n"
                        "   4:	0304af03          	lw	t5,48(s1)\n"
                        "   8:	06400e93          	li	t4,100\n"
                        "   c:	01fed363          	bge	t4,t6,0x12\n"
                        "  10:	0f09                	addi	t5,t5,2"
                    >>,
                    ?assertStream(riscv32, Dump, Stream),
                    ?assertEqual([RegA, RegB], ?BACKEND:used_regs(State1))
                end),
                ?_test(begin
                    State1 = ?BACKEND:if_block(
                        State0,
                        {100, '<', {free, RegA}},
                        fun(BSt0) ->
                            ?BACKEND:add(BSt0, RegB, 2)
                        end
                    ),
                    Stream = ?BACKEND:stream(State1),
                    Dump = <<
                        "   0:	02c4af83          	lw	t6,44(s1)\n"
                        "   4:	0304af03          	lw	t5,48(s1)\n"
                        "   8:	06400e93          	li	t4,100\n"
                        "   c:	01fed363          	bge	t4,t6,0x12\n"
                        "  10:	0f09                	addi	t5,t5,2"
                    >>,
                    ?assertStream(riscv32, Dump, Stream),
                    ?assertEqual([RegB], ?BACKEND:used_regs(State1))
                end),
                ?_test(begin
                    State1 = ?BACKEND:if_block(
                        State0,
                        {1024, '<', RegA},
                        fun(BSt0) ->
                            ?BACKEND:add(BSt0, RegB, 2)
                        end
                    ),
                    Stream = ?BACKEND:stream(State1),
                    Dump = <<
                        "   0:	02c4af83          	lw	t6,44(s1)\n"
                        "   4:	0304af03          	lw	t5,48(s1)\n"
                        "   8:	40000e93          	li	t4,1024\n"
                        "   c:	01fed363          	bge	t4,t6,0x12\n"
                        "  10:	0f09                	addi	t5,t5,2"
                    >>,
                    ?assertStream(riscv32, Dump, Stream),
                    ?assertEqual([RegA, RegB], ?BACKEND:used_regs(State1))
                end),
                ?_test(begin
                    State1 = ?BACKEND:if_block(
                        State0,
                        {1024, '<', {free, RegA}},
                        fun(BSt0) ->
                            ?BACKEND:add(BSt0, RegB, 2)
                        end
                    ),
                    Stream = ?BACKEND:stream(State1),
                    Dump = <<
                        "   0:	02c4af83          	lw	t6,44(s1)\n"
                        "   4:	0304af03          	lw	t5,48(s1)\n"
                        "   8:	40000e93          	li	t4,1024\n"
                        "   c:	01fed363          	bge	t4,t6,0x12\n"
                        "  10:	0f09                	addi	t5,t5,2"
                    >>,
                    ?assertStream(riscv32, Dump, Stream),
                    ?assertEqual([RegB], ?BACKEND:used_regs(State1))
                end)
            ]
        end}.

if_else_block_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    {State1, Reg1} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
    {State2, Reg2} = ?BACKEND:move_to_native_register(State1, {x_reg, 1}),
    State3 = ?BACKEND:if_else_block(
        State2,
        {Reg1, '==', ?TERM_NIL},
        fun(BSt0) ->
            ?BACKEND:add(BSt0, Reg2, 2)
        end,
        fun(BSt0) ->
            ?BACKEND:add(BSt0, Reg2, 4)
        end
    ),
    Stream = ?BACKEND:stream(State3),
    Dump =
        <<
            "   0:	02c4af83          	lw	t6,44(s1)\n"
            "   4:	0304af03          	lw	t5,48(s1)\n"
            "   8:	03b00e93          	li	t4,59\n"
            "   c:	01df9463          	bne	t6,t4,0x14\n"
            "  10:	0f09                	addi	t5,t5,2\n"
            "  12:	a011                	j	0x16\n"
            "  14:	0f11                	addi	t5,t5,4"
        >>,
    ?assertStream(riscv32, Dump, Stream).

shift_right_test_() ->
    [
        ?_test(begin
            State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
            {State1, Reg} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
            {State2, Reg} = ?BACKEND:shift_right(State1, {free, Reg}, 3),
            Stream = ?BACKEND:stream(State2),
            Dump =
                <<
                    "   0:	02c4af83          	lw	t6,44(s1)\n"
                    "   4:	003fdf93          	srli	t6,t6,0x3"
                >>,
            ?assertStream(riscv32, Dump, Stream)
        end),
        ?_test(begin
            State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
            {State1, Reg} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
            {State2, OtherReg} = ?BACKEND:shift_right(State1, Reg, 3),
            ?assertNotEqual(OtherReg, Reg),
            Stream = ?BACKEND:stream(State2),
            Dump =
                <<
                    "   0:	02c4af83          	lw	t6,44(s1)\n"
                    "   4:	003fdf13          	srli	t5,t6,0x3"
                >>,
            ?assertStream(riscv32, Dump, Stream)
        end)
    ].

shift_left_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    {State1, Reg} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
    State2 = ?BACKEND:shift_left(State1, Reg, 3),
    Stream = ?BACKEND:stream(State2),
    Dump =
        <<
            "   0:	02c4af83          	lw	t6,44(s1)\n"
            "   4:	0f8e                	slli	t6,t6,0x3"
        >>,
    ?assertStream(riscv32, Dump, Stream).

call_only_or_schedule_next_and_label_relocation_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    State1 = ?BACKEND:jump_table(State0, 2),
    State2 = ?BACKEND:add_label(State1, 1),
    State3 = ?BACKEND:call_only_or_schedule_next(State2, 2, 2#1),
    State4 = ?BACKEND:add_label(State3, 2),
    State5 = ?BACKEND:call_primitive_last(State4, 0, [ctx, jit_state]),
    % OP_INT_CALL_END
    State6 = ?BACKEND:add_label(State5, 0),
    State7 = ?BACKEND:call_primitive_last(State6, 1, [ctx, jit_state]),
    State8 = ?BACKEND:update_branches(State7),
    Stream = ?BACKEND:stream(State8),
    Dump =
        <<
            "   0:	00000697          	auipc	a3,0x0\n"
            "   4:	05068067          	jr	80(a3) # 0x50\n"
            "   8:	00000697          	auipc	a3,0x0\n"
            "   c:	01068067          	jr	16(a3) # 0x18\n"
            "  10:	00000697          	auipc	a3,0x0\n"
            "  14:	03668067          	jr	54(a3) # 0x46\n"
            "  18:	00892f83          	lw	t6,8(s2)\n"
            "  1c:	1ffd                	addi	t6,t6,-1\n"
            "  1e:	01f92423          	sw	t6,8(s2)\n"
            "  22:	000f8663          	beqz	t6,0x2e\n"
            "  26:	a005                	j	0x46\n"
            "  28:	0001                	nop\n"
            "  2a:	00000013          	nop\n"
            "  2e:	00000f97          	auipc	t6,0x0\n"
            "  32:	0fe1                	addi	t6,t6,24 # 0x46\n"
            "  34:	0001                	nop\n"
            "  36:	01f92223          	sw	t6,4(s2)\n"
            "  3a:	0089af83          	lw	t6,8(s3)\n"
            "  3e:	4505                	li	a0,1\n"
            "  40:	0344a423          	sw	s4,40(s1)\n"
            "  44:	8f82                	jr	t6\n"
            "  46:	0009af83          	lw	t6,0(s3)\n"
            "  4a:	0344a423          	sw	s4,40(s1)\n"
            "  4e:	8f82                	jr	t6\n"
            "  50:	0049af83          	lw	t6,4(s3)\n"
            "  54:	0344a423          	sw	s4,40(s1)\n"
            "  58:	8f82                	jr	t6"
        >>,
    ?assertStream(riscv32, Dump, Stream).

call_only_or_schedule_next_known_label_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    State1 = ?BACKEND:jump_table(State0, 2),
    State2 = ?BACKEND:add_label(State1, 1),
    State3 = ?BACKEND:add_label(State2, 2, 16#36),
    State4 = ?BACKEND:call_only_or_schedule_next(State3, 2, 2#1),
    State5 = ?BACKEND:call_primitive_last(State4, 0, [ctx, jit_state]),
    % OP_INT_CALL_END
    State6 = ?BACKEND:add_label(State5, 0),
    State7 = ?BACKEND:call_primitive_last(State6, 1, [ctx, jit_state]),
    State8 = ?BACKEND:update_branches(State7),
    Stream = ?BACKEND:stream(State8),
    Dump =
        <<
            "   0:	00000697          	auipc	a3,0x0\n"
            "   4:	04668067          	jr	70(a3) # 0x46\n"
            "   8:	00000697          	auipc	a3,0x0\n"
            "   c:	01068067          	jr	16(a3) # 0x18\n"
            "  10:	00000697          	auipc	a3,0x0\n"
            "  14:	02668067          	jr	38(a3) # 0x36\n"
            "  18:	00892f83          	lw	t6,8(s2)\n"
            "  1c:	1ffd                	addi	t6,t6,-1\n"
            "  1e:	01f92423          	sw	t6,8(s2)\n"
            "  22:	000f9a63          	bnez	t6,0x36\n"
            "  26:	00000f97          	auipc	t6,0x0\n"
            "  2a:	0fc1                	addi	t6,t6,16 # 0x36\n"
            "  2c:	01f92223          	sw	t6,4(s2)\n"
            "  30:	0089af83          	lw	t6,8(s3)\n"
            "  34:	4505                	li	a0,1\n"
            "  36:	0344a423          	sw	s4,40(s1)\n"
            "  3a:	8f82                	jr	t6\n"
            "  3c:	0009af83          	lw	t6,0(s3)\n"
            "  40:	0344a423          	sw	s4,40(s1)\n"
            "  44:	8f82                	jr	t6\n"
            "  46:	0049af83          	lw	t6,4(s3)\n"
            "  4a:	0344a423          	sw	s4,40(s1)\n"
            "  4e:	8f82                	jr	t6"
        >>,
    ?assertStream(riscv32, Dump, Stream).

%% Test with large gap (256+ bytes) to force mov_immediate path
call_only_or_schedule_next_and_label_relocation_large_gap_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    State1 = ?BACKEND:jump_table(State0, 2),
    % Add large padding by emitting many move_to_native_register operations
    % This creates a large gap between the jump table and the actual function bodies
    % Each operation emits ~2 bytes, so 128 operations = ~256 bytes
    StatePadded = lists:foldl(
        fun(_, S) ->
            ?BACKEND:move_to_native_register(S, {x_reg, 2}, a3)
        end,
        State1,
        lists:seq(1, 128)
    ),
    State2 = ?BACKEND:add_label(StatePadded, 1),
    State3 = ?BACKEND:call_only_or_schedule_next(State2, 2, 2#1),
    State4 = ?BACKEND:add_label(State3, 2),
    State5 = ?BACKEND:call_primitive_last(State4, 0, [ctx, jit_state]),
    % OP_INT_CALL_END
    State6 = ?BACKEND:add_label(State5, 0),
    State7 = ?BACKEND:call_primitive_last(State6, 1, [ctx, jit_state]),
    State8 = ?BACKEND:update_branches(State7),
    Stream = ?BACKEND:stream(State8),
    % Extract the final section starting at 0x118 (after jump table 24 bytes + 128 loads 256 bytes)
    % RISC-V: Jump table is 3×8=24 bytes, loads are 2 bytes each (compressed)
    Dump = <<
        "   0:	00892f83          	lw	t6,8(s2)\n"
        "   4:	1ffd                	addi	t6,t6,-1\n"
        "   6:	01f92423          	sw	t6,8(s2)\n"
        "   a:	000f8663          	beqz	t6,0x16\n"
        "   e:	a005                	j	0x2e\n"
        "  10:	0001                	nop\n"
        "  12:	00000013          	nop\n"
        "  16:	00000f97          	auipc	t6,0x0\n"
        "  1a:	0fe1                	addi	t6,t6,24 # 0x2e\n"
        "  1c:	0001                	nop\n"
        "  1e:	01f92223          	sw	t6,4(s2)\n"
        "  22:	0089af83          	lw	t6,8(s3)\n"
        "  26:	4505                	li	a0,1\n"
        "  28:	0344a423          	sw	s4,40(s1)\n"
        "  2c:	8f82                	jr	t6\n"
        "  2e:	0009af83          	lw	t6,0(s3)\n"
        "  32:	0344a423          	sw	s4,40(s1)\n"
        "  36:	8f82                	jr	t6\n"
        "  38:	0049af83          	lw	t6,4(s3)\n"
        "  3c:	0344a423          	sw	s4,40(s1)\n"
        "  40:	8f82                	jr	t6"
    >>,
    {_, RelevantBinary} = split_binary(Stream, 16#118),
    ?assertStream(riscv32, Dump, RelevantBinary).

call_bif_with_large_literal_integer_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    {State1, FuncPtr} = ?BACKEND:call_primitive(State0, 8, [jit_state, 2]),
    {State2, ArgReg} = ?BACKEND:call_primitive(State1, 15, [ctx, 998238357]),
    {State3, ResultReg} = ?BACKEND:call_func_ptr(State2, {free, FuncPtr}, [
        ctx, 0, 1, {free, {x_reg, 0}}, {free, ArgReg}
    ]),
    State4 = ?BACKEND:if_block(State3, {ResultReg, '==', 0}, fun(BSt0) ->
        ?BACKEND:call_primitive_last(BSt0, ?PRIM_HANDLE_ERROR, [ctx, jit_state, offset])
    end),
    State5 = ?BACKEND:move_to_vm_register(State4, ResultReg, {x_reg, 0}),
    State6 = ?BACKEND:free_native_registers(State5, [ResultReg]),
    ?BACKEND:assert_all_native_free(State6),
    Stream = ?BACKEND:stream(State6),
    Dump =
        <<
            "   0:	0209af83          	lw	t6,32(s3)\n"
            "   4:	1141                	addi	sp,sp,-16\n"
            "   6:	c006                	sw	ra,0(sp)\n"
            "   8:	4509                	li	a0,2\n"
            "   a:	9f82                	jalr	t6\n"
            "   c:	8faa                	mv	t6,a0\n"
            "   e:	4082                	lw	ra,0(sp)\n"
            "  10:	0141                	addi	sp,sp,16\n"
            "  12:	03c9af03          	lw	t5,60(s3)\n"
            "  16:	1141                	addi	sp,sp,-16\n"
            "  18:	c006                	sw	ra,0(sp)\n"
            "  1a:	c27e                	sw	t6,4(sp)\n"
            "  1c:	3b7ff537          	lui	a0,0x3b7ff\n"
            "  20:	89550513          	addi	a0,a0,-1899 # 0x3b7fe895\n"
            "  24:	0344a423          	sw	s4,40(s1)\n"
            "  28:	9f02                	jalr	t5\n"
            "  2a:	8f2a                	mv	t5,a0\n"
            "  2c:	4082                	lw	ra,0(sp)\n"
            "  2e:	4f92                	lw	t6,4(sp)\n"
            "  30:	0141                	addi	sp,sp,16\n"
            "  32:	0284aa03          	lw	s4,40(s1)\n"
            "  36:	1141                	addi	sp,sp,-16\n"
            "  38:	c006                	sw	ra,0(sp)\n"
            "  3a:	8526                	mv	a0,s1\n"
            "  3c:	4581                	li	a1,0\n"
            "  3e:	4605                	li	a2,1\n"
            "  40:	54d4                	lw	a3,44(s1)\n"
            "  42:	877a                	mv	a4,t5\n"
            "  44:	0344a423          	sw	s4,40(s1)\n"
            "  48:	9f82                	jalr	t6\n"
            "  4a:	8faa                	mv	t6,a0\n"
            "  4c:	4082                	lw	ra,0(sp)\n"
            "  4e:	0141                	addi	sp,sp,16\n"
            "  50:	0284aa03          	lw	s4,40(s1)\n"
            "  54:	000f9963          	bnez	t6,0x66\n"
            "  58:	0189af83          	lw	t6,24(s3)\n"
            "  5c:	05c00513          	li	a0,92\n"
            "  60:	0344a423          	sw	s4,40(s1)\n"
            "  64:	8f82                	jr	t6\n"
            "  66:	03f4a623          	sw	t6,44(s1)"
        >>,
    ?assertStream(riscv32, Dump, Stream).

get_list_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    {State1, Reg} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
    {State2, Reg} = ?BACKEND:and_(State1, {free, Reg}, ?TERM_PRIMARY_CLEAR_MASK),
    State3 = ?BACKEND:move_array_element(State2, Reg, 1, {y_reg, 1}),
    State4 = ?BACKEND:move_array_element(State3, Reg, 0, {y_reg, 0}),
    State5 = ?BACKEND:free_native_registers(State4, [Reg]),
    ?BACKEND:assert_all_native_free(State5),
    Stream = ?BACKEND:stream(State5),
    Dump =
        <<
            "   0:	02c4af83          	lw	t6,44(s1)\n"
            "   4:	ffcfff93          	andi	t6,t6,-4\n"
            "   8:	004fae83          	lw	t4,4(t6)\n"
            "   c:	01da2223          	sw	t4,4(s4)\n"
            "  10:	000fae83          	lw	t4,0(t6)\n"
            "  14:	01da2023          	sw	t4,0(s4)"
        >>,
    ?assertStream(riscv32, Dump, Stream).

is_integer_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    State1 = ?BACKEND:jump_table(State0, 1),
    Label = 1,
    Arg1 = {x_reg, 0},
    {State2, Reg} = ?BACKEND:move_to_native_register(State1, Arg1),
    State3 = ?BACKEND:if_block(
        State2, {Reg, '&', ?TERM_IMMED_TAG_MASK, '!=', ?TERM_INTEGER_TAG}, fun(MSt0) ->
            MSt1 = ?BACKEND:if_block(
                MSt0, {Reg, '&', ?TERM_PRIMARY_MASK, '!=', ?TERM_PRIMARY_BOXED}, fun(BSt0) ->
                    ?BACKEND:jump_to_label(BSt0, Label)
                end
            ),
            {MSt2, Reg} = ?BACKEND:and_(MSt1, {free, Reg}, ?TERM_PRIMARY_CLEAR_MASK),
            MSt3 = ?BACKEND:move_array_element(MSt2, Reg, 0, Reg),
            ?BACKEND:if_block(
                MSt3,
                {{free, Reg}, '&', ?TERM_BOXED_TAG_MASK, '!=', ?TERM_BOXED_POSITIVE_INTEGER},
                fun(BSt0) ->
                    ?BACKEND:jump_to_label(BSt0, Label)
                end
            )
        end
    ),
    State4 = ?BACKEND:free_native_registers(State3, [Reg]),
    ?BACKEND:assert_all_native_free(State4),
    State5 = ?BACKEND:add_label(State4, Label, 16#100),
    State6 = ?BACKEND:update_branches(State5),
    Stream = ?BACKEND:stream(State6),
    Dump =
        <<
            "   0:	ffff                	.insn	2, 0xffff\n"
            "   2:	ffff                	.insn	2, 0xffff\n"
            "   4:	ffff                	.insn	2, 0xffff\n"
            "   6:	ffff                	.insn	2, 0xffff\n"
            "   8:	00000697          	auipc	a3,0x0\n"
            "   c:	0f868067          	jr	248(a3) # 0x100\n"
            "  10:	02c4af83          	lw	t6,44(s1)\n"
            "  14:	ffffcf13          	not	t5,t6\n"
            "  18:	0f72                	slli	t5,t5,0x1c\n"
            "  1a:	020f0963          	beqz	t5,0x4c\n"
            "  1e:	8f7e                	mv	t5,t6\n"
            "  20:	003f7f13          	andi	t5,t5,3\n"
            "  24:	4e89                	li	t4,2\n"
            "  26:	01df0663          	beq	t5,t4,0x32\n"
            "  2a:	a8d9                	j	0x100\n"
            "  2c:	0001                	nop\n"
            "  2e:	00000013          	nop\n"
            "  32:	ffcfff93          	andi	t6,t6,-4\n"
            "  36:	000faf83          	lw	t6,0(t6)\n"
            "  3a:	03ffff93          	andi	t6,t6,63\n"
            "  3e:	4f21                	li	t5,8\n"
            "  40:	01ef8663          	beq	t6,t5,0x4c\n"
            "  44:	a875                	j	0x100\n"
            "  46:	0001                	nop\n"
            "  48:	00000013          	nop"
        >>,
    ?assertStream(riscv32, Dump, Stream).

cond_jump_to_label(Cond, Label, MMod, MSt0) ->
    MMod:if_block(MSt0, Cond, fun(BSt0) ->
        MMod:jump_to_label(BSt0, Label)
    end).

%% Keep the unoptimized version to test the and case.
is_number_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    State1 = ?BACKEND:jump_table(State0, 1),
    Label = 1,
    Arg1 = {x_reg, 0},
    {State2, Reg} = ?BACKEND:move_to_native_register(State1, Arg1),
    State3 = ?BACKEND:if_block(
        State2, {Reg, '&', ?TERM_IMMED_TAG_MASK, '!=', ?TERM_INTEGER_TAG}, fun(BSt0) ->
            BSt1 = cond_jump_to_label(
                {Reg, '&', ?TERM_PRIMARY_MASK, '!=', ?TERM_PRIMARY_BOXED}, Label, ?BACKEND, BSt0
            ),
            {BSt2, Reg} = ?BACKEND:and_(BSt1, {free, Reg}, ?TERM_PRIMARY_CLEAR_MASK),
            BSt3 = ?BACKEND:move_array_element(BSt2, Reg, 0, Reg),
            cond_jump_to_label(
                {'and', [
                    {Reg, '&', ?TERM_BOXED_TAG_MASK, '!=', ?TERM_BOXED_POSITIVE_INTEGER},
                    {{free, Reg}, '&', ?TERM_BOXED_TAG_MASK, '!=', ?TERM_BOXED_FLOAT}
                ]},
                Label,
                ?BACKEND,
                BSt3
            )
        end
    ),
    State4 = ?BACKEND:free_native_registers(State3, [Reg]),
    ?BACKEND:assert_all_native_free(State4),
    State5 = ?BACKEND:add_label(State4, Label, 16#100),
    State6 = ?BACKEND:update_branches(State5),
    Stream = ?BACKEND:stream(State6),
    Dump =
        <<
            "   0:	ffff                	.insn	2, 0xffff\n"
            "   2:	ffff                	.insn	2, 0xffff\n"
            "   4:	ffff                	.insn	2, 0xffff\n"
            "   6:	ffff                	.insn	2, 0xffff\n"
            "   8:	00000697          	auipc	a3,0x0\n"
            "   c:	0f868067          	jr	248(a3) # 0x100\n"
            "  10:	02c4af83          	lw	t6,44(s1)\n"
            "  14:	ffffcf13          	not	t5,t6\n"
            "  18:	0f72                	slli	t5,t5,0x1c\n"
            "  1a:	020f0f63          	beqz	t5,0x58\n"
            "  1e:	8f7e                	mv	t5,t6\n"
            "  20:	003f7f13          	andi	t5,t5,3\n"
            "  24:	4e89                	li	t4,2\n"
            "  26:	01df0663          	beq	t5,t4,0x32\n"
            "  2a:	a8d9                	j	0x100\n"
            "  2c:	0001                	nop\n"
            "  2e:	00000013          	nop\n"
            "  32:	ffcfff93          	andi	t6,t6,-4\n"
            "  36:	000faf83          	lw	t6,0(t6)\n"
            "  3a:	8f7e                	mv	t5,t6\n"
            "  3c:	03ff7f13          	andi	t5,t5,63\n"
            "  40:	4ea1                	li	t4,8\n"
            "  42:	01df0b63          	beq	t5,t4,0x58\n"
            "  46:	03ffff93          	andi	t6,t6,63\n"
            "  4a:	4f61                	li	t5,24\n"
            "  4c:	01ef8663          	beq	t6,t5,0x58\n"
            "  50:	a845                	j	0x100\n"
            "  52:	0001                	nop\n"
            "  54:	00000013          	nop"
        >>,
    ?assertStream(riscv32, Dump, Stream).

is_boolean_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    State1 = ?BACKEND:jump_table(State0, 1),
    Label = 1,
    {State2, Reg} = ?BACKEND:move_to_native_register(State1, {x_reg, 0}),
    State3 = ?BACKEND:if_block(State2, {Reg, '!=', ?TRUE_ATOM}, fun(BSt0) ->
        ?BACKEND:if_block(BSt0, {Reg, '!=', ?FALSE_ATOM}, fun(BSt1) ->
            ?BACKEND:jump_to_label(BSt1, Label)
        end)
    end),
    State4 = ?BACKEND:free_native_registers(State3, [Reg]),
    ?BACKEND:assert_all_native_free(State4),
    State5 = ?BACKEND:add_label(State4, Label, 16#100),
    State6 = ?BACKEND:update_branches(State5),
    Stream = ?BACKEND:stream(State6),
    Dump = <<
        "   0:	ffff                	.insn	2, 0xffff\n"
        "   2:	ffff                	.insn	2, 0xffff\n"
        "   4:	ffff                	.insn	2, 0xffff\n"
        "   6:	ffff                	.insn	2, 0xffff\n"
        "   8:	00000697          	auipc	a3,0x0\n"
        "   c:	0f868067          	jr	248(a3) # 0x100\n"
        "  10:	02c4af83          	lw	t6,44(s1)\n"
        "  14:	04b00f13          	li	t5,75\n"
        "  18:	01ef8963          	beq	t6,t5,0x2a\n"
        "  1c:	4f2d                	li	t5,11\n"
        "  1e:	01ef8663          	beq	t6,t5,0x2a\n"
        "  22:	a8f9                	j	0x100\n"
        "  24:	0001                	nop\n"
        "  26:	00000013          	nop"
    >>,
    ?assertStream(riscv32, Dump, Stream).

is_boolean_far_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    Label = 1,
    State1 = ?BACKEND:jump_table(State0, 1),
    {State2, Reg} = ?BACKEND:move_to_native_register(State1, {x_reg, 0}),
    State3 = ?BACKEND:if_block(State2, {Reg, '!=', ?TRUE_ATOM}, fun(BSt0) ->
        ?BACKEND:if_block(BSt0, {Reg, '!=', ?FALSE_ATOM}, fun(BSt1) ->
            ?BACKEND:jump_to_label(BSt1, Label)
        end)
    end),
    State4 = ?BACKEND:free_native_registers(State3, [Reg]),
    ?BACKEND:assert_all_native_free(State4),
    State5 = ?BACKEND:add_label(State4, Label, 16#1000),
    State6 = ?BACKEND:update_branches(State5),
    Stream = ?BACKEND:stream(State6),
    Dump =
        <<
            "   0:	ffff                	.insn	2, 0xffff\n"
            "   2:	ffff                	.insn	2, 0xffff\n"
            "   4:	ffff                	.insn	2, 0xffff\n"
            "   6:	ffff                	.insn	2, 0xffff\n"
            "   8:	00001697          	auipc	a3,0x1\n"
            "   c:	ff868067          	jr	-8(a3) # 0x1000\n"
            "  10:	02c4af83          	lw	t6,44(s1)\n"
            "  14:	04b00f13          	li	t5,75\n"
            "  18:	01ef8963          	beq	t6,t5,0x2a\n"
            "  1c:	4f2d                	li	t5,11\n"
            "  1e:	01ef8663          	beq	t6,t5,0x2a\n"
            "  22:	7df0006f          	j	0x1000\n"
            "  26:	00000013          	nop"
        >>,
    ?assertStream(riscv32, Dump, Stream).

is_boolean_far_known_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    State1 = ?BACKEND:jump_table(State0, 1),
    Label = 1,
    State2 = ?BACKEND:add_label(State1, Label, 16#1000),
    {State3, Reg} = ?BACKEND:move_to_native_register(State2, {x_reg, 0}),
    State4 = ?BACKEND:if_block(State3, {Reg, '!=', ?TRUE_ATOM}, fun(BSt0) ->
        ?BACKEND:if_block(BSt0, {Reg, '!=', ?FALSE_ATOM}, fun(BSt1) ->
            ?BACKEND:jump_to_label(BSt1, Label)
        end)
    end),
    State5 = ?BACKEND:free_native_registers(State4, [Reg]),
    ?BACKEND:assert_all_native_free(State5),
    State6 = ?BACKEND:update_branches(State5),
    Stream = ?BACKEND:stream(State6),
    Dump =
        <<
            "   0:	ffff                	.insn	2, 0xffff\n"
            "   2:	ffff                	.insn	2, 0xffff\n"
            "   4:	ffff                	.insn	2, 0xffff\n"
            "   6:	ffff                	.insn	2, 0xffff\n"
            "   8:	00001697          	auipc	a3,0x1\n"
            "   c:	ff868067          	jr	-8(a3) # 0x1000\n"
            "  10:	02c4af83          	lw	t6,44(s1)\n"
            "  14:	04b00f13          	li	t5,75\n"
            "  18:	01ef8963          	beq	t6,t5,0x2a\n"
            "  1c:	4f2d                	li	t5,11\n"
            "  1e:	01ef8663          	beq	t6,t5,0x2a\n"
            "  22:	00001f17          	auipc	t5,0x1\n"
            "  26:	fdef0067          	jr	-34(t5) # 0x1000"
        >>,
    ?assertStream(riscv32, Dump, Stream).

%% Test OP_WAIT_TIMEOUT pattern that uses set_continuation_to_offset and continuation_entry_point
wait_timeout_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),

    Label = 42,
    {State1, OffsetRef0} = ?BACKEND:set_continuation_to_offset(State0),
    {State2, TimeoutReg} = ?BACKEND:move_to_native_register(State1, 5000),
    State3 = ?BACKEND:call_primitive_last(State2, ?PRIM_WAIT_TIMEOUT, [
        ctx, jit_state, {free, TimeoutReg}, Label
    ]),
    State4 = ?BACKEND:add_label(State3, OffsetRef0),
    State5 = ?BACKEND:continuation_entry_point(State4),
    {State6, ResultReg0} = ?BACKEND:call_primitive(State5, ?PRIM_PROCESS_SIGNAL_MESSAGES, [
        ctx, jit_state
    ]),
    State7 = ?BACKEND:return_if_not_equal_to_ctx(State6, {free, ResultReg0}),
    % ?WAITING_TIMEOUT_EXPIRED
    {State8, ResultReg1} = ?BACKEND:call_primitive(State7, ?PRIM_CONTEXT_GET_FLAGS, [ctx, 2]),
    State9 = ?BACKEND:if_block(State8, {{free, ResultReg1}, '==', 0}, fun(BlockSt) ->
        ?BACKEND:call_primitive_last(BlockSt, ?PRIM_WAIT_TIMEOUT_TRAP_HANDLER, [
            ctx, jit_state, Label
        ])
    end),
    State10 = ?BACKEND:update_branches(State9),

    Stream = ?BACKEND:stream(State10),
    Dump =
        <<
            "   0:	00000f97          	auipc	t6,0x0\n"
            "   4:	022f8f93          	addi	t6,t6,34 # 0x22\n"
            "   8:	01f92223          	sw	t6,4(s2)\n"
            "   c:	6f85                	lui	t6,0x1\n"
            "   e:	388f8f93          	addi	t6,t6,904 # 0x1388\n"
            "  12:	0789af03          	lw	t5,120(s3)\n"
            "  16:	857e                	mv	a0,t6\n"
            "  18:	02a00593          	li	a1,42\n"
            "  1c:	0344a423          	sw	s4,40(s1)\n"
            "  20:	8f02                	jr	t5\n"
            "  22:	0549af83          	lw	t6,84(s3)\n"
            "  26:	1141                	addi	sp,sp,-16\n"
            "  28:	c006                	sw	ra,0(sp)\n"
            "  2a:	0344a423          	sw	s4,40(s1)\n"
            "  2e:	9f82                	jalr	t6\n"
            "  30:	8faa                	mv	t6,a0\n"
            "  32:	4082                	lw	ra,0(sp)\n"
            "  34:	0141                	addi	sp,sp,16\n"
            "  36:	0284aa03          	lw	s4,40(s1)\n"
            "  3a:	009f8463          	beq	t6,s1,0x42\n"
            "  3e:	857e                	mv	a0,t6\n"
            "  40:	8082                	ret\n"
            "  42:	08400f93          	li	t6,132\n"
            "  46:	9fce                	add	t6,t6,s3\n"
            "  48:	000faf83          	lw	t6,0(t6)\n"
            "  4c:	1141                	addi	sp,sp,-16\n"
            "  4e:	c006                	sw	ra,0(sp)\n"
            "  50:	4509                	li	a0,2\n"
            "  52:	9f82                	jalr	t6\n"
            "  54:	8faa                	mv	t6,a0\n"
            "  56:	4082                	lw	ra,0(sp)\n"
            "  58:	0141                	addi	sp,sp,16\n"
            "  5a:	000f9963          	bnez	t6,0x6c\n"
            "  5e:	07c9af83          	lw	t6,124(s3)\n"
            "  62:	02a00513          	li	a0,42\n"
            "  66:	0344a423          	sw	s4,40(s1)\n"
            "  6a:	8f82                	jr	t6"
        >>,
    ?assertStream(riscv32, Dump, Stream).

%% Test OP_WAIT pattern that uses set_continuation_to_label
wait_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),

    State1 = ?BACKEND:jump_table(State0, 5),
    State2 = ?BACKEND:add_label(State1, 1),
    Label = 2,
    State3 = ?BACKEND:set_continuation_to_label(State2, Label),
    State4 = ?BACKEND:call_primitive_last(State3, ?PRIM_SCHEDULE_WAIT_CP, [ctx, jit_state]),
    State5 = ?BACKEND:add_label(State4, Label, 16#100),
    State6 = ?BACKEND:update_branches(State5),

    Stream = ?BACKEND:stream(State6),
    Dump =
        <<
            "   0:	ffff                	.insn	2, 0xffff\n"
            "   2:	ffff                	.insn	2, 0xffff\n"
            "   4:	ffff                	.insn	2, 0xffff\n"
            "   6:	ffff                	.insn	2, 0xffff\n"
            "   8:	00000697          	auipc	a3,0x0\n"
            "   c:	02868067          	jr	40(a3) # 0x30\n"
            "  10:	00000697          	auipc	a3,0x0\n"
            "  14:	0f068067          	jr	240(a3) # 0x100\n"
            "  18:	ffff                	.insn	2, 0xffff\n"
            "  1a:	ffff                	.insn	2, 0xffff\n"
            "  1c:	ffff                	.insn	2, 0xffff\n"
            "  1e:	ffff                	.insn	2, 0xffff\n"
            "  20:	ffff                	.insn	2, 0xffff\n"
            "  22:	ffff                	.insn	2, 0xffff\n"
            "  24:	ffff                	.insn	2, 0xffff\n"
            "  26:	ffff                	.insn	2, 0xffff\n"
            "  28:	ffff                	.insn	2, 0xffff\n"
            "  2a:	ffff                	.insn	2, 0xffff\n"
            "  2c:	ffff                	.insn	2, 0xffff\n"
            "  2e:	ffff                	.insn	2, 0xffff\n"
            "  30:	00000f97          	auipc	t6,0x0\n"
            "  34:	0d0f8f93          	addi	t6,t6,208 # 0x100\n"
            "  38:	01f92223          	sw	t6,4(s2)\n"
            "  3c:	0749af83          	lw	t6,116(s3)\n"
            "  40:	0344a423          	sw	s4,40(s1)\n"
            "  44:	8f82                	jr	t6"
        >>,
    ?assertStream(riscv32, Dump, Stream).

%% Test set_continuation_to_label with known label
wait_known_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),

    State1 = ?BACKEND:jump_table(State0, 5),
    State2 = ?BACKEND:add_label(State1, 1),
    Label = 2,
    State3 = ?BACKEND:add_label(State2, Label, 16#100),
    State4 = ?BACKEND:set_continuation_to_label(State3, Label),
    State5 = ?BACKEND:call_primitive_last(State4, ?PRIM_SCHEDULE_WAIT_CP, [ctx, jit_state]),
    State6 = ?BACKEND:update_branches(State5),

    Stream = ?BACKEND:stream(State6),
    Dump =
        <<
            "   0:	ffff                	.insn	2, 0xffff\n"
            "   2:	ffff                	.insn	2, 0xffff\n"
            "   4:	ffff                	.insn	2, 0xffff\n"
            "   6:	ffff                	.insn	2, 0xffff\n"
            "   8:	00000697          	auipc	a3,0x0\n"
            "   c:	02868067          	jr	40(a3) # 0x30\n"
            "  10:	00000697          	auipc	a3,0x0\n"
            "  14:	0f068067          	jr	240(a3) # 0x100\n"
            "  18:	ffff                	.insn	2, 0xffff\n"
            "  1a:	ffff                	.insn	2, 0xffff\n"
            "  1c:	ffff                	.insn	2, 0xffff\n"
            "  1e:	ffff                	.insn	2, 0xffff\n"
            "  20:	ffff                	.insn	2, 0xffff\n"
            "  22:	ffff                	.insn	2, 0xffff\n"
            "  24:	ffff                	.insn	2, 0xffff\n"
            "  26:	ffff                	.insn	2, 0xffff\n"
            "  28:	ffff                	.insn	2, 0xffff\n"
            "  2a:	ffff                	.insn	2, 0xffff\n"
            "  2c:	ffff                	.insn	2, 0xffff\n"
            "  2e:	ffff                	.insn	2, 0xffff\n"
            "  30:	00000f97          	auipc	t6,0x0\n"
            "  34:	0d0f8f93          	addi	t6,t6,208 # 0x100\n"
            "  38:	01f92223          	sw	t6,4(s2)\n"
            "  3c:	0749af83          	lw	t6,116(s3)\n"
            "  40:	0344a423          	sw	s4,40(s1)\n"
            "  44:	8f82                	jr	t6"
        >>,
    ?assertStream(riscv32, Dump, Stream).

%% Test return_labels_and_lines/2 function
return_labels_and_lines_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    State1 = ?BACKEND:jump_table(State0, 2),

    % Test return_labels_and_lines with some sample labels and lines
    State2 = ?BACKEND:add_label(State1, 2, 32),
    State3 = ?BACKEND:add_label(State2, 1, 16),

    % {Line, Offset} pairs
    SortedLines = [{10, 16}, {20, 32}],

    State4 = ?BACKEND:return_labels_and_lines(State3, SortedLines),
    Stream = ?BACKEND:stream(State4),

    % Should have jump table + generated code with label/line tables
    ?assert(byte_size(Stream) >= 32),

    % Expected: jump table (3 entries, 24 bytes) + auipc + addi + ret + padding + labels table + lines table
    Dump =
        <<
            "   0:  ffff                .insn   2, 0xffff\n"
            "   2:  ffff                .insn   2, 0xffff\n"
            "   4:  ffff                .insn   2, 0xffff\n"
            "   6:  ffff                .insn   2, 0xffff\n"
            "   8:  00000697            auipc   a3,0x0\n"
            "   c:  00868067            jr  8(a3) # 0x10\n"
            "  10:  00000697            auipc   a3,0x0\n"
            "  14:  01068067            jr  16(a3) # 0x20\n"
            "  18:  00000517            auipc   a0,0x0\n"
            "  1c:  0529                addi    a0,a0,10 # 0x22\n"
            "  1e:  8082                ret\n"
            "  20:  ffff                .insn   2, 0xffff\n"
            "  22:  0200                addi    s0,sp,256\n"
            "  24:  0100                addi    s0,sp,128\n"
            "  26:  0000                unimp\n"
            "  28:  1000                addi    s0,sp,32\n"
            "  2a:  0200                addi    s0,sp,256\n"
            "  2c:  0000                unimp\n"
            "  2e:  2000                fld fs0,0(s0)\n"
            "  30:  0200                addi    s0,sp,256\n"
            "  32:  0a00                addi    s0,sp,272\n"
            "  34:  0000                unimp\n"
            "  36:  1000                addi    s0,sp,32\n"
            "  38:  1400                addi    s0,sp,544\n"
            "  3a:  0000                unimp\n"
            "  3c:  2000                fld fs0,0(s0)"
        >>,
    ?assertStream(riscv32, Dump, Stream).

%% Test call_primitive with {free, {x_reg, X}}
gc_bif2_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    {State1, FuncPtr} = ?BACKEND:call_primitive(State0, ?PRIM_GET_IMPORTED_BIF, [jit_state, 42]),
    {State2, _ResultReg} = ?BACKEND:call_func_ptr(State1, {free, FuncPtr}, [
        ctx, 0, 3, {y_reg, 0}, {free, {x_reg, 0}}
    ]),

    Stream = ?BACKEND:stream(State2),
    Dump =
        <<
            "   0:	0209af83          	lw	t6,32(s3)\n"
            "   4:	1141                	addi	sp,sp,-16\n"
            "   6:	c006                	sw	ra,0(sp)\n"
            "   8:	02a00513          	li	a0,42\n"
            "   c:	9f82                	jalr	t6\n"
            "   e:	8faa                	mv	t6,a0\n"
            "  10:	4082                	lw	ra,0(sp)\n"
            "  12:	0141                	addi	sp,sp,16\n"
            "  14:	1141                	addi	sp,sp,-16\n"
            "  16:	c006                	sw	ra,0(sp)\n"
            "  18:	8526                	mv	a0,s1\n"
            "  1a:	4581                	li	a1,0\n"
            "  1c:	460d                	li	a2,3\n"
            "  1e:	000a2683          	lw	a3,0(s4)\n"
            "  22:	54d8                	lw	a4,44(s1)\n"
            "  24:	0344a423          	sw	s4,40(s1)\n"
            "  28:	9f82                	jalr	t6\n"
            "  2a:	8faa                	mv	t6,a0\n"
            "  2c:	4082                	lw	ra,0(sp)\n"
            "  2e:	0141                	addi	sp,sp,16\n"
            "  30:	0284aa03          	lw	s4,40(s1)"
        >>,
    ?assertStream(riscv32, Dump, Stream).

%% Test case where parameter value is in a1
memory_ensure_free_with_roots_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    {State1, _FuncPtr} = ?BACKEND:call_primitive(State0, ?PRIM_MEMORY_ENSURE_FREE_WITH_ROOTS, [
        ctx, jit_state, {free, a1}, 4, 1
    ]),

    Stream = ?BACKEND:stream(State1),
    Dump =
        <<
            "   0:	0b000f93          	li	t6,176\n"
            "   4:	9fce                	add	t6,t6,s3\n"
            "   6:	000faf83          	lw	t6,0(t6)\n"
            "   a:	1141                	addi	sp,sp,-16\n"
            "   c:	c006                	sw	ra,0(sp)\n"
            "   e:	852e                	mv	a0,a1\n"
            "  10:	4591                	li	a1,4\n"
            "  12:	4605                	li	a2,1\n"
            "  14:	0344a423          	sw	s4,40(s1)\n"
            "  18:	9f82                	jalr	t6\n"
            "  1a:	8faa                	mv	t6,a0\n"
            "  1c:	4082                	lw	ra,0(sp)\n"
            "  1e:	0141                	addi	sp,sp,16\n"
            "  20:	0284aa03          	lw	s4,40(s1)"
        >>,
    ?assertStream(riscv32, Dump, Stream).

call_ext_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    State1 = ?BACKEND:decrement_reductions_and_maybe_schedule_next(State0, 2#1),
    State2 = ?BACKEND:call_primitive_with_cp(State1, 4, [ctx, jit_state, 2, 5, -1]),
    ?BACKEND:assert_all_native_free(State2),
    Stream = ?BACKEND:stream(State2),
    Dump =
        <<
            "   0:	00892f83          	lw	t6,8(s2)\n"
            "   4:	1ffd                	addi	t6,t6,-1\n"
            "   6:	01f92423          	sw	t6,8(s2)\n"
            "   a:	000f9e63          	bnez	t6,0x26\n"
            "   e:	00000f97          	auipc	t6,0x0\n"
            "  12:	0fe1                	addi	t6,t6,24 # 0x26\n"
            "  14:	0001                	nop\n"
            "  16:	01f92223          	sw	t6,4(s2)\n"
            "  1a:	0089af83          	lw	t6,8(s3)\n"
            "  1e:	4505                	li	a0,1\n"
            "  20:	0344a423          	sw	s4,40(s1)\n"
            "  24:	8f82                	jr	t6\n"
            "  26:	00092f83          	lw	t6,0(s2)\n"
            "  2a:	07f4aa23          	sw	t6,116(s1)\n"
            "  2e:	12800f93          	li	t6,296\n"
            "  32:	00000013          	nop\n"
            "  36:	07f4a823          	sw	t6,112(s1)\n"
            "  3a:	0109af83          	lw	t6,16(s3)\n"
            "  3e:	4509                	li	a0,2\n"
            "  40:	4595                	li	a1,5\n"
            "  42:	567d                	li	a2,-1\n"
            "  44:	0344a423          	sw	s4,40(s1)\n"
            "  48:	8f82                	jr	t6"
        >>,
    ?assertStream(riscv32, Dump, Stream).

call_fun_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    State1 = ?BACKEND:decrement_reductions_and_maybe_schedule_next(State0, 2#1),
    FuncReg = {x_reg, 0},
    ArgsCount = 0,
    {State2, Reg} = ?BACKEND:move_to_native_register(State1, FuncReg),
    {State3, RegCopy} = ?BACKEND:copy_to_native_register(State2, Reg),
    State4 = ?BACKEND:if_block(
        State3, {RegCopy, '&', ?TERM_PRIMARY_MASK, '!=', ?TERM_PRIMARY_BOXED}, fun(BSt0) ->
            ?BACKEND:call_primitive_last(BSt0, ?PRIM_RAISE_ERROR_TUPLE, [
                ctx, jit_state, offset, ?BADFUN_ATOM, RegCopy
            ])
        end
    ),
    {State5, RegCopy} = ?BACKEND:and_(State4, {free, RegCopy}, ?TERM_PRIMARY_CLEAR_MASK),
    State6 = ?BACKEND:move_array_element(State5, RegCopy, 0, RegCopy),
    State7 = ?BACKEND:if_block(
        State6, {RegCopy, '&', ?TERM_BOXED_TAG_MASK, '!=', ?TERM_BOXED_FUN}, fun(BSt0) ->
            ?BACKEND:call_primitive_last(BSt0, ?PRIM_RAISE_ERROR_TUPLE, [
                ctx, jit_state, offset, ?BADFUN_ATOM, RegCopy
            ])
        end
    ),
    State8 = ?BACKEND:free_native_registers(State7, [RegCopy]),
    State9 = ?BACKEND:call_primitive_with_cp(State8, ?PRIM_CALL_FUN, [
        ctx, jit_state, Reg, ArgsCount
    ]),
    ?BACKEND:assert_all_native_free(State9),
    Stream = ?BACKEND:stream(State9),
    Dump =
        <<
            "   0:	00892f83          	lw	t6,8(s2)\n"
            "   4:	1ffd                	addi	t6,t6,-1\n"
            "   6:	01f92423          	sw	t6,8(s2)\n"
            "   a:	000f9e63          	bnez	t6,0x26\n"
            "   e:	00000f97          	auipc	t6,0x0\n"
            "  12:	0fe1                	addi	t6,t6,24 # 0x26\n"
            "  14:	0001                	nop\n"
            "  16:	01f92223          	sw	t6,4(s2)\n"
            "  1a:	0089af83          	lw	t6,8(s3)\n"
            "  1e:	4505                	li	a0,1\n"
            "  20:	0344a423          	sw	s4,40(s1)\n"
            "  24:	8f82                	jr	t6\n"
            "  26:	02c4af83          	lw	t6,44(s1)\n"
            "  2a:	8f7e                	mv	t5,t6\n"
            "  2c:	8efa                	mv	t4,t5\n"
            "  2e:	003efe93          	andi	t4,t4,3\n"
            "  32:	4e09                	li	t3,2\n"
            "  34:	01ce8c63          	beq	t4,t3,0x4c\n"
            "  38:	04c9af83          	lw	t6,76(s3)\n"
            "  3c:	03c00513          	li	a0,60\n"
            "  40:	18b00593          	li	a1,395\n"
            "  44:	867a                	mv	a2,t5\n"
            "  46:	0344a423          	sw	s4,40(s1)\n"
            "  4a:	8f82                	jr	t6\n"
            "  4c:	ffcf7f13          	andi	t5,t5,-4\n"
            "  50:	000f2f03          	lw	t5,0(t5)\n"
            "  54:	8efa                	mv	t4,t5\n"
            "  56:	03fefe93          	andi	t4,t4,63\n"
            "  5a:	4e51                	li	t3,20\n"
            "  5c:	01ce8c63          	beq	t4,t3,0x74\n"
            "  60:	04c9af83          	lw	t6,76(s3)\n"
            "  64:	06400513          	li	a0,100\n"
            "  68:	18b00593          	li	a1,395\n"
            "  6c:	867a                	mv	a2,t5\n"
            "  6e:	0344a423          	sw	s4,40(s1)\n"
            "  72:	8f82                	jr	t6\n"
            "  74:	00092f03          	lw	t5,0(s2)\n"
            "  78:	07e4aa23          	sw	t5,116(s1)\n"
            "  7c:	27000f13          	li	t5,624\n"
            "  80:	00000013          	nop\n"
            "  84:	07e4a823          	sw	t5,112(s1)\n"
            "  88:	08000f13          	li	t5,128\n"
            "  8c:	9f4e                	add	t5,t5,s3\n"
            "  8e:	000f2f03          	lw	t5,0(t5)\n"
            "  92:	857e                	mv	a0,t6\n"
            "  94:	4581                	li	a1,0\n"
            "  96:	0344a423          	sw	s4,40(s1)\n"
            "  9a:	8f02                	jr	t5"
        >>,
    ?assertStream(riscv32, Dump, Stream).

decrement_reductions_invalidates_cache_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    {State1, Reg} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
    State2 = ?BACKEND:free_native_registers(State1, [Reg]),
    State3 = ?BACKEND:decrement_reductions_and_maybe_schedule_next(State2, 2#1),
    {State4, Reg} = ?BACKEND:move_to_native_register(State3, {x_reg, 0}),
    Stream = ?BACKEND:stream(State4),
    Dump = <<
        "   0:	02c4af83          	lw	t6,44(s1)\n"
        "   4:	00892f83          	lw	t6,8(s2)\n"
        "   8:	1ffd                	addi	t6,t6,-1\n"
        "   a:	01f92423          	sw	t6,8(s2)\n"
        "   e:	000f9e63          	bnez	t6,0x2a\n"
        "  12:	00000f97          	auipc	t6,0x0\n"
        "  16:	0fe1                	addi	t6,t6,24 # 0x2a\n"
        "  18:	0001                	nop\n"
        "  1a:	01f92223          	sw	t6,4(s2)\n"
        "  1e:	0089af83          	lw	t6,8(s3)\n"
        "  22:	4505                	li	a0,1\n"
        "  24:	0344a423          	sw	s4,40(s1)\n"
        "  28:	8f82                	jr	t6\n"
        "  2a:	02c4af83          	lw	t6,44(s1)"
    >>,
    ?assertStream(riscv32, Dump, Stream).

move_to_vm_register_test0(State, Source, Dest, Dump) ->
    State1 = ?BACKEND:move_to_vm_register(State, Source, Dest),
    State2 = ?BACKEND:jump_to_offset(State1, 16#100),
    Stream = ?BACKEND:stream(State2),
    ?assertStream(riscv32, Dump, Stream).

move_to_vm_register_test_() ->
    {setup,
        fun() ->
            ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0))
        end,
        fun(State0) ->
            [
                ?_test(begin
                    move_to_vm_register_test0(State0, 0, {x_reg, 0}, <<
                        "   0:	4f81                	li	t6,0\n"
                        "   2:	03f4a623          	sw	t6,44(s1)\n"
                        "   6:	a8ed                	j	0x100"
                    >>)
                end),
                ?_test(begin
                    move_to_vm_register_test0(State0, 0, {x_reg, extra}, <<
                        "   0:	4f81                	li	t6,0\n"
                        "   2:	07f4a623          	sw	t6,108(s1)\n"
                        "   6:	a8ed                	j	0x100"
                    >>)
                end),
                ?_test(begin
                    move_to_vm_register_test0(State0, 0, {ptr, t5}, <<
                        "      0:   4f81                    li  t6,0\n"
                        "      2:   01ff2023            sw  t6,0(t5)\n"
                        "      6:   a8ed                    j   0x100"
                    >>)
                end),
                ?_test(begin
                    move_to_vm_register_test0(State0, 0, {y_reg, 2}, <<
                        "   0:	4f01                	li	t5,0\n"
                        "   2:	01ea2423          	sw	t5,8(s4)\n"
                        "   6:	a8ed                	j	0x100"
                    >>)
                end),
                ?_test(begin
                    move_to_vm_register_test0(State0, 0, {y_reg, 20}, <<
                        "   0:	4f01                	li	t5,0\n"
                        "   2:	05ea2823          	sw	t5,80(s4)\n"
                        "   6:	a8ed                	j	0x100"
                    >>)
                end),
                %% Test: Immediate to x_reg
                ?_test(begin
                    move_to_vm_register_test0(State0, 42, {x_reg, 0}, <<
                        "   0:	02a00f93          	li	t6,42\n"
                        "   4:	03f4a623          	sw	t6,44(s1)\n"
                        "   8:	a8e5                	j	0x100"
                    >>)
                end),
                ?_test(begin
                    move_to_vm_register_test0(State0, 42, {x_reg, extra}, <<
                        "   0:	02a00f93          	li	t6,42\n"
                        "   4:	07f4a623          	sw	t6,108(s1)\n"
                        "   8:	a8e5                	j	0x100"
                    >>)
                end),
                ?_test(begin
                    move_to_vm_register_test0(State0, 42, {y_reg, 2}, <<
                        "   0:	02a00f13          	li	t5,42\n"
                        "   4:	01ea2423          	sw	t5,8(s4)\n"
                        "   8:	a8e5                	j	0x100"
                    >>)
                end),
                ?_test(begin
                    move_to_vm_register_test0(State0, 42, {y_reg, 20}, <<
                        "   0:	02a00f13          	li	t5,42\n"
                        "   4:	05ea2823          	sw	t5,80(s4)\n"
                        "   8:	a8e5                	j	0x100"
                    >>)
                end),
                %% Test: Immediate to ptr
                ?_test(begin
                    move_to_vm_register_test0(State0, 99, {ptr, a3}, <<
                        "      0:   06300f93            li  t6,99\n"
                        "      4:   01f6a023            sw  t6,0(a3)\n"
                        "      8:   a8e5                    j   0x100"
                    >>)
                end),
                %% Test: x_reg to x_reg
                ?_test(begin
                    move_to_vm_register_test0(State0, {x_reg, 1}, {x_reg, 2}, <<
                        "   0:	0304af83          	lw	t6,48(s1)\n"
                        "   4:	03f4aa23          	sw	t6,52(s1)\n"
                        "   8:	a8e5                	j	0x100"
                    >>)
                end),
                %% Test: x_reg to ptr
                ?_test(begin
                    move_to_vm_register_test0(State0, {x_reg, 1}, {ptr, a1}, <<
                        "   0:	0304af83          	lw	t6,48(s1)\n"
                        "   4:	01f5a023          	sw	t6,0(a1)\n"
                        "   8:	a8e5                	j	0x100"
                    >>)
                end),
                %% Test: ptr to x_reg
                ?_test(begin
                    move_to_vm_register_test0(State0, {ptr, t3}, {x_reg, 3}, <<
                        "   0:	000e2f83          	lw	t6,0(t3)\n"
                        "   4:	03f4ac23          	sw	t6,56(s1)\n"
                        "   8:	a8e5                	j	0x100"
                    >>)
                end),
                %% Test: x_reg to y_reg
                ?_test(begin
                    move_to_vm_register_test0(State0, {x_reg, 0}, {y_reg, 1}, <<
                        "   0:	02c4af83          	lw	t6,44(s1)\n"
                        "   4:	01fa2223          	sw	t6,4(s4)\n"
                        "   8:	a8e5                	j	0x100"
                    >>)
                end),
                %% Test: y_reg to x_reg
                ?_test(begin
                    move_to_vm_register_test0(State0, {y_reg, 0}, {x_reg, 3}, <<
                        "   0:	000a2f83          	lw	t6,0(s4)\n"
                        "   4:	03f4ac23          	sw	t6,56(s1)\n"
                        "   8:	a8e5                	j	0x100"
                    >>)
                end),
                %% Test: y_reg to y_reg
                ?_test(begin
                    move_to_vm_register_test0(State0, {y_reg, 1}, {x_reg, 3}, <<
                        "   0:	004a2f83          	lw	t6,4(s4)\n"
                        "   4:	03f4ac23          	sw	t6,56(s1)\n"
                        "   8:	a8e5                	j	0x100"
                    >>)
                end),
                %% Test: Native register to x_reg
                ?_test(begin
                    move_to_vm_register_test0(State0, t4, {x_reg, 0}, <<
                        "   0:	03d4a623          	sw	t4,44(s1)\n"
                        "   4:	a8f5                	j	0x100"
                    >>)
                end),
                ?_test(begin
                    move_to_vm_register_test0(State0, t5, {x_reg, extra}, <<
                        "   0:	07e4a623          	sw	t5,108(s1)\n"
                        "   4:	a8f5                	j	0x100"
                    >>)
                end),
                %% Test: Native register to ptr
                ?_test(begin
                    move_to_vm_register_test0(State0, t3, {ptr, a3}, <<
                        "      0:   01c6a023            sw  t3,0(a3)\n"
                        "      4:   a8f5                    j   0x100"
                    >>)
                end),
                %% Test: Native register to y_reg
                ?_test(begin
                    move_to_vm_register_test0(State0, a1, {y_reg, 0}, <<
                        "   0:	00ba2023          	sw	a1,0(s4)\n"
                        "   4:	a8f5                	j	0x100"
                    >>)
                end),
                %% Test: Large immediate to x_reg (uses lui + addi in RISC-V)
                ?_test(begin
                    move_to_vm_register_test0(State0, 16#12345678, {x_reg, 0}, <<
                        "   0:	12345fb7          	lui	t6,0x12345\n"
                        "   4:	678f8f93          	addi	t6,t6,1656 # 0x12345678\n"
                        "   8:	03f4a623          	sw	t6,44(s1)\n"
                        "   c:	a8d5                	j	0x100"
                    >>)
                end),
                ?_test(begin
                    move_to_vm_register_test0(State0, 16#12345678, {x_reg, extra}, <<
                        "   0:	12345fb7          	lui	t6,0x12345\n"
                        "   4:	678f8f93          	addi	t6,t6,1656 # 0x12345678\n"
                        "   8:	07f4a623          	sw	t6,108(s1)\n"
                        "   c:	a8d5                	j	0x100"
                    >>)
                end),
                ?_test(begin
                    move_to_vm_register_test0(State0, 16#12345678, {y_reg, 2}, <<
                        "   0:	12345fb7          	lui	t6,0x12345\n"
                        "   4:	678f8f93          	addi	t6,t6,1656 # 0x12345678\n"
                        "   8:	01fa2423          	sw	t6,8(s4)\n"
                        "   c:	a8d5                	j	0x100"
                    >>)
                end),
                ?_test(begin
                    move_to_vm_register_test0(State0, 16#12345678, {y_reg, 20}, <<
                        "   0:	12345fb7          	lui	t6,0x12345\n"
                        "   4:	678f8f93          	addi	t6,t6,1656 # 0x12345678\n"
                        "   8:	05fa2823          	sw	t6,80(s4)\n"
                        "   c:	a8d5                	j	0x100"
                    >>)
                end),
                %% Test: Large immediate to ptr
                ?_test(begin
                    move_to_vm_register_test0(State0, 16#12345678, {ptr, a3}, <<
                        "      0:   12345fb7            lui t6,0x12345\n"
                        "      4:   678f8f93            addi    t6,t6,1656 # 0x12345678\n"
                        "      8:   01f6a023            sw  t6,0(a3)\n"
                        "      c:   a8d5                    j   0x100"
                    >>)
                end),
                %% Test: x_reg to y_reg (high index)
                ?_test(begin
                    move_to_vm_register_test0(State0, {x_reg, 15}, {y_reg, 31}, <<
                        "   0:	0684af83          	lw	t6,104(s1)\n"
                        "   4:	07fa2e23          	sw	t6,124(s4)\n"
                        "   8:	a8e5                	j	0x100"
                    >>)
                end),
                %% Test: y_reg to x_reg (high index)
                ?_test(begin
                    move_to_vm_register_test0(State0, {y_reg, 31}, {x_reg, 15}, <<
                        "   0:	07ca2f83          	lw	t6,124(s4)\n"
                        "   4:	07f4a423          	sw	t6,104(s1)\n"
                        "   8:	a8e5                	j	0x100"
                    >>)
                end),
                %% Test: Large y_reg index (32) that exceeds str immediate offset limit
                ?_test(begin
                    move_to_vm_register_test0(State0, 42, {y_reg, 32}, <<
                        "   0:	02a00f13          	li	t5,42\n"
                        "   4:	08000f93          	li	t6,128\n"
                        "   8:	9fd2                	add	t6,t6,s4\n"
                        "   a:	01efa023          	sw	t5,0(t6)\n"
                        "   e:	a8cd                	j	0x100"
                    >>)
                end),
                %% Test: Negative immediate to x_reg
                ?_test(begin
                    move_to_vm_register_test0(State0, -1, {x_reg, 0}, <<
                        "   0:	5ffd                	li	t6,-1\n"
                        "   2:	03f4a623          	sw	t6,44(s1)\n"
                        "   6:	a8ed                	j	0x100"
                    >>)
                end),
                ?_test(begin
                    move_to_vm_register_test0(State0, -100, {x_reg, 0}, <<
                        "   0:	f9c00f93          	li	t6,-100\n"
                        "   4:	03f4a623          	sw	t6,44(s1)\n"
                        "   8:	a8e5                	j	0x100"
                    >>)
                end),
                ?_test(begin
                    move_to_vm_register_test0(State0, -1000, {x_reg, 0}, <<
                        "   0:	c1800f93          	li	t6,-1000\n"
                        "   4:	03f4a623          	sw	t6,44(s1)\n"
                        "   8:	a8e5                	j	0x100"
                    >>)
                end)
            ]
        end}.

move_array_element_test0(State, Reg, Index, Dest, Dump) ->
    State1 = ?BACKEND:move_array_element(State, Reg, Index, Dest),
    Stream = ?BACKEND:stream(State1),
    ?assertStream(riscv32, Dump, Stream).

move_array_element_test_() ->
    {setup,
        fun() ->
            ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0))
        end,
        fun(State0) ->
            [
                %% move_array_element: reg[x] to x_reg
                ?_test(begin
                    move_array_element_test0(State0, a3, 2, {x_reg, 0}, <<
                        "   0:	0086af83          	lw	t6,8(a3)\n"
                        "   4:	03f4a623          	sw	t6,44(s1)"
                    >>)
                end),
                %% move_array_element: reg[x] to ptr
                ?_test(begin
                    move_array_element_test0(State0, a3, 3, {ptr, t4}, <<
                        "   0:  00c6af83            lw  t6,12(a3)\n"
                        "   4:  01fea023            sw  t6,0(t4)"
                    >>)
                end),
                %% move_array_element: reg[x] to y_reg
                ?_test(begin
                    move_array_element_test0(State0, a3, 1, {y_reg, 2}, <<
                        "   0:	0046af03          	lw	t5,4(a3)\n"
                        "   4:	01ea2423          	sw	t5,8(s4)"
                    >>)
                end),
                %% move_array_element: reg[x] to native reg (t4)
                ?_test(begin
                    move_array_element_test0(State0, a3, 1, t4, <<
                        "   0:  0046ae83            lw  t4,4(a3)"
                    >>)
                end),
                %% move_array_element: reg[x] to y_reg
                ?_test(begin
                    move_array_element_test0(State0, a3, 7, {y_reg, 31}, <<
                        "   0:	01c6af03          	lw	t5,28(a3)\n"
                        "   4:	07ea2e23          	sw	t5,124(s4)"
                    >>)
                end),
                %% move_array_element: reg[x] to x_reg
                ?_test(begin
                    move_array_element_test0(State0, a3, 7, {x_reg, 15}, <<
                        "   0:	01c6af83          	lw	t6,28(a3)\n"
                        "   4:	07f4a423          	sw	t6,104(s1)"
                    >>)
                end),
                %% move_array_element: reg_x[reg_y] to x_reg
                ?_test(begin
                    {State1, Reg} = ?BACKEND:get_array_element(State0, a3, 4),
                    move_array_element_test0(State1, a3, {free, Reg}, {x_reg, 2}, <<
                        "   0:	0106af83          	lw	t6,16(a3)\n"
                        "   4:	0f8a                	slli	t6,t6,0x2\n"
                        "   6:	01f68fb3          	add	t6,a3,t6\n"
                        "   a:	000faf83          	lw	t6,0(t6)\n"
                        "   e:	03f4aa23          	sw	t6,52(s1)"
                    >>)
                end),
                %% move_array_element: reg_x[reg_y] to pointer (large x reg)
                ?_test(begin
                    {State1, Reg} = ?BACKEND:get_array_element(State0, a3, 4),
                    move_array_element_test0(State1, a3, {free, Reg}, {ptr, t4}, <<
                        "   0:  0106af83            lw  t6,16(a3)\n"
                        "   4:  0f8a                    slli    t6,t6,0x2\n"
                        "   6:  01f68fb3            add t6,a3,t6\n"
                        "   a:  000faf83            lw  t6,0(t6)\n"
                        "   e:  01fea023            sw  t6,0(t4)"
                    >>)
                end),
                %% move_array_element: reg_x[reg_y] to y_reg
                ?_test(begin
                    {State1, Reg} = ?BACKEND:get_array_element(State0, a3, 4),
                    move_array_element_test0(State1, a3, {free, Reg}, {y_reg, 31}, <<
                        "   0:	0106af83          	lw	t6,16(a3)\n"
                        "   4:	0f8a                	slli	t6,t6,0x2\n"
                        "   6:	01f68fb3          	add	t6,a3,t6\n"
                        "   a:	000faf83          	lw	t6,0(t6)\n"
                        "   e:	07fa2e23          	sw	t6,124(s4)"
                    >>)
                end),
                %% move_array_element with integer index and x_reg destination
                ?_test(begin
                    {State1, BaseReg} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
                    move_array_element_test0(State1, BaseReg, 2, {x_reg, 5}, <<
                        "   0:	02c4af83          	lw	t6,44(s1)\n"
                        "   4:	008faf03          	lw	t5,8(t6)\n"
                        "   8:	05e4a023          	sw	t5,64(s1)"
                    >>)
                end)
            ]
        end}.

get_array_element_test_() ->
    {setup,
        fun() ->
            ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0))
        end,
        fun(State0) ->
            [
                %% get_array_element: reg[x] to new native reg
                ?_test(begin
                    {State1, Reg} = ?BACKEND:get_array_element(State0, t3, 4),
                    Stream = ?BACKEND:stream(State1),
                    Dump = <<
                        "   0:  010e2f83            lw  t6,16(t3)"
                    >>,
                    ?assertStream(riscv32, Dump, Stream),
                    ?assertEqual(t6, Reg)
                end)
            ]
        end}.

move_to_array_element_test_() ->
    {setup,
        fun() ->
            ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0))
        end,
        fun(State0) ->
            [
                %% move_to_array_element/4: x_reg to reg[x]
                ?_test(begin
                    State1 = ?BACKEND:move_to_array_element(State0, {x_reg, 0}, a3, 2),
                    Stream = ?BACKEND:stream(State1),
                    Dump = <<
                        "   0:	02c4af83          	lw	t6,44(s1)\n"
                        "   4:	01f6a423          	sw	t6,8(a3)"
                    >>,
                    ?assertStream(riscv32, Dump, Stream)
                end),
                %% move_to_array_element/4: x_reg to reg[reg]
                ?_test(begin
                    State1 = ?BACKEND:move_to_array_element(State0, {x_reg, 0}, a3, t3),
                    Stream = ?BACKEND:stream(State1),
                    Dump = <<
                        "   0:	02c4af83          	lw	t6,44(s1)\n"
                        "   4:	8f72                	mv	t5,t3\n"
                        "   6:	0f0a                	slli	t5,t5,0x2\n"
                        "   8:	01e68f33          	add	t5,a3,t5\n"
                        "   c:	01ff2023          	sw	t6,0(t5)"
                    >>,
                    ?assertStream(riscv32, Dump, Stream)
                end),
                %% move_to_array_element/4: ptr to reg[reg]
                ?_test(begin
                    State1 = ?BACKEND:move_to_array_element(State0, {ptr, t6}, a3, t3),
                    Stream = ?BACKEND:stream(State1),
                    Dump = <<
                        "   0:  000faf83            lw  t6,0(t6)\n"
                        "   4:  8f72                    mv  t5,t3\n"
                        "   6:  0f0a                    slli    t5,t5,0x2\n"
                        "   8:  01e68f33            add t5,a3,t5\n"
                        "   c:  01ff2023            sw  t6,0(t5)"
                    >>,
                    ?assertStream(riscv32, Dump, Stream)
                end),
                %% move_to_array_element/4: y_reg to reg[reg]
                ?_test(begin
                    State1 = ?BACKEND:move_to_array_element(State0, {y_reg, 2}, a3, t3),
                    Stream = ?BACKEND:stream(State1),
                    Dump = <<
                        "   0:	008a2f83          	lw	t6,8(s4)\n"
                        "   4:	8f72                	mv	t5,t3\n"
                        "   6:	0f0a                	slli	t5,t5,0x2\n"
                        "   8:	01e68f33          	add	t5,a3,t5\n"
                        "   c:	01ff2023          	sw	t6,0(t5)"
                    >>,
                    ?assertStream(riscv32, Dump, Stream)
                end),
                %% move_to_array_element/5: x_reg to reg[x+offset]
                ?_test(begin
                    State1 = ?BACKEND:move_to_array_element(State0, {x_reg, 0}, a3, 2, 1),
                    Stream = ?BACKEND:stream(State1),
                    Dump = <<
                        "   0:	02c4af83          	lw	t6,44(s1)\n"
                        "   4:	01f6a423          	sw	t6,8(a3)"
                    >>,
                    ?assertStream(riscv32, Dump, Stream)
                end),
                %% move_to_array_element/5: x_reg to reg[x+offset]
                ?_test(begin
                    %% a3 = bit 3 = 8, t3 = bit 11 = 2048
                    %% AVAILABLE_REGS_MASK = 16#7F00, remove t3 => 16#7700
                    Regs0 = element(9, State0),
                    State2 = setelement(
                        9, State0, jit_regs:set_masks(Regs0, 16#7700, 8 bor 2048)
                    ),
                    [t3, a3] = ?BACKEND:used_regs(State2),
                    State3 = ?BACKEND:move_to_array_element(State2, {x_reg, 0}, a3, t3, 1),
                    Stream = ?BACKEND:stream(State3),
                    Dump = <<
                        "   0:	02c4af83          	lw	t6,44(s1)\n"
                        "   4:	001e0f13          	addi	t5,t3,1\n"
                        "   8:	0f0a                	slli	t5,t5,0x2\n"
                        "   a:	01e68f33          	add	t5,a3,t5\n"
                        "   e:	01ff2023          	sw	t6,0(t5)"
                    >>,
                    ?assertStream(riscv32, Dump, Stream)
                end),
                %% move_to_array_element/5: imm to reg[x+offset]
                ?_test(begin
                    %% a3 = bit 3 = 8, t3 = bit 11 = 2048
                    %% AVAILABLE_REGS_MASK = 16#7F00, remove t3 => 16#7700
                    Regs0 = element(9, State0),
                    State2 = setelement(
                        9, State0, jit_regs:set_masks(Regs0, 16#7700, 8 bor 2048)
                    ),
                    [t3, a3] = ?BACKEND:used_regs(State2),
                    State3 = ?BACKEND:move_to_array_element(State2, 42, a3, t3, 1),
                    Stream = ?BACKEND:stream(State3),
                    Dump = <<
                        "      0:   02a00f93            li  t6,42\n"
                        "      4:   001e0f13            addi    t5,t3,1\n"
                        "      8:   0f0a                    slli    t5,t5,0x2\n"
                        "      a:   01e68f33            add t5,a3,t5\n"
                        "      e:   01ff2023            sw  t6,0(t5)"
                    >>,
                    ?assertStream(riscv32, Dump, Stream)
                end)
            ]
        end}.

move_to_native_register_test_() ->
    {setup,
        fun() ->
            ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0))
        end,
        fun(State0) ->
            [
                %% move_to_native_register/2: imm
                ?_test(begin
                    {State1, Reg} = ?BACKEND:move_to_native_register(State0, 42),
                    Stream = ?BACKEND:stream(State1),
                    ?assertEqual(t6, Reg),
                    Dump = <<
                        "   0:  02a00f93            li  t6,42"
                    >>,
                    ?assertStream(riscv32, Dump, Stream)
                end),
                %% move_to_native_register/2: negative value
                ?_test(begin
                    {State1, Reg} = ?BACKEND:move_to_native_register(State0, -42),
                    Stream = ?BACKEND:stream(State1),
                    ?assertEqual(t6, Reg),
                    Dump = <<
                        "   0:  fd600f93            li  t6,-42"
                    >>,
                    ?assertStream(riscv32, Dump, Stream)
                end),
                %% move_to_native_register/2: -255 (boundary case)
                ?_test(begin
                    {State1, Reg} = ?BACKEND:move_to_native_register(State0, -255),
                    Stream = ?BACKEND:stream(State1),
                    ?assertEqual(t6, Reg),
                    Dump = <<
                        "   0:  f0100f93            li  t6,-255"
                    >>,
                    ?assertStream(riscv32, Dump, Stream)
                end),
                %% move_to_native_register/2: -256 (boundary case, fits in immediate for RISC-V)
                ?_test(begin
                    {State1, Reg} = ?BACKEND:move_to_native_register(State0, -256),
                    State2 = ?BACKEND:jump_to_offset(State1, 16#100),
                    Stream = ?BACKEND:stream(State2),
                    ?assertEqual(t6, Reg),
                    Dump = <<
                        "   0:  f0000f93            li  t6,-256\n"
                        "   4:  a8f5                    j   0x100"
                    >>,
                    ?assertStream(riscv32, Dump, Stream)
                end),
                %% move_to_native_register/2: {ptr, reg}
                ?_test(begin
                    {State1, Reg} = ?BACKEND:move_to_native_register(State0, {ptr, t5}),
                    Stream = ?BACKEND:stream(State1),
                    ?assertEqual(t5, Reg),
                    Dump = <<
                        "   0:  000f2f03            lw  t5,0(t5)"
                    >>,
                    ?assertStream(riscv32, Dump, Stream)
                end),
                %% move_to_native_register/2: {x_reg, N}
                ?_test(begin
                    {State1, Reg} = ?BACKEND:move_to_native_register(State0, {x_reg, 5}),
                    Stream = ?BACKEND:stream(State1),
                    ?assertEqual(t6, Reg),
                    Dump = <<
                        "   0:	0404af83          	lw	t6,64(s1)"
                    >>,
                    ?assertStream(riscv32, Dump, Stream)
                end),
                %% move_to_native_register/2: {y_reg, N}
                ?_test(begin
                    {State1, Reg} = ?BACKEND:move_to_native_register(State0, {y_reg, 3}),
                    Stream = ?BACKEND:stream(State1),
                    ?assertEqual(t6, Reg),
                    Dump = <<
                        "   0:	00ca2f83          	lw	t6,12(s4)"
                    >>,
                    ?assertStream(riscv32, Dump, Stream)
                end),
                %% move_to_native_register/3: imm to reg
                ?_test(begin
                    State1 = ?BACKEND:move_to_native_register(State0, 42, t5),
                    Stream = ?BACKEND:stream(State1),
                    Dump = <<
                        "   0:  02a00f13            li  t5,42"
                    >>,
                    ?assertStream(riscv32, Dump, Stream)
                end),
                %% move_to_native_register/3: reg to reg
                ?_test(begin
                    State1 = ?BACKEND:move_to_native_register(State0, t6, t4),
                    Stream = ?BACKEND:stream(State1),
                    Dump = <<
                        "   0:  8efe                    mv  t4,t6"
                    >>,
                    ?assertStream(riscv32, Dump, Stream)
                end),
                %% move_to_native_register/3: {ptr, reg} to reg
                ?_test(begin
                    State1 = ?BACKEND:move_to_native_register(State0, {ptr, t6}, t3),
                    Stream = ?BACKEND:stream(State1),
                    Dump = <<
                        "   0:  000fae03            lw  t3,0(t6)"
                    >>,
                    ?assertStream(riscv32, Dump, Stream)
                end),
                %% move_to_native_register/3: {x_reg, x} to reg[reg]
                ?_test(begin
                    State1 = ?BACKEND:move_to_native_register(State0, {x_reg, 2}, a3),
                    Stream = ?BACKEND:stream(State1),
                    Dump = <<
                        "   0:	58d4                	lw	a3,52(s1)"
                    >>,
                    ?assertStream(riscv32, Dump, Stream)
                end),
                %% move_to_native_register/3: {y_reg, y} to reg[reg]
                ?_test(begin
                    State1 = ?BACKEND:move_to_native_register(State0, {y_reg, 2}, a1),
                    Stream = ?BACKEND:stream(State1),
                    Dump = <<
                        "   0:	008a2583          	lw	a1,8(s4)"
                    >>,
                    ?assertStream(riscv32, Dump, Stream)
                end),
                %% Test: ptr with offset to fp_reg (term_to_float)
                ?_test(begin
                    {State1, RegA} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
                    State2 = ?BACKEND:move_to_vm_register(
                        State1, {free, {ptr, RegA, 1}}, {fp_reg, 3}
                    ),
                    Stream = ?BACKEND:stream(State2),
                    Dump = <<
                        "   0:	02c4af83          	lw	t6,44(s1)\n"
                        "   4:	00c92f03          	lw	t5,12(s2)\n"
                        "   8:	004fae83          	lw	t4,4(t6)\n"
                        "   c:	01df2c23          	sw	t4,24(t5)\n"
                        "  10:	008fae83          	lw	t4,8(t6)\n"
                        "  14:	01df2e23          	sw	t4,28(t5)"
                    >>,
                    ?assertStream(riscv32, Dump, Stream)
                end)
            ]
        end}.

add_test0(State0, Reg, Imm, Dump) ->
    State1 = ?BACKEND:add(State0, Reg, Imm),
    % Force emission of literal pool
    State2 = ?BACKEND:jump_to_offset(State1, 16#100),
    Stream = ?BACKEND:stream(State2),
    ?assertStream(riscv32, Dump, Stream).

add_test_() ->
    {setup,
        fun() ->
            ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0))
        end,
        fun(State0) ->
            [
                ?_test(begin
                    add_test0(State0, a2, 2, <<
                        "   0:  0609                    addi    a2,a2,2\n"
                        "   2:  a8fd                    j   0x100"
                    >>)
                end),
                ?_test(begin
                    add_test0(State0, a2, 256, <<
                        "   0:  10000f93            li  t6,256\n"
                        "   4:  967e                    add a2,a2,t6\n"
                        "   6:  a8ed                    j   0x100"
                    >>)
                end),
                ?_test(begin
                    add_test0(State0, a2, a3, <<
                        "   0:  9636                    add a2,a2,a3\n"
                        "   2:  a8fd                    j   0x100"
                    >>)
                end)
            ]
        end}.

sub_test0(State0, Reg, Imm, Dump) ->
    State1 = ?BACKEND:sub(State0, Reg, Imm),
    % Force emission of literal pool
    State2 = ?BACKEND:jump_to_offset(State1, 16#100),
    Stream = ?BACKEND:stream(State2),
    ?assertStream(riscv32, Dump, Stream).

sub_test_() ->
    {setup,
        fun() ->
            ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0))
        end,
        fun(State0) ->
            [
                ?_test(begin
                    sub_test0(State0, a2, 2, <<
                        "   0:  1679                    addi    a2,a2,-2\n"
                        "   2:  a8fd                    j   0x100"
                    >>)
                end),
                ?_test(begin
                    sub_test0(State0, a2, 256, <<
                        "      0:   10000f93            li  t6,256\n"
                        "      4:   41f60633            sub a2,a2,t6\n"
                        "      8:   a8e5                    j   0x100"
                    >>)
                end),
                ?_test(begin
                    sub_test0(State0, a2, a3, <<
                        "      0:   8e15                    sub a2,a2,a3\n"
                        "      2:   a8fd                    j   0x100"
                    >>)
                end)
            ]
        end}.

mul_test0(State0, Reg, Imm, Dump) ->
    State1 = ?BACKEND:mul(State0, Reg, Imm),
    Stream = ?BACKEND:stream(State1),
    ?assertStream(riscv32, Dump, Stream).

mul_test_() ->
    {setup,
        fun() ->
            ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0))
        end,
        fun(State0) ->
            [
                ?_test(begin
                    mul_test0(State0, a2, 2, <<
                        "      0:   0606                    slli    a2,a2,0x1"
                    >>)
                end),
                ?_test(begin
                    mul_test0(State0, a2, 3, <<
                        "      0:   00161f93            slli    t6,a2,0x1\n"
                        "      4:   00cf8633            add a2,t6,a2"
                    >>)
                end),
                ?_test(begin
                    mul_test0(State0, a2, 4, <<
                        "      0:   060a                    slli    a2,a2,0x2"
                    >>)
                end),
                ?_test(begin
                    mul_test0(State0, a2, 5, <<
                        "      0:   00261f93            slli    t6,a2,0x2\n"
                        "      4:   00cf8633            add a2,t6,a2"
                    >>)
                end),
                ?_test(begin
                    mul_test0(State0, a2, 6, <<
                        "      0:   00161f93            slli    t6,a2,0x1\n"
                        "      4:   00cf8633            add a2,t6,a2\n"
                        "      8:   0606                    slli    a2,a2,0x1"
                    >>)
                end),
                ?_test(begin
                    mul_test0(State0, a2, 7, <<
                        "      0:   00361f93            slli    t6,a2,0x3\n"
                        "      4:   40cf8633            sub a2,t6,a2"
                    >>)
                end),
                ?_test(begin
                    mul_test0(State0, a2, 8, <<
                        "      0:   060e                    slli    a2,a2,0x3"
                    >>)
                end),
                ?_test(begin
                    mul_test0(State0, a2, 9, <<
                        "      0:   00361f93            slli    t6,a2,0x3\n"
                        "      4:   00cf8633            add a2,t6,a2"
                    >>)
                end),
                ?_test(begin
                    mul_test0(State0, a2, 10, <<
                        "      0:   00261f93            slli    t6,a2,0x2\n"
                        "      4:   00cf8633            add a2,t6,a2\n"
                        "      8:   0606                    slli    a2,a2,0x1"
                    >>)
                end),
                ?_test(begin
                    mul_test0(State0, a2, 11, <<
                        "      0:   4fad                    li  t6,11\n"
                        "      2:   03f60633            mul a2,a2,t6"
                    >>)
                end)
            ]
        end}.

%% Test set_args1 with y_reg pattern
set_args1_y_reg_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),

    % Call primitive with y_reg argument to trigger {y_reg, X} pattern in set_args1
    % This mirrors: {MSt2, Value} = MMod:call_primitive(MSt1, ?PRIM_BITSTRING_GET_UTF8, [{free, Src}])
    % but with {y_reg, 5} instead of {free, Src}
    {State1, _ResultReg} = ?BACKEND:call_primitive(State0, ?PRIM_BITSTRING_GET_UTF8, [
        {y_reg, 5}
    ]),

    Stream = ?BACKEND:stream(State1),
    % Expected disassembly for loading from y_reg and calling primitive
    Dump = <<
        "   0:	04300f93          	li	t6,67\n"
        "   4:	0f8a                	slli	t6,t6,0x2\n"
        "   6:	9fce                	add	t6,t6,s3\n"
        "   8:	000faf83          	lw	t6,0(t6)\n"
        "   c:	1141                	addi	sp,sp,-16\n"
        "   e:	c006                	sw	ra,0(sp)\n"
        "  10:	014a2503          	lw	a0,20(s4)\n"
        "  14:	9f82                	jalr	t6\n"
        "  16:	8faa                	mv	t6,a0\n"
        "  18:	4082                	lw	ra,0(sp)\n"
        "  1a:	0141                	addi	sp,sp,16"
    >>,
    ?assertStream(riscv32, Dump, Stream).

%% Test large Y register read (Y=123, offset=492, exceeds immediate limit)
large_y_reg_read_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    % Move from a large Y register (123 * 4 = 492 bytes, exceeds immediate limit)
    {State1, Reg} = ?BACKEND:move_to_native_register(State0, {y_reg, 123}),
    Stream = ?BACKEND:stream(State1),
    % Expected: uses helper with temp register for large offset
    Dump = <<
        "   0:	1ec00f93          	li	t6,492\n"
        "   4:	9fd2                	add	t6,t6,s4\n"
        "   6:	000faf83          	lw	t6,0(t6)"
    >>,
    ?assertStream(riscv32, Dump, Stream),
    ?assertEqual(t6, Reg).

%% Test large Y register write with immediate value
large_y_reg_write_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    % Move immediate to a large Y register (123 * 4 = 492 bytes)
    State1 = ?BACKEND:move_to_vm_register(State0, 42, {y_reg, 123}),
    Stream = ?BACKEND:stream(State1),
    % Expected: uses helper with temp registers for large offset
    Dump = <<
        "   0:	02a00f13          	li	t5,42\n"
        "   4:	1ec00f93          	li	t6,492\n"
        "   8:	9fd2                	add	t6,t6,s4\n"
        "   a:	01efa023          	sw	t5,0(t6)"
    >>,
    ?assertStream(riscv32, Dump, Stream).

%% Test large Y register read with limited registers (uses IP_REG fallback)
large_y_reg_read_register_exhaustion_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    % Allocate most available registers to simulate near-exhaustion (leave 1 for the y_reg helper)
    {State1, _} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
    {State2, _} = ?BACKEND:move_to_native_register(State1, {x_reg, 1}),
    {State3, _} = ?BACKEND:move_to_native_register(State2, {x_reg, 2}),
    {State4, _} = ?BACKEND:move_to_native_register(State3, {x_reg, 3}),
    {State5, _} = ?BACKEND:move_to_native_register(State4, {x_reg, 4}),
    % Leave one register available so the y_reg helper can work, but it will need IP_REG fallback
    {StateFinal, ResultReg} = ?BACKEND:move_to_native_register(State5, {y_reg, 35}),
    Stream = ?BACKEND:stream(StateFinal),
    % Expected: uses t0+t1 fallback sequence when temps are exhausted
    Dump = <<
        "   0:	02c4af83          	lw	t6,44(s1)\n"
        "   4:	0304af03          	lw	t5,48(s1)\n"
        "   8:	0344ae83          	lw	t4,52(s1)\n"
        "   c:	0384ae03          	lw	t3,56(s1)\n"
        "  10:	03c4a383          	lw	t2,60(s1)\n"
        "  14:	08c00313          	li	t1,140\n"
        "  18:	9352                	add	t1,t1,s4\n"
        "  1a:	00032303          	lw	t1,0(t1)"
    >>,
    ?assertStream(riscv32, Dump, Stream),
    ?assertEqual(t1, ResultReg).

%% Test large Y register write with register exhaustion (uses t1/t0 fallback)
large_y_reg_write_register_exhaustion_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    % Get a source register first
    {State1, SrcReg} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
    % Allocate most remaining registers to simulate exhaustion
    {State2, t5} = ?BACKEND:move_to_native_register(State1, {x_reg, 1}),
    {State3, t4} = ?BACKEND:move_to_native_register(State2, {x_reg, 2}),
    {State4, t3} = ?BACKEND:move_to_native_register(State3, {x_reg, 3}),
    {State5, t2} = ?BACKEND:move_to_native_register(State4, {x_reg, 4}),
    % Try to write to large Y register when only one temp register is available
    StateFinal = ?BACKEND:move_to_vm_register(State5, SrcReg, {y_reg, 50}),
    Stream = ?BACKEND:stream(StateFinal),
    % Expected: uses t1/t0 fallback sequence
    Dump = <<
        "   0:	02c4af83          	lw	t6,44(s1)\n"
        "   4:	0304af03          	lw	t5,48(s1)\n"
        "   8:	0344ae83          	lw	t4,52(s1)\n"
        "   c:	0384ae03          	lw	t3,56(s1)\n"
        "  10:	03c4a383          	lw	t2,60(s1)\n"
        "  14:	0c800313          	li	t1,200\n"
        "  18:	9352                	add	t1,t1,s4\n"
        "  1a:	01f32023          	sw	t6,0(t1)"
    >>,
    ?assertStream(riscv32, Dump, Stream).

%% Test boundary case: Y=31 (124 bytes, exactly at limit, should use direct addressing)
y_reg_boundary_direct_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    {State1, Reg} = ?BACKEND:move_to_native_register(State0, {y_reg, 31}),
    Stream = ?BACKEND:stream(State1),
    % Expected: uses direct addressing since 31 * 4 = 124 < 2048
    Dump = <<
        "   0:	07ca2f83          	lw	t6,124(s4)"
    >>,
    ?assertStream(riscv32, Dump, Stream),
    ?assertEqual(t6, Reg).

%% Test debugger function
debugger_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    State1 = ?BACKEND:debugger(State0),
    Stream = ?BACKEND:stream(State1),
    Dump = <<
        "      0:   9002                    ebreak"
    >>,
    ?assertStream(riscv32, Dump, Stream).

and_register_exhaustion_negative_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    % Allocate all available registers to simulate register exhaustion
    {State1, t6} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
    {State2, t5} = ?BACKEND:move_to_native_register(State1, {x_reg, 1}),
    {State3, t4} = ?BACKEND:move_to_native_register(State2, {x_reg, 2}),
    {State4, t3} = ?BACKEND:move_to_native_register(State3, {x_reg, 3}),
    {State5, t2} = ?BACKEND:move_to_native_register(State4, {x_reg, 4}),
    {StateNoRegs, t1} = ?BACKEND:move_to_native_register(State5, {x_reg, 5}),
    % Test negative immediate (-4) which now uses ANDI directly (no temp needed)
    {StateResult, t6} = ?BACKEND:and_(StateNoRegs, {free, t6}, -4),
    Stream = ?BACKEND:stream(StateResult),
    ExpectedDump = <<
        "   0:	02c4af83          	lw	t6,44(s1)\n"
        "   4:	0304af03          	lw	t5,48(s1)\n"
        "   8:	0344ae83          	lw	t4,52(s1)\n"
        "   c:	0384ae03          	lw	t3,56(s1)\n"
        "  10:	03c4a383          	lw	t2,60(s1)\n"
        "  14:	0404a303          	lw	t1,64(s1)\n"
        "  18:	ffcfff93          	andi	t6,t6,-4"
    >>,
    ?assertStream(riscv32, ExpectedDump, Stream).

and_register_exhaustion_positive_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    % Allocate all available registers to simulate register exhaustion
    {State1, t6} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
    {State2, t5} = ?BACKEND:move_to_native_register(State1, {x_reg, 1}),
    {State3, t4} = ?BACKEND:move_to_native_register(State2, {x_reg, 2}),
    {State4, t3} = ?BACKEND:move_to_native_register(State3, {x_reg, 3}),
    {State5, t2} = ?BACKEND:move_to_native_register(State4, {x_reg, 4}),
    {StateNoRegs, t1} = ?BACKEND:move_to_native_register(State5, {x_reg, 5}),
    % Test positive immediate (0x3F) which now uses ANDI directly (no temp needed)
    {StateResult, t6} = ?BACKEND:and_(StateNoRegs, {free, t6}, 16#3F),
    Stream = ?BACKEND:stream(StateResult),
    ExpectedDump = <<
        "   0:	02c4af83          	lw	t6,44(s1)\n"
        "   4:	0304af03          	lw	t5,48(s1)\n"
        "   8:	0344ae83          	lw	t4,52(s1)\n"
        "   c:	0384ae03          	lw	t3,56(s1)\n"
        "  10:	03c4a383          	lw	t2,60(s1)\n"
        "  14:	0404a303          	lw	t1,64(s1)\n"
        "  18:	03ffff93          	andi	t6,t6,63"
    >>,
    ?assertStream(riscv32, ExpectedDump, Stream).

jump_table_large_labels_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    State1 = ?BACKEND:jump_table(State0, 512),
    Stream = ?BACKEND:stream(State1),
    % RISC-V: Each jump table entry is 8 bytes (AUIPC + JALR)
    ?assertEqual((512 + 1) * 8, byte_size(Stream)).

alloc_boxed_integer_fragment_small_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    {State1, ResultReg} = ?BACKEND:call_primitive(State0, ?PRIM_ALLOC_BOXED_INTEGER_FRAGMENT, [
        ctx, {avm_int64_t, 42}
    ]),
    ?assertEqual(t6, ResultReg),
    Stream = ?BACKEND:stream(State1),
    Dump =
        <<
            "   0:	03c9af83          	lw	t6,60(s3)\n"
            "   4:	1141                	addi	sp,sp,-16\n"
            "   6:	c006                	sw	ra,0(sp)\n"
            "   8:	02a00513          	li	a0,42\n"
            "   c:	4581                	li	a1,0\n"
            "   e:	0344a423          	sw	s4,40(s1)\n"
            "  12:	9f82                	jalr	t6\n"
            "  14:	8faa                	mv	t6,a0\n"
            "  16:	4082                	lw	ra,0(sp)\n"
            "  18:	0141                	addi	sp,sp,16\n"
            "  1a:	0284aa03          	lw	s4,40(s1)"
        >>,
    ?assertStream(riscv32, Dump, Stream).

alloc_boxed_integer_fragment_large_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    {State1, ResultReg} = ?BACKEND:call_primitive(State0, ?PRIM_ALLOC_BOXED_INTEGER_FRAGMENT, [
        ctx, {avm_int64_t, 16#123456789ABCDEF0}
    ]),
    % Add a call primitive last to emit literal pool
    State2 = ?BACKEND:call_primitive_last(State1, ?PRIM_RAISE_ERROR_TUPLE, [
        ctx, jit_state, offset, ?BADMATCH_ATOM, {free, ResultReg}
    ]),
    ?assertEqual(t6, ResultReg),
    Stream = ?BACKEND:stream(State2),
    Dump =
        <<
            "   0:	03c9af83          	lw	t6,60(s3)\n"
            "   4:	1141                	addi	sp,sp,-16\n"
            "   6:	c006                	sw	ra,0(sp)\n"
            "   8:	9abce537          	lui	a0,0x9abce\n"
            "   c:	ef050513          	addi	a0,a0,-272 # 0x9abcdef0\n"
            "  10:	123455b7          	lui	a1,0x12345\n"
            "  14:	67858593          	addi	a1,a1,1656 # 0x12345678\n"
            "  18:	0344a423          	sw	s4,40(s1)\n"
            "  1c:	9f82                	jalr	t6\n"
            "  1e:	8faa                	mv	t6,a0\n"
            "  20:	4082                	lw	ra,0(sp)\n"
            "  22:	0141                	addi	sp,sp,16\n"
            "  24:	0284aa03          	lw	s4,40(s1)\n"
            "  28:	04c9af03          	lw	t5,76(s3)\n"
            "  2c:	02c00513          	li	a0,44\n"
            "  30:	28b00593          	li	a1,651\n"
            "  34:	867e                	mv	a2,t6\n"
            "  36:	0344a423          	sw	s4,40(s1)\n"
            "  3a:	8f02                	jr	t5"
        >>,
    ?assertStream(riscv32, Dump, Stream).

%% Test for stack alignment issue in call_func_ptr
%% RISC-V maintains 16-byte stack alignment (RISC-V calling convention)
call_func_ptr_stack_alignment_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    {State1, t6} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
    {State2, t5} = ?BACKEND:move_to_native_register(State1, {x_reg, 1}),
    {State3, t4} = ?BACKEND:move_to_native_register(State2, {x_reg, 2}),
    {State4, t3} = ?BACKEND:move_to_native_register(State3, {x_reg, 3}),
    {State5, _ResultReg} = ?BACKEND:call_func_ptr(State4, {free, t3}, [42]),
    Stream = ?BACKEND:stream(State5),
    Dump =
        <<
            "   0:	02c4af83          	lw	t6,44(s1)\n"
            "   4:	0304af03          	lw	t5,48(s1)\n"
            "   8:	0344ae83          	lw	t4,52(s1)\n"
            "   c:	0384ae03          	lw	t3,56(s1)\n"
            "  10:	1141                	addi	sp,sp,-16\n"
            "  12:	c006                	sw	ra,0(sp)\n"
            "  14:	c27e                	sw	t6,4(sp)\n"
            "  16:	c47a                	sw	t5,8(sp)\n"
            "  18:	c676                	sw	t4,12(sp)\n"
            "  1a:	02a00513          	li	a0,42\n"
            "  1e:	0344a423          	sw	s4,40(s1)\n"
            "  22:	9e02                	jalr	t3\n"
            "  24:	8e2a                	mv	t3,a0\n"
            "  26:	4082                	lw	ra,0(sp)\n"
            "  28:	4f92                	lw	t6,4(sp)\n"
            "  2a:	4f22                	lw	t5,8(sp)\n"
            "  2c:	4eb2                	lw	t4,12(sp)\n"
            "  2e:	0141                	addi	sp,sp,16\n"
            "  30:	0284aa03          	lw	s4,40(s1)"
        >>,
    ?assertStream(riscv32, Dump, Stream).

%% Test for register exhaustion issue in call_func_ptr with 5+ arguments
%% When all registers are used and we call a function with 5+ args,
%% set_args needs temporary registers but none are available
call_func_ptr_register_exhaustion_test_() ->
    {setup,
        fun() ->
            State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),

            % Allocate all available registers to simulate register pressure
            {State1, t6} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
            {State2, t5} = ?BACKEND:move_to_native_register(State1, {x_reg, 1}),
            {State3, t4} = ?BACKEND:move_to_native_register(State2, {x_reg, 2}),
            {State4, t3} = ?BACKEND:move_to_native_register(State3, {x_reg, 3}),
            {State5, t2} = ?BACKEND:move_to_native_register(State4, {x_reg, 4}),
            {State6, t1} = ?BACKEND:move_to_native_register(State5, {x_reg, 5}),
            State6
        end,
        fun(State6) ->
            [
                ?_test(begin
                    {State7, _ResultReg} = ?BACKEND:call_func_ptr(
                        State6,
                        {free, t5},
                        [ctx, jit_state, {free, t2}, 3, 1]
                    ),
                    Stream = ?BACKEND:stream(State7),
                    Dump =
                        <<
                            "   0:	02c4af83          	lw	t6,44(s1)\n"
                            "   4:	0304af03          	lw	t5,48(s1)\n"
                            "   8:	0344ae83          	lw	t4,52(s1)\n"
                            "   c:	0384ae03          	lw	t3,56(s1)\n"
                            "  10:	03c4a383          	lw	t2,60(s1)\n"
                            "  14:	0404a303          	lw	t1,64(s1)\n"
                            "  18:	1101                	addi	sp,sp,-32\n"
                            "  1a:	c006                	sw	ra,0(sp)\n"
                            "  1c:	c27e                	sw	t6,4(sp)\n"
                            "  1e:	c476                	sw	t4,8(sp)\n"
                            "  20:	c672                	sw	t3,12(sp)\n"
                            "  22:	c81a                	sw	t1,16(sp)\n"
                            "  24:	8526                	mv	a0,s1\n"
                            "  26:	85ca                	mv	a1,s2\n"
                            "  28:	861e                	mv	a2,t2\n"
                            "  2a:	468d                	li	a3,3\n"
                            "  2c:	4705                	li	a4,1\n"
                            "  2e:	0344a423          	sw	s4,40(s1)\n"
                            "  32:	9f02                	jalr	t5\n"
                            "  34:	8f2a                	mv	t5,a0\n"
                            "  36:	4082                	lw	ra,0(sp)\n"
                            "  38:	4f92                	lw	t6,4(sp)\n"
                            "  3a:	4ea2                	lw	t4,8(sp)\n"
                            "  3c:	4e32                	lw	t3,12(sp)\n"
                            "  3e:	4342                	lw	t1,16(sp)\n"
                            "  40:	02010113          	addi	sp,sp,32\n"
                            "  44:	0284aa03          	lw	s4,40(s1)"
                        >>,
                    ?assertStream(riscv32, Dump, Stream)
                end),
                ?_test(begin
                    {State7, _ResultReg} = ?BACKEND:call_func_ptr(
                        State6,
                        {free, t5},
                        [ctx, jit_state, {free, t2}, 1, t1]
                    ),
                    Stream = ?BACKEND:stream(State7),
                    Dump =
                        <<
                            "   0:	02c4af83          	lw	t6,44(s1)\n"
                            "   4:	0304af03          	lw	t5,48(s1)\n"
                            "   8:	0344ae83          	lw	t4,52(s1)\n"
                            "   c:	0384ae03          	lw	t3,56(s1)\n"
                            "  10:	03c4a383          	lw	t2,60(s1)\n"
                            "  14:	0404a303          	lw	t1,64(s1)\n"
                            "  18:	1101                	addi	sp,sp,-32\n"
                            "  1a:	c006                	sw	ra,0(sp)\n"
                            "  1c:	c27e                	sw	t6,4(sp)\n"
                            "  1e:	c476                	sw	t4,8(sp)\n"
                            "  20:	c672                	sw	t3,12(sp)\n"
                            "  22:	c81a                	sw	t1,16(sp)\n"
                            "  24:	8526                	mv	a0,s1\n"
                            "  26:	85ca                	mv	a1,s2\n"
                            "  28:	861e                	mv	a2,t2\n"
                            "  2a:	4685                	li	a3,1\n"
                            "  2c:	871a                	mv	a4,t1\n"
                            "  2e:	0344a423          	sw	s4,40(s1)\n"
                            "  32:	9f02                	jalr	t5\n"
                            "  34:	8f2a                	mv	t5,a0\n"
                            "  36:	4082                	lw	ra,0(sp)\n"
                            "  38:	4f92                	lw	t6,4(sp)\n"
                            "  3a:	4ea2                	lw	t4,8(sp)\n"
                            "  3c:	4e32                	lw	t3,12(sp)\n"
                            "  3e:	4342                	lw	t1,16(sp)\n"
                            "  40:	02010113          	addi	sp,sp,32\n"
                            "  44:	0284aa03          	lw	s4,40(s1)"
                        >>,
                    ?assertStream(riscv32, Dump, Stream)
                end),
                ?_test(begin
                    {State7, ResultReg} = ?BACKEND:call_func_ptr(
                        State6,
                        {free, t5},
                        [ctx, jit_state, {free, t2}, t1, 1]
                    ),
                    Stream = ?BACKEND:stream(State7),
                    Dump =
                        <<
                            "   0:	02c4af83          	lw	t6,44(s1)\n"
                            "   4:	0304af03          	lw	t5,48(s1)\n"
                            "   8:	0344ae83          	lw	t4,52(s1)\n"
                            "   c:	0384ae03          	lw	t3,56(s1)\n"
                            "  10:	03c4a383          	lw	t2,60(s1)\n"
                            "  14:	0404a303          	lw	t1,64(s1)\n"
                            "  18:	1101                	addi	sp,sp,-32\n"
                            "  1a:	c006                	sw	ra,0(sp)\n"
                            "  1c:	c27e                	sw	t6,4(sp)\n"
                            "  1e:	c476                	sw	t4,8(sp)\n"
                            "  20:	c672                	sw	t3,12(sp)\n"
                            "  22:	c81a                	sw	t1,16(sp)\n"
                            "  24:	8526                	mv	a0,s1\n"
                            "  26:	85ca                	mv	a1,s2\n"
                            "  28:	861e                	mv	a2,t2\n"
                            "  2a:	869a                	mv	a3,t1\n"
                            "  2c:	4705                	li	a4,1\n"
                            "  2e:	0344a423          	sw	s4,40(s1)\n"
                            "  32:	9f02                	jalr	t5\n"
                            "  34:	8f2a                	mv	t5,a0\n"
                            "  36:	4082                	lw	ra,0(sp)\n"
                            "  38:	4f92                	lw	t6,4(sp)\n"
                            "  3a:	4ea2                	lw	t4,8(sp)\n"
                            "  3c:	4e32                	lw	t3,12(sp)\n"
                            "  3e:	4342                	lw	t1,16(sp)\n"
                            "  40:	02010113          	addi	sp,sp,32\n"
                            "  44:	0284aa03          	lw	s4,40(s1)"
                        >>,
                    ?assertStream(riscv32, Dump, Stream),
                    ?assertEqual(t5, ResultReg)
                end),
                ?_test(begin
                    {State7, _ResultReg} = ?BACKEND:call_func_ptr(
                        State6,
                        {free, a1},
                        [t5, a3]
                    ),
                    Stream = ?BACKEND:stream(State7),
                    Dump =
                        <<
                            "   0:	02c4af83          	lw	t6,44(s1)\n"
                            "   4:	0304af03          	lw	t5,48(s1)\n"
                            "   8:	0344ae83          	lw	t4,52(s1)\n"
                            "   c:	0384ae03          	lw	t3,56(s1)\n"
                            "  10:	03c4a383          	lw	t2,60(s1)\n"
                            "  14:	0404a303          	lw	t1,64(s1)\n"
                            "  18:	1101                	addi	sp,sp,-32\n"
                            "  1a:	c006                	sw	ra,0(sp)\n"
                            "  1c:	c27e                	sw	t6,4(sp)\n"
                            "  1e:	c47a                	sw	t5,8(sp)\n"
                            "  20:	c676                	sw	t4,12(sp)\n"
                            "  22:	c872                	sw	t3,16(sp)\n"
                            "  24:	ca1e                	sw	t2,20(sp)\n"
                            "  26:	cc1a                	sw	t1,24(sp)\n"
                            "  28:	8fae                	mv	t6,a1\n"
                            "  2a:	857a                	mv	a0,t5\n"
                            "  2c:	85b6                	mv	a1,a3\n"
                            "  2e:	0344a423          	sw	s4,40(s1)\n"
                            "  32:	9f82                	jalr	t6\n"
                            "  34:	85aa                	mv	a1,a0\n"
                            "  36:	4082                	lw	ra,0(sp)\n"
                            "  38:	4f92                	lw	t6,4(sp)\n"
                            "  3a:	4f22                	lw	t5,8(sp)\n"
                            "  3c:	4eb2                	lw	t4,12(sp)\n"
                            "  3e:	4e42                	lw	t3,16(sp)\n"
                            "  40:	43d2                	lw	t2,20(sp)\n"
                            "  42:	4362                	lw	t1,24(sp)\n"
                            "  44:	02010113          	addi	sp,sp,32\n"
                            "  48:	0284aa03          	lw	s4,40(s1)"
                        >>,
                    ?assertStream(riscv32, Dump, Stream)
                end),
                ?_test(begin
                    {State7, ResultReg} = ?BACKEND:call_func_ptr(
                        State6,
                        {primitive, 2},
                        [{free, t5}, a3]
                    ),
                    ?assertEqual(ResultReg, t5),
                    Stream = ?BACKEND:stream(State7),
                    Dump =
                        <<
                            "   0:	02c4af83          	lw	t6,44(s1)\n"
                            "   4:	0304af03          	lw	t5,48(s1)\n"
                            "   8:	0344ae83          	lw	t4,52(s1)\n"
                            "   c:	0384ae03          	lw	t3,56(s1)\n"
                            "  10:	03c4a383          	lw	t2,60(s1)\n"
                            "  14:	0404a303          	lw	t1,64(s1)\n"
                            "  18:	1101                	addi	sp,sp,-32\n"
                            "  1a:	c006                	sw	ra,0(sp)\n"
                            "  1c:	c27e                	sw	t6,4(sp)\n"
                            "  1e:	c476                	sw	t4,8(sp)\n"
                            "  20:	c672                	sw	t3,12(sp)\n"
                            "  22:	c81e                	sw	t2,16(sp)\n"
                            "  24:	ca1a                	sw	t1,20(sp)\n"
                            "  26:	0089af83          	lw	t6,8(s3)\n"
                            "  2a:	857a                	mv	a0,t5\n"
                            "  2c:	85b6                	mv	a1,a3\n"
                            "  2e:	0344a423          	sw	s4,40(s1)\n"
                            "  32:	9f82                	jalr	t6\n"
                            "  34:	8f2a                	mv	t5,a0\n"
                            "  36:	4082                	lw	ra,0(sp)\n"
                            "  38:	4f92                	lw	t6,4(sp)\n"
                            "  3a:	4ea2                	lw	t4,8(sp)\n"
                            "  3c:	4e32                	lw	t3,12(sp)\n"
                            "  3e:	43c2                	lw	t2,16(sp)\n"
                            "  40:	4352                	lw	t1,20(sp)\n"
                            "  42:	02010113          	addi	sp,sp,32\n"
                            "  46:	0284aa03          	lw	s4,40(s1)"
                        >>,
                    ?assertStream(riscv32, Dump, Stream)
                end)
            ]
        end}.

%% Test jump_to_continuation optimization for intra-module returns
jump_to_continuation_test_() ->
    [
        ?_test(begin
            % Test 1: jump_to_continuation at offset 0
            State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
            State1 = ?BACKEND:jump_to_continuation(State0, {free, a0}),
            Stream = ?BACKEND:stream(State1),
            % Expected: riscv32 PIC sequence
            Dump =
                <<
                    "   0:  00000f97            auipc   t6,0x0\n"
                    "   4:  9faa                add t6,t6,a0\n"
                    "   6:  8f82                jr  t6"
                >>,
            ?assertStream(riscv32, Dump, Stream)
        end),
        ?_test(begin
            % Test 2: jump_to_continuation after jump table (non-zero relative address)
            State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
            % Generate a jump table for 3 labels (4 entries * 8 bytes = 32 bytes)
            State1 = ?BACKEND:jump_table(State0, 3),
            State2 = ?BACKEND:jump_to_continuation(State1, {free, a0}),
            Stream = ?BACKEND:stream(State2),
            % Expected: jump table (32 bytes) + jump_to_continuation
            % NetOffset = 0 - 32 = -32 (0xFFFFFFE0)
            Dump =
                <<
                    "   0:  ffffffff            .insn   4, 0xffffffff\n"
                    "   4:  ffffffff            .insn   4, 0xffffffff\n"
                    "   8:  ffffffff            .insn   4, 0xffffffff\n"
                    "   c:  ffffffff            .insn   4, 0xffffffff\n"
                    "  10:  ffffffff            .insn   4, 0xffffffff\n"
                    "  14:  ffffffff            .insn   4, 0xffffffff\n"
                    "  18:  ffffffff            .insn   4, 0xffffffff\n"
                    "  1c:  ffffffff            .insn   4, 0xffffffff\n"
                    "  20:  00000f97            auipc   t6,0x0\n"
                    "  24:  1f81                addi    t6,t6,-32 # 0x0\n"
                    "  26:  9faa                add t6,t6,a0\n"
                    "  28:  8f82                jr  t6"
                >>,
            ?assertStream(riscv32, Dump, Stream)
        end)
    ].

%% Mimic part of add.beam
add_beam_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    State1 = ?BACKEND:jump_table(State0, 3),
    State2 = ?BACKEND:add_label(State1, 1),
    State3 = ?BACKEND:move_to_vm_register(State2, 16#9f, {x_reg, 1}),
    State4 = ?BACKEND:move_to_vm_register(State3, 16#8f, {x_reg, 0}),
    State5 = ?BACKEND:call_only_or_schedule_next(State4, 2, 2#1),
    State6 = ?BACKEND:add_label(State5, 2),
    {State7, ResultReg} = ?BACKEND:call_primitive(State6, ?PRIM_ALLOCATE, [
        ctx, jit_state, 1, 0, 1
    ]),
    State8 = ?BACKEND:if_block(State7, {'(bool)', {free, ResultReg}, '==', false}, fun(BSt0) ->
        ?BACKEND:call_primitive_last(BSt0, ?PRIM_HANDLE_ERROR, [ctx, jit_state, offset])
    end),
    State9 = ?BACKEND:move_to_vm_register(State8, ?TERM_NIL, {y_reg, 0}),
    State10 = ?BACKEND:call_or_schedule_next(State9, 3, 2#1),
    State11 = ?BACKEND:add_label(State10, 3),
    State12 = ?BACKEND:call_primitive_last(State11, ?PRIM_RETURN, [
        ctx, jit_state
    ]),
    % OP_INT_CALL_END
    State13 = ?BACKEND:add_label(State12, 0),
    State14 = ?BACKEND:call_primitive_last(State13, 1, [ctx, jit_state]),
    State15 = ?BACKEND:update_branches(State14),
    Stream = ?BACKEND:stream(State15),
    Dump =
        <<
            "   0:	00000697          	auipc	a3,0x0\n"
            "   4:	0e668067          	jr	230(a3) # 0xe6\n"
            "   8:	00000697          	auipc	a3,0x0\n"
            "   c:	01868067          	jr	24(a3) # 0x20\n"
            "  10:	00000697          	auipc	a3,0x0\n"
            "  14:	04e68067          	jr	78(a3) # 0x5e\n"
            "  18:	00000697          	auipc	a3,0x0\n"
            "  1c:	0c468067          	jr	196(a3) # 0xdc\n"
            "  20:	09f00f93          	li	t6,159\n"
            "  24:	03f4a823          	sw	t6,48(s1)\n"
            "  28:	08f00f93          	li	t6,143\n"
            "  2c:	03f4a623          	sw	t6,44(s1)\n"
            "  30:	00892f83          	lw	t6,8(s2)\n"
            "  34:	1ffd                	addi	t6,t6,-1\n"
            "  36:	01f92423          	sw	t6,8(s2)\n"
            "  3a:	000f8663          	beqz	t6,0x46\n"
            "  3e:	a005                	j	0x5e\n"
            "  40:	0001                	nop\n"
            "  42:	00000013          	nop\n"
            "  46:	00000f97          	auipc	t6,0x0\n"
            "  4a:	0fe1                	addi	t6,t6,24 # 0x5e\n"
            "  4c:	0001                	nop\n"
            "  4e:	01f92223          	sw	t6,4(s2)\n"
            "  52:	0089af83          	lw	t6,8(s3)\n"
            "  56:	4505                	li	a0,1\n"
            "  58:	0344a423          	sw	s4,40(s1)\n"
            "  5c:	8f82                	jr	t6\n"
            "  5e:	0149af83          	lw	t6,20(s3)\n"
            "  62:	1141                	addi	sp,sp,-16\n"
            "  64:	c006                	sw	ra,0(sp)\n"
            "  66:	4505                	li	a0,1\n"
            "  68:	4581                	li	a1,0\n"
            "  6a:	4605                	li	a2,1\n"
            "  6c:	0344a423          	sw	s4,40(s1)\n"
            "  70:	9f82                	jalr	t6\n"
            "  72:	8faa                	mv	t6,a0\n"
            "  74:	4082                	lw	ra,0(sp)\n"
            "  76:	0141                	addi	sp,sp,16\n"
            "  78:	0284aa03          	lw	s4,40(s1)\n"
            "  7c:	01ff9f13          	slli	t5,t6,0x1f\n"
            "  80:	000f4963          	bltz	t5,0x92\n"
            "  84:	0189af83          	lw	t6,24(s3)\n"
            "  88:	08800513          	li	a0,136\n"
            "  8c:	0344a423          	sw	s4,40(s1)\n"
            "  90:	8f82                	jr	t6\n"
            "  92:	03b00f13          	li	t5,59\n"
            "  96:	01ea2023          	sw	t5,0(s4)\n"
            "  9a:	00092f83          	lw	t6,0(s2)\n"
            "  9e:	07f4aa23          	sw	t6,116(s1)\n"
            "  a2:	37000f93          	li	t6,880\n"
            "  a6:	00000013          	nop\n"
            "  aa:	07f4a823          	sw	t6,112(s1)\n"
            "  ae:	00892f83          	lw	t6,8(s2)\n"
            "  b2:	1ffd                	addi	t6,t6,-1\n"
            "  b4:	01f92423          	sw	t6,8(s2)\n"
            "  b8:	000f8663          	beqz	t6,0xc4\n"
            "  bc:	a005                	j	0xdc\n"
            "  be:	0001                	nop\n"
            "  c0:	00000013          	nop\n"
            "  c4:	00000f97          	auipc	t6,0x0\n"
            "  c8:	0fe1                	addi	t6,t6,24 # 0xdc\n"
            "  ca:	0001                	nop\n"
            "  cc:	01f92223          	sw	t6,4(s2)\n"
            "  d0:	0089af83          	lw	t6,8(s3)\n"
            "  d4:	4505                	li	a0,1\n"
            "  d6:	0344a423          	sw	s4,40(s1)\n"
            "  da:	8f82                	jr	t6\n"
            "  dc:	0049af83          	lw	t6,4(s3)\n"
            "  e0:	0344a423          	sw	s4,40(s1)\n"
            "  e4:	8f82                	jr	t6\n"
            "  e6:	0049af83          	lw	t6,4(s3)\n"
            "  ea:	0344a423          	sw	s4,40(s1)\n"
            "  ee:	8f82                	jr	t6"
        >>,
    ?assertStream(riscv32, Dump, Stream).

%% After freeing a register, cache is preserved so reload is elided
cached_load_after_free_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    {State1, t6} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
    State2 = ?BACKEND:free_native_registers(State1, [t6]),
    {State3, t6} = ?BACKEND:move_to_native_register(State2, {x_reg, 0}),
    Stream = ?BACKEND:stream(State3),
    Dump =
        <<
            "   0:	02c4af83          	lw	t6,44(s1)"
        >>,
    ?assertStream(riscv32, Dump, Stream).

fixed_dst_x_reg_load_preserves_cache_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    State1 = ?BACKEND:move_to_native_register(State0, {x_reg, 2}, t6),
    Offset1 = ?BACKEND:offset(State1),
    {State2, Reg} = ?BACKEND:move_to_native_register(State1, {x_reg, 2}),
    ?assertEqual(t6, Reg),
    ?assertEqual(Offset1, ?BACKEND:offset(State2)),
    Stream = ?BACKEND:stream(State2),
    Dump = <<
        "   0:	0344af83          	lw	t6,52(s1)"
    >>,
    ?assertStream(riscv32, Dump, Stream).

fixed_dst_y_reg_load_preserves_cache_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    State1 = ?BACKEND:move_to_native_register(State0, {y_reg, 2}, t5),
    Offset1 = ?BACKEND:offset(State1),
    {State2, Reg} = ?BACKEND:move_to_native_register(State1, {y_reg, 2}),
    ?assertEqual(t5, Reg),
    ?assertEqual(Offset1, ?BACKEND:offset(State2)),
    Stream = ?BACKEND:stream(State2),
    Dump = <<
        "   0:	008a2f03          	lw	t5,8(s4)"
    >>,
    ?assertStream(riscv32, Dump, Stream).

%% Verify that and_ with a large positive immediate invalidates the Temp
%% register cache entry. Before the fix, the Temp register (used to hold the
%% and mask) kept a stale cache entry, causing a subsequent
%% move_to_native_register for the same VM register to skip the load.
and_positive_imm_invalidates_temp_cache_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    {State1, t6} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
    {State2, t5} = ?BACKEND:move_to_native_register(State1, {x_reg, 1}),
    State3 = ?BACKEND:free_native_registers(State2, [t5]),
    % and_ with 0x3F00 (> 2047) picks t5 as Temp, loads mask into it
    {State4, t6} = ?BACKEND:and_(State3, {free, t6}, 16#3F00),
    % This must emit a lw to reload x_reg 1, not use stale cache
    {State5, t5} = ?BACKEND:move_to_native_register(State4, {x_reg, 1}),
    Stream = ?BACKEND:stream(State5),
    Dump =
        <<
            "   0:	02c4af83          	lw	t6,44(s1)\n"
            "   4:	0304af03          	lw	t5,48(s1)\n"
            "   8:	6f11                	lui	t5,0x4\n"
            "   a:	f00f0f13          	addi	t5,t5,-256 # 0x3f00\n"
            "   e:	01efffb3          	and	t6,t6,t5\n"
            "  12:	0304af03          	lw	t5,48(s1)"
        >>,
    ?assertStream(riscv32, Dump, Stream).

if_block_cond_free_reg_invalidates_cache_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    {State1, t6} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
    {State2, t5} = ?BACKEND:move_to_native_register(State1, {x_reg, 1}),
    State3 = ?BACKEND:if_block(
        State2,
        {{free, t6}, '&', 16#F, '!=', 16#F},
        fun(BSt0) -> ?BACKEND:add(BSt0, t5, 2) end
    ),
    {State4, t6} = ?BACKEND:move_to_native_register(State3, {x_reg, 0}),
    Stream = ?BACKEND:stream(State4),
    Dump =
        <<
            "   0:	02c4af83          	lw	t6,44(s1)\n"
            "   4:	0304af03          	lw	t5,48(s1)\n"
            "   8:	ffffcf93          	not	t6,t6\n"
            "   c:	0ff2                	slli	t6,t6,0x1c\n"
            "   e:	000f8363          	beqz	t6,0x14\n"
            "  12:	0f09                	addi	t5,t5,2\n"
            "  14:	02c4af83          	lw	t6,44(s1)"
        >>,
    ?assertStream(riscv32, Dump, Stream).

jump_to_label_invalidates_cache_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    {State1, t6} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
    State2 = ?BACKEND:free_native_registers(State1, [t6]),
    State3 = ?BACKEND:jump_to_label(State2, 42),
    {State4, t6} = ?BACKEND:move_to_native_register(State3, {x_reg, 0}),
    Stream = ?BACKEND:stream(State4),
    Dump =
        <<
            "   0:	02c4af83          	lw	t6,44(s1)\n"
            "   4:	ffff                	.insn	2, 0xffff\n"
            "   6:	ffff                	.insn	2, 0xffff\n"
            "   8:	ffff                	.insn	2, 0xffff\n"
            "   a:	ffff                	.insn	2, 0xffff\n"
            "   c:	02c4af83          	lw	t6,44(s1)"
        >>,
    ?assertStream(riscv32, Dump, Stream).

unreachable_test_state() ->
    ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)).

setup_cached_x_reg0(State0) ->
    {State1, CondReg} = ?BACKEND:move_to_native_register(State0, 1),
    {State2, CachedReg} = ?BACKEND:move_to_native_register(State1, {x_reg, 0}),
    {?BACKEND:free_native_registers(State2, [CachedReg]), CondReg}.

setup_cached_x_reg0_with_offset(State0) ->
    {State1, OffsetReg} = ?BACKEND:move_to_native_register(State0, 16#100),
    {State2, CondReg} = ?BACKEND:move_to_native_register(State1, 1),
    {State3, CachedReg} = ?BACKEND:move_to_native_register(State2, {x_reg, 0}),
    {?BACKEND:free_native_registers(State3, [CachedReg]), CondReg, OffsetReg, CachedReg}.

terminal_if_preserves_cached_x_reg0(State0, TerminalFun) ->
    {State1, CondReg} = setup_cached_x_reg0(State0),
    State2 = ?BACKEND:if_block(State1, {{free, CondReg}, '==', 0}, TerminalFun),
    {State3, _} = ?BACKEND:move_to_native_register(State2, {x_reg, 0}),
    State3.

call_primitive_last_if_block_preserves_cache_test() ->
    State0 = terminal_if_preserves_cached_x_reg0(unreachable_test_state(), fun(BSt0) ->
        ?BACKEND:call_primitive_last(BSt0, 0, [ctx, jit_state])
    end),
    Stream = ?BACKEND:stream(State0),
    Dump = <<
        "   0:	4f85                	li	t6,1\n"
        "   2:	02c4af03          	lw	t5,44(s1)\n"
        "   6:	000f9763          	bnez	t6,0x14\n"
        "   a:	0009af83          	lw	t6,0(s3)\n"
        "   e:	0344a423          	sw	s4,40(s1)\n"
        "  12:	8f82                	jr	t6"
    >>,
    ?assertStream(riscv32, Dump, Stream).

jump_to_label_if_block_preserves_cache_test() ->
    State0 = terminal_if_preserves_cached_x_reg0(unreachable_test_state(), fun(BSt0) ->
        ?BACKEND:jump_to_label(BSt0, 42)
    end),
    Stream = ?BACKEND:stream(State0),
    Dump = <<
        "   0:	4f85                	li	t6,1\n"
        "   2:	02c4af03          	lw	t5,44(s1)\n"
        "   6:	000f9663          	bnez	t6,0x12\n"
        "   a:	ffff                	.insn	2, 0xffff\n"
        "   c:	ffff                	.insn	2, 0xffff\n"
        "   e:	ffff                	.insn	2, 0xffff\n"
        "  10:	ffff                	.insn	2, 0xffff"
    >>,
    ?assertStream(riscv32, Dump, Stream).

jump_to_offset_if_block_preserves_cache_test() ->
    State0 = terminal_if_preserves_cached_x_reg0(unreachable_test_state(), fun(BSt0) ->
        ?BACKEND:jump_to_offset(BSt0, 16#100)
    end),
    Stream = ?BACKEND:stream(State0),
    Dump = <<
        "   0:	4f85                	li	t6,1\n"
        "   2:	02c4af03          	lw	t5,44(s1)\n"
        "   6:	000f9363          	bnez	t6,0xc\n"
        "   a:	a8dd                	j	0x100"
    >>,
    ?assertStream(riscv32, Dump, Stream).

jump_to_continuation_if_block_preserves_cache_test() ->
    State0 = unreachable_test_state(),
    {State1, CondReg, OffsetReg, CachedReg} = setup_cached_x_reg0_with_offset(State0),
    State2 = ?BACKEND:if_block(State1, {{free, CondReg}, '==', 0}, fun(BSt0) ->
        ?BACKEND:jump_to_continuation(BSt0, {free, OffsetReg})
    end),
    Offset2 = ?BACKEND:offset(State2),
    {State3, Reg} = ?BACKEND:move_to_native_register(State2, {x_reg, 0}),
    ?assertEqual(CachedReg, Reg),
    Offset3 = ?BACKEND:offset(State3),
    ?assertEqual(Offset2, Offset3),
    Stream = ?BACKEND:stream(State3),
    Dump = <<
        "   0:	10000f93          	li	t6,256\n"
        "   4:	4f05                	li	t5,1\n"
        "   6:	02c4ae83          	lw	t4,44(s1)\n"
        "   a:	000f1763          	bnez	t5,0x18\n"
        "   e:	00000f17          	auipc	t5,0x0\n"
        "  12:	1f49                	addi	t5,t5,-14 # 0x0\n"
        "  14:	9f7e                	add	t5,t5,t6\n"
        "  16:	8f02                	jr	t5"
    >>,
    ?assertStream(riscv32, Dump, Stream).

move_array_element_x_reg_invalidates_vm_loc_cache_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    {State1, t6} = ?BACKEND:move_to_native_register(State0, {x_reg, 5}),
    {State2, t5} = ?BACKEND:move_to_native_register(State1, {x_reg, 0}),
    State3 = ?BACKEND:move_array_element(State2, t5, 0, {x_reg, 5}),
    {State4, _Reg} = ?BACKEND:move_to_native_register(State3, {x_reg, 5}),
    Stream = ?BACKEND:stream(State4),
    Dump = <<
        "   0:	0404af83          	lw	t6,64(s1)\n"
        "   4:	02c4af03          	lw	t5,44(s1)\n"
        "   8:	000f2e83          	lw	t4,0(t5)\n"
        "   c:	05d4a023          	sw	t4,64(s1)"
    >>,
    ?assertStream(riscv32, Dump, Stream).

ldr_y_reg_invalidates_hidden_temp_cache_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    {State1, t6} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
    {State2, t5} = ?BACKEND:move_to_native_register(State1, {x_reg, 1}),
    {State3, t4} = ?BACKEND:move_to_native_register(State2, {x_reg, 2}),
    State4 = ?BACKEND:free_native_registers(State3, [t5, t4]),
    {State5, t5} = ?BACKEND:move_to_native_register(State4, {y_reg, 0}),
    {State6, t4} = ?BACKEND:move_to_native_register(State5, {x_reg, 2}),
    Stream = ?BACKEND:stream(State6),
    Dump =
        <<
            "   0:	02c4af83          	lw	t6,44(s1)\n"
            "   4:	0304af03          	lw	t5,48(s1)\n"
            "   8:	0344ae83          	lw	t4,52(s1)\n"
            "   c:	000a2f03          	lw	t5,0(s4)\n"
            "  10:	0344ae83          	lw	t4,52(s1)"
        >>,
    ?assertStream(riscv32, Dump, Stream).

y_reg_load_last_available_register_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    {State1, t6} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
    {State2, t5} = ?BACKEND:move_to_native_register(State1, {x_reg, 1}),
    {State3, t4} = ?BACKEND:move_to_native_register(State2, {x_reg, 2}),
    {State4, t3} = ?BACKEND:move_to_native_register(State3, {x_reg, 3}),
    {State5, t2} = ?BACKEND:move_to_native_register(State4, {x_reg, 4}),
    {State6, t1} = ?BACKEND:move_to_native_register(State5, {x_reg, 5}),
    {State7, t0} = ?BACKEND:move_to_native_register(State6, {y_reg, 0}),
    Stream = ?BACKEND:stream(State7),
    Dump =
        <<
            "   0:	02c4af83          	lw	t6,44(s1)\n"
            "   4:	0304af03          	lw	t5,48(s1)\n"
            "   8:	0344ae83          	lw	t4,52(s1)\n"
            "   c:	0384ae03          	lw	t3,56(s1)\n"
            "  10:	03c4a383          	lw	t2,60(s1)\n"
            "  14:	0404a303          	lw	t1,64(s1)\n"
            "  18:	000a2283          	lw	t0,0(s4)"
        >>,
    ?assertStream(riscv32, Dump, Stream).

cached_move_to_vm_x_reg_reuse_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    State1 = ?BACKEND:move_to_vm_register(State0, {x_reg, 1}, {x_reg, 0}),
    Offset1 = ?BACKEND:offset(State1),
    {State2, t6} = ?BACKEND:move_to_native_register(State1, {x_reg, 1}),
    ?assertEqual(Offset1, ?BACKEND:offset(State2)),
    Stream = ?BACKEND:stream(State2),
    Dump = <<
        "   0:	0304af83          	lw	t6,48(s1)\n"
        "   4:	03f4a623          	sw	t6,44(s1)"
    >>,
    ?assertStream(riscv32, Dump, Stream).

cached_move_to_vm_y_reg_reuse_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    State1 = ?BACKEND:move_to_vm_register(State0, {y_reg, 0}, {x_reg, 0}),
    Offset1 = ?BACKEND:offset(State1),
    {State2, t6} = ?BACKEND:move_to_native_register(State1, {y_reg, 0}),
    ?assertEqual(Offset1, ?BACKEND:offset(State2)),
    Stream = ?BACKEND:stream(State2),
    Dump = <<
        "   0:	000a2f83          	lw	t6,0(s4)\n"
        "   4:	03f4a623          	sw	t6,44(s1)"
    >>,
    ?assertStream(riscv32, Dump, Stream).

cached_move_to_vm_imm_reuse_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    State1 = ?BACKEND:move_to_vm_register(State0, 42, {x_reg, 0}),
    Offset1 = ?BACKEND:offset(State1),
    {State2, t6} = ?BACKEND:move_to_native_register(State1, 42),
    ?assertEqual(Offset1, ?BACKEND:offset(State2)),
    Stream = ?BACKEND:stream(State2),
    Dump = <<
        "   0:	02a00f93          	li	t6,42\n"
        "   4:	03f4a623          	sw	t6,44(s1)"
    >>,
    ?assertStream(riscv32, Dump, Stream).

%% jump_to_label_cond fuses a widenable guard into a single compare-and-branch
%% to a backward label, in place of the two-branch skip + jump form.
jump_to_label_cond_fused_backward_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    State1 = ?BACKEND:jump_table(State0, 4),
    LabelOffset = ?BACKEND:offset(State1),
    %% Label 1 sits here; the guard below jumps back to it.
    State2 = ?BACKEND:add_label(State1, 1),
    {State3, RegA} = ?BACKEND:move_to_native_register(State2, {x_reg, 0}),
    {State4, RegB} = ?BACKEND:move_to_native_register(State3, {x_reg, 1}),
    %% "jump to label 1 when RegA != RegB": a single bne back to label 1.
    Fused = ?BACKEND:stream(?BACKEND:jump_to_label_cond(State4, {RegA, '!=', RegB}, 1)),
    Fallback = ?BACKEND:stream(
        ?BACKEND:if_block(State4, {RegA, '!=', RegB}, fun(BSt0) ->
            ?BACKEND:jump_to_label(BSt0, 1)
        end)
    ),
    ?assert(byte_size(Fused) < byte_size(Fallback)),
    %% The fused guard ends with exactly one B-type bne straight to label 1.
    BranchOffset = byte_size(Fused) - 4,
    Rel = LabelOffset - BranchOffset,
    ?assertEqual(jit_riscv32_asm:bne(RegA, RegB, Rel), binary:part(Fused, BranchOffset, 4)).

%% A forward fused guard branch is emitted optimistically and resolved at
%% finalize (update_branches) to a single compare-and-branch once the target
%% label offset is known. jit_stream_binary is backtrackable, so the forward
%% path is taken.
jump_to_label_cond_fused_forward_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    State1 = ?BACKEND:jump_table(State0, 8),
    {State2, RegA} = ?BACKEND:move_to_native_register(State1, {x_reg, 0}),
    {State3, RegB} = ?BACKEND:move_to_native_register(State2, {x_reg, 1}),
    %% Forward guard jump to label 5 (not yet defined): optimistic 4-byte branch.
    State4 = ?BACKEND:jump_to_label_cond(State3, {RegA, '!=', RegB}, 5),
    BranchOffset = ?BACKEND:offset(State4) - 4,
    %% Some more code, then define label 5 a short (in-range) distance ahead.
    {State5, _} = ?BACKEND:move_to_native_register(State4, {x_reg, 2}),
    LabelOffset = ?BACKEND:offset(State5),
    State6 = ?BACKEND:add_label(State5, 5),
    State7 = ?BACKEND:update_branches(State6),
    %% Fit -> no overflow, and the placeholder is now a resolved bne to label 5.
    ?assertEqual(#{}, ?BACKEND:take_overflows(State7)),
    Stream = ?BACKEND:stream(State7),
    Rel = LabelOffset - BranchOffset,
    ?assertEqual(jit_riscv32_asm:bne(RegA, RegB, Rel), binary:part(Stream, BranchOffset, 4)).

%% A fused guard branch whose target is beyond the ±4 KB B-type reach uses an
%% inverted-sense skip over a jal to the label. This locks that composition
%% (skip offset and jal relative distance) byte-exactly via a far backward jump.
jump_to_label_cond_fused_far_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    State1 = ?BACKEND:jump_table(State0, 8),
    LabelOffset = ?BACKEND:offset(State1),
    State2 = ?BACKEND:add_label(State1, 1),
    {State3, RegA} = ?BACKEND:move_to_native_register(State2, {x_reg, 0}),
    {State4, RegB} = ?BACKEND:move_to_native_register(State3, {x_reg, 1}),
    %% ~4.8 KB of padding so label 1 is beyond the B-type window.
    State5 = lists:foldl(
        fun(N, S) -> ?BACKEND:move_to_vm_register(S, N, {x_reg, 0}) end,
        State4,
        lists:seq(1, 600)
    ),
    State6 = ?BACKEND:jump_to_label_cond(State5, {RegA, '!=', RegB}, 1),
    Stream = ?BACKEND:stream(State6),
    BranchOffset = byte_size(Stream) - 8,
    Rel = LabelOffset - BranchOffset,
    ?assert(Rel < -4096),
    %% skip beq over the jal (8 bytes), then jal back to label 1 (rel = Rel-4).
    Expected = <<
        (jit_riscv32_asm:beq(RegA, RegB, 8))/binary,
        (jit_riscv32_asm:jal(zero, Rel - 4))/binary
    >>,
    ?assertEqual(Expected, binary:part(Stream, BranchOffset, 8)).

%% Operands past the architecture's immediate / displacement encodings: a
%% 1024-element tuple index, a 200-slot frame, masks and multipliers that need
%% a literal. Each has its own backend clause, and nothing in the test corpus
%% is big enough to reach them.
large_operand_test_() ->
    [
        {"get_array_element at index 1024", fun() ->
            State0 = large_operand_state(),
            {State1, Base} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
            {State2, _Reg} = ?BACKEND:get_array_element(State1, Base, 1024),
            large_operand_dump(
                State2,
                <<
                    "   0:	02c4af83          	lw	t6,44(s1)\n"
                    "   4:	6f05                	lui	t5,0x1\n"
                    "   6:	01ef8f33          	add	t5,t6,t5\n"
                    "   a:	000f2f03          	lw	t5,0(t5) # 0x1000"
                >>
            )
        end},
        {"move_array_element from index 1024 to an x register", fun() ->
            State0 = large_operand_state(),
            {State1, Base} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
            State2 = ?BACKEND:move_array_element(State1, Base, 1024, {x_reg, 1}),
            large_operand_dump(
                State2,
                <<
                    "   0:	02c4af83          	lw	t6,44(s1)\n"
                    "   4:	6f05                	lui	t5,0x1\n"
                    "   6:	01ef8f33          	add	t5,t6,t5\n"
                    "   a:	000f2f03          	lw	t5,0(t5) # 0x1000\n"
                    "   e:	03e4a823          	sw	t5,48(s1)"
                >>
            )
        end},
        {"move_array_element from index 1024 to a y register", fun() ->
            State0 = large_operand_state(),
            {State1, Base} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
            State2 = ?BACKEND:move_array_element(State1, Base, 1024, {y_reg, 1}),
            large_operand_dump(
                State2,
                <<
                    "   0:	02c4af83          	lw	t6,44(s1)\n"
                    "   4:	6e85                	lui	t4,0x1\n"
                    "   6:	01df8eb3          	add	t4,t6,t4\n"
                    "   a:	000eae83          	lw	t4,0(t4) # 0x1000\n"
                    "   e:	01da2223          	sw	t4,4(s4)"
                >>
            )
        end},
        {"move_to_array_element at index 1024", fun() ->
            State0 = large_operand_state(),
            {State1, Base} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
            State2 = ?BACKEND:move_to_array_element(State1, {x_reg, 1}, Base, 1024),
            large_operand_dump(
                State2,
                <<
                    "   0:	02c4af83          	lw	t6,44(s1)\n"
                    "   4:	0304af03          	lw	t5,48(s1)\n"
                    "   8:	6e85                	lui	t4,0x1\n"
                    "   a:	01df8eb3          	add	t4,t6,t4\n"
                    "   e:	01eea023          	sw	t5,0(t4) # 0x1000"
                >>
            )
        end},
        {"move_to_native_register from a deep y register", fun() ->
            State0 = large_operand_state(),
            {State2, _Reg} = ?BACKEND:move_to_native_register(State0, {y_reg, 200}),
            large_operand_dump(
                State2,
                <<
                    "   0:	32000f93          	li	t6,800\n"
                    "   4:	9fd2                	add	t6,t6,s4\n"
                    "   6:	000faf83          	lw	t6,0(t6)"
                >>
            )
        end},
        {"move_to_vm_register to a deep y register", fun() ->
            State0 = large_operand_state(),
            {State1, Reg} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
            State2 = ?BACKEND:move_to_vm_register(State1, Reg, {y_reg, 200}),
            large_operand_dump(
                State2,
                <<
                    "   0:	02c4af83          	lw	t6,44(s1)\n"
                    "   4:	32000f13          	li	t5,800\n"
                    "   8:	9f52                	add	t5,t5,s4\n"
                    "   a:	01ff2023          	sw	t6,0(t5)"
                >>
            )
        end},
        {"move_to_vm_register of a large immediate", fun() ->
            State0 = large_operand_state(),
            State2 = ?BACKEND:move_to_vm_register(State0, 16#12345678, {x_reg, 1}),
            large_operand_dump(
                State2,
                <<
                    "   0:	12345fb7          	lui	t6,0x12345\n"
                    "   4:	678f8f93          	addi	t6,t6,1656 # 0x12345678\n"
                    "   8:	03f4a823          	sw	t6,48(s1)"
                >>
            )
        end},
        {"and_ with a mask needing a literal", fun() ->
            State0 = large_operand_state(),
            {State1, Reg} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
            {State2, _} = ?BACKEND:and_(State1, {free, Reg}, 16#12345),
            large_operand_dump(
                State2,
                <<
                    "   0:	02c4af83          	lw	t6,44(s1)\n"
                    "   4:	6f49                	lui	t5,0x12\n"
                    "   6:	345f0f13          	addi	t5,t5,837 # 0x12345\n"
                    "   a:	01efffb3          	and	t6,t6,t5"
                >>
            )
        end},
        {"or_ with a mask needing a literal", fun() ->
            State0 = large_operand_state(),
            {State1, Reg} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
            State2 = ?BACKEND:or_(State1, Reg, 16#12345),
            large_operand_dump(
                State2,
                <<
                    "   0:	02c4af83          	lw	t6,44(s1)\n"
                    "   4:	6f49                	lui	t5,0x12\n"
                    "   6:	345f0f13          	addi	t5,t5,837 # 0x12345\n"
                    "   a:	01efefb3          	or	t6,t6,t5"
                >>
            )
        end},
        {"xor_ with a mask needing a literal", fun() ->
            State0 = large_operand_state(),
            {State1, Reg} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
            State2 = ?BACKEND:xor_(State1, Reg, 16#12345),
            large_operand_dump(
                State2,
                <<
                    "   0:	02c4af83          	lw	t6,44(s1)\n"
                    "   4:	6f49                	lui	t5,0x12\n"
                    "   6:	345f0f13          	addi	t5,t5,837 # 0x12345\n"
                    "   a:	01efcfb3          	xor	t6,t6,t5"
                >>
            )
        end},
        {"mul by a constant needing a literal", fun() ->
            State0 = large_operand_state(),
            {State1, Reg} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
            State2 = ?BACKEND:mul(State1, Reg, 12345),
            large_operand_dump(
                State2,
                <<
                    "   0:	02c4af83          	lw	t6,44(s1)\n"
                    "   4:	6f0d                	lui	t5,0x3\n"
                    "   6:	039f0f13          	addi	t5,t5,57 # 0x3039\n"
                    "   a:	03ef8fb3          	mul	t6,t6,t5"
                >>
            )
        end},
        {"if_block on a large immediate", fun() ->
            State0 = large_operand_state(),
            {State1, Reg} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
            State2 = ?BACKEND:if_block(State1, {Reg, '==', 16#12345678}, fun(BSt) ->
                ?BACKEND:move_to_vm_register(BSt, 0, {x_reg, 1})
            end),
            large_operand_dump(
                State2,
                <<
                    "   0:	02c4af83          	lw	t6,44(s1)\n"
                    "   4:	12345f37          	lui	t5,0x12345\n"
                    "   8:	678f0f13          	addi	t5,t5,1656 # 0x12345678\n"
                    "   c:	01ef9563          	bne	t6,t5,0x16\n"
                    "  10:	4f01                	li	t5,0\n"
                    "  12:	03e4a823          	sw	t5,48(s1)"
                >>
            )
        end}
    ].

large_operand_state() ->
    ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)).

large_operand_dump(State, Dump) ->
    ?assertStream(riscv32, Dump, ?BACKEND:stream(?BACKEND:flush(State))).

%

%% More large-operand shapes, both emitted by jit.erl: a freed base register
%% (bs_match/bs_get_integer) and an immediate value (put_map key/value).
large_operand_extra_test_() ->
    [
        {"get_array_element at index 1024 with a freed base", fun() ->
            State0 = large_operand_state(),
            {State1, Base} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
            {State2, _Reg} = ?BACKEND:get_array_element(State1, {free, Base}, 1024),
            large_operand_dump(
                State2,
                <<
                    "   0:	02c4af83          	lw	t6,44(s1)\n"
                    "   4:	6f05                	lui	t5,0x1\n"
                    "   6:	01ef8f33          	add	t5,t6,t5\n"
                    "   a:	000f2f83          	lw	t6,0(t5) # 0x1000"
                >>
            )
        end},
        {"move_to_array_element of an immediate at index 1024", fun() ->
            State0 = large_operand_state(),
            {State1, Base} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
            State2 = ?BACKEND:move_to_array_element(State1, 42, Base, 1024),
            large_operand_dump(
                State2,
                <<
                    "   0:	02c4af83          	lw	t6,44(s1)\n"
                    "   4:	02a00f13          	li	t5,42\n"
                    "   8:	6e85                	lui	t4,0x1\n"
                    "   a:	01df8eb3          	add	t4,t6,t4\n"
                    "   e:	01eea023          	sw	t5,0(t4) # 0x1000"
                >>
            )
        end}
    ].

%% A single-key map update is one call: the primitive trims the extended
%% registers, makes room, collecting if needed, and updates. Hence what is around
%% it: what is cached is written back before and is not trusted after.
put_map_one_test_() ->
    [
        {"M#{K => V}", fun() ->
            Stream = jit_tests_common:compile_opcodes(?BACKEND, ?PUT_MAP_ASSOC_ONE_OPCODES),
            Dump = <<
                "   0:	06e00f93          	li	t6,110\n"
                "   4:	0f8a                	slli	t6,t6,0x2\n"
                "   6:	9fce                	add	t6,t6,s3\n"
                "   8:	000faf83          	lw	t6,0(t6)\n"
                "   c:	1141                	addi	sp,sp,-16\n"
                "   e:	c006                	sw	ra,0(sp)\n"
                "  10:	54c8                	lw	a0,44(s1)\n"
                "  12:	588c                	lw	a1,48(s1)\n"
                "  14:	58d0                	lw	a2,52(s1)\n"
                "  16:	468d                	li	a3,3\n"
                "  18:	0344a423          	sw	s4,40(s1)\n"
                "  1c:	9f82                	jalr	t6\n"
                "  1e:	8faa                	mv	t6,a0\n"
                "  20:	4082                	lw	ra,0(sp)\n"
                "  22:	0141                	addi	sp,sp,16\n"
                "  24:	0284aa03          	lw	s4,40(s1)\n"
                "  28:	000f9963          	bnez	t6,0x3a\n"
                "  2c:	0189af83          	lw	t6,24(s3)\n"
                "  30:	06800513          	li	a0,104\n"
                "  34:	0344a423          	sw	s4,40(s1)\n"
                "  38:	8f82                	jr	t6\n"
                "  3a:	01fa2023          	sw	t6,0(s4)\n"
                "  3e:	0289af83          	lw	t6,40(s3)\n"
                "  42:	0344a423          	sw	s4,40(s1)\n"
                "  46:	8f82                	jr	t6"
            >>,
            ?assertStream(riscv32, Dump, Stream)
        end},
        {"M#{K := V}", fun() ->
            Stream = jit_tests_common:compile_opcodes(?BACKEND, ?PUT_MAP_EXACT_ONE_OPCODES),
            Dump = <<
                "   0:	06f00f93          	li	t6,111\n"
                "   4:	0f8a                	slli	t6,t6,0x2\n"
                "   6:	9fce                	add	t6,t6,s3\n"
                "   8:	000faf83          	lw	t6,0(t6)\n"
                "   c:	1141                	addi	sp,sp,-16\n"
                "   e:	c006                	sw	ra,0(sp)\n"
                "  10:	54c8                	lw	a0,44(s1)\n"
                "  12:	588c                	lw	a1,48(s1)\n"
                "  14:	58d0                	lw	a2,52(s1)\n"
                "  16:	468d                	li	a3,3\n"
                "  18:	0344a423          	sw	s4,40(s1)\n"
                "  1c:	9f82                	jalr	t6\n"
                "  1e:	8faa                	mv	t6,a0\n"
                "  20:	4082                	lw	ra,0(sp)\n"
                "  22:	0141                	addi	sp,sp,16\n"
                "  24:	0284aa03          	lw	s4,40(s1)\n"
                "  28:	001fff13          	andi	t5,t6,1\n"
                "  2c:	020f0563          	beqz	t5,0x56\n"
                "  30:	4f0d                	li	t5,3\n"
                "  32:	01ef9b63          	bne	t6,t5,0x48\n"
                "  36:	0009af83          	lw	t6,0(s3)\n"
                "  3a:	07200513          	li	a0,114\n"
                "  3e:	10b00593          	li	a1,267\n"
                "  42:	0344a423          	sw	s4,40(s1)\n"
                "  46:	8f82                	jr	t6\n"
                "  48:	0189af83          	lw	t6,24(s3)\n"
                "  4c:	08400513          	li	a0,132\n"
                "  50:	0344a423          	sw	s4,40(s1)\n"
                "  54:	8f82                	jr	t6\n"
                "  56:	01fa2023          	sw	t6,0(s4)\n"
                "  5a:	0289af83          	lw	t6,40(s3)\n"
                "  5e:	0344a423          	sw	s4,40(s1)\n"
                "  62:	8f82                	jr	t6"
            >>,
            ?assertStream(riscv32, Dump, Stream)
        end},
        {"M#{K := V} in a guard", fun() ->
            Stream = jit_tests_common:compile_opcodes(
                ?BACKEND, ?PUT_MAP_EXACT_ONE_GUARD_OPCODES
            ),
            Dump = <<
                "   0:	06f00f93          	li	t6,111\n"
                "   4:	0f8a                	slli	t6,t6,0x2\n"
                "   6:	9fce                	add	t6,t6,s3\n"
                "   8:	000faf83          	lw	t6,0(t6)\n"
                "   c:	1141                	addi	sp,sp,-16\n"
                "   e:	c006                	sw	ra,0(sp)\n"
                "  10:	54c8                	lw	a0,44(s1)\n"
                "  12:	588c                	lw	a1,48(s1)\n"
                "  14:	58d0                	lw	a2,52(s1)\n"
                "  16:	468d                	li	a3,3\n"
                "  18:	0344a423          	sw	s4,40(s1)\n"
                "  1c:	9f82                	jalr	t6\n"
                "  1e:	8faa                	mv	t6,a0\n"
                "  20:	4082                	lw	ra,0(sp)\n"
                "  22:	0141                	addi	sp,sp,16\n"
                "  24:	0284aa03          	lw	s4,40(s1)\n"
                "  28:	001fff13          	andi	t5,t6,1\n"
                "  2c:	000f0c63          	beqz	t5,0x44\n"
                "  30:	4f0d                	li	t5,3\n"
                "  32:	fdef87e3          	beq	t6,t5,0x0\n"
                "  36:	0189af83          	lw	t6,24(s3)\n"
                "  3a:	07200513          	li	a0,114\n"
                "  3e:	0344a423          	sw	s4,40(s1)\n"
                "  42:	8f82                	jr	t6\n"
                "  44:	01fa2023          	sw	t6,0(s4)\n"
                "  48:	0289af83          	lw	t6,40(s3)\n"
                "  4c:	0344a423          	sw	s4,40(s1)\n"
                "  50:	8f82                	jr	t6"
            >>,
            ?assertStream(riscv32, Dump, Stream)
        end}
    ].

% Constants of the module, near and far from the start of the block that has them:
% the term of an atom, a literal that may not be loaded, the function of a BIF.
module_constants_test_() ->
    [
        {"atom", fun() ->
            Dump = <<
                "   0:	00caaf83          	lw	t6,12(s5)"
            >>,
            ?assertStream(riscv32, Dump, constant_code(get_module_atom_term, 3))
        end},
        {"far atom", fun() ->
            Dump = <<
                "   0:	6f85                	lui	t6,0x1\n"
                "   2:	9fd6                	add	t6,t6,s5\n"
                "   4:	fa0faf83          	lw	t6,-96(t6) # 0xfa0"
            >>,
            ?assertStream(riscv32, Dump, constant_code(get_module_atom_term, 1000))
        end},
        {"literal", fun() ->
            Dump = <<
                "   0:	0d4aaf83          	lw	t6,212(s5)"
            >>,
            ?assertStream(riscv32, Dump, constant_code(get_module_literal_if_loaded, 2))
        end},
        {"far literal", fun() ->
            Dump = <<
                "   0:	6f95                	lui	t6,0x5\n"
                "   2:	9fd6                	add	t6,t6,s5\n"
                "   4:	eecfaf83          	lw	t6,-276(t6) # 0x4eec"
            >>,
            ?assertStream(riscv32, Dump, constant_code(get_module_literal_if_loaded, 5000))
        end},
        {"imported BIF", fun() ->
            Dump = <<
                "   0:	060aaf83          	lw	t6,96(s5)\n"
                "   4:	004faf83          	lw	t6,4(t6)"
            >>,
            ?assertStream(riscv32, Dump, constant_code(move_imported_bif_to_native_register, 3))
        end}
    ].

constant_code(Function, Index) ->
    State0 = ?BACKEND:set_constants_counts(
        ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
        ?CONSTANTS_COUNTS
    ),
    {State1, _Reg} = ?BACKEND:Function(State0, Index),
    ?BACKEND:stream(?BACKEND:flush(State1)).

%% A receive copies the message to the heap when it looks at it: the pointer to
%% the heap in memory is up to date for the call, and it is read again after.
mailbox_peek_copy_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    {State1, Reg1} = ?BACKEND:heap_bump_alloc(State0, 2),
    State2 = ?BACKEND:free_native_registers(State1, [Reg1]),
    {State3, Reg2} = ?BACKEND:call_primitive(State2, ?PRIM_MAILBOX_PEEK_COPY, [ctx]),
    State4 = ?BACKEND:free_native_registers(State3, [Reg2]),
    {State5, _Reg3} = ?BACKEND:heap_bump_alloc(State4, 2),
    Dump =
        <<
            "   0:	00c4af83          	lw	t6,12(s1)\n"
            "   4:	008f8f13          	addi	t5,t6,8\n"
            "   8:	01e4a623          	sw	t5,12(s1)\n"
            "   c:	07000f93          	li	t6,112\n"
            "  10:	0f8a                	slli	t6,t6,0x2\n"
            "  12:	9fce                	add	t6,t6,s3\n"
            "  14:	000faf83          	lw	t6,0(t6)\n"
            "  18:	1141                	addi	sp,sp,-16\n"
            "  1a:	c006                	sw	ra,0(sp)\n"
            "  1c:	0344a423          	sw	s4,40(s1)\n"
            "  20:	9f82                	jalr	t6\n"
            "  22:	8faa                	mv	t6,a0\n"
            "  24:	4082                	lw	ra,0(sp)\n"
            "  26:	0141                	addi	sp,sp,16\n"
            "  28:	0284aa03          	lw	s4,40(s1)\n"
            "  2c:	00c4af83          	lw	t6,12(s1)\n"
            "  30:	008f8f13          	addi	t5,t6,8\n"
            "  34:	01e4a623          	sw	t5,12(s1)"
        >>,
    ?assertStream(riscv32, Dump, ?BACKEND:stream(State5)).
