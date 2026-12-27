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

-module(jit_aarch64_tests).

-include_lib("eunit/include/eunit.hrl").

-include("jit/include/jit.hrl").
-include("jit/src/term.hrl").
-include("jit/src/default_atoms.hrl").
-include("jit/src/primitives.hrl").
-include("jit/src/opcodes.hrl").
-include("jit_tests_common.hrl").

-define(BACKEND, jit_aarch64).
-define(VARIANT, (?JIT_VARIANT_PIC bor ?JIT_VARIANT_X_REGS_IN_CPU)).

% disassembly obtained with:
% aarch64-elf-objdump -b binary -D dump.bin -M aarch64

call_primitive_0_test() ->
    State0 = ?BACKEND:new(?VARIANT, jit_stream_binary, jit_stream_binary:new(0)),
    {State1, ResultReg} = ?BACKEND:call_primitive(State0, 0, [ctx, jit_state]),
    ?assertEqual(r0, ResultReg),
    Stream = ?BACKEND:stream(State1),
    Dump =
        <<
            "   0:	f9400290 	ldr	x16, [x20]\n"
            "   4:	f9000eb6 	str	x22, [x21, #24]\n"
            "   8:	f9002ab7 	str	x23, [x21, #80]\n"
            "   c:	d63f0200 	blr	x16\n"
            "  10:	f9400eb6 	ldr	x22, [x21, #24]\n"
            "  14:	f9402ab7 	ldr	x23, [x21, #80]"
        >>,
    ?assertStream(aarch64, Dump, Stream).

call_primitive_1_test() ->
    State0 = ?BACKEND:new(?VARIANT, jit_stream_binary, jit_stream_binary:new(0)),
    {State1, ResultReg} = ?BACKEND:call_primitive(State0, 1, [ctx, jit_state]),
    ?assertEqual(r0, ResultReg),
    Stream = ?BACKEND:stream(State1),
    Dump =
        <<
            "   0:	f9400690 	ldr	x16, [x20, #8]\n"
            "   4:	a905eab9 	stp	x25, x26, [x21, #88]\n"
            "   8:	a906f2bb 	stp	x27, x28, [x21, #104]\n"
            "   c:	f9000eb6 	str	x22, [x21, #24]\n"
            "  10:	f9002ab7 	str	x23, [x21, #80]\n"
            "  14:	d63f0200 	blr	x16\n"
            "  18:	f9400eb6 	ldr	x22, [x21, #24]\n"
            "  1c:	f9402ab7 	ldr	x23, [x21, #80]\n"
            "  20:	a945eab9 	ldp	x25, x26, [x21, #88]\n"
            "  24:	a946f2bb 	ldp	x27, x28, [x21, #104]"
        >>,
    ?assertStream(aarch64, Dump, Stream).

call_primitive_2_args_test() ->
    State0 = ?BACKEND:new(?VARIANT, jit_stream_binary, jit_stream_binary:new(0)),
    {State1, ResultReg} = ?BACKEND:call_primitive(State0, 2, [ctx, 42, 43, 44]),
    ?assertEqual(r0, ResultReg),
    Stream = ?BACKEND:stream(State1),
    Dump =
        <<
            "   0:	f9400a90 	ldr	x16, [x20, #16]\n"
            "   4:	d2800540 	mov	x0, #0x2a\n"
            "   8:	d2800561 	mov	x1, #0x2b\n"
            "   c:	d2800582 	mov	x2, #0x2c\n"
            "  10:	a905eab9 	stp	x25, x26, [x21, #88]\n"
            "  14:	f9003abc 	str	x28, [x21, #112]\n"
            "  18:	f9000eb6 	str	x22, [x21, #24]\n"
            "  1c:	f9002ab7 	str	x23, [x21, #80]\n"
            "  20:	d63f0200 	blr	x16\n"
            "  24:	f9400eb6 	ldr	x22, [x21, #24]\n"
            "  28:	f9402ab7 	ldr	x23, [x21, #80]"
        >>,
    ?assertStream(aarch64, Dump, Stream).

call_primitive_5_args_test() ->
    State0 = ?BACKEND:new(?VARIANT, jit_stream_binary, jit_stream_binary:new(0)),
    State1 = ?BACKEND:call_primitive_last(State0, ?PRIM_ALLOCATE, [ctx, jit_state, 16, 32, 2]),
    Stream = ?BACKEND:stream(State1),
    Dump =
        <<
            "   0:	f9401687 	ldr	x7, [x20, #40]\n"
            "   4:	d2800200 	mov	x0, #0x10\n"
            "   8:	d2800401 	mov	x1, #0x20\n"
            "   c:	d2800042 	mov	x2, #0x2\n"
            "  10:	a905eab9 	stp	x25, x26, [x21, #88]\n"
            "  14:	f9000eb6 	str	x22, [x21, #24]\n"
            "  18:	f9002ab7 	str	x23, [x21, #80]\n"
            "  1c:	b9001278 	str	w24, [x19, #16]\n"
            "  20:	f9401a7e 	ldr	x30, [x19, #48]\n"
            "  24:	d61f00e0 	br	x7"
        >>,
    ?assertStream(aarch64, Dump, Stream).

call_primitive_6_args_test() ->
    State0 = ?BACKEND:new(?VARIANT, jit_stream_binary, jit_stream_binary:new(0)),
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
            "   0:	aa1903e7 	mov	x7, x25\n"
            "   4:	927ef4e7 	and	x7, x7, #0xfffffffffffffffc\n"
            "   8:	aa1a03e8 	mov	x8, x26\n"
            "   c:	f940ba90 	ldr	x16, [x20, #368]\n"
            "  10:	aa0703e0 	mov	x0, x7\n"
            "  14:	d2800801 	mov	x1, #0x40\n"
            "  18:	d2800102 	mov	x2, #0x8\n"
            "  1c:	aa0803e3 	mov	x3, x8\n"
            "  20:	f9000eb6 	str	x22, [x21, #24]\n"
            "  24:	f9002ab7 	str	x23, [x21, #80]\n"
            "  28:	d63f0200 	blr	x16\n"
            "  2c:	f9400eb6 	ldr	x22, [x21, #24]\n"
            "  30:	f9402ab7 	ldr	x23, [x21, #80]"
        >>,
    ?assertStream(aarch64, Dump, Stream).

move_imported_bif_to_native_register_test() ->
    State0 = ?BACKEND:set_constants_counts(
        ?BACKEND:new(?VARIANT, jit_stream_binary, jit_stream_binary:new(0)),
        ?CONSTANTS_COUNTS
    ),
    {State1, r7} = ?BACKEND:move_imported_bif_to_native_register(State0, 3),
    Stream = ?BACKEND:stream(State1),
    Dump =
        <<
            "   0:	58fa01c7 	ldr	x7, 0xffffffffffff4038"
        >>,
    ?assertStream(aarch64, Dump, Stream).

term_from_float_inline_test() ->
    State0 = ?BACKEND:new(?VARIANT, jit_stream_binary, jit_stream_binary:new(0)),
    {State1, r7} = ?BACKEND:term_from_float_inline(State0, 0),
    Stream = ?BACKEND:stream(State1),
    Dump =
        <<
            "   0:\taa1603e7 \tmov\tx7, x22\n"
            "   4:\td2800b08 \tmov\tx8, #0x58\n"
            "   8:\tf90000e8 \tstr\tx8, [x7]\n"
            "   c:\tf9400e68 \tldr\tx8, [x19, #24]\n"
            "  10:\tf9400108 \tldr\tx8, [x8]\n"
            "  14:\tf90004e8 \tstr\tx8, [x7, #8]\n"
            "  18:\t910042d6 \tadd\tx22, x22, #0x10\n"
            "  1c:\tb27f00e7 \torr\tx7, x7, #0x2"
        >>,
    ?assertStream(aarch64, Dump, Stream).

add_overflow_test() ->
    State0 = ?BACKEND:new(?VARIANT, jit_stream_binary, jit_stream_binary:new(0)),
    {State1, RegA} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
    {State2, RegB} = ?BACKEND:move_to_native_register(State1, {x_reg, 1}),
    State3 = ?BACKEND:add_overflow(State2, RegA, RegB),
    Stream = ?BACKEND:stream(State3),
    Dump =
        <<
            "   0:	aa1903e7 	mov	x7, x25\n"
            "   4:	aa1a03e8 	mov	x8, x26\n"
            "   8:	ab0800e7 	adds	x7, x7, x8"
        >>,
    ?assertStream(aarch64, Dump, Stream).

sub_overflow_test() ->
    State0 = ?BACKEND:new(?VARIANT, jit_stream_binary, jit_stream_binary:new(0)),
    {State1, RegA} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
    {State2, RegB} = ?BACKEND:move_to_native_register(State1, {x_reg, 1}),
    State3 = ?BACKEND:sub_overflow(State2, RegA, RegB),
    Stream = ?BACKEND:stream(State3),
    Dump =
        <<
            "   0:	aa1903e7 	mov	x7, x25\n"
            "   4:	aa1a03e8 	mov	x8, x26\n"
            "   8:	eb0800e7 	subs	x7, x7, x8"
        >>,
    ?assertStream(aarch64, Dump, Stream).

mul_overflow_test() ->
    State0 = ?BACKEND:new(?VARIANT, jit_stream_binary, jit_stream_binary:new(0)),
    {State1, RegA} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
    {State2, RegB} = ?BACKEND:move_to_native_register(State1, {x_reg, 1}),
    State3 = ?BACKEND:mul_overflow(State2, RegA, RegB),
    Stream = ?BACKEND:stream(State3),
    Dump =
        <<
            "   0:	aa1903e7 	mov	x7, x25\n"
            "   4:	aa1a03e8 	mov	x8, x26\n"
            "   8:	9344fce9 	asr	x9, x7, #4\n"
            "   c:	9344fd0a 	asr	x10, x8, #4\n"
            "  10:	9b4a7d2b 	smulh	x11, x9, x10\n"
            "  14:	9b0a7d2a 	mul	x10, x9, x10\n"
            "  18:	d37ced47 	lsl	x7, x10, #4\n"
            "  1c:	937bfd4c 	asr	x12, x10, #59\n"
            "  20:	eb0c017f 	cmp	x11, x12"
        >>,
    ?assertStream(aarch64, Dump, Stream).

if_block_overflow_set_test() ->
    %% overflow_set executes the block when V is set; the patched branch skips
    %% it (b.vc) when overflow is clear.
    State0 = ?BACKEND:new(?VARIANT, jit_stream_binary, jit_stream_binary:new(0)),
    {State1, RegA} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
    {State2, RegB} = ?BACKEND:move_to_native_register(State1, {x_reg, 1}),
    State3 = ?BACKEND:add_overflow(State2, RegA, RegB),
    State4 = ?BACKEND:if_block(State3, overflow_set, fun(BSt0) ->
        ?BACKEND:move_to_vm_register(BSt0, RegA, {x_reg, 2})
    end),
    Stream = ?BACKEND:stream(State4),
    Dump =
        <<
            "   0:	aa1903e7 	mov	x7, x25\n"
            "   4:	aa1a03e8 	mov	x8, x26\n"
            "   8:	ab0800e7 	adds	x7, x7, x8\n"
            "   c:	54000047 	b.vc	0x14\n"
            "  10:	aa0703fb 	mov	x27, x7"
        >>,
    ?assertStream(aarch64, Dump, Stream).

call_primitive_extended_regs_test() ->
    State0 = ?BACKEND:new(?VARIANT, jit_stream_binary, jit_stream_binary:new(0)),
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
    Dump =
        <<
            "   0:	f9404a90 	ldr	x16, [x20, #144]\n"
            "   4:	d2800260 	mov	x0, #0x13\n"
            "   8:	d63f0200 	blr	x16\n"
            "   c:	f9404a90 	ldr	x16, [x20, #144]\n"
            "  10:	f81f0fe0 	str	x0, [sp, #-16]!\n"
            "  14:	d2800280 	mov	x0, #0x14\n"
            "  18:	d63f0200 	blr	x16\n"
            "  1c:	aa0003e7 	mov	x7, x0\n"
            "  20:	f84107e0 	ldr	x0, [sp], #16\n"
            "  24:	f9404a90 	ldr	x16, [x20, #144]\n"
            "  28:	a9bf03e7 	stp	x7, x0, [sp, #-16]!\n"
            "  2c:	d2800260 	mov	x0, #0x13\n"
            "  30:	d63f0200 	blr	x16\n"
            "  34:	aa0003e8 	mov	x8, x0\n"
            "  38:	a8c103e7 	ldp	x7, x0, [sp], #16\n"
            "  3c:	f9403690 	ldr	x16, [x20, #104]\n"
            "  40:	f81f0fe8 	str	x8, [sp, #-16]!\n"
            "  44:	f9400000 	ldr	x0, [x0]\n"
            "  48:	f94000e1 	ldr	x1, [x7]\n"
            "  4c:	a905eab9 	stp	x25, x26, [x21, #88]\n"
            "  50:	a906f2bb 	stp	x27, x28, [x21, #104]\n"
            "  54:	f9000eb6 	str	x22, [x21, #24]\n"
            "  58:	f9002ab7 	str	x23, [x21, #80]\n"
            "  5c:	d63f0200 	blr	x16\n"
            "  60:	f84107e8 	ldr	x8, [sp], #16\n"
            "  64:	f9400eb6 	ldr	x22, [x21, #24]\n"
            "  68:	f9402ab7 	ldr	x23, [x21, #80]\n"
            "  6c:	a945eab9 	ldp	x25, x26, [x21, #88]\n"
            "  70:	a946f2bb 	ldp	x27, x28, [x21, #104]\n"
            "  74:	f9000100 	str	x0, [x8]"
        >>,
    ?assertStream(aarch64, Dump, Stream).

call_primitive_few_free_regs_test() ->
    State0 = ?BACKEND:new(?VARIANT, jit_stream_binary, jit_stream_binary:new(0)),
    {State1, Reg1} = ?BACKEND:move_to_native_register(State0, 1),
    {State2, Reg2} = ?BACKEND:move_to_native_register(State1, 2),
    {State3, Reg3} = ?BACKEND:move_to_native_register(State2, 3),
    {State4, Reg4} = ?BACKEND:move_to_native_register(State3, 4),
    {State5, Reg5} = ?BACKEND:move_to_native_register(State4, 5),
    {State6, ResultReg} = ?BACKEND:call_primitive(State5, ?PRIM_BITSTRING_INSERT_INTEGER, [
        Reg2, Reg1, {free, Reg4}, Reg3, {free, Reg5}
    ]),
    State7 = ?BACKEND:free_native_registers(State6, [ResultReg, Reg2, Reg1, Reg3]),
    ?BACKEND:assert_all_native_free(State7),
    Stream = ?BACKEND:stream(State7),
    Dump = <<
        "   0:	d2800027 	mov	x7, #0x1\n"
        "   4:	d2800048 	mov	x8, #0x2\n"
        "   8:	d2800069 	mov	x9, #0x3\n"
        "   c:	d280008a 	mov	x10, #0x4\n"
        "  10:	d28000ab 	mov	x11, #0x5\n"
        "  14:	f940e690 	ldr	x16, [x20, #456]\n"
        "  18:	a9bf23e7 	stp	x7, x8, [sp, #-16]!\n"
        "  1c:	f81f0fe9 	str	x9, [sp, #-16]!\n"
        "  20:	aa0803e0 	mov	x0, x8\n"
        "  24:	aa0703e1 	mov	x1, x7\n"
        "  28:	aa0a03e2 	mov	x2, x10\n"
        "  2c:	aa0903e3 	mov	x3, x9\n"
        "  30:	aa0b03e4 	mov	x4, x11\n"
        "  34:	f9000eb6 	str	x22, [x21, #24]\n"
        "  38:	f9002ab7 	str	x23, [x21, #80]\n"
        "  3c:	d63f0200 	blr	x16\n"
        "  40:	f84107e9 	ldr	x9, [sp], #16\n"
        "  44:	a8c123e7 	ldp	x7, x8, [sp], #16\n"
        "  48:	f9400eb6 	ldr	x22, [x21, #24]\n"
        "  4c:	f9402ab7 	ldr	x23, [x21, #80]"
    >>,
    ?assertStream(aarch64, Dump, Stream).

call_ext_only_test() ->
    State0 = ?BACKEND:new(?VARIANT, jit_stream_binary, jit_stream_binary:new(0)),
    State1 = ?BACKEND:decrement_reductions_and_maybe_schedule_next(State0, 2#1),
    State2 = ?BACKEND:call_primitive_last(State1, ?PRIM_CALL_EXT, [ctx, jit_state, offset, 2, 2, -1]),
    Stream = ?BACKEND:stream(State2),
    Dump = <<
        "   0:	f1000718 	subs	x24, x24, #0x1\n"
        "   4:	54000161 	b.ne	0x30\n"
        "   8:	10000147 	adr	x7, 0x30\n"
        "   c:	f9000667 	str	x7, [x19, #8]\n"
        "  10:	f9400a87 	ldr	x7, [x20, #16]\n"
        "  14:	d2800020 	mov	x0, #0x1\n"
        "  18:	f9002eb9 	str	x25, [x21, #88]\n"
        "  1c:	f9000eb6 	str	x22, [x21, #24]\n"
        "  20:	f9002ab7 	str	x23, [x21, #80]\n"
        "  24:	b9001278 	str	w24, [x19, #16]\n"
        "  28:	f9401a7e 	ldr	x30, [x19, #48]\n"
        "  2c:	d61f00e0 	br	x7\n"
        "  30:	f9401287 	ldr	x7, [x20, #32]\n"
        "  34:	58fffd20 	ldr	x0, 0xffffffffffffffd8\n"
        "  38:	10ffffe1 	adr	x1, 0x34\n"
        "  3c:	d2800042 	mov	x2, #0x2\n"
        "  40:	aa0203e3 	mov	x3, x2\n"
        "  44:	92800004 	mov	x4, #0xffffffffffffffff\n"
        "  48:	a905eab9 	stp	x25, x26, [x21, #88]\n"
        "  4c:	a906f2bb 	stp	x27, x28, [x21, #104]\n"
        "  50:	f9000eb6 	str	x22, [x21, #24]\n"
        "  54:	f9002ab7 	str	x23, [x21, #80]\n"
        "  58:	b9001278 	str	w24, [x19, #16]\n"
        "  5c:	f9401a7e 	ldr	x30, [x19, #48]\n"
        "  60:	d61f00e0 	br	x7"
    >>,
    ?assertStream(aarch64, Dump, Stream).

call_primitive_last_5_args_test() ->
    State0 = ?BACKEND:new(?VARIANT, jit_stream_binary, jit_stream_binary:new(0)),
    {State1, RegA} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
    State2 = ?BACKEND:call_primitive_last(State1, ?PRIM_RAISE_ERROR_TUPLE, [
        ctx, jit_state, offset, ?CASE_CLAUSE_ATOM, {free, RegA}
    ]),
    Stream = ?BACKEND:stream(State2),
    Dump = <<
        "   0:	aa1903e7 	mov	x7, x25\n"
        "   4:	f9404e88 	ldr	x8, [x20, #152]\n"
        "   8:	10000000 	adr	x0, 0x8\n"
        "   c:	d2805961 	mov	x1, #0x2cb\n"
        "  10:	aa0703e2 	mov	x2, x7\n"
        "  14:	f9000eb6 	str	x22, [x21, #24]\n"
        "  18:	f9002ab7 	str	x23, [x21, #80]\n"
        "  1c:	b9001278 	str	w24, [x19, #16]\n"
        "  20:	f9401a7e 	ldr	x30, [x19, #48]\n"
        "  24:	d61f0100 	br	x8"
    >>,
    ?assertStream(aarch64, Dump, Stream).

call_ext_last_test() ->
    State0 = ?BACKEND:new(?VARIANT, jit_stream_binary, jit_stream_binary:new(0)),
    State1 = ?BACKEND:decrement_reductions_and_maybe_schedule_next(State0, 2#1),
    State2 = ?BACKEND:call_primitive_last(State1, ?PRIM_CALL_EXT, [ctx, jit_state, offset, 2, 2, 10]),
    Stream = ?BACKEND:stream(State2),
    Dump = <<
        "   0:	f1000718 	subs	x24, x24, #0x1\n"
        "   4:	54000161 	b.ne	0x30\n"
        "   8:	10000147 	adr	x7, 0x30\n"
        "   c:	f9000667 	str	x7, [x19, #8]\n"
        "  10:	f9400a87 	ldr	x7, [x20, #16]\n"
        "  14:	d2800020 	mov	x0, #0x1\n"
        "  18:	f9002eb9 	str	x25, [x21, #88]\n"
        "  1c:	f9000eb6 	str	x22, [x21, #24]\n"
        "  20:	f9002ab7 	str	x23, [x21, #80]\n"
        "  24:	b9001278 	str	w24, [x19, #16]\n"
        "  28:	f9401a7e 	ldr	x30, [x19, #48]\n"
        "  2c:	d61f00e0 	br	x7\n"
        "  30:	f9401287 	ldr	x7, [x20, #32]\n"
        "  34:	58fffd20 	ldr	x0, 0xffffffffffffffd8\n"
        "  38:	10ffffe1 	adr	x1, 0x34\n"
        "  3c:	d2800042 	mov	x2, #0x2\n"
        "  40:	aa0203e3 	mov	x3, x2\n"
        "  44:	d2800144 	mov	x4, #0xa\n"
        "  48:	a905eab9 	stp	x25, x26, [x21, #88]\n"
        "  4c:	a906f2bb 	stp	x27, x28, [x21, #104]\n"
        "  50:	f9000eb6 	str	x22, [x21, #24]\n"
        "  54:	f9002ab7 	str	x23, [x21, #80]\n"
        "  58:	b9001278 	str	w24, [x19, #16]\n"
        "  5c:	f9401a7e 	ldr	x30, [x19, #48]\n"
        "  60:	d61f00e0 	br	x7"
    >>,
    ?assertStream(aarch64, Dump, Stream).

call_primitive_last_test() ->
    State0 = ?BACKEND:new(?VARIANT, jit_stream_binary, jit_stream_binary:new(0)),
    State1 = ?BACKEND:call_primitive_last(State0, 0, [ctx, jit_state, 42]),
    Stream = ?BACKEND:stream(State1),
    Dump =
        <<
            "   0:	f9400287 	ldr	x7, [x20]\n"
            "   4:	d2800540 	mov	x0, #0x2a\n"
            "   8:	f9000eb6 	str	x22, [x21, #24]\n"
            "   c:	f9002ab7 	str	x23, [x21, #80]\n"
            "  10:	b9001278 	str	w24, [x19, #16]\n"
            "  14:	f9401a7e 	ldr	x30, [x19, #48]\n"
            "  18:	d61f00e0 	br	x7"
        >>,
    ?assertStream(aarch64, Dump, Stream).

%% The gc_bif func pointer is resolved inline rather than via the
%% PRIM_GET_IMPORTED_GCBIF primitive call: an inline extended-register
%% emptiness check (calling PRIM_TRIM_LIVE_REGS only when non-empty) followed
%% by module->imported_funcs[Bif]->bif0_ptr loads.
move_imported_gcbif_to_native_register_test() ->
    State0 = ?BACKEND:set_constants_counts(
        ?BACKEND:new(?VARIANT, jit_stream_binary, jit_stream_binary:new(0)),
        ?CONSTANTS_COUNTS
    ),
    {State1, r7} = ?BACKEND:move_imported_gcbif_to_native_register(State0, 2, 5),
    Stream = ?BACKEND:stream(State1),
    Dump =
        <<
            "   0:	9103e2a7 	add	x7, x21, #0xf8\n"
            "   4:	f94000e8 	ldr	x8, [x7]\n"
            "   8:	eb07011f 	cmp	x8, x7\n"
            "   c:	54000080 	b.eq	0x1c\n"
            "  10:	f9401e90 	ldr	x16, [x20, #56]\n"
            "  14:	d2800040 	mov	x0, #0x2\n"
            "  18:	d63f0200 	blr	x16\n"
            "  1c:	58fa0367 	ldr	x7, 0xffffffffffff4088"
        >>,
    ?assertStream(aarch64, Dump, Stream).

%% A compile-time float constant is stored into fr[1] as its raw IEEE-754
%% bits: load the bits, load the fr array base (ctx->fr), store.
move_float_to_fp_reg_test() ->
    State0 = ?BACKEND:new(?VARIANT, jit_stream_binary, jit_stream_binary:new(0)),
    State1 = ?BACKEND:move_float_to_fp_reg(State0, 4.0, 1),
    Stream = ?BACKEND:stream(State1),
    Dump = <<
        "   0:	d2e80207 	mov	x7, #0x4010000000000000\n"
        "   4:	f9400e68 	ldr	x8, [x19, #24]\n"
        "   8:	f9000507 	str	x7, [x8, #8]"
    >>,
    ?assertStream(aarch64, Dump, Stream).

unreachable_test_state() ->
    ?BACKEND:new(?VARIANT, jit_stream_binary, jit_stream_binary:new(0)).

setup_cached_x_reg0(State0) ->
    {State1, CondReg} = ?BACKEND:move_to_native_register(State0, 1),
    {State2, CachedReg} = ?BACKEND:move_to_native_register(State1, {x_reg, 0}),
    {?BACKEND:free_native_registers(State2, [CachedReg]), CondReg}.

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
        "   0:	d2800027 	mov	x7, #0x1\n"
        "   4:	aa1903e8 	mov	x8, x25\n"
        "   8:	b50000e7 	cbnz	x7, 0x24\n"
        "   c:	f9400287 	ldr	x7, [x20]\n"
        "  10:	f9000eb6 	str	x22, [x21, #24]\n"
        "  14:	f9002ab7 	str	x23, [x21, #80]\n"
        "  18:	b9001278 	str	w24, [x19, #16]\n"
        "  1c:	f9401a7e 	ldr	x30, [x19, #48]\n"
        "  20:	d61f00e0 	br	x7"
    >>,
    ?assertStream(aarch64, Dump, Stream).

jump_to_label_if_block_preserves_cache_test() ->
    State0 = terminal_if_preserves_cached_x_reg0(unreachable_test_state(), fun(BSt0) ->
        ?BACKEND:jump_to_label(BSt0, 42)
    end),
    Stream = ?BACKEND:stream(State0),
    Dump = <<
        "   0:	d2800027 	mov	x7, #0x1\n"
        "   4:	aa1903e8 	mov	x8, x25\n"
        "   8:	b5000047 	cbnz	x7, 0x10\n"
        "   c:	14000000 	b	0xc"
    >>,
    ?assertStream(aarch64, Dump, Stream).

jump_to_offset_if_block_preserves_cache_test() ->
    State0 = terminal_if_preserves_cached_x_reg0(unreachable_test_state(), fun(BSt0) ->
        ?BACKEND:jump_to_offset(BSt0, 16#100)
    end),
    Stream = ?BACKEND:stream(State0),
    Dump = <<
        "   0:	d2800027 	mov	x7, #0x1\n"
        "   4:	aa1903e8 	mov	x8, x25\n"
        "   8:	b5000047 	cbnz	x7, 0x10\n"
        "   c:	1400003d 	b	0x100"
    >>,
    ?assertStream(aarch64, Dump, Stream).

move_array_element_x_reg_invalidates_vm_loc_cache_test() ->
    State0 = ?BACKEND:new(?VARIANT, jit_stream_binary, jit_stream_binary:new(0)),
    {State1, r7} = ?BACKEND:move_to_native_register(State0, {x_reg, 5}),
    {State2, r8} = ?BACKEND:move_to_native_register(State1, {x_reg, 0}),
    State3 = ?BACKEND:move_array_element(State2, r8, 0, {x_reg, 5}),
    {State4, _Reg} = ?BACKEND:move_to_native_register(State3, {x_reg, 5}),
    Stream = ?BACKEND:stream(State4),
    Dump = <<
        "   0:	f94042a7 	ldr	x7, [x21, #128]\n"
        "   4:	aa1903e8 	mov	x8, x25\n"
        "   8:	f9400109 	ldr	x9, [x8]\n"
        "   c:	f90042a9 	str	x9, [x21, #128]"
    >>,
    ?assertStream(aarch64, Dump, Stream).

%% The hp/e reload must sit past the untagged early-out: an untagged result is
%% another Context and this one may already have been freed by the primitive.
call_primitive_direct_reloads_after_early_out_test() ->
    State0 = ?BACKEND:new(?VARIANT, jit_stream_binary, jit_stream_binary:new(0)),
    State1 = ?BACKEND:call_primitive_direct(State0, ?PRIM_RETURN_DIRECT, [ctx, jit_state]),
    Stream = ?BACKEND:stream(State1),
    Dump =
        <<
            "   0:	b9001278 	str	w24, [x19, #16]\n"
            "   4:	f9418e90 	ldr	x16, [x20, #792]\n"
            "   8:	f9002eb9 	str	x25, [x21, #88]\n"
            "   c:	f9000eb6 	str	x22, [x21, #24]\n"
            "  10:	f9002ab7 	str	x23, [x21, #80]\n"
            "  14:	d63f0200 	blr	x16\n"
            "  18:	37000060 	tbnz	w0, #0, 0x24\n"
            "  1c:	f9401a7e 	ldr	x30, [x19, #48]\n"
            "  20:	d65f03c0 	ret\n"
            "  24:	f9400eb6 	ldr	x22, [x21, #24]\n"
            "  28:	f9402ab7 	ldr	x23, [x21, #80]\n"
            "  2c:	a945eab9 	ldp	x25, x26, [x21, #88]\n"
            "  30:	a946f2bb 	ldp	x27, x28, [x21, #104]\n"
            "  34:	927ef400 	and	x0, x0, #0xfffffffffffffffc\n"
            "  38:	f94072be 	ldr	x30, [x21, #224]\n"
            "  3c:	d61f0000 	br	x0"
        >>,
    ?assertStream(aarch64, Dump, Stream).

return_if_not_equal_to_ctx_test_() ->
    {setup,
        fun() ->
            ?BACKEND:new(?VARIANT, jit_stream_binary, jit_stream_binary:new(0))
        end,
        fun(State0) ->
            [
                ?_test(begin
                    {State1, ResultReg} = ?BACKEND:call_primitive(
                        State0, ?PRIM_PROCESS_SIGNAL_MESSAGES, [
                            ctx, jit_state
                        ]
                    ),
                    ?assertEqual(r0, ResultReg),
                    State2 = ?BACKEND:return_if_not_equal_to_ctx(State1, {free, ResultReg}),
                    Stream = ?BACKEND:stream(State2),
                    Dump =
                        <<
                            "   0:	f9405690 	ldr	x16, [x20, #168]\n"
                            "   4:	58fffea0 	ldr	x0, 0xffffffffffffffd8\n"
                            "   8:	a905eab9 	stp	x25, x26, [x21, #88]\n"
                            "   c:	a906f2bb 	stp	x27, x28, [x21, #104]\n"
                            "  10:	f9000eb6 	str	x22, [x21, #24]\n"
                            "  14:	f9002ab7 	str	x23, [x21, #80]\n"
                            "  18:	d63f0200 	blr	x16\n"
                            "  1c:	eb15001f 	cmp	x0, x21\n"
                            "  20:	54000060 	b.eq	0x2c\n"
                            "  24:	f9401a7e 	ldr	x30, [x19, #48]\n"
                            "  28:	d65f03c0 	ret\n"
                            "  2c:	f9400eb6 	ldr	x22, [x21, #24]\n"
                            "  30:	f9402ab7 	ldr	x23, [x21, #80]\n"
                            "  34:	a945eab9 	ldp	x25, x26, [x21, #88]\n"
                            "  38:	a946f2bb 	ldp	x27, x28, [x21, #104]"
                        >>,
                    ?assertStream(aarch64, Dump, Stream)
                end),
                ?_test(begin
                    {State1, ResultReg} = ?BACKEND:call_primitive(
                        State0, ?PRIM_PROCESS_SIGNAL_MESSAGES, [
                            ctx, jit_state
                        ]
                    ),
                    ?assertEqual(r0, ResultReg),
                    {State2, OtherReg} = ?BACKEND:copy_to_native_register(State1, ResultReg),
                    ?assertEqual(r7, OtherReg),
                    State3 = ?BACKEND:return_if_not_equal_to_ctx(State2, {free, OtherReg}),
                    Stream = ?BACKEND:stream(State3),
                    Dump =
                        <<
                            "   0:	f9405690 	ldr	x16, [x20, #168]\n"
                            "   4:	58fffea0 	ldr	x0, 0xffffffffffffffd8\n"
                            "   8:	a905eab9 	stp	x25, x26, [x21, #88]\n"
                            "   c:	a906f2bb 	stp	x27, x28, [x21, #104]\n"
                            "  10:	f9000eb6 	str	x22, [x21, #24]\n"
                            "  14:	f9002ab7 	str	x23, [x21, #80]\n"
                            "  18:	d63f0200 	blr	x16\n"
                            "  1c:	aa0003e7 	mov	x7, x0\n"
                            "  20:	eb1500ff 	cmp	x7, x21\n"
                            "  24:	54000080 	b.eq	0x34\n"
                            "  28:	aa0703e0 	mov	x0, x7\n"
                            "  2c:	f9401a7e 	ldr	x30, [x19, #48]\n"
                            "  30:	d65f03c0 	ret\n"
                            "  34:	f9400eb6 	ldr	x22, [x21, #24]\n"
                            "  38:	f9402ab7 	ldr	x23, [x21, #80]\n"
                            "  3c:	a945eab9 	ldp	x25, x26, [x21, #88]\n"
                            "  40:	a946f2bb 	ldp	x27, x28, [x21, #104]"
                        >>,
                    ?assertStream(aarch64, Dump, Stream)
                end)
            ]
        end}.

move_to_cp_test() ->
    State0 = ?BACKEND:new(?VARIANT, jit_stream_binary, jit_stream_binary:new(0)),
    State1 = ?BACKEND:move_to_cp(State0, {y_reg, 0}),
    Stream = ?BACKEND:stream(State1),
    %% BaseReg (x7) keeps y_regs_base reserved for a follow-up increment_sp.
    %% ValReg (x8) is the temp used to load y[0] and store it to CP.
    Dump =
        <<
            "   0:	f94002fe 	ldr	x30, [x23]"
        >>,
    ?assertStream(aarch64, Dump, Stream).

increment_sp_test() ->
    State0 = ?BACKEND:new(?VARIANT, jit_stream_binary, jit_stream_binary:new(0)),
    State1 = ?BACKEND:increment_sp(State0, 7),
    Stream = ?BACKEND:stream(State1),
    Dump =
        <<
            "   0:	9100e2f7 	add	x23, x23, #0x38"
        >>,
    ?assertStream(aarch64, Dump, Stream).

if_block_test_() ->
    {setup,
        fun() ->
            State0 = ?BACKEND:new(?VARIANT, jit_stream_binary, jit_stream_binary:new(0)),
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
                        "   0:	aa1903e7 	mov	x7, x25\n"
                        "   4:	aa1a03e8 	mov	x8, x26\n"
                        "   8:	b6f80047 	tbz	x7, #63, 0x10\n"
                        "   c:	91000908 	add	x8, x8, #0x2"
                    >>,
                    ?assertStream(aarch64, Dump, Stream),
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
                        "   0:	aa1903e7 	mov	x7, x25\n"
                        "   4:	aa1a03e8 	mov	x8, x26\n"
                        "   8:	eb0800ff 	cmp	x7, x8\n"
                        "   c:	5400004a 	b.ge	0x14\n"
                        "  10:	91000908 	add	x8, x8, #0x2"
                    >>,
                    ?assertStream(aarch64, Dump, Stream),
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
                        "   0:	aa1903e7 	mov	x7, x25\n"
                        "   4:	aa1a03e8 	mov	x8, x26\n"
                        "   8:	b5000047 	cbnz	x7, 0x10\n"
                        "   c:	91000908 	add	x8, x8, #0x2"
                    >>,
                    ?assertStream(aarch64, Dump, Stream),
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
                        "   0:	aa1903e7 	mov	x7, x25\n"
                        "   4:	aa1a03e8 	mov	x8, x26\n"
                        "   8:	b5000047 	cbnz	x7, 0x10\n"
                        "   c:	91000908 	add	x8, x8, #0x2"
                    >>,
                    ?assertStream(aarch64, Dump, Stream),
                    ?assertEqual([RegB], ?BACKEND:used_regs(State1))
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
                        "   0:	aa1903e7 	mov	x7, x25\n"
                        "   4:	aa1a03e8 	mov	x8, x26\n"
                        "   8:	35000047 	cbnz	w7, 0x10\n"
                        "   c:	91000908 	add	x8, x8, #0x2"
                    >>,
                    ?assertStream(aarch64, Dump, Stream),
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
                        "   0:	aa1903e7 	mov	x7, x25\n"
                        "   4:	aa1a03e8 	mov	x8, x26\n"
                        "   8:	35000047 	cbnz	w7, 0x10\n"
                        "   c:	91000908 	add	x8, x8, #0x2"
                    >>,
                    ?assertStream(aarch64, Dump, Stream),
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
                        "   0:	aa1903e7 	mov	x7, x25\n"
                        "   4:	aa1a03e8 	mov	x8, x26\n"
                        "   8:	b4000047 	cbz	x7, 0x10\n"
                        "   c:	91000908 	add	x8, x8, #0x2"
                    >>,
                    ?assertStream(aarch64, Dump, Stream),
                    ?assertEqual([RegA, RegB], ?BACKEND:used_regs(State1))
                end),
                ?_test(begin
                    State1 = ?BACKEND:if_block(
                        State0,
                        {{free, RegA}, '!=', 0},
                        fun(BSt0) ->
                            ?BACKEND:add(BSt0, RegB, 2)
                        end
                    ),
                    Stream = ?BACKEND:stream(State1),
                    Dump = <<
                        "   0:	aa1903e7 	mov	x7, x25\n"
                        "   4:	aa1a03e8 	mov	x8, x26\n"
                        "   8:	b4000047 	cbz	x7, 0x10\n"
                        "   c:	91000908 	add	x8, x8, #0x2"
                    >>,
                    ?assertStream(aarch64, Dump, Stream),
                    ?assertEqual([RegB], ?BACKEND:used_regs(State1))
                end),
                ?_test(begin
                    State1 = ?BACKEND:if_block(
                        State0,
                        {'(int)', RegA, '!=', 0},
                        fun(BSt0) ->
                            ?BACKEND:add(BSt0, RegB, 2)
                        end
                    ),
                    Stream = ?BACKEND:stream(State1),
                    Dump = <<
                        "   0:	aa1903e7 	mov	x7, x25\n"
                        "   4:	aa1a03e8 	mov	x8, x26\n"
                        "   8:	34000047 	cbz	w7, 0x10\n"
                        "   c:	91000908 	add	x8, x8, #0x2"
                    >>,
                    ?assertStream(aarch64, Dump, Stream),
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
                        "   0:	aa1903e7 	mov	x7, x25\n"
                        "   4:	aa1a03e8 	mov	x8, x26\n"
                        "   8:	34000047 	cbz	w7, 0x10\n"
                        "   c:	91000908 	add	x8, x8, #0x2"
                    >>,
                    ?assertStream(aarch64, Dump, Stream),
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
                        "   0:	aa1903e7 	mov	x7, x25\n"
                        "   4:	aa1a03e8 	mov	x8, x26\n"
                        "   8:	f100ecff 	cmp	x7, #0x3b\n"
                        "   c:	54000040 	b.eq	0x14\n"
                        "  10:	91000908 	add	x8, x8, #0x2"
                    >>,
                    ?assertStream(aarch64, Dump, Stream),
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
                        "   0:	aa1903e7 	mov	x7, x25\n"
                        "   4:	aa1a03e8 	mov	x8, x26\n"
                        "   8:	f100ecff 	cmp	x7, #0x3b\n"
                        "   c:	54000040 	b.eq	0x14\n"
                        "  10:	91000908 	add	x8, x8, #0x2"
                    >>,
                    ?assertStream(aarch64, Dump, Stream),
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
                        "   0:	aa1903e7 	mov	x7, x25\n"
                        "   4:	aa1a03e8 	mov	x8, x26\n"
                        "   8:	7100a8ff 	cmp	w7, #0x2a\n"
                        "   c:	54000040 	b.eq	0x14\n"
                        "  10:	91000908 	add	x8, x8, #0x2"
                    >>,
                    ?assertStream(aarch64, Dump, Stream),
                    ?assertEqual([RegA, RegB], ?BACKEND:used_regs(State1))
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
                        "   0:	aa1903e7 	mov	x7, x25\n"
                        "   4:	aa1a03e8 	mov	x8, x26\n"
                        "   8:	7100a8ff 	cmp	w7, #0x2a\n"
                        "   c:	54000040 	b.eq	0x14\n"
                        "  10:	91000908 	add	x8, x8, #0x2"
                    >>,
                    ?assertStream(aarch64, Dump, Stream),
                    ?assertEqual([RegB], ?BACKEND:used_regs(State1))
                end),
                %% register right-hand side: emitted by OP_IS_FUNCTION2 when the
                %% arity is a typed integer register (e.g. is_function(F, N))
                ?_test(begin
                    State1 = ?BACKEND:if_block(
                        State0,
                        {'(int)', RegA, '!=', RegB},
                        fun(BSt0) ->
                            ?BACKEND:add(BSt0, RegB, 2)
                        end
                    ),
                    Stream = ?BACKEND:stream(State1),
                    Dump = <<
                        "   0:	aa1903e7 	mov	x7, x25\n"
                        "   4:	aa1a03e8 	mov	x8, x26\n"
                        "   8:	6b0800ff 	cmp	w7, w8\n"
                        "   c:	54000040 	b.eq	0x14\n"
                        "  10:	91000908 	add	x8, x8, #0x2"
                    >>,
                    ?assertStream(aarch64, Dump, Stream),
                    ?assertEqual([RegA, RegB], ?BACKEND:used_regs(State1))
                end),
                ?_test(begin
                    State1 = ?BACKEND:if_block(
                        State0,
                        {'(int)', {free, RegA}, '!=', RegB},
                        fun(BSt0) ->
                            ?BACKEND:add(BSt0, RegB, 2)
                        end
                    ),
                    Stream = ?BACKEND:stream(State1),
                    Dump = <<
                        "   0:	aa1903e7 	mov	x7, x25\n"
                        "   4:	aa1a03e8 	mov	x8, x26\n"
                        "   8:	6b0800ff 	cmp	w7, w8\n"
                        "   c:	54000040 	b.eq	0x14\n"
                        "  10:	91000908 	add	x8, x8, #0x2"
                    >>,
                    ?assertStream(aarch64, Dump, Stream),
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
                        "   0:	aa1903e7 	mov	x7, x25\n"
                        "   4:	aa1a03e8 	mov	x8, x26\n"
                        "   8:	f100ecff 	cmp	x7, #0x3b\n"
                        "   c:	54000041 	b.ne	0x14\n"
                        "  10:	91000908 	add	x8, x8, #0x2"
                    >>,
                    ?assertStream(aarch64, Dump, Stream),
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
                        "   0:	aa1903e7 	mov	x7, x25\n"
                        "   4:	aa1a03e8 	mov	x8, x26\n"
                        "   8:	f100ecff 	cmp	x7, #0x3b\n"
                        "   c:	54000041 	b.ne	0x14\n"
                        "  10:	91000908 	add	x8, x8, #0x2"
                    >>,
                    ?assertStream(aarch64, Dump, Stream),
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
                        "   0:	aa1903e7 	mov	x7, x25\n"
                        "   4:	aa1a03e8 	mov	x8, x26\n"
                        "   8:	7100a8ff 	cmp	w7, #0x2a\n"
                        "   c:	54000041 	b.ne	0x14\n"
                        "  10:	91000908 	add	x8, x8, #0x2"
                    >>,
                    ?assertStream(aarch64, Dump, Stream),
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
                        "   0:	aa1903e7 	mov	x7, x25\n"
                        "   4:	aa1a03e8 	mov	x8, x26\n"
                        "   8:	7100a8ff 	cmp	w7, #0x2a\n"
                        "   c:	54000041 	b.ne	0x14\n"
                        "  10:	91000908 	add	x8, x8, #0x2"
                    >>,
                    ?assertStream(aarch64, Dump, Stream),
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
                        "   0:	aa1903e7 	mov	x7, x25\n"
                        "   4:	aa1a03e8 	mov	x8, x26\n"
                        "   8:	37000047 	tbnz	w7, #0, 0x10\n"
                        "   c:	91000908 	add	x8, x8, #0x2"
                    >>,
                    ?assertStream(aarch64, Dump, Stream),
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
                        "   0:	aa1903e7 	mov	x7, x25\n"
                        "   4:	aa1a03e8 	mov	x8, x26\n"
                        "   8:	37000047 	tbnz	w7, #0, 0x10\n"
                        "   c:	91000908 	add	x8, x8, #0x2"
                    >>,
                    ?assertStream(aarch64, Dump, Stream),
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
                        "   0:	aa1903e7 	mov	x7, x25\n"
                        "   4:	aa1a03e8 	mov	x8, x26\n"
                        "   8:	36000047 	tbz	w7, #0, 0x10\n"
                        "   c:	91000908 	add	x8, x8, #0x2"
                    >>,
                    ?assertStream(aarch64, Dump, Stream),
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
                        "   0:	aa1903e7 	mov	x7, x25\n"
                        "   4:	aa1a03e8 	mov	x8, x26\n"
                        "   8:	36000047 	tbz	w7, #0, 0x10\n"
                        "   c:	91000908 	add	x8, x8, #0x2"
                    >>,
                    ?assertStream(aarch64, Dump, Stream),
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
                        "   0:	aa1903e7 	mov	x7, x25\n"
                        "   4:	aa1a03e8 	mov	x8, x26\n"
                        "   8:	f24008ff 	tst	x7, #0x7\n"
                        "   c:	54000040 	b.eq	0x14\n"
                        "  10:	91000908 	add	x8, x8, #0x2"
                    >>,
                    ?assertStream(aarch64, Dump, Stream),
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
                        "   0:	aa1903e7 	mov	x7, x25\n"
                        "   4:	aa1a03e8 	mov	x8, x26\n"
                        "   8:	d28000a9 	mov	x9, #0x5\n"
                        "   c:	ea0900ff 	tst	x7, x9\n"
                        "  10:	54000040 	b.eq	0x18\n"
                        "  14:	91000908 	add	x8, x8, #0x2"
                    >>,
                    ?assertStream(aarch64, Dump, Stream),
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
                        "   0:	aa1903e7 	mov	x7, x25\n"
                        "   4:	aa1a03e8 	mov	x8, x26\n"
                        "   8:	f24008ff 	tst	x7, #0x7\n"
                        "   c:	54000040 	b.eq	0x14\n"
                        "  10:	91000908 	add	x8, x8, #0x2"
                    >>,
                    ?assertStream(aarch64, Dump, Stream),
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
                        "   0:	aa1903e7 	mov	x7, x25\n"
                        "   4:	aa1a03e8 	mov	x8, x26\n"
                        "   8:	92400ce9 	and	x9, x7, #0xf\n"
                        "   c:	f1003d3f 	cmp	x9, #0xf\n"
                        "  10:	54000040 	b.eq	0x18\n"
                        "  14:	91000908 	add	x8, x8, #0x2"
                    >>,
                    ?assertStream(aarch64, Dump, Stream),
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
                        "   0:	aa1903e7 	mov	x7, x25\n"
                        "   4:	aa1a03e8 	mov	x8, x26\n"
                        "   8:	92400cf0 	and	x16, x7, #0xf\n"
                        "   c:	f1003e1f 	cmp	x16, #0xf\n"
                        "  10:	54000040 	b.eq	0x18\n"
                        "  14:	91000908 	add	x8, x8, #0x2"
                    >>,
                    ?assertStream(aarch64, Dump, Stream),
                    ?assertEqual([RegB], ?BACKEND:used_regs(State1))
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
                        "   0:	aa1903e7 	mov	x7, x25\n"
                        "   4:	aa1a03e8 	mov	x8, x26\n"
                        "   8:	f10190ff 	cmp	x7, #0x64\n"
                        "   c:	5400004d 	b.le	0x14\n"
                        "  10:	91000908 	add	x8, x8, #0x2"
                    >>,
                    ?assertStream(aarch64, Dump, Stream),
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
                        "   0:	aa1903e7 	mov	x7, x25\n"
                        "   4:	aa1a03e8 	mov	x8, x26\n"
                        "   8:	f10190ff 	cmp	x7, #0x64\n"
                        "   c:	5400004d 	b.le	0x14\n"
                        "  10:	91000908 	add	x8, x8, #0x2"
                    >>,
                    ?assertStream(aarch64, Dump, Stream),
                    ?assertEqual([RegB], ?BACKEND:used_regs(State1))
                end),
                ?_test(begin
                    State1 = ?BACKEND:if_block(
                        State0,
                        {RegA, '<', 100},
                        fun(BSt0) ->
                            ?BACKEND:add(BSt0, RegB, 2)
                        end
                    ),
                    Stream = ?BACKEND:stream(State1),
                    Dump = <<
                        "   0:	aa1903e7 	mov	x7, x25\n"
                        "   4:	aa1a03e8 	mov	x8, x26\n"
                        "   8:	f10190ff 	cmp	x7, #0x64\n"
                        "   c:	5400004a 	b.ge	0x14\n"
                        "  10:	91000908 	add	x8, x8, #0x2"
                    >>,
                    ?assertStream(aarch64, Dump, Stream),
                    ?assertEqual([RegA, RegB], ?BACKEND:used_regs(State1))
                end),
                ?_test(begin
                    State1 = ?BACKEND:if_block(
                        State0,
                        {{free, RegA}, '<', 100},
                        fun(BSt0) ->
                            ?BACKEND:add(BSt0, RegB, 2)
                        end
                    ),
                    Stream = ?BACKEND:stream(State1),
                    Dump = <<
                        "   0:	aa1903e7 	mov	x7, x25\n"
                        "   4:	aa1a03e8 	mov	x8, x26\n"
                        "   8:	f10190ff 	cmp	x7, #0x64\n"
                        "   c:	5400004a 	b.ge	0x14\n"
                        "  10:	91000908 	add	x8, x8, #0x2"
                    >>,
                    ?assertStream(aarch64, Dump, Stream),
                    ?assertEqual([RegB], ?BACKEND:used_regs(State1))
                end)
            ]
        end}.

if_else_block_test() ->
    State0 = ?BACKEND:new(?VARIANT, jit_stream_binary, jit_stream_binary:new(0)),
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
            "   0:	aa1903e7 	mov	x7, x25\n"
            "   4:	aa1a03e8 	mov	x8, x26\n"
            "   8:	f100ecff 	cmp	x7, #0x3b\n"
            "   c:	54000061 	b.ne	0x18\n"
            "  10:	91000908 	add	x8, x8, #0x2\n"
            "  14:	14000002 	b	0x1c\n"
            "  18:	91001108 	add	x8, x8, #0x4"
        >>,
    ?assertStream(aarch64, Dump, Stream).

shift_right_test_() ->
    [
        ?_test(begin
            State0 = ?BACKEND:new(?VARIANT, jit_stream_binary, jit_stream_binary:new(0)),
            {State1, Reg} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
            {State2, Reg} = ?BACKEND:shift_right(State1, {free, Reg}, 3),
            Stream = ?BACKEND:stream(State2),
            Dump =
                <<
                    "   0:	aa1903e7 	mov	x7, x25\n"
                    "   4:	d343fce7 	lsr	x7, x7, #3"
                >>,
            ?assertStream(aarch64, Dump, Stream)
        end),
        ?_test(begin
            State0 = ?BACKEND:new(?VARIANT, jit_stream_binary, jit_stream_binary:new(0)),
            {State1, Reg} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
            {State2, OtherReg} = ?BACKEND:shift_right(State1, Reg, 3),
            ?assertNotEqual(OtherReg, Reg),
            Stream = ?BACKEND:stream(State2),
            Dump =
                <<
                    "   0:	aa1903e7 	mov	x7, x25\n"
                    "   4:	d343fce8 	lsr	x8, x7, #3"
                >>,
            ?assertStream(aarch64, Dump, Stream)
        end)
    ].

shift_left_test() ->
    State0 = ?BACKEND:new(?VARIANT, jit_stream_binary, jit_stream_binary:new(0)),
    {State1, Reg} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
    State2 = ?BACKEND:shift_left(State1, Reg, 3),
    Stream = ?BACKEND:stream(State2),
    Dump =
        <<
            "   0:	aa1903e7 	mov	x7, x25\n"
            "   4:	d37df0e7 	lsl	x7, x7, #3"
        >>,
    ?assertStream(aarch64, Dump, Stream).

call_only_or_schedule_next_and_label_relocation_test() ->
    State0 = ?BACKEND:new(?VARIANT, jit_stream_binary, jit_stream_binary:new(0)),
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
            "   0:	14000016 	b	0x58\n"
            "   4:	14000002 	b	0xc\n"
            "   8:	1400000e 	b	0x40\n"
            "   c:	f1000718 	subs	x24, x24, #0x1\n"
            "  10:	54000181 	b.ne	0x40\n"
            "  14:	10000167 	adr	x7, 0x40\n"
            "  18:	914000e7 	add	x7, x7, #0x0, lsl #12\n"
            "  1c:	f9000667 	str	x7, [x19, #8]\n"
            "  20:	f9400a87 	ldr	x7, [x20, #16]\n"
            "  24:	d2800020 	mov	x0, #0x1\n"
            "  28:	f9002eb9 	str	x25, [x21, #88]\n"
            "  2c:	f9000eb6 	str	x22, [x21, #24]\n"
            "  30:	f9002ab7 	str	x23, [x21, #80]\n"
            "  34:	b9001278 	str	w24, [x19, #16]\n"
            "  38:	f9401a7e 	ldr	x30, [x19, #48]\n"
            "  3c:	d61f00e0 	br	x7\n"
            "  40:	f9400287 	ldr	x7, [x20]\n"
            "  44:	f9000eb6 	str	x22, [x21, #24]\n"
            "  48:	f9002ab7 	str	x23, [x21, #80]\n"
            "  4c:	b9001278 	str	w24, [x19, #16]\n"
            "  50:	f9401a7e 	ldr	x30, [x19, #48]\n"
            "  54:	d61f00e0 	br	x7\n"
            "  58:	f9400687 	ldr	x7, [x20, #8]\n"
            "  5c:	a905eab9 	stp	x25, x26, [x21, #88]\n"
            "  60:	a906f2bb 	stp	x27, x28, [x21, #104]\n"
            "  64:	f9000eb6 	str	x22, [x21, #24]\n"
            "  68:	f9002ab7 	str	x23, [x21, #80]\n"
            "  6c:	b9001278 	str	w24, [x19, #16]\n"
            "  70:	f9401a7e 	ldr	x30, [x19, #48]\n"
            "  74:	d61f00e0 	br	x7"
        >>,
    ?assertStream(aarch64, Dump, Stream).

call_only_or_schedule_next_known_label_test() ->
    State0 = ?BACKEND:new(?VARIANT, jit_stream_binary, jit_stream_binary:new(0)),
    State1 = ?BACKEND:jump_table(State0, 2),
    State2 = ?BACKEND:add_label(State1, 1),
    State3 = ?BACKEND:add_label(State2, 2, 16#2c),
    State4 = ?BACKEND:call_only_or_schedule_next(State3, 2, 2#1),
    State5 = ?BACKEND:call_primitive_last(State4, 0, [ctx, jit_state]),
    % OP_INT_CALL_END
    State6 = ?BACKEND:add_label(State5, 0),
    State7 = ?BACKEND:call_primitive_last(State6, 1, [ctx, jit_state]),
    State8 = ?BACKEND:update_branches(State7),
    Stream = ?BACKEND:stream(State8),
    Dump =
        <<
            "   0:	14000015 	b	0x54\n"
            "   4:	14000002 	b	0xc\n"
            "   8:	14000009 	b	0x2c\n"
            "   c:	f1000718 	subs	x24, x24, #0x1\n"
            "  10:	540000e1 	b.ne	0x2c\n"
            "  14:	100000c7 	adr	x7, 0x2c\n"
            "  18:	f9000667 	str	x7, [x19, #8]\n"
            "  1c:	f9400a87 	ldr	x7, [x20, #16]\n"
            "  20:	d2800020 	mov	x0, #0x1\n"
            "  24:	f9002eb9 	str	x25, [x21, #88]\n"
            "  28:	f9000eb6 	str	x22, [x21, #24]\n"
            "  2c:	f9002ab7 	str	x23, [x21, #80]\n"
            "  30:	b9001278 	str	w24, [x19, #16]\n"
            "  34:	f9401a7e 	ldr	x30, [x19, #48]\n"
            "  38:	d61f00e0 	br	x7\n"
            "  3c:	f9400287 	ldr	x7, [x20]\n"
            "  40:	f9000eb6 	str	x22, [x21, #24]\n"
            "  44:	f9002ab7 	str	x23, [x21, #80]\n"
            "  48:	b9001278 	str	w24, [x19, #16]\n"
            "  4c:	f9401a7e 	ldr	x30, [x19, #48]\n"
            "  50:	d61f00e0 	br	x7\n"
            "  54:	f9400687 	ldr	x7, [x20, #8]\n"
            "  58:	a905eab9 	stp	x25, x26, [x21, #88]\n"
            "  5c:	a906f2bb 	stp	x27, x28, [x21, #104]\n"
            "  60:	f9000eb6 	str	x22, [x21, #24]\n"
            "  64:	f9002ab7 	str	x23, [x21, #80]\n"
            "  68:	b9001278 	str	w24, [x19, #16]\n"
            "  6c:	f9401a7e 	ldr	x30, [x19, #48]\n"
            "  70:	d61f00e0 	br	x7"
        >>,
    ?assertStream(aarch64, Dump, Stream).

call_bif_with_large_literal_integer_test() ->
    State0 = ?BACKEND:new(?VARIANT, jit_stream_binary, jit_stream_binary:new(0)),
    {State1, FuncPtr} = ?BACKEND:call_primitive(State0, 8, [jit_state, 2]),
    {State2, ArgReg} = ?BACKEND:call_primitive(State1, 15, [ctx, {avm_int64_t, 9208452466117618637}]),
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
            "   0:	f9402290 	ldr	x16, [x20, #64]\n"
            "   4:	58fffea0 	ldr	x0, 0xffffffffffffffd8\n"
            "   8:	d2800041 	mov	x1, #0x2\n"
            "   c:	a905eab9 	stp	x25, x26, [x21, #88]\n"
            "  10:	a906f2bb 	stp	x27, x28, [x21, #104]\n"
            "  14:	d63f0200 	blr	x16\n"
            "  18:	a945eab9 	ldp	x25, x26, [x21, #88]\n"
            "  1c:	a946f2bb 	ldp	x27, x28, [x21, #104]\n"
            "  20:	f9403e90 	ldr	x16, [x20, #120]\n"
            "  24:	f81f0fe0 	str	x0, [sp, #-16]!\n"
            "  28:	d29579a0 	mov	x0, #0xabcd\n"
            "  2c:	f2b7c040 	movk	x0, #0xbe02, lsl #16\n"
            "  30:	f2dfd740 	movk	x0, #0xfeba, lsl #32\n"
            "  34:	f2eff940 	movk	x0, #0x7fca, lsl #48\n"
            "  38:	f9000eb6 	str	x22, [x21, #24]\n"
            "  3c:	f9002ab7 	str	x23, [x21, #80]\n"
            "  40:	d63f0200 	blr	x16\n"
            "  44:	aa0003e7 	mov	x7, x0\n"
            "  48:	f84107e0 	ldr	x0, [sp], #16\n"
            "  4c:	f9400eb6 	ldr	x22, [x21, #24]\n"
            "  50:	f9402ab7 	ldr	x23, [x21, #80]\n"
            "  54:	aa0003f0 	mov	x16, x0\n"
            "  58:	aa1503e0 	mov	x0, x21\n"
            "  5c:	d2800001 	mov	x1, #0x0\n"
            "  60:	d2800022 	mov	x2, #0x1\n"
            "  64:	aa1903e3 	mov	x3, x25\n"
            "  68:	aa0703e4 	mov	x4, x7\n"
            "  6c:	f9002eb9 	str	x25, [x21, #88]\n"
            "  70:	f9000eb6 	str	x22, [x21, #24]\n"
            "  74:	f9002ab7 	str	x23, [x21, #80]\n"
            "  78:	d63f0200 	blr	x16\n"
            "  7c:	f9400eb6 	ldr	x22, [x21, #24]\n"
            "  80:	f9402ab7 	ldr	x23, [x21, #80]\n"
            "  84:	f9402eb9 	ldr	x25, [x21, #88]\n"
            "  88:	b5000100 	cbnz	x0, 0xa8\n"
            "  8c:	f9401a87 	ldr	x7, [x20, #48]\n"
            "  90:	10000000 	adr	x0, 0x90\n"
            "  94:	f9000eb6 	str	x22, [x21, #24]\n"
            "  98:	f9002ab7 	str	x23, [x21, #80]\n"
            "  9c:	b9001278 	str	w24, [x19, #16]\n"
            "  a0:	f9401a7e 	ldr	x30, [x19, #48]\n"
            "  a4:	d61f00e0 	br	x7\n"
            "  a8:	aa0003f9 	mov	x25, x0"
        >>,
    ?assertStream(aarch64, Dump, Stream).

get_list_test() ->
    State0 = ?BACKEND:new(?VARIANT, jit_stream_binary, jit_stream_binary:new(0)),
    {State1, Reg} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
    {State2, Reg} = ?BACKEND:and_(State1, {free, Reg}, -4),
    State3 = ?BACKEND:move_array_element(State2, Reg, 1, {y_reg, 1}),
    State4 = ?BACKEND:move_array_element(State3, Reg, 0, {y_reg, 0}),
    State5 = ?BACKEND:free_native_registers(State4, [Reg]),
    ?BACKEND:assert_all_native_free(State5),
    Stream = ?BACKEND:stream(State5),
    Dump = <<
        "   0:	aa1903e7 	mov	x7, x25\n"
        "   4:	927ef4e7 	and	x7, x7, #0xfffffffffffffffc\n"
        "   8:	f94004e8 	ldr	x8, [x7, #8]\n"
        "   c:	f90006e8 	str	x8, [x23, #8]\n"
        "  10:	f94000e8 	ldr	x8, [x7]\n"
        "  14:	f90002e8 	str	x8, [x23]"
    >>,
    ?assertStream(aarch64, Dump, Stream).

is_integer_test() ->
    State0 = ?BACKEND:new(?VARIANT, jit_stream_binary, jit_stream_binary:new(0)),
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
                {
                    {free, Reg},
                    '&',
                    ?TERM_BOXED_TAG_MASK_NO_SIGN,
                    '!=',
                    ?TERM_BOXED_POSITIVE_INTEGER
                },
                fun(BSt0) ->
                    ?BACKEND:jump_to_label(BSt0, Label)
                end
            )
        end
    ),
    State4 = ?BACKEND:free_native_registers(State3, [Reg]),
    ?BACKEND:assert_all_native_free(State4),
    Offset = ?BACKEND:offset(State4),
    State5 = ?BACKEND:add_label(State4, Label, Offset + 16#100),
    State6 = ?BACKEND:update_branches(State5),
    Stream = ?BACKEND:stream(State6),
    Dump = <<
        "   0:	14000001 	b	0x4\n"
        "   4:	1400004e 	b	0x13c\n"
        "   8:	aa1903e7 	mov	x7, x25\n"
        "   c:	92400ce8 	and	x8, x7, #0xf\n"
        "  10:	f1003d1f 	cmp	x8, #0xf\n"
        "  14:	54000140 	b.eq	0x3c\n"
        "  18:	36000047 	tbz	w7, #0, 0x20\n"
        "  1c:	14000048 	b	0x13c\n"
        "  20:	927ef4e7 	and	x7, x7, #0xfffffffffffffffc\n"
        "  24:	f94000e7 	ldr	x7, [x7]\n"
        "  28:	d2800770 	mov	x16, #0x3b\n"
        "  2c:	8a1000f0 	and	x16, x7, x16\n"
        "  30:	f100221f 	cmp	x16, #0x8\n"
        "  34:	54000040 	b.eq	0x3c\n"
        "  38:	14000041 	b	0x13c"
    >>,
    ?assertStream(aarch64, Dump, Stream).

cond_jump_to_label(Cond, Label, MMod, MSt0) ->
    MMod:if_block(MSt0, Cond, fun(BSt0) ->
        MMod:jump_to_label(BSt0, Label)
    end).

is_number_test() ->
    State0 = ?BACKEND:new(?VARIANT, jit_stream_binary, jit_stream_binary:new(0)),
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
                    {Reg, '&', ?TERM_BOXED_TAG_MASK_NO_SIGN, '!=', ?TERM_BOXED_POSITIVE_INTEGER},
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
    Offset = ?BACKEND:offset(State4),
    State5 = ?BACKEND:add_label(State4, Label, Offset + 16#100),
    State6 = ?BACKEND:update_branches(State5),
    Stream = ?BACKEND:stream(State6),
    Dump = <<
        "   0:	14000001 	b	0x4\n"
        "   4:	14000051 	b	0x148\n"
        "   8:	aa1903e7 	mov	x7, x25\n"
        "   c:	92400ce8 	and	x8, x7, #0xf\n"
        "  10:	f1003d1f 	cmp	x8, #0xf\n"
        "  14:	540001a0 	b.eq	0x48\n"
        "  18:	36000047 	tbz	w7, #0, 0x20\n"
        "  1c:	1400004b 	b	0x148\n"
        "  20:	927ef4e7 	and	x7, x7, #0xfffffffffffffffc\n"
        "  24:	f94000e7 	ldr	x7, [x7]\n"
        "  28:	d2800768 	mov	x8, #0x3b\n"
        "  2c:	8a0800e8 	and	x8, x7, x8\n"
        "  30:	f100211f 	cmp	x8, #0x8\n"
        "  34:	540000a0 	b.eq	0x48\n"
        "  38:	924014f0 	and	x16, x7, #0x3f\n"
        "  3c:	f100621f 	cmp	x16, #0x18\n"
        "  40:	54000040 	b.eq	0x48\n"
        "  44:	14000041 	b	0x148"
    >>,
    ?assertStream(aarch64, Dump, Stream).

is_boolean_test() ->
    State0 = ?BACKEND:new(?VARIANT, jit_stream_binary, jit_stream_binary:new(0)),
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
    Offset = ?BACKEND:offset(State4),
    State5 = ?BACKEND:add_label(State4, Label, Offset + 16#100),
    State6 = ?BACKEND:update_branches(State5),
    Stream = ?BACKEND:stream(State6),
    Dump = <<
        "   0:	14000001 	b	0x4\n"
        "   4:	14000047 	b	0x120\n"
        "   8:	aa1903e7 	mov	x7, x25\n"
        "   c:	f1012cff 	cmp	x7, #0x4b\n"
        "  10:	54000080 	b.eq	0x20\n"
        "  14:	f1002cff 	cmp	x7, #0xb\n"
        "  18:	54000040 	b.eq	0x20\n"
        "  1c:	14000041 	b	0x120"
    >>,
    ?assertStream(aarch64, Dump, Stream).

%% Test OP_WAIT_TIMEOUT pattern
wait_timeout_test() ->
    State0 = ?BACKEND:new(?VARIANT, jit_stream_binary, jit_stream_binary:new(0)),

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
    Dump = <<
        "   0:	100001e7 	adr	x7, 0x3c\n"
        "   4:	914000e7 	add	x7, x7, #0x0, lsl #12\n"
        "   8:	f9000667 	str	x7, [x19, #8]\n"
        "   c:	d2827107 	mov	x7, #0x1388\n"
        "  10:	f9407a88 	ldr	x8, [x20, #240]\n"
        "  14:	58fffe20 	ldr	x0, 0xffffffffffffffd8\n"
        "  18:	aa0703e1 	mov	x1, x7\n"
        "  1c:	d2800542 	mov	x2, #0x2a\n"
        "  20:	a905eab9 	stp	x25, x26, [x21, #88]\n"
        "  24:	a906f2bb 	stp	x27, x28, [x21, #104]\n"
        "  28:	f9000eb6 	str	x22, [x21, #24]\n"
        "  2c:	f9002ab7 	str	x23, [x21, #80]\n"
        "  30:	b9001278 	str	w24, [x19, #16]\n"
        "  34:	f9401a7e 	ldr	x30, [x19, #48]\n"
        "  38:	d61f0100 	br	x8\n"
        "  3c:	f9405690 	ldr	x16, [x20, #168]\n"
        "  40:	58fffcc0 	ldr	x0, 0xffffffffffffffd8\n"
        "  44:	a905eab9 	stp	x25, x26, [x21, #88]\n"
        "  48:	a906f2bb 	stp	x27, x28, [x21, #104]\n"
        "  4c:	f9000eb6 	str	x22, [x21, #24]\n"
        "  50:	f9002ab7 	str	x23, [x21, #80]\n"
        "  54:	d63f0200 	blr	x16\n"
        "  58:	eb15001f 	cmp	x0, x21\n"
        "  5c:	54000060 	b.eq	0x68\n"
        "  60:	f9401a7e 	ldr	x30, [x19, #48]\n"
        "  64:	d65f03c0 	ret\n"
        "  68:	f9400eb6 	ldr	x22, [x21, #24]\n"
        "  6c:	f9402ab7 	ldr	x23, [x21, #80]\n"
        "  70:	a945eab9 	ldp	x25, x26, [x21, #88]\n"
        "  74:	a946f2bb 	ldp	x27, x28, [x21, #104]\n"
        "  78:	f9408690 	ldr	x16, [x20, #264]\n"
        "  7c:	d2800040 	mov	x0, #0x2\n"
        "  80:	d63f0200 	blr	x16\n"
        "  84:	b5000160 	cbnz	x0, 0xb0\n"
        "  88:	f9407e87 	ldr	x7, [x20, #248]\n"
        "  8c:	58fffa60 	ldr	x0, 0xffffffffffffffd8\n"
        "  90:	d2800541 	mov	x1, #0x2a\n"
        "  94:	a905eab9 	stp	x25, x26, [x21, #88]\n"
        "  98:	a906f2bb 	stp	x27, x28, [x21, #104]\n"
        "  9c:	f9000eb6 	str	x22, [x21, #24]\n"
        "  a0:	f9002ab7 	str	x23, [x21, #80]\n"
        "  a4:	b9001278 	str	w24, [x19, #16]\n"
        "  a8:	f9401a7e 	ldr	x30, [x19, #48]\n"
        "  ac:	d61f00e0 	br	x7"
    >>,
    ?assertStream(aarch64, Dump, Stream).

%% Test OP_WAIT pattern that uses set_continuation_to_label
wait_test() ->
    State0 = ?BACKEND:new(?VARIANT, jit_stream_binary, jit_stream_binary:new(0)),

    State1 = ?BACKEND:jump_table(State0, 5),
    State2 = ?BACKEND:add_label(State1, 1),
    Label = 2,
    State3 = ?BACKEND:set_continuation_to_label(State2, Label),
    State4 = ?BACKEND:call_primitive_last(State3, ?PRIM_SCHEDULE_WAIT_CP, [ctx, jit_state]),
    State5 = ?BACKEND:add_label(State4, Label, 16#100),
    State6 = ?BACKEND:update_branches(State5),

    Stream = ?BACKEND:stream(State6),
    Dump = <<
        "   0:	14000001 	b	0x4\n"
        "   4:	14000005 	b	0x18\n"
        "   8:	1400003e 	b	0x100\n"
        "   c:	14000001 	b	0x10\n"
        "  10:	14000001 	b	0x14\n"
        "  14:	14000001 	b	0x18\n"
        "  18:	10000747 	adr	x7, 0x100\n"
        "  1c:	914000e7 	add	x7, x7, #0x0, lsl #12\n"
        "  20:	f9000667 	str	x7, [x19, #8]\n"
        "  24:	f9407687 	ldr	x7, [x20, #232]\n"
        "  28:	a905eab9 	stp	x25, x26, [x21, #88]\n"
        "  2c:	a906f2bb 	stp	x27, x28, [x21, #104]\n"
        "  30:	f9000eb6 	str	x22, [x21, #24]\n"
        "  34:	f9002ab7 	str	x23, [x21, #80]\n"
        "  38:	b9001278 	str	w24, [x19, #16]\n"
        "  3c:	f9401a7e 	ldr	x30, [x19, #48]\n"
        "  40:	d61f00e0 	br	x7"
    >>,
    ?assertStream(aarch64, Dump, Stream).

%% Test set_continuation_to_label with known label
wait_known_test() ->
    State0 = ?BACKEND:new(?VARIANT, jit_stream_binary, jit_stream_binary:new(0)),

    State1 = ?BACKEND:jump_table(State0, 5),
    State2 = ?BACKEND:add_label(State1, 1),
    Label = 2,
    State3 = ?BACKEND:add_label(State2, Label, 16#100),
    State4 = ?BACKEND:set_continuation_to_label(State3, Label),
    State5 = ?BACKEND:call_primitive_last(State4, ?PRIM_SCHEDULE_WAIT_CP, [ctx, jit_state]),
    State6 = ?BACKEND:update_branches(State5),

    Stream = ?BACKEND:stream(State6),
    Dump = <<
        "   0:	14000001 	b	0x4\n"
        "   4:	14000005 	b	0x18\n"
        "   8:	1400003e 	b	0x100\n"
        "   c:	14000001 	b	0x10\n"
        "  10:	14000001 	b	0x14\n"
        "  14:	14000001 	b	0x18\n"
        "  18:	10000747 	adr	x7, 0x100\n"
        "  1c:	f9000667 	str	x7, [x19, #8]\n"
        "  20:	f9407687 	ldr	x7, [x20, #232]\n"
        "  24:	a905eab9 	stp	x25, x26, [x21, #88]\n"
        "  28:	a906f2bb 	stp	x27, x28, [x21, #104]\n"
        "  2c:	f9000eb6 	str	x22, [x21, #24]\n"
        "  30:	f9002ab7 	str	x23, [x21, #80]\n"
        "  34:	b9001278 	str	w24, [x19, #16]\n"
        "  38:	f9401a7e 	ldr	x30, [x19, #48]\n"
        "  3c:	d61f00e0 	br	x7"
    >>,
    ?assertStream(aarch64, Dump, Stream).

%% set_continuation_to_label with a known label beyond ADR's ±1MB range
wait_known_far_test() ->
    State0 = ?BACKEND:new(?VARIANT, jit_stream_binary, jit_stream_binary:new(0)),
    State1 = ?BACKEND:jump_table(State0, 5),
    State2 = ?BACKEND:add_label(State1, 1),
    Label = 2,
    State3 = ?BACKEND:add_label(State2, Label, 16#200000),
    State4 = ?BACKEND:set_continuation_to_label(State3, Label),
    Stream = ?BACKEND:stream(State4),
    % Rel = 16#200000 - 16#18 = 16#1FFFE8:
    % adr x7, 0xfe8; add x7, x7, #0x1ff, lsl #12; str x7, [x1, #8]
    ?assertEqual(
        <<
            16#10007f47:32/little,
            16#9147fce7:32/little,
            16#f9000667:32/little
        >>,
        binary:part(Stream, 16#18, 12)
    ).

%% set_continuation_to_label placeholder patched to a label beyond ADR range
wait_forward_far_test() ->
    State0 = ?BACKEND:new(?VARIANT, jit_stream_binary, jit_stream_binary:new(0)),
    State1 = ?BACKEND:jump_table(State0, 5),
    State2 = ?BACKEND:add_label(State1, 1),
    Label = 2,
    State3 = ?BACKEND:set_continuation_to_label(State2, Label),
    State4 = ?BACKEND:add_label(State3, Label, 16#200000),
    State5 = ?BACKEND:update_branches(State4),
    Stream = ?BACKEND:stream(State5),
    % Same code as wait_known_far_test, but patched in place
    ?assertEqual(
        <<
            16#10007f47:32/little,
            16#9147fce7:32/little,
            16#f9000667:32/little
        >>,
        binary:part(Stream, 16#18, 12)
    ).

%% set_continuation_to_offset resolved beyond ADR range (the unicode_util case)
set_continuation_to_offset_far_test() ->
    State0 = ?BACKEND:new(?VARIANT, jit_stream_binary, jit_stream_binary:new(0)),
    {State1, OffsetRef} = ?BACKEND:set_continuation_to_offset(State0),
    % Grow the stream past ADR's ±1MB range before resolving the continuation
    FillerSize = 16#1A0000,
    Filler = binary:copy(<<0, 0, 0, 0>>, FillerSize div 4),
    Stream1 = jit_stream_binary:append(?BACKEND:stream(State1), Filler),
    % element 3 of #state{} is the stream
    State2 = setelement(3, State1, Stream1),
    State3 = ?BACKEND:add_label(State2, OffsetRef),
    State4 = ?BACKEND:update_branches(State3),
    Stream = ?BACKEND:stream(State4),
    % Continuation is at 12 + 16#1A0000 = 16#1A000C:
    % adr x7, 0xc; add x7, x7, #0x1a0, lsl #12; str x7, [x1, #8]
    ?assertEqual(
        <<
            16#10000067:32/little,
            16#914680e7:32/little,
            16#f9000667:32/little
        >>,
        binary:part(Stream, 0, 12)
    ).

%% set_continuation_to_label with a known label far backwards
wait_known_far_backwards_test() ->
    State0 = ?BACKEND:new(?VARIANT, jit_stream_binary, jit_stream_binary:new(0)),
    State1 = ?BACKEND:jump_table(State0, 5),
    Label = 2,
    State2 = ?BACKEND:add_label(State1, Label, 4),
    FillerSize = 16#200000,
    Filler = binary:copy(<<0, 0, 0, 0>>, FillerSize div 4),
    Stream1 = jit_stream_binary:append(?BACKEND:stream(State2), Filler),
    % element 3 of #state{} is the stream
    State3 = setelement(3, State2, Stream1),
    State4 = ?BACKEND:set_continuation_to_label(State3, Label),
    Stream = ?BACKEND:stream(State4),
    % Rel = 4 - 16#200018 = -16#200014 = -16#200 * 4096 - 16#14:
    % adr x7, -0x14; sub x7, x7, #0x200, lsl #12; str x7, [x1, #8]
    ?assertEqual(
        <<
            16#10ffff67:32/little,
            16#d14800e7:32/little,
            16#f9000667:32/little
        >>,
        binary:part(Stream, 16#18 + FillerSize, 12)
    ).

return_labels_and_lines_test() ->
    State0 = ?BACKEND:new(?VARIANT, jit_stream_binary, jit_stream_binary:new(0)),
    State1 = ?BACKEND:jump_table(State0, 2),

    % Test return_labels_and_lines with some sample labels and lines
    State2 = ?BACKEND:add_label(State1, 1, 16),
    % {Line, Offset} pairs
    SortedLines = [{10, 16}, {20, 32}],

    State3 = ?BACKEND:add_label(State2, 0),

    State4 = ?BACKEND:return_labels_and_lines(State3, SortedLines),
    State5 = ?BACKEND:update_branches(State4),
    Stream = ?BACKEND:stream(State5),

    ?assert(byte_size(Stream) >= 44),

    Dump = <<
        "   0:	14000003 	b	0xc\n"
        "   4:	14000003 	b	0x10\n"
        "   8:	14000001 	b	0xc\n"
        "   c:	b4000040 	cbz	x0, 0x14\n"
        "  10:	d42175a0 	brk	#0xbad\n"
        "  14:	10000040 	adr	x0, 0x1c\n"
        "  18:	d65f03c0 	ret\n"
        "  1c:	00000200 	.inst	0x00000200\n"
        "  20:	0c000000 	st4	{v0.8b-v3.8b}, [x0]\n"
        "  24:	00000100 	.inst	0x00000100\n"
        "  28:	02001000 	.inst	0x02001000\n"
        "  2c:	00000a00 	.inst	0x00000a00\n"
        "  30:	14001000 	b	0x4030\n"
        "  34:	20000000 	.inst	0x20000000"
    >>,
    ?assertStream(aarch64, Dump, Stream).

%% Test call_primitive with {free, {x_reg, X}}
gc_bif2_test() ->
    State0 = ?BACKEND:new(?VARIANT, jit_stream_binary, jit_stream_binary:new(0)),
    {State1, FuncPtr} = ?BACKEND:call_primitive(State0, ?PRIM_GET_IMPORTED_BIF, [jit_state, 42]),
    {State2, _ResultReg} = ?BACKEND:call_func_ptr(State1, {free, FuncPtr}, [
        ctx, 0, 3, {y_reg, 0}, {free, {x_reg, 0}}
    ]),

    Stream = ?BACKEND:stream(State2),
    Dump = <<
        "   0:	f9402290 	ldr	x16, [x20, #64]\n"
        "   4:	58fffea0 	ldr	x0, 0xffffffffffffffd8\n"
        "   8:	d2800541 	mov	x1, #0x2a\n"
        "   c:	a905eab9 	stp	x25, x26, [x21, #88]\n"
        "  10:	a906f2bb 	stp	x27, x28, [x21, #104]\n"
        "  14:	d63f0200 	blr	x16\n"
        "  18:	a945eab9 	ldp	x25, x26, [x21, #88]\n"
        "  1c:	a946f2bb 	ldp	x27, x28, [x21, #104]\n"
        "  20:	aa0003f0 	mov	x16, x0\n"
        "  24:	aa1503e0 	mov	x0, x21\n"
        "  28:	d2800001 	mov	x1, #0x0\n"
        "  2c:	d2800062 	mov	x2, #0x3\n"
        "  30:	f94002e3 	ldr	x3, [x23]\n"
        "  34:	aa1903e4 	mov	x4, x25\n"
        "  38:	a905eab9 	stp	x25, x26, [x21, #88]\n"
        "  3c:	f90036bb 	str	x27, [x21, #104]\n"
        "  40:	f9000eb6 	str	x22, [x21, #24]\n"
        "  44:	f9002ab7 	str	x23, [x21, #80]\n"
        "  48:	d63f0200 	blr	x16\n"
        "  4c:	f9400eb6 	ldr	x22, [x21, #24]\n"
        "  50:	f9402ab7 	ldr	x23, [x21, #80]\n"
        "  54:	a945eab9 	ldp	x25, x26, [x21, #88]\n"
        "  58:	f94036bb 	ldr	x27, [x21, #104]"
    >>,
    ?assertStream(aarch64, Dump, Stream).

%% Test case where parameter value is in r1
memory_ensure_free_with_roots_test() ->
    State0 = ?BACKEND:new(?VARIANT, jit_stream_binary, jit_stream_binary:new(0)),
    {State1, _FuncPtr} = ?BACKEND:call_primitive(State0, ?PRIM_MEMORY_ENSURE_FREE_WITH_ROOTS, [
        ctx, jit_state, {free, r1}, 4, 1
    ]),

    Stream = ?BACKEND:stream(State1),
    Dump = <<
        "   0:	f940b290 	ldr	x16, [x20, #352]\n"
        "   4:	aa0103e0 	mov	x0, x1\n"
        "   8:	d2800081 	mov	x1, #0x4\n"
        "   c:	d2800022 	mov	x2, #0x1\n"
        "  10:	a905eab9 	stp	x25, x26, [x21, #88]\n"
        "  14:	a906f2bb 	stp	x27, x28, [x21, #104]\n"
        "  18:	f9000eb6 	str	x22, [x21, #24]\n"
        "  1c:	f9002ab7 	str	x23, [x21, #80]\n"
        "  20:	d63f0200 	blr	x16\n"
        "  24:	f9400eb6 	ldr	x22, [x21, #24]\n"
        "  28:	f9402ab7 	ldr	x23, [x21, #80]\n"
        "  2c:	a945eab9 	ldp	x25, x26, [x21, #88]\n"
        "  30:	a946f2bb 	ldp	x27, x28, [x21, #104]"
    >>,
    ?assertStream(aarch64, Dump, Stream).

%% After a call that returns (call_primitive_with_cp), code is reachable
%% again: a later if_else_block merge must intersect both arms' register
%% caches instead of taking one arm verbatim because the other is flagged
%% unreachable. Regression test: gc_bif to a y_reg followed by a compare
%% read back a stale cached register on the inline fast path.
call_primitive_with_cp_resumes_reachable_test() ->
    State0 = ?BACKEND:new(?VARIANT, jit_stream_binary, jit_stream_binary:new(0)),
    State1 = ?BACKEND:call_primitive_with_cp(State0, ?PRIM_CALL_EXT, [
        ctx, jit_state, offset, 5, 2, -1
    ]),
    % element 9 of #state{} is the regs cache
    RegsAfter = element(9, State1),
    Other = jit_regs:set_contents(jit_regs:new(0, 0), r7, {y_reg, 0}),
    Merged = jit_regs:merge(Other, RegsAfter, 16#FFFF),
    ?assertEqual(#{}, jit_regs:get_all_contents(Merged)).

call_ext_test() ->
    State0 = ?BACKEND:new(?VARIANT, jit_stream_binary, jit_stream_binary:new(0)),
    State1 = ?BACKEND:decrement_reductions_and_maybe_schedule_next(State0, 2#1),
    State2 = ?BACKEND:call_primitive_with_cp(State1, ?PRIM_CALL_EXT, [
        ctx, jit_state, offset, 2, 5, -1
    ]),
    ?BACKEND:assert_all_native_free(State2),
    Stream = ?BACKEND:stream(State2),
    Dump = <<
        "   0:	f1000718 	subs	x24, x24, #0x1\n"
        "   4:	54000161 	b.ne	0x30\n"
        "   8:	10000147 	adr	x7, 0x30\n"
        "   c:	f9000667 	str	x7, [x19, #8]\n"
        "  10:	f9400a87 	ldr	x7, [x20, #16]\n"
        "  14:	d2800020 	mov	x0, #0x1\n"
        "  18:	f9002eb9 	str	x25, [x21, #88]\n"
        "  1c:	f9000eb6 	str	x22, [x21, #24]\n"
        "  20:	f9002ab7 	str	x23, [x21, #80]\n"
        "  24:	b9001278 	str	w24, [x19, #16]\n"
        "  28:	f9401a7e 	ldr	x30, [x19, #48]\n"
        "  2c:	d61f00e0 	br	x7\n"
        "  30:	58fffdde 	ldr	x30, 0xffffffffffffffe8\n"
        "  34:	f280381e 	movk	x30, #0x1c0\n"
        "  38:	f9401287 	ldr	x7, [x20, #32]\n"
        "  3c:	58fffce0 	ldr	x0, 0xffffffffffffffd8\n"
        "  40:	10ffffe1 	adr	x1, 0x3c\n"
        "  44:	d2800042 	mov	x2, #0x2\n"
        "  48:	d28000a3 	mov	x3, #0x5\n"
        "  4c:	92800004 	mov	x4, #0xffffffffffffffff\n"
        "  50:	a905eab9 	stp	x25, x26, [x21, #88]\n"
        "  54:	a906f2bb 	stp	x27, x28, [x21, #104]\n"
        "  58:	f9000eb6 	str	x22, [x21, #24]\n"
        "  5c:	f9002ab7 	str	x23, [x21, #80]\n"
        "  60:	b9001278 	str	w24, [x19, #16]\n"
        "  64:	f90072be 	str	x30, [x21, #224]\n"
        "  68:	f9401a7e 	ldr	x30, [x19, #48]\n"
        "  6c:	d61f00e0 	br	x7"
    >>,
    ?assertStream(aarch64, Dump, Stream).

%% call_ext 0 3: whatever the function is, the code of the call is the same. lr has
%% the module and the offset where the call resumes.
call_import_test_() ->
    [
        {"call_ext", fun() ->
            State = ?BACKEND:call_import(new_state(), 3),
            ?BACKEND:assert_all_native_free(State),
            Dump = <<
                "   0:	10fa0101 	adr	x1, 0xffffffffffff4020\n"
                "   4:	c8dffc30 	ldar	x16, [x1]\n"
                "   8:	d63f0200 	blr	x16"
            >>,
            ?assertStream(aarch64, Dump, ?BACKEND:stream(State))
        end},
        {"far from the start of the code", fun() ->
            % Beyond ADR's ±1MB range
            FillerSize = 1400000,
            State = ?BACKEND:call_import(at_offset(new_state(), FillerSize), 3),
            <<_:FillerSize/binary, Code/binary>> = ?BACKEND:stream(State),
            Dump = <<
                "   0:	f0fff4e1 	adrp	x1, 0xffffffffffe9f000\n"
                "   4:	91008021 	add	x1, x1, #0x20\n"
                "   8:	c8dffc30 	ldar	x16, [x1]\n"
                "   c:	d63f0200 	blr	x16"
            >>,
            ?assertStream(aarch64, Dump, Code)
        end}
    ].

%% A function that a primitive calls does not get the address of an instruction,
%% but the module and the offset where the call resumes. The offset takes one or
%% two instructions, and what is reserved for them depends on where the call is.
call_primitive_with_cp_offset_test_() ->
    [
        {integer_to_list(Start), fun() ->
            State = ?BACKEND:call_primitive_with_cp(at_offset(new_state(), Start), 0, [
                ctx, jit_state
            ]),
            Resume = ?BACKEND:offset(State),
            <<_:Start/binary, Code/binary>> = ?BACKEND:stream(State),
            CpOffset = Resume bsl 2,
            AddOffset =
                case Start < 14336 of
                    true -> jit_aarch64_asm:movk(r30, CpOffset, 0);
                    false -> jit_aarch64_asm:add(r30, r30, CpOffset)
                end,
            ?assertMatch(<<_CpBase:32, AddOffset:(byte_size(AddOffset))/binary, _/binary>>, Code)
        end}
     || Start <- [0, 14332, 14336, 16380, 16384, 65532, 65536, 262140]
    ].

%% The address of the slot, whatever the index is
call_import_address_test_() ->
    [
        {lists:flatten(io_lib:format("import ~p at ~p", [Index, Start])), fun() ->
            Counts = {20, 40000, 10},
            State0 = at_offset(?BACKEND:set_constants_counts(new_state(), Counts), Start),
            <<_:Start/binary, Code/binary>> = ?BACKEND:stream(
                ?BACKEND:call_import_last(State0, Index, -1)
            ),
            % adr r2 is before the address of the field, and ldar r16, [r1] after
            {LdarOffset, 4} = binary:match(Code, jit_aarch64_asm:ldar(r16, r1)),
            ?assertEqual(
                jit_constants:code_import_offset(Counts, 8, Index) +
                    jit_constants:import_field_offset(tail_call),
                decode_address(r1, binary:part(Code, 0, LdarOffset), Start)
            )
        end}
     || {Index, Start} <- [
            {0, 0},
            {39999, 0},
            {0, 4092},
            {0, 4096},
            {13800, 0},
            {13900, 0},
            {39999, 1048000},
            {39999, 1048576},
            {0, 4000000}
        ]
    ].

%% Value of a register after code that is at PC and that ends with an adr or with an
%% adrp and an add
decode_address(Reg, Code, PC) ->
    N = list_to_integer(tl(atom_to_list(Reg))),
    Size = byte_size(Code),
    <<Last:32/little>> = binary:part(Code, Size, -4),
    case <<Last:32>> of
        <<0:1, ImmLo:2, 16#10:5, ImmHi:19/signed, N:5>> ->
            PC + Size - 4 + ImmHi * 4 + ImmLo;
        <<16#244:10, Imm:12, N:5, N:5>> ->
            <<Adrp:32/little>> = binary:part(Code, Size - 4, -4),
            <<1:1, ImmLo:2, 16#10:5, ImmHi:19/signed, N:5>> = <<Adrp:32>>,
            ((PC + Size - 8) div 4096 + ImmHi * 4 + ImmLo) * 4096 + Imm
    end.

at_offset(State, Offset) ->
    % A single append: one per instruction is quadratic
    Filler = binary:copy(jit_aarch64_asm:nop(), Offset div 4),
    setelement(3, State, jit_stream_binary:append(?BACKEND:stream(State), Filler)).

%% The code of the calls of NIFs, then of functions that are not known to have native
%% code. The loader finds it with the offsets that are in jit.h:
%% - JIT_NIF_CALL_STUB_OFFSET is 0;
%% - JIT_NIF_TAIL_CALL_STUB_OFFSET is 84 (0x54);
%% - JIT_IMPORT_CALL_STUB_OFFSET is 204 (0xcc);
%% - JIT_IMPORT_TAIL_CALL_STUB_OFFSET is 208 (0xd0), as tail calls have set r2.
%% What follows a NIF that did not just return a term is last (0x11c and 0x120).
import_stubs_test() ->
    State = ?BACKEND:import_stubs(new_state()),
    ?BACKEND:assert_all_native_free(State),
    Dump = <<
        "   0:	a9bf7be1 	stp	x1, x30, [sp, #-16]!\n"
        "   4:	f9000eb6 	str	x22, [x21, #24]\n"
        "   8:	f9002ab7 	str	x23, [x21, #80]\n"
        "   c:	f90072be 	str	x30, [x21, #224]\n"
        "  10:	a905eab9 	stp	x25, x26, [x21, #88]\n"
        "  14:	a906f2bb 	stp	x27, x28, [x21, #104]\n"
        "  18:	f9400c30 	ldr	x16, [x1, #24]\n"
        "  1c:	b9402021 	ldr	w1, [x1, #32]\n"
        "  20:	aa1503e0 	mov	x0, x21\n"
        "  24:	910162a2 	add	x2, x21, #0x58\n"
        "  28:	b9012ea1 	str	w1, [x21, #300]\n"
        "  2c:	d63f0200 	blr	x16\n"
        "  30:	a8c17be1 	ldp	x1, x30, [sp], #16\n"
        "  34:	b9012ebf 	str	wzr, [x21, #300]\n"
        "  38:	f9400eb6 	ldr	x22, [x21, #24]\n"
        "  3c:	f9402ab7 	ldr	x23, [x21, #80]\n"
        "  40:	f94006a3 	ldr	x3, [x21, #8]\n"
        "  44:	b4000760 	cbz	x0, 0x130\n"
        "  48:	f9400063 	ldr	x3, [x3]\n"
        "  4c:	b5000723 	cbnz	x3, 0x130\n"
        "  50:	aa0003f9 	mov	x25, x0\n"
        "  54:	d65f03c0 	ret\n"
        "  58:	b9400043 	ldr	w3, [x2]\n"
        "  5c:	d341fc63 	lsr	x3, x3, #1\n"
        "  60:	cb030ef7 	sub	x23, x23, x3, lsl #3\n"
        "  64:	a9bf0be1 	stp	x1, x2, [sp, #-16]!\n"
        "  68:	f9000eb6 	str	x22, [x21, #24]\n"
        "  6c:	f9002ab7 	str	x23, [x21, #80]\n"
        "  70:	f90072be 	str	x30, [x21, #224]\n"
        "  74:	a905eab9 	stp	x25, x26, [x21, #88]\n"
        "  78:	a906f2bb 	stp	x27, x28, [x21, #104]\n"
        "  7c:	f9400830 	ldr	x16, [x1, #16]\n"
        "  80:	b9401821 	ldr	w1, [x1, #24]\n"
        "  84:	aa1503e0 	mov	x0, x21\n"
        "  88:	910162a2 	add	x2, x21, #0x58\n"
        "  8c:	b9012ea1 	str	w1, [x21, #300]\n"
        "  90:	d63f0200 	blr	x16\n"
        "  94:	a8c10be1 	ldp	x1, x2, [sp], #16\n"
        "  98:	b9012ebf 	str	wzr, [x21, #300]\n"
        "  9c:	f9400eb6 	ldr	x22, [x21, #24]\n"
        "  a0:	f9402ab7 	ldr	x23, [x21, #80]\n"
        "  a4:	f94006a3 	ldr	x3, [x21, #8]\n"
        "  a8:	b4000460 	cbz	x0, 0x134\n"
        "  ac:	f9400063 	ldr	x3, [x3]\n"
        "  b0:	b5000423 	cbnz	x3, 0x134\n"
        "  b4:	aa0003f9 	mov	x25, x0\n"
        "  b8:	b9400043 	ldr	w3, [x2]\n"
        "  bc:	d341fc63 	lsr	x3, x3, #1\n"
        "  c0:	8b030ef7 	add	x23, x23, x3, lsl #3\n"
        "  c4:	f94072be 	ldr	x30, [x21, #224]\n"
        "  c8:	b7f8005e 	tbnz	x30, #63, 0xd0\n"
        "  cc:	d65f03c0 	ret\n"
        "  d0:	14000000 	b	0xd0\n"
        "  d4:	d2800002 	mov	x2, #0x0\n"
        "  d8:	d2800023 	mov	x3, #0x1\n"
        "  dc:	a905eab9 	stp	x25, x26, [x21, #88]\n"
        "  e0:	a906f2bb 	stp	x27, x28, [x21, #104]\n"
        "  e4:	b9001278 	str	w24, [x19, #16]\n"
        "  e8:	f941c290 	ldr	x16, [x20, #896]\n"
        "  ec:	58fff760 	ldr	x0, 0xffffffffffffffd8\n"
        "  f0:	f9000eb6 	str	x22, [x21, #24]\n"
        "  f4:	f9002ab7 	str	x23, [x21, #80]\n"
        "  f8:	f90072be 	str	x30, [x21, #224]\n"
        "  fc:	d63f0200 	blr	x16\n"
        " 100:	37000060 	tbnz	w0, #0, 0x10c\n"
        " 104:	f9401a7e 	ldr	x30, [x19, #48]\n"
        " 108:	d65f03c0 	ret\n"
        " 10c:	f9400eb6 	ldr	x22, [x21, #24]\n"
        " 110:	f9402ab7 	ldr	x23, [x21, #80]\n"
        " 114:	a945eab9 	ldp	x25, x26, [x21, #88]\n"
        " 118:	a946f2bb 	ldp	x27, x28, [x21, #104]\n"
        " 11c:	f94072be 	ldr	x30, [x21, #224]\n"
        " 120:	37080060 	tbnz	w0, #1, 0x12c\n"
        " 124:	927ef400 	and	x0, x0, #0xfffffffffffffffc\n"
        " 128:	d61f0000 	br	x0\n"
        " 12c:	d65f03c0 	ret\n"
        " 130:	d2800002 	mov	x2, #0x0\n"
        " 134:	aa0003e3 	mov	x3, x0\n"
        " 138:	f94072be 	ldr	x30, [x21, #224]\n"
        " 13c:	17ffffea 	b	0xe4"
    >>,
    ?assertStream(aarch64, Dump, ?BACKEND:stream(State)).

%% A module that imports nothing does not need them
import_stubs_no_import_test() ->
    State = ?BACKEND:import_stubs(?BACKEND:set_constants_counts(new_state(), {20, 0, 10})),
    ?assertEqual(<<>>, ?BACKEND:stream(State)).

call_fun_test() ->
    State0 = ?BACKEND:new(?VARIANT, jit_stream_binary, jit_stream_binary:new(0)),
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
        ctx, jit_state, offset, Reg, ArgsCount
    ]),
    ?BACKEND:assert_all_native_free(State9),
    Stream = ?BACKEND:stream(State9),
    Dump = <<
        "   0:	f1000718 	subs	x24, x24, #0x1\n"
        "   4:	54000161 	b.ne	0x30\n"
        "   8:	10000147 	adr	x7, 0x30\n"
        "   c:	f9000667 	str	x7, [x19, #8]\n"
        "  10:	f9400a87 	ldr	x7, [x20, #16]\n"
        "  14:	d2800020 	mov	x0, #0x1\n"
        "  18:	f9002eb9 	str	x25, [x21, #88]\n"
        "  1c:	f9000eb6 	str	x22, [x21, #24]\n"
        "  20:	f9002ab7 	str	x23, [x21, #80]\n"
        "  24:	b9001278 	str	w24, [x19, #16]\n"
        "  28:	f9401a7e 	ldr	x30, [x19, #48]\n"
        "  2c:	d61f00e0 	br	x7\n"
        "  30:	aa1903e7 	mov	x7, x25\n"
        "  34:	aa0703e8 	mov	x8, x7\n"
        "  38:	36000148 	tbz	w8, #0, 0x60\n"
        "  3c:	f9404e87 	ldr	x7, [x20, #152]\n"
        "  40:	10000000 	adr	x0, 0x40\n"
        "  44:	d2803161 	mov	x1, #0x18b\n"
        "  48:	aa0803e2 	mov	x2, x8\n"
        "  4c:	f9000eb6 	str	x22, [x21, #24]\n"
        "  50:	f9002ab7 	str	x23, [x21, #80]\n"
        "  54:	b9001278 	str	w24, [x19, #16]\n"
        "  58:	f9401a7e 	ldr	x30, [x19, #48]\n"
        "  5c:	d61f00e0 	br	x7\n"
        "  60:	927ef508 	and	x8, x8, #0xfffffffffffffffc\n"
        "  64:	f9400108 	ldr	x8, [x8]\n"
        "  68:	92401509 	and	x9, x8, #0x3f\n"
        "  6c:	f100513f 	cmp	x9, #0x14\n"
        "  70:	54000140 	b.eq	0x98\n"
        "  74:	f9404e87 	ldr	x7, [x20, #152]\n"
        "  78:	10000000 	adr	x0, 0x78\n"
        "  7c:	d2803161 	mov	x1, #0x18b\n"
        "  80:	aa0803e2 	mov	x2, x8\n"
        "  84:	f9000eb6 	str	x22, [x21, #24]\n"
        "  88:	f9002ab7 	str	x23, [x21, #80]\n"
        "  8c:	b9001278 	str	w24, [x19, #16]\n"
        "  90:	f9401a7e 	ldr	x30, [x19, #48]\n"
        "  94:	d61f00e0 	br	x7\n"
        "  98:	58fffa9e 	ldr	x30, 0xffffffffffffffe8\n"
        "  9c:	f280681e 	movk	x30, #0x340\n"
        "  a0:	f9408288 	ldr	x8, [x20, #256]\n"
        "  a4:	10000000 	adr	x0, 0xa4\n"
        "  a8:	aa0703e1 	mov	x1, x7\n"
        "  ac:	d2800002 	mov	x2, #0x0\n"
        "  b0:	a905eab9 	stp	x25, x26, [x21, #88]\n"
        "  b4:	a906f2bb 	stp	x27, x28, [x21, #104]\n"
        "  b8:	f9000eb6 	str	x22, [x21, #24]\n"
        "  bc:	f9002ab7 	str	x23, [x21, #80]\n"
        "  c0:	b9001278 	str	w24, [x19, #16]\n"
        "  c4:	f90072be 	str	x30, [x21, #224]\n"
        "  c8:	f9401a7e 	ldr	x30, [x19, #48]\n"
        "  cc:	d61f0100 	br	x8"
    >>,
    ?assertStream(aarch64, Dump, Stream).

decrement_reductions_invalidates_cache_test() ->
    State0 = ?BACKEND:new(?VARIANT, jit_stream_binary, jit_stream_binary:new(0)),
    {State1, Reg} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
    State2 = ?BACKEND:free_native_registers(State1, [Reg]),
    State3 = ?BACKEND:decrement_reductions_and_maybe_schedule_next(State2, 2#1),
    {State4, Reg} = ?BACKEND:move_to_native_register(State3, {x_reg, 0}),
    Stream = ?BACKEND:stream(State4),
    Dump = <<
        "   0:	aa1903e7 	mov	x7, x25\n"
        "   4:	f1000718 	subs	x24, x24, #0x1\n"
        "   8:	54000161 	b.ne	0x34\n"
        "   c:	10000147 	adr	x7, 0x34\n"
        "  10:	f9000667 	str	x7, [x19, #8]\n"
        "  14:	f9400a87 	ldr	x7, [x20, #16]\n"
        "  18:	d2800020 	mov	x0, #0x1\n"
        "  1c:	f9002eb9 	str	x25, [x21, #88]\n"
        "  20:	f9000eb6 	str	x22, [x21, #24]\n"
        "  24:	f9002ab7 	str	x23, [x21, #80]\n"
        "  28:	b9001278 	str	w24, [x19, #16]\n"
        "  2c:	f9401a7e 	ldr	x30, [x19, #48]\n"
        "  30:	d61f00e0 	br	x7\n"
        "  34:	aa1903e7 	mov	x7, x25"
    >>,
    ?assertStream(aarch64, Dump, Stream).

move_to_vm_register_test0(State, Source, Dest, Dump) ->
    State1 = ?BACKEND:move_to_vm_register(State, Source, Dest),
    Stream = ?BACKEND:stream(State1),
    ?assertStream(aarch64, Dump, Stream).

move_to_vm_register_test_() ->
    {setup,
        fun() ->
            ?BACKEND:new(?VARIANT, jit_stream_binary, jit_stream_binary:new(0))
        end,
        fun(State0) ->
            [
                ?_test(begin
                    move_to_vm_register_test0(State0, 0, {x_reg, 0}, <<
                        "   0:	aa1f03f9 	mov	x25, xzr"
                    >>)
                end),
                ?_test(begin
                    move_to_vm_register_test0(State0, 0, {x_reg, extra}, <<
                        "   0:	f9006ebf 	str	xzr, [x21, #216]"
                    >>)
                end),
                ?_test(begin
                    move_to_vm_register_test0(State0, 0, {ptr, r10}, <<
                        "   0:	f900015f 	str	xzr, [x10]"
                    >>)
                end),
                ?_test(begin
                    move_to_vm_register_test0(State0, 0, {y_reg, 2}, <<
                        "   0:	f9000aff 	str	xzr, [x23, #16]"
                    >>)
                end),
                ?_test(begin
                    move_to_vm_register_test0(State0, 0, {y_reg, 20}, <<
                        "   0:	f90052ff 	str	xzr, [x23, #160]"
                    >>)
                end),
                %% Test: Immediate to x_reg
                ?_test(begin
                    move_to_vm_register_test0(State0, 42, {x_reg, 0}, <<
                        "   0:	d2800559 	mov	x25, #0x2a"
                    >>)
                end),
                ?_test(begin
                    move_to_vm_register_test0(State0, 42, {x_reg, extra}, <<
                        "   0:	d2800547 	mov	x7, #0x2a\n"
                        "   4:	f9006ea7 	str	x7, [x21, #216]"
                    >>)
                end),
                ?_test(begin
                    move_to_vm_register_test0(State0, 42, {y_reg, 2}, <<
                        "   0:	d2800547 	mov	x7, #0x2a\n"
                        "   4:	f9000ae7 	str	x7, [x23, #16]"
                    >>)
                end),
                ?_test(begin
                    move_to_vm_register_test0(State0, 42, {y_reg, 20}, <<
                        "   0:	d2800547 	mov	x7, #0x2a\n"
                        "   4:	f90052e7 	str	x7, [x23, #160]"
                    >>)
                end),
                %% Test: Immediate to ptr
                ?_test(begin
                    move_to_vm_register_test0(State0, 99, {ptr, r10}, <<
                        "   0:	d2800c67 	mov	x7, #0x63                  	// #99\n"
                        "   4:	f9000147 	str	x7, [x10]"
                    >>)
                end),
                %% Test: x_reg to x_reg
                ?_test(begin
                    move_to_vm_register_test0(State0, {x_reg, 1}, {x_reg, 2}, <<
                        "   0:	aa1a03fb 	mov	x27, x26"
                    >>)
                end),
                %% Test: x_reg to ptr
                ?_test(begin
                    move_to_vm_register_test0(State0, {x_reg, 1}, {ptr, r8}, <<
                        "   0:	f900011a 	str	x26, [x8]"
                    >>)
                end),
                %% Test: ptr to x_reg
                ?_test(begin
                    move_to_vm_register_test0(State0, {ptr, r9}, {x_reg, 3}, <<
                        "   0:	f940013c 	ldr	x28, [x9]"
                    >>)
                end),
                %% Test: x_reg to y_reg
                ?_test(begin
                    move_to_vm_register_test0(State0, {x_reg, 0}, {y_reg, 1}, <<
                        "   0:	f90006f9 	str	x25, [x23, #8]"
                    >>)
                end),
                %% Test: y_reg to x_reg
                ?_test(begin
                    move_to_vm_register_test0(State0, {y_reg, 0}, {x_reg, 3}, <<
                        "   0:	f94002fc 	ldr	x28, [x23]"
                    >>)
                end),
                %% Test: y_reg to y_reg
                ?_test(begin
                    move_to_vm_register_test0(State0, {y_reg, 1}, {x_reg, 3}, <<
                        "   0:	f94006fc 	ldr	x28, [x23, #8]"
                    >>)
                end),
                %% Test: Native register to x_reg
                ?_test(begin
                    move_to_vm_register_test0(State0, r10, {x_reg, 0}, <<
                        "   0:	aa0a03f9 	mov	x25, x10"
                    >>)
                end),
                ?_test(begin
                    move_to_vm_register_test0(State0, r10, {x_reg, extra}, <<
                        "   0:	f9006eaa 	str	x10, [x21, #216]"
                    >>)
                end),
                %% Test: Native register to ptr
                ?_test(begin
                    move_to_vm_register_test0(State0, r9, {ptr, r10}, <<
                        "   0:	f9000149 	str	x9, [x10]"
                    >>)
                end),
                %% Test: Native register to y_reg
                ?_test(begin
                    move_to_vm_register_test0(State0, r10, {y_reg, 0}, <<
                        "   0:	f90002ea 	str	x10, [x23]"
                    >>)
                end),
                %% Test: Large immediate to x_reg
                ?_test(begin
                    move_to_vm_register_test0(State0, 16#123456789abcdef0, {x_reg, 0}, <<
                        "   0:	d29bde19 	mov	x25, #0xdef0\n"
                        "   4:	f2b35799 	movk	x25, #0x9abc, lsl #16\n"
                        "   8:	f2cacf19 	movk	x25, #0x5678, lsl #32\n"
                        "   c:	f2e24699 	movk	x25, #0x1234, lsl #48"
                    >>)
                end),
                ?_test(begin
                    move_to_vm_register_test0(State0, 16#123456789abcdef0, {x_reg, extra}, <<
                        "   0:	d29bde07 	mov	x7, #0xdef0\n"
                        "   4:	f2b35787 	movk	x7, #0x9abc, lsl #16\n"
                        "   8:	f2cacf07 	movk	x7, #0x5678, lsl #32\n"
                        "   c:	f2e24687 	movk	x7, #0x1234, lsl #48\n"
                        "  10:	f9006ea7 	str	x7, [x21, #216]"
                    >>)
                end),
                ?_test(begin
                    move_to_vm_register_test0(State0, 16#123456789abcdef0, {y_reg, 2}, <<
                        "   0:	d29bde07 	mov	x7, #0xdef0\n"
                        "   4:	f2b35787 	movk	x7, #0x9abc, lsl #16\n"
                        "   8:	f2cacf07 	movk	x7, #0x5678, lsl #32\n"
                        "   c:	f2e24687 	movk	x7, #0x1234, lsl #48\n"
                        "  10:	f9000ae7 	str	x7, [x23, #16]"
                    >>)
                end),
                ?_test(begin
                    move_to_vm_register_test0(State0, 16#123456789abcdef0, {y_reg, 20}, <<
                        "   0:	d29bde07 	mov	x7, #0xdef0\n"
                        "   4:	f2b35787 	movk	x7, #0x9abc, lsl #16\n"
                        "   8:	f2cacf07 	movk	x7, #0x5678, lsl #32\n"
                        "   c:	f2e24687 	movk	x7, #0x1234, lsl #48\n"
                        "  10:	f90052e7 	str	x7, [x23, #160]"
                    >>)
                end),
                %% Test: Large immediate to ptr
                ?_test(begin
                    move_to_vm_register_test0(State0, 16#123456789abcdef0, {ptr, r10}, <<
                        "   0:	d29bde07 	mov	x7, #0xdef0                	// #57072\n"
                        "   4:	f2b35787 	movk	x7, #0x9abc, lsl #16\n"
                        "   8:	f2cacf07 	movk	x7, #0x5678, lsl #32\n"
                        "   c:	f2e24687 	movk	x7, #0x1234, lsl #48\n"
                        "  10:	f9000147 	str	x7, [x10]"
                    >>)
                end),
                %% Test: x_reg to y_reg (high index)
                ?_test(begin
                    move_to_vm_register_test0(State0, {x_reg, 15}, {y_reg, 31}, <<
                        "   0:	f9406aa7 	ldr	x7, [x21, #208]\n"
                        "   4:	f9007ee7 	str	x7, [x23, #248]"
                    >>)
                end),
                %% Test: y_reg to x_reg (high index)
                ?_test(begin
                    move_to_vm_register_test0(State0, {y_reg, 31}, {x_reg, 15}, <<
                        "   0:	f9407ee7 	ldr	x7, [x23, #248]\n"
                        "   4:	f9006aa7 	str	x7, [x21, #208]"
                    >>)
                end),
                %% Test: Negative immediate to x_reg
                ?_test(begin
                    move_to_vm_register_test0(State0, -1, {x_reg, 0}, <<
                        "   0:	92800019 	mov	x25, #0xffffffffffffffff"
                    >>)
                end),
                %% Test: ptr with offset to fp_reg (term_to_float)
                ?_test(begin
                    {State1, RegA} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
                    State2 = ?BACKEND:move_to_vm_register(
                        State1, {free, {ptr, RegA, 1}}, {fp_reg, 3}
                    ),
                    Stream = ?BACKEND:stream(State2),
                    Dump = <<
                        "   0:	aa1903e7 	mov	x7, x25\n"
                        "   4:	f94004e7 	ldr	x7, [x7, #8]\n"
                        "   8:	f9400e68 	ldr	x8, [x19, #24]\n"
                        "   c:	f9000d07 	str	x7, [x8, #24]"
                    >>,
                    ?assertStream(aarch64, Dump, Stream)
                end)
            ]
        end}.

move_array_element_test0(State, Reg, Index, Dest, Dump) ->
    State1 = ?BACKEND:move_array_element(State, Reg, Index, Dest),
    Stream = ?BACKEND:stream(State1),
    ?assertStream(aarch64, Dump, Stream).

move_array_element_test_() ->
    {setup,
        fun() ->
            ?BACKEND:new(?VARIANT, jit_stream_binary, jit_stream_binary:new(0))
        end,
        fun(State0) ->
            [
                %% move_array_element: reg[x] to x_reg
                ?_test(begin
                    move_array_element_test0(State0, r8, 2, {x_reg, 0}, <<
                        "   0:	f9400919 	ldr	x25, [x8, #16]"
                    >>)
                end),
                %% move_array_element: reg[x] to ptr
                ?_test(begin
                    move_array_element_test0(State0, r8, 3, {ptr, r10}, <<
                        "   0:	f9400d07 	ldr	x7, [x8, #24]\n"
                        "   4:	f9000147 	str	x7, [x10]"
                    >>)
                end),
                %% move_array_element: reg[x] to y_reg
                ?_test(begin
                    move_array_element_test0(State0, r8, 1, {y_reg, 2}, <<
                        "   0:	f9400507 	ldr	x7, [x8, #8]\n"
                        "   4:	f9000ae7 	str	x7, [x23, #16]"
                    >>)
                end),
                %% move_array_element: reg[x] to native reg (r10)
                ?_test(begin
                    move_array_element_test0(State0, r8, 1, r10, <<
                        "   0:	f940050a 	ldr	x10, [x8, #8]"
                    >>)
                end),
                %% move_array_element: reg[x] to y_reg
                ?_test(begin
                    move_array_element_test0(State0, r8, 7, {y_reg, 31}, <<
                        "   0:	f9401d07 	ldr	x7, [x8, #56]\n"
                        "   4:	f9007ee7 	str	x7, [x23, #248]"
                    >>)
                end),
                %% move_array_element: reg[x] to x_reg
                ?_test(begin
                    move_array_element_test0(State0, r8, 7, {x_reg, 15}, <<
                        "   0:	f9401d07 	ldr	x7, [x8, #56]\n"
                        "   4:	f9006aa7 	str	x7, [x21, #208]"
                    >>)
                end),
                %% move_array_element: reg_x[reg_y] to x_reg
                ?_test(begin
                    {State1, Reg} = ?BACKEND:get_array_element(State0, r8, 4),
                    move_array_element_test0(State1, r8, {free, Reg}, {x_reg, 2}, <<
                        "   0:	f9401107 	ldr	x7, [x8, #32]\n"
                        "   4:	f8677907 	ldr	x7, [x8, x7, lsl #3]\n"
                        "   8:	aa0703fb 	mov	x27, x7"
                    >>)
                end),
                %% move_array_element: reg_x[reg_y] to pointer (large x reg)
                ?_test(begin
                    {State1, Reg} = ?BACKEND:get_array_element(State0, r8, 4),
                    move_array_element_test0(State1, r8, {free, Reg}, {ptr, r10}, <<
                        "   0:	f9401107 	ldr	x7, [x8, #32]\n"
                        "   4:	f8677907 	ldr	x7, [x8, x7, lsl #3]\n"
                        "   8:	f9000147 	str	x7, [x10]"
                    >>)
                end),
                %% move_array_element: reg_x[reg_y] to y_reg
                ?_test(begin
                    {State1, Reg} = ?BACKEND:get_array_element(State0, r8, 4),
                    move_array_element_test0(State1, r8, {free, Reg}, {y_reg, 31}, <<
                        "   0:	f9401107 	ldr	x7, [x8, #32]\n"
                        "   4:	f8677907 	ldr	x7, [x8, x7, lsl #3]\n"
                        "   8:	f9007ee7 	str	x7, [x23, #248]"
                    >>)
                end)
            ]
        end}.

get_array_element_test_() ->
    {setup,
        fun() ->
            ?BACKEND:new(?VARIANT, jit_stream_binary, jit_stream_binary:new(0))
        end,
        fun(State0) ->
            [
                %% get_array_element: reg[x] to new native reg
                ?_test(begin
                    {State1, Reg} = ?BACKEND:get_array_element(State0, r8, 4),
                    Stream = ?BACKEND:stream(State1),
                    Dump = <<
                        "   0:	f9401107 	ldr	x7, [x8, #32]"
                    >>,
                    ?assertStream(aarch64, Dump, Stream),
                    ?assertEqual(r7, Reg)
                end)
            ]
        end}.

move_to_array_element_test_() ->
    {setup,
        fun() ->
            ?BACKEND:new(?VARIANT, jit_stream_binary, jit_stream_binary:new(0))
        end,
        fun(State0) ->
            [
                %% move_to_array_element/4: x_reg to reg[x]
                ?_test(begin
                    State1 = ?BACKEND:move_to_array_element(State0, {x_reg, 0}, r8, 2),
                    Stream = ?BACKEND:stream(State1),
                    Dump = <<
                        "   0:	f9000919 	str	x25, [x8, #16]"
                    >>,
                    ?assertStream(aarch64, Dump, Stream)
                end),
                %% move_to_array_element/4: x_reg to reg[reg]
                ?_test(begin
                    State1 = ?BACKEND:move_to_array_element(State0, {x_reg, 0}, r8, r9),
                    Stream = ?BACKEND:stream(State1),
                    Dump = <<
                        "   0:	f8297919 	str	x25, [x8, x9, lsl #3]"
                    >>,
                    ?assertStream(aarch64, Dump, Stream)
                end),
                %% move_to_array_element/4: ptr to reg[reg]
                ?_test(begin
                    State1 = ?BACKEND:move_to_array_element(State0, {ptr, r7}, r8, r9),
                    Stream = ?BACKEND:stream(State1),
                    Dump = <<
                        "   0:	f94000e7 	ldr	x7, [x7]\n"
                        "   4:	f8297907 	str	x7, [x8, x9, lsl #3]"
                    >>,
                    ?assertStream(aarch64, Dump, Stream)
                end),
                %% move_to_array_element/4: y_reg to reg[reg]
                ?_test(begin
                    State1 = ?BACKEND:move_to_array_element(State0, {y_reg, 2}, r8, r9),
                    Stream = ?BACKEND:stream(State1),
                    Dump = <<
                        "   0:	f9400ae7 	ldr	x7, [x23, #16]\n"
                        "   4:	f8297907 	str	x7, [x8, x9, lsl #3]"
                    >>,
                    ?assertStream(aarch64, Dump, Stream)
                end),
                %% move_to_array_element/5: x_reg to reg[x+offset]
                ?_test(begin
                    State1 = ?BACKEND:move_to_array_element(State0, {x_reg, 0}, r8, 2, 1),
                    Stream = ?BACKEND:stream(State1),
                    Dump = <<
                        "   0:	f9000d19 	str	x25, [x8, #24]"
                    >>,
                    ?assertStream(aarch64, Dump, Stream)
                end),
                %% move_to_array_element/5: x_reg to reg[x+offset]
                ?_test(begin
                    Regs0 = element(9, State0),
                    State2 = setelement(
                        9,
                        State0,
                        jit_regs:set_masks(
                            Regs0,
                            jit_regs:available_regs(Regs0) band
                                (bnot ((1 bsl 8) bor (1 bsl 9))),
                            (1 bsl 8) bor (1 bsl 9)
                        )
                    ),
                    [r8, r9] = ?BACKEND:used_regs(State2),
                    State3 = ?BACKEND:move_to_array_element(State2, {x_reg, 0}, r8, r9, 1),
                    Stream = ?BACKEND:stream(State3),
                    Dump = <<
                        "   0:	aa1903e7 	mov	x7, x25\n"
                        "   4:	9100052a 	add	x10, x9, #0x1\n"
                        "   8:	f82a7907 	str	x7, [x8, x10, lsl #3]"
                    >>,
                    ?assertStream(aarch64, Dump, Stream)
                end),
                %% move_to_array_element/5: imm to reg[x+offset]
                ?_test(begin
                    Regs0 = element(9, State0),
                    State2 = setelement(
                        9,
                        State0,
                        jit_regs:set_masks(
                            Regs0,
                            jit_regs:available_regs(Regs0) band
                                (bnot ((1 bsl 8) bor (1 bsl 9))),
                            (1 bsl 8) bor (1 bsl 9)
                        )
                    ),
                    [r8, r9] = ?BACKEND:used_regs(State2),
                    State3 = ?BACKEND:move_to_array_element(State2, 42, r8, r9, 1),
                    Stream = ?BACKEND:stream(State3),
                    Dump = <<
                        "   0:	d2800547 	mov	x7, #0x2a                  	// #42\n"
                        "   4:	9100052a 	add	x10, x9, #0x1\n"
                        "   8:	f82a7907 	str	x7, [x8, x10, lsl #3]"
                    >>,
                    ?assertStream(aarch64, Dump, Stream)
                end)
            ]
        end}.

move_to_native_register_test_() ->
    {setup,
        fun() ->
            ?BACKEND:new(?VARIANT, jit_stream_binary, jit_stream_binary:new(0))
        end,
        fun(State0) ->
            [
                %% move_to_native_register/2: imm
                ?_test(begin
                    {State1, Reg} = ?BACKEND:move_to_native_register(State0, 42),
                    Stream = ?BACKEND:stream(State1),
                    ?assertEqual(r7, Reg),
                    Dump = <<
                        "   0:	d2800547 	mov	x7, #0x2a                  	// #42"
                    >>,
                    ?assertStream(aarch64, Dump, Stream)
                end),
                %% move_to_native_register/2: {ptr, reg}
                ?_test(begin
                    {State1, Reg} = ?BACKEND:move_to_native_register(State0, {ptr, r6}),
                    Stream = ?BACKEND:stream(State1),
                    ?assertEqual(r6, Reg),
                    Dump = <<
                        "   0:	f94000c6 	ldr	x6, [x6]"
                    >>,
                    ?assertStream(aarch64, Dump, Stream)
                end),
                %% move_to_native_register/2: {x_reg, N}
                ?_test(begin
                    {State1, Reg} = ?BACKEND:move_to_native_register(State0, {x_reg, 3}),
                    Stream = ?BACKEND:stream(State1),
                    ?assertEqual(r7, Reg),
                    Dump = <<
                        "   0:	aa1c03e7 	mov	x7, x28"
                    >>,
                    ?assertStream(aarch64, Dump, Stream)
                end),
                %% move_to_native_register/2: {y_reg, N}
                ?_test(begin
                    {State1, Reg} = ?BACKEND:move_to_native_register(State0, {y_reg, 3}),
                    Stream = ?BACKEND:stream(State1),
                    ?assertEqual(r7, Reg),
                    Dump = <<
                        "   0:	f9400ee7 	ldr	x7, [x23, #24]"
                    >>,
                    ?assertStream(aarch64, Dump, Stream)
                end),
                %% move_to_native_register/3: imm to reg
                ?_test(begin
                    State1 = ?BACKEND:move_to_native_register(State0, 42, r8),
                    Stream = ?BACKEND:stream(State1),
                    Dump = <<
                        "   0:	d2800548 	mov	x8, #0x2a                  	// #42"
                    >>,
                    ?assertStream(aarch64, Dump, Stream)
                end),
                %% move_to_native_register/3: reg to reg
                ?_test(begin
                    State1 = ?BACKEND:move_to_native_register(State0, r7, r8),
                    Stream = ?BACKEND:stream(State1),
                    Dump = <<
                        "   0:	aa0703e8 	mov	x8, x7"
                    >>,
                    ?assertStream(aarch64, Dump, Stream)
                end),
                %% move_to_native_register/3: {ptr, reg} to reg
                ?_test(begin
                    State1 = ?BACKEND:move_to_native_register(State0, {ptr, r7}, r8),
                    Stream = ?BACKEND:stream(State1),
                    Dump = <<
                        "   0:	f94000e8 	ldr	x8, [x7]"
                    >>,
                    ?assertStream(aarch64, Dump, Stream)
                end),
                %% move_to_native_register/3: {x_reg, x} to reg[reg]
                ?_test(begin
                    State1 = ?BACKEND:move_to_native_register(State0, {x_reg, 2}, r8),
                    Stream = ?BACKEND:stream(State1),
                    Dump = <<
                        "   0:	aa1b03e8 	mov	x8, x27"
                    >>,
                    ?assertStream(aarch64, Dump, Stream)
                end),
                %% move_to_native_register/3: {y_reg, y} to reg[reg]
                ?_test(begin
                    State1 = ?BACKEND:move_to_native_register(State0, {y_reg, 2}, r8),
                    Stream = ?BACKEND:stream(State1),
                    Dump = <<
                        "   0:	f9400ae8 	ldr	x8, [x23, #16]"
                    >>,
                    ?assertStream(aarch64, Dump, Stream)
                end)
            ]
        end}.

add_test0(State0, Reg, Imm, Dump) ->
    State1 = ?BACKEND:add(State0, Reg, Imm),
    Stream = ?BACKEND:stream(State1),
    ?assertStream(aarch64, Dump, Stream).

add_test_() ->
    {setup,
        fun() ->
            ?BACKEND:new(?VARIANT, jit_stream_binary, jit_stream_binary:new(0))
        end,
        fun(State0) ->
            [
                ?_test(begin
                    add_test0(State0, r2, 2, <<
                        "   0:	91000842 	add	x2, x2, #0x2"
                    >>)
                end),
                ?_test(begin
                    add_test0(State0, r2, 256, <<
                        "   0:	91040042 	add	x2, x2, #0x100"
                    >>)
                end),
                ?_test(begin
                    add_test0(State0, r2, r3, <<
                        "   0:	8b030042 	add	x2, x2, x3"
                    >>)
                end)
            ]
        end}.

sub_test0(State0, Reg, Imm, Dump) ->
    State1 = ?BACKEND:sub(State0, Reg, Imm),
    Stream = ?BACKEND:stream(State1),
    ?assertStream(aarch64, Dump, Stream).

sub_test_() ->
    {setup,
        fun() ->
            ?BACKEND:new(?VARIANT, jit_stream_binary, jit_stream_binary:new(0))
        end,
        fun(State0) ->
            [
                ?_test(begin
                    sub_test0(State0, r2, 2, <<
                        "   0:	d1000842 	sub	x2, x2, #0x2"
                    >>)
                end),
                ?_test(begin
                    sub_test0(State0, r2, 256, <<
                        "   0:	d1040042 	sub	x2, x2, #0x100"
                    >>)
                end),
                ?_test(begin
                    sub_test0(State0, r2, r3, <<
                        "   0:	cb030042 	sub	x2, x2, x3"
                    >>)
                end)
            ]
        end}.

mul_test0(State0, Reg, Imm, Dump) ->
    State1 = ?BACKEND:mul(State0, Reg, Imm),
    Stream = ?BACKEND:stream(State1),
    ?assertStream(aarch64, Dump, Stream).

mul_test_() ->
    {setup,
        fun() ->
            ?BACKEND:new(?VARIANT, jit_stream_binary, jit_stream_binary:new(0))
        end,
        fun(State0) ->
            [
                ?_test(begin
                    mul_test0(State0, r2, 2, <<
                        "0:	d37ff842 	lsl	x2, x2, #1"
                    >>)
                end),
                ?_test(begin
                    mul_test0(State0, r2, 3, <<
                        "   0:	d37ff847 	lsl	x7, x2, #1\n"
                        "   4:	8b0200e2 	add	x2, x7, x2"
                    >>)
                end),
                ?_test(begin
                    mul_test0(State0, r2, 4, <<
                        "0:	d37ef442 	lsl	x2, x2, #2"
                    >>)
                end),
                ?_test(begin
                    mul_test0(State0, r2, 5, <<
                        "   0:	d37ef447 	lsl	x7, x2, #2\n"
                        "   4:	8b0200e2 	add	x2, x7, x2"
                    >>)
                end),
                ?_test(begin
                    mul_test0(State0, r2, 6, <<
                        "   0:	d37ff847 	lsl	x7, x2, #1\n"
                        "   4:	8b0200e2 	add	x2, x7, x2\n"
                        "   8:	d37ff842 	lsl	x2, x2, #1"
                    >>)
                end),
                ?_test(begin
                    mul_test0(State0, r2, 7, <<
                        "   0:	d37df047 	lsl	x7, x2, #3\n"
                        "   4:	cb0200e2 	sub	x2, x7, x2"
                    >>)
                end),
                ?_test(begin
                    mul_test0(State0, r2, 8, <<
                        "0:	d37df042 	lsl	x2, x2, #3"
                    >>)
                end),
                ?_test(begin
                    mul_test0(State0, r2, 9, <<
                        "   0:	d37df047 	lsl	x7, x2, #3\n"
                        "   4:	8b0200e2 	add	x2, x7, x2"
                    >>)
                end),
                ?_test(begin
                    mul_test0(State0, r2, 10, <<
                        "   0:	d37ef447 	lsl	x7, x2, #2\n"
                        "   4:	8b0200e2 	add	x2, x7, x2\n"
                        "   8:	d37ff842 	lsl	x2, x2, #1"
                    >>)
                end),
                ?_test(begin
                    mul_test0(State0, r2, 11, <<
                        "   0:	d2800167 	mov	x7, #0xb                   	// #11\n"
                        "   4:	9b077c42 	mul	x2, x2, x7"
                    >>)
                end)
            ]
        end}.

%% The code for the addresses that are not the one of an instruction is shared by
%% all functions
return_to_caller_test() ->
    Stream = jit_tests_common:compile_opcodes(?BACKEND, <<?OP_RETURN>>),
    Dump = <<
        "   0:	b7fffc9e 	tbnz	x30, #63, 0xffffffffffffff90\n"
        "   4:	d65f03c0 	ret\n"
        "   8:	f9402a87 	ldr	x7, [x20, #80]\n"
        "   c:	f9002eb9 	str	x25, [x21, #88]\n"
        "  10:	f9000eb6 	str	x22, [x21, #24]\n"
        "  14:	f9002ab7 	str	x23, [x21, #80]\n"
        "  18:	b9001278 	str	w24, [x19, #16]\n"
        "  1c:	f90072be 	str	x30, [x21, #224]\n"
        "  20:	f9401a7e 	ldr	x30, [x19, #48]\n"
        "  24:	d61f00e0 	br	x7\n"
        "  28:	d358fbc7 	ubfx	x7, x30, #24, #39\n"
        "  2c:	f94002a8 	ldr	x8, [x21]\n"
        "  30:	f9400108 	ldr	x8, [x8]\n"
        "  34:	f8677908 	ldr	x8, [x8, x7, lsl #3]\n"
        "  38:	f9403d09 	ldr	x9, [x8, #120]\n"
        "  3c:	b4000089 	cbz	x9, 0x4c\n"
        "  40:	d3425fc7 	ubfx	x7, x30, #2, #22\n"
        "  44:	8b070129 	add	x9, x9, x7\n"
        "  48:	d61f0120 	br	x9\n"
        "  4c:	b9001278 	str	w24, [x19, #16]\n"
        "  50:	f9418e90 	ldr	x16, [x20, #792]\n"
        "  54:	f9002eb9 	str	x25, [x21, #88]\n"
        "  58:	f9000eb6 	str	x22, [x21, #24]\n"
        "  5c:	f9002ab7 	str	x23, [x21, #80]\n"
        "  60:	f90072be 	str	x30, [x21, #224]\n"
        "  64:	d63f0200 	blr	x16\n"
        "  68:	37000060 	tbnz	w0, #0, 0x74\n"
        "  6c:	f9401a7e 	ldr	x30, [x19, #48]\n"
        "  70:	d65f03c0 	ret\n"
        "  74:	f9400eb6 	ldr	x22, [x21, #24]\n"
        "  78:	f9402ab7 	ldr	x23, [x21, #80]\n"
        "  7c:	a945eab9 	ldp	x25, x26, [x21, #88]\n"
        "  80:	a946f2bb 	ldp	x27, x28, [x21, #104]\n"
        "  84:	927ef400 	and	x0, x0, #0xfffffffffffffffc\n"
        "  88:	f94072be 	ldr	x30, [x21, #224]\n"
        "  8c:	d61f0000 	br	x0"
    >>,
    ?assertStream(aarch64, Dump, Stream).

%% The code that follows the test of the address branches to the end of the
%% module; other returns use this branch as long as it is in the range of tbnz.
return_to_caller_range_test() ->
    State1 = ?BACKEND:return_to_caller(?BACKEND:set_frame_state(new_state(), frameless)),
    ?assertEqual(12, ?BACKEND:offset(State1)),
    Return = fun(Offset) ->
        Filler = binary:copy(jit_aarch64_asm:nop(), (Offset - 12) div 4),
        Stream = jit_stream_binary:append(?BACKEND:stream(State1), Filler),
        % element 3 of #state{} is the stream
        State2 = ?BACKEND:return_to_caller(setelement(3, State1, Stream)),
        <<_:Offset/binary, Code/binary>> = ?BACKEND:stream(State2),
        Code
    end,
    Ret = jit_aarch64_asm:ret(),
    ?assertEqual(<<(jit_aarch64_asm:tbnz(r30, 63, -4))/binary, Ret/binary>>, Return(12)),
    ?assertEqual(<<(jit_aarch64_asm:tbnz(r30, 63, -32768))/binary, Ret/binary>>, Return(32776)),
    ?assertEqual(
        <<
            (jit_aarch64_asm:tbnz(r30, 63, 8))/binary,
            Ret/binary,
            % where the address has a relocation
            (jit_aarch64_asm:b(0))/binary
        >>,
        Return(32780)
    ).

%% allocate 0 0, call 0 1, call_last 0 1 0: if there are no reductions left, the
%% process resumes in the called function, and lr is as if it had been called.
call_test() ->
    Stream = jit_tests_common:compile_opcodes(
        ?BACKEND,
        <<?OP_ALLOCATE, 0, 0, ?OP_CALL, 0, 16#15, ?OP_CALL_LAST, 0, 16#15, 0>>
    ),
    Dump = <<
        "   0:	d10022f7 	sub	x23, x23, #0x8\n"
        "   4:	eb1602ff 	cmp	x23, x22\n"
        "   8:	540006a3 	b.cc	0xdc\n"
        "   c:	f90002fe 	str	x30, [x23]\n"
        "  10:	f1000718 	subs	x24, x24, #0x1\n"
        "  14:	54000800 	b.eq	0x114\n"
        "  18:	97fffffa 	bl	0x0\n"
        "  1c:	f94002fe 	ldr	x30, [x23]\n"
        "  20:	910022f7 	add	x23, x23, #0x8\n"
        "  24:	f1000718 	subs	x24, x24, #0x1\n"
        "  28:	54fffec1 	b.ne	0x0\n"
        "  2c:	10fffea7 	adr	x7, 0x0\n"
        "  30:	f9000667 	str	x7, [x19, #8]\n"
        "  34:	f9400a87 	ldr	x7, [x20, #16]\n"
        "  38:	d2800000 	mov	x0, #0x0\n"
        "  3c:	f9000eb6 	str	x22, [x21, #24]\n"
        "  40:	f9002ab7 	str	x23, [x21, #80]\n"
        "  44:	b9001278 	str	w24, [x19, #16]\n"
        "  48:	f90072be 	str	x30, [x21, #224]\n"
        "  4c:	f9401a7e 	ldr	x30, [x19, #48]\n"
        "  50:	d61f00e0 	br	x7\n"
        "  54:	f9402a87 	ldr	x7, [x20, #80]\n"
        "  58:	f9002eb9 	str	x25, [x21, #88]\n"
        "  5c:	f9000eb6 	str	x22, [x21, #24]\n"
        "  60:	f9002ab7 	str	x23, [x21, #80]\n"
        "  64:	b9001278 	str	w24, [x19, #16]\n"
        "  68:	f90072be 	str	x30, [x21, #224]\n"
        "  6c:	f9401a7e 	ldr	x30, [x19, #48]\n"
        "  70:	d61f00e0 	br	x7\n"
        "  74:	d358fbc7 	ubfx	x7, x30, #24, #39\n"
        "  78:	f94002a8 	ldr	x8, [x21]\n"
        "  7c:	f9400108 	ldr	x8, [x8]\n"
        "  80:	f8677908 	ldr	x8, [x8, x7, lsl #3]\n"
        "  84:	f9403d09 	ldr	x9, [x8, #120]\n"
        "  88:	b4000089 	cbz	x9, 0x98\n"
        "  8c:	d3425fc7 	ubfx	x7, x30, #2, #22\n"
        "  90:	8b070129 	add	x9, x9, x7\n"
        "  94:	d61f0120 	br	x9\n"
        "  98:	b9001278 	str	w24, [x19, #16]\n"
        "  9c:	f9418e90 	ldr	x16, [x20, #792]\n"
        "  a0:	f9002eb9 	str	x25, [x21, #88]\n"
        "  a4:	f9000eb6 	str	x22, [x21, #24]\n"
        "  a8:	f9002ab7 	str	x23, [x21, #80]\n"
        "  ac:	f90072be 	str	x30, [x21, #224]\n"
        "  b0:	d63f0200 	blr	x16\n"
        "  b4:	37000060 	tbnz	w0, #0, 0xc0\n"
        "  b8:	f9401a7e 	ldr	x30, [x19, #48]\n"
        "  bc:	d65f03c0 	ret\n"
        "  c0:	f9400eb6 	ldr	x22, [x21, #24]\n"
        "  c4:	f9402ab7 	ldr	x23, [x21, #80]\n"
        "  c8:	a945eab9 	ldp	x25, x26, [x21, #88]\n"
        "  cc:	a946f2bb 	ldp	x27, x28, [x21, #104]\n"
        "  d0:	927ef400 	and	x0, x0, #0xfffffffffffffffc\n"
        "  d4:	f94072be 	ldr	x30, [x21, #224]\n"
        "  d8:	d61f0000 	br	x0\n"
        "  dc:	910022f7 	add	x23, x23, #0x8\n"
        "  e0:	f9401690 	ldr	x16, [x20, #40]\n"
        "  e4:	d2800000 	mov	x0, #0x0\n"
        "  e8:	aa0003e1 	mov	x1, x0\n"
        "  ec:	aa0003e2 	mov	x2, x0\n"
        "  f0:	f9000eb6 	str	x22, [x21, #24]\n"
        "  f4:	f9002ab7 	str	x23, [x21, #80]\n"
        "  f8:	f90072be 	str	x30, [x21, #224]\n"
        "  fc:	d63f0200 	blr	x16\n"
        " 100:	f94072be 	ldr	x30, [x21, #224]\n"
        " 104:	f9400eb6 	ldr	x22, [x21, #24]\n"
        " 108:	f9402ab7 	ldr	x23, [x21, #80]\n"
        " 10c:	360001e0 	tbz	w0, #0, 0x148\n"
        " 110:	17ffffc0 	b	0x10\n"
        " 114:	10fff85e 	adr	x30, 0x1c\n"
        " 118:	14000001 	b	0x11c\n"
        " 11c:	10fff727 	adr	x7, 0x0\n"
        " 120:	f9000667 	str	x7, [x19, #8]\n"
        " 124:	14000001 	b	0x128\n"
        " 128:	f9400a87 	ldr	x7, [x20, #16]\n"
        " 12c:	d2800000 	mov	x0, #0x0\n"
        " 130:	f9000eb6 	str	x22, [x21, #24]\n"
        " 134:	f9002ab7 	str	x23, [x21, #80]\n"
        " 138:	b9001278 	str	w24, [x19, #16]\n"
        " 13c:	f90072be 	str	x30, [x21, #224]\n"
        " 140:	f9401a7e 	ldr	x30, [x19, #48]\n"
        " 144:	d61f00e0 	br	x7\n"
        " 148:	30fff5c7 	adr	x7, 0x1\n"
        " 14c:	f9401a88 	ldr	x8, [x20, #48]\n"
        " 150:	aa0703e0 	mov	x0, x7\n"
        " 154:	f9000eb6 	str	x22, [x21, #24]\n"
        " 158:	f9002ab7 	str	x23, [x21, #80]\n"
        " 15c:	b9001278 	str	w24, [x19, #16]\n"
        " 160:	f90072be 	str	x30, [x21, #224]\n"
        " 164:	f9401a7e 	ldr	x30, [x19, #48]\n"
        " 168:	d61f0100 	br	x8"
    >>,
    ?assertStream(aarch64, Dump, Stream).

%% call_ext_only 0 0 and call_ext_last 0 0 0: the address in this module that lr
%% has does not mean anything to the function that is called.
call_import_last_test_() ->
    [
        {"call_ext_only", fun() ->
            State0 = ?BACKEND:set_frame_state(new_state(), frameless),
            State1 = ?BACKEND:call_import_last(State0, 3, -1),
            Dump = <<
                "   0:	10000082 	adr	x2, 0x10\n"
                "   4:	10fa0121 	adr	x1, 0xffffffffffff4028\n"
                "   8:	c8dffc30 	ldar	x16, [x1]\n"
                "   c:	d61f0200 	br	x16\n"
                "  10:	00000001 	udf	#1"
            >>,
            ?assertStream(aarch64, Dump, ?BACKEND:stream(State1))
        end},
        {"call_ext_last", fun() ->
            State0 = ?BACKEND:set_frame_state(new_state(), framed),
            State1 = ?BACKEND:call_import_last(State0, 3, 1),
            Dump = <<
                "   0:	f94006fe 	ldr	x30, [x23, #8]\n"
                "   4:	910042f7 	add	x23, x23, #0x10\n"
                "   8:	10000082 	adr	x2, 0x18\n"
                "   c:	10fa00e1 	adr	x1, 0xffffffffffff4028\n"
                "  10:	c8dffc30 	ldar	x16, [x1]\n"
                "  14:	d61f0200 	br	x16\n"
                "  18:	00000004 	udf	#4"
            >>,
            ?assertStream(aarch64, Dump, ?BACKEND:stream(State1))
        end},
        {"far from the start of the code", fun() ->
            FillerSize = 1400000,
            State0 = ?BACKEND:set_frame_state(new_state(), frameless),
            State1 = ?BACKEND:call_import_last(at_offset(State0, FillerSize), 3, -1),
            <<_:FillerSize/binary, Code/binary>> = ?BACKEND:stream(State1),
            % The start is 1400004 bytes, or 16#155cc4, before the adr
            Dump = <<
                "   0:	100000a2 	adr	x2, 0x14\n"
                "   4:	f0fff4e1 	adrp	x1, 0xffffffffffe9f000\n"
                "   8:	9100a021 	add	x1, x1, #0x28\n"
                "   c:	c8dffc30 	ldar	x16, [x1]\n"
                "  10:	d61f0200 	br	x16\n"
                "  14:	00000001 	udf	#1"
            >>,
            ?assertStream(aarch64, Dump, Code)
        end}
    ].

%% In a function with no stack frame, lr is the address to return to: it is
%% stored before the first call and loaded after each of them. In a function that
%% has one, lr is not used.
lr_around_calls_test_() ->
    Call = fun(State0) ->
        {State1, r0} = ?BACKEND:call_primitive(State0, ?PRIM_MAILBOX_PEEK, [ctx]),
        ?BACKEND:free_native_registers(State1, [r0])
    end,
    Save = jit_aarch64_asm:str(r30, {r21, 16#E0}),
    Load = jit_aarch64_asm:ldr(r30, {r21, 16#E0}),
    [
        {"no frame", fun() ->
            State1 = ?BACKEND:set_frame_state(new_state(), frameless),
            State2 = Call(State1),
            State3 = Call(State2),
            ?assertEqual({1, 2}, count(Save, Load, State3))
        end},
        {"frame", fun() ->
            State1 = ?BACKEND:set_frame_state(new_state(), framed),
            ?assertEqual({0, 0}, count(Save, Load, Call(Call(State1))))
        end},
        {"another path leads to the second call", fun() ->
            State1 = ?BACKEND:set_frame_state(new_state(), frameless),
            State2 = ?BACKEND:add_label(Call(State1), make_ref()),
            ?assertEqual({2, 2}, count(Save, Load, Call(State2)))
        end},
        {"the first call is in a conditional block", fun() ->
            State1 = ?BACKEND:set_frame_state(new_state(), frameless),
            State2 = ?BACKEND:if_block(State1, {r7, '==', 0}, Call),
            ?assertEqual({2, 2}, count(Save, Load, Call(State2)))
        end},
        {"each arm of a condition has a call", fun() ->
            State1 = ?BACKEND:set_frame_state(new_state(), frameless),
            State2 = ?BACKEND:if_else_block(State1, {r7, '==', 0}, Call, Call),
            ?assertEqual({2, 3}, count(Save, Load, Call(State2)))
        end},
        {"one arm of a condition has a call", fun() ->
            State1 = ?BACKEND:set_frame_state(new_state(), frameless),
            State2 = ?BACKEND:if_else_block(State1, {r7, '==', 0}, fun(BSt) -> BSt end, Call),
            ?assertEqual({2, 2}, count(Save, Load, Call(State2)))
        end},
        {"the end of a function is shared with other sites", fun() ->
            State1 = ?BACKEND:set_frame_state(new_state(), frameless),
            State2 = ?BACKEND:call_only_or_schedule_next(Call(State1), 1, 2#1),
            ?assertEqual({2, 1}, count(Save, Load, State2))
        end}
    ].

%% The offsets that primitives get are relative to the start of the code and
%% tell if there is a stack frame.
site_offset_test() ->
    Stream = jit_stream_binary:append(jit_stream_binary:new(0), <<0:160>>),
    State0 = ?BACKEND:new(?VARIANT, jit_stream_binary, Stream),
    State1 = ?BACKEND:debugger(State0),
    ?assertEqual(24, ?BACKEND:offset(State1)),
    Framed = ?BACKEND:set_frame_state(State1, framed),
    Frameless = ?BACKEND:set_frame_state(State1, frameless),
    ?assertEqual(4, ?BACKEND:site_offset(Framed)),
    ?assertEqual(5, ?BACKEND:site_offset(Frameless)),
    ?assertMatch({Framed, framed}, ?BACKEND:enter_site(Frameless, 4)),
    ?assertMatch({Frameless, frameless}, ?BACKEND:enter_site(Framed, 5)).

%% Primitives get the address of a site, in a register for code that several sites
%% share, that is far from them in a big module.
site_address_test_() ->
    [
        {lists:flatten(io_lib:format("site ~p from ~p", [Site, Start])), fun() ->
            {State, Reg} = ?BACKEND:move_site_to_native_register(
                at_offset(new_state(), Start), Site
            ),
            ?assertEqual(r7, Reg),
            <<_:Start/binary, Code/binary>> = ?BACKEND:stream(State),
            ?assertEqual(Site, decode_address(r7, Code, Start))
        end}
     || {Site, Start} <- [
            {4, 4},
            {5, 4},
            {4, 1048580},
            {5, 1048576},
            {5, 1048584},
            {16#ffc, 1052672},
            {16#ffd, 4000000}
        ]
    ].

new_state() ->
    new_state(?VARIANT).

new_state(Variant) ->
    ?BACKEND:set_constants_counts(
        ?BACKEND:new(Variant, jit_stream_binary, jit_stream_binary:new(0)),
        ?CONSTANTS_COUNTS
    ).

%% The virtual machine does not load code that has x0-x3 somewhere else
new_without_x_regs_in_cpu_test() ->
    ?assertError(
        {unsupported_variant, ?JIT_VARIANT_PIC},
        ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0))
    ).

%% Which of x0-x3 are stored before the call of a primitive, and loaded after it
x_regs_of_primitives_test_() ->
    [
        {Name, ?_assertEqual({Stored, Loaded}, x_regs_of_call(?VARIANT, Primitive, Args))}
     || {Name, Primitive, Args, Stored, Loaded} <- x_regs_calls()
    ].

%% Two small integers are compared here, and all other terms by the code that is called,
%% that gives its result in the flags: there is one branch to the label. lr is only stored
%% and loaded again if the function has no stack frame
compare_terms_test_() ->
    [
        {
            Name,
            ?_test(?assertStream(aarch64, Dump, ?BACKEND:stream(compare_terms(Frame, Comparison))))
        }
     || {Name, Frame, Comparison, Dump} <- [
            {"two x registers", framed, {{x_reg, 0}, '<', {x_reg, 1}}, <<
                "   0:	8a1a0331 	and	x17, x25, x26\n"
                "   4:	92400e31 	and	x17, x17, #0xf\n"
                "   8:	f1003e3f 	cmp	x17, #0xf\n"
                "   c:	540000a0 	b.eq	0x20\n"
                "  10:	aa1903e0 	mov	x0, x25\n"
                "  14:	aa1a03e1 	mov	x1, x26\n"
                "  18:	94000000 	bl	0x18\n"
                "  1c:	14000002 	b	0x24\n"
                "  20:	eb1a033f 	cmp	x25, x26\n"
                "  24:	5400000a 	b.ge	0x24"
            >>},
            {"two x registers, without a stack frame", frameless, {{x_reg, 0}, '<', {x_reg, 1}}, <<
                "   0:	8a1a0331 	and	x17, x25, x26\n"
                "   4:	92400e31 	and	x17, x17, #0xf\n"
                "   8:	f1003e3f 	cmp	x17, #0xf\n"
                "   c:	540000e0 	b.eq	0x28\n"
                "  10:	aa1903e0 	mov	x0, x25\n"
                "  14:	aa1a03e1 	mov	x1, x26\n"
                "  18:	f90072be 	str	x30, [x21, #224]\n"
                "  1c:	94000000 	bl	0x1c\n"
                "  20:	f94072be 	ldr	x30, [x21, #224]\n"
                "  24:	14000002 	b	0x2c\n"
                "  28:	eb1a033f 	cmp	x25, x26\n"
                "  2c:	5400000a 	b.ge	0x2c"
            >>},
            {"a y register and an x register that has no home", framed,
                {{y_reg, 0}, '>=', {x_reg, 7}}, <<
                    "   0:	f94002e7 	ldr	x7, [x23]\n"
                    "   4:	f9404aa8 	ldr	x8, [x21, #144]\n"
                    "   8:	8a0800f1 	and	x17, x7, x8\n"
                    "   c:	92400e31 	and	x17, x17, #0xf\n"
                    "  10:	f1003e3f 	cmp	x17, #0xf\n"
                    "  14:	540000a0 	b.eq	0x28\n"
                    "  18:	aa0703e0 	mov	x0, x7\n"
                    "  1c:	aa0803e1 	mov	x1, x8\n"
                    "  20:	94000000 	bl	0x20\n"
                    "  24:	14000002 	b	0x2c\n"
                    "  28:	eb0800ff 	cmp	x7, x8\n"
                    "  2c:	5400000b 	b.lt	0x2c"
                >>},
            {"an integer", framed, {{x_reg, 2}, '<', 16#5F}, <<
                "   0:	92400f71 	and	x17, x27, #0xf\n"
                "   4:	f1003e3f 	cmp	x17, #0xf\n"
                "   8:	540000a0 	b.eq	0x1c\n"
                "   c:	aa1b03e0 	mov	x0, x27\n"
                "  10:	d2800be1 	mov	x1, #0x5f\n"
                "  14:	94000000 	bl	0x14\n"
                "  18:	14000002 	b	0x20\n"
                "  1c:	f1017f7f 	cmp	x27, #0x5f\n"
                "  20:	5400000a 	b.ge	0x20"
            >>},
            {"an integer first", framed, {16#5F, '>=', {x_reg, 0}}, <<
                "   0:	92400f31 	and	x17, x25, #0xf\n"
                "   4:	f1003e3f 	cmp	x17, #0xf\n"
                "   8:	540000a0 	b.eq	0x1c\n"
                "   c:	aa1903e0 	mov	x0, x25\n"
                "  10:	d2800be1 	mov	x1, #0x5f\n"
                "  14:	94000000 	bl	0x14\n"
                "  18:	14000002 	b	0x20\n"
                "  1c:	f1017f3f 	cmp	x25, #0x5f\n"
                "  20:	5400000c 	b.gt	0x20"
            >>},
            {"an integer first, the other order", framed, {16#5F, '<', {x_reg, 0}}, <<
                "   0:	92400f31 	and	x17, x25, #0xf\n"
                "   4:	f1003e3f 	cmp	x17, #0xf\n"
                "   8:	540000a0 	b.eq	0x1c\n"
                "   c:	aa1903e0 	mov	x0, x25\n"
                "  10:	d2800be1 	mov	x1, #0x5f\n"
                "  14:	94000000 	bl	0x14\n"
                "  18:	14000002 	b	0x20\n"
                "  1c:	f1017f3f 	cmp	x25, #0x5f\n"
                "  20:	5400000d 	b.le	0x20"
            >>},
            {"an integer that cmp does not take", framed, {{x_reg, 0}, '<', 16#12345F}, <<
                "   0:	92400f31 	and	x17, x25, #0xf\n"
                "   4:	f1003e3f 	cmp	x17, #0xf\n"
                "   8:	540000c0 	b.eq	0x20\n"
                "   c:	aa1903e0 	mov	x0, x25\n"
                "  10:	d2868be1 	mov	x1, #0x345f\n"
                "  14:	f2a00241 	movk	x1, #0x12, lsl #16\n"
                "  18:	94000000 	bl	0x18\n"
                "  1c:	14000004 	b	0x2c\n"
                "  20:	d2868bf0 	mov	x16, #0x345f\n"
                "  24:	f2a00250 	movk	x16, #0x12, lsl #16\n"
                "  28:	eb10033f 	cmp	x25, x16\n"
                "  2c:	5400000a 	b.ge	0x2c"
            >>},
            {"an atom", framed, {{x_reg, 0}, '<', 16#4B}, <<
                "   0:	aa1903e0 	mov	x0, x25\n"
                "   4:	d2800961 	mov	x1, #0x4b\n"
                "   8:	94000000 	bl	0x8\n"
                "   c:	5400000a 	b.ge	0xc"
            >>},
            {"an atom, without a stack frame", frameless, {{x_reg, 0}, '<', 16#4B}, <<
                "   0:	aa1903e0 	mov	x0, x25\n"
                "   4:	d2800961 	mov	x1, #0x4b\n"
                "   8:	f90072be 	str	x30, [x21, #224]\n"
                "   c:	94000000 	bl	0xc\n"
                "  10:	f94072be 	ldr	x30, [x21, #224]\n"
                "  14:	5400000a 	b.ge	0x14"
            >>},
            {"equality", framed, {{y_reg, 1}, '==', {x_reg, 3}}, <<
                "   0:	f94006e7 	ldr	x7, [x23, #8]\n"
                "   4:	8a1c00f1 	and	x17, x7, x28\n"
                "   8:	92400e31 	and	x17, x17, #0xf\n"
                "   c:	f1003e3f 	cmp	x17, #0xf\n"
                "  10:	540000a0 	b.eq	0x24\n"
                "  14:	aa0703e0 	mov	x0, x7\n"
                "  18:	aa1c03e1 	mov	x1, x28\n"
                "  1c:	94000000 	bl	0x1c\n"
                "  20:	14000002 	b	0x28\n"
                "  24:	eb1c00ff 	cmp	x7, x28\n"
                "  28:	54000001 	b.ne	0x28"
            >>},
            {"equality with an integer first", framed, {16#5F, '!=', {x_reg, 3}}, <<
                "   0:	92400f91 	and	x17, x28, #0xf\n"
                "   4:	f1003e3f 	cmp	x17, #0xf\n"
                "   8:	540000a0 	b.eq	0x1c\n"
                "   c:	aa1c03e0 	mov	x0, x28\n"
                "  10:	d2800be1 	mov	x1, #0x5f\n"
                "  14:	94000000 	bl	0x14\n"
                "  18:	14000002 	b	0x20\n"
                "  1c:	f1017f9f 	cmp	x28, #0x5f\n"
                "  20:	54000000 	b.eq	0x20"
            >>}
        ]
    ].

%% The code of a comparison, and of what it calls
compare_terms(Frame, Comparison) ->
    compare_terms_from(?BACKEND:set_frame_state(new_state(), Frame), Comparison).

compare_terms_from(State0, Comparison) ->
    State1 = ?BACKEND:jump_to_label_if_terms(State0, Comparison, 42),
    ?BACKEND:assert_all_native_free(State1),
    State1.

called_code(State) ->
    {Code, _} = called_code_and_state(State),
    Code.

called_code_and_state(State0) ->
    {[{Ref, BodyFun}], State1} = ?BACKEND:take_deferred_stubs(State0),
    State2 = ?BACKEND:reset_regs_fresh(?BACKEND:add_label(State1, Ref)),
    Offset = ?BACKEND:offset(State2),
    State3 = BodyFun(State2),
    ?BACKEND:assert_all_native_free(State3),
    <<_:Offset/binary, Code/binary>> = ?BACKEND:stream(State3),
    {Code, State3}.

%% The code that comparisons call. What sets the flags of the result is just before ret,
%% or before branches, cbz and lsr, which do not change them: cmp for the same word, two
%% headers of empty tuples, two integers, and the result of term_compare(), subs after
%% the last element, ccmp for two atoms, and cmp of 0 with ctx for an integer and another
%% immediate term. If term_compare() fails, this goes to the primitive that handles errors
%% with the address to return to, and its lowest bit set if the caller has no stack frame.
term_order_stub_test() ->
    Code = called_code(compare_terms(framed, {{x_reg, 0}, '<', {x_reg, 1}})),
    ?assertEqual(Code, called_code(compare_terms(frameless, {{y_reg, 0}, '>=', 16#5F}))),
    ?assertStream(
        aarch64,
        <<
            "   0:	eb01001f 	cmp	x0, x1\n"
            "   4:	54000260 	b.eq	0x50\n"
            "   8:	aa010002 	orr	x2, x0, x1\n"
            "   c:	37000302 	tbnz	w2, #0, 0x6c\n"
            "  10:	f85fe002 	ldur	x2, [x0, #-2]\n"
            "  14:	f240145f 	tst	x2, #0x3f\n"
            "  18:	54000781 	b.ne	0x108\n"
            "  1c:	f85fe023 	ldur	x3, [x1, #-2]\n"
            "  20:	eb03005f 	cmp	x2, x3\n"
            "  24:	54000721 	b.ne	0x108\n"
            "  28:	d346fc42 	lsr	x2, x2, #6\n"
            "  2c:	b4000122 	cbz	x2, 0x50\n"
            "  30:	91001803 	add	x3, x0, #0x6\n"
            "  34:	91001824 	add	x4, x1, #0x6\n"
            "  38:	f8408465 	ldr	x5, [x3], #8\n"
            "  3c:	f8408486 	ldr	x6, [x4], #8\n"
            "  40:	eb0600bf 	cmp	x5, x6\n"
            "  44:	54000081 	b.ne	0x54\n"
            "  48:	f1000442 	subs	x2, x2, #0x1\n"
            "  4c:	54ffff61 	b.ne	0x38\n"
            "  50:	d65f03c0 	ret\n"
            "  54:	8a0600a2 	and	x2, x5, x6\n"
            "  58:	92400c42 	and	x2, x2, #0xf\n"
            "  5c:	f1003c5f 	cmp	x2, #0xf\n"
            "  60:	540000a1 	b.ne	0x74\n"
            "  64:	eb0600bf 	cmp	x5, x6\n"
            "  68:	d65f03c0 	ret\n"
            "  6c:	aa0003e5 	mov	x5, x0\n"
            "  70:	aa0103e6 	mov	x6, x1\n"
            "  74:	924014a2 	and	x2, x5, #0x3f\n"
            "  78:	924014c3 	and	x3, x6, #0x3f\n"
            "  7c:	f1002c5f 	cmp	x2, #0xb\n"
            "  80:	fa4b0860 	ccmp	x3, #0xb, #0x0, eq\n"
            "  84:	540001c1 	b.ne	0xbc\n"
            "  88:	f94002a2 	ldr	x2, [x21]\n"
            "  8c:	f9400442 	ldr	x2, [x2, #8]\n"
            "  90:	f9401042 	ldr	x2, [x2, #32]\n"
            "  94:	d346fca5 	lsr	x5, x5, #6\n"
            "  98:	d346fcc6 	lsr	x6, x6, #6\n"
            "  9c:	f8657845 	ldr	x5, [x2, x5, lsl #3]\n"
            "  a0:	f8667846 	ldr	x6, [x2, x6, lsl #3]\n"
            "  a4:	f94008a5 	ldr	x5, [x5, #16]\n"
            "  a8:	f94008c6 	ldr	x6, [x6, #16]\n"
            "  ac:	eb0600bf 	cmp	x5, x6\n"
            "  b0:	540002c0 	b.eq	0x108\n"
            "  b4:	fa413be0 	ccmp	xzr, #0x1, #0x0, cc\n"
            "  b8:	d65f03c0 	ret\n"
            "  bc:	92400ca2 	and	x2, x5, #0xf\n"
            "  c0:	f1003c5f 	cmp	x2, #0xf\n"
            "  c4:	54000121 	b.ne	0xe8\n"
            "  c8:	92400cc2 	and	x2, x6, #0xf\n"
            "  cc:	f1003c5f 	cmp	x2, #0xf\n"
            "  d0:	540001c0 	b.eq	0x108\n"
            "  d4:	924004c2 	and	x2, x6, #0x3\n"
            "  d8:	f1000c5f 	cmp	x2, #0x3\n"
            "  dc:	54000161 	b.ne	0x108\n"
            "  e0:	eb1503ff 	cmp	xzr, x21\n"
            "  e4:	d65f03c0 	ret\n"
            "  e8:	92400cc2 	and	x2, x6, #0xf\n"
            "  ec:	f1003c5f 	cmp	x2, #0xf\n"
            "  f0:	540000c1 	b.ne	0x108\n"
            "  f4:	924004a2 	and	x2, x5, #0x3\n"
            "  f8:	f1000c5f 	cmp	x2, #0x3\n"
            "  fc:	54000061 	b.ne	0x108\n"
            " 100:	eb1f02bf 	cmp	x21, xzr\n"
            " 104:	d65f03c0 	ret\n"
            " 108:	f81f0ffe 	str	x30, [sp, #-16]!\n"
            " 10c:	f9402e90 	ldr	x16, [x20, #88]\n"
            " 110:	a9bf23e7 	stp	x7, x8, [sp, #-16]!\n"
            " 114:	a9bf2be9 	stp	x9, x10, [sp, #-16]!\n"
            " 118:	a9bf33eb 	stp	x11, x12, [sp, #-16]!\n"
            " 11c:	a9bf3bed 	stp	x13, x14, [sp, #-16]!\n"
            " 120:	f81f0fef 	str	x15, [sp, #-16]!\n"
            " 124:	d2800002 	mov	x2, #0x0\n"
            " 128:	d63f0200 	blr	x16\n"
            " 12c:	f84107ef 	ldr	x15, [sp], #16\n"
            " 130:	a8c13bed 	ldp	x13, x14, [sp], #16\n"
            " 134:	a8c133eb 	ldp	x11, x12, [sp], #16\n"
            " 138:	a8c12be9 	ldp	x9, x10, [sp], #16\n"
            " 13c:	a8c123e7 	ldp	x7, x8, [sp], #16\n"
            " 140:	f84107fe 	ldr	x30, [sp], #16\n"
            " 144:	34000080 	cbz	w0, 0x154\n"
            " 148:	d2400400 	eor	x0, x0, #0x3\n"
            " 14c:	7100081f 	cmp	w0, #0x2\n"
            " 150:	d65f03c0 	ret\n"
            " 154:	b94003c0 	ldr	w0, [x30]\n"
            " 158:	d35ffc00 	lsr	x0, x0, #31\n"
            " 15c:	aa0003c0 	orr	x0, x30, x0\n"
            " 160:	f9401a87 	ldr	x7, [x20, #48]\n"
            " 164:	f9000eb6 	str	x22, [x21, #24]\n"
            " 168:	f9002ab7 	str	x23, [x21, #80]\n"
            " 16c:	b9001278 	str	w24, [x19, #16]\n"
            " 170:	f9401a7e 	ldr	x30, [x19, #48]\n"
            " 174:	d61f00e0 	br	x7"
        >>,
        Code
    ).

%% For ==, only the zero flag matters
term_equality_stub_test() ->
    Code = called_code(compare_terms(framed, {{x_reg, 0}, '==', {x_reg, 1}})),
    ?assertEqual(Code, called_code(compare_terms(frameless, {{y_reg, 0}, '!=', 16#5F}))),
    ?assertStream(
        aarch64,
        <<
            "   0:	eb01001f 	cmp	x0, x1\n"
            "   4:	54000260 	b.eq	0x50\n"
            "   8:	aa010002 	orr	x2, x0, x1\n"
            "   c:	37000282 	tbnz	w2, #0, 0x5c\n"
            "  10:	f85fe002 	ldur	x2, [x0, #-2]\n"
            "  14:	f240145f 	tst	x2, #0x3f\n"
            "  18:	540002e1 	b.ne	0x74\n"
            "  1c:	f85fe023 	ldur	x3, [x1, #-2]\n"
            "  20:	eb03005f 	cmp	x2, x3\n"
            "  24:	54000281 	b.ne	0x74\n"
            "  28:	d346fc42 	lsr	x2, x2, #6\n"
            "  2c:	b4000122 	cbz	x2, 0x50\n"
            "  30:	91001803 	add	x3, x0, #0x6\n"
            "  34:	91001824 	add	x4, x1, #0x6\n"
            "  38:	f8408465 	ldr	x5, [x3], #8\n"
            "  3c:	f8408486 	ldr	x6, [x4], #8\n"
            "  40:	eb0600bf 	cmp	x5, x6\n"
            "  44:	54000081 	b.ne	0x54\n"
            "  48:	f1000442 	subs	x2, x2, #0x1\n"
            "  4c:	54ffff61 	b.ne	0x38\n"
            "  50:	d65f03c0 	ret\n"
            "  54:	8a0600a2 	and	x2, x5, x6\n"
            "  58:	14000002 	b	0x60\n"
            "  5c:	8a010002 	and	x2, x0, x1\n"
            "  60:	92400442 	and	x2, x2, #0x3\n"
            "  64:	f1000c5f 	cmp	x2, #0x3\n"
            "  68:	54000061 	b.ne	0x74\n"
            "  6c:	eb1503ff 	cmp	xzr, x21\n"
            "  70:	d65f03c0 	ret\n"
            "  74:	f81f0ffe 	str	x30, [sp, #-16]!\n"
            "  78:	f9402e90 	ldr	x16, [x20, #88]\n"
            "  7c:	a9bf23e7 	stp	x7, x8, [sp, #-16]!\n"
            "  80:	a9bf2be9 	stp	x9, x10, [sp, #-16]!\n"
            "  84:	a9bf33eb 	stp	x11, x12, [sp, #-16]!\n"
            "  88:	a9bf3bed 	stp	x13, x14, [sp, #-16]!\n"
            "  8c:	f81f0fef 	str	x15, [sp, #-16]!\n"
            "  90:	d2800042 	mov	x2, #0x2\n"
            "  94:	d63f0200 	blr	x16\n"
            "  98:	f84107ef 	ldr	x15, [sp], #16\n"
            "  9c:	a8c13bed 	ldp	x13, x14, [sp], #16\n"
            "  a0:	a8c133eb 	ldp	x11, x12, [sp], #16\n"
            "  a4:	a8c12be9 	ldp	x9, x10, [sp], #16\n"
            "  a8:	a8c123e7 	ldp	x7, x8, [sp], #16\n"
            "  ac:	f84107fe 	ldr	x30, [sp], #16\n"
            "  b0:	34000080 	cbz	w0, 0xc0\n"
            "  b4:	d2400400 	eor	x0, x0, #0x3\n"
            "  b8:	7100081f 	cmp	w0, #0x2\n"
            "  bc:	d65f03c0 	ret\n"
            "  c0:	b94003c0 	ldr	w0, [x30]\n"
            "  c4:	d35ffc00 	lsr	x0, x0, #31\n"
            "  c8:	aa0003c0 	orr	x0, x30, x0\n"
            "  cc:	f9401a87 	ldr	x7, [x20, #48]\n"
            "  d0:	f9000eb6 	str	x22, [x21, #24]\n"
            "  d4:	f9002ab7 	str	x23, [x21, #80]\n"
            "  d8:	b9001278 	str	w24, [x19, #16]\n"
            "  dc:	f9401a7e 	ldr	x30, [x19, #48]\n"
            "  e0:	d61f00e0 	br	x7"
        >>,
        Code
    ).

%% Every ret is just after an instruction that sets all flags of the result. For the first
%% one, that branches reach too, this checks what is before them
term_comparison_exits_test_() ->
    Ret = jit_aarch64_asm:ret(),
    Exits = [
        {last_element, <<
            (jit_aarch64_asm:subs(r2, r2, 1))/binary, (jit_aarch64_asm:bcc(ne, -20))/binary
        >>},
        {integers, jit_aarch64_asm:cmp(r5, r6)},
        {atoms, jit_aarch64_asm:ccmp(xzr, 1, 0, cc)},
        {less, jit_aarch64_asm:cmp(xzr, r21)},
        {greater, jit_aarch64_asm:cmp(r21, xzr)},
        {from_c, <<
            (jit_aarch64_asm:eor(r0, r0, 3))/binary, (jit_aarch64_asm:cmp_w(r0, 2))/binary
        >>}
    ],
    [
        ?_test(begin
            Code = called_code(compare_terms(framed, {{x_reg, 0}, Op, {x_reg, 1}})),
            Returns = [Offset || {Offset, 4} <- binary:matches(Code, Ret), Offset rem 4 =:= 0],
            ?assertEqual(Expected, [
                [
                    Name
                 || {Name, Before} <- Exits,
                    Size <- [byte_size(Before)],
                    binary:part(Code, Offset - Size, Size) =:= Before
                ]
             || Offset <- Returns
            ]),
            %% The branches to the first ret: after cmp of the two words, and after cmp of
            %% the two headers and instructions that do not change flags
            [Return | _] = Returns,
            SameWord = <<
                (jit_aarch64_asm:cmp(r0, r1))/binary, (jit_aarch64_asm:bcc(eq, Return - 4))/binary
            >>,
            ?assertEqual({0, 8}, binary:match(Code, SameWord)),
            {Headers, 8} = binary:match(Code, <<
                (jit_aarch64_asm:cmp(r2, r3))/binary,
                (jit_aarch64_asm:bcc(ne, NotTuples))/binary
            >>),
            Empty = Headers + 12,
            ?assertEqual(
                <<
                    (jit_aarch64_asm:lsr(r2, r2, 6))/binary,
                    (jit_aarch64_asm:cbz(r2, Return - Empty))/binary
                >>,
                binary:part(Code, Headers + 8, 8)
            )
        end)
     || {Op, NotTuples, Expected} <- [
            {'<', 228, [[last_element], [integers], [atoms], [less], [greater], [from_c]]},
            {'==', 80, [[last_element], [less], [from_c]]}
        ]
    ].

%% An error of a comparison is raised as call_primitive_last/3 does for other opcodes, in
%% a function that has a stack frame, as lr has been stored if there is none
term_comparison_failure_test_() ->
    [
        ?_test(begin
            Code = called_code(compare_terms(framed, {{x_reg, 0}, Op, {x_reg, 1}})),
            State0 = ?BACKEND:set_frame_state(new_state(), framed),
            {State1, r0} = ?BACKEND:call_primitive(State0, ?PRIM_TERM_COMPARE, [ctx, jit_state]),
            Size = byte_size(?BACKEND:stream(State1)),
            State2 = ?BACKEND:call_primitive_last(State1, ?PRIM_HANDLE_ERROR, [
                ctx, jit_state, {free, r0}
            ]),
            <<_:Size/binary, Raise/binary>> = ?BACKEND:stream(State2),
            Expected = <<
                (jit_aarch64_asm:ldr_w(r0, {r30, 0}))/binary,
                (jit_aarch64_asm:lsr(r0, r0, 31))/binary,
                (jit_aarch64_asm:orr(r0, r30, r0))/binary,
                Raise/binary
            >>,
            ?assertEqual(Expected, binary:part(Code, byte_size(Code), -byte_size(Expected)))
        end)
     || Op <- ['<', '==']
    ].

%% The highest bit of the instruction after the call, where the code that raises the error
%% reads it, is set if the function has no stack frame, and only then
term_comparison_site_test_() ->
    [
        ?_test(begin
            State0 = Prepare(?BACKEND:set_frame_state(new_state(), Frame)),
            Code = ?BACKEND:stream(compare_terms_from(State0, {{x_reg, 0}, Op, Second})),
            After = lists:last(instructions_after_bl(Code)),
            ?assertEqual({Frame, Bit}, {Frame, After bsr 31})
        end)
     || {Frame, Bit} <- [{framed, 0}, {frameless, 1}],
        Op <- ['<', '>=', '==', '!='],
        Second <- [{x_reg, 1}, 16#5F, 16#4B],
        Prepare <- [
            fun(State) -> State end,
            %% lr has already been stored
            fun(State) -> compare_terms_from(State, {{x_reg, 0}, '<', 16#4B}) end
        ]
    ].

instructions_after_bl(<<_:24, 16#94, After:32/little, Rest/binary>>) ->
    [After | instructions_after_bl(<<After:32/little, Rest/binary>>)];
instructions_after_bl(<<_:32, Rest/binary>>) ->
    instructions_after_bl(Rest);
instructions_after_bl(<<>>) ->
    [].

%% The comparison can raise an error: what was stored to x registers before it stays, even
%% if it is overwritten just after it
compare_terms_keeps_stores_test_() ->
    [
        ?_test(begin
            State1 = ?BACKEND:set_live_masks(new_state(), {#{42 => 0}, #{}}),
            State2 = ?BACKEND:move_to_vm_register(State1, 16#1F, {x_reg, 5}),
            State3 = Between(State2),
            State4 = ?BACKEND:move_to_vm_register(State3, 16#2F, {x_reg, 5}),
            Store = jit_aarch64_asm:str(r7, {r21, 16#80}),
            <<_Move:4/binary, First:4/binary, _/binary>> = ?BACKEND:stream(State4),
            ?assertEqual(Kept, First =:= Store)
        end)
     || {Kept, Between} <- [
            {false, fun(State) -> State end},
            {true, fun(State) -> compare_terms_from(State, {{x_reg, 0}, '<', {x_reg, 1}}) end}
        ]
    ].

%% The call keeps what is known of all registers but those that it changes
compare_terms_registers_test() ->
    State0 = compare_terms_from(loaded_y_registers(), {{x_reg, 0}, '<', {x_reg, 1}}),
    ?assertEqual(
        lists:seq(0, 8),
        [
            Y
         || Y <- lists:seq(0, 15),
            {State1, _Reg} <- [?BACKEND:move_to_native_register(State0, {y_reg, Y})],
            ?BACKEND:offset(State1) =:= ?BACKEND:offset(State0)
        ]
    ).

%% The operands can be in the registers of the arguments
compare_terms_arguments_test_() ->
    State0 = loaded_y_registers(),
    Size = ?BACKEND:offset(State0),
    [
        ?_test(begin
            State1 = compare_terms_from(State0, {{y_reg, First}, '<', {y_reg, Second}}),
            <<_:Size/binary, _Test:12/binary, _Branch:4/binary, Code/binary>> =
                ?BACKEND:stream(State1),
            MovesSize = byte_size(Moves),
            <<Before:MovesSize/binary, Call:4/binary, _/binary>> = Code,
            ?assertEqual({Moves, jit_aarch64_asm:bl(0)}, {Before, Call})
        end)
     || {First, Second, Moves} <- [
            {15, 14, <<>>},
            {0, 14, jit_aarch64_asm:mov(r0, r7)},
            {15, 0, jit_aarch64_asm:mov(r1, r7)},
            {14, 0, <<(jit_aarch64_asm:mov(r0, r1))/binary, (jit_aarch64_asm:mov(r1, r7))/binary>>},
            {0, 15, <<(jit_aarch64_asm:mov(r1, r0))/binary, (jit_aarch64_asm:mov(r0, r7))/binary>>},
            {14, 15, <<
                (jit_aarch64_asm:mov(r17, r0))/binary,
                (jit_aarch64_asm:mov(r0, r1))/binary,
                (jit_aarch64_asm:mov(r1, r17))/binary
            >>}
        ]
    ].

%% All registers have a y register: y0 to y8 are in r7 to r15, y14 in r1 and y15 in r0
loaded_y_registers() ->
    {State1, Regs} = lists:foldl(
        fun(Y, {StateAcc0, Acc}) ->
            {StateAcc1, Reg} = ?BACKEND:move_to_native_register(StateAcc0, {y_reg, Y}),
            {StateAcc1, [Reg | Acc]}
        end,
        {?BACKEND:set_frame_state(new_state(), framed), []},
        lists:seq(0, 15)
    ),
    [r0, r1 | _] = Regs,
    ?assertEqual([r7, r8, r9, r10, r11, r12, r13, r14, r15], lists:sublist(lists:reverse(Regs), 9)),
    ?BACKEND:free_native_registers(State1, Regs).

%% The call of term_compare() follows prim_x_regs/1: nothing is stored or loaded, and this
%% is checked with ?JIT_VARIANT_POISON_X_REGS
term_comparison_x_regs_test() ->
    CodeFor = fun(Variant) ->
        State = ?BACKEND:set_frame_state(new_state(Variant), framed),
        called_code(compare_terms_from(State, {{x_reg, 0}, '<', {x_reg, 1}}))
    end,
    Code = CodeFor(?VARIANT),
    ?assertEqual([], lists:append([x_reg_accesses(little_to_big(I)) || <<I:4/binary>> <= Code])),
    Poison = CodeFor(?VARIANT bor ?JIT_VARIANT_POISON_X_REGS),
    Brk = jit_aarch64_asm:brk(?PRIM_TERM_COMPARE),
    ?assertEqual(4, length([I || <<I:4/binary>> <= Poison, I =:= Brk])).

%% With ?JIT_VARIANT_POISON_X_REGS, those that are not stored get the poison, and
%% those that are not loaded are checked: the number of the primitive is in the brk
%% instructions, that are not reached if it does what prim_x_regs/1 says.
poison_x_regs_test_() ->
    Variant = ?VARIANT bor ?JIT_VARIANT_POISON_X_REGS,
    [
        {Name, fun() ->
            ?assertEqual({Stored, Loaded}, x_regs_of_call(Variant, Primitive, Args)),
            Code = primitive_call_code(Variant, Primitive, Args),
            ?assertEqual([0, 1, 2, 3] -- Stored, [
                Imm - 11
             || <<I:4/binary>> <= Code,
                <<2#1111100100:10, Imm:12, 21:5, 17:5>> <- [little_to_big(I)]
            ]),
            Brk = jit_aarch64_asm:brk(Primitive),
            ?assertEqual(4 - length(Loaded), length([I || <<I:4/binary>> <= Code, I =:= Brk]))
        end}
     || {Name, Primitive, Args, Stored, Loaded} <- x_regs_calls()
    ].

x_regs_calls() ->
    All = [0, 1, 2, 3],
    [
        {"none", ?PRIM_TERM_COMPARE, [ctx, jit_state, 1, 2, 3], [], []},
        {"arguments, and result in x0", ?PRIM_SEND, [ctx, jit_state], [0, 1], [0]},
        {"not in the table", 255, [ctx], All, All}
        | [
            {
                integer_to_list(Live) ++ " live registers",
                ?PRIM_TEST_HEAP,
                [ctx, jit_state, 8, Live],
                lists:sublist(All, Live),
                lists:sublist(All, Live)
            }
         || Live <- [0, 1, 2, 3, 4, 5, 15]
        ]
    ].

primitive_call_code(Variant, Primitive, Args) ->
    {State, _ResultReg} = ?BACKEND:call_primitive(new_state(Variant), Primitive, Args),
    ?BACKEND:stream(State).

x_regs_of_call(Variant, Primitive, Args) ->
    Code = primitive_call_code(Variant, Primitive, Args),
    Accesses = lists:append([x_reg_accesses(little_to_big(I)) || <<I:4/binary>> <= Code]),
    {[X || {store, X} <- Accesses], [X || {load, X} <- Accesses]}.

little_to_big(<<I:32/little>>) -> <<I:32>>.

%% x0-x3 are in r25-r28, and ctx->x is at 11 words of r21
x_reg_accesses(<<2#1111100100:10, Imm:12, 21:5, R:5>>) when R >= 25, R =< 28, Imm =:= R - 14 ->
    [{store, R - 25}];
x_reg_accesses(<<2#1111100101:10, Imm:12, 21:5, R:5>>) when R >= 25, R =< 28, Imm =:= R - 14 ->
    [{load, R - 25}];
x_reg_accesses(<<2#1010100100:10, Imm:7, R2:5, 21:5, R:5>>) when
    R >= 25, R =< 28, Imm =:= R - 14, R2 =:= R + 1
->
    [{store, R - 25}, {store, R - 24}];
x_reg_accesses(<<2#1010100101:10, Imm:7, R2:5, 21:5, R:5>>) when
    R >= 25, R =< 28, Imm =:= R - 14, R2 =:= R + 1
->
    [{load, R - 25}, {load, R - 24}];
x_reg_accesses(_) ->
    [].

count(Instr1, Instr2, State) ->
    Code = [Instr || <<Instr:4/binary>> <= ?BACKEND:stream(State)],
    {length([I || I <- Code, I =:= Instr1]), length([I || I <- Code, I =:= Instr2])}.

%% After freeing a register, cache is preserved so reload is elided
cached_load_after_free_test() ->
    State0 = ?BACKEND:new(?VARIANT, jit_stream_binary, jit_stream_binary:new(0)),
    {State1, r7} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
    State2 = ?BACKEND:free_native_registers(State1, [r7]),
    {State3, r7} = ?BACKEND:move_to_native_register(State2, {x_reg, 0}),
    Stream = ?BACKEND:stream(State3),
    Dump =
        <<
            "   0:	aa1903e7 	mov	x7, x25"
        >>,
    ?assertStream(aarch64, Dump, Stream).

fixed_dst_x_reg_load_preserves_cache_test() ->
    State0 = ?BACKEND:new(?VARIANT, jit_stream_binary, jit_stream_binary:new(0)),
    State1 = ?BACKEND:move_to_native_register(State0, {x_reg, 2}, r8),
    Offset1 = ?BACKEND:offset(State1),
    {State2, Reg} = ?BACKEND:move_to_native_register(State1, {x_reg, 2}),
    ?assertEqual(r8, Reg),
    ?assertEqual(Offset1, ?BACKEND:offset(State2)),
    Stream = ?BACKEND:stream(State2),
    Dump = <<
        "   0:	aa1b03e8 	mov	x8, x27"
    >>,
    ?assertStream(aarch64, Dump, Stream).

fixed_dst_y_reg_load_preserves_cache_test() ->
    State0 = ?BACKEND:new(?VARIANT, jit_stream_binary, jit_stream_binary:new(0)),
    State1 = ?BACKEND:move_to_native_register(State0, {y_reg, 2}, r8),
    Offset1 = ?BACKEND:offset(State1),
    {State2, Reg} = ?BACKEND:move_to_native_register(State1, {y_reg, 2}),
    ?assertEqual(r8, Reg),
    ?assertEqual(Offset1, ?BACKEND:offset(State2)),
    Stream = ?BACKEND:stream(State2),
    Dump = <<
        "   0:	f9400ae8 	ldr	x8, [x23, #16]"
    >>,
    ?assertStream(aarch64, Dump, Stream).

%% After copying an x_reg to another vm location, the temp register holding the

%% A load to x0-x3 is done in the home register, that then is known to have what was
%% loaded, until the x register is written with something else. Whatever writes it
%% and whatever reads the value, it must then come from where it was loaded from, not
%% from the home register.
home_register_forgets_overwritten_value_test_() ->
    [
        {
            lists:flatten(io_lib:format("~p overwritten in x0, ~p, ~p", [Value, Writer, Reader])),
            fun() ->
                State0 = ?BACKEND:new(
                    ?VARIANT, jit_stream_binary, jit_stream_binary:new(0)
                ),
                State1 = ?BACKEND:move_to_vm_register(State0, Value, {x_reg, 0}),
                %% While it has it, the home register is what is read
                Home = read_after_write(Reader, State1, Value),
                ?assert(reads_home(Reader, Home)),
                {State2, Reg} = ?BACKEND:copy_to_native_register(State1, {x_reg, 1}),
                State3 = overwrite_x0(Writer, State2, Reg),
                Code = read_after_write(Reader, State3, Value),
                ?assertNot(reads_home(Reader, Code)),
                <<Load:32/little, _/binary>> = Code,
                ?assertEqual(Expected, Load band 16#FFFFFFE0)
            end
        }
     || {Value, Expected} <- [
            % ldr xN, [x23, #8]
            {{y_reg, 1}, 16#F94006E0},
            % mov xN, #0x2f
            {16#2F, 16#D28005E0},
            % ldr xN, [x21, #128]
            {{x_reg, 5}, 16#F94042A0}
        ],
        Writer <- [register, element],
        Reader <- [store, store_pair, 'and']
    ].

overwrite_x0(register, State0, Reg) ->
    State1 = ?BACKEND:add(State0, Reg, 16),
    State2 = ?BACKEND:move_to_vm_register(State1, Reg, {x_reg, 0}),
    ?BACKEND:free_native_registers(State2, [Reg]);
overwrite_x0(element, State0, Reg) ->
    {State1, Index} = ?BACKEND:copy_to_native_register(State0, {x_reg, 2}),
    State2 = ?BACKEND:move_array_element(State1, Reg, {free, Index}, {x_reg, 0}),
    ?BACKEND:free_native_registers(State2, [Reg]).

read_after_write(Reader, State0, Value) ->
    {State1, Base} = ?BACKEND:copy_to_native_register(State0, {x_reg, 3}),
    Before = byte_size(?BACKEND:stream(State1)),
    State2 =
        case Reader of
            store ->
                ?BACKEND:move_to_array_element(State1, Value, Base, 0);
            store_pair ->
                ?BACKEND:move_to_array_elements_pair(State1, Value, Value, Base, 0);
            'and' ->
                {StateA, _Reg} = ?BACKEND:and_to_native_register(State1, Value, -4),
                StateA
        end,
    <<_:Before/binary, Code/binary>> = ?BACKEND:stream(State2),
    Code.

%% Whether the only instruction is the store of x25, or the and of it.
reads_home('and', <<Instr:32/little>>) -> (Instr bsr 5) band 31 =:= 25;
reads_home(_, <<Instr:32/little>>) -> Instr band 31 =:= 25;
reads_home(_, _) -> false.

%% The same with the registers that a jump back to the start of a loop expects x
%% registers in.
home_register_forgets_overwritten_value_loop_test() ->
    State0 = ?BACKEND:new(?VARIANT, jit_stream_binary, jit_stream_binary:new(0)),
    State1 = ?BACKEND:set_live_masks(State0, {#{1 => 1 bsl 5, 2 => 1 bsl 5}, #{1 => true}}),
    State2 = ?BACKEND:jump_table(State1, 2),
    State3 = ?BACKEND:add_label(State2, 1),
    State4 = ?BACKEND:add_label(State3, 2),
    State5 = ?BACKEND:move_to_vm_register(State4, {x_reg, 5}, {x_reg, 0}),
    {State6, Reg} = ?BACKEND:copy_to_native_register(State5, {x_reg, 1}),
    State7 = overwrite_x0(register, State6, Reg),
    Before = byte_size(?BACKEND:stream(State7)),
    State8 = ?BACKEND:call_only_or_schedule_next(State7, 1, 1 bsl 5),
    <<_:Before/binary, Code/binary>> = ?BACKEND:stream(State8),
    Dump = <<
        "   0:	f94042ab 	ldr	x11, [x21, #128]\n"
        "   4:	f1000718 	subs	x24, x24, #0x1\n"
        "   8:	54ffff41 	b.ne	0xfffffffffffffff0\n"
        "   c:	10ffff07 	adr	x7, 0xffffffffffffffec\n"
        "  10:	f9000667 	str	x7, [x19, #8]\n"
        "  14:	f9400a87 	ldr	x7, [x20, #16]\n"
        "  18:	d2800400 	mov	x0, #0x20\n"
        "  1c:	f9000eb6 	str	x22, [x21, #24]\n"
        "  20:	f9002ab7 	str	x23, [x21, #80]\n"
        "  24:	b9001278 	str	w24, [x19, #16]\n"
        "  28:	f9401a7e 	ldr	x30, [x19, #48]\n"
        "  2c:	d61f00e0 	br	x7"
    >>,
    ?assertStream(aarch64, Dump, Code).

%% x_reg value is cached so a subsequent load of the same x_reg skips the ldr.
%%
%% Only for destinations above x3: x0-x3 are computed into their own home
%% register now (there is no separate temp to cache), so the copy is a whole
%% instruction shorter and the source's cache entry is what pays for it. That
%% trade measures as a net win -- erl_scan's native code drops 0.98% -- but it
%% is a trade, so this covers the case where the temp still exists.
cached_move_to_vm_x_reg_reuse_test() ->
    State0 = ?BACKEND:new(?VARIANT, jit_stream_binary, jit_stream_binary:new(0)),
    State1 = ?BACKEND:move_to_vm_register(State0, {x_reg, 1}, {x_reg, 5}),
    Offset1 = ?BACKEND:offset(State1),
    {State2, r7} = ?BACKEND:move_to_native_register(State1, {x_reg, 1}),
    ?assertEqual(Offset1, ?BACKEND:offset(State2)),
    Stream = ?BACKEND:stream(State2),
    Dump = <<
        "   0:	aa1a03e7 	mov	x7, x26\n"
        "   4:	f90042a7 	str	x7, [x21, #128]"
    >>,
    ?assertStream(aarch64, Dump, Stream).

%% After copying a y_reg to an x_reg, the temp register holding the y_reg value
%% is cached so a subsequent load of the same y_reg skips the ldr. Above x3,
%% for the reason above.
cached_move_to_vm_y_reg_reuse_test() ->
    State0 = ?BACKEND:new(?VARIANT, jit_stream_binary, jit_stream_binary:new(0)),
    State1 = ?BACKEND:move_to_vm_register(State0, {y_reg, 0}, {x_reg, 5}),
    Offset1 = ?BACKEND:offset(State1),
    {State2, r7} = ?BACKEND:move_to_native_register(State1, {y_reg, 0}),
    ?assertEqual(Offset1, ?BACKEND:offset(State2)),
    Stream = ?BACKEND:stream(State2),
    Dump = <<
        "   0:	f94002e7 	ldr	x7, [x23]\n"
        "   4:	f90042a7 	str	x7, [x21, #128]"
    >>,
    ?assertStream(aarch64, Dump, Stream).

float_op_fadd_test() ->
    State0 = ?BACKEND:new(?VARIANT, jit_stream_binary, jit_stream_binary:new(0)),
    {State1, Reg} = ?BACKEND:float_op(State0, ?PRIM_FADD, 1, 2, 3),
    ?assertEqual(r7, Reg),
    Stream = ?BACKEND:stream(State1),
    Dump = <<
        "   0:	f9400e68 	ldr	x8, [x19, #24]\n"
        "   4:	fd400500 	ldr	d0, [x8, #8]\n"
        "   8:	fd400901 	ldr	d1, [x8, #16]\n"
        "   c:	1e612800 	fadd	d0, d0, d1\n"
        "  10:	fd000d00 	str	d0, [x8, #24]\n"
        "  14:	9e660007 	fmov	x7, d0\n"
        "  18:	d2effe08 	mov	x8, #0x7ff0000000000000\n"
        "  1c:	8a0800e7 	and	x7, x7, x8\n"
        "  20:	eb0800ff 	cmp	x7, x8\n"
        "  24:	9a9f07e7 	cset	x7, ne"
    >>,
    ?assertStream(aarch64, Dump, Stream).

float_op_fmul_test() ->
    State0 = ?BACKEND:new(?VARIANT, jit_stream_binary, jit_stream_binary:new(0)),
    {State1, Reg} = ?BACKEND:float_op(State0, ?PRIM_FMUL, 1, 2, 3),
    ?assertEqual(r7, Reg),
    Stream = ?BACKEND:stream(State1),
    Dump = <<
        "   0:	f9400e68 	ldr	x8, [x19, #24]\n"
        "   4:	fd400500 	ldr	d0, [x8, #8]\n"
        "   8:	fd400901 	ldr	d1, [x8, #16]\n"
        "   c:	1e610800 	fmul	d0, d0, d1\n"
        "  10:	fd000d00 	str	d0, [x8, #24]\n"
        "  14:	9e660007 	fmov	x7, d0\n"
        "  18:	d2effe08 	mov	x8, #0x7ff0000000000000\n"
        "  1c:	8a0800e7 	and	x7, x7, x8\n"
        "  20:	eb0800ff 	cmp	x7, x8\n"
        "  24:	9a9f07e7 	cset	x7, ne"
    >>,
    ?assertStream(aarch64, Dump, Stream).

%% The single-precision (FLOAT32) variant has no inline support and must fall
%% back to the C primitive.
float_op_float32_unsupported_test() ->
    State0 = ?BACKEND:new(
        ?VARIANT bor ?JIT_VARIANT_FLOAT32, jit_stream_binary, jit_stream_binary:new(0)
    ),
    ?assertEqual(false, ?BACKEND:supports_fp(State0)).

float_op_supported_test() ->
    State0 = ?BACKEND:new(?VARIANT, jit_stream_binary, jit_stream_binary:new(0)),
    ?assertEqual(true, ?BACKEND:supports_fp(State0)).

float_conv_int_test() ->
    State0 = ?BACKEND:new(?VARIANT, jit_stream_binary, jit_stream_binary:new(0)),
    {State1, IntReg} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
    State2 = ?BACKEND:float_conv_int(State1, IntReg, 1),
    Stream = ?BACKEND:stream(State2),
    Dump = <<
        "   0:	aa1903e7 	mov	x7, x25\n"
        "   4:	f9400e68 	ldr	x8, [x19, #24]\n"
        "   8:	9e6200e0 	scvtf	d0, x7\n"
        "   c:	fd000500 	str	d0, [x8, #8]"
    >>,
    ?assertStream(aarch64, Dump, Stream).

float_conv_float_test() ->
    State0 = ?BACKEND:new(?VARIANT, jit_stream_binary, jit_stream_binary:new(0)),
    {State1, BoxedReg} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
    State2 = ?BACKEND:float_conv_float(State1, {free, BoxedReg}, 1),
    Stream = ?BACKEND:stream(State2),
    Dump = <<
        "   0:	aa1903e7 	mov	x7, x25\n"
        "   4:	927ef4e7 	and	x7, x7, #0xfffffffffffffffc\n"
        "   8:	fd4004e0 	ldr	d0, [x7, #8]\n"
        "   c:	f9400e68 	ldr	x8, [x19, #24]\n"
        "  10:	fd000500 	str	d0, [x8, #8]"
    >>,
    ?assertStream(aarch64, Dump, Stream).

%% call_only_or_schedule_next to a label beyond bcc's ±1MB range must use
%% an inverted-condition + unconditional branch pair
call_only_or_schedule_next_far_test() ->
    State0 = ?BACKEND:new(?VARIANT, jit_stream_binary, jit_stream_binary:new(0)),
    State1 = ?BACKEND:jump_table(State0, 2),
    State2 = ?BACKEND:add_label(State1, 1),
    State3 = ?BACKEND:add_label(State2, 2, 16#200000),
    State4 = ?BACKEND:call_only_or_schedule_next(State3, 2, 2#1),
    State5 = ?BACKEND:update_branches(State4),
    Stream = ?BACKEND:stream(State5),
    % After the jump table (3 * 4 bytes) and the pinned-register reduction
    % decrement (1 instruction: subs), at 16#10: b.eq +8; b 0x200000
    <<_:16#10/binary, Code:8/binary, _/binary>> = Stream,
    % b.eq 0x18 (skip over the b); b 0x200000 (Rel = 16#200000 - 16#14)
    ?assertEqual(
        <<
            16#54000040:32/little,
            (16#14000000 bor ((16#200000 - 16#14) div 4)):32/little
        >>,
        Code
    ).

%% jump_to_label_cond fuses a widenable guard into a single conditional branch
%% to a backward label, in place of the two-branch skip + jump form.
jump_to_label_cond_fused_backward_test() ->
    State0 = ?BACKEND:new(?VARIANT, jit_stream_binary, jit_stream_binary:new(0)),
    State1 = ?BACKEND:jump_table(State0, 4),
    LabelOffset = ?BACKEND:offset(State1),
    %% Label 1 sits here; the guard below jumps back to it.
    State2 = ?BACKEND:add_label(State1, 1),
    {State3, RegA} = ?BACKEND:move_to_native_register(State2, {x_reg, 0}),
    %% "jump to label 1 when RegA != 5": a single b.ne back to label 1.
    Fused = ?BACKEND:stream(?BACKEND:jump_to_label_cond(State3, {RegA, '!=', 5}, 1)),
    Fallback = ?BACKEND:stream(
        ?BACKEND:if_block(State3, {RegA, '!=', 5}, fun(BSt0) ->
            ?BACKEND:jump_to_label(BSt0, 1)
        end)
    ),
    ?assert(byte_size(Fused) < byte_size(Fallback)),
    %% The fused guard ends with exactly one b.ne straight to label 1.
    BranchOffset = byte_size(Fused) - 4,
    Rel = LabelOffset - BranchOffset,
    ?assertEqual(jit_aarch64_asm:bcc(ne, Rel), binary:part(Fused, BranchOffset, 4)).

%% The register-test conditions (cbz/cbnz/tbz) are invertible too, so a guard
%% like "jump when Reg != 0" fuses into a single cbnz to a backward label.
jump_to_label_cond_fused_backward_cbnz_test() ->
    State0 = ?BACKEND:new(?VARIANT, jit_stream_binary, jit_stream_binary:new(0)),
    State1 = ?BACKEND:jump_table(State0, 4),
    LabelOffset = ?BACKEND:offset(State1),
    State2 = ?BACKEND:add_label(State1, 1),
    {State3, RegA} = ?BACKEND:move_to_native_register(State2, {x_reg, 0}),
    %% {Reg, '!=', 0} compiles to a cbz skip; fused+inverted it is one cbnz.
    Fused = ?BACKEND:stream(?BACKEND:jump_to_label_cond(State3, {RegA, '!=', 0}, 1)),
    BranchOffset = byte_size(Fused) - 4,
    Rel = LabelOffset - BranchOffset,
    ?assertEqual(jit_aarch64_asm:cbnz(RegA, Rel), binary:part(Fused, BranchOffset, 4)).

%% A forward fused guard branch is emitted optimistically and resolved at
%% finalize (update_branches) to a single conditional branch once the target
%% label offset is known. jit_stream_binary is backtrackable, so the forward
%% path is taken.
jump_to_label_cond_fused_forward_test() ->
    State0 = ?BACKEND:new(?VARIANT, jit_stream_binary, jit_stream_binary:new(0)),
    State1 = ?BACKEND:jump_table(State0, 8),
    {State2, RegA} = ?BACKEND:move_to_native_register(State1, {x_reg, 0}),
    %% Forward guard jump to label 5 (not yet defined): optimistic 4-byte branch.
    State3 = ?BACKEND:jump_to_label_cond(State2, {RegA, '!=', 5}, 5),
    BranchOffset = ?BACKEND:offset(State3) - 4,
    %% Some more code, then define label 5 a short (in-range) distance ahead.
    {State4, _} = ?BACKEND:move_to_native_register(State3, {x_reg, 2}),
    LabelOffset = ?BACKEND:offset(State4),
    State5 = ?BACKEND:add_label(State4, 5),
    State6 = ?BACKEND:update_branches(State5),
    %% Fit -> no overflow, and the placeholder is now a resolved b.ne to label 5.
    ?assertEqual(#{}, ?BACKEND:take_overflows(State6)),
    Stream = ?BACKEND:stream(State6),
    Rel = LabelOffset - BranchOffset,
    ?assertEqual(jit_aarch64_asm:bcc(ne, Rel), binary:part(Stream, BranchOffset, 4)).

%% A forward fused branch whose target lands beyond the bcc reach overflows its
%% 4-byte reservation: update_branches reports it in take_overflows, and the
%% re-emit pass (branch hints pinning it to 8 bytes) produces the
%% inverted-skip + b pair -- the full backtrack contract at unit level.
jump_to_label_cond_fused_forward_far_test() ->
    State0 = ?BACKEND:new(?VARIANT, jit_stream_binary, jit_stream_binary:new(0)),
    State1 = ?BACKEND:jump_table(State0, 8),
    {State2, RegA} = ?BACKEND:move_to_native_register(State1, {x_reg, 0}),
    State3 = ?BACKEND:jump_to_label_cond(State2, {RegA, '!=', 5}, 5),
    BranchOffset = ?BACKEND:offset(State3) - 4,
    %% Place label 5 beyond the +/-1MB bcc reach.
    LabelOffset = 16#200000,
    State4 = ?BACKEND:add_label(State3, 5, LabelOffset),
    State5 = ?BACKEND:update_branches(State4),
    ?assertEqual(#{0 => 8}, ?BACKEND:take_overflows(State5)),
    %% Second pass, as driven by jit:compile's emit_finalize_loop: same emission
    %% with the overflowing branch pinned to 8 bytes.
    StateR0 = ?BACKEND:new(?VARIANT, jit_stream_binary, jit_stream_binary:new(0)),
    StateR1 = ?BACKEND:jump_table(StateR0, 8),
    StateR2 = ?BACKEND:set_branch_hints(StateR1, #{0 => 8}),
    {StateR3, RegA} = ?BACKEND:move_to_native_register(StateR2, {x_reg, 0}),
    StateR4 = ?BACKEND:jump_to_label_cond(StateR3, {RegA, '!=', 5}, 5),
    ?assertEqual(BranchOffset + 8, ?BACKEND:offset(StateR4)),
    StateR5 = ?BACKEND:add_label(StateR4, 5, LabelOffset),
    StateR6 = ?BACKEND:update_branches(StateR5),
    ?assertEqual(#{}, ?BACKEND:take_overflows(StateR6)),
    Stream = ?BACKEND:stream(StateR6),
    %% b.eq skips over the b (8 bytes); b covers the full distance.
    Expected = <<
        (jit_aarch64_asm:bcc(eq, 8))/binary,
        (jit_aarch64_asm:b(LabelOffset - BranchOffset - 4))/binary
    >>,
    ?assertEqual(Expected, binary:part(Stream, BranchOffset, 8)).

%% Every register the allocator can park a VM x register in must have a DWARF
%% number: with -DJIT_DWARF, jit_dwarf:extract_x_reg_locations/2 maps the whole
%% jit_regs contents through dwarf_register_number/1 at every opcode, so a
%% missing clause is a function_clause crash at compile time (it was: the x25-x28
%% home registers were absent, which broke 29% of the corpus).
dwarf_register_number_covers_every_content_register_test() ->
    case erlang:function_exported(?BACKEND, dwarf_register_number, 1) of
        false ->
            %% jit_aarch64 built without -DJIT_DWARF
            ok;
        true ->
            Regs =
                lists:seq(0, 15) ++
                    %% pinned: ctx, jit_state, native_interface, ...
                    [19, 20, 21] ++
                    %% x25-x28: home registers for VM x0-x3
                    [25, 26, 27, 28],
            lists:foreach(
                fun(N) ->
                    Reg = list_to_atom("r" ++ integer_to_list(N)),
                    ?assertEqual(N, ?BACKEND:dwarf_register_number(Reg))
                end,
                Regs
            )
    end.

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
                State2, <<"   0:	aa1903e7 	mov	x7, x25\n   4:	f95000e8 	ldr	x8, [x7, #8192]">>
            )
        end},
        {"move_array_element from index 1024 to an x register", fun() ->
            State0 = large_operand_state(),
            {State1, Base} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
            State2 = ?BACKEND:move_array_element(State1, Base, 1024, {x_reg, 1}),
            large_operand_dump(
                State2,
                <<
                    "   0:	aa1903e7 	mov	x7, x25\n"
                    "   4:	f95000fa 	ldr	x26, [x7, #8192]"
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
                    "   0:	aa1903e7 	mov	x7, x25\n"
                    "   4:	f95000e8 	ldr	x8, [x7, #8192]\n"
                    "   8:	f90006e8 	str	x8, [x23, #8]"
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
                    "   0:	aa1903e7 	mov	x7, x25\n"
                    "   4:	f91000fa 	str	x26, [x7, #8192]"
                >>
            )
        end},
        {"move_to_native_register from a deep y register", fun() ->
            State0 = large_operand_state(),
            {State2, _Reg} = ?BACKEND:move_to_native_register(State0, {y_reg, 200}),
            large_operand_dump(State2, <<"   0:	f94322e7 	ldr	x7, [x23, #1600]">>)
        end},
        {"move_to_vm_register to a deep y register", fun() ->
            State0 = large_operand_state(),
            {State1, Reg} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
            State2 = ?BACKEND:move_to_vm_register(State1, Reg, {y_reg, 200}),
            large_operand_dump(
                State2, <<"   0:	aa1903e7 	mov	x7, x25\n   4:	f90322e7 	str	x7, [x23, #1600]">>
            )
        end},
        {"move_to_vm_register of a large immediate", fun() ->
            State0 = large_operand_state(),
            State2 = ?BACKEND:move_to_vm_register(State0, 16#12345678, {x_reg, 1}),
            large_operand_dump(
                State2,
                <<
                    "   0:	d28acf1a 	mov	x26, #0x5678\n"
                    "   4:	f2a2469a 	movk	x26, #0x1234, lsl #16"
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
                    "   0:	aa1903e7 	mov	x7, x25\n"
                    "   4:	d28468a8 	mov	x8, #0x2345\n"
                    "   8:	f2a00028 	movk	x8, #0x1, lsl #16\n"
                    "   c:	8a0800e7 	and	x7, x7, x8"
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
                    "   0:	aa1903e7 	mov	x7, x25\n"
                    "   4:	d28468a8 	mov	x8, #0x2345\n"
                    "   8:	f2a00028 	movk	x8, #0x1, lsl #16\n"
                    "   c:	aa0800e7 	orr	x7, x7, x8"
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
                    "   0:	aa1903e7 	mov	x7, x25\n"
                    "   4:	d28468a8 	mov	x8, #0x2345\n"
                    "   8:	f2a00028 	movk	x8, #0x1, lsl #16\n"
                    "   c:	ca0800e7 	eor	x7, x7, x8"
                >>
            )
        end},
        {"scratch register of a literal is not reused as a cached immediate", fun() ->
            Ops = [
                fun(S, R) -> element(1, ?BACKEND:and_(S, {free, R}, 16#12345678)) end,
                fun(S, R) -> ?BACKEND:or_(S, R, 16#12345678) end,
                fun(S, R) -> ?BACKEND:xor_(S, R, 16#12345678) end,
                fun(S, R) -> ?BACKEND:add(S, R, 16#12345678) end,
                fun(S, R) -> ?BACKEND:sub(S, R, 16#12345678) end
            ],
            Size = fun(S) -> byte_size(?BACKEND:stream(S)) end,
            lists:foreach(
                fun(Op) ->
                    State0 = large_operand_state(),
                    {State1, Reg} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
                    {State2, NilReg} = ?BACKEND:move_to_native_register(State1, ?TERM_NIL),
                    State3 = ?BACKEND:free_native_registers(State2, [NilReg]),
                    %% NilReg is free but still known to hold nil
                    {State4, NilReg} = ?BACKEND:move_to_native_register(State3, ?TERM_NIL),
                    ?assertEqual(Size(State3), Size(State4)),
                    %% Op needs a scratch register for the literal and takes NilReg
                    State5 = Op(State3, Reg),
                    {State6, _} = ?BACKEND:move_to_native_register(State5, ?TERM_NIL),
                    ?assertEqual(Size(State5) + 4, Size(State6))
                end,
                Ops
            )
        end},
        {"mul by a constant needing a literal", fun() ->
            State0 = large_operand_state(),
            {State1, Reg} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
            State2 = ?BACKEND:mul(State1, Reg, 12345),
            large_operand_dump(
                State2,
                <<
                    "   0:	aa1903e7 	mov	x7, x25\n"
                    "   4:	d2860728 	mov	x8, #0x3039\n"
                    "   8:	9b087ce7 	mul	x7, x7, x8"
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
                    "   0:	aa1903e7 	mov	x7, x25\n"
                    "   4:	d28acf10 	mov	x16, #0x5678\n"
                    "   8:	f2a24690 	movk	x16, #0x1234, lsl #16\n"
                    "   c:	eb1000ff 	cmp	x7, x16\n"
                    "  10:	54000041 	b.ne	0x18\n"
                    "  14:	aa1f03fa 	mov	x26, xzr"
                >>
            )
        end}
    ].

large_operand_state() ->
    ?BACKEND:new(?VARIANT, jit_stream_binary, jit_stream_binary:new(0)).

large_operand_dump(State, Dump) ->
    ?assertStream(aarch64, Dump, ?BACKEND:stream(?BACKEND:flush(State))).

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
                State2, <<"   0:	aa1903e7 	mov	x7, x25\n   4:	f95000e7 	ldr	x7, [x7, #8192]">>
            )
        end},
        {"move_to_array_element of an immediate at index 1024", fun() ->
            State0 = large_operand_state(),
            {State1, Base} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
            State2 = ?BACKEND:move_to_array_element(State1, 42, Base, 1024),
            large_operand_dump(
                State2,
                <<
                    "   0:	aa1903e7 	mov	x7, x25\n"
                    "   4:	d2800548 	mov	x8, #0x2a\n"
                    "   8:	f91000e8 	str	x8, [x7, #8192]"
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
                "   0:	f941ba90 	ldr	x16, [x20, #880]\n"
                "   4:	aa1903e0 	mov	x0, x25\n"
                "   8:	aa1a03e1 	mov	x1, x26\n"
                "   c:	aa1b03e2 	mov	x2, x27\n"
                "  10:	d2800063 	mov	x3, #0x3\n"
                "  14:	a905eab9 	stp	x25, x26, [x21, #88]\n"
                "  18:	f90036bb 	str	x27, [x21, #104]\n"
                "  1c:	f9000eb6 	str	x22, [x21, #24]\n"
                "  20:	f9002ab7 	str	x23, [x21, #80]\n"
                "  24:	f90072be 	str	x30, [x21, #224]\n"
                "  28:	d63f0200 	blr	x16\n"
                "  2c:	f94072be 	ldr	x30, [x21, #224]\n"
                "  30:	f9400eb6 	ldr	x22, [x21, #24]\n"
                "  34:	f9402ab7 	ldr	x23, [x21, #80]\n"
                "  38:	a945eab9 	ldp	x25, x26, [x21, #88]\n"
                "  3c:	f94036bb 	ldr	x27, [x21, #104]\n"
                "  40:	b4000480 	cbz	x0, 0xd0\n"
                "  44:	f90002e0 	str	x0, [x23]\n"
                "  48:	f9402a87 	ldr	x7, [x20, #80]\n"
                "  4c:	f9002eb9 	str	x25, [x21, #88]\n"
                "  50:	f9000eb6 	str	x22, [x21, #24]\n"
                "  54:	f9002ab7 	str	x23, [x21, #80]\n"
                "  58:	b9001278 	str	w24, [x19, #16]\n"
                "  5c:	f90072be 	str	x30, [x21, #224]\n"
                "  60:	f9401a7e 	ldr	x30, [x19, #48]\n"
                "  64:	d61f00e0 	br	x7\n"
                "  68:	d358fbc7 	ubfx	x7, x30, #24, #39\n"
                "  6c:	f94002a8 	ldr	x8, [x21]\n"
                "  70:	f9400108 	ldr	x8, [x8]\n"
                "  74:	f8677908 	ldr	x8, [x8, x7, lsl #3]\n"
                "  78:	f9403d09 	ldr	x9, [x8, #120]\n"
                "  7c:	b4000089 	cbz	x9, 0x8c\n"
                "  80:	d3425fc7 	ubfx	x7, x30, #2, #22\n"
                "  84:	8b070129 	add	x9, x9, x7\n"
                "  88:	d61f0120 	br	x9\n"
                "  8c:	b9001278 	str	w24, [x19, #16]\n"
                "  90:	f9418e90 	ldr	x16, [x20, #792]\n"
                "  94:	f9002eb9 	str	x25, [x21, #88]\n"
                "  98:	f9000eb6 	str	x22, [x21, #24]\n"
                "  9c:	f9002ab7 	str	x23, [x21, #80]\n"
                "  a0:	f90072be 	str	x30, [x21, #224]\n"
                "  a4:	d63f0200 	blr	x16\n"
                "  a8:	37000060 	tbnz	w0, #0, 0xb4\n"
                "  ac:	f9401a7e 	ldr	x30, [x19, #48]\n"
                "  b0:	d65f03c0 	ret\n"
                "  b4:	f9400eb6 	ldr	x22, [x21, #24]\n"
                "  b8:	f9402ab7 	ldr	x23, [x21, #80]\n"
                "  bc:	a945eab9 	ldp	x25, x26, [x21, #88]\n"
                "  c0:	a946f2bb 	ldp	x27, x28, [x21, #104]\n"
                "  c4:	927ef400 	and	x0, x0, #0xfffffffffffffffc\n"
                "  c8:	f94072be 	ldr	x30, [x21, #224]\n"
                "  cc:	d61f0000 	br	x0\n"
                "  d0:	30fffb87 	adr	x7, 0x41\n"
                "  d4:	f9401a88 	ldr	x8, [x20, #48]\n"
                "  d8:	aa0703e0 	mov	x0, x7\n"
                "  dc:	f9000eb6 	str	x22, [x21, #24]\n"
                "  e0:	f9002ab7 	str	x23, [x21, #80]\n"
                "  e4:	b9001278 	str	w24, [x19, #16]\n"
                "  e8:	f90072be 	str	x30, [x21, #224]\n"
                "  ec:	f9401a7e 	ldr	x30, [x19, #48]\n"
                "  f0:	d61f0100 	br	x8"
            >>,
            ?assertStream(aarch64, Dump, Stream)
        end},
        {"M#{K := V}", fun() ->
            Stream = jit_tests_common:compile_opcodes(?BACKEND, ?PUT_MAP_EXACT_ONE_OPCODES),
            Dump = <<
                "   0:	f941be90 	ldr	x16, [x20, #888]\n"
                "   4:	aa1903e0 	mov	x0, x25\n"
                "   8:	aa1a03e1 	mov	x1, x26\n"
                "   c:	aa1b03e2 	mov	x2, x27\n"
                "  10:	d2800063 	mov	x3, #0x3\n"
                "  14:	a905eab9 	stp	x25, x26, [x21, #88]\n"
                "  18:	f90036bb 	str	x27, [x21, #104]\n"
                "  1c:	f9000eb6 	str	x22, [x21, #24]\n"
                "  20:	f9002ab7 	str	x23, [x21, #80]\n"
                "  24:	f90072be 	str	x30, [x21, #224]\n"
                "  28:	d63f0200 	blr	x16\n"
                "  2c:	f94072be 	ldr	x30, [x21, #224]\n"
                "  30:	f9400eb6 	ldr	x22, [x21, #24]\n"
                "  34:	f9402ab7 	ldr	x23, [x21, #80]\n"
                "  38:	a945eab9 	ldp	x25, x26, [x21, #88]\n"
                "  3c:	f94036bb 	ldr	x27, [x21, #104]\n"
                "  40:	f240001f 	tst	x0, #0x1\n"
                "  44:	54000140 	b.eq	0x6c\n"
                "  48:	f1000c1f 	cmp	x0, #0x3\n"
                "  4c:	54000560 	b.eq	0xf8\n"
                "  50:	f9401a87 	ldr	x7, [x20, #48]\n"
                "  54:	30000000 	adr	x0, 0x55\n"
                "  58:	f9000eb6 	str	x22, [x21, #24]\n"
                "  5c:	f9002ab7 	str	x23, [x21, #80]\n"
                "  60:	b9001278 	str	w24, [x19, #16]\n"
                "  64:	f9401a7e 	ldr	x30, [x19, #48]\n"
                "  68:	d61f00e0 	br	x7\n"
                "  6c:	f90002e0 	str	x0, [x23]\n"
                "  70:	f9402a87 	ldr	x7, [x20, #80]\n"
                "  74:	f9002eb9 	str	x25, [x21, #88]\n"
                "  78:	f9000eb6 	str	x22, [x21, #24]\n"
                "  7c:	f9002ab7 	str	x23, [x21, #80]\n"
                "  80:	b9001278 	str	w24, [x19, #16]\n"
                "  84:	f90072be 	str	x30, [x21, #224]\n"
                "  88:	f9401a7e 	ldr	x30, [x19, #48]\n"
                "  8c:	d61f00e0 	br	x7\n"
                "  90:	d358fbc7 	ubfx	x7, x30, #24, #39\n"
                "  94:	f94002a8 	ldr	x8, [x21]\n"
                "  98:	f9400108 	ldr	x8, [x8]\n"
                "  9c:	f8677908 	ldr	x8, [x8, x7, lsl #3]\n"
                "  a0:	f9403d09 	ldr	x9, [x8, #120]\n"
                "  a4:	b4000089 	cbz	x9, 0xb4\n"
                "  a8:	d3425fc7 	ubfx	x7, x30, #2, #22\n"
                "  ac:	8b070129 	add	x9, x9, x7\n"
                "  b0:	d61f0120 	br	x9\n"
                "  b4:	b9001278 	str	w24, [x19, #16]\n"
                "  b8:	f9418e90 	ldr	x16, [x20, #792]\n"
                "  bc:	f9002eb9 	str	x25, [x21, #88]\n"
                "  c0:	f9000eb6 	str	x22, [x21, #24]\n"
                "  c4:	f9002ab7 	str	x23, [x21, #80]\n"
                "  c8:	f90072be 	str	x30, [x21, #224]\n"
                "  cc:	d63f0200 	blr	x16\n"
                "  d0:	37000060 	tbnz	w0, #0, 0xdc\n"
                "  d4:	f9401a7e 	ldr	x30, [x19, #48]\n"
                "  d8:	d65f03c0 	ret\n"
                "  dc:	f9400eb6 	ldr	x22, [x21, #24]\n"
                "  e0:	f9402ab7 	ldr	x23, [x21, #80]\n"
                "  e4:	a945eab9 	ldp	x25, x26, [x21, #88]\n"
                "  e8:	a946f2bb 	ldp	x27, x28, [x21, #104]\n"
                "  ec:	927ef400 	and	x0, x0, #0xfffffffffffffffc\n"
                "  f0:	f94072be 	ldr	x30, [x21, #224]\n"
                "  f4:	d61f0000 	br	x0\n"
                "  f8:	30fffa87 	adr	x7, 0x49\n"
                "  fc:	f9400288 	ldr	x8, [x20]\n"
                " 100:	aa0703e0 	mov	x0, x7\n"
                " 104:	d2802161 	mov	x1, #0x10b\n"
                " 108:	f9000eb6 	str	x22, [x21, #24]\n"
                " 10c:	f9002ab7 	str	x23, [x21, #80]\n"
                " 110:	b9001278 	str	w24, [x19, #16]\n"
                " 114:	f90072be 	str	x30, [x21, #224]\n"
                " 118:	f9401a7e 	ldr	x30, [x19, #48]\n"
                " 11c:	d61f0100 	br	x8"
            >>,
            ?assertStream(aarch64, Dump, Stream)
        end},
        {"M#{K := V} in a guard", fun() ->
            Stream = jit_tests_common:compile_opcodes(
                ?BACKEND, ?PUT_MAP_EXACT_ONE_GUARD_OPCODES
            ),
            Dump = <<
                "   0:	f941be90 	ldr	x16, [x20, #888]\n"
                "   4:	aa1903e0 	mov	x0, x25\n"
                "   8:	aa1a03e1 	mov	x1, x26\n"
                "   c:	aa1b03e2 	mov	x2, x27\n"
                "  10:	d2800063 	mov	x3, #0x3\n"
                "  14:	a905eab9 	stp	x25, x26, [x21, #88]\n"
                "  18:	f90036bb 	str	x27, [x21, #104]\n"
                "  1c:	f9000eb6 	str	x22, [x21, #24]\n"
                "  20:	f9002ab7 	str	x23, [x21, #80]\n"
                "  24:	f90072be 	str	x30, [x21, #224]\n"
                "  28:	d63f0200 	blr	x16\n"
                "  2c:	f94072be 	ldr	x30, [x21, #224]\n"
                "  30:	f9400eb6 	ldr	x22, [x21, #24]\n"
                "  34:	f9402ab7 	ldr	x23, [x21, #80]\n"
                "  38:	a945eab9 	ldp	x25, x26, [x21, #88]\n"
                "  3c:	f94036bb 	ldr	x27, [x21, #104]\n"
                "  40:	f240001f 	tst	x0, #0x1\n"
                "  44:	54000140 	b.eq	0x6c\n"
                "  48:	f1000c1f 	cmp	x0, #0x3\n"
                "  4c:	54fffda0 	b.eq	0x0\n"
                "  50:	f9401a87 	ldr	x7, [x20, #48]\n"
                "  54:	30000000 	adr	x0, 0x55\n"
                "  58:	f9000eb6 	str	x22, [x21, #24]\n"
                "  5c:	f9002ab7 	str	x23, [x21, #80]\n"
                "  60:	b9001278 	str	w24, [x19, #16]\n"
                "  64:	f9401a7e 	ldr	x30, [x19, #48]\n"
                "  68:	d61f00e0 	br	x7\n"
                "  6c:	f90002e0 	str	x0, [x23]\n"
                "  70:	f9402a87 	ldr	x7, [x20, #80]\n"
                "  74:	f9002eb9 	str	x25, [x21, #88]\n"
                "  78:	f9000eb6 	str	x22, [x21, #24]\n"
                "  7c:	f9002ab7 	str	x23, [x21, #80]\n"
                "  80:	b9001278 	str	w24, [x19, #16]\n"
                "  84:	f90072be 	str	x30, [x21, #224]\n"
                "  88:	f9401a7e 	ldr	x30, [x19, #48]\n"
                "  8c:	d61f00e0 	br	x7\n"
                "  90:	d358fbc7 	ubfx	x7, x30, #24, #39\n"
                "  94:	f94002a8 	ldr	x8, [x21]\n"
                "  98:	f9400108 	ldr	x8, [x8]\n"
                "  9c:	f8677908 	ldr	x8, [x8, x7, lsl #3]\n"
                "  a0:	f9403d09 	ldr	x9, [x8, #120]\n"
                "  a4:	b4000089 	cbz	x9, 0xb4\n"
                "  a8:	d3425fc7 	ubfx	x7, x30, #2, #22\n"
                "  ac:	8b070129 	add	x9, x9, x7\n"
                "  b0:	d61f0120 	br	x9\n"
                "  b4:	b9001278 	str	w24, [x19, #16]\n"
                "  b8:	f9418e90 	ldr	x16, [x20, #792]\n"
                "  bc:	f9002eb9 	str	x25, [x21, #88]\n"
                "  c0:	f9000eb6 	str	x22, [x21, #24]\n"
                "  c4:	f9002ab7 	str	x23, [x21, #80]\n"
                "  c8:	f90072be 	str	x30, [x21, #224]\n"
                "  cc:	d63f0200 	blr	x16\n"
                "  d0:	37000060 	tbnz	w0, #0, 0xdc\n"
                "  d4:	f9401a7e 	ldr	x30, [x19, #48]\n"
                "  d8:	d65f03c0 	ret\n"
                "  dc:	f9400eb6 	ldr	x22, [x21, #24]\n"
                "  e0:	f9402ab7 	ldr	x23, [x21, #80]\n"
                "  e4:	a945eab9 	ldp	x25, x26, [x21, #88]\n"
                "  e8:	a946f2bb 	ldp	x27, x28, [x21, #104]\n"
                "  ec:	927ef400 	and	x0, x0, #0xfffffffffffffffc\n"
                "  f0:	f94072be 	ldr	x30, [x21, #224]\n"
                "  f4:	d61f0000 	br	x0"
            >>,
            ?assertStream(aarch64, Dump, Stream)
        end}
    ].

%% Extended registers are trimmed by the call that makes room rather than by one
%% of their own. The exception is an extra root parked after 16 live registers
%% or more: the primitive would trim to the number of roots, one too many.
trim_live_regs_test_() ->
    XReg = <<16#03>>,
    Literal = <<16#47, 16#10>>,
    [
        ?_assertEqual({0, 1, 0}, trim_calls(XReg, <<16#30>>)),
        ?_assertEqual({0, 1, 0}, trim_calls(Literal, <<16#30>>)),
        ?_assertEqual({0, 1, 0}, trim_calls(Literal, <<16#F0>>)),
        ?_assertEqual({1, 0, 1}, trim_calls(Literal, <<16#08, 16>>)),
        ?_assertEqual({1, 0, 1}, trim_calls(Literal, <<16#08, 17>>))
    ].

%% Src#{{x, 1} := {x, 2}, {x, 2} := {x, 1}} with Live registers: the number of
%% calls that trim, and of calls that make room, with and without trimming.
trim_calls(Src, Live) ->
    Stream = jit_tests_common:compile_opcodes(
        ?BACKEND,
        <<155, 16#05, Src/binary, 16#04, Live/binary, 16#17, 16#40, 16#13, 16#23, 16#23, 16#13>>
    ),
    Count = fun(Instruction) ->
        length([I || <<I:4/binary>> <= Stream, I =:= Instruction])
    end,
    {
        Count(jit_aarch64_asm:ldr(r16, {r20, ?PRIM_TRIM_LIVE_REGS * 8})),
        Count(jit_aarch64_asm:mov(r2, ?MEMORY_CAN_SHRINK bor ?MEMORY_TRIM_LIVE_REGS)),
        Count(jit_aarch64_asm:mov(r2, ?MEMORY_CAN_SHRINK))
    }.

%% The roots of a garbage collection are in ctx->x, which has the 16 registers
%% that are not extended ones and a spare slot. The slot is only a root when a
%% term was just parked in it.
root_count_test_() ->
    [
        {
            lists:concat([Name, " with ", Live, " live registers"]),
            ?_assertEqual([min(Live, 16) + Parked], root_counts(Opcode(live_operand(Live))))
        }
     || {Name, Parked, Opcode} <- [
            %% Src#{{x, 1} := {x, 2}, {x, 2} := {x, 1}}, Src being {x, 0} and a literal
            {put_map_exact, 0, fun(Live) ->
                <<155, 16#05, 16#03, 16#04, Live/binary, 16#17, 16#40, 16#13, 16#23, 16#23, 16#13>>
            end},
            {put_map_exact_literal, 1, fun(Live) ->
                <<155, 16#05, 16#47, 16#10, 16#04, Live/binary, 16#17, 16#40, 16#13, 16#23, 16#23,
                    16#13>>
            end},
            {bs_get_tail, 0, fun(Live) -> <<165, 16#03, 16#13, Live/binary>> end},
            %% The match context is in {x, 20}
            {bs_get_tail_extended, 1, fun(Live) -> <<165, 16#0B, 20, 16#13, Live/binary>> end},
            {bs_start_match3, 0, fun(Live) -> <<166, 16#15, 16#03, Live/binary, 16#13>> end},
            {bs_get_binary2, 1, fun(Live) ->
                <<119, 16#15, 16#03, Live/binary, 16#13, 16#80, 16#00, 16#23>>
            end},
            {bs_init_bits, 0, fun(Live) ->
                <<137, 16#05, 16#03, 16#00, Live/binary, 16#00, 16#13>>
            end},
            {bs_init_bits_literal, 0, fun(Live) ->
                <<137, 16#05, 16#08, 40, 16#00, Live/binary, 16#00, 16#13>>
            end},
            {bs_append, 0, fun(Live) ->
                <<134, 16#05, 16#13, 16#00, Live/binary, 16#80, 16#03, 16#00, 16#13>>
            end}
        ],
        Live <- [15, 16, 17, 20]
    ].

live_operand(Live) when Live < 16 -> <<(Live bsl 4)>>;
live_operand(Live) -> <<16#08, Live>>.

%% The numbers of roots that are passed to PRIM_MEMORY_ENSURE_FREE_WITH_ROOTS
root_counts(Opcodes) ->
    Stream = jit_tests_common:compile_opcodes(?BACKEND, Opcodes),
    Instructions = [I || <<I:4/binary>> <= Stream],
    root_counts0(Instructions, [{jit_aarch64_asm:mov(r1, N), N} || N <- lists:seq(0, 31)]).

root_counts0([MovR1, MovR2 | Tail], Counts) ->
    CanShrink = jit_aarch64_asm:mov(r2, ?MEMORY_CAN_SHRINK),
    CanShrinkAndTrim = jit_aarch64_asm:mov(r2, ?MEMORY_CAN_SHRINK bor ?MEMORY_TRIM_LIVE_REGS),
    case lists:keyfind(MovR1, 1, Counts) of
        {MovR1, N} when MovR2 =:= CanShrink orelse MovR2 =:= CanShrinkAndTrim ->
            [N | root_counts0(Tail, Counts)];
        _ ->
            root_counts0([MovR2 | Tail], Counts)
    end;
root_counts0(_, _Counts) ->
    [].

%% test_heap 2 1: ctx->heap_slack_limit is compared with what is free besides
%% the 2 words, and the call of the primitive is after the function. The code
%% after the branch is the handler of the final OP_INT_CALL_END.
test_heap_test() ->
    Code = jit_tests_common:compile_opcodes(?BACKEND, ?TEST_HEAP_OPCODES),
    Dump =
        <<
            "   0:	cb1602e7 	sub	x7, x23, x22\n"
            "   4:	d10040e7 	sub	x7, x7, #0x10\n"
            "   8:	f940d2a8 	ldr	x8, [x21, #416]\n"
            "   c:	eb0800ff 	cmp	x7, x8\n"
            "  10:	54000462 	b.cs	0x9c\n"
            "  14:	f9402a87 	ldr	x7, [x20, #80]\n"
            "  18:	f9002eb9 	str	x25, [x21, #88]\n"
            "  1c:	f9000eb6 	str	x22, [x21, #24]\n"
            "  20:	f9002ab7 	str	x23, [x21, #80]\n"
            "  24:	b9001278 	str	w24, [x19, #16]\n"
            "  28:	f90072be 	str	x30, [x21, #224]\n"
            "  2c:	f9401a7e 	ldr	x30, [x19, #48]\n"
            "  30:	d61f00e0 	br	x7\n"
            "  34:	d358fbc7 	ubfx	x7, x30, #24, #39\n"
            "  38:	f94002a8 	ldr	x8, [x21]\n"
            "  3c:	f9400108 	ldr	x8, [x8]\n"
            "  40:	f8677908 	ldr	x8, [x8, x7, lsl #3]\n"
            "  44:	f9403d09 	ldr	x9, [x8, #120]\n"
            "  48:	b4000089 	cbz	x9, 0x58\n"
            "  4c:	d3425fc7 	ubfx	x7, x30, #2, #22\n"
            "  50:	8b070129 	add	x9, x9, x7\n"
            "  54:	d61f0120 	br	x9\n"
            "  58:	b9001278 	str	w24, [x19, #16]\n"
            "  5c:	f9418e90 	ldr	x16, [x20, #792]\n"
            "  60:	f9002eb9 	str	x25, [x21, #88]\n"
            "  64:	f9000eb6 	str	x22, [x21, #24]\n"
            "  68:	f9002ab7 	str	x23, [x21, #80]\n"
            "  6c:	f90072be 	str	x30, [x21, #224]\n"
            "  70:	d63f0200 	blr	x16\n"
            "  74:	37000060 	tbnz	w0, #0, 0x80\n"
            "  78:	f9401a7e 	ldr	x30, [x19, #48]\n"
            "  7c:	d65f03c0 	ret\n"
            "  80:	f9400eb6 	ldr	x22, [x21, #24]\n"
            "  84:	f9402ab7 	ldr	x23, [x21, #80]\n"
            "  88:	a945eab9 	ldp	x25, x26, [x21, #88]\n"
            "  8c:	a946f2bb 	ldp	x27, x28, [x21, #104]\n"
            "  90:	927ef400 	and	x0, x0, #0xfffffffffffffffc\n"
            "  94:	f94072be 	ldr	x30, [x21, #224]\n"
            "  98:	d61f0000 	br	x0\n"
            "  9c:	f9403290 	ldr	x16, [x20, #96]\n"
            "  a0:	d2800040 	mov	x0, #0x2\n"
            "  a4:	d2800021 	mov	x1, #0x1\n"
            "  a8:	f9002eb9 	str	x25, [x21, #88]\n"
            "  ac:	f9000eb6 	str	x22, [x21, #24]\n"
            "  b0:	f9002ab7 	str	x23, [x21, #80]\n"
            "  b4:	f90072be 	str	x30, [x21, #224]\n"
            "  b8:	d63f0200 	blr	x16\n"
            "  bc:	f94072be 	ldr	x30, [x21, #224]\n"
            "  c0:	f9400eb6 	ldr	x22, [x21, #24]\n"
            "  c4:	f9402ab7 	ldr	x23, [x21, #80]\n"
            "  c8:	f9402eb9 	ldr	x25, [x21, #88]\n"
            "  cc:	36000040 	tbz	w0, #0, 0xd4\n"
            "  d0:	17ffffd1 	b	0x14\n"
            "  d4:	30fff967 	adr	x7, 0x1\n"
            "  d8:	f9401a88 	ldr	x8, [x20, #48]\n"
            "  dc:	aa0703e0 	mov	x0, x7\n"
            "  e0:	f9000eb6 	str	x22, [x21, #24]\n"
            "  e4:	f9002ab7 	str	x23, [x21, #80]\n"
            "  e8:	b9001278 	str	w24, [x19, #16]\n"
            "  ec:	f90072be 	str	x30, [x21, #224]\n"
            "  f0:	f9401a7e 	ldr	x30, [x19, #48]\n"
            "  f4:	d61f0100 	br	x8"
        >>,
    ?assertStream(aarch64, Dump, Code).

load_literal_test_() ->
    [
        {"two literals", fun() ->
            Stream = jit_tests_common:compile_opcodes(?BACKEND, ?LOAD_LITERALS_OPCODES),
            Dump = <<
                "   0:	58fa18a7 	ldr	x7, 0xffffffffffff4314\n"
                "   4:	b4000827 	cbz	x7, 0x108\n"
                "   8:	f90002e7 	str	x7, [x23]\n"
                "   c:	58fa1887 	ldr	x7, 0xffffffffffff431c\n"
                "  10:	b4000867 	cbz	x7, 0x11c\n"
                "  14:	f90006e7 	str	x7, [x23, #8]\n"
                "  18:	f9402a87 	ldr	x7, [x20, #80]\n"
                "  1c:	f9002eb9 	str	x25, [x21, #88]\n"
                "  20:	f9000eb6 	str	x22, [x21, #24]\n"
                "  24:	f9002ab7 	str	x23, [x21, #80]\n"
                "  28:	b9001278 	str	w24, [x19, #16]\n"
                "  2c:	f90072be 	str	x30, [x21, #224]\n"
                "  30:	f9401a7e 	ldr	x30, [x19, #48]\n"
                "  34:	d61f00e0 	br	x7\n"
                "  38:	d358fbc7 	ubfx	x7, x30, #24, #39\n"
                "  3c:	f94002a8 	ldr	x8, [x21]\n"
                "  40:	f9400108 	ldr	x8, [x8]\n"
                "  44:	f8677908 	ldr	x8, [x8, x7, lsl #3]\n"
                "  48:	f9403d09 	ldr	x9, [x8, #120]\n"
                "  4c:	b4000089 	cbz	x9, 0x5c\n"
                "  50:	d3425fc7 	ubfx	x7, x30, #2, #22\n"
                "  54:	8b070129 	add	x9, x9, x7\n"
                "  58:	d61f0120 	br	x9\n"
                "  5c:	b9001278 	str	w24, [x19, #16]\n"
                "  60:	f9418e90 	ldr	x16, [x20, #792]\n"
                "  64:	f9002eb9 	str	x25, [x21, #88]\n"
                "  68:	f9000eb6 	str	x22, [x21, #24]\n"
                "  6c:	f9002ab7 	str	x23, [x21, #80]\n"
                "  70:	f90072be 	str	x30, [x21, #224]\n"
                "  74:	d63f0200 	blr	x16\n"
                "  78:	37000060 	tbnz	w0, #0, 0x84\n"
                "  7c:	f9401a7e 	ldr	x30, [x19, #48]\n"
                "  80:	d65f03c0 	ret\n"
                "  84:	f9400eb6 	ldr	x22, [x21, #24]\n"
                "  88:	f9402ab7 	ldr	x23, [x21, #80]\n"
                "  8c:	a945eab9 	ldp	x25, x26, [x21, #88]\n"
                "  90:	a946f2bb 	ldp	x27, x28, [x21, #104]\n"
                "  94:	927ef400 	and	x0, x0, #0xfffffffffffffffc\n"
                "  98:	f94072be 	ldr	x30, [x21, #224]\n"
                "  9c:	d61f0000 	br	x0\n"
                "  a0:	a9bf7bef 	stp	x15, x30, [sp, #-16]!\n"
                "  a4:	f9403a90 	ldr	x16, [x20, #112]\n"
                "  a8:	a9bf27e8 	stp	x8, x9, [sp, #-16]!\n"
                "  ac:	a9bf2fea 	stp	x10, x11, [sp, #-16]!\n"
                "  b0:	a9bf37ec 	stp	x12, x13, [sp, #-16]!\n"
                "  b4:	a9bf0fee 	stp	x14, x3, [sp, #-16]!\n"
                "  b8:	a9bf17e4 	stp	x4, x5, [sp, #-16]!\n"
                "  bc:	a9bf0be6 	stp	x6, x2, [sp, #-16]!\n"
                "  c0:	a9bf03e1 	stp	x1, x0, [sp, #-16]!\n"
                "  c4:	58ffee40 	ldr	x0, 0xfffffffffffffe8c\n"
                "  c8:	aa0703e1 	mov	x1, x7\n"
                "  cc:	f9000eb6 	str	x22, [x21, #24]\n"
                "  d0:	f9002ab7 	str	x23, [x21, #80]\n"
                "  d4:	d63f0200 	blr	x16\n"
                "  d8:	aa0003e7 	mov	x7, x0\n"
                "  dc:	a8c103e1 	ldp	x1, x0, [sp], #16\n"
                "  e0:	a8c10be6 	ldp	x6, x2, [sp], #16\n"
                "  e4:	a8c117e4 	ldp	x4, x5, [sp], #16\n"
                "  e8:	a8c10fee 	ldp	x14, x3, [sp], #16\n"
                "  ec:	a8c137ec 	ldp	x12, x13, [sp], #16\n"
                "  f0:	a8c12fea 	ldp	x10, x11, [sp], #16\n"
                "  f4:	a8c127e8 	ldp	x8, x9, [sp], #16\n"
                "  f8:	f9400eb6 	ldr	x22, [x21, #24]\n"
                "  fc:	f9402ab7 	ldr	x23, [x21, #80]\n"
                " 100:	a8c17bef 	ldp	x15, x30, [sp], #16\n"
                " 104:	d65f03c0 	ret\n"
                " 108:	d2800027 	mov	x7, #0x1\n"
                " 10c:	f90072be 	str	x30, [x21, #224]\n"
                " 110:	97ffffe4 	bl	0xa0\n"
                " 114:	f94072be 	ldr	x30, [x21, #224]\n"
                " 118:	17ffffbc 	b	0x8\n"
                " 11c:	d2800047 	mov	x7, #0x2\n"
                " 120:	f90072be 	str	x30, [x21, #224]\n"
                " 124:	97ffffdf 	bl	0xa0\n"
                " 128:	f94072be 	ldr	x30, [x21, #224]\n"
                " 12c:	17ffffba 	b	0x14"
            >>,
            ?assertStream(aarch64, Dump, Stream)
        end},
        {"literals in use", fun() ->
            Stream = jit_tests_common:compile_opcodes(?BACKEND, ?LOAD_LIVE_LITERALS_OPCODES),
            Dump = <<
                "   0:	58fa18a7 	ldr	x7, 0xffffffffffff4314\n"
                "   4:	b40009e7 	cbz	x7, 0x140\n"
                "   8:	58fa18a8 	ldr	x8, 0xffffffffffff431c\n"
                "   c:	b4000d88 	cbz	x8, 0x1bc\n"
                "  10:	58fa18a9 	ldr	x9, 0xffffffffffff4324\n"
                "  14:	b4001129 	cbz	x9, 0x238\n"
                "  18:	f941ba90 	ldr	x16, [x20, #880]\n"
                "  1c:	aa0703e0 	mov	x0, x7\n"
                "  20:	aa0803e1 	mov	x1, x8\n"
                "  24:	aa0903e2 	mov	x2, x9\n"
                "  28:	d2800003 	mov	x3, #0x0\n"
                "  2c:	f9000eb6 	str	x22, [x21, #24]\n"
                "  30:	f9002ab7 	str	x23, [x21, #80]\n"
                "  34:	f90072be 	str	x30, [x21, #224]\n"
                "  38:	d63f0200 	blr	x16\n"
                "  3c:	f94072be 	ldr	x30, [x21, #224]\n"
                "  40:	f9400eb6 	ldr	x22, [x21, #24]\n"
                "  44:	f9402ab7 	ldr	x23, [x21, #80]\n"
                "  48:	b4001020 	cbz	x0, 0x24c\n"
                "  4c:	f90002e0 	str	x0, [x23]\n"
                "  50:	f9402a87 	ldr	x7, [x20, #80]\n"
                "  54:	f9002eb9 	str	x25, [x21, #88]\n"
                "  58:	f9000eb6 	str	x22, [x21, #24]\n"
                "  5c:	f9002ab7 	str	x23, [x21, #80]\n"
                "  60:	b9001278 	str	w24, [x19, #16]\n"
                "  64:	f90072be 	str	x30, [x21, #224]\n"
                "  68:	f9401a7e 	ldr	x30, [x19, #48]\n"
                "  6c:	d61f00e0 	br	x7\n"
                "  70:	d358fbc7 	ubfx	x7, x30, #24, #39\n"
                "  74:	f94002a8 	ldr	x8, [x21]\n"
                "  78:	f9400108 	ldr	x8, [x8]\n"
                "  7c:	f8677908 	ldr	x8, [x8, x7, lsl #3]\n"
                "  80:	f9403d09 	ldr	x9, [x8, #120]\n"
                "  84:	b4000089 	cbz	x9, 0x94\n"
                "  88:	d3425fc7 	ubfx	x7, x30, #2, #22\n"
                "  8c:	8b070129 	add	x9, x9, x7\n"
                "  90:	d61f0120 	br	x9\n"
                "  94:	b9001278 	str	w24, [x19, #16]\n"
                "  98:	f9418e90 	ldr	x16, [x20, #792]\n"
                "  9c:	f9002eb9 	str	x25, [x21, #88]\n"
                "  a0:	f9000eb6 	str	x22, [x21, #24]\n"
                "  a4:	f9002ab7 	str	x23, [x21, #80]\n"
                "  a8:	f90072be 	str	x30, [x21, #224]\n"
                "  ac:	d63f0200 	blr	x16\n"
                "  b0:	37000060 	tbnz	w0, #0, 0xbc\n"
                "  b4:	f9401a7e 	ldr	x30, [x19, #48]\n"
                "  b8:	d65f03c0 	ret\n"
                "  bc:	f9400eb6 	ldr	x22, [x21, #24]\n"
                "  c0:	f9402ab7 	ldr	x23, [x21, #80]\n"
                "  c4:	a945eab9 	ldp	x25, x26, [x21, #88]\n"
                "  c8:	a946f2bb 	ldp	x27, x28, [x21, #104]\n"
                "  cc:	927ef400 	and	x0, x0, #0xfffffffffffffffc\n"
                "  d0:	f94072be 	ldr	x30, [x21, #224]\n"
                "  d4:	d61f0000 	br	x0\n"
                "  d8:	a9bf7bef 	stp	x15, x30, [sp, #-16]!\n"
                "  dc:	f9403a90 	ldr	x16, [x20, #112]\n"
                "  e0:	a9bf27e8 	stp	x8, x9, [sp, #-16]!\n"
                "  e4:	a9bf2fea 	stp	x10, x11, [sp, #-16]!\n"
                "  e8:	a9bf37ec 	stp	x12, x13, [sp, #-16]!\n"
                "  ec:	a9bf0fee 	stp	x14, x3, [sp, #-16]!\n"
                "  f0:	a9bf17e4 	stp	x4, x5, [sp, #-16]!\n"
                "  f4:	a9bf0be6 	stp	x6, x2, [sp, #-16]!\n"
                "  f8:	a9bf03e1 	stp	x1, x0, [sp, #-16]!\n"
                "  fc:	58ffec80 	ldr	x0, 0xfffffffffffffe8c\n"
                " 100:	aa0703e1 	mov	x1, x7\n"
                " 104:	f9000eb6 	str	x22, [x21, #24]\n"
                " 108:	f9002ab7 	str	x23, [x21, #80]\n"
                " 10c:	d63f0200 	blr	x16\n"
                " 110:	aa0003e7 	mov	x7, x0\n"
                " 114:	a8c103e1 	ldp	x1, x0, [sp], #16\n"
                " 118:	a8c10be6 	ldp	x6, x2, [sp], #16\n"
                " 11c:	a8c117e4 	ldp	x4, x5, [sp], #16\n"
                " 120:	a8c10fee 	ldp	x14, x3, [sp], #16\n"
                " 124:	a8c137ec 	ldp	x12, x13, [sp], #16\n"
                " 128:	a8c12fea 	ldp	x10, x11, [sp], #16\n"
                " 12c:	a8c127e8 	ldp	x8, x9, [sp], #16\n"
                " 130:	f9400eb6 	ldr	x22, [x21, #24]\n"
                " 134:	f9402ab7 	ldr	x23, [x21, #80]\n"
                " 138:	a8c17bef 	ldp	x15, x30, [sp], #16\n"
                " 13c:	d65f03c0 	ret\n"
                " 140:	d2800027 	mov	x7, #0x1\n"
                " 144:	f90072be 	str	x30, [x21, #224]\n"
                " 148:	97ffffe4 	bl	0xd8\n"
                " 14c:	f94072be 	ldr	x30, [x21, #224]\n"
                " 150:	17ffffae 	b	0x8\n"
                " 154:	a9bf7bef 	stp	x15, x30, [sp, #-16]!\n"
                " 158:	f9403a90 	ldr	x16, [x20, #112]\n"
                " 15c:	a9bf27e7 	stp	x7, x9, [sp, #-16]!\n"
                " 160:	a9bf2fea 	stp	x10, x11, [sp, #-16]!\n"
                " 164:	a9bf37ec 	stp	x12, x13, [sp, #-16]!\n"
                " 168:	a9bf0fee 	stp	x14, x3, [sp, #-16]!\n"
                " 16c:	a9bf17e4 	stp	x4, x5, [sp, #-16]!\n"
                " 170:	a9bf0be6 	stp	x6, x2, [sp, #-16]!\n"
                " 174:	a9bf03e1 	stp	x1, x0, [sp, #-16]!\n"
                " 178:	58ffe8a0 	ldr	x0, 0xfffffffffffffe8c\n"
                " 17c:	aa0803e1 	mov	x1, x8\n"
                " 180:	f9000eb6 	str	x22, [x21, #24]\n"
                " 184:	f9002ab7 	str	x23, [x21, #80]\n"
                " 188:	d63f0200 	blr	x16\n"
                " 18c:	aa0003e8 	mov	x8, x0\n"
                " 190:	a8c103e1 	ldp	x1, x0, [sp], #16\n"
                " 194:	a8c10be6 	ldp	x6, x2, [sp], #16\n"
                " 198:	a8c117e4 	ldp	x4, x5, [sp], #16\n"
                " 19c:	a8c10fee 	ldp	x14, x3, [sp], #16\n"
                " 1a0:	a8c137ec 	ldp	x12, x13, [sp], #16\n"
                " 1a4:	a8c12fea 	ldp	x10, x11, [sp], #16\n"
                " 1a8:	a8c127e7 	ldp	x7, x9, [sp], #16\n"
                " 1ac:	f9400eb6 	ldr	x22, [x21, #24]\n"
                " 1b0:	f9402ab7 	ldr	x23, [x21, #80]\n"
                " 1b4:	a8c17bef 	ldp	x15, x30, [sp], #16\n"
                " 1b8:	d65f03c0 	ret\n"
                " 1bc:	d2800048 	mov	x8, #0x2\n"
                " 1c0:	f90072be 	str	x30, [x21, #224]\n"
                " 1c4:	97ffffe4 	bl	0x154\n"
                " 1c8:	f94072be 	ldr	x30, [x21, #224]\n"
                " 1cc:	17ffff91 	b	0x10\n"
                " 1d0:	a9bf7bef 	stp	x15, x30, [sp, #-16]!\n"
                " 1d4:	f9403a90 	ldr	x16, [x20, #112]\n"
                " 1d8:	a9bf23e7 	stp	x7, x8, [sp, #-16]!\n"
                " 1dc:	a9bf2fea 	stp	x10, x11, [sp, #-16]!\n"
                " 1e0:	a9bf37ec 	stp	x12, x13, [sp, #-16]!\n"
                " 1e4:	a9bf0fee 	stp	x14, x3, [sp, #-16]!\n"
                " 1e8:	a9bf17e4 	stp	x4, x5, [sp, #-16]!\n"
                " 1ec:	a9bf0be6 	stp	x6, x2, [sp, #-16]!\n"
                " 1f0:	a9bf03e1 	stp	x1, x0, [sp, #-16]!\n"
                " 1f4:	58ffe4c0 	ldr	x0, 0xfffffffffffffe8c\n"
                " 1f8:	aa0903e1 	mov	x1, x9\n"
                " 1fc:	f9000eb6 	str	x22, [x21, #24]\n"
                " 200:	f9002ab7 	str	x23, [x21, #80]\n"
                " 204:	d63f0200 	blr	x16\n"
                " 208:	aa0003e9 	mov	x9, x0\n"
                " 20c:	a8c103e1 	ldp	x1, x0, [sp], #16\n"
                " 210:	a8c10be6 	ldp	x6, x2, [sp], #16\n"
                " 214:	a8c117e4 	ldp	x4, x5, [sp], #16\n"
                " 218:	a8c10fee 	ldp	x14, x3, [sp], #16\n"
                " 21c:	a8c137ec 	ldp	x12, x13, [sp], #16\n"
                " 220:	a8c12fea 	ldp	x10, x11, [sp], #16\n"
                " 224:	a8c123e7 	ldp	x7, x8, [sp], #16\n"
                " 228:	f9400eb6 	ldr	x22, [x21, #24]\n"
                " 22c:	f9402ab7 	ldr	x23, [x21, #80]\n"
                " 230:	a8c17bef 	ldp	x15, x30, [sp], #16\n"
                " 234:	d65f03c0 	ret\n"
                " 238:	d2800069 	mov	x9, #0x3\n"
                " 23c:	f90072be 	str	x30, [x21, #224]\n"
                " 240:	97ffffe4 	bl	0x1d0\n"
                " 244:	f94072be 	ldr	x30, [x21, #224]\n"
                " 248:	17ffff74 	b	0x18\n"
                " 24c:	30ffefe7 	adr	x7, 0x49\n"
                " 250:	f9401a88 	ldr	x8, [x20, #48]\n"
                " 254:	aa0703e0 	mov	x0, x7\n"
                " 258:	f9000eb6 	str	x22, [x21, #24]\n"
                " 25c:	f9002ab7 	str	x23, [x21, #80]\n"
                " 260:	b9001278 	str	w24, [x19, #16]\n"
                " 264:	f90072be 	str	x30, [x21, #224]\n"
                " 268:	f9401a7e 	ldr	x30, [x19, #48]\n"
                " 26c:	d61f0100 	br	x8"
            >>,
            ?assertStream(aarch64, Dump, Stream)
        end},
        {"far literal", fun() ->
            Stream = jit_tests_common:compile_opcodes(?BACKEND, ?LOAD_FAR_LITERAL_OPCODES),
            Dump = <<
                "   0:	58fefa67 	ldr	x7, 0xffffffffffffdf4c\n"
                "   4:	b40007c7 	cbz	x7, 0xfc\n"
                "   8:	f90002e7 	str	x7, [x23]\n"
                "   c:	f9402a87 	ldr	x7, [x20, #80]\n"
                "  10:	f9002eb9 	str	x25, [x21, #88]\n"
                "  14:	f9000eb6 	str	x22, [x21, #24]\n"
                "  18:	f9002ab7 	str	x23, [x21, #80]\n"
                "  1c:	b9001278 	str	w24, [x19, #16]\n"
                "  20:	f90072be 	str	x30, [x21, #224]\n"
                "  24:	f9401a7e 	ldr	x30, [x19, #48]\n"
                "  28:	d61f00e0 	br	x7\n"
                "  2c:	d358fbc7 	ubfx	x7, x30, #24, #39\n"
                "  30:	f94002a8 	ldr	x8, [x21]\n"
                "  34:	f9400108 	ldr	x8, [x8]\n"
                "  38:	f8677908 	ldr	x8, [x8, x7, lsl #3]\n"
                "  3c:	f9403d09 	ldr	x9, [x8, #120]\n"
                "  40:	b4000089 	cbz	x9, 0x50\n"
                "  44:	d3425fc7 	ubfx	x7, x30, #2, #22\n"
                "  48:	8b070129 	add	x9, x9, x7\n"
                "  4c:	d61f0120 	br	x9\n"
                "  50:	b9001278 	str	w24, [x19, #16]\n"
                "  54:	f9418e90 	ldr	x16, [x20, #792]\n"
                "  58:	f9002eb9 	str	x25, [x21, #88]\n"
                "  5c:	f9000eb6 	str	x22, [x21, #24]\n"
                "  60:	f9002ab7 	str	x23, [x21, #80]\n"
                "  64:	f90072be 	str	x30, [x21, #224]\n"
                "  68:	d63f0200 	blr	x16\n"
                "  6c:	37000060 	tbnz	w0, #0, 0x78\n"
                "  70:	f9401a7e 	ldr	x30, [x19, #48]\n"
                "  74:	d65f03c0 	ret\n"
                "  78:	f9400eb6 	ldr	x22, [x21, #24]\n"
                "  7c:	f9402ab7 	ldr	x23, [x21, #80]\n"
                "  80:	a945eab9 	ldp	x25, x26, [x21, #88]\n"
                "  84:	a946f2bb 	ldp	x27, x28, [x21, #104]\n"
                "  88:	927ef400 	and	x0, x0, #0xfffffffffffffffc\n"
                "  8c:	f94072be 	ldr	x30, [x21, #224]\n"
                "  90:	d61f0000 	br	x0\n"
                "  94:	a9bf7bef 	stp	x15, x30, [sp, #-16]!\n"
                "  98:	f9403a90 	ldr	x16, [x20, #112]\n"
                "  9c:	a9bf27e8 	stp	x8, x9, [sp, #-16]!\n"
                "  a0:	a9bf2fea 	stp	x10, x11, [sp, #-16]!\n"
                "  a4:	a9bf37ec 	stp	x12, x13, [sp, #-16]!\n"
                "  a8:	a9bf0fee 	stp	x14, x3, [sp, #-16]!\n"
                "  ac:	a9bf17e4 	stp	x4, x5, [sp, #-16]!\n"
                "  b0:	a9bf0be6 	stp	x6, x2, [sp, #-16]!\n"
                "  b4:	a9bf03e1 	stp	x1, x0, [sp, #-16]!\n"
                "  b8:	58ffeea0 	ldr	x0, 0xfffffffffffffe8c\n"
                "  bc:	aa0703e1 	mov	x1, x7\n"
                "  c0:	f9000eb6 	str	x22, [x21, #24]\n"
                "  c4:	f9002ab7 	str	x23, [x21, #80]\n"
                "  c8:	d63f0200 	blr	x16\n"
                "  cc:	aa0003e7 	mov	x7, x0\n"
                "  d0:	a8c103e1 	ldp	x1, x0, [sp], #16\n"
                "  d4:	a8c10be6 	ldp	x6, x2, [sp], #16\n"
                "  d8:	a8c117e4 	ldp	x4, x5, [sp], #16\n"
                "  dc:	a8c10fee 	ldp	x14, x3, [sp], #16\n"
                "  e0:	a8c137ec 	ldp	x12, x13, [sp], #16\n"
                "  e4:	a8c12fea 	ldp	x10, x11, [sp], #16\n"
                "  e8:	a8c127e8 	ldp	x8, x9, [sp], #16\n"
                "  ec:	f9400eb6 	ldr	x22, [x21, #24]\n"
                "  f0:	f9402ab7 	ldr	x23, [x21, #80]\n"
                "  f4:	a8c17bef 	ldp	x15, x30, [sp], #16\n"
                "  f8:	d65f03c0 	ret\n"
                "  fc:	d2827107 	mov	x7, #0x1388\n"
                " 100:	f90072be 	str	x30, [x21, #224]\n"
                " 104:	97ffffe4 	bl	0x94\n"
                " 108:	f94072be 	ldr	x30, [x21, #224]\n"
                " 10c:	17ffffbf 	b	0x8"
            >>,
            ?assertStream(aarch64, Dump, Stream)
        end}
    ].

%% The constants end 40 bytes before the code: with ?CONSTANTS_COUNTS, that are
%% 88 bytes of atoms, 30 functions and 6000 literals, they start at -49328.
module_constants_test_() ->
    [
        {"atom", fun() ->
            Dump = <<
                "   0:	18f9fae7 	ldr	w7, 0xffffffffffff3f5c"
            >>,
            ?assertStream(aarch64, Dump, constant_code(get_module_atom_term, 3, 0))
        end},
        {"atom, far from the start of the code", fun() ->
            Dump = <<
                "   0:	d0fff4e7 	adrp	x7, 0xffffffffffe9e000\n"
                "   4:	b94f5ce7 	ldr	w7, [x7, #3932]"
            >>,
            ?assertStream(aarch64, Dump, constant_code(get_module_atom_term, 3, 1400000))
        end},
        {"imported BIF, far from the start of the code", fun() ->
            Dump = <<
                "   0:	f0fff4e7 	adrp	x7, 0xffffffffffe9f000\n"
                "   4:	f9401ce7 	ldr	x7, [x7, #56]"
            >>,
            ?assertStream(
                aarch64, Dump, constant_code(move_imported_bif_to_native_register, 3, 1400000)
            )
        end}
        | [
            {
                lists:flatten(io_lib:format("address of ~s ~p at ~p", [Function, Index, PC])),
                fun() ->
                    ?assertEqual(
                        {Load, Offset - 49328}, decode_load(constant_code(Function, Index, PC), PC)
                    )
                end
            }
         || {Function, Index, Load, Offset} <- [
                {get_module_atom_term, 1, ldr_w, 4},
                {get_module_atom_term, 20, ldr_w, 80},
                {move_imported_bif_to_native_register, 0, ldr, 88 + 24},
                {move_imported_bif_to_native_register, 29, ldr, 88 + 29 * 40 + 24}
            ],
            % An ldr reaches 1 MiB before: around the last address for this one
            PC <-
                [0, 4, 4092, 4096] ++
                    lists:seq(
                        1048576 - 49328 + (Offset band -4) - 8, 1048576 - 49328 + Offset + 8, 4
                    ) ++
                    [1048572, 1048576, 1052668, 1052672, 100000000]
        ]
    ].

constant_code(Function, Index, PC) ->
    State0 = ?BACKEND:set_constants_counts(
        ?BACKEND:new(?VARIANT, jit_stream_offset_mock, jit_stream_offset_mock:new(0)),
        ?CONSTANTS_COUNTS
    ),
    % element 3 of #state{} is the stream
    State1 = setelement(3, State0, jit_stream_offset_mock:new(PC)),
    PC = ?BACKEND:offset(State1),
    {State2, _Reg} = ?BACKEND:Function(State1, Index),
    {PC, Code} = ?BACKEND:stream(State2),
    Code.

%% Address that is read, from the start of the code, by a load of a constant that
%% is at PC.
decode_load(<<Instr:32/little, Rest/binary>>, PC) ->
    case <<Instr:32>> of
        <<16#58, Imm:19/signed, _:5>> ->
            {ldr, PC + Imm * 4};
        <<16#18, Imm:19/signed, _:5>> ->
            {ldr_w, PC + Imm * 4};
        <<1:1, ImmLo:2, 16#10:5, ImmHi:19/signed, Reg:5>> ->
            Page = (PC div 4096 + ImmHi * 4 + ImmLo) * 4096,
            <<Load:32/little, _/binary>> = Rest,
            case <<Load:32>> of
                <<16#3E5:10, Imm:12, Reg:5, Reg:5>> -> {ldr, Page + Imm * 8};
                <<16#2E5:10, Imm:12, Reg:5, Reg:5>> -> {ldr_w, Page + Imm * 4}
            end
    end.
