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

-module(jit_arm32_tests).

-ifdef(TEST).
-include_lib("eunit/include/eunit.hrl").
-endif.

-include("jit/include/jit.hrl").
-include("jit/src/term.hrl").
-include("jit/src/default_atoms.hrl").
-include("jit/src/primitives.hrl").
-include("jit_tests_common.hrl").

-define(BACKEND, jit_arm32).

% disassembly obtained with:
%  arm-elf-objdump -D -b binary -marm -z

word_size_test() ->
    ?assertEqual(4, ?BACKEND:word_size()).

new_test() ->
    State = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    ?assertEqual([], ?BACKEND:used_regs(State)),
    Available = ?BACKEND:available_regs(State),
    ?assertEqual(7, length(Available)),
    ?assert(lists:member(r0, Available)),
    ?assert(lists:member(r1, Available)),
    ?assert(lists:member(r2, Available)),
    ?assert(lists:member(r3, Available)),
    ?assert(lists:member(r4, Available)),
    ?assert(lists:member(r5, Available)),
    ?assert(lists:member(r6, Available)).

add_overflow_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    {State1, RegA} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
    {State2, RegB} = ?BACKEND:move_to_native_register(State1, {x_reg, 1}),
    State3 = ?BACKEND:add_overflow(State2, RegA, RegB),
    Stream = ?BACKEND:stream(State3),
    Dump =
        <<
            "   0:	e599602c 	ldr	r6, [r9, #44]	@ 0x2c\n"
            "   4:	e5995030 	ldr	r5, [r9, #48]	@ 0x30\n"
            "   8:	e0966005 	adds	r6, r6, r5"
        >>,
    ?assertStream(arm32, Dump, Stream).

%% test_heap 2 1: ctx->heap_slack_limit is compared with what is free besides
%% the 2 words, and the call of the primitive is after the function. The code
%% after the branch is the handler of the final OP_INT_CALL_END.
test_heap_test() ->
    Code = jit_tests_common:compile_opcodes(?BACKEND, ?TEST_HEAP_OPCODES),
    Dump =
        <<
            "   0:\te599600c \tldr\tr6, [r9, #12]\n"
            "   4:\te0486006 \tsub\tr6, r8, r6\n"
            "   8:\te2466008 \tsub\tr6, r6, #8\n"
            "   c:\te599c0dc \tldr\tip, [r9, #220]\t@ 0xdc\n"
            "  10:\te156000c \tcmp\tr6, ip\n"
            "  14:\t2a000003 \tbcs\t0x28\n"
            "  18:\te5976028 \tldr\tr6, [r7, #40]\t@ 0x28\n"
            "  1c:\te5898028 \tstr\tr8, [r9, #40]\t@ 0x28\n"
            "  20:\te58ab008 \tstr\tfp, [sl, #8]\n"
            "  24:\te12fff16 \tbx\tr6\n"
            "  28:\te5976030 \tldr\tr6, [r7, #48]\t@ 0x30\n"
            "  2c:\te92d4040 \tpush\t{r6, lr}\n"
            "  30:\te3a00002 \tmov\tr0, #2\n"
            "  34:\te3a01001 \tmov\tr1, #1\n"
            "  38:\te5898028 \tstr\tr8, [r9, #40]\t@ 0x28\n"
            "  3c:\te12fff36 \tblx\tr6\n"
            "  40:\te1a05000 \tmov\tr5, r0\n"
            "  44:\te8bd4040 \tpop\t{r6, lr}\n"
            "  48:\te5998028 \tldr\tr8, [r9, #40]\t@ 0x28\n"
            "  4c:\te3150001 \ttst\tr5, #1\n"
            "  50:\t1a000004 \tbne\t0x68\n"
            "  54:\te5976018 \tldr\tr6, [r7, #24]\n"
            "  58:\te3a0000c \tmov\tr0, #12\n"
            "  5c:\te5898028 \tstr\tr8, [r9, #40]\t@ 0x28\n"
            "  60:\te58ab008 \tstr\tfp, [sl, #8]\n"
            "  64:\te12fff16 \tbx\tr6\n"
            "  68:\teaffffea \tb\t0x18"
        >>,
    ?assertStream(arm32, Dump, Code).

sub_overflow_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    {State1, RegA} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
    {State2, RegB} = ?BACKEND:move_to_native_register(State1, {x_reg, 1}),
    State3 = ?BACKEND:sub_overflow(State2, RegA, RegB),
    Stream = ?BACKEND:stream(State3),
    Dump =
        <<
            "   0:	e599602c 	ldr	r6, [r9, #44]	@ 0x2c\n"
            "   4:	e5995030 	ldr	r5, [r9, #48]	@ 0x30\n"
            "   8:	e0566005 	subs	r6, r6, r5"
        >>,
    ?assertStream(arm32, Dump, Stream).

mul_overflow_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    {State1, RegA} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
    {State2, RegB} = ?BACKEND:move_to_native_register(State1, {x_reg, 1}),
    State3 = ?BACKEND:mul_overflow(State2, RegA, RegB),
    Stream = ?BACKEND:stream(State3),
    Dump =
        <<
            "   0:	e599602c 	ldr	r6, [r9, #44]	@ 0x2c\n"
            "   4:	e5995030 	ldr	r5, [r9, #48]	@ 0x30\n"
            "   8:	e3c6600f 	bic	r6, r6, #15\n"
            "   c:	e1a05245 	asr	r5, r5, #4\n"
            "  10:	e0c43596 	smull	r3, r4, r6, r5\n"
            "  14:	e1a02fc3 	asr	r2, r3, #31\n"
            "  18:	e1540002 	cmp	r4, r2\n"
            "  1c:	e1a06003 	mov	r6, r3"
        >>,
    ?assertStream(arm32, Dump, Stream).

if_block_overflow_set_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    {State1, RegA} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
    {State2, RegB} = ?BACKEND:move_to_native_register(State1, {x_reg, 1}),
    State3 = ?BACKEND:add_overflow(State2, RegA, RegB),
    State4 = ?BACKEND:if_block(State3, overflow_set, fun(BSt0) ->
        ?BACKEND:move_to_vm_register(BSt0, RegA, {x_reg, 2})
    end),
    Stream = ?BACKEND:stream(State4),
    Dump =
        <<
            "   0:	e599602c 	ldr	r6, [r9, #44]	@ 0x2c\n"
            "   4:	e5995030 	ldr	r5, [r9, #48]	@ 0x30\n"
            "   8:	e0966005 	adds	r6, r6, r5\n"
            "   c:	7a000000 	bvc	0x14\n"
            "  10:	e5896034 	str	r6, [r9, #52]	@ 0x34"
        >>,
    ?assertStream(arm32, Dump, Stream).

call_primitive_0_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    {State1, ResultReg} = ?BACKEND:call_primitive(State0, 0, [ctx, jit_state]),
    ?assert(is_atom(ResultReg)),
    Stream = ?BACKEND:stream(State1),
    Dump =
        <<
            "   0:	e5976000 	ldr	r6, [r7]\n"
            "   4:	e92d4040 	push	{r6, lr}\n"
            "   8:	e5898028 	str	r8, [r9, #40]	@ 0x28\n"
            "   c:	e12fff36 	blx	r6\n"
            "  10:	e1a05000 	mov	r5, r0\n"
            "  14:	e8bd4040 	pop	{r6, lr}\n"
            "  18:	e5998028 	ldr	r8, [r9, #40]	@ 0x28"
        >>,
    ?assertStream(arm32, Dump, Stream).

call_primitive_1_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    {State1, ResultReg} = ?BACKEND:call_primitive(State0, 1, [ctx, jit_state]),
    ?assert(is_atom(ResultReg)),
    Stream = ?BACKEND:stream(State1),
    Dump =
        <<
            "   0:	e5976004 	ldr	r6, [r7, #4]\n"
            "   4:	e92d4040 	push	{r6, lr}\n"
            "   8:	e5898028 	str	r8, [r9, #40]	@ 0x28\n"
            "   c:	e12fff36 	blx	r6\n"
            "  10:	e1a05000 	mov	r5, r0\n"
            "  14:	e8bd4040 	pop	{r6, lr}\n"
            "  18:	e5998028 	ldr	r8, [r9, #40]	@ 0x28"
        >>,
    ?assertStream(arm32, Dump, Stream).

call_primitive_5_args_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    State1 = ?BACKEND:call_primitive_last(State0, ?PRIM_ALLOCATE, [ctx, jit_state, 16, 32, 2]),
    Stream = ?BACKEND:stream(State1),
    Dump =
        <<
            "   0:	e5976014 	ldr	r6, [r7, #20]\n"
            "   4:	e3a00010 	mov	r0, #16\n"
            "   8:	e3a01020 	mov	r1, #32\n"
            "   c:	e3a02002 	mov	r2, #2\n"
            "  10:	e5898028 	str	r8, [r9, #40]	@ 0x28\n"
            "  14:	e58ab008 	str	fp, [sl, #8]\n"
            "  18:	e12fff16 	bx	r6"
        >>,
    ?assertStream(arm32, Dump, Stream).

call_primitive_6_args_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    {State1, RegA} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
    {State2, RegA} = ?BACKEND:and_(State1, {free, RegA}, ?TERM_PRIMARY_CLEAR_MASK),
    {State3, OtherReg} = ?BACKEND:move_to_native_register(State2, {x_reg, 1}),
    {State4, _ResultReg} = ?BACKEND:call_primitive(State3, ?PRIM_BITSTRING_EXTRACT_INTEGER, [
        ctx, jit_state, {free, RegA}, 64, 8, {free, OtherReg}
    ]),
    Stream = ?BACKEND:stream(State4),
    Dump =
        <<
            "   0:	e599602c 	ldr	r6, [r9, #44]	@ 0x2c\n"
            "   4:	e3c66003 	bic	r6, r6, #3\n"
            "   8:	e5995030 	ldr	r5, [r9, #48]	@ 0x30\n"
            "   c:	e59740b8 	ldr	r4, [r7, #184]	@ 0xb8\n"
            "  10:	e92d4010 	push	{r4, lr}\n"
            "  14:	e1a00006 	mov	r0, r6\n"
            "  18:	e3a01040 	mov	r1, #64	@ 0x40\n"
            "  1c:	e3a02008 	mov	r2, #8\n"
            "  20:	e1a03005 	mov	r3, r5\n"
            "  24:	e5898028 	str	r8, [r9, #40]	@ 0x28\n"
            "  28:	e12fff34 	blx	r4\n"
            "  2c:	e1a06000 	mov	r6, r0\n"
            "  30:	e8bd4010 	pop	{r4, lr}\n"
            "  34:	e5998028 	ldr	r8, [r9, #40]	@ 0x28"
        >>,
    ?assertStream(arm32, Dump, Stream).

move_to_vm_register_x_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    {State1, Reg} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
    State2 = ?BACKEND:move_to_vm_register(State1, Reg, {x_reg, 1}),
    State3 = ?BACKEND:free_native_registers(State2, [Reg]),
    ?BACKEND:assert_all_native_free(State3),
    Stream = ?BACKEND:stream(State3),
    Dump =
        <<
            "   0:	e599602c 	ldr	r6, [r9, #44]	@ 0x2c\n"
            "   4:	e5896030 	str	r6, [r9, #48]	@ 0x30"
        >>,
    ?assertStream(arm32, Dump, Stream).

move_to_vm_register_y_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    {State1, Reg} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
    State2 = ?BACKEND:move_to_vm_register(State1, Reg, {y_reg, 0}),
    State3 = ?BACKEND:free_native_registers(State2, [Reg]),
    ?BACKEND:assert_all_native_free(State3),
    Stream = ?BACKEND:stream(State3),
    Dump =
        <<
            "   0:	e599602c 	ldr	r6, [r9, #44]	@ 0x2c\n"
            "   4:	e5886000 	str	r6, [r8]"
        >>,
    ?assertStream(arm32, Dump, Stream).

jump_table_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    State1 = ?BACKEND:jump_table(State0, 3),
    Stream = ?BACKEND:stream(State1),
    % 4 entries (0..3) * 4 bytes each = 16 bytes
    ?assertEqual(16, byte_size(Stream)).

add_label_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    State1 = ?BACKEND:jump_table(State0, 3),
    State2 = ?BACKEND:add_label(State1, 1),
    State3 = ?BACKEND:add_label(State2, 2),
    ?assertEqual(16, ?BACKEND:offset(State3)).

and_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    {State1, Reg} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
    {State2, _Reg2} = ?BACKEND:and_(State1, {free, Reg}, 16#FC),
    Stream = ?BACKEND:stream(State2),
    Dump =
        <<
            "   0:	e599602c 	ldr	r6, [r9, #44]	@ 0x2c\n"
            "   4:	e20660fc 	and	r6, r6, #252	@ 0xfc"
        >>,
    ?assertStream(arm32, Dump, Stream).

or_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    {State1, Reg} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
    State2 = ?BACKEND:or_(State1, Reg, 16#0F),
    Stream = ?BACKEND:stream(State2),
    Dump =
        <<
            "   0:	e599602c 	ldr	r6, [r9, #44]	@ 0x2c\n"
            "   4:	e386600f 	orr	r6, r6, #15"
        >>,
    ?assertStream(arm32, Dump, Stream).

shift_left_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    {State1, Reg} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
    State2 = ?BACKEND:shift_left(State1, Reg, 2),
    Stream = ?BACKEND:stream(State2),
    Dump =
        <<
            "   0:	e599602c 	ldr	r6, [r9, #44]	@ 0x2c\n"
            "   4:	e1a06106 	lsl	r6, r6, #2"
        >>,
    ?assertStream(arm32, Dump, Stream).

shift_right_test_() ->
    [
        ?_test(begin
            State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
            {State1, Reg} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
            {State2, Reg} = ?BACKEND:shift_right(State1, {free, Reg}, 4),
            Stream = ?BACKEND:stream(State2),
            Dump =
                <<
                    "   0:	e599602c 	ldr	r6, [r9, #44]	@ 0x2c\n"
                    "   4:	e1a06226 	lsr	r6, r6, #4"
                >>,
            ?assertStream(arm32, Dump, Stream)
        end),
        ?_test(begin
            State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
            {State1, Reg} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
            {State2, OtherReg} = ?BACKEND:shift_right(State1, Reg, 4),
            ?assertNotEqual(OtherReg, Reg),
            Stream = ?BACKEND:stream(State2),
            Dump =
                <<
                    "   0:	e599602c 	ldr	r6, [r9, #44]	@ 0x2c\n"
                    "   4:	e1a05226 	lsr	r5, r6, #4"
                >>,
            ?assertStream(arm32, Dump, Stream)
        end)
    ].

add_immediate_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    {State1, Reg} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
    State2 = ?BACKEND:add(State1, Reg, 42),
    Stream = ?BACKEND:stream(State2),
    Dump =
        <<
            "   0:	e599602c 	ldr	r6, [r9, #44]	@ 0x2c\n"
            "   4:	e286602a 	add	r6, r6, #42	@ 0x2a"
        >>,
    ?assertStream(arm32, Dump, Stream).

sub_immediate_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    {State1, Reg} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
    State2 = ?BACKEND:sub(State1, Reg, 42),
    Stream = ?BACKEND:stream(State2),
    Dump =
        <<
            "   0:	e599602c 	ldr	r6, [r9, #44]	@ 0x2c\n"
            "   4:	e246602a 	sub	r6, r6, #42	@ 0x2a"
        >>,
    ?assertStream(arm32, Dump, Stream).

decrement_reductions_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    State1 = ?BACKEND:jump_table(State0, 2),
    State2 = ?BACKEND:add_label(State1, 1),
    State3 = ?BACKEND:decrement_reductions_and_maybe_schedule_next(State2, 2#1),
    Stream = ?BACKEND:stream(State3),
    Dump =
        <<
            "   0:	ffffffff 			@ <UNDEFINED> instruction: 0xffffffff\n"
            "   4:	ea000000 	b	0xc\n"
            "   8:	ffffffff 			@ <UNDEFINED> instruction: 0xffffffff\n"
            "   c:	e25bb001 	subs	fp, fp, #1\n"
            "  10:	1a000006 	bne	0x30\n"
            "  14:	e28f6014 	add	r6, pc, #20\n"
            "  18:	e58a6004 	str	r6, [sl, #4]\n"
            "  1c:	e5976008 	ldr	r6, [r7, #8]\n"
            "  20:	e3a00001 	mov	r0, #1\n"
            "  24:	e5898028 	str	r8, [r9, #40]	@ 0x28\n"
            "  28:	e58ab008 	str	fp, [sl, #8]\n"
            "  2c:	e12fff16 	bx	r6"
        >>,
    ?assertStream(arm32, Dump, Stream).

debugger_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    State1 = ?BACKEND:debugger(State0),
    Stream = ?BACKEND:stream(State1),
    % BKPT is a single 4-byte ARM instruction
    ?assertEqual(4, byte_size(Stream)).

flush_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    State1 = ?BACKEND:flush(State0),
    Stream = ?BACKEND:stream(State1),
    ?assertEqual(0, byte_size(Stream)).

xor_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    {State1, Reg} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
    State2 = ?BACKEND:xor_(State1, Reg, 16#FF),
    Stream = ?BACKEND:stream(State2),
    Dump =
        <<
            "   0:	e599602c 	ldr	r6, [r9, #44]	@ 0x2c\n"
            "   4:	e22660ff 	eor	r6, r6, #255	@ 0xff"
        >>,
    ?assertStream(arm32, Dump, Stream).

mul_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    {State1, Reg} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
    State2 = ?BACKEND:mul(State1, Reg, 4),
    Stream = ?BACKEND:stream(State2),
    Dump =
        <<
            "   0:	e599602c 	ldr	r6, [r9, #44]	@ 0x2c\n"
            "   4:	e1a06106 	lsl	r6, r6, #2"
        >>,
    ?assertStream(arm32, Dump, Stream).

return_if_not_equal_to_ctx_test_() ->
    {setup,
        fun() ->
            ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0))
        end,
        fun(State0) ->
            [
                ?_test(begin
                    {State1, ResultReg} = ?BACKEND:call_primitive(
                        State0, ?PRIM_PROCESS_SIGNAL_MESSAGES, [ctx, jit_state]
                    ),
                    State2 = ?BACKEND:return_if_not_equal_to_ctx(State1, {free, ResultReg}),
                    Stream = ?BACKEND:stream(State2),
                    Dump =
                        <<
                            "   0:	e5976054 	ldr	r6, [r7, #84]	@ 0x54\n"
                            "   4:	e92d4040 	push	{r6, lr}\n"
                            "   8:	e5898028 	str	r8, [r9, #40]	@ 0x28\n"
                            "   c:	e12fff36 	blx	r6\n"
                            "  10:	e1a05000 	mov	r5, r0\n"
                            "  14:	e8bd4040 	pop	{r6, lr}\n"
                            "  18:	e5998028 	ldr	r8, [r9, #40]	@ 0x28\n"
                            "  1c:	e1550009 	cmp	r5, r9\n"
                            "  20:	0a000001 	beq	0x2c\n"
                            "  24:	e1a00005 	mov	r0, r5\n"
                            "  28:	e12fff1e 	bx	lr"
                        >>,
                    ?assertStream(arm32, Dump, Stream)
                end),
                ?_test(begin
                    {State1, ResultReg} = ?BACKEND:call_primitive(
                        State0, ?PRIM_PROCESS_SIGNAL_MESSAGES, [ctx, jit_state]
                    ),
                    {State2, OtherReg} = ?BACKEND:copy_to_native_register(State1, ResultReg),
                    State3 = ?BACKEND:return_if_not_equal_to_ctx(State2, {free, OtherReg}),
                    Stream = ?BACKEND:stream(State3),
                    Dump =
                        <<
                            "   0:	e5976054 	ldr	r6, [r7, #84]	@ 0x54\n"
                            "   4:	e92d4040 	push	{r6, lr}\n"
                            "   8:	e5898028 	str	r8, [r9, #40]	@ 0x28\n"
                            "   c:	e12fff36 	blx	r6\n"
                            "  10:	e1a05000 	mov	r5, r0\n"
                            "  14:	e8bd4040 	pop	{r6, lr}\n"
                            "  18:	e5998028 	ldr	r8, [r9, #40]	@ 0x28\n"
                            "  1c:	e1a06005 	mov	r6, r5\n"
                            "  20:	e1560009 	cmp	r6, r9\n"
                            "  24:	0a000001 	beq	0x30\n"
                            "  28:	e1a00006 	mov	r0, r6\n"
                            "  2c:	e12fff1e 	bx	lr"
                        >>,
                    ?assertStream(arm32, Dump, Stream)
                end)
            ]
        end}.

%% A frame can have any size, and any registers can be free.
frame_test_() ->
    [
        {
            lists:flatten(io_lib:format("~s, ~B words, ~w used", [Function, NWords, Used])),
            ?_test(begin
                State0 = ?BACKEND:new(
                    ?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)
                ),
                {State1, Regs} = lists:foldl(
                    fun(X, {StateAcc, RegsAcc}) ->
                        {StateAcc1, Reg} = ?BACKEND:move_to_native_register(StateAcc, {x_reg, X}),
                        {StateAcc1, [Reg | RegsAcc]}
                    end,
                    {State0, []},
                    lists:seq(1, Used)
                ),
                LoadsSize = byte_size(?BACKEND:stream(State1)),
                State2 = ?BACKEND:Function(State1, NWords),
                <<_:LoadsSize/binary, Code/binary>> = ?BACKEND:stream(State2),
                ?assertStream(arm32, Dump, Code),
                ?assertEqual(lists:sort(Regs), lists:sort(?BACKEND:used_regs(State2)))
            end)
        }
     || {Function, NWords, Used, Dump} <- [
            {pop_frame, 0, 0, <<
                "   0:	e8b80003 	ldm	r8!, {r0, r1}\n"
                "   4:	e1c907f0 	strd	r0, [r9, #112]	@ 0x70"
            >>},
            {pop_frame, 3, 0, <<
                "   0:	e288800c 	add	r8, r8, #12\n"
                "   4:	e8b80003 	ldm	r8!, {r0, r1}\n"
                "   8:	e1c907f0 	strd	r0, [r9, #112]	@ 0x70"
            >>},
            {pop_frame, 3, 5, <<
                "   0:	e288800c 	add	r8, r8, #12\n"
                "   4:	e8b80003 	ldm	r8!, {r0, r1}\n"
                "   8:	e1c907f0 	strd	r0, [r9, #112]	@ 0x70"
            >>},
            {pop_frame, 257, 0, <<
                "   0:	e2888004 	add	r8, r8, #4\n"
                "   4:	e2888b01 	add	r8, r8, #1024	@ 0x400\n"
                "   8:	e8b80003 	ldm	r8!, {r0, r1}\n"
                "   c:	e1c907f0 	strd	r0, [r9, #112]	@ 0x70"
            >>},
            {allocate_frame_fast, 0, 0, <<
                "   0:	e1c907d0 	ldrd	r0, [r9, #112]	@ 0x70\n"
                "   4:	e9280003 	stmdb	r8!, {r0, r1}"
            >>},
            {allocate_frame_fast, 3, 0, <<
                "   0:	e1c907d0 	ldrd	r0, [r9, #112]	@ 0x70\n"
                "   4:	e9280003 	stmdb	r8!, {r0, r1}\n"
                "   8:	e248800c 	sub	r8, r8, #12"
            >>},
            {allocate_frame_fast, 257, 0, <<
                "   0:	e1c907d0 	ldrd	r0, [r9, #112]	@ 0x70\n"
                "   4:	e9280003 	stmdb	r8!, {r0, r1}\n"
                "   8:	e2488004 	sub	r8, r8, #4\n"
                "   c:	e2488b01 	sub	r8, r8, #1024	@ 0x400"
            >>}
        ]
    ].

%% Without two registers that ldrd and strd can take, the words of the continuation
%% pointer are loaded and stored one at a time
frame_without_pair_test_() ->
    {setup,
        fun() ->
            State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
            {State1, Regs} = lists:foldl(
                fun(X, {StateAcc, RegsAcc}) ->
                    {StateAcc1, Reg} = ?BACKEND:move_to_native_register(StateAcc, {x_reg, X}),
                    {StateAcc1, [Reg | RegsAcc]}
                end,
                {State0, []},
                lists:seq(1, 7)
            ),
            [r0, r1, r2, r3, r4, r5, r6] = Regs,
            State2 = ?BACKEND:free_native_registers(State1, [r1, r4]),
            {State2, byte_size(?BACKEND:stream(State2))}
        end,
        fun({State, LoadsSize}) ->
            [
                ?_test(begin
                    State1 = ?BACKEND:pop_frame(State, 1),
                    <<_:LoadsSize/binary, Code/binary>> = ?BACKEND:stream(State1),
                    Dump = <<
                        "   0:	e2888004 	add	r8, r8, #4\n"
                        "   4:	e8b80012 	ldm	r8!, {r1, r4}\n"
                        "   8:	e5891070 	str	r1, [r9, #112]	@ 0x70\n"
                        "   c:	e5894074 	str	r4, [r9, #116]	@ 0x74"
                    >>,
                    ?assertStream(arm32, Dump, Code)
                end),
                ?_test(begin
                    State1 = ?BACKEND:allocate_frame_fast(State, 1),
                    <<_:LoadsSize/binary, Code/binary>> = ?BACKEND:stream(State1),
                    Dump = <<
                        "   0:	e5991070 	ldr	r1, [r9, #112]	@ 0x70\n"
                        "   4:	e5994074 	ldr	r4, [r9, #116]	@ 0x74\n"
                        "   8:	e9280012 	stmdb	r8!, {r1, r4}\n"
                        "   c:	e2488004 	sub	r8, r8, #4"
                    >>,
                    ?assertStream(arm32, Dump, Code)
                end)
            ]
        end}.

%% What was in the registers of the continuation pointer is not known any more, nor
%% are the y registers.
pop_frame_cache_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    Values = [{x_reg, 0}, {x_reg, 1}, {y_reg, 0}, {x_reg, 2}, {x_reg, 3}, {x_reg, 4}, {x_reg, 5}],
    {State1, Regs} = lists:foldl(
        fun(Value, {StateAcc, RegsAcc}) ->
            {StateAcc1, Reg} = ?BACKEND:move_to_native_register(StateAcc, Value),
            {StateAcc1, [Reg | RegsAcc]}
        end,
        {State0, []},
        Values
    ),
    [r0, r1, r2, r3, r4, r5, r6] = Regs,
    State2 = ?BACKEND:pop_frame(?BACKEND:free_native_registers(State1, Regs), 1),
    IsLoaded = fun(Value) ->
        {State3, _} = ?BACKEND:move_to_native_register(State2, Value),
        byte_size(?BACKEND:stream(State3)) > byte_size(?BACKEND:stream(State2))
    end,
    ?assertEqual([{y_reg, 0}, {x_reg, 4}, {x_reg, 5}], lists:filter(IsLoaded, Values)).

return_to_cp_address_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    State1 = ?BACKEND:return_to_cp_address(State0),
    Stream = ?BACKEND:stream(State1),
    Dump =
        <<
            "   0:	e1c907d0 	ldrd	r0, [r9, #112]	@ 0x70\n"
            "   4:	e5916040 	ldr	r6, [r1, #64]	@ 0x40\n"
            "   8:	e3560000 	cmp	r6, #0\n"
            "   c:	0a000001 	beq	0x18\n"
            "  10:	e58a1000 	str	r1, [sl]\n"
            "  14:	e12fff10 	bx	r0"
        >>,
    ?assertStream(arm32, Dump, Stream).

increment_sp_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    State1 = ?BACKEND:increment_sp(State0, 7),
    Stream = ?BACKEND:stream(State1),
    Dump =
        <<
            "   0:	e288801c 	add	r8, r8, #28"
        >>,
    ?assertStream(arm32, Dump, Stream).

%% Not every multiple of 4 is a rotated byte: from 255 y registers on, the size of a
%% frame may need two instructions. There are 1024 y registers at most.
frame_size_test_() ->
    Sizes = [0, 1, 253, 254, 255, 256, 257, 258, 300, 499, 500, 1000, 1023, 1024],
    New = fun() ->
        ?BACKEND:set_constants_counts(
            ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)), {3, 3, 3}
        )
    end,
    [
        {
            lists:flatten(io_lib:format("~s, ~p y registers", [Name, N])),
            ?_assertEqual(Bytes, change_of_e(?BACKEND:stream(Emit(New(), N))))
        }
     || N <- Sizes,
        {Name, Bytes, Emit} <-
            [
                {"deallocate", (N + 2) * 4, fun(State, _) ->
                    ?BACKEND:increment_sp(State, N + 2)
                end},
                {"trim", N * 4, fun(State, _) -> ?BACKEND:increment_sp(State, N) end}
            ] ++
                % jit:op_allocate/5 calls the primitive for larger ones
                [
                    {"allocate", -(N + 2) * 4, fun ?BACKEND:allocate_frame_fast/2}
                 || N < 500
                ] ++
                % the primitive pops larger ones
                [
                    {"call_ext_last", (N + 2) * 4, fun(State, _) ->
                        ?BACKEND:call_ext_last_direct(State, ?PRIM_CALL_EXT_DIRECT, 1, N, [
                            ctx, jit_state, offset, 1, 1, N
                        ])
                    end}
                 || N < 1023
                ]
    ].

%% What add r8, r8, #imm, sub r8, r8, #imm, ldm r8!, {Low, High} and
%% stmdb r8!, {Low, High} in a code add to r8
change_of_e(Code) ->
    lists:sum([
        case <<Instruction:32>> of
            <<16#E288:16, 8:4, Imm:12>> -> rotated_byte(Imm);
            <<16#E248:16, 8:4, Imm:12>> -> -rotated_byte(Imm);
            <<16#E8B8:16, _:16>> -> 8;
            <<16#E928:16, _:16>> -> -8;
            _ -> 0
        end
     || <<Instruction:32/little>> <= Code
    ]).

rotated_byte(Imm) ->
    Rotate = 2 * (Imm bsr 8),
    Byte = Imm band 255,
    ((Byte bsr Rotate) bor (Byte bsl (32 - Rotate))) band 16#FFFFFFFF.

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
                        fun(BSt0) -> ?BACKEND:add(BSt0, RegB, 2) end
                    ),
                    Stream = ?BACKEND:stream(State1),
                    Dump =
                        <<
                            "   0:	e599602c 	ldr	r6, [r9, #44]	@ 0x2c\n"
                            "   4:	e5995030 	ldr	r5, [r9, #48]	@ 0x30\n"
                            "   8:	e3560000 	cmp	r6, #0\n"
                            "   c:	5a000000 	bpl	0x14\n"
                            "  10:	e2855002 	add	r5, r5, #2"
                        >>,
                    ?assertStream(arm32, Dump, Stream),
                    ?assertEqual([RegA, RegB], ?BACKEND:used_regs(State1))
                end),
                ?_test(begin
                    State1 = ?BACKEND:if_block(
                        State0,
                        {RegA, '<', RegB},
                        fun(BSt0) -> ?BACKEND:add(BSt0, RegB, 2) end
                    ),
                    Stream = ?BACKEND:stream(State1),
                    Dump =
                        <<
                            "   0:	e599602c 	ldr	r6, [r9, #44]	@ 0x2c\n"
                            "   4:	e5995030 	ldr	r5, [r9, #48]	@ 0x30\n"
                            "   8:	e1560005 	cmp	r6, r5\n"
                            "   c:	aa000000 	bge	0x14\n"
                            "  10:	e2855002 	add	r5, r5, #2"
                        >>,
                    ?assertStream(arm32, Dump, Stream),
                    ?assertEqual([RegA, RegB], ?BACKEND:used_regs(State1))
                end),
                ?_test(begin
                    State1 = ?BACKEND:if_block(
                        State0,
                        {RegA, '<', 42},
                        fun(BSt0) -> ?BACKEND:add(BSt0, RegB, 2) end
                    ),
                    Stream = ?BACKEND:stream(State1),
                    Dump =
                        <<
                            "   0:	e599602c 	ldr	r6, [r9, #44]	@ 0x2c\n"
                            "   4:	e5995030 	ldr	r5, [r9, #48]	@ 0x30\n"
                            "   8:	e356002a 	cmp	r6, #42	@ 0x2a\n"
                            "   c:	aa000000 	bge	0x14\n"
                            "  10:	e2855002 	add	r5, r5, #2"
                        >>,
                    ?assertStream(arm32, Dump, Stream),
                    ?assertEqual([RegA, RegB], ?BACKEND:used_regs(State1))
                end),
                ?_test(begin
                    State1 = ?BACKEND:if_block(
                        State0,
                        {RegA, '<', 1024},
                        fun(BSt0) -> ?BACKEND:add(BSt0, RegB, 2) end
                    ),
                    Stream = ?BACKEND:stream(State1),
                    Dump =
                        <<
                            "   0:	e599602c 	ldr	r6, [r9, #44]	@ 0x2c\n"
                            "   4:	e5995030 	ldr	r5, [r9, #48]	@ 0x30\n"
                            "   8:	e3560b01 	cmp	r6, #1024	@ 0x400\n"
                            "   c:	aa000000 	bge	0x14\n"
                            "  10:	e2855002 	add	r5, r5, #2"
                        >>,
                    ?assertStream(arm32, Dump, Stream),
                    ?assertEqual([RegA, RegB], ?BACKEND:used_regs(State1))
                end),
                ?_test(begin
                    State1 = ?BACKEND:if_block(
                        State0,
                        {RegA, '==', 0},
                        fun(BSt0) -> ?BACKEND:add(BSt0, RegB, 2) end
                    ),
                    Stream = ?BACKEND:stream(State1),
                    Dump =
                        <<
                            "   0:	e599602c 	ldr	r6, [r9, #44]	@ 0x2c\n"
                            "   4:	e5995030 	ldr	r5, [r9, #48]	@ 0x30\n"
                            "   8:	e3560000 	cmp	r6, #0\n"
                            "   c:	1a000000 	bne	0x14\n"
                            "  10:	e2855002 	add	r5, r5, #2"
                        >>,
                    ?assertStream(arm32, Dump, Stream),
                    ?assertEqual([RegA, RegB], ?BACKEND:used_regs(State1))
                end),
                ?_test(begin
                    State1 = ?BACKEND:if_block(
                        State0,
                        {{free, RegA}, '==', 0},
                        fun(BSt0) -> ?BACKEND:add(BSt0, RegB, 2) end
                    ),
                    Stream = ?BACKEND:stream(State1),
                    Dump =
                        <<
                            "   0:	e599602c 	ldr	r6, [r9, #44]	@ 0x2c\n"
                            "   4:	e5995030 	ldr	r5, [r9, #48]	@ 0x30\n"
                            "   8:	e3560000 	cmp	r6, #0\n"
                            "   c:	1a000000 	bne	0x14\n"
                            "  10:	e2855002 	add	r5, r5, #2"
                        >>,
                    ?assertStream(arm32, Dump, Stream),
                    ?assertEqual([RegB], ?BACKEND:used_regs(State1))
                end),
                ?_test(begin
                    State1 = ?BACKEND:if_block(
                        State0,
                        {'(int)', RegA, '==', 0},
                        fun(BSt0) -> ?BACKEND:add(BSt0, RegB, 2) end
                    ),
                    Stream = ?BACKEND:stream(State1),
                    Dump =
                        <<
                            "   0:	e599602c 	ldr	r6, [r9, #44]	@ 0x2c\n"
                            "   4:	e5995030 	ldr	r5, [r9, #48]	@ 0x30\n"
                            "   8:	e3560000 	cmp	r6, #0\n"
                            "   c:	1a000000 	bne	0x14\n"
                            "  10:	e2855002 	add	r5, r5, #2"
                        >>,
                    ?assertStream(arm32, Dump, Stream),
                    ?assertEqual([RegA, RegB], ?BACKEND:used_regs(State1))
                end),
                ?_test(begin
                    State1 = ?BACKEND:if_block(
                        State0,
                        {RegA, '!=', ?TERM_NIL},
                        fun(BSt0) -> ?BACKEND:add(BSt0, RegB, 2) end
                    ),
                    Stream = ?BACKEND:stream(State1),
                    Dump =
                        <<
                            "   0:	e599602c 	ldr	r6, [r9, #44]	@ 0x2c\n"
                            "   4:	e5995030 	ldr	r5, [r9, #48]	@ 0x30\n"
                            "   8:	e356003b 	cmp	r6, #59	@ 0x3b\n"
                            "   c:	0a000000 	beq	0x14\n"
                            "  10:	e2855002 	add	r5, r5, #2"
                        >>,
                    ?assertStream(arm32, Dump, Stream),
                    ?assertEqual([RegA, RegB], ?BACKEND:used_regs(State1))
                end),
                ?_test(begin
                    State1 = ?BACKEND:if_block(
                        State0,
                        {'(bool)', {free, RegA}, '==', false},
                        fun(BSt0) -> ?BACKEND:add(BSt0, RegB, 2) end
                    ),
                    Stream = ?BACKEND:stream(State1),
                    Dump =
                        <<
                            "   0:	e599602c 	ldr	r6, [r9, #44]	@ 0x2c\n"
                            "   4:	e5995030 	ldr	r5, [r9, #48]	@ 0x30\n"
                            "   8:	e3160001 	tst	r6, #1\n"
                            "   c:	1a000000 	bne	0x14\n"
                            "  10:	e2855002 	add	r5, r5, #2"
                        >>,
                    ?assertStream(arm32, Dump, Stream),
                    ?assertEqual([RegB], ?BACKEND:used_regs(State1))
                end),
                ?_test(begin
                    State1 = ?BACKEND:if_block(
                        State0,
                        {'(bool)', RegA, '!=', false},
                        fun(BSt0) -> ?BACKEND:add(BSt0, RegB, 2) end
                    ),
                    Stream = ?BACKEND:stream(State1),
                    Dump =
                        <<
                            "   0:	e599602c 	ldr	r6, [r9, #44]	@ 0x2c\n"
                            "   4:	e5995030 	ldr	r5, [r9, #48]	@ 0x30\n"
                            "   8:	e3160001 	tst	r6, #1\n"
                            "   c:	0a000000 	beq	0x14\n"
                            "  10:	e2855002 	add	r5, r5, #2"
                        >>,
                    ?assertStream(arm32, Dump, Stream),
                    ?assertEqual([RegA, RegB], ?BACKEND:used_regs(State1))
                end),
                ?_test(begin
                    State1 = ?BACKEND:if_block(
                        State0,
                        {RegA, '&', 16#F, '!=', 0},
                        fun(BSt0) -> ?BACKEND:add(BSt0, RegB, 2) end
                    ),
                    Stream = ?BACKEND:stream(State1),
                    Dump =
                        <<
                            "   0:	e599602c 	ldr	r6, [r9, #44]	@ 0x2c\n"
                            "   4:	e5995030 	ldr	r5, [r9, #48]	@ 0x30\n"
                            "   8:	e316000f 	tst	r6, #15\n"
                            "   c:	0a000000 	beq	0x14\n"
                            "  10:	e2855002 	add	r5, r5, #2"
                        >>,
                    ?assertStream(arm32, Dump, Stream),
                    ?assertEqual([RegA, RegB], ?BACKEND:used_regs(State1))
                end),
                ?_test(begin
                    State1 = ?BACKEND:if_block(
                        State0,
                        {'and', [{RegA, '<', 0}, {RegB, '==', 0}]},
                        fun(BSt0) -> ?BACKEND:add(BSt0, RegB, 2) end
                    ),
                    Stream = ?BACKEND:stream(State1),
                    Dump =
                        <<
                            "   0:	e599602c 	ldr	r6, [r9, #44]	@ 0x2c\n"
                            "   4:	e5995030 	ldr	r5, [r9, #48]	@ 0x30\n"
                            "   8:	e3560000 	cmp	r6, #0\n"
                            "   c:	5a000002 	bpl	0x1c\n"
                            "  10:	e3550000 	cmp	r5, #0\n"
                            "  14:	1a000000 	bne	0x1c\n"
                            "  18:	e2855002 	add	r5, r5, #2"
                        >>,
                    ?assertStream(arm32, Dump, Stream)
                end)
            ]
        end}.

%% A test of the bits of a register, or a comparison with a constant, writes no
%% register but ip: it needs no free one, and what the others are known to hold is
%% still true after it.
if_block_masked_test_() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    XRegs = [{x_reg, X} || X <- [0, 1, 2, 3, 4, 5, 6]],
    {State1, Regs} = lists:foldl(
        fun(XReg, {StateAcc, RegsAcc}) ->
            {StateAcc1, Reg} = ?BACKEND:move_to_native_register(StateAcc, XReg),
            {StateAcc1, [Reg | RegsAcc]}
        end,
        {State0, []},
        XRegs
    ),
    ?assertEqual([r0, r1, r2, r3, r4, r5, r6], Regs),
    ?assertEqual([], ?BACKEND:available_regs(State1)),
    LoadsSize = byte_size(?BACKEND:stream(State1)),
    Add = <<16#e2855002:32/little>>,
    [
        {
            lists:flatten(io_lib:format("~w ~s", [Cond, Kind])),
            ?_test(begin
                Operand =
                    case Kind of
                        kept -> r6;
                        freed -> {free, r6}
                    end,
                State2 = ?BACKEND:if_block(
                    State1,
                    erlang:insert_element(1, Cond, Operand),
                    fun(BSt0) -> ?BACKEND:add(BSt0, r5, 2) end
                ),
                <<_:LoadsSize/binary, Code/binary>> = ?BACKEND:stream(State2),
                ExpectedSize = byte_size(Expected),
                <<TestAndBranch:ExpectedSize/binary, Rest/binary>> = Code,
                ?assertEqual(Expected, TestAndBranch),
                ?assertEqual(Add, Rest),
                %% The block changed r5, that had x1
                State3 = ?BACKEND:free_native_registers(State2, Regs),
                lists:foreach(
                    fun({XReg, Reg}) ->
                        {State4, Loaded} = ?BACKEND:move_to_native_register(State3, XReg),
                        ?assertEqual(Reg, Loaded),
                        ?assertEqual(
                            byte_size(?BACKEND:stream(State3)), byte_size(?BACKEND:stream(State4))
                        )
                    end,
                    [{X, R} || {X, R} <- lists:zip(XRegs, lists:reverse(Regs)), X =/= {x_reg, 1}]
                )
            end)
        }
     || Kind <- [kept, freed],
        {Cond, Expected} <- [
            % boxed: tst r6, #1; beq
            {
                {'&', ?TERM_PRIMARY_MASK, '!=', ?TERM_PRIMARY_BOXED},
                <<16#e3160001:32/little, 16#0a000000:32/little>>
            },
            % list: tst r6, #2; beq
            {
                {'&', ?TERM_PRIMARY_MASK, '!=', ?TERM_PRIMARY_LIST},
                <<16#e3160002:32/little, 16#0a000000:32/little>>
            },
            % and ip, r6, #3; cmp ip, #3; beq
            {
                {'&', ?TERM_PRIMARY_MASK, '!=', ?TERM_PRIMARY_IMMED},
                <<16#e206c003:32/little, 16#e35c0003:32/little, 16#0a000000:32/little>>
            },
            % and ip, r6, #15; cmp ip, #15; beq
            {
                {'&', ?TERM_IMMED_TAG_MASK, '!=', ?TERM_INTEGER_TAG},
                <<16#e206c00f:32/little, 16#e35c000f:32/little, 16#0a000000:32/little>>
            },
            % and ip, r6, #63; cmp ip, #36; beq
            {
                {'&', 16#3F, '!=', 16#24},
                <<16#e206c03f:32/little, 16#e35c0024:32/little, 16#0a000000:32/little>>
            },
            % bic ip, r6, #3; cmp ip, #8; beq
            {
                {'&', ?TERM_PRIMARY_CLEAR_MASK, '!=', 8},
                <<16#e3c6c003:32/little, 16#e35c0008:32/little, 16#0a000000:32/little>>
            },
            % tst r6, #7; beq
            {{'&', 7, '!=', 0}, <<16#e3160007:32/little, 16#0a000000:32/little>>}
        ]
    ].

%% Constants that are not rotated bytes are loaded to ip as well.
if_block_large_constants_test_() ->
    [
        {
            lists:flatten(io_lib:format("~w", [Cond])),
            ?_test(begin
                State0 = ?BACKEND:new(
                    ?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)
                ),
                {State1, r6} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
                {State2, r5} = ?BACKEND:move_to_native_register(State1, {x_reg, 1}),
                State3 = ?BACKEND:if_block(
                    State2, Cond, fun(BSt0) -> ?BACKEND:add(BSt0, r5, 2) end
                ),
                ?assertEqual([r6, r5], ?BACKEND:used_regs(State3)),
                Stream = ?BACKEND:stream(?BACKEND:flush(State3)),
                ?assertStream(arm32, Dump, Stream)
            end)
        }
     || {Cond, Dump} <- [
            {{r6, '==', 16#12345}, <<
                "   0:	e599602c 	ldr	r6, [r9, #44]	@ 0x2c\n"
                "   4:	e5995030 	ldr	r5, [r9, #48]	@ 0x30\n"
                "   8:	e59fc008 	ldr	ip, [pc, #8]	@ 0x18\n"
                "   c:	e156000c 	cmp	r6, ip\n"
                "  10:	1a000000 	bne	0x18\n"
                "  14:	e2855002 	add	r5, r5, #2\n"
                "  18:	00012345 	andeq	r2, r1, r5, asr #6"
            >>},
            {{r6, '(uint)>', 16#12345}, <<
                "   0:	e599602c 	ldr	r6, [r9, #44]	@ 0x2c\n"
                "   4:	e5995030 	ldr	r5, [r9, #48]	@ 0x30\n"
                "   8:	e59fc008 	ldr	ip, [pc, #8]	@ 0x18\n"
                "   c:	e156000c 	cmp	r6, ip\n"
                "  10:	9a000000 	bls	0x18\n"
                "  14:	e2855002 	add	r5, r5, #2\n"
                "  18:	00012345 	andeq	r2, r1, r5, asr #6"
            >>},
            {{r6, '&', 16#12345, '!=', 0}, <<
                "   0:	e599602c 	ldr	r6, [r9, #44]	@ 0x2c\n"
                "   4:	e5995030 	ldr	r5, [r9, #48]	@ 0x30\n"
                "   8:	e59fc008 	ldr	ip, [pc, #8]	@ 0x18\n"
                "   c:	e116000c 	tst	r6, ip\n"
                "  10:	0a000000 	beq	0x18\n"
                "  14:	e2855002 	add	r5, r5, #2\n"
                "  18:	00012345 	andeq	r2, r1, r5, asr #6"
            >>},
            {{r6, '&', 16#12345, '!=', 5}, <<
                "   0:	e599602c 	ldr	r6, [r9, #44]	@ 0x2c\n"
                "   4:	e5995030 	ldr	r5, [r9, #48]	@ 0x30\n"
                "   8:	e59fc00c 	ldr	ip, [pc, #12]	@ 0x1c\n"
                "   c:	e006c00c 	and	ip, r6, ip\n"
                "  10:	e35c0005 	cmp	ip, #5\n"
                "  14:	0a000000 	beq	0x1c\n"
                "  18:	e2855002 	add	r5, r5, #2\n"
                "  1c:	00012345 	andeq	r2, r1, r5, asr #6"
            >>}
        ]
    ].

%% The words of a boxed term and the cells of a list are loaded through the term.
tagged_base_test_() ->
    [
        {
            lists:flatten(io_lib:format("~w to ~w", [Base, Dest])),
            ?_test(begin
                State0 = ?BACKEND:new(
                    ?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)
                ),
                {State1, r6} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
                {State2, r5} = ?BACKEND:move_to_native_register(State1, {x_reg, 1}),
                State3 =
                    case Dest of
                        new ->
                            {StateNew, r4} = ?BACKEND:get_array_element(State2, Base, Index),
                            StateNew;
                        _ ->
                            ?BACKEND:move_array_element(State2, Base, Index, Dest)
                    end,
                <<_:8/binary, Code/binary>> = ?BACKEND:stream(State3),
                ?assertStream(arm32, Dump, Code),
                %% The term is still in its register, that is not freed
                ?assert(lists:member(r6, ?BACKEND:used_regs(State3))),
                {State4, r6} = ?BACKEND:move_to_native_register(State3, {x_reg, 0}),
                ?assertEqual(?BACKEND:stream(State3), ?BACKEND:stream(State4))
            end)
        }
     || {Base, Index, Dest, Dump} <- [
            {{boxed, r6}, 0, new, <<"   0:	e5164002 	ldr	r4, [r6, #-2]">>},
            {{boxed, r6}, 1, new, <<"   0:	e5964002 	ldr	r4, [r6, #2]">>},
            {{boxed, r6}, 1023, new, <<"   0:	e5964ffa 	ldr	r4, [r6, #4090]	@ 0xffa">>},
            {{boxed, r6}, 2, {x_reg, 2}, <<
                "   0:	e5964006 	ldr	r4, [r6, #6]\n"
                "   4:	e5894034 	str	r4, [r9, #52]	@ 0x34"
            >>},
            {{boxed, r6}, 2, {y_reg, 3}, <<
                "   0:	e5963006 	ldr	r3, [r6, #6]\n"
                "   4:	e588300c 	str	r3, [r8, #12]"
            >>},
            {{boxed, r6}, 2, {ptr, r5}, <<
                "   0:	e5964006 	ldr	r4, [r6, #6]\n"
                "   4:	e5854000 	str	r4, [r5]"
            >>},
            {{boxed, r6}, 2, r5, <<"   0:	e5965006 	ldr	r5, [r6, #6]">>},
            {{list, r6}, 0, {x_reg, 2}, <<
                "   0:	e5164001 	ldr	r4, [r6, #-1]\n"
                "   4:	e5894034 	str	r4, [r9, #52]	@ 0x34"
            >>},
            {{list, r6}, 1, {x_reg, 2}, <<
                "   0:	e5964003 	ldr	r4, [r6, #3]\n"
                "   4:	e5894034 	str	r4, [r9, #52]	@ 0x34"
            >>}
        ]
    ].

supports_tagged_base_test_() ->
    [
        ?_assert(?BACKEND:supports_list_base()),
        ?_assert(?BACKEND:supports_boxed_base(0)),
        ?_assert(?BACKEND:supports_boxed_base(1023)),
        ?_assertNot(?BACKEND:supports_boxed_base(1024))
    ].

%% The register of the term is freed with the last load, and keeps what it holds.
free_tagged_base_test_() ->
    {setup,
        fun() ->
            State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
            {State1, r6} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
            State1
        end,
        fun(State1) ->
            [
                ?_test(begin
                    {State2, r5} = ?BACKEND:get_array_element(State1, {free, {boxed, r6}}, 1),
                    ?assertEqual([r5], ?BACKEND:used_regs(State2)),
                    {State3, r6} = ?BACKEND:move_to_native_register(State2, {x_reg, 0}),
                    Dump = <<
                        "   0:	e599602c 	ldr	r6, [r9, #44]	@ 0x2c\n"
                        "   4:	e5965002 	ldr	r5, [r6, #2]"
                    >>,
                    ?assertStream(arm32, Dump, ?BACKEND:stream(State3))
                end),
                ?_test(begin
                    State2 = ?BACKEND:get_list_head_tail(
                        State1, {free, {list, r6}}, {x_reg, 1}, {x_reg, 2}
                    ),
                    ?assertEqual([], ?BACKEND:used_regs(State2)),
                    {State3, r6} = ?BACKEND:move_to_native_register(State2, {x_reg, 0}),
                    {State4, r1} = ?BACKEND:move_to_native_register(State3, {x_reg, 1}),
                    {State5, r0} = ?BACKEND:move_to_native_register(State4, {x_reg, 2}),
                    Dump = <<
                        "   0:	e599602c 	ldr	r6, [r9, #44]	@ 0x2c\n"
                        "   4:	e14600d1 	ldrd	r0, [r6, #-1]\n"
                        "   8:	e5891030 	str	r1, [r9, #48]	@ 0x30\n"
                        "   c:	e5890034 	str	r0, [r9, #52]	@ 0x34"
                    >>,
                    ?assertStream(arm32, Dump, ?BACKEND:stream(State5))
                end),
                %% The list is overwritten with its tail
                ?_test(begin
                    State2 = ?BACKEND:get_list_head_tail(
                        State1, {free, {list, r6}}, {y_reg, 1}, {x_reg, 0}
                    ),
                    ?assertEqual([], ?BACKEND:used_regs(State2)),
                    {State3, Tail} = ?BACKEND:move_to_native_register(State2, {x_reg, 0}),
                    ?assertNotEqual(r6, Tail),
                    ?assertEqual(?BACKEND:stream(State2), ?BACKEND:stream(State3)),
                    Dump = <<
                        "   0:	e599602c 	ldr	r6, [r9, #44]	@ 0x2c\n"
                        "   4:	e5964003 	ldr	r4, [r6, #3]\n"
                        "   8:	e5884004 	str	r4, [r8, #4]\n"
                        "   c:	e5165001 	ldr	r5, [r6, #-1]\n"
                        "  10:	e589502c 	str	r5, [r9, #44]	@ 0x2c"
                    >>,
                    ?assertStream(arm32, Dump, ?BACKEND:stream(State3))
                end)
            ]
        end}.

%% The masked value is in another register than the value, that remains known.
and_to_native_register_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    {State1, r5} = ?BACKEND:and_to_native_register(State0, {x_reg, 0}, ?TERM_PRIMARY_CLEAR_MASK),
    ?assertEqual([r5], ?BACKEND:used_regs(State1)),
    {State2, r4} = ?BACKEND:and_to_native_register(State1, {x_reg, 0}, ?TERM_BOXED_TAG_MASK),
    ?assertEqual([r5, r4], ?BACKEND:used_regs(State2)),
    %% A native register is masked in place
    {State3, r4} = ?BACKEND:and_to_native_register(State2, r4, ?TERM_PRIMARY_CLEAR_MASK),
    Dump = <<
        "   0:	e599602c 	ldr	r6, [r9, #44]	@ 0x2c\n"
        "   4:	e3c65003 	bic	r5, r6, #3\n"
        "   8:	e206403f 	and	r4, r6, #63	@ 0x3f\n"
        "   c:	e3c44003 	bic	r4, r4, #3"
    >>,
    ?assertStream(arm32, Dump, ?BACKEND:stream(State3)).

if_else_block_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    {State1, Reg1} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
    {State2, Reg2} = ?BACKEND:move_to_native_register(State1, {x_reg, 1}),
    State3 = ?BACKEND:if_else_block(
        State2,
        {Reg1, '==', ?TERM_NIL},
        fun(BSt0) -> ?BACKEND:add(BSt0, Reg2, 2) end,
        fun(BSt0) -> ?BACKEND:add(BSt0, Reg2, 4) end
    ),
    Stream = ?BACKEND:stream(State3),
    Dump =
        <<
            "   0:	e599602c 	ldr	r6, [r9, #44]	@ 0x2c\n"
            "   4:	e5995030 	ldr	r5, [r9, #48]	@ 0x30\n"
            "   8:	e356003b 	cmp	r6, #59	@ 0x3b\n"
            "   c:	1a000001 	bne	0x18\n"
            "  10:	e2855002 	add	r5, r5, #2\n"
            "  14:	ea000000 	b	0x1c\n"
            "  18:	e2855004 	add	r5, r5, #4"
        >>,
    ?assertStream(arm32, Dump, Stream).

call_ext_only_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    State1 = ?BACKEND:decrement_reductions_and_maybe_schedule_next(State0, 2#1),
    State2 = ?BACKEND:call_primitive_last(State1, ?PRIM_CALL_EXT, [ctx, jit_state, offset, 2, 2, -1]),
    Stream = ?BACKEND:stream(State2),
    Dump =
        <<
            "   0:	e25bb001 	subs	fp, fp, #1\n"
            "   4:	1a000006 	bne	0x24\n"
            "   8:	e28f6014 	add	r6, pc, #20\n"
            "   c:	e58a6004 	str	r6, [sl, #4]\n"
            "  10:	e5976008 	ldr	r6, [r7, #8]\n"
            "  14:	e3a00001 	mov	r0, #1\n"
            "  18:	e5898028 	str	r8, [r9, #40]	@ 0x28\n"
            "  1c:	e58ab008 	str	fp, [sl, #8]\n"
            "  20:	e12fff16 	bx	r6\n"
            "  24:	e5976010 	ldr	r6, [r7, #16]\n"
            "  28:	e3a00028 	mov	r0, #40	@ 0x28\n"
            "  2c:	e3a01002 	mov	r1, #2\n"
            "  30:	e3a02002 	mov	r2, #2\n"
            "  34:	e3e03000 	mvn	r3, #0\n"
            "  38:	e5898028 	str	r8, [r9, #40]	@ 0x28\n"
            "  3c:	e58ab008 	str	fp, [sl, #8]\n"
            "  40:	e12fff16 	bx	r6"
        >>,
    ?assertStream(arm32, Dump, Stream).

decrement_reductions_invalidates_cache_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    {State1, Reg} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
    State2 = ?BACKEND:free_native_registers(State1, [Reg]),
    State3 = ?BACKEND:decrement_reductions_and_maybe_schedule_next(State2, 2#1),
    {State4, Reg} = ?BACKEND:move_to_native_register(State3, {x_reg, 0}),
    Stream = ?BACKEND:stream(State4),
    Dump = <<
        "   0:	e599602c 	ldr	r6, [r9, #44]	@ 0x2c\n"
        "   4:	e25bb001 	subs	fp, fp, #1\n"
        "   8:	1a000006 	bne	0x28\n"
        "   c:	e28f6014 	add	r6, pc, #20\n"
        "  10:	e58a6004 	str	r6, [sl, #4]\n"
        "  14:	e5976008 	ldr	r6, [r7, #8]\n"
        "  18:	e3a00001 	mov	r0, #1\n"
        "  1c:	e5898028 	str	r8, [r9, #40]	@ 0x28\n"
        "  20:	e58ab008 	str	fp, [sl, #8]\n"
        "  24:	e12fff16 	bx	r6\n"
        "  28:	e599602c 	ldr	r6, [r9, #44]	@ 0x2c"
    >>,
    ?assertStream(arm32, Dump, Stream).

call_only_or_schedule_next_and_label_relocation_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    State1 = ?BACKEND:jump_table(State0, 2),
    State2 = ?BACKEND:add_label(State1, 1),
    State3 = ?BACKEND:call_only_or_schedule_next(State2, 2, 2#1),
    State4 = ?BACKEND:add_label(State3, 2),
    State5 = ?BACKEND:call_primitive_last(State4, 0, [ctx, jit_state]),
    State6 = ?BACKEND:add_label(State5, 0),
    State7 = ?BACKEND:call_primitive_last(State6, 1, [ctx, jit_state]),
    State8 = ?BACKEND:update_branches(State7),
    Stream = ?BACKEND:stream(State8),
    Dump =
        <<
            "   0:	ea00000e 	b	0x40\n"
            "   4:	ea000000 	b	0xc\n"
            "   8:	ea000008 	b	0x30\n"
            "   c:	e25bb001 	subs	fp, fp, #1\n"
            "  10:	1a000006 	bne	0x30\n"
            "  14:	e24f5014 	sub	r5, pc, #20\n"
            "  18:	e58a5004 	str	r5, [sl, #4]\n"
            "  1c:	e5976008 	ldr	r6, [r7, #8]\n"
            "  20:	e3a00001 	mov	r0, #1\n"
            "  24:	e5898028 	str	r8, [r9, #40]	@ 0x28\n"
            "  28:	e58ab008 	str	fp, [sl, #8]\n"
            "  2c:	e12fff16 	bx	r6\n"
            "  30:	e5976000 	ldr	r6, [r7]\n"
            "  34:	e5898028 	str	r8, [r9, #40]	@ 0x28\n"
            "  38:	e58ab008 	str	fp, [sl, #8]\n"
            "  3c:	e12fff16 	bx	r6\n"
            "  40:	e5976004 	ldr	r6, [r7, #4]\n"
            "  44:	e5898028 	str	r8, [r9, #40]	@ 0x28\n"
            "  48:	e58ab008 	str	fp, [sl, #8]\n"
            "  4c:	e12fff16 	bx	r6"
        >>,
    ?assertStream(arm32, Dump, Stream).

call_only_or_schedule_next_known_label_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    State1 = ?BACKEND:jump_table(State0, 2),
    State2 = ?BACKEND:add_label(State1, 1),
    State3 = ?BACKEND:add_label(State2, 2),
    State4 = ?BACKEND:call_only_or_schedule_next(State3, 2, 2#1),
    State5 = ?BACKEND:add_label(State4, 0),
    State6 = ?BACKEND:call_primitive_last(State5, 1, [ctx, jit_state]),
    State7 = ?BACKEND:update_branches(State6),
    Stream = ?BACKEND:stream(State7),
    Dump =
        <<
            "   0:	ea00000a 	b	0x30\n"
            "   4:	ea000000 	b	0xc\n"
            "   8:	eaffffff 	b	0xc\n"
            "   c:	e25bb001 	subs	fp, fp, #1\n"
            "  10:	1afffffd 	bne	0xc\n"
            "  14:	e24f5014 	sub	r5, pc, #20\n"
            "  18:	e58a5004 	str	r5, [sl, #4]\n"
            "  1c:	e5976008 	ldr	r6, [r7, #8]\n"
            "  20:	e3a00001 	mov	r0, #1\n"
            "  24:	e5898028 	str	r8, [r9, #40]	@ 0x28\n"
            "  28:	e58ab008 	str	fp, [sl, #8]\n"
            "  2c:	e12fff16 	bx	r6\n"
            "  30:	e5976004 	ldr	r6, [r7, #4]\n"
            "  34:	e5898028 	str	r8, [r9, #40]	@ 0x28\n"
            "  38:	e58ab008 	str	fp, [sl, #8]\n"
            "  3c:	e12fff16 	bx	r6"
        >>,
    ?assertStream(arm32, Dump, Stream).

jump_to_continuation_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    State1 = ?BACKEND:jump_to_continuation(State0, {free, r1}),
    Stream = ?BACKEND:stream(State1),
    Dump =
        <<
            "   0:	e1a0600f 	mov	r6, pc\n"
            "   4:	e0811006 	add	r1, r1, r6\n"
            "   8:	e3e06007 	mvn	r6, #7\n"
            "   c:	e0811006 	add	r1, r1, r6\n"
            "  10:	e12fff11 	bx	r1"
        >>,
    ?assertStream(arm32, Dump, Stream).

return_labels_and_lines_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    State1 = ?BACKEND:jump_table(State0, 2),
    State2 = ?BACKEND:add_label(State1, 2, 32),
    State3 = ?BACKEND:add_label(State2, 1, 16),
    SortedLines = [{10, 16}, {20, 32}],
    State4 = ?BACKEND:return_labels_and_lines(State3, SortedLines),
    Stream = ?BACKEND:stream(State4),
    Dump =
        <<
            "   0:	ffffffff 			@ <UNDEFINED> instruction: 0xffffffff\n"
            "   4:	ea000001 	b	0x10\n"
            "   8:	ea000004 	b	0x20\n"
            "   c:	e28f0000 	add	r0, pc, #0\n"
            "  10:	e12fff1e 	bx	lr\n"
            "  14:	01000200 	mrseq	r0, R8_usr\n"
            "  18:	10000000 	andne	r0, r0, r0\n"
            "  1c:	00000200 	andeq	r0, r0, r0, lsl #4\n"
            "  20:	02002000 	andeq	r2, r0, #0\n"
            "  24:	00000a00 	andeq	r0, r0, r0, lsl #20\n"
            "  28:	14001000 	strne	r1, [r0], #-0\n"
            "  2c:	20000000 	andcs	r0, r0, r0"
        >>,
    ?assertStream(arm32, Dump, Stream).

set_bs_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    {State1, Reg} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
    State2 = ?BACKEND:set_bs(State1, Reg),
    State3 = ?BACKEND:free_native_registers(State2, [Reg]),
    ?BACKEND:assert_all_native_free(State3),
    Stream = ?BACKEND:stream(State3),
    Dump =
        <<
            "   0:	e599602c 	ldr	r6, [r9, #44]	@ 0x2c\n"
            "   4:	e5896078 	str	r6, [r9, #120]	@ 0x78\n"
            "   8:	e3a05000 	mov	r5, #0\n"
            "   c:	e589507c 	str	r5, [r9, #124]	@ 0x7c"
        >>,
    ?assertStream(arm32, Dump, Stream).

call_or_schedule_next_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    State1 = ?BACKEND:jump_table(State0, 3),
    State2 = ?BACKEND:add_label(State1, 1),
    State3 = ?BACKEND:call_or_schedule_next(State2, 2, 2#1),
    State4 = ?BACKEND:add_label(State3, 2),
    State5 = ?BACKEND:call_primitive_last(State4, 0, [ctx, jit_state]),
    State6 = ?BACKEND:add_label(State5, 3),
    State7 = ?BACKEND:call_primitive_last(State6, ?PRIM_RETURN, [ctx, jit_state]),
    State8 = ?BACKEND:add_label(State7, 0),
    State9 = ?BACKEND:call_primitive_last(State8, 1, [ctx, jit_state]),
    State10 = ?BACKEND:update_branches(State9),
    Stream = ?BACKEND:stream(State10),
    Dump =
        <<
            "   0:	ea000017 	b	0x64\n"
            "   4:	ea000001 	b	0x10\n"
            "   8:	ea00000d 	b	0x44\n"
            "   c:	ea000010 	b	0x54\n"
            "  10:	e28f002c 	add	r0, pc, #44	@ 0x2c\n"
            "  14:	e320f000 	nop	{0}\n"
            "  18:	e59a1000 	ldr	r1, [sl]\n"
            "  1c:	e1c907f0 	strd	r0, [r9, #112]	@ 0x70\n"
            "  20:	e25bb001 	subs	fp, fp, #1\n"
            "  24:	1a000006 	bne	0x44\n"
            "  28:	e24f5028 	sub	r5, pc, #40	@ 0x28\n"
            "  2c:	e58a5004 	str	r5, [sl, #4]\n"
            "  30:	e5976008 	ldr	r6, [r7, #8]\n"
            "  34:	e3a00001 	mov	r0, #1\n"
            "  38:	e5898028 	str	r8, [r9, #40]	@ 0x28\n"
            "  3c:	e58ab008 	str	fp, [sl, #8]\n"
            "  40:	e12fff16 	bx	r6\n"
            "  44:	e5976000 	ldr	r6, [r7]\n"
            "  48:	e5898028 	str	r8, [r9, #40]	@ 0x28\n"
            "  4c:	e58ab008 	str	fp, [sl, #8]\n"
            "  50:	e12fff16 	bx	r6\n"
            "  54:	e5976004 	ldr	r6, [r7, #4]\n"
            "  58:	e5898028 	str	r8, [r9, #40]	@ 0x28\n"
            "  5c:	e58ab008 	str	fp, [sl, #8]\n"
            "  60:	e12fff16 	bx	r6\n"
            "  64:	e5976004 	ldr	r6, [r7, #4]\n"
            "  68:	e5898028 	str	r8, [r9, #40]	@ 0x28\n"
            "  6c:	e58ab008 	str	fp, [sl, #8]\n"
            "  70:	e12fff16 	bx	r6"
        >>,
    ?assertStream(arm32, Dump, Stream).

move_array_element_test0(State, Reg, Index, Dest, Dump) ->
    State1 = ?BACKEND:move_array_element(State, Reg, Index, Dest),
    Stream = ?BACKEND:stream(State1),
    ?assertStream(arm32, Dump, Stream).

move_array_element_test_() ->
    {setup,
        fun() ->
            ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0))
        end,
        fun(State0) ->
            [
                %% move_array_element: reg[2] to x_reg 0
                ?_test(begin
                    move_array_element_test0(State0, r3, 2, {x_reg, 0}, <<
                        "   0:	e5936008 	ldr	r6, [r3, #8]\n"
                        "   4:	e589602c 	str	r6, [r9, #44]	@ 0x2c"
                    >>)
                end),
                %% move_array_element: reg[3] to ptr
                ?_test(begin
                    move_array_element_test0(State0, r3, 3, {ptr, r5}, <<
                        "   0:	e593600c 	ldr	r6, [r3, #12]\n"
                        "   4:	e5856000 	str	r6, [r5]"
                    >>)
                end),
                %% move_array_element: reg[1] to y_reg 2
                ?_test(begin
                    move_array_element_test0(State0, r3, 1, {y_reg, 2}, <<
                        "   0:	e5935004 	ldr	r5, [r3, #4]\n"
                        "   4:	e5885008 	str	r5, [r8, #8]"
                    >>)
                end),
                %% move_array_element: reg[1] to native reg
                ?_test(begin
                    move_array_element_test0(State0, r3, 1, r5, <<
                        "   0:	e5935004 	ldr	r5, [r3, #4]"
                    >>)
                end),
                %% move_array_element: reg_x[reg_y] to x_reg
                ?_test(begin
                    {State1, Reg} = ?BACKEND:get_array_element(State0, r3, 4),
                    move_array_element_test0(State1, r3, {free, Reg}, {x_reg, 2}, <<
                        "   0:	e5936010 	ldr	r6, [r3, #16]\n"
                        "   4:	e1a06106 	lsl	r6, r6, #2\n"
                        "   8:	e7936006 	ldr	r6, [r3, r6]\n"
                        "   c:	e5896034 	str	r6, [r9, #52]	@ 0x34"
                    >>)
                end),
                %% move_array_element: reg_x[reg_y] to ptr
                ?_test(begin
                    {State1, Reg} = ?BACKEND:get_array_element(State0, r3, 4),
                    move_array_element_test0(State1, r3, {free, Reg}, {ptr, r5}, <<
                        "   0:	e5936010 	ldr	r6, [r3, #16]\n"
                        "   4:	e1a06106 	lsl	r6, r6, #2\n"
                        "   8:	e7936006 	ldr	r6, [r3, r6]\n"
                        "   c:	e5856000 	str	r6, [r5]"
                    >>)
                end),
                %% move_array_element: reg_x[reg_y] to y_reg
                ?_test(begin
                    {State1, Reg} = ?BACKEND:get_array_element(State0, r3, 4),
                    move_array_element_test0(State1, r3, {free, Reg}, {y_reg, 2}, <<
                        "   0:	e5936010 	ldr	r6, [r3, #16]\n"
                        "   4:	e1a06106 	lsl	r6, r6, #2\n"
                        "   8:	e7936006 	ldr	r6, [r3, r6]\n"
                        "   c:	e5886008 	str	r6, [r8, #8]"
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
                %% get_array_element: reg[4] to new native reg
                ?_test(begin
                    {State1, Reg} = ?BACKEND:get_array_element(State0, r4, 4),
                    Stream = ?BACKEND:stream(State1),
                    Dump = <<
                        "   0:	e5946010 	ldr	r6, [r4, #16]"
                    >>,
                    ?assertStream(arm32, Dump, Stream),
                    ?assertEqual(r6, Reg)
                end),
                %% get_array_element: {free, reg}[4]
                ?_test(begin
                    {State1, Reg} = ?BACKEND:get_array_element(State0, {free, r3}, 4),
                    Stream = ?BACKEND:stream(State1),
                    Dump = <<
                        "   0:	e5933010 	ldr	r3, [r3, #16]"
                    >>,
                    ?assertStream(arm32, Dump, Stream),
                    ?assertEqual(r3, Reg)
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
                %% move_to_array_element/4: x_reg to reg[2]
                ?_test(begin
                    State1 = ?BACKEND:move_to_array_element(State0, {x_reg, 0}, r3, 2),
                    Stream = ?BACKEND:stream(State1),
                    Dump = <<
                        "   0:	e599602c 	ldr	r6, [r9, #44]	@ 0x2c\n"
                        "   4:	e5836008 	str	r6, [r3, #8]"
                    >>,
                    ?assertStream(arm32, Dump, Stream)
                end),
                %% move_to_array_element/4: x_reg to reg[reg]
                ?_test(begin
                    State1 = ?BACKEND:move_to_array_element(State0, {x_reg, 0}, r3, r4),
                    Stream = ?BACKEND:stream(State1),
                    Dump = <<
                        "   0:	e599602c 	ldr	r6, [r9, #44]	@ 0x2c\n"
                        "   4:	e1a05004 	mov	r5, r4\n"
                        "   8:	e1a05105 	lsl	r5, r5, #2\n"
                        "   c:	e7836005 	str	r6, [r3, r5]"
                    >>,
                    ?assertStream(arm32, Dump, Stream)
                end),
                %% move_to_array_element/5: x_reg to reg[x+offset] (2+1=3, 3*4=12)
                ?_test(begin
                    State1 = ?BACKEND:move_to_array_element(State0, {x_reg, 0}, r3, 2, 1),
                    Stream = ?BACKEND:stream(State1),
                    Dump = <<
                        "   0:	e599602c 	ldr	r6, [r9, #44]	@ 0x2c\n"
                        "   4:	e583600c 	str	r6, [r3, #12]"
                    >>,
                    ?assertStream(arm32, Dump, Stream)
                end),
                %% move_to_array_element/4: x_reg to reg[1024], past the 4095
                %% byte str immediate: the offset is built in a register
                ?_test(begin
                    State1 = ?BACKEND:move_to_array_element(State0, {x_reg, 0}, r3, 1024),
                    Stream = ?BACKEND:stream(State1),
                    Dump =
                        <<
                            "   0:	e599602c 	ldr	r6, [r9, #44]	@ 0x2c\n"
                            "   4:	e3a05004 	mov	r5, #4\n"
                            "   8:	e0855003 	add	r5, r5, r3\n"
                            "   c:	e5856ffc 	str	r6, [r5, #4092]	@ 0xffc"
                        >>,
                    ?assertStream(arm32, Dump, Stream)
                end),
                %% move_to_array_element/5: y_reg to reg[1020+4]
                ?_test(begin
                    State1 = ?BACKEND:move_to_array_element(State0, {y_reg, 1}, r3, 1020, 4),
                    Stream = ?BACKEND:stream(State1),
                    Dump =
                        <<
                            "   0:	e5986004 	ldr	r6, [r8, #4]\n"
                            "   4:	e3a05004 	mov	r5, #4\n"
                            "   8:	e0855003 	add	r5, r5, r3\n"
                            "   c:	e5856ffc 	str	r6, [r5, #4092]	@ 0xffc"
                        >>,
                    ?assertStream(arm32, Dump, Stream)
                end)
            ]
        end}.

%% Array accesses past the 4095-byte ldr/str immediate range: every one of
%% these has a separate "large offset" clause that the test-suite corpus never
%% reaches (no module has a 1024-element tuple), so they are only exercised
%% here.
large_array_offset_test_() ->
    {setup,
        fun() ->
            ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0))
        end,
        fun(State0) ->
            [
                %% get_array_element: reg[1024] to a new native register
                ?_test(begin
                    {State1, Reg} = ?BACKEND:get_array_element(State0, r4, 1024),
                    Stream = ?BACKEND:stream(State1),
                    Dump =
                        <<
                            "   0:	e3a05004 	mov	r5, #4\n"
                            "   4:	e0855004 	add	r5, r5, r4\n"
                            "   8:	e5956ffc 	ldr	r6, [r5, #4092]	@ 0xffc"
                        >>,
                    ?assertStream(arm32, Dump, Stream),
                    ?assertEqual(r6, Reg)
                end),
                %% get_array_element: {free, reg}[1024]
                ?_test(begin
                    {State1, Reg} = ?BACKEND:get_array_element(State0, {free, r3}, 1024),
                    Stream = ?BACKEND:stream(State1),
                    Dump =
                        <<
                            "   0:	e3a06004 	mov	r6, #4\n"
                            "   4:	e0833006 	add	r3, r3, r6\n"
                            "   8:	e5933ffc 	ldr	r3, [r3, #4092]	@ 0xffc"
                        >>,
                    ?assertStream(arm32, Dump, Stream),
                    ?assertEqual(r3, Reg)
                end),
                %% move_array_element: reg[1024] to x_reg
                ?_test(begin
                    move_array_element_test0(State0, r3, 1024, {x_reg, 0}, <<
                        "   0:	e3a06004 	mov	r6, #4\n"
                        "   4:	e0866003 	add	r6, r6, r3\n"
                        "   8:	e5965ffc 	ldr	r5, [r6, #4092]	@ 0xffc\n"
                        "   c:	e589502c 	str	r5, [r9, #44]	@ 0x2c"
                    >>)
                end),
                %% move_array_element: reg[1024] to ptr
                ?_test(begin
                    move_array_element_test0(State0, r3, 1024, {ptr, r5}, <<
                        "   0:	e3a06004 	mov	r6, #4\n"
                        "   4:	e0866003 	add	r6, r6, r3\n"
                        "   8:	e5966ffc 	ldr	r6, [r6, #4092]	@ 0xffc\n"
                        "   c:	e5856000 	str	r6, [r5]"
                    >>)
                end),
                %% move_array_element: reg[1024] to y_reg
                ?_test(begin
                    move_array_element_test0(State0, r3, 1024, {y_reg, 2}, <<
                        "   0:	e3a05004 	mov	r5, #4\n"
                        "   4:	e0855003 	add	r5, r5, r3\n"
                        "   8:	e5955ffc 	ldr	r5, [r5, #4092]	@ 0xffc\n"
                        "   c:	e5885008 	str	r5, [r8, #8]"
                    >>)
                end),
                %% move_array_element: reg[1024] to a native register
                ?_test(begin
                    move_array_element_test0(State0, r3, 1024, r5, <<
                        "   0:	e3a06004 	mov	r6, #4\n"
                        "   4:	e0866003 	add	r6, r6, r3\n"
                        "   8:	e5965ffc 	ldr	r5, [r6, #4092]	@ 0xffc"
                    >>)
                end),
                %% move_array_element: {free, reg}[1024] to y_reg
                ?_test(begin
                    move_array_element_test0(State0, {free, r3}, 1024, {y_reg, 2}, <<
                        "   0:	e3a05004 	mov	r5, #4\n"
                        "   4:	e0855003 	add	r5, r5, r3\n"
                        "   8:	e5953ffc 	ldr	r3, [r5, #4092]	@ 0xffc\n"
                        "   c:	e5883008 	str	r3, [r8, #8]"
                    >>)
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
                    ?assertEqual(r6, Reg),
                    Dump = <<
                        "   0:	e3a0602a 	mov	r6, #42	@ 0x2a"
                    >>,
                    ?assertStream(arm32, Dump, Stream)
                end),
                %% move_to_native_register/2: negative value via MVN
                ?_test(begin
                    {State1, Reg} = ?BACKEND:move_to_native_register(State0, -1),
                    Stream = ?BACKEND:stream(State1),
                    ?assertEqual(r6, Reg),
                    Dump = <<
                        "   0:	e3e06000 	mvn	r6, #0"
                    >>,
                    ?assertStream(arm32, Dump, Stream)
                end),
                %% move_to_native_register/2: {ptr, reg}
                ?_test(begin
                    {State1, Reg} = ?BACKEND:move_to_native_register(State0, {ptr, r6}),
                    Stream = ?BACKEND:stream(State1),
                    ?assertEqual(r6, Reg),
                    Dump = <<
                        "   0:	e5966000 	ldr	r6, [r6]"
                    >>,
                    ?assertStream(arm32, Dump, Stream)
                end),
                %% move_to_native_register/2: {x_reg, 3}
                ?_test(begin
                    {State1, Reg} = ?BACKEND:move_to_native_register(State0, {x_reg, 3}),
                    Stream = ?BACKEND:stream(State1),
                    ?assertEqual(r6, Reg),
                    Dump = <<
                        "   0:	e5996038 	ldr	r6, [r9, #56]	@ 0x38"
                    >>,
                    ?assertStream(arm32, Dump, Stream)
                end),
                %% move_to_native_register/2: {y_reg, 3}
                ?_test(begin
                    {State1, Reg} = ?BACKEND:move_to_native_register(State0, {y_reg, 3}),
                    Stream = ?BACKEND:stream(State1),
                    ?assertEqual(r6, Reg),
                    Dump = <<
                        "   0:	e598600c 	ldr	r6, [r8, #12]"
                    >>,
                    ?assertStream(arm32, Dump, Stream)
                end),
                %% move_to_native_register/3: imm to reg
                ?_test(begin
                    State1 = ?BACKEND:move_to_native_register(State0, 42, r6),
                    Stream = ?BACKEND:stream(State1),
                    Dump = <<
                        "   0:	e3a0602a 	mov	r6, #42	@ 0x2a"
                    >>,
                    ?assertStream(arm32, Dump, Stream)
                end),
                %% move_to_native_register/3: reg to reg
                ?_test(begin
                    State1 = ?BACKEND:move_to_native_register(State0, r7, r5),
                    Stream = ?BACKEND:stream(State1),
                    Dump = <<
                        "   0:	e1a05007 	mov	r5, r7"
                    >>,
                    ?assertStream(arm32, Dump, Stream)
                end),
                %% move_to_native_register/3: {ptr, reg} to reg
                ?_test(begin
                    State1 = ?BACKEND:move_to_native_register(State0, {ptr, r7}, r4),
                    Stream = ?BACKEND:stream(State1),
                    Dump = <<
                        "   0:	e5974000 	ldr	r4, [r7]"
                    >>,
                    ?assertStream(arm32, Dump, Stream)
                end),
                %% move_to_native_register/3: {x_reg, 2} to reg
                ?_test(begin
                    State1 = ?BACKEND:move_to_native_register(State0, {x_reg, 2}, r3),
                    Stream = ?BACKEND:stream(State1),
                    Dump = <<
                        "   0:	e5993034 	ldr	r3, [r9, #52]	@ 0x34"
                    >>,
                    ?assertStream(arm32, Dump, Stream)
                end),
                %% move_to_native_register/3: {y_reg, 2} to reg
                ?_test(begin
                    State1 = ?BACKEND:move_to_native_register(State0, {y_reg, 2}, r1),
                    Stream = ?BACKEND:stream(State1),
                    Dump = <<
                        "   0:	e5981008 	ldr	r1, [r8, #8]"
                    >>,
                    ?assertStream(arm32, Dump, Stream)
                end)
            ]
        end}.

%% Test large Y register read (Y=1024, offset=4096, exceeds 4095-byte limit)
%% This tests the fix that changed BaseOffset from 4092 to 4080
large_y_reg_read_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    {State1, Reg} = ?BACKEND:move_to_native_register(State0, {y_reg, 1024}),
    Stream = ?BACKEND:stream(State1),
    ?assertEqual(r6, Reg),
    Dump = <<
        "   0:	e2886eff 	add	r6, r8, #4080	@ 0xff0\n"
        "   4:	e5966010 	ldr	r6, [r6, #16]"
    >>,
    ?assertStream(arm32, Dump, Stream).

%% Test large Y register write
large_y_reg_write_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    {State1, SrcReg} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
    State2 = ?BACKEND:move_to_vm_register(State1, SrcReg, {y_reg, 1024}),
    Stream = ?BACKEND:stream(State2),
    Dump = <<
        "   0:	e599602c 	ldr	r6, [r9, #44]	@ 0x2c\n"
        "   4:	e2885eff 	add	r5, r8, #4080	@ 0xff0\n"
        "   8:	e5856010 	str	r6, [r5, #16]"
    >>,
    ?assertStream(arm32, Dump, Stream).

%% Test boundary case: Y=1023 (4092 bytes, within 4095 limit, should use direct addressing)
y_reg_boundary_direct_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    {State1, Reg} = ?BACKEND:move_to_native_register(State0, {y_reg, 1023}),
    Stream = ?BACKEND:stream(State1),
    ?assertEqual(r6, Reg),
    Dump = <<
        "   0:	e5986ffc 	ldr	r6, [r8, #4092]	@ 0xffc"
    >>,
    ?assertStream(arm32, Dump, Stream).

%% Test y_reg load when only one register is available (last register, AvailT=0)
y_reg_load_last_available_register_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    {State1, r6} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
    {State2, r5} = ?BACKEND:move_to_native_register(State1, {x_reg, 1}),
    {State3, r4} = ?BACKEND:move_to_native_register(State2, {x_reg, 2}),
    {State4, r3} = ?BACKEND:move_to_native_register(State3, {x_reg, 3}),
    {State5, r2} = ?BACKEND:move_to_native_register(State4, {x_reg, 4}),
    {State6, r1} = ?BACKEND:move_to_native_register(State5, {x_reg, 5}),
    %% r0 is the last available register
    {State10, r0} = ?BACKEND:move_to_native_register(State6, {y_reg, 0}),
    Stream = ?BACKEND:stream(State10),
    Dump = <<
        "   0:	e599602c 	ldr	r6, [r9, #44]	@ 0x2c\n"
        "   4:	e5995030 	ldr	r5, [r9, #48]	@ 0x30\n"
        "   8:	e5994034 	ldr	r4, [r9, #52]	@ 0x34\n"
        "   c:	e5993038 	ldr	r3, [r9, #56]	@ 0x38\n"
        "  10:	e599203c 	ldr	r2, [r9, #60]	@ 0x3c\n"
        "  14:	e5991040 	ldr	r1, [r9, #64]	@ 0x40\n"
        "  18:	e5980000 	ldr	r0, [r8]"
    >>,
    ?assertStream(arm32, Dump, Stream).

%% Cache invalidation: after free, a reload of the same register should be elided
cached_load_after_free_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    {State1, r6} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
    State2 = ?BACKEND:free_native_registers(State1, [r11]),
    {State3, r6} = ?BACKEND:move_to_native_register(State2, {x_reg, 0}),
    Stream = ?BACKEND:stream(State3),
    Dump = <<
        "   0:	e599602c 	ldr	r6, [r9, #44]	@ 0x2c"
    >>,
    ?assertStream(arm32, Dump, Stream).

fixed_dst_x_reg_load_preserves_cache_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    State1 = ?BACKEND:move_to_native_register(State0, {x_reg, 2}, r3),
    Offset1 = ?BACKEND:offset(State1),
    {State2, Reg} = ?BACKEND:move_to_native_register(State1, {x_reg, 2}),
    ?assertEqual(r3, Reg),
    ?assertEqual(Offset1, ?BACKEND:offset(State2)),
    Stream = ?BACKEND:stream(State2),
    Dump = <<
        "   0:	e5993034 	ldr	r3, [r9, #52]	@ 0x34"
    >>,
    ?assertStream(arm32, Dump, Stream).

fixed_dst_y_reg_load_preserves_cache_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    State1 = ?BACKEND:move_to_native_register(State0, {y_reg, 2}, r1),
    Offset1 = ?BACKEND:offset(State1),
    {State2, Reg} = ?BACKEND:move_to_native_register(State1, {y_reg, 2}),
    ?assertEqual(r1, Reg),
    ?assertEqual(Offset1, ?BACKEND:offset(State2)),
    Stream = ?BACKEND:stream(State2),
    Dump = <<
        "   0:	e5981008 	ldr	r1, [r8, #8]"
    >>,
    ?assertStream(arm32, Dump, Stream).

%% and_ with a negative mask too wide for an ARM immediate still borrows a
%% scratch register, and must invalidate its cache
and_negative_imm_invalidates_temp_cache_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    {State1, r6} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
    {State2, r5} = ?BACKEND:move_to_native_register(State1, {x_reg, 1}),
    State3 = ?BACKEND:free_native_registers(State2, [r10]),
    {State4, r6} = ?BACKEND:and_(State3, {free, r6}, -16#12346),
    {State5, r5} = ?BACKEND:move_to_native_register(State4, {x_reg, 1}),
    Stream = ?BACKEND:stream(State5),
    Dump = <<
        "   0:	e599602c 	ldr	r6, [r9, #44]	@ 0x2c\n"
        "   4:	e5995030 	ldr	r5, [r9, #48]	@ 0x30\n"
        "   8:	ffffffff 			@ <UNDEFINED> instruction: 0xffffffff\n"
        "   c:	e0066004 	and	r6, r6, r4"
    >>,
    ?assertStream(arm32, Dump, Stream).

%% and_ with a positive mask too wide for an ARM immediate still borrows a
%% scratch register, and must invalidate its cache
and_positive_imm_invalidates_temp_cache_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    {State1, r6} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
    {State2, r5} = ?BACKEND:move_to_native_register(State1, {x_reg, 1}),
    State3 = ?BACKEND:free_native_registers(State2, [r10]),
    {State4, r6} = ?BACKEND:and_(State3, {free, r6}, 16#12345),
    {State5, r5} = ?BACKEND:move_to_native_register(State4, {x_reg, 1}),
    Stream = ?BACKEND:stream(State5),
    Dump = <<
        "   0:	e599602c 	ldr	r6, [r9, #44]	@ 0x2c\n"
        "   4:	e5995030 	ldr	r5, [r9, #48]	@ 0x30\n"
        "   8:	ffffffff 			@ <UNDEFINED> instruction: 0xffffffff\n"
        "   c:	e0066004 	and	r6, r6, r4"
    >>,
    ?assertStream(arm32, Dump, Stream).

%% jump_to_label should invalidate all register caching
jump_to_label_invalidates_cache_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    {State1, r6} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
    State2 = ?BACKEND:free_native_registers(State1, [r6]),
    State3 = ?BACKEND:jump_to_label(State2, 42),
    {State4, r6} = ?BACKEND:move_to_native_register(State3, {x_reg, 0}),
    Stream = ?BACKEND:stream(State4),
    Dump = <<
        "   0:	e599602c 	ldr	r6, [r9, #44]	@ 0x2c\n"
        "   4:	ffffffff 			@ <UNDEFINED> instruction: 0xffffffff\n"
        "   8:	e599602c 	ldr	r6, [r9, #44]	@ 0x2c"
    >>,
    ?assertStream(arm32, Dump, Stream).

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
        "   0:	e3a06001 	mov	r6, #1\n"
        "   4:	e599502c 	ldr	r5, [r9, #44]	@ 0x2c\n"
        "   8:	e3560000 	cmp	r6, #0\n"
        "   c:	1a000003 	bne	0x20\n"
        "  10:	e5976000 	ldr	r6, [r7]\n"
        "  14:	e5898028 	str	r8, [r9, #40]	@ 0x28\n"
        "  18:	e58ab008 	str	fp, [sl, #8]\n"
        "  1c:	e12fff16 	bx	r6"
    >>,
    ?assertStream(arm32, Dump, Stream).

jump_to_label_if_block_preserves_cache_test() ->
    State0 = terminal_if_preserves_cached_x_reg0(unreachable_test_state(), fun(BSt0) ->
        ?BACKEND:jump_to_label(BSt0, 42)
    end),
    Stream = ?BACKEND:stream(State0),
    Dump = <<
        "   0:	e3a06001 	mov	r6, #1\n"
        "   4:	e599502c 	ldr	r5, [r9, #44]	@ 0x2c\n"
        "   8:	e3560000 	cmp	r6, #0\n"
        "   c:	1a000000 	bne	0x14\n"
        "  10:	ffffffff 			@ <UNDEFINED> instruction: 0xffffffff"
    >>,
    ?assertStream(arm32, Dump, Stream).

jump_to_offset_if_block_preserves_cache_test() ->
    State0 = terminal_if_preserves_cached_x_reg0(unreachable_test_state(), fun(BSt0) ->
        ?BACKEND:jump_to_offset(BSt0, 16#100)
    end),
    Stream = ?BACKEND:stream(State0),
    Dump = <<
        "   0:	e3a06001 	mov	r6, #1\n"
        "   4:	e599502c 	ldr	r5, [r9, #44]	@ 0x2c\n"
        "   8:	e3560000 	cmp	r6, #0\n"
        "   c:	1a000000 	bne	0x14\n"
        "  10:	ea00003a 	b	0x100"
    >>,
    ?assertStream(arm32, Dump, Stream).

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
        "   0:	e3a06c01 	mov	r6, #256	@ 0x100\n"
        "   4:	e3a05001 	mov	r5, #1\n"
        "   8:	e599402c 	ldr	r4, [r9, #44]	@ 0x2c\n"
        "   c:	e3550000 	cmp	r5, #0\n"
        "  10:	1a000004 	bne	0x28\n"
        "  14:	e1a0500f 	mov	r5, pc\n"
        "  18:	e0866005 	add	r6, r6, r5\n"
        "  1c:	e3e0501b 	mvn	r5, #27\n"
        "  20:	e0866005 	add	r6, r6, r5\n"
        "  24:	e12fff16 	bx	r6"
    >>,
    ?assertStream(arm32, Dump, Stream).

%% move_array_element to x_reg should invalidate vm_loc cache
move_array_element_x_reg_invalidates_vm_loc_cache_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    {State1, r6} = ?BACKEND:move_to_native_register(State0, {x_reg, 5}),
    {State2, r5} = ?BACKEND:move_to_native_register(State1, {x_reg, 0}),
    S3 = ?BACKEND:move_array_element(State2, r10, 0, {x_reg, 5}),
    %% r6's cache of x[5] is stale after the store, so the read must not come
    %% back as r6; it comes back as the register the store wrote from, with no
    %% reload.
    {S4, r4} = ?BACKEND:move_to_native_register(S3, {x_reg, 5}),
    Stream = ?BACKEND:stream(S4),
    Dump = <<
        "   0:	e5996040 	ldr	r6, [r9, #64]	@ 0x40\n"
        "   4:	e599502c 	ldr	r5, [r9, #44]	@ 0x2c\n"
        "   8:	e59a4000 	ldr	r4, [sl]\n"
        "   c:	e5894040 	str	r4, [r9, #64]	@ 0x40"
    >>,
    ?assertStream(arm32, Dump, Stream).

%% ldr_y_reg should invalidate its hidden temp register's cache
ldr_y_reg_invalidates_hidden_temp_cache_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    {State1, r6} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
    {State2, r5} = ?BACKEND:move_to_native_register(State1, {x_reg, 1}),
    {State3, r4} = ?BACKEND:move_to_native_register(State2, {x_reg, 2}),
    State4 = ?BACKEND:free_native_registers(State3, [r6, r5]),
    {State5, r6} = ?BACKEND:move_to_native_register(State4, {y_reg, 0}),
    %% e is pinned: no hidden temp is used, so the x[2] cache in r4 stays
    %% valid and no reload is emitted.
    {State6, r4} = ?BACKEND:move_to_native_register(State5, {x_reg, 2}),
    Stream = ?BACKEND:stream(State6),
    Dump = <<
        "   0:	e599602c 	ldr	r6, [r9, #44]	@ 0x2c\n"
        "   4:	e5995030 	ldr	r5, [r9, #48]	@ 0x30\n"
        "   8:	e5994034 	ldr	r4, [r9, #52]	@ 0x34\n"
        "   c:	e5986000 	ldr	r6, [r8]"
    >>,
    ?assertStream(arm32, Dump, Stream).

call_fun_with_cp_direct_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    {State1, Reg} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
    State2 = ?BACKEND:call_fun_with_cp_direct(State1, 7, [ctx, jit_state, 0, {free, Reg}, 1]),
    Dump =
        <<"   0:	e599602c 	ldr	r6, [r9, #44]	@ 0x2c\n   4:	e28f0048 	add	r0, pc, #72	@ 0x48\n   8:	e320f000 	nop	{0}\n   c:	e59a1000 	ldr	r1, [sl]\n  10:	e1c907f0 	strd	r0, [r9, #112]	@ 0x70\n  14:	e58ab008 	str	fp, [sl, #8]\n  18:	e597501c 	ldr	r5, [r7, #28]\n  1c:	e92d4020 	push	{r5, lr}\n  20:	e3a00000 	mov	r0, #0\n  24:	e1a01006 	mov	r1, r6\n  28:	e3a02001 	mov	r2, #1\n  2c:	e12fff35 	blx	r5\n  30:	e1a06000 	mov	r6, r0\n  34:	e8bd4020 	pop	{r5, lr}\n  38:	e3160001 	tst	r6, #1\n  3c:	1a000001 	bne	0x48\n  40:	e1a00006 	mov	r0, r6\n  44:	e12fff1e 	bx	lr\n  48:	e5998028 	ldr	r8, [r9, #40]	@ 0x28\n  4c:	e3c66003 	bic	r6, r6, #3\n  50:	e12fff16 	bx	r6">>,
    ?assertStream(arm32, Dump, ?BACKEND:stream(State2)).

% A primitive called with fewer arguments than there are parameter registers
% takes the short-list branch of call_func_ptr0, which must still use the
% normalized argument list: `offset' has to be the stream offset by then, not
% the atom.
call_primitive_short_arg_list_resolves_offset_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    {State1, _Reg} = ?BACKEND:call_primitive(State0, 7, [ctx, jit_state, offset]),
    Dump =
        <<"   0:	e597601c 	ldr	r6, [r7, #28]\n   4:	e92d4040 	push	{r6, lr}\n   8:	e3a00008 	mov	r0, #8\n   c:	e12fff36 	blx	r6\n  10:	e1a05000 	mov	r5, r0\n  14:	e8bd4040 	pop	{r6, lr}">>,
    ?assertStream(arm32, Dump, ?BACKEND:stream(State1)).

%% Test shift_right_arith
shift_right_arith_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    {State1, Reg} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
    {State2, Reg} = ?BACKEND:shift_right_arith(State1, {free, Reg}, 4),
    Stream = ?BACKEND:stream(State2),
    Dump = <<
        "   0:	e599602c 	ldr	r6, [r9, #44]	@ 0x2c\n"
        "   4:	e1a06246 	asr	r6, r6, #4"
    >>,
    ?assertStream(arm32, Dump, Stream).

%% Test large jump table
jump_table_large_labels_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    State1 = ?BACKEND:jump_table(State0, 512),
    Stream = ?BACKEND:stream(State1),
    ?assertEqual((512 + 1) * 4, byte_size(Stream)).

%% mul/3 has a shift-and-add clause per constant the compiler emits (tuple and
%% record index scaling), plus a generic fallback for everything else. Only the
%% powers of two show up in the test corpus, so the rest are pinned here.
mul_constants_test_() ->
    [
        {"mul by 1", fun() ->
            State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
            {State1, Reg} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
            State2x = ?BACKEND:mul(State1, Reg, 1),
            State2 = ?BACKEND:flush(State2x),
            Dump = <<"   0:	e599602c 	ldr	r6, [r9, #44]	@ 0x2c">>,
            ?assertStream(arm32, Dump, ?BACKEND:stream(State2))
        end},
        {"mul by 2", fun() ->
            State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
            {State1, Reg} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
            State2x = ?BACKEND:mul(State1, Reg, 2),
            State2 = ?BACKEND:flush(State2x),
            Dump = <<
                "   0:	e599602c 	ldr	r6, [r9, #44]	@ 0x2c\n"
                "   4:	e1a06086 	lsl	r6, r6, #1"
            >>,
            ?assertStream(arm32, Dump, ?BACKEND:stream(State2))
        end},
        {"mul by 3", fun() ->
            State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
            {State1, Reg} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
            State2x = ?BACKEND:mul(State1, Reg, 3),
            State2 = ?BACKEND:flush(State2x),
            Dump =
                <<
                    "   0:	e599602c 	ldr	r6, [r9, #44]	@ 0x2c\n"
                    "   4:	e1a05086 	lsl	r5, r6, #1\n"
                    "   8:	e0856006 	add	r6, r5, r6"
                >>,
            ?assertStream(arm32, Dump, ?BACKEND:stream(State2))
        end},
        {"mul by 4", fun() ->
            State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
            {State1, Reg} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
            State2x = ?BACKEND:mul(State1, Reg, 4),
            State2 = ?BACKEND:flush(State2x),
            Dump = <<
                "   0:	e599602c 	ldr	r6, [r9, #44]	@ 0x2c\n"
                "   4:	e1a06106 	lsl	r6, r6, #2"
            >>,
            ?assertStream(arm32, Dump, ?BACKEND:stream(State2))
        end},
        {"mul by 5", fun() ->
            State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
            {State1, Reg} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
            State2x = ?BACKEND:mul(State1, Reg, 5),
            State2 = ?BACKEND:flush(State2x),
            Dump =
                <<
                    "   0:	e599602c 	ldr	r6, [r9, #44]	@ 0x2c\n"
                    "   4:	e1a05106 	lsl	r5, r6, #2\n"
                    "   8:	e0856006 	add	r6, r5, r6"
                >>,
            ?assertStream(arm32, Dump, ?BACKEND:stream(State2))
        end},
        {"mul by 6", fun() ->
            State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
            {State1, Reg} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
            State2x = ?BACKEND:mul(State1, Reg, 6),
            State2 = ?BACKEND:flush(State2x),
            Dump =
                <<
                    "   0:	e599602c 	ldr	r6, [r9, #44]	@ 0x2c\n"
                    "   4:	e1a05086 	lsl	r5, r6, #1\n"
                    "   8:	e0856006 	add	r6, r5, r6\n"
                    "   c:	e1a06086 	lsl	r6, r6, #1"
                >>,
            ?assertStream(arm32, Dump, ?BACKEND:stream(State2))
        end},
        {"mul by 7", fun() ->
            State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
            {State1, Reg} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
            State2x = ?BACKEND:mul(State1, Reg, 7),
            State2 = ?BACKEND:flush(State2x),
            Dump =
                <<
                    "   0:	e599602c 	ldr	r6, [r9, #44]	@ 0x2c\n"
                    "   4:	e1a05186 	lsl	r5, r6, #3\n"
                    "   8:	e0456006 	sub	r6, r5, r6"
                >>,
            ?assertStream(arm32, Dump, ?BACKEND:stream(State2))
        end},
        {"mul by 8", fun() ->
            State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
            {State1, Reg} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
            State2x = ?BACKEND:mul(State1, Reg, 8),
            State2 = ?BACKEND:flush(State2x),
            Dump = <<
                "   0:	e599602c 	ldr	r6, [r9, #44]	@ 0x2c\n"
                "   4:	e1a06186 	lsl	r6, r6, #3"
            >>,
            ?assertStream(arm32, Dump, ?BACKEND:stream(State2))
        end},
        {"mul by 9", fun() ->
            State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
            {State1, Reg} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
            State2x = ?BACKEND:mul(State1, Reg, 9),
            State2 = ?BACKEND:flush(State2x),
            Dump =
                <<
                    "   0:	e599602c 	ldr	r6, [r9, #44]	@ 0x2c\n"
                    "   4:	e1a05186 	lsl	r5, r6, #3\n"
                    "   8:	e0856006 	add	r6, r5, r6"
                >>,
            ?assertStream(arm32, Dump, ?BACKEND:stream(State2))
        end},
        {"mul by 10", fun() ->
            State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
            {State1, Reg} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
            State2x = ?BACKEND:mul(State1, Reg, 10),
            State2 = ?BACKEND:flush(State2x),
            Dump =
                <<
                    "   0:	e599602c 	ldr	r6, [r9, #44]	@ 0x2c\n"
                    "   4:	e1a05106 	lsl	r5, r6, #2\n"
                    "   8:	e0856006 	add	r6, r5, r6\n"
                    "   c:	e1a06086 	lsl	r6, r6, #1"
                >>,
            ?assertStream(arm32, Dump, ?BACKEND:stream(State2))
        end},
        {"mul by 15", fun() ->
            State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
            {State1, Reg} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
            State2x = ?BACKEND:mul(State1, Reg, 15),
            State2 = ?BACKEND:flush(State2x),
            Dump =
                <<
                    "   0:	e599602c 	ldr	r6, [r9, #44]	@ 0x2c\n"
                    "   4:	e1a05206 	lsl	r5, r6, #4\n"
                    "   8:	e0456006 	sub	r6, r5, r6"
                >>,
            ?assertStream(arm32, Dump, ?BACKEND:stream(State2))
        end},
        {"mul by 16", fun() ->
            State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
            {State1, Reg} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
            State2x = ?BACKEND:mul(State1, Reg, 16),
            State2 = ?BACKEND:flush(State2x),
            Dump = <<
                "   0:	e599602c 	ldr	r6, [r9, #44]	@ 0x2c\n"
                "   4:	e1a06206 	lsl	r6, r6, #4"
            >>,
            ?assertStream(arm32, Dump, ?BACKEND:stream(State2))
        end},
        {"mul by 32", fun() ->
            State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
            {State1, Reg} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
            State2x = ?BACKEND:mul(State1, Reg, 32),
            State2 = ?BACKEND:flush(State2x),
            Dump = <<
                "   0:	e599602c 	ldr	r6, [r9, #44]	@ 0x2c\n"
                "   4:	e1a06286 	lsl	r6, r6, #5"
            >>,
            ?assertStream(arm32, Dump, ?BACKEND:stream(State2))
        end},
        {"mul by 64", fun() ->
            State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
            {State1, Reg} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
            State2x = ?BACKEND:mul(State1, Reg, 64),
            State2 = ?BACKEND:flush(State2x),
            Dump = <<
                "   0:	e599602c 	ldr	r6, [r9, #44]	@ 0x2c\n"
                "   4:	e1a06306 	lsl	r6, r6, #6"
            >>,
            ?assertStream(arm32, Dump, ?BACKEND:stream(State2))
        end},
        {"mul by 100", fun() ->
            State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
            {State1, Reg} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
            State2x = ?BACKEND:mul(State1, Reg, 100),
            State2 = ?BACKEND:flush(State2x),
            Dump =
                <<
                    "   0:	e599602c 	ldr	r6, [r9, #44]	@ 0x2c\n"
                    "   4:	e3a05064 	mov	r5, #100	@ 0x64\n"
                    "   8:	e0060596 	mul	r6, r6, r5"
                >>,
            ?assertStream(arm32, Dump, ?BACKEND:stream(State2))
        end},
        {"mul by 12345", fun() ->
            State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
            {State1, Reg} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
            State2x = ?BACKEND:mul(State1, Reg, 12345),
            State2 = ?BACKEND:flush(State2x),
            Dump =
                <<
                    "   0:	e599602c 	ldr	r6, [r9, #44]	@ 0x2c\n"
                    "   4:	e59f5000 	ldr	r5, [pc]	@ 0xc\n"
                    "   8:	e0060596 	mul	r6, r6, r5\n"
                    "   c:	00003039 	andeq	r3, r0, r9, lsr r0"
                >>,
            ?assertStream(arm32, Dump, ?BACKEND:stream(State2))
        end}
    ].

%% and_/3 with immediates outside the ARM rotated-imm12 encoding: the mask goes
%% through mov_immediate (16#FFFFFF and the small negatives have their own
%% encodings, via BIC).
and_large_immediate_test_() ->
    [
        {"and_ with 16#FFFFFF", fun() ->
            State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
            {State1, Reg} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
            {State2x, _} = ?BACKEND:and_(State1, {free, Reg}, 16#FFFFFF),
            State2 = ?BACKEND:flush(State2x),
            Dump =
                <<
                    "   0:	e599602c 	ldr	r6, [r9, #44]	@ 0x2c\n"
                    "   4:	e3c664ff 	bic	r6, r6, #-16777216	@ 0xff000000"
                >>,
            ?assertStream(arm32, Dump, ?BACKEND:stream(State2))
        end},
        {"and_ with -16", fun() ->
            State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
            {State1, Reg} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
            {State2x, _} = ?BACKEND:and_(State1, {free, Reg}, -16),
            State2 = ?BACKEND:flush(State2x),
            Dump =
                <<
                    "   0:	e599602c 	ldr	r6, [r9, #44]	@ 0x2c\n"
                    "   4:	e3c6600f 	bic	r6, r6, #15"
                >>,
            ?assertStream(arm32, Dump, ?BACKEND:stream(State2))
        end},
        {"and_ with -256", fun() ->
            State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
            {State1, Reg} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
            {State2x, _} = ?BACKEND:and_(State1, {free, Reg}, -256),
            State2 = ?BACKEND:flush(State2x),
            Dump =
                <<
                    "   0:	e599602c 	ldr	r6, [r9, #44]	@ 0x2c\n"
                    "   4:	e3c660ff 	bic	r6, r6, #255	@ 0xff"
                >>,
            ?assertStream(arm32, Dump, ?BACKEND:stream(State2))
        end},
        {"and_ with 16#12345", fun() ->
            State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
            {State1, Reg} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
            {State2x, _} = ?BACKEND:and_(State1, {free, Reg}, 16#12345),
            State2 = ?BACKEND:flush(State2x),
            Dump =
                <<
                    "   0:	e599602c 	ldr	r6, [r9, #44]	@ 0x2c\n"
                    "   4:	e59f5000 	ldr	r5, [pc]	@ 0xc\n"
                    "   8:	e0066005 	and	r6, r6, r5\n"
                    "   c:	00012345 	andeq	r2, r1, r5, asr #6"
                >>,
            ?assertStream(arm32, Dump, ?BACKEND:stream(State2))
        end},
        {"and_ with 16#7FFFFFFF", fun() ->
            State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
            {State1, Reg} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
            {State2x, _} = ?BACKEND:and_(State1, {free, Reg}, 16#7FFFFFFF),
            State2 = ?BACKEND:flush(State2x),
            Dump =
                <<
                    "   0:	e599602c 	ldr	r6, [r9, #44]	@ 0x2c\n"
                    "   4:	e3c66102 	bic	r6, r6, #-2147483648	@ 0x80000000"
                >>,
            ?assertStream(arm32, Dump, ?BACKEND:stream(State2))
        end}
    ].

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
                    "   0:	e599602c 	ldr	r6, [r9, #44]	@ 0x2c\n"
                    "   4:	e3a05004 	mov	r5, #4\n"
                    "   8:	e0866005 	add	r6, r6, r5\n"
                    "   c:	e5966ffc 	ldr	r6, [r6, #4092]	@ 0xffc"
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
                    "   0:	e599602c 	ldr	r6, [r9, #44]	@ 0x2c\n"
                    "   4:	e3a0502a 	mov	r5, #42	@ 0x2a\n"
                    "   8:	e3a04004 	mov	r4, #4\n"
                    "   c:	e0844006 	add	r4, r4, r6\n"
                    "  10:	e5845ffc 	str	r5, [r4, #4092]	@ 0xffc"
                >>
            )
        end}
    ].

%% The literal pool is normally flushed at terminal instructions only. A long
%% chain of conditional branches -- a select_val over many values, say -- emits
%% thousands of bytes without reaching one, so a literal loaded before the chain
%% would end up further from its own pool than the 4095 byte range of the
%% pc-relative ldr that reads it, and laying the pool out would fail.
literal_pool_across_long_branch_chain_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    {State0a, Reg} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
    %% Not encodable as an ARM immediate, so it goes through the literal pool.
    State1 = ?BACKEND:add(State0a, Reg, 16#12345678),
    State2 = lists:foldl(
        %% Comparison values stay ARM-encodable immediates on purpose: a value
        %% needing the pool itself would keep it fed and hide the problem.
        fun(N, AccState) ->
            ?BACKEND:jump_to_label_cond(AccState, {Reg, '==', N rem 256}, 1)
        end,
        State1,
        lists:seq(1, 2000)
    ),
    State3 = ?BACKEND:add_label(State2, 1),
    Stream = ?BACKEND:stream(?BACKEND:flush(State3)),
    ?assert(byte_size(Stream) > 4095).

% A wide tuple or map stores its elements one after another. Those stores
% encode their own offsets, so nothing adds a literal and, before the check
% in move_to_array_element, nothing looked at the pending pool either: a
% literal loaded before the run ended up further from its own pool than the
% 4095 byte range of the pc-relative ldr that reads it.
literal_pool_across_wide_tuple_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    {State0a, Reg} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
    % Not encodable as an immediate, so it goes through the literal pool.
    State1 = ?BACKEND:add(State0a, Reg, 16#12345678),
    {State2, Ptr} = ?BACKEND:copy_to_native_register(State1, Reg),
    State3 = lists:foldl(
        % Element stores only, exactly what put_tuple2 emits: no literal is
        % added here, so the pool is never fed and never re-examined.
        fun(N, AccState) -> ?BACKEND:move_to_array_element(AccState, Reg, Ptr, N) end,
        State2,
        lists:seq(0, 600)
    ),
    Stream = ?BACKEND:stream(?BACKEND:flush(State3)),
    ?assert(byte_size(Stream) > 4095).

large_operand_state() ->
    ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)).

large_operand_dump(State, Dump) ->
    ?assertStream(arm32, Dump, ?BACKEND:stream(?BACKEND:flush(State))).

%% A single-key map update is one call: the primitive trims the extended
%% registers, makes room, collecting if needed, and updates. Hence what is around
%% it: what is cached is written back before and is not trusted after.
put_map_one_test_() ->
    [
        {"M#{K => V}", fun() ->
            Stream = jit_tests_common:compile_opcodes(?BACKEND, ?PUT_MAP_ASSOC_ONE_OPCODES),
            Dump = <<
                "   0:	e59761b8 	ldr	r6, [r7, #440]	@ 0x1b8\n"
                "   4:	e92d4040 	push	{r6, lr}\n"
                "   8:	e599002c 	ldr	r0, [r9, #44]	@ 0x2c\n"
                "   c:	e5991030 	ldr	r1, [r9, #48]	@ 0x30\n"
                "  10:	e5992034 	ldr	r2, [r9, #52]	@ 0x34\n"
                "  14:	e3a03003 	mov	r3, #3\n"
                "  18:	e5898028 	str	r8, [r9, #40]	@ 0x28\n"
                "  1c:	e12fff36 	blx	r6\n"
                "  20:	e1a05000 	mov	r5, r0\n"
                "  24:	e8bd4040 	pop	{r6, lr}\n"
                "  28:	e5998028 	ldr	r8, [r9, #40]	@ 0x28\n"
                "  2c:	e3550000 	cmp	r5, #0\n"
                "  30:	1a000004 	bne	0x48\n"
                "  34:	e5976018 	ldr	r6, [r7, #24]\n"
                "  38:	e3a00044 	mov	r0, #68	@ 0x44\n"
                "  3c:	e5898028 	str	r8, [r9, #40]	@ 0x28\n"
                "  40:	e58ab008 	str	fp, [sl, #8]\n"
                "  44:	e12fff16 	bx	r6\n"
                "  48:	e5885000 	str	r5, [r8]\n"
                "  4c:	e5976028 	ldr	r6, [r7, #40]	@ 0x28\n"
                "  50:	e5898028 	str	r8, [r9, #40]	@ 0x28\n"
                "  54:	e58ab008 	str	fp, [sl, #8]\n"
                "  58:	e12fff16 	bx	r6"
            >>,
            ?assertStream(arm32, Dump, Stream)
        end},
        {"M#{K := V}", fun() ->
            Stream = jit_tests_common:compile_opcodes(?BACKEND, ?PUT_MAP_EXACT_ONE_OPCODES),
            Dump = <<
                "   0:	e59761bc 	ldr	r6, [r7, #444]	@ 0x1bc\n"
                "   4:	e92d4040 	push	{r6, lr}\n"
                "   8:	e599002c 	ldr	r0, [r9, #44]	@ 0x2c\n"
                "   c:	e5991030 	ldr	r1, [r9, #48]	@ 0x30\n"
                "  10:	e5992034 	ldr	r2, [r9, #52]	@ 0x34\n"
                "  14:	e3a03003 	mov	r3, #3\n"
                "  18:	e5898028 	str	r8, [r9, #40]	@ 0x28\n"
                "  1c:	e12fff36 	blx	r6\n"
                "  20:	e1a05000 	mov	r5, r0\n"
                "  24:	e8bd4040 	pop	{r6, lr}\n"
                "  28:	e5998028 	ldr	r8, [r9, #40]	@ 0x28\n"
                "  2c:	e3150001 	tst	r5, #1\n"
                "  30:	0a00000d 	beq	0x6c\n"
                "  34:	e3550003 	cmp	r5, #3\n"
                "  38:	1a000006 	bne	0x58\n"
                "  3c:	e5976000 	ldr	r6, [r7]\n"
                "  40:	e3a0004c 	mov	r0, #76	@ 0x4c\n"
                "  44:	e59f1008 	ldr	r1, [pc, #8]	@ 0x54\n"
                "  48:	e5898028 	str	r8, [r9, #40]	@ 0x28\n"
                "  4c:	e58ab008 	str	fp, [sl, #8]\n"
                "  50:	e12fff16 	bx	r6\n"
                "  54:	0000010b 	andeq	r0, r0, fp, lsl #2\n"
                "  58:	e5976018 	ldr	r6, [r7, #24]\n"
                "  5c:	e3a00068 	mov	r0, #104	@ 0x68\n"
                "  60:	e5898028 	str	r8, [r9, #40]	@ 0x28\n"
                "  64:	e58ab008 	str	fp, [sl, #8]\n"
                "  68:	e12fff16 	bx	r6\n"
                "  6c:	e5885000 	str	r5, [r8]\n"
                "  70:	e5976028 	ldr	r6, [r7, #40]	@ 0x28\n"
                "  74:	e5898028 	str	r8, [r9, #40]	@ 0x28\n"
                "  78:	e58ab008 	str	fp, [sl, #8]\n"
                "  7c:	e12fff16 	bx	r6"
            >>,
            ?assertStream(arm32, Dump, Stream)
        end},
        {"M#{K := V} in a guard", fun() ->
            Stream = jit_tests_common:compile_opcodes(
                ?BACKEND, ?PUT_MAP_EXACT_ONE_GUARD_OPCODES
            ),
            Dump = <<
                "   0:	e59761bc 	ldr	r6, [r7, #444]	@ 0x1bc\n"
                "   4:	e92d4040 	push	{r6, lr}\n"
                "   8:	e599002c 	ldr	r0, [r9, #44]	@ 0x2c\n"
                "   c:	e5991030 	ldr	r1, [r9, #48]	@ 0x30\n"
                "  10:	e5992034 	ldr	r2, [r9, #52]	@ 0x34\n"
                "  14:	e3a03003 	mov	r3, #3\n"
                "  18:	e5898028 	str	r8, [r9, #40]	@ 0x28\n"
                "  1c:	e12fff36 	blx	r6\n"
                "  20:	e1a05000 	mov	r5, r0\n"
                "  24:	e8bd4040 	pop	{r6, lr}\n"
                "  28:	e5998028 	ldr	r8, [r9, #40]	@ 0x28\n"
                "  2c:	e3150001 	tst	r5, #1\n"
                "  30:	0a000006 	beq	0x50\n"
                "  34:	e3550003 	cmp	r5, #3\n"
                "  38:	0afffff0 	beq	0x0\n"
                "  3c:	e5976018 	ldr	r6, [r7, #24]\n"
                "  40:	e3a0004c 	mov	r0, #76	@ 0x4c\n"
                "  44:	e5898028 	str	r8, [r9, #40]	@ 0x28\n"
                "  48:	e58ab008 	str	fp, [sl, #8]\n"
                "  4c:	e12fff16 	bx	r6\n"
                "  50:	e5885000 	str	r5, [r8]\n"
                "  54:	e5976028 	ldr	r6, [r7, #40]	@ 0x28\n"
                "  58:	e5898028 	str	r8, [r9, #40]	@ 0x28\n"
                "  5c:	e58ab008 	str	fp, [sl, #8]\n"
                "  60:	e12fff16 	bx	r6"
            >>,
            ?assertStream(arm32, Dump, Stream)
        end}
    ].

load_literal_test_() ->
    [
        {"two literals", fun() ->
            Stream = jit_tests_common:compile_opcodes(?BACKEND, ?LOAD_LITERALS_OPCODES),
            Dump = <<
                "   0:	e24f6a05 	sub	r6, pc, #20480	@ 0x5000\n"
                "   4:	e5166de4 	ldr	r6, [r6, #-3556]	@ 0xfffff21c\n"
                "   8:	e3560000 	cmp	r6, #0\n"
                "   c:	0a000012 	beq	0x5c\n"
                "  10:	e5886000 	str	r6, [r8]\n"
                "  14:	e24f6a05 	sub	r6, pc, #20480	@ 0x5000\n"
                "  18:	e5166df4 	ldr	r6, [r6, #-3572]	@ 0xfffff20c\n"
                "  1c:	e3560000 	cmp	r6, #0\n"
                "  20:	0a000012 	beq	0x70\n"
                "  24:	e5886004 	str	r6, [r8, #4]\n"
                "  28:	e5976028 	ldr	r6, [r7, #40]	@ 0x28\n"
                "  2c:	e5898028 	str	r8, [r9, #40]	@ 0x28\n"
                "  30:	e58ab008 	str	fp, [sl, #8]\n"
                "  34:	e12fff16 	bx	r6\n"
                "  38:	e92d407f 	push	{r0, r1, r2, r3, r4, r5, r6, lr}\n"
                "  3c:	e5975038 	ldr	r5, [r7, #56]	@ 0x38\n"
                "  40:	e1a00006 	mov	r0, r6\n"
                "  44:	e5898028 	str	r8, [r9, #40]	@ 0x28\n"
                "  48:	e12fff35 	blx	r5\n"
                "  4c:	e58d0018 	str	r0, [sp, #24]\n"
                "  50:	e8bd407f 	pop	{r0, r1, r2, r3, r4, r5, r6, lr}\n"
                "  54:	e5998028 	ldr	r8, [r9, #40]	@ 0x28\n"
                "  58:	e12fff1e 	bx	lr\n"
                "  5c:	e92d5000 	push	{ip, lr}\n"
                "  60:	e3a06001 	mov	r6, #1\n"
                "  64:	ebfffff3 	bl	0x38\n"
                "  68:	e8bd5000 	pop	{ip, lr}\n"
                "  6c:	eaffffe7 	b	0x10\n"
                "  70:	e92d5000 	push	{ip, lr}\n"
                "  74:	e3a06002 	mov	r6, #2\n"
                "  78:	ebffffee 	bl	0x38\n"
                "  7c:	e8bd5000 	pop	{ip, lr}\n"
                "  80:	eaffffe7 	b	0x24"
            >>,
            ?assertStream(arm32, Dump, Stream)
        end},
        {"literals in use", fun() ->
            Stream = jit_tests_common:compile_opcodes(?BACKEND, ?LOAD_LIVE_LITERALS_OPCODES),
            Dump = <<
                "   0:	e24f6a05 	sub	r6, pc, #20480	@ 0x5000\n"
                "   4:	e5166de4 	ldr	r6, [r6, #-3556]	@ 0xfffff21c\n"
                "   8:	e3560000 	cmp	r6, #0\n"
                "   c:	0a000029 	beq	0xb8\n"
                "  10:	e24f5a05 	sub	r5, pc, #20480	@ 0x5000\n"
                "  14:	e5155df0 	ldr	r5, [r5, #-3568]	@ 0xfffff210\n"
                "  18:	e3550000 	cmp	r5, #0\n"
                "  1c:	0a000033 	beq	0xf0\n"
                "  20:	e24f4a05 	sub	r4, pc, #20480	@ 0x5000\n"
                "  24:	e5144dfc 	ldr	r4, [r4, #-3580]	@ 0xfffff204\n"
                "  28:	e3540000 	cmp	r4, #0\n"
                "  2c:	0a00003d 	beq	0x128\n"
                "  30:	e59731b8 	ldr	r3, [r7, #440]	@ 0x1b8\n"
                "  34:	e92d4008 	push	{r3, lr}\n"
                "  38:	e1a02006 	mov	r2, r6\n"
                "  3c:	e1a06003 	mov	r6, r3\n"
                "  40:	e1a00002 	mov	r0, r2\n"
                "  44:	e1a01005 	mov	r1, r5\n"
                "  48:	e1a02004 	mov	r2, r4\n"
                "  4c:	e3a03000 	mov	r3, #0\n"
                "  50:	e5898028 	str	r8, [r9, #40]	@ 0x28\n"
                "  54:	e12fff36 	blx	r6\n"
                "  58:	e1a06000 	mov	r6, r0\n"
                "  5c:	e8bd4008 	pop	{r3, lr}\n"
                "  60:	e5998028 	ldr	r8, [r9, #40]	@ 0x28\n"
                "  64:	e3560000 	cmp	r6, #0\n"
                "  68:	1a000004 	bne	0x80\n"
                "  6c:	e5976018 	ldr	r6, [r7, #24]\n"
                "  70:	e3a0007c 	mov	r0, #124	@ 0x7c\n"
                "  74:	e5898028 	str	r8, [r9, #40]	@ 0x28\n"
                "  78:	e58ab008 	str	fp, [sl, #8]\n"
                "  7c:	e12fff16 	bx	r6\n"
                "  80:	e5886000 	str	r6, [r8]\n"
                "  84:	e5976028 	ldr	r6, [r7, #40]	@ 0x28\n"
                "  88:	e5898028 	str	r8, [r9, #40]	@ 0x28\n"
                "  8c:	e58ab008 	str	fp, [sl, #8]\n"
                "  90:	e12fff16 	bx	r6\n"
                "  94:	e92d407f 	push	{r0, r1, r2, r3, r4, r5, r6, lr}\n"
                "  98:	e5975038 	ldr	r5, [r7, #56]	@ 0x38\n"
                "  9c:	e1a00006 	mov	r0, r6\n"
                "  a0:	e5898028 	str	r8, [r9, #40]	@ 0x28\n"
                "  a4:	e12fff35 	blx	r5\n"
                "  a8:	e58d0018 	str	r0, [sp, #24]\n"
                "  ac:	e8bd407f 	pop	{r0, r1, r2, r3, r4, r5, r6, lr}\n"
                "  b0:	e5998028 	ldr	r8, [r9, #40]	@ 0x28\n"
                "  b4:	e12fff1e 	bx	lr\n"
                "  b8:	e92d5000 	push	{ip, lr}\n"
                "  bc:	e3a06001 	mov	r6, #1\n"
                "  c0:	ebfffff3 	bl	0x94\n"
                "  c4:	e8bd5000 	pop	{ip, lr}\n"
                "  c8:	eaffffd0 	b	0x10\n"
                "  cc:	e92d407f 	push	{r0, r1, r2, r3, r4, r5, r6, lr}\n"
                "  d0:	e5976038 	ldr	r6, [r7, #56]	@ 0x38\n"
                "  d4:	e1a00005 	mov	r0, r5\n"
                "  d8:	e5898028 	str	r8, [r9, #40]	@ 0x28\n"
                "  dc:	e12fff36 	blx	r6\n"
                "  e0:	e58d0014 	str	r0, [sp, #20]\n"
                "  e4:	e8bd407f 	pop	{r0, r1, r2, r3, r4, r5, r6, lr}\n"
                "  e8:	e5998028 	ldr	r8, [r9, #40]	@ 0x28\n"
                "  ec:	e12fff1e 	bx	lr\n"
                "  f0:	e92d5000 	push	{ip, lr}\n"
                "  f4:	e3a05002 	mov	r5, #2\n"
                "  f8:	ebfffff3 	bl	0xcc\n"
                "  fc:	e8bd5000 	pop	{ip, lr}\n"
                " 100:	eaffffc6 	b	0x20\n"
                " 104:	e92d407f 	push	{r0, r1, r2, r3, r4, r5, r6, lr}\n"
                " 108:	e5976038 	ldr	r6, [r7, #56]	@ 0x38\n"
                " 10c:	e1a00004 	mov	r0, r4\n"
                " 110:	e5898028 	str	r8, [r9, #40]	@ 0x28\n"
                " 114:	e12fff36 	blx	r6\n"
                " 118:	e58d0010 	str	r0, [sp, #16]\n"
                " 11c:	e8bd407f 	pop	{r0, r1, r2, r3, r4, r5, r6, lr}\n"
                " 120:	e5998028 	ldr	r8, [r9, #40]	@ 0x28\n"
                " 124:	e12fff1e 	bx	lr\n"
                " 128:	e92d5000 	push	{ip, lr}\n"
                " 12c:	e3a04003 	mov	r4, #3\n"
                " 130:	ebfffff3 	bl	0x104\n"
                " 134:	e8bd5000 	pop	{ip, lr}\n"
                " 138:	eaffffbc 	b	0x30"
            >>,
            ?assertStream(arm32, Dump, Stream)
        end},
        {"index that is not an immediate", fun() ->
            Stream = jit_tests_common:compile_opcodes(?BACKEND, ?LOAD_FAR_LITERAL_OPCODES),
            Dump = <<
                "   0:	e51f6fc8 	ldr	r6, [pc, #-4040]	@ 0xfffff040\n"
                "   4:	e3560000 	cmp	r6, #0\n"
                "   8:	0a00000d 	beq	0x44\n"
                "   c:	e5886000 	str	r6, [r8]\n"
                "  10:	e5976028 	ldr	r6, [r7, #40]	@ 0x28\n"
                "  14:	e5898028 	str	r8, [r9, #40]	@ 0x28\n"
                "  18:	e58ab008 	str	fp, [sl, #8]\n"
                "  1c:	e12fff16 	bx	r6\n"
                "  20:	e92d407f 	push	{r0, r1, r2, r3, r4, r5, r6, lr}\n"
                "  24:	e5975038 	ldr	r5, [r7, #56]	@ 0x38\n"
                "  28:	e1a00006 	mov	r0, r6\n"
                "  2c:	e5898028 	str	r8, [r9, #40]	@ 0x28\n"
                "  30:	e12fff35 	blx	r5\n"
                "  34:	e58d0018 	str	r0, [sp, #24]\n"
                "  38:	e8bd407f 	pop	{r0, r1, r2, r3, r4, r5, r6, lr}\n"
                "  3c:	e5998028 	ldr	r8, [r9, #40]	@ 0x28\n"
                "  40:	e12fff1e 	bx	lr\n"
                "  44:	e92d5000 	push	{ip, lr}\n"
                "  48:	e59f6008 	ldr	r6, [pc, #8]	@ 0x58\n"
                "  4c:	ebfffff3 	bl	0x20\n"
                "  50:	e8bd5000 	pop	{ip, lr}\n"
                "  54:	eaffffec 	b	0xc\n"
                "  58:	00001388 	andeq	r1, r0, r8, lsl #7"
            >>,
            ?assertStream(arm32, Dump, Stream)
        end}
    ].

% Constants of the module, relatively to the instruction that loads them: what the
% loader knows of the module, the term of an atom, a literal that may not be loaded,
% the function of a BIF.
module_constants_test_() ->
    [
        {"the last constant", fun() ->
            ?assertEqual(
                [jit_arm32_asm:ldr(al, r6, {pc, -24})],
                constant_code(get_module_catch_labels_base, [], {3, 2, 1}, 0)
            )
        end},
        {"atom", fun() ->
            ?assertEqual(
                [jit_arm32_asm:ldr(al, r6, {pc, -52})],
                constant_code(get_module_atom_term, [1], {3, 2, 1}, 0)
            )
        end},
        {"imported BIF", fun() ->
            ?assertEqual(
                [jit_arm32_asm:ldr(al, r6, {pc, -36}), jit_arm32_asm:ldr(al, r6, {r6, 4})],
                constant_code(move_imported_bif_to_native_register, [1], {3, 2, 1}, 0)
            )
        end},
        {"literal", fun() ->
            [Load | _] = constant_code(get_module_literal, [0], {3, 2, 1}, 0),
            ?assertEqual(jit_arm32_asm:ldr(al, r6, {pc, -32}), Load)
        end}
    ].

% The distance is the one of the constant, whatever it is
module_constants_distance_test_() ->
    [
        {lists:flatten(io_lib:format("atom ~p, ~p bytes from the start", [Index, Start])), fun() ->
            Counts = {200000, 30, 20},
            Code = constant_code(get_module_atom_term, [Index], Counts, Start),
            ?assertEqual(
                {Index, jit_constants:code_atom_offset(Counts, 4, Index)},
                {Index, loaded_address(Code, Start)}
            ),
            ?assertEqual({Index, Length}, {Index, length(Code)})
        end}
     || {Index, Start, Length} <- [
            {200000, 0, 1},
            {200000, 3800, 1},
            {200000, 4096, 2},
            {199000, 0, 2},
            {198000, 40000, 2},
            {1, 0, 2},
            {1, 300000, 3}
        ]
    ].

% Where instructions at Start, from the start of the code, load a word from
loaded_address(Instructions, Start) ->
    lists:foldl(
        fun(<<Instruction:32/little>>, Base) ->
            From =
                case (Instruction bsr 16) band 15 of
                    15 -> Start + 8;
                    6 -> Base
                end,
            Imm = Instruction band 16#FFF,
            case Instruction bsr 20 of
                % sub
                16#E24 ->
                    Rotate = 2 * (Imm bsr 8),
                    Imm8 = Imm band 255,
                    From - ((Imm8 bsl (32 - Rotate)) band 16#FFFFFFFF);
                % ldr with an offset that is subtracted
                16#E51 ->
                    From - Imm
            end
        end,
        undefined,
        Instructions
    ).

% The instructions of a load of a constant, Start bytes after the start of the code,
% which is not the one of the stream
constant_code(Function, Args, Counts, Start) ->
    Header = <<0:(12 * 8)>>,
    Stream = jit_stream_binary:append(jit_stream_binary:new(0), Header),
    State0 = ?BACKEND:set_constants_counts(
        ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, Stream), Counts
    ),
    State1 = lists:foldl(fun(_, S) -> ?BACKEND:debugger(S) end, State0, lists:seq(1, Start div 4)),
    {State2, r6} = apply(?BACKEND, Function, [State1 | Args]),
    <<_:(12 + Start)/binary, Code/binary>> = ?BACKEND:stream(State2),
    [I || <<I:4/binary>> <= Code].
