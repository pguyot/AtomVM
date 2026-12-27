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

-module(jit_x86_64_tests).

-include_lib("eunit/include/eunit.hrl").

-include("jit/include/jit.hrl").
-include("jit/src/term.hrl").
-include("jit/src/default_atoms.hrl").
-include("jit/src/primitives.hrl").
-include("jit/src/opcodes.hrl").
-include("jit_tests_common.hrl").

-define(BACKEND, jit_x86_64).

% disassembly obtained with:
% x86_64-elf-objdump -b binary -D dump.bin -M x86-64 -mi386

call_primitive_0_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    {State1, rax} = ?BACKEND:call_primitive(State0, 0, [ctx, jit_state]),
    Stream = ?BACKEND:stream(State1),
    Dump =
        <<
            "   0:	50                   	push   %rax\n"
            "   1:	4d 89 66 18          	mov    %r12,0x18(%r14)\n"
            "   5:	4d 89 7e 50          	mov    %r15,0x50(%r14)\n"
            "   9:	48 8b 03             	mov    (%rbx),%rax\n"
            "   c:	ff d0                	call   *%rax\n"
            "   e:	41 5b                	pop    %r11\n"
            "  10:	4d 8b 66 18          	mov    0x18(%r14),%r12\n"
            "  14:	4d 8b 7e 50          	mov    0x50(%r14),%r15"
        >>,
    ?assertStream(x86_64, Dump, Stream).

call_primitive_1_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    {State1, rax} = ?BACKEND:call_primitive(State0, 1, [ctx, jit_state]),
    Stream = ?BACKEND:stream(State1),
    Dump =
        <<
            "   0:	50                   	push   %rax\n"
            "   1:	4d 89 66 18          	mov    %r12,0x18(%r14)\n"
            "   5:	4d 89 7e 50          	mov    %r15,0x50(%r14)\n"
            "   9:	48 8b 43 08          	mov    0x8(%rbx),%rax\n"
            "   d:	ff d0                	call   *%rax\n"
            "   f:	41 5b                	pop    %r11\n"
            "  11:	4d 8b 66 18          	mov    0x18(%r14),%r12\n"
            "  15:	4d 8b 7e 50          	mov    0x50(%r14),%r15"
        >>,
    ?assertStream(x86_64, Dump, Stream).

call_primitive_2_args_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    {State1, rax} = ?BACKEND:call_primitive(State0, 2, [ctx, 42, 43, 44]),
    Stream = ?BACKEND:stream(State1),
    Dump =
        <<
            "   0:	50                   	push   %rax\n"
            "   1:	bf 2a 00 00 00       	mov    $0x2a,%edi\n"
            "   6:	be 2b 00 00 00       	mov    $0x2b,%esi\n"
            "   b:	ba 2c 00 00 00       	mov    $0x2c,%edx\n"
            "  10:	4d 89 66 18          	mov    %r12,0x18(%r14)\n"
            "  14:	4d 89 7e 50          	mov    %r15,0x50(%r14)\n"
            "  18:	48 8b 43 10          	mov    0x10(%rbx),%rax\n"
            "  1c:	ff d0                	call   *%rax\n"
            "  1e:	41 5b                	pop    %r11\n"
            "  20:	4d 8b 66 18          	mov    0x18(%r14),%r12\n"
            "  24:	4d 8b 7e 50          	mov    0x50(%r14),%r15"
        >>,
    ?assertStream(x86_64, Dump, Stream).

%% Regression: an immediate argument whose target parameter register is still
%% occupied by a *later* register argument used to crash set_args0 with
%% `xchgq(imm, ParamReg)` (function_clause in x86_64_x_reg). Here the immediate
%% 42 targets rdx (3rd parameter) while the 4th argument still lives in rdx, so
%% rdx must be moved out (to rcx) before the immediate is loaded into it.
call_primitive_immediate_param_conflict_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    {State1, rax} = ?BACKEND:call_primitive(State0, 0, [r8, r9, 42, rdx]),
    Stream = ?BACKEND:stream(State1),
    Dump =
        <<
            "   0:	50                   	push   %rax\n"
            "   1:	4c 89 c7             	mov    %r8,%rdi\n"
            "   4:	4c 89 ce             	mov    %r9,%rsi\n"
            "   7:	48 89 d1             	mov    %rdx,%rcx\n"
            "   a:	ba 2a 00 00 00       	mov    $0x2a,%edx\n"
            "   f:	4d 89 66 18          	mov    %r12,0x18(%r14)\n"
            "  13:	4d 89 7e 50          	mov    %r15,0x50(%r14)\n"
            "  17:	48 8b 03             	mov    (%rbx),%rax\n"
            "  1a:	ff d0                	call   *%rax\n"
            "  1c:	41 5b                	pop    %r11\n"
            "  1e:	4d 8b 66 18          	mov    0x18(%r14),%r12\n"
            "  22:	4d 8b 7e 50          	mov    0x50(%r14),%r15"
        >>,
    ?assertStream(x86_64, Dump, Stream).

add_overflow_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    {State1, RegA} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
    {State2, RegB} = ?BACKEND:move_to_native_register(State1, {x_reg, 1}),
    State3 = ?BACKEND:add_overflow(State2, RegA, RegB),
    Stream = ?BACKEND:stream(State3),
    Dump =
        <<
            "   0:	49 8b 46 58          	mov    0x58(%r14),%rax\n"
            "   4:	4d 8b 5e 60          	mov    0x60(%r14),%r11\n"
            "   8:	4c 01 d8             	add    %r11,%rax"
        >>,
    ?assertStream(x86_64, Dump, Stream).

add_overflow_imm_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    {State1, RegA} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
    State2 = ?BACKEND:add_overflow(State1, RegA, 32),
    Stream = ?BACKEND:stream(State2),
    Dump =
        <<
            "   0:	49 8b 46 58          	mov    0x58(%r14),%rax\n"
            "   4:	48 83 c0 20          	add    $0x20,%rax"
        >>,
    ?assertStream(x86_64, Dump, Stream).

sub_overflow_imm_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    {State1, RegA} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
    State2 = ?BACKEND:sub_overflow(State1, RegA, 32),
    Stream = ?BACKEND:stream(State2),
    Dump =
        <<
            "   0:	49 8b 46 58          	mov    0x58(%r14),%rax\n"
            "   4:	48 83 e8 20          	sub    $0x20,%rax"
        >>,
    ?assertStream(x86_64, Dump, Stream).

mul_overflow_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    {State1, RegA} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
    {State2, RegB} = ?BACKEND:move_to_native_register(State1, {x_reg, 1}),
    State3 = ?BACKEND:mul_overflow(State2, RegA, RegB),
    Stream = ?BACKEND:stream(State3),
    Dump =
        <<
            "   0:	49 8b 46 58          	mov    0x58(%r14),%rax\n"
            "   4:	4d 8b 5e 60          	mov    0x60(%r14),%r11\n"
            "   8:	48 83 e0 f0          	and    $0xfffffffffffffff0,%rax\n"
            "   c:	49 c1 fb 04          	sar    $0x4,%r11\n"
            "  10:	49 0f af c3          	imul   %r11,%rax"
        >>,
    ?assertStream(x86_64, Dump, Stream).

sub_overflow_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    {State1, RegA} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
    {State2, RegB} = ?BACKEND:move_to_native_register(State1, {x_reg, 1}),
    State3 = ?BACKEND:sub_overflow(State2, RegA, RegB),
    Stream = ?BACKEND:stream(State3),
    Dump =
        <<
            "   0:	49 8b 46 58          	mov    0x58(%r14),%rax\n"
            "   4:	4d 8b 5e 60          	mov    0x60(%r14),%r11\n"
            "   8:	4c 29 d8             	sub    %r11,%rax"
        >>,
    ?assertStream(x86_64, Dump, Stream).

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
            "   0:	49 8b 46 58          	mov    0x58(%r14),%rax\n"
            "   4:	4d 8b 5e 60          	mov    0x60(%r14),%r11\n"
            "   8:	4c 01 d8             	add    %r11,%rax\n"
            "   b:	0f 81 04 00 00 00    	jno    0x15\n"
            "  11:	49 89 46 68          	mov    %rax,0x68(%r14)"
        >>,
    ?assertStream(x86_64, Dump, Stream).

call_primitive_extended_regs_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    {State1, RegA} = ?BACKEND:call_primitive(
        State0, ?PRIM_EXTENDED_REGISTER_PTR, [ctx, 19]
    ),
    {State2, RegB} = ?BACKEND:call_primitive(
        State1, ?PRIM_EXTENDED_REGISTER_PTR, [ctx, 20]
    ),
    {State3, RegC} = ?BACKEND:call_primitive(
        State2, ?PRIM_EXTENDED_REGISTER_PTR, [ctx, 19]
    ),
    {State4, ResultReg} = ?BACKEND:call_primitive(State3, ?PRIM_PUT_LIST, [
        ctx, {free, {ptr, RegA}}, {free, {ptr, RegB}}
    ]),
    State5 = ?BACKEND:move_to_vm_register(State4, ResultReg, {ptr, RegC}),
    State6 = ?BACKEND:free_native_registers(State5, [ResultReg, {ptr, RegC}]),
    ?BACKEND:assert_all_native_free(State6),
    Stream = ?BACKEND:stream(State6),
    Dump =
        <<
            "   0:	50                   	push   %rax\n"
            "   1:	bf 13 00 00 00       	mov    $0x13,%edi\n"
            "   6:	48 8b 83 90 00 00 00 	mov    0x90(%rbx),%rax\n"
            "   d:	ff d0                	call   *%rax\n"
            "   f:	41 5b                	pop    %r11\n"
            "  11:	50                   	push   %rax\n"
            "  12:	bf 14 00 00 00       	mov    $0x14,%edi\n"
            "  17:	48 8b 83 90 00 00 00 	mov    0x90(%rbx),%rax\n"
            "  1e:	ff d0                	call   *%rax\n"
            "  20:	49 89 c3             	mov    %rax,%r11\n"
            "  23:	58                   	pop    %rax\n"
            "  24:	41 53                	push   %r11\n"
            "  26:	50                   	push   %rax\n"
            "  27:	50                   	push   %rax\n"
            "  28:	bf 13 00 00 00       	mov    $0x13,%edi\n"
            "  2d:	48 8b 83 90 00 00 00 	mov    0x90(%rbx),%rax\n"
            "  34:	ff d0                	call   *%rax\n"
            "  36:	41 5b                	pop    %r11\n"
            "  38:	49 89 c2             	mov    %rax,%r10\n"
            "  3b:	58                   	pop    %rax\n"
            "  3c:	41 5b                	pop    %r11\n"
            "  3e:	41 52                	push   %r10\n"
            "  40:	48 8b 38             	mov    (%rax),%rdi\n"
            "  43:	49 8b 33             	mov    (%r11),%rsi\n"
            "  46:	4d 89 66 18          	mov    %r12,0x18(%r14)\n"
            "  4a:	4d 89 7e 50          	mov    %r15,0x50(%r14)\n"
            "  4e:	48 8b 43 68          	mov    0x68(%rbx),%rax\n"
            "  52:	ff d0                	call   *%rax\n"
            "  54:	41 5a                	pop    %r10\n"
            "  56:	4d 8b 66 18          	mov    0x18(%r14),%r12\n"
            "  5a:	4d 8b 7e 50          	mov    0x50(%r14),%r15\n"
            "  5e:	49 89 02             	mov    %rax,(%r10)"
        >>,
    ?assertStream(x86_64, Dump, Stream).

call_primitive_few_regs_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    {State1, rax} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
    {State2, r11} = ?BACKEND:move_to_native_register(State1, {x_reg, 1}),
    {State3, r10} = ?BACKEND:move_to_native_register(State2, {x_reg, 2}),
    {State4, r9} = ?BACKEND:move_to_native_register(State3, {x_reg, 3}),
    {State5, r8} = ?BACKEND:move_to_native_register(State4, {x_reg, 4}),
    {State6, rcx} = ?BACKEND:move_to_native_register(State5, {x_reg, 5}),

    CreatedBin = rax,
    Offset = r11,
    SrcReg = r8,
    SizeValue = r9,
    FlagsValue = rcx,

    {State7, r8} = ?BACKEND:call_primitive(State6, ?PRIM_BITSTRING_INSERT_INTEGER, [
        CreatedBin, Offset, {free, SrcReg}, SizeValue, {free, FlagsValue}
    ]),
    Stream = ?BACKEND:stream(State7),
    Dump =
        <<
            "   0:	49 8b 46 58          	mov    0x58(%r14),%rax\n"
            "   4:	4d 8b 5e 60          	mov    0x60(%r14),%r11\n"
            "   8:	4d 8b 56 68          	mov    0x68(%r14),%r10\n"
            "   c:	4d 8b 4e 70          	mov    0x70(%r14),%r9\n"
            "  10:	4d 8b 46 78          	mov    0x78(%r14),%r8\n"
            "  14:	49 8b 8e 80 00 00 00 	mov    0x80(%r14),%rcx\n"
            "  1b:	41 51                	push   %r9\n"
            "  1d:	41 52                	push   %r10\n"
            "  1f:	41 53                	push   %r11\n"
            "  21:	50                   	push   %rax\n"
            "  22:	50                   	push   %rax\n"
            "  23:	48 89 c7             	mov    %rax,%rdi\n"
            "  26:	4c 89 de             	mov    %r11,%rsi\n"
            "  29:	4c 89 c2             	mov    %r8,%rdx\n"
            "  2c:	4c 87 c9             	xchg   %r9,%rcx\n"
            "  2f:	4d 89 c8             	mov    %r9,%r8\n"
            "  32:	4d 89 66 18          	mov    %r12,0x18(%r14)\n"
            "  36:	4d 89 7e 50          	mov    %r15,0x50(%r14)\n"
            "  3a:	48 8b 83 c8 01 00 00 	mov    0x1c8(%rbx),%rax\n"
            "  41:	ff d0                	call   *%rax\n"
            "  43:	41 5b                	pop    %r11\n"
            "  45:	49 89 c0             	mov    %rax,%r8\n"
            "  48:	58                   	pop    %rax\n"
            "  49:	41 5b                	pop    %r11\n"
            "  4b:	41 5a                	pop    %r10\n"
            "  4d:	41 59                	pop    %r9\n"
            "  4f:	4d 8b 66 18          	mov    0x18(%r14),%r12\n"
            "  53:	4d 8b 7e 50          	mov    0x50(%r14),%r15"
        >>,
    ?assertStream(x86_64, Dump, Stream).

%% Regression: the `{Reg, '&', Mask, '!=', Val}' condition (Reg is NOT `{free,_}',
%% so it must survive the test) needs a scratch register to hold a copy of Reg
%% while the AND/CMP destroys it. When every scratch register is already
%% allocated, the backend used to crash in first_avail/1 (function_clause on an
%% empty available mask). It must instead spill Reg via push/pop. This is hit in
%% practice by term_to_int on the bs_create_bin path while precompiling
%% sys_core_fold.beam for x86_64.
if_block_cond_and_neq_no_scratch_reg_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    {State1, rax} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
    {State2, r11} = ?BACKEND:move_to_native_register(State1, {x_reg, 1}),
    {State3, r10} = ?BACKEND:move_to_native_register(State2, {x_reg, 2}),
    {State4, r9} = ?BACKEND:move_to_native_register(State3, {x_reg, 3}),
    {State5, r8} = ?BACKEND:move_to_native_register(State4, {x_reg, 4}),
    {State6a, rcx} = ?BACKEND:move_to_native_register(State5, {x_reg, 5}),
    {State6b, rdx} = ?BACKEND:move_to_native_register(State6a, {x_reg, 6}),
    {State6c, rsi} = ?BACKEND:move_to_native_register(State6b, {x_reg, 7}),
    {State6, rdi} = ?BACKEND:move_to_native_register(State6c, {x_reg, 8}),
    %% Every allocatable scratch register is now in use.
    ?assertEqual([], ?BACKEND:available_regs(State6)),
    State7 = ?BACKEND:if_block(
        State6,
        {rax, '&', ?TERM_IMMED_TAG_MASK, '!=', ?TERM_INTEGER_TAG},
        fun(BSt0) ->
            ?BACKEND:add(BSt0, r11, 2)
        end
    ),
    Stream = ?BACKEND:stream(State7),
    Dump = <<
        "   0:	49 8b 46 58          	mov    0x58(%r14),%rax\n"
        "   4:	4d 8b 5e 60          	mov    0x60(%r14),%r11\n"
        "   8:	4d 8b 56 68          	mov    0x68(%r14),%r10\n"
        "   c:	4d 8b 4e 70          	mov    0x70(%r14),%r9\n"
        "  10:	4d 8b 46 78          	mov    0x78(%r14),%r8\n"
        "  14:	49 8b 8e 80 00 00 00 	mov    0x80(%r14),%rcx\n"
        "  1b:	49 8b 96 88 00 00 00 	mov    0x88(%r14),%rdx\n"
        "  22:	49 8b b6 90 00 00 00 	mov    0x90(%r14),%rsi\n"
        "  29:	49 8b be 98 00 00 00 	mov    0x98(%r14),%rdi\n"
        "  30:	50                   	push   %rax\n"
        "  31:	24 0f                	and    $0xf,%al\n"
        "  33:	80 f8 0f             	cmp    $0xf,%al\n"
        "  36:	58                   	pop    %rax\n"
        "  37:	0f 84 04 00 00 00    	je     0x41\n"
        "  3d:	49 83 c3 02          	add    $0x2,%r11"
    >>,
    ?assertStream(x86_64, Dump, Stream),
    %% Reg is restored by popq, so it stays allocated after the block.
    ?assertEqual([rcx, r8, r9, r10, r11, rax, rdx, rsi, rdi], ?BACKEND:used_regs(State7)).

call_ext_only_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    State1 = ?BACKEND:decrement_reductions_and_maybe_schedule_next(State0, 2#1),
    State2 = ?BACKEND:call_primitive_last(State1, ?PRIM_CALL_EXT, [ctx, jit_state, 2, 2, -1]),
    Stream = ?BACKEND:stream(State2),
    Dump =
        <<
            "   0:	41 ff 4d 10          	decl   0x10(%r13)\n"
            "   4:	75 1b                	jne    0x21\n"
            "   6:	48 8d 05 14 00 00 00 	lea    0x14(%rip),%rax        # 0x21\n"
            "   d:	49 89 45 08          	mov    %rax,0x8(%r13)\n"
            "  11:	bf 01 00 00 00       	mov    $0x1,%edi\n"
            "  16:	4d 89 66 18          	mov    %r12,0x18(%r14)\n"
            "  1a:	4d 89 7e 50          	mov    %r15,0x50(%r14)\n"
            "  1e:	ff 63 10             	jmp    *0x10(%rbx)\n"
            "  21:	48 8b 3d b0 ff ff ff 	mov    -0x50(%rip),%rdi        # 0xffffffffffffffd8\n"
            "  28:	be 02 00 00 00       	mov    $0x2,%esi\n"
            "  2d:	48 89 f2             	mov    %rsi,%rdx\n"
            "  30:	48 c7 c1 ff ff ff ff 	mov    $0xffffffffffffffff,%rcx\n"
            "  37:	4d 89 66 18          	mov    %r12,0x18(%r14)\n"
            "  3b:	4d 89 7e 50          	mov    %r15,0x50(%r14)\n"
            "  3f:	ff 63 20             	jmp    *0x20(%rbx)"
        >>,
    ?assertStream(x86_64, Dump, Stream).

call_ext_last_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    State1 = ?BACKEND:decrement_reductions_and_maybe_schedule_next(State0, 2#1),
    State2 = ?BACKEND:call_primitive_last(State1, ?PRIM_CALL_EXT, [ctx, jit_state, 2, 2, 10]),
    Stream = ?BACKEND:stream(State2),
    Dump =
        <<
            "   0:	41 ff 4d 10          	decl   0x10(%r13)\n"
            "   4:	75 1b                	jne    0x21\n"
            "   6:	48 8d 05 14 00 00 00 	lea    0x14(%rip),%rax        # 0x21\n"
            "   d:	49 89 45 08          	mov    %rax,0x8(%r13)\n"
            "  11:	bf 01 00 00 00       	mov    $0x1,%edi\n"
            "  16:	4d 89 66 18          	mov    %r12,0x18(%r14)\n"
            "  1a:	4d 89 7e 50          	mov    %r15,0x50(%r14)\n"
            "  1e:	ff 63 10             	jmp    *0x10(%rbx)\n"
            "  21:	48 8b 3d b0 ff ff ff 	mov    -0x50(%rip),%rdi        # 0xffffffffffffffd8\n"
            "  28:	be 02 00 00 00       	mov    $0x2,%esi\n"
            "  2d:	48 89 f2             	mov    %rsi,%rdx\n"
            "  30:	b9 0a 00 00 00       	mov    $0xa,%ecx\n"
            "  35:	4d 89 66 18          	mov    %r12,0x18(%r14)\n"
            "  39:	4d 89 7e 50          	mov    %r15,0x50(%r14)\n"
            "  3d:	ff 63 20             	jmp    *0x20(%rbx)"
        >>,
    ?assertStream(x86_64, Dump, Stream).

call_primitive_last_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    State1 = ?BACKEND:call_primitive_last(State0, 0, [ctx, jit_state, 42]),
    Stream = ?BACKEND:stream(State1),
    Dump =
        <<
            "   0:	bf 2a 00 00 00       	mov    $0x2a,%edi\n"
            "   5:	4d 89 66 18          	mov    %r12,0x18(%r14)\n"
            "   9:	4d 89 7e 50          	mov    %r15,0x50(%r14)\n"
            "   d:	ff 23                	jmp    *(%rbx)"
        >>,
    ?assertStream(x86_64, Dump, Stream).

unreachable_test_state() ->
    ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)).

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
        "   0:	b8 01 00 00 00       	mov    $0x1,%eax\n"
        "   5:	4d 8b 5e 58          	mov    0x58(%r14),%r11\n"
        "   9:	48 85 c0             	test   %rax,%rax\n"
        "   c:	75 0a                	jne    0x18\n"
        "   e:	4d 89 66 18          	mov    %r12,0x18(%r14)\n"
        "  12:	4d 89 7e 50          	mov    %r15,0x50(%r14)\n"
        "  16:	ff 23                	jmp    *(%rbx)"
    >>,
    ?assertStream(x86_64, Dump, Stream).

move_imported_bif_to_native_register_test() ->
    State0 = ?BACKEND:set_constants_counts(
        ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
        ?CONSTANTS_COUNTS
    ),
    {State1, rax} = ?BACKEND:move_imported_bif_to_native_register(State0, 3),
    Stream = ?BACKEND:stream(State1),
    Dump =
        <<
            "   0:	48 8b 05 31 40 ff ff 	mov    -0xbfcf(%rip),%rax        # 0xffffffffffff4038"
        >>,
    ?assertStream(x86_64, Dump, Stream).

jump_to_label_cond_testb_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    {State1, Reg} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
    State2 = ?BACKEND:jump_to_label_cond(State1, {{free, Reg}, '&', 16#3, '!=', 0}, 42),
    ?BACKEND:assert_all_native_free(State2),
    Stream = ?BACKEND:stream(State2),
    Dump = <<
        "   0:	49 8b 46 58          	mov    0x58(%r14),%rax\n"
        "   4:	a8 03                	test   $0x3,%al\n"
        "   6:	0f 85 fc ff ff ff    	jne    0x8"
    >>,
    ?assertStream(x86_64, Dump, Stream).

jump_to_label_cond_andb_cmpb_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    {State1, Reg} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
    State2 = ?BACKEND:jump_to_label_cond(
        State1, {{free, Reg}, '&', ?TERM_BOXED_TAG_MASK, '!=', ?TERM_BOXED_MAP}, 42
    ),
    ?BACKEND:assert_all_native_free(State2),
    Stream = ?BACKEND:stream(State2),
    Dump = <<
        "   0:	49 8b 46 58          	mov    0x58(%r14),%rax\n"
        "   4:	24 3f                	and    $0x3f,%al\n"
        "   6:	80 f8 2c             	cmp    $0x2c,%al\n"
        "   9:	0f 85 fc ff ff ff    	jne    0xb"
    >>,
    ?assertStream(x86_64, Dump, Stream).

%% One bit of the primary tag tells a list, or a boxed term, from any other term. The
%% register is not changed: it is still known to be x0.
jump_to_label_cond_pointer_tag_test_() ->
    [
        ?_test(begin
            State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
            {State1, rax} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
            State2 = ?BACKEND:jump_to_label_cond(
                State1, {Operand, '&', ?TERM_PRIMARY_MASK, '!=', Tag}, 42
            ),
            {State3, rax} = ?BACKEND:move_to_native_register(State2, {x_reg, 0}),
            State4 = ?BACKEND:if_block(
                State3, {Operand, '&', ?TERM_PRIMARY_MASK, '!=', Tag}, fun(BSt0) ->
                    ?BACKEND:add(BSt0, r11, 2)
                end
            ),
            {State5, rax} = ?BACKEND:move_to_native_register(State4, {x_reg, 0}),
            ?assertStream(x86_64, Dump, ?BACKEND:stream(State5))
        end)
     || Operand <- [rax, {free, rax}],
        {Tag, Dump} <- [
            {?TERM_PRIMARY_BOXED, <<
                "   0:	49 8b 46 58          	mov    0x58(%r14),%rax\n"
                "   4:	a8 01                	test   $0x1,%al\n"
                "   6:	0f 85 fc ff ff ff    	jne    0x8\n"
                "   c:	a8 01                	test   $0x1,%al\n"
                "   e:	0f 84 04 00 00 00    	je     0x18\n"
                "  14:	49 83 c3 02          	add    $0x2,%r11"
            >>},
            {?TERM_PRIMARY_LIST, <<
                "   0:	49 8b 46 58          	mov    0x58(%r14),%rax\n"
                "   4:	a8 02                	test   $0x2,%al\n"
                "   6:	0f 85 fc ff ff ff    	jne    0x8\n"
                "   c:	a8 02                	test   $0x2,%al\n"
                "   e:	0f 84 04 00 00 00    	je     0x18\n"
                "  14:	49 83 c3 02          	add    $0x2,%r11"
            >>}
        ]
    ].

%% A VM register that no native register is known to have is tested in memory: this
%% takes no register.
condition_in_memory_test_() ->
    [
        ?_test(begin
            State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
            ?assert(?BACKEND:can_test_in_memory(Value)),
            State1 = lists:foldl(
                fun(Cond, AccSt) -> ?BACKEND:jump_to_label_cond(AccSt, Cond, 42) end,
                State0,
                [
                    {Value, '&', ?TERM_PRIMARY_MASK, '!=', ?TERM_PRIMARY_LIST},
                    {Value, '!=', ?TERM_NIL},
                    {Value, '==', 16#FFFF}
                ]
            ),
            State2 = ?BACKEND:if_block(
                State1,
                {'and', [
                    {Value, '!=', ?TERM_NIL},
                    {Value, '&', ?TERM_PRIMARY_MASK, '!=', ?TERM_PRIMARY_LIST}
                ]},
                fun(BSt0) -> ?BACKEND:add(BSt0, r11, 2) end
            ),
            ?BACKEND:assert_all_native_free(State2),
            ?assertStream(x86_64, Dump, ?BACKEND:stream(State2))
        end)
     || {Value, Dump} <- [
            {{x_reg, 0}, <<
                "   0:	41 f6 46 58 02       	testb  $0x2,0x58(%r14)\n"
                "   5:	0f 85 fc ff ff ff    	jne    0x7\n"
                "   b:	49 83 7e 58 3b       	cmpq   $0x3b,0x58(%r14)\n"
                "  10:	0f 85 fc ff ff ff    	jne    0x12\n"
                "  16:	49 81 7e 58 ff ff 00 00	cmpq   $0xffff,0x58(%r14)\n"
                "  1e:	0f 84 fc ff ff ff    	je     0x20\n"
                "  24:	49 83 7e 58 3b       	cmpq   $0x3b,0x58(%r14)\n"
                "  29:	74 0f                	je     0x3a\n"
                "  2b:	41 f6 46 58 02       	testb  $0x2,0x58(%r14)\n"
                "  30:	0f 84 04 00 00 00    	je     0x3a\n"
                "  36:	49 83 c3 02          	add    $0x2,%r11"
            >>},
            {{x_reg, 15}, <<
                "   0:	41 f6 86 d0 00 00 00 02	testb  $0x2,0xd0(%r14)\n"
                "   8:	0f 85 fc ff ff ff    	jne    0xa\n"
                "   e:	49 83 be d0 00 00 00 3b	cmpq   $0x3b,0xd0(%r14)\n"
                "  16:	0f 85 fc ff ff ff    	jne    0x18\n"
                "  1c:	49 81 be d0 00 00 00 ff ff 00 00	cmpq   $0xffff,0xd0(%r14)\n"
                "  27:	0f 84 fc ff ff ff    	je     0x29\n"
                "  2d:	49 83 be d0 00 00 00 3b	cmpq   $0x3b,0xd0(%r14)\n"
                "  35:	74 12                	je     0x49\n"
                "  37:	41 f6 86 d0 00 00 00 02	testb  $0x2,0xd0(%r14)\n"
                "  3f:	0f 84 04 00 00 00    	je     0x49\n"
                "  45:	49 83 c3 02          	add    $0x2,%r11"
            >>},
            {{y_reg, 0}, <<
                "   0:	41 f6 07 02          	testb  $0x2,(%r15)\n"
                "   4:	0f 85 fc ff ff ff    	jne    0x6\n"
                "   a:	49 83 3f 3b          	cmpq   $0x3b,(%r15)\n"
                "   e:	0f 85 fc ff ff ff    	jne    0x10\n"
                "  14:	49 81 3f ff ff 00 00 	cmpq   $0xffff,(%r15)\n"
                "  1b:	0f 84 fc ff ff ff    	je     0x1d\n"
                "  21:	49 83 3f 3b          	cmpq   $0x3b,(%r15)\n"
                "  25:	74 0e                	je     0x35\n"
                "  27:	41 f6 07 02          	testb  $0x2,(%r15)\n"
                "  2b:	0f 84 04 00 00 00    	je     0x35\n"
                "  31:	49 83 c3 02          	add    $0x2,%r11"
            >>},
            {{y_reg, 16}, <<
                "   0:	41 f6 87 80 00 00 00 02	testb  $0x2,0x80(%r15)\n"
                "   8:	0f 85 fc ff ff ff    	jne    0xa\n"
                "   e:	49 83 bf 80 00 00 00 3b	cmpq   $0x3b,0x80(%r15)\n"
                "  16:	0f 85 fc ff ff ff    	jne    0x18\n"
                "  1c:	49 81 bf 80 00 00 00 ff ff 00 00	cmpq   $0xffff,0x80(%r15)\n"
                "  27:	0f 84 fc ff ff ff    	je     0x29\n"
                "  2d:	49 83 bf 80 00 00 00 3b	cmpq   $0x3b,0x80(%r15)\n"
                "  35:	74 12                	je     0x49\n"
                "  37:	41 f6 87 80 00 00 00 02	testb  $0x2,0x80(%r15)\n"
                "  3f:	0f 84 04 00 00 00    	je     0x49\n"
                "  45:	49 83 c3 02          	add    $0x2,%r11"
            >>}
        ]
    ].

%% Registers from x16 on are not at a known place, and the others are.
can_test_in_memory_test() ->
    ?assertNot(?BACKEND:can_test_in_memory({ptr, rax})),
    ?assertNot(?BACKEND:can_test_in_memory(rax)),
    ?assertNot(?BACKEND:can_test_in_memory(?TERM_NIL)).

%% A native register that is known to have the value is tested instead, and still has
%% it after that. It can be available: a constant that has to be in a register goes to
%% another one.
condition_in_known_register_test_() ->
    [
        ?_test(begin
            State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
            {State1, rax} = ?BACKEND:move_to_native_register(State0, Value),
            State2 = ?BACKEND:free_native_registers(State1, [rax]),
            State3 = lists:foldl(
                fun(Cond, AccSt) -> ?BACKEND:jump_to_label_cond(AccSt, Cond, 42) end,
                State2,
                [
                    {Value, '&', ?TERM_PRIMARY_MASK, '!=', ?TERM_PRIMARY_LIST},
                    {Value, '!=', ?TERM_NIL},
                    {Value, '==', 16#123456789F}
                ]
            ),
            ?BACKEND:assert_all_native_free(State3),
            {State4, rax} = ?BACKEND:move_to_native_register(State3, Value),
            ?assertStream(
                x86_64, <<Load/binary, "\n", Dump/binary>>, ?BACKEND:stream(State4)
            )
        end)
     || Dump <- [
            <<
                "   4:	a8 02                	test   $0x2,%al\n"
                "   6:	0f 85 fc ff ff ff    	jne    0x8\n"
                "   c:	48 83 f8 3b          	cmp    $0x3b,%rax\n"
                "  10:	0f 85 fc ff ff ff    	jne    0x12\n"
                "  16:	49 bb 9f 78 56 34 12 00 00 00	movabs $0x123456789f,%r11\n"
                "  20:	4c 39 d8             	cmp    %r11,%rax\n"
                "  23:	0f 84 fc ff ff ff    	je     0x25"
            >>
        ],
        {Value, Load} <- [
            {{x_reg, 0}, <<"   0:	49 8b 46 58          	mov    0x58(%r14),%rax">>},
            {{y_reg, 1}, <<"   0:	49 8b 47 08          	mov    0x8(%r15),%rax">>}
        ]
    ].

%% The same constant, compared with a place in memory
condition_in_memory_large_constant_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    State1 = ?BACKEND:jump_to_label_cond(State0, {{x_reg, 0}, '!=', 16#123456789F}, 42),
    State2 = ?BACKEND:if_block(State1, {{y_reg, 0}, '==', 16#123456789F}, fun(BSt0) ->
        ?BACKEND:add(BSt0, r11, 2)
    end),
    ?BACKEND:assert_all_native_free(State2),
    Dump = <<
        "   0:	48 b8 9f 78 56 34 12 00 00 00	movabs $0x123456789f,%rax\n"
        "   a:	49 3b 46 58          	cmp    0x58(%r14),%rax\n"
        "   e:	0f 85 fc ff ff ff    	jne    0x10\n"
        "  14:	48 b8 9f 78 56 34 12 00 00 00	movabs $0x123456789f,%rax\n"
        "  1e:	49 3b 07             	cmp    (%r15),%rax\n"
        "  21:	75 04                	jne    0x27\n"
        "  23:	49 83 c3 02          	add    $0x2,%r11"
    >>,
    ?assertStream(x86_64, Dump, ?BACKEND:stream(State2)).

%% The write of a register that is tested in memory is not removed when the register is
%% written again.
condition_in_memory_keeps_store_test_() ->
    [
        {Name,
            ?_test(begin
                State0 = ?BACKEND:new(
                    ?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)
                ),
                State1 = ?BACKEND:set_live_masks(State0, {#{42 => 0}, #{}}),
                State2 = ?BACKEND:move_to_vm_register(State1, 16#1F, {x_reg, 1}),
                State3 = Test(State2),
                State4 = ?BACKEND:move_to_vm_register(State3, 16#2F, {x_reg, 1}),
                <<Store:8/binary, _/binary>> = ?BACKEND:stream(State4),
                ?assertEqual(Kept, Store =:= jit_x86_64_asm:movq(16#1F, {16#60, r14}))
            end)}
     || {Name, Kept, Test} <- [
            {"tested", true, fun(St) ->
                ?BACKEND:jump_to_label_cond(St, {{x_reg, 1}, '!=', ?TERM_NIL}, 42)
            end},
            {"tag tested", true, fun(St) ->
                ?BACKEND:if_block(
                    St,
                    {{x_reg, 1}, '&', ?TERM_PRIMARY_MASK, '!=', ?TERM_PRIMARY_LIST},
                    fun(BSt) -> BSt end
                )
            end},
            {"other register tested", false, fun(St) ->
                ?BACKEND:jump_to_label_cond(St, {{x_reg, 2}, '!=', ?TERM_NIL}, 42)
            end}
        ]
    ].

jump_to_label_cond_backward_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    State1 = ?BACKEND:jump_table(State0, 8),
    State2 = ?BACKEND:add_label(State1, 7),
    {State3, Reg} = ?BACKEND:move_to_native_register(State2, {x_reg, 0}),
    State4 = ?BACKEND:jump_to_label_cond(State3, {{free, Reg}, '&', 16#3, '!=', 0}, 7),
    ?BACKEND:assert_all_native_free(State4),
    Stream = ?BACKEND:stream(State4),
    %% Jump table = 9 slots of 5 bytes (labels 0..8) = 45 = 0x2d; label 7
    %% lands at 0x2d, the test/jne follow.
    <<_:16#2d/binary, Code/binary>> = Stream,
    Dump = <<
        "   0:	49 8b 46 58          	mov    0x58(%r14),%rax\n"
        "   4:	a8 03                	test   $0x3,%al\n"
        "   6:	75 f8                	jne    0x0"
    >>,
    ?assertStream(x86_64, Dump, Code).

%% Every condition that if_block/3 has can jump to a label: the code is the same, with
%% the opposite jump at the end.
jump_to_label_cond_all_conditions_test_() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    {State1, rax} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
    {State2, r11} = ?BACKEND:move_to_native_register(State1, {x_reg, 1}),
    Large = 16#123456789F,
    [
        {
            lists:flatten(io_lib:format("~w", [Cond])),
            ?_test(begin
                IfBlock = ?BACKEND:if_block(State2, Cond, fun(BSt0) -> BSt0 end),
                Jump = ?BACKEND:jump_to_label_cond(State2, Cond, 42),
                ?assertEqual(?BACKEND:used_regs(IfBlock), ?BACKEND:used_regs(Jump)),
                JumpCode = ?BACKEND:stream(Jump),
                Size = byte_size(JumpCode) - 6,
                <<Test:Size/binary, 16#0F, 8:4, CC:4, -4:32/signed-little>> = JumpCode,
                <<Test:Size/binary, Skip/binary>> = ?BACKEND:stream(IfBlock),
                Opposite = CC bxor 1,
                ?assert(
                    Skip =:= <<7:4, Opposite:4, 0>> orelse
                        Skip =:= <<16#0F, 8:4, Opposite:4, 0:32>>
                )
            end)
        }
     || Reg <- [rax, {free, rax}],
        Cond <- [
            overflow_set,
            mul_overflow_set,
            {Reg, '<', 0},
            {Reg, '<', 5},
            {Reg, '<', Large},
            {Reg, '<', r11},
            {5, '<', Reg},
            {Large, '<', Reg},
            {'(unsigned)', Reg, '<', r11},
            {Reg, '(uint)>', 5},
            {Reg, '(uint)>', Large},
            {Reg, '==', 0},
            {Reg, '==', 5},
            {Reg, '==', Large},
            {Reg, '==', r11},
            {'(int)', Reg, '==', 0},
            {'(int)', Reg, '==', 5},
            {'(bool)', Reg, '==', false},
            {Reg, '!=', 0},
            {Reg, '!=', 5},
            {Reg, '!=', Large},
            {Reg, '!=', r11},
            {'(wide)', {Reg, '!=', r11}},
            {'(int)', Reg, '!=', 0},
            {'(int)', Reg, '!=', 5},
            {'(bool)', Reg, '!=', false},
            {Reg, '&', 16#7, '!=', 0},
            {Reg, '&', ?TERM_PRIMARY_MASK, '!=', ?TERM_PRIMARY_LIST},
            {Reg, '&', ?TERM_IMMED_TAG_MASK, '!=', ?TERM_INTEGER_TAG},
            {Reg, '&', ?TERM_BOXED_TAG_MASK, '!=', ?TERM_BOXED_MAP},
            {{x_reg, 2}, '==', 5},
            {{x_reg, 2}, '!=', Large},
            {{y_reg, 2}, '&', ?TERM_PRIMARY_MASK, '!=', ?TERM_PRIMARY_BOXED}
        ]
    ].

%% With several conditions, the last one jumps to the label and the others over it. The
%% register that the last one frees is free on both paths.
jump_to_label_cond_and_test_() ->
    Conds = [
        {rax, '!=', ?TERM_NIL},
        {rax, '!=', 16#4B},
        {{free, rax}, '&', ?TERM_PRIMARY_MASK, '!=', ?TERM_PRIMARY_LIST}
    ],
    Load = fun(State0) ->
        {State1, rax} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
        State1
    end,
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    [
        ?_test(begin
            State1 = ?BACKEND:jump_to_label_cond(Load(State0), {'and', Conds}, 42),
            ?BACKEND:assert_all_native_free(State1),
            %% rax still has x0
            State2 = Load(State1),
            Dump = <<
                "   0:	49 8b 46 58          	mov    0x58(%r14),%rax\n"
                "   4:	48 83 f8 3b          	cmp    $0x3b,%rax\n"
                "   8:	74 0e                	je     0x18\n"
                "   a:	48 83 f8 4b          	cmp    $0x4b,%rax\n"
                "   e:	74 08                	je     0x18\n"
                "  10:	a8 02                	test   $0x2,%al\n"
                "  12:	0f 85 fc ff ff ff    	jne    0x14"
            >>,
            ?assertStream(x86_64, Dump, ?BACKEND:stream(State2))
        end),
        ?_test(begin
            State1 = Load(?BACKEND:add_label(?BACKEND:jump_table(State0, 8), 7)),
            State2 = ?BACKEND:jump_to_label_cond(State1, {'and', Conds}, 7),
            %% As in jump_to_label_cond_backward_test/0
            <<_:16#2d/binary, Code/binary>> = ?BACKEND:stream(State2),
            Dump = <<
                "   0:	49 8b 46 58          	mov    0x58(%r14),%rax\n"
                "   4:	48 83 f8 3b          	cmp    $0x3b,%rax\n"
                "   8:	74 0a                	je     0x14\n"
                "   a:	48 83 f8 4b          	cmp    $0x4b,%rax\n"
                "   e:	74 04                	je     0x14\n"
                "  10:	a8 02                	test   $0x2,%al\n"
                "  12:	75 ec                	jne    0x0"
            >>,
            ?assertStream(x86_64, Dump, Code)
        end)
    ].

%% A constant that the second condition loads is not in its register if the first one
%% has jumped.
and_conditions_loaded_constant_test_() ->
    Large = 16#123456789F,
    Conds = {'and', [{rax, '!=', ?TERM_NIL}, {rax, '!=', Large}, {rax, '!=', 16#4B}]},
    [
        ?_test(begin
            State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
            {State1, rax} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
            State2 = Test(State1),
            Size = byte_size(?BACKEND:stream(State2)),
            {State3, r11} = ?BACKEND:move_to_native_register(State2, Large),
            <<_:Size/binary, Code/binary>> = ?BACKEND:stream(State3),
            Dump = <<"   0:	49 bb 9f 78 56 34 12 00 00 00	movabs $0x123456789f,%r11">>,
            ?assertStream(x86_64, Dump, Code)
        end)
     || Test <- [
            fun(State) -> ?BACKEND:if_block(State, Conds, fun(BSt0) -> BSt0 end) end,
            fun(State) -> ?BACKEND:jump_to_label_cond(State, Conds, 42) end
        ]
    ].

%% The code of a comparison, and of what it calls
compare_terms(State0, Comparison) ->
    State1 = ?BACKEND:jump_to_label_if_terms(State0, Comparison, 42),
    ?BACKEND:assert_all_native_free(State1),
    State1.

compare_terms(Comparison) ->
    compare_terms(
        ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)), Comparison
    ).

called_code(State0) ->
    {[{Ref, BodyFun}], State1} = ?BACKEND:take_deferred_stubs(State0),
    State2 = ?BACKEND:add_label(State1, Ref),
    Offset = ?BACKEND:offset(State2),
    <<_:Offset/binary, Code/binary>> = ?BACKEND:stream(BodyFun(State2)),
    Code.

%% Two small integers are compared here, and all other terms by the code that is called,
%% that gives its result in the flags: there is one jump
compare_terms_test_() ->
    [
        {
            Name,
            ?_test(?assertStream(x86_64, Dump, ?BACKEND:stream(compare_terms(Comparison))))
        }
     || {Name, Comparison, Dump} <- [
            {"two x registers", {{x_reg, 0}, '<', {x_reg, 1}}, <<
                "   0:	49 8b 7e 58          	mov    0x58(%r14),%rdi\n"
                "   4:	89 f9                	mov    %edi,%ecx\n"
                "   6:	41 23 4e 60          	and    0x60(%r14),%ecx\n"
                "   a:	ff c1                	inc    %ecx\n"
                "   c:	f6 c1 0f             	test   $0xf,%cl\n"
                "   f:	74 0b                	je     0x1c\n"
                "  11:	49 8b 76 60          	mov    0x60(%r14),%rsi\n"
                "  15:	e8 fc ff ff ff       	call   0x16\n"
                "  1a:	eb 04                	jmp    0x20\n"
                "  1c:	49 3b 7e 60          	cmp    0x60(%r14),%rdi\n"
                "  20:	0f 8c fc ff ff ff    	jl     0x22"
            >>},
            {"two y registers", {{y_reg, 0}, '>=', {y_reg, 20}}, <<
                "   0:	49 8b 3f             	mov    (%r15),%rdi\n"
                "   3:	89 f9                	mov    %edi,%ecx\n"
                "   5:	41 23 8f a0 00 00 00 	and    0xa0(%r15),%ecx\n"
                "   c:	ff c1                	inc    %ecx\n"
                "   e:	f6 c1 0f             	test   $0xf,%cl\n"
                "  11:	74 0e                	je     0x21\n"
                "  13:	49 8b b7 a0 00 00 00 	mov    0xa0(%r15),%rsi\n"
                "  1a:	e8 fc ff ff ff       	call   0x1b\n"
                "  1f:	eb 07                	jmp    0x28\n"
                "  21:	49 3b bf a0 00 00 00 	cmp    0xa0(%r15),%rdi\n"
                "  28:	0f 8d fc ff ff ff    	jge    0x2a"
            >>},
            {"an integer", {{x_reg, 0}, '<', 16#5F}, <<
                "   0:	49 8b 7e 58          	mov    0x58(%r14),%rdi\n"
                "   4:	48 8d 4f 01          	lea    0x1(%rdi),%rcx\n"
                "   8:	f6 c1 0f             	test   $0xf,%cl\n"
                "   b:	74 0c                	je     0x19\n"
                "   d:	be 5f 00 00 00       	mov    $0x5f,%esi\n"
                "  12:	e8 fc ff ff ff       	call   0x13\n"
                "  17:	eb 04                	jmp    0x1d\n"
                "  19:	48 83 ff 5f          	cmp    $0x5f,%rdi\n"
                "  1d:	0f 8c fc ff ff ff    	jl     0x1f"
            >>},
            {"an integer first", {16#5F, '<', {x_reg, 0}}, <<
                "   0:	49 8b 7e 58          	mov    0x58(%r14),%rdi\n"
                "   4:	48 8d 4f 01          	lea    0x1(%rdi),%rcx\n"
                "   8:	f6 c1 0f             	test   $0xf,%cl\n"
                "   b:	74 0c                	je     0x19\n"
                "   d:	be 5f 00 00 00       	mov    $0x5f,%esi\n"
                "  12:	e8 fc ff ff ff       	call   0x13\n"
                "  17:	eb 04                	jmp    0x1d\n"
                "  19:	48 83 ff 5f          	cmp    $0x5f,%rdi\n"
                "  1d:	0f 8f fc ff ff ff    	jg     0x1f"
            >>},
            {"a large integer", {{x_reg, 0}, '>=', 16#123456789ABF}, <<
                "   0:	49 8b 7e 58          	mov    0x58(%r14),%rdi\n"
                "   4:	48 8d 4f 01          	lea    0x1(%rdi),%rcx\n"
                "   8:	f6 c1 0f             	test   $0xf,%cl\n"
                "   b:	74 11                	je     0x1e\n"
                "   d:	48 be bf 9a 78 56 34 12 00 00 	movabs $0x123456789abf,%rsi\n"
                "  17:	e8 fc ff ff ff       	call   0x18\n"
                "  1c:	eb 0d                	jmp    0x2b\n"
                "  1e:	48 b9 bf 9a 78 56 34 12 00 00 	movabs $0x123456789abf,%rcx\n"
                "  28:	48 39 cf             	cmp    %rcx,%rdi\n"
                "  2b:	0f 8d fc ff ff ff    	jge    0x2d"
            >>},
            {"not an integer", {{y_reg, 1}, '==', ?TERM_NIL}, <<
                "   0:	49 8b 7f 08          	mov    0x8(%r15),%rdi\n"
                "   4:	be 3b 00 00 00       	mov    $0x3b,%esi\n"
                "   9:	e8 fc ff ff ff       	call   0xa\n"
                "   e:	0f 84 fc ff ff ff    	je     0x10"
            >>},
            {"two integers", {16#5F, '!=', 16#6F}, <<
                "   0:	bf 5f 00 00 00       	mov    $0x5f,%edi\n"
                "   5:	48 8d 4f 01          	lea    0x1(%rdi),%rcx\n"
                "   9:	f6 c1 0f             	test   $0xf,%cl\n"
                "   c:	74 0c                	je     0x1a\n"
                "   e:	be 6f 00 00 00       	mov    $0x6f,%esi\n"
                "  13:	e8 fc ff ff ff       	call   0x14\n"
                "  18:	eb 04                	jmp    0x1e\n"
                "  1a:	48 83 ff 6f          	cmp    $0x6f,%rdi\n"
                "  1e:	0f 85 fc ff ff ff    	jne    0x20"
            >>}
        ]
    ].

%% The operands are exchanged, with the opposite order, when this saves a move
compare_terms_in_registers_test_() ->
    New = fun() -> ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)) end,
    Cache = fun(State0, Value) ->
        {State1, Reg} = ?BACKEND:move_to_native_register(State0, Value),
        ?BACKEND:free_native_registers(State1, [Reg])
    end,
    [
        {
            Name,
            ?_test(begin
                State = Before(New()),
                Size = byte_size(?BACKEND:stream(State)),
                <<_:Size/binary, Code/binary>> = ?BACKEND:stream(compare_terms(State, Comparison)),
                ?assertStream(x86_64, Dump, Code)
            end)
        }
     || {Name, Before, Comparison, Dump} <- [
            {"first in rax", fun(State) -> Cache(State, {x_reg, 0}) end,
                {{x_reg, 0}, '<', {x_reg, 1}}, <<
                    "   0:	89 c1                	mov    %eax,%ecx\n"
                    "   2:	41 23 4e 60          	and    0x60(%r14),%ecx\n"
                    "   6:	ff c1                	inc    %ecx\n"
                    "   8:	f6 c1 0f             	test   $0xf,%cl\n"
                    "   b:	74 0e                	je     0x1b\n"
                    "   d:	48 89 c7             	mov    %rax,%rdi\n"
                    "  10:	49 8b 76 60          	mov    0x60(%r14),%rsi\n"
                    "  14:	e8 fc ff ff ff       	call   0x15\n"
                    "  19:	eb 04                	jmp    0x1f\n"
                    "  1b:	49 3b 46 60          	cmp    0x60(%r14),%rax\n"
                    "  1f:	0f 8c fc ff ff ff    	jl     0x21"
                >>},
            {"second in rax", fun(State) -> Cache(State, {x_reg, 1}) end,
                {{x_reg, 0}, '<', {x_reg, 1}}, <<
                    "   0:	89 c1                	mov    %eax,%ecx\n"
                    "   2:	41 23 4e 58          	and    0x58(%r14),%ecx\n"
                    "   6:	ff c1                	inc    %ecx\n"
                    "   8:	f6 c1 0f             	test   $0xf,%cl\n"
                    "   b:	74 0e                	je     0x1b\n"
                    "   d:	48 89 c7             	mov    %rax,%rdi\n"
                    "  10:	49 8b 76 58          	mov    0x58(%r14),%rsi\n"
                    "  14:	e8 fc ff ff ff       	call   0x15\n"
                    "  19:	eb 04                	jmp    0x1f\n"
                    "  1b:	49 3b 46 58          	cmp    0x58(%r14),%rax\n"
                    "  1f:	0f 8f fc ff ff ff    	jg     0x21"
                >>},
            {"second in rax, for >=", fun(State) -> Cache(State, {y_reg, 1}) end,
                {{y_reg, 0}, '>=', {y_reg, 1}}, <<
                    "   0:	89 c1                	mov    %eax,%ecx\n"
                    "   2:	41 23 0f             	and    (%r15),%ecx\n"
                    "   5:	ff c1                	inc    %ecx\n"
                    "   7:	f6 c1 0f             	test   $0xf,%cl\n"
                    "   a:	74 0d                	je     0x19\n"
                    "   c:	48 89 c7             	mov    %rax,%rdi\n"
                    "   f:	49 8b 37             	mov    (%r15),%rsi\n"
                    "  12:	e8 fc ff ff ff       	call   0x13\n"
                    "  17:	eb 03                	jmp    0x1c\n"
                    "  19:	49 3b 07             	cmp    (%r15),%rax\n"
                    "  1c:	0f 8e fc ff ff ff    	jle    0x1e"
                >>},
            {"the same again",
                fun(State) -> compare_terms(State, {{x_reg, 0}, '<', {x_reg, 1}}) end,
                {{x_reg, 0}, '<', {x_reg, 1}}, <<
                    "   0:	89 f9                	mov    %edi,%ecx\n"
                    "   2:	41 23 4e 60          	and    0x60(%r14),%ecx\n"
                    "   6:	ff c1                	inc    %ecx\n"
                    "   8:	f6 c1 0f             	test   $0xf,%cl\n"
                    "   b:	74 0b                	je     0x18\n"
                    "   d:	49 8b 76 60          	mov    0x60(%r14),%rsi\n"
                    "  11:	e8 fc ff ff ff       	call   0x12\n"
                    "  16:	eb 04                	jmp    0x1c\n"
                    "  18:	49 3b 7e 60          	cmp    0x60(%r14),%rdi\n"
                    "  1c:	0f 8c fc ff ff ff    	jl     0x1e"
                >>},
            {"the opposite after it",
                fun(State) -> compare_terms(State, {{x_reg, 0}, '<', {x_reg, 1}}) end,
                {{x_reg, 1}, '<', {x_reg, 0}}, <<
                    "   0:	89 f9                	mov    %edi,%ecx\n"
                    "   2:	41 23 4e 60          	and    0x60(%r14),%ecx\n"
                    "   6:	ff c1                	inc    %ecx\n"
                    "   8:	f6 c1 0f             	test   $0xf,%cl\n"
                    "   b:	74 0b                	je     0x18\n"
                    "   d:	49 8b 76 60          	mov    0x60(%r14),%rsi\n"
                    "  11:	e8 fc ff ff ff       	call   0x12\n"
                    "  16:	eb 04                	jmp    0x1c\n"
                    "  18:	49 3b 7e 60          	cmp    0x60(%r14),%rdi\n"
                    "  1c:	0f 8f fc ff ff ff    	jg     0x1e"
                >>},
            {"extended registers",
                fun(State0) ->
                    {State1, rax} = ?BACKEND:move_to_native_register(State0, 16),
                    {State2, r11} = ?BACKEND:move_to_native_register(State1, 17),
                    State2
                end,
                {{ptr, rax}, '==', {ptr, r11}}, <<
                    "   0:	48 8b 00             	mov    (%rax),%rax\n"
                    "   3:	4d 8b 1b             	mov    (%r11),%r11\n"
                    "   6:	89 c1                	mov    %eax,%ecx\n"
                    "   8:	44 21 d9             	and    %r11d,%ecx\n"
                    "   b:	ff c1                	inc    %ecx\n"
                    "   d:	f6 c1 0f             	test   $0xf,%cl\n"
                    "  10:	74 0d                	je     0x1f\n"
                    "  12:	48 89 c7             	mov    %rax,%rdi\n"
                    "  15:	4c 89 de             	mov    %r11,%rsi\n"
                    "  18:	e8 fc ff ff ff       	call   0x19\n"
                    "  1d:	eb 03                	jmp    0x22\n"
                    "  1f:	4c 39 d8             	cmp    %r11,%rax\n"
                    "  22:	0f 84 fc ff ff ff    	je     0x24"
                >>}
        ]
    ].

%% Exactly equal terms are the same word, or terms of the same kind that are not immediate:
%% only these are compared by the code that is called. Nothing is called if one of them is
%% known to be immediate
compare_terms_exactly_test_() ->
    [
        {
            Name,
            ?_test(?assertStream(x86_64, Dump, ?BACKEND:stream(compare_terms(Comparison))))
        }
     || {Name, Comparison, Dump} <- [
            {"two x registers", {{x_reg, 0}, '=:=', {x_reg, 1}}, <<
                "   0:	49 8b 7e 58          	mov    0x58(%r14),%rdi\n"
                "   4:	49 3b 7e 60          	cmp    0x60(%r14),%rdi\n"
                "   8:	74 14                	je     0x1e\n"
                "   a:	89 f9                	mov    %edi,%ecx\n"
                "   c:	41 0b 4e 60          	or     0x60(%r14),%ecx\n"
                "  10:	f6 c1 03             	test   $0x3,%cl\n"
                "  13:	7a 09                	jp     0x1e\n"
                "  15:	49 8b 76 60          	mov    0x60(%r14),%rsi\n"
                "  19:	e8 fc ff ff ff       	call   0x1a\n"
                "  1e:	0f 84 fc ff ff ff    	je     0x20"
            >>},
            {"two y registers", {{y_reg, 0}, '=/=', {y_reg, 20}}, <<
                "   0:	49 8b 3f             	mov    (%r15),%rdi\n"
                "   3:	49 3b bf a0 00 00 00 	cmp    0xa0(%r15),%rdi\n"
                "   a:	74 1a                	je     0x26\n"
                "   c:	89 f9                	mov    %edi,%ecx\n"
                "   e:	41 0b 8f a0 00 00 00 	or     0xa0(%r15),%ecx\n"
                "  15:	f6 c1 03             	test   $0x3,%cl\n"
                "  18:	7a 0c                	jp     0x26\n"
                "  1a:	49 8b b7 a0 00 00 00 	mov    0xa0(%r15),%rsi\n"
                "  21:	e8 fc ff ff ff       	call   0x22\n"
                "  26:	0f 85 fc ff ff ff    	jne    0x28"
            >>},
            {"an integer", {{x_reg, 0}, '=:=', 16#5F}, <<
                "   0:	49 83 7e 58 5f       	cmpq   $0x5f,0x58(%r14)\n"
                "   5:	0f 84 fc ff ff ff    	je     0x7"
            >>},
            {"an integer first", {?TERM_NIL, '=/=', {y_reg, 1}}, <<
                "   0:	49 83 7f 08 3b       	cmpq   $0x3b,0x8(%r15)\n"
                "   5:	0f 85 fc ff ff ff    	jne    0x7"
            >>}
        ]
    ].

%% Terms that are known to be small integers, or to be equal only if they are the same
%% word. The second operand is in memory if it is not in a register already
compare_words_test_() ->
    Compare = fun(State0, Comparison) ->
        State1 = ?BACKEND:jump_to_label_if_words(State0, Comparison, 42),
        ?BACKEND:assert_all_native_free(State1),
        State1
    end,
    Load = fun(State0, Value) ->
        {State1, Reg} = ?BACKEND:move_to_native_register(State0, Value),
        ?BACKEND:free_native_registers(State1, [Reg])
    end,
    None = fun(State) -> State end,
    [
        {
            Name,
            ?_test(begin
                State0 = ?BACKEND:new(
                    ?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)
                ),
                State1 = Before(State0),
                Size = byte_size(?BACKEND:stream(State1)),
                <<_:Size/binary, Code/binary>> = ?BACKEND:stream(Compare(State1, Comparison)),
                ?assertStream(x86_64, Dump, Code)
            end)
        }
     || {Name, Before, Comparison, Dump} <- [
            {"x and y", None, {{x_reg, 0}, '<', {y_reg, 1}}, <<
                "   0:	49 8b 46 58          	mov    0x58(%r14),%rax\n"
                "   4:	49 3b 47 08          	cmp    0x8(%r15),%rax\n"
                "   8:	0f 8c fc ff ff ff    	jl     0xa"
            >>},
            {"x and y, >=", None, {{x_reg, 0}, '>=', {y_reg, 1}}, <<
                "   0:	49 8b 46 58          	mov    0x58(%r14),%rax\n"
                "   4:	49 3b 47 08          	cmp    0x8(%r15),%rax\n"
                "   8:	0f 8d fc ff ff ff    	jge    0xa"
            >>},
            {"second in rax", fun(State) -> Load(State, {y_reg, 1}) end,
                {{x_reg, 0}, '<', {y_reg, 1}}, <<
                    "   0:	49 3b 46 58          	cmp    0x58(%r14),%rax\n"
                    "   4:	0f 8f fc ff ff ff    	jg     0x6"
                >>},
            {"second in rax, >=", fun(State) -> Load(State, {y_reg, 1}) end,
                {{x_reg, 0}, '>=', {y_reg, 1}}, <<
                    "   0:	49 3b 46 58          	cmp    0x58(%r14),%rax\n"
                    "   4:	0f 8e fc ff ff ff    	jle    0x6"
                >>},
            {"both in registers",
                fun(State0) ->
                    {State1, rax} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
                    {State2, r11} = ?BACKEND:move_to_native_register(State1, {y_reg, 1}),
                    ?BACKEND:free_native_registers(State2, [rax, r11])
                end,
                {{x_reg, 0}, '==', {y_reg, 1}}, <<
                    "   0:	4c 39 d8             	cmp    %r11,%rax\n"
                    "   3:	0f 84 fc ff ff ff    	je     0x5"
                >>},
            {"native registers",
                fun(State0) ->
                    {State1, rax} = ?BACKEND:move_to_native_register(State0, 16),
                    {State2, r11} = ?BACKEND:move_to_native_register(State1, 17),
                    State2
                end,
                {{ptr, rax}, '<', r11}, <<
                    "   0:	48 8b 00             	mov    (%rax),%rax\n"
                    "   3:	4c 39 d8             	cmp    %r11,%rax\n"
                    "   6:	0f 8c fc ff ff ff    	jl     0x8"
                >>},
            {"an integer first", None, {16#5F, '<', {x_reg, 0}}, <<
                "   0:	49 83 7e 58 5f       	cmpq   $0x5f,0x58(%r14)\n"
                "   5:	0f 8f fc ff ff ff    	jg     0x7"
            >>},
            {"a large integer", None, {{x_reg, 0}, '!=', 16#123456789ABF}, <<
                "   0:	49 8b 46 58          	mov    0x58(%r14),%rax\n"
                "   4:	49 bb bf 9a 78 56 34 12 00 00 	movabs $0x123456789abf,%r11\n"
                "   e:	4c 39 d8             	cmp    %r11,%rax\n"
                "  11:	0f 85 fc ff ff ff    	jne    0x13"
            >>}
        ]
    ].

%% Nothing can fail: a store that is written again is removed, unless it is compared
compare_words_stores_test_() ->
    [
        ?_test(begin
            State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
            State1 = ?BACKEND:set_live_masks(State0, {#{42 => 0}, #{}}),
            State2 = ?BACKEND:move_to_vm_register(State1, 16#1F, {x_reg, 2}),
            State3 = ?BACKEND:jump_to_label_if_words(State2, {{x_reg, 0}, '==', {x_reg, X}}, 42),
            State4 = ?BACKEND:move_to_vm_register(State3, 16#2F, {x_reg, 2}),
            <<Store:8/binary, _/binary>> = ?BACKEND:stream(State4),
            ?assertEqual(Kept, Store =:= jit_x86_64_asm:movq(16#1F, {16#68, r14}))
        end)
     || {X, Kept} <- [{1, false}, {2, true}]
    ].

%% Only the registers that the call changes are forgotten, and x0 stays in rdi, where the
%% comparison has loaded it
compare_terms_keeps_registers_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    State1 = lists:foldl(
        fun(Reg, AccState0) ->
            {AccState1, _} = ?BACKEND:move_to_native_register(AccState0, {y_reg, Reg}),
            AccState1
        end,
        State0,
        lists:seq(0, 8)
    ),
    State2 = ?BACKEND:free_native_registers(State1, [rax, r11, r10, r9, r8, rcx, rdx, rsi, rdi]),
    State3 = compare_terms(State2, {{x_reg, 0}, '<', {x_reg, 1}}),
    Find = fun(Value) ->
        {_, Reg} = ?BACKEND:move_to_native_register(State3, Value),
        Size = byte_size(?BACKEND:stream(State3)),
        {State4, Reg} = ?BACKEND:move_to_native_register(State3, Value),
        {Reg, byte_size(?BACKEND:stream(State4)) - Size}
    end,
    ?assertEqual({rax, 0}, Find({y_reg, 0})),
    ?assertEqual({r11, 0}, Find({y_reg, 1})),
    ?assertEqual({r10, 0}, Find({y_reg, 2})),
    ?assertEqual({r9, 0}, Find({y_reg, 3})),
    ?assertEqual({rdi, 0}, Find({x_reg, 0})),
    [?assertMatch({_, Size} when Size > 0, Find({y_reg, Y})) || Y <- [4, 5, 6, 7, 8]],
    ?assertMatch({_, Size} when Size > 0, Find({x_reg, 1})).

%% The code that comparisons call. What sets the flags of the result is just before ret,
%% or before pops, which do not change them: cmp for the same word, two empty tuples, two
%% integers and the result of term_compare(), test or or for atoms. After a failure of
%% term_compare(), this goes to the primitive that handles errors with the address to
%% return to, that is in the code of the comparison.
term_order_stub_test() ->
    Code = called_code(compare_terms({{x_reg, 0}, '<', {x_reg, 1}})),
    ?assertEqual(Code, called_code(compare_terms({{y_reg, 0}, '>=', 16#5F}))),
    ?assertStream(
        x86_64,
        <<
            "   0:	48 39 f7             	cmp    %rsi,%rdi\n"
            "   3:	74 3d                	je     0x42\n"
            "   5:	89 f9                	mov    %edi,%ecx\n"
            "   7:	09 f1                	or     %esi,%ecx\n"
            "   9:	f6 c1 01             	test   $0x1,%cl\n"
            "   c:	75 4e                	jne    0x5c\n"
            "   e:	48 8b 4f fe          	mov    -0x2(%rdi),%rcx\n"
            "  12:	f6 c1 3f             	test   $0x3f,%cl\n"
            "  15:	0f 85 ab 00 00 00    	jne    0xc6\n"
            "  1b:	48 3b 4e fe          	cmp    -0x2(%rsi),%rcx\n"
            "  1f:	0f 85 a1 00 00 00    	jne    0xc6\n"
            "  25:	48 c1 e9 03          	shr    $0x3,%rcx\n"
            "  29:	74 18                	je     0x43\n"
            "  2b:	31 d2                	xor    %edx,%edx\n"
            "  2d:	48 83 c2 08          	add    $0x8,%rdx\n"
            "  31:	4c 8b 44 17 fe       	mov    -0x2(%rdi,%rdx,1),%r8\n"
            "  36:	4c 3b 44 16 fe       	cmp    -0x2(%rsi,%rdx,1),%r8\n"
            "  3b:	75 0a                	jne    0x47\n"
            "  3d:	48 39 ca             	cmp    %rcx,%rdx\n"
            "  40:	75 eb                	jne    0x2d\n"
            "  42:	c3                   	ret\n"
            "  43:	48 39 c9             	cmp    %rcx,%rcx\n"
            "  46:	c3                   	ret\n"
            "  47:	48 8b 4c 16 fe       	mov    -0x2(%rsi,%rdx,1),%rcx\n"
            "  4c:	44 89 c2             	mov    %r8d,%edx\n"
            "  4f:	21 ca                	and    %ecx,%edx\n"
            "  51:	ff c2                	inc    %edx\n"
            "  53:	f6 c2 0f             	test   $0xf,%dl\n"
            "  56:	75 0a                	jne    0x62\n"
            "  58:	49 39 c8             	cmp    %rcx,%r8\n"
            "  5b:	c3                   	ret\n"
            "  5c:	49 89 f8             	mov    %rdi,%r8\n"
            "  5f:	48 89 f1             	mov    %rsi,%rcx\n"
            "  62:	49 8d 50 f5          	lea    -0xb(%r8),%rdx\n"
            "  66:	f6 c2 3f             	test   $0x3f,%dl\n"
            "  69:	75 3f                	jne    0xaa\n"
            "  6b:	48 8d 51 f5          	lea    -0xb(%rcx),%rdx\n"
            "  6f:	f6 c2 3f             	test   $0x3f,%dl\n"
            "  72:	75 2b                	jne    0x9f\n"
            "  74:	49 c1 e8 06          	shr    $0x6,%r8\n"
            "  78:	48 c1 e9 06          	shr    $0x6,%rcx\n"
            "  7c:	49 8b 16             	mov    (%r14),%rdx\n"
            "  7f:	48 8b 52 08          	mov    0x8(%rdx),%rdx\n"
            "  83:	48 8b 52 20          	mov    0x20(%rdx),%rdx\n"
            "  87:	4e 8b 04 c2          	mov    (%rdx,%r8,8),%r8\n"
            "  8b:	48 8b 0c ca          	mov    (%rdx,%rcx,8),%rcx\n"
            "  8f:	4d 8b 40 10          	mov    0x10(%r8),%r8\n"
            "  93:	4c 3b 41 10          	cmp    0x10(%rcx),%r8\n"
            "  97:	74 2d                	je     0xc6\n"
            "  99:	72 26                	jb     0xc1\n"
            "  9b:	4d 85 f6             	test   %r14,%r14\n"
            "  9e:	c3                   	ret\n"
            "  9f:	48 8d 51 01          	lea    0x1(%rcx),%rdx\n"
            "  a3:	f6 c2 0f             	test   $0xf,%dl\n"
            "  a6:	74 f3                	je     0x9b\n"
            "  a8:	eb 1c                	jmp    0xc6\n"
            "  aa:	49 8d 50 01          	lea    0x1(%r8),%rdx\n"
            "  ae:	f6 c2 0f             	test   $0xf,%dl\n"
            "  b1:	75 13                	jne    0xc6\n"
            "  b3:	48 8d 51 01          	lea    0x1(%rcx),%rdx\n"
            "  b7:	f6 c2 03             	test   $0x3,%dl\n"
            "  ba:	75 0a                	jne    0xc6\n"
            "  bc:	f6 c2 0f             	test   $0xf,%dl\n"
            "  bf:	74 05                	je     0xc6\n"
            "  c1:	48 83 ca ff          	or     $0xffffffffffffffff,%rdx\n"
            "  c5:	c3                   	ret\n"
            "  c6:	50                   	push   %rax\n"
            "  c7:	57                   	push   %rdi\n"
            "  c8:	56                   	push   %rsi\n"
            "  c9:	41 51                	push   %r9\n"
            "  cb:	41 52                	push   %r10\n"
            "  cd:	41 53                	push   %r11\n"
            "  cf:	31 d2                	xor    %edx,%edx\n"
            "  d1:	ff 53 58             	call   *0x58(%rbx)\n"
            "  d4:	85 c0                	test   %eax,%eax\n"
            "  d6:	74 11                	je     0xe9\n"
            "  d8:	48 83 f0 03          	xor    $0x3,%rax\n"
            "  dc:	83 f8 02             	cmp    $0x2,%eax\n"
            "  df:	41 5b                	pop    %r11\n"
            "  e1:	41 5a                	pop    %r10\n"
            "  e3:	41 59                	pop    %r9\n"
            "  e5:	5e                   	pop    %rsi\n"
            "  e6:	5f                   	pop    %rdi\n"
            "  e7:	58                   	pop    %rax\n"
            "  e8:	c3                   	ret\n"
            "  e9:	41 5b                	pop    %r11\n"
            "  eb:	41 5a                	pop    %r10\n"
            "  ed:	41 59                	pop    %r9\n"
            "  ef:	5e                   	pop    %rsi\n"
            "  f0:	5f                   	pop    %rdi\n"
            "  f1:	58                   	pop    %rax\n"
            "  f2:	5f                   	pop    %rdi\n"
            "  f3:	4d 89 66 18          	mov    %r12,0x18(%r14)\n"
            "  f7:	4d 89 7e 50          	mov    %r15,0x50(%r14)\n"
            "  fb:	ff 63 30             	jmp    *0x30(%rbx)"
        >>,
        Code
    ).

%% Two immediate terms that are not the same word are not equal, whatever they are
term_equality_stub_test() ->
    Code = called_code(compare_terms({{x_reg, 0}, '==', {x_reg, 1}})),
    ?assertEqual(Code, called_code(compare_terms({{y_reg, 0}, '!=', 16#5F}))),
    ?assertStream(
        x86_64,
        <<
            "   0:	48 39 f7             	cmp    %rsi,%rdi\n"
            "   3:	74 35                	je     0x3a\n"
            "   5:	89 f9                	mov    %edi,%ecx\n"
            "   7:	09 f1                	or     %esi,%ecx\n"
            "   9:	f6 c1 01             	test   $0x1,%cl\n"
            "   c:	75 3d                	jne    0x4b\n"
            "   e:	48 8b 4f fe          	mov    -0x2(%rdi),%rcx\n"
            "  12:	f6 c1 3f             	test   $0x3f,%cl\n"
            "  15:	75 44                	jne    0x5b\n"
            "  17:	48 3b 4e fe          	cmp    -0x2(%rsi),%rcx\n"
            "  1b:	75 3e                	jne    0x5b\n"
            "  1d:	48 c1 e9 03          	shr    $0x3,%rcx\n"
            "  21:	74 18                	je     0x3b\n"
            "  23:	31 d2                	xor    %edx,%edx\n"
            "  25:	48 83 c2 08          	add    $0x8,%rdx\n"
            "  29:	4c 8b 44 17 fe       	mov    -0x2(%rdi,%rdx,1),%r8\n"
            "  2e:	4c 3b 44 16 fe       	cmp    -0x2(%rsi,%rdx,1),%r8\n"
            "  33:	75 0a                	jne    0x3f\n"
            "  35:	48 39 ca             	cmp    %rcx,%rdx\n"
            "  38:	75 eb                	jne    0x25\n"
            "  3a:	c3                   	ret\n"
            "  3b:	48 39 c9             	cmp    %rcx,%rcx\n"
            "  3e:	c3                   	ret\n"
            "  3f:	48 8b 4c 16 fe       	mov    -0x2(%rsi,%rdx,1),%rcx\n"
            "  44:	44 89 c2             	mov    %r8d,%edx\n"
            "  47:	21 ca                	and    %ecx,%edx\n"
            "  49:	eb 04                	jmp    0x4f\n"
            "  4b:	89 fa                	mov    %edi,%edx\n"
            "  4d:	21 f2                	and    %esi,%edx\n"
            "  4f:	ff c2                	inc    %edx\n"
            "  51:	f6 c2 03             	test   $0x3,%dl\n"
            "  54:	75 05                	jne    0x5b\n"
            "  56:	48 83 ca ff          	or     $0xffffffffffffffff,%rdx\n"
            "  5a:	c3                   	ret\n"
            "  5b:	50                   	push   %rax\n"
            "  5c:	57                   	push   %rdi\n"
            "  5d:	56                   	push   %rsi\n"
            "  5e:	41 51                	push   %r9\n"
            "  60:	41 52                	push   %r10\n"
            "  62:	41 53                	push   %r11\n"
            "  64:	ba 02 00 00 00       	mov    $0x2,%edx\n"
            "  69:	ff 53 58             	call   *0x58(%rbx)\n"
            "  6c:	85 c0                	test   %eax,%eax\n"
            "  6e:	74 11                	je     0x81\n"
            "  70:	48 83 f0 03          	xor    $0x3,%rax\n"
            "  74:	83 f8 02             	cmp    $0x2,%eax\n"
            "  77:	41 5b                	pop    %r11\n"
            "  79:	41 5a                	pop    %r10\n"
            "  7b:	41 59                	pop    %r9\n"
            "  7d:	5e                   	pop    %rsi\n"
            "  7e:	5f                   	pop    %rdi\n"
            "  7f:	58                   	pop    %rax\n"
            "  80:	c3                   	ret\n"
            "  81:	41 5b                	pop    %r11\n"
            "  83:	41 5a                	pop    %r10\n"
            "  85:	41 59                	pop    %r9\n"
            "  87:	5e                   	pop    %rsi\n"
            "  88:	5f                   	pop    %rdi\n"
            "  89:	58                   	pop    %rax\n"
            "  8a:	5f                   	pop    %rdi\n"
            "  8b:	4d 89 66 18          	mov    %r12,0x18(%r14)\n"
            "  8f:	4d 89 7e 50          	mov    %r15,0x50(%r14)\n"
            "  93:	ff 63 30             	jmp    *0x30(%rbx)"
        >>,
        Code
    ).

%% This is called for two lists or two boxed terms that are not the same word
term_exact_equality_stub_test() ->
    Code = called_code(compare_terms({{x_reg, 0}, '=:=', {x_reg, 1}})),
    ?assertEqual(Code, called_code(compare_terms({{y_reg, 0}, '=/=', {x_reg, 1}}))),
    ?assertStream(
        x86_64,
        <<
            "   0:	40 f6 c7 01          	test   $0x1,%dil\n"
            "   4:	75 41                	jne    0x47\n"
            "   6:	48 8b 4f fe          	mov    -0x2(%rdi),%rcx\n"
            "   a:	f6 c1 3f             	test   $0x3f,%cl\n"
            "   d:	75 38                	jne    0x47\n"
            "   f:	48 3b 4e fe          	cmp    -0x2(%rsi),%rcx\n"
            "  13:	75 1d                	jne    0x32\n"
            "  15:	48 c1 e9 03          	shr    $0x3,%rcx\n"
            "  19:	74 18                	je     0x33\n"
            "  1b:	31 d2                	xor    %edx,%edx\n"
            "  1d:	48 83 c2 08          	add    $0x8,%rdx\n"
            "  21:	4c 8b 44 17 fe       	mov    -0x2(%rdi,%rdx,1),%r8\n"
            "  26:	4c 3b 44 16 fe       	cmp    -0x2(%rsi,%rdx,1),%r8\n"
            "  2b:	75 0a                	jne    0x37\n"
            "  2d:	48 39 ca             	cmp    %rcx,%rdx\n"
            "  30:	75 eb                	jne    0x1d\n"
            "  32:	c3                   	ret\n"
            "  33:	48 39 c9             	cmp    %rcx,%rcx\n"
            "  36:	c3                   	ret\n"
            "  37:	48 8b 4c 16 fe       	mov    -0x2(%rsi,%rdx,1),%rcx\n"
            "  3c:	44 89 c2             	mov    %r8d,%edx\n"
            "  3f:	09 ca                	or     %ecx,%edx\n"
            "  41:	f6 c2 03             	test   $0x3,%dl\n"
            "  44:	7b 01                	jnp    0x47\n"
            "  46:	c3                   	ret\n"
            "  47:	50                   	push   %rax\n"
            "  48:	57                   	push   %rdi\n"
            "  49:	56                   	push   %rsi\n"
            "  4a:	41 51                	push   %r9\n"
            "  4c:	41 52                	push   %r10\n"
            "  4e:	41 53                	push   %r11\n"
            "  50:	ba 03 00 00 00       	mov    $0x3,%edx\n"
            "  55:	ff 53 58             	call   *0x58(%rbx)\n"
            "  58:	85 c0                	test   %eax,%eax\n"
            "  5a:	74 11                	je     0x6d\n"
            "  5c:	48 83 f0 03          	xor    $0x3,%rax\n"
            "  60:	83 f8 02             	cmp    $0x2,%eax\n"
            "  63:	41 5b                	pop    %r11\n"
            "  65:	41 5a                	pop    %r10\n"
            "  67:	41 59                	pop    %r9\n"
            "  69:	5e                   	pop    %rsi\n"
            "  6a:	5f                   	pop    %rdi\n"
            "  6b:	58                   	pop    %rax\n"
            "  6c:	c3                   	ret\n"
            "  6d:	41 5b                	pop    %r11\n"
            "  6f:	41 5a                	pop    %r10\n"
            "  71:	41 59                	pop    %r9\n"
            "  73:	5e                   	pop    %rsi\n"
            "  74:	5f                   	pop    %rdi\n"
            "  75:	58                   	pop    %rax\n"
            "  76:	5f                   	pop    %rdi\n"
            "  77:	4d 89 66 18          	mov    %r12,0x18(%r14)\n"
            "  7b:	4d 89 7e 50          	mov    %r15,0x50(%r14)\n"
            "  7f:	ff 63 30             	jmp    *0x30(%rbx)"
        >>,
        Code
    ).

%% Every ret is just after an instruction that sets all flags of the result, or after one
%% and instructions that change no flag
term_comparison_exits_test_() ->
    Ret = jit_x86_64_asm:retq(),
    Pops = <<<<(jit_x86_64_asm:popq(Reg))/binary>> || Reg <- [r11, r10, r9, rsi, rdi, rax]>>,
    LastElement = jit_x86_64_asm:cmpq(rcx, rdx),
    EmptyTuples = jit_x86_64_asm:cmpq(rcx, rcx),
    Integers = jit_x86_64_asm:cmpq(rcx, r8),
    Less = jit_x86_64_asm:orq(-1, rdx),
    Greater = jit_x86_64_asm:testq(r14, r14),
    OtherKind = jit_x86_64_asm:testb(?TERM_PRIMARY_MASK, rdx),
    FromC = <<(jit_x86_64_asm:cmpl(2, rax))/binary, Pops/binary>>,
    [
        ?_test(begin
            Code = called_code(compare_terms({{x_reg, 0}, Op, {x_reg, 1}})),
            Exits = [
                begin
                    <<Before:Offset/binary, _/binary>> = Code,
                    [
                        Name
                     || {Name, End} <- [
                            %% jne, 2 bytes, is between the two for the last element
                            {last_element, {LastElement, 2}},
                            {empty_tuples, {EmptyTuples, 0}},
                            {integers, {Integers, 0}},
                            {less, {Less, 0}},
                            {greater, {Greater, 0}},
                            %% jnp, 2 bytes
                            {other_kind, {OtherKind, 2}},
                            {from_c, {FromC, 0}}
                        ],
                        ends_with(Before, End)
                    ]
                end
             || {Offset, 1} <- binary:matches(Code, Ret)
            ],
            ?assertEqual(Expected, Exits)
        end)
     || {Op, Expected} <- [
            {'<', [[last_element], [empty_tuples], [integers], [greater], [less], [from_c]]},
            {'==', [[last_element], [empty_tuples], [less], [from_c]]},
            {'=:=', [[last_element], [empty_tuples], [other_kind], [from_c]]}
        ]
    ].

ends_with(Code, {End, Skipped}) ->
    Start = byte_size(Code) - byte_size(End) - Skipped,
    Start >= 0 andalso binary:part(Code, Start, byte_size(End)) =:= End.

%% An error of a comparison is raised as call_primitive_last/3 does for other opcodes
term_comparison_failure_test() ->
    Code = called_code(compare_terms({{x_reg, 0}, '<', {x_reg, 1}})),
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    {State1, rax} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
    Size = byte_size(?BACKEND:stream(State1)),
    State2 = ?BACKEND:call_primitive_last(State1, ?PRIM_HANDLE_ERROR, [ctx, jit_state, {free, rax}]),
    <<_:Size/binary, Move:3/binary, Raise/binary>> = ?BACKEND:stream(State2),
    ?assertStream(x86_64, <<"   0:	48 89 c7             	mov    %rax,%rdi">>, Move),
    PopSite = <<16#5F>>,
    Expected = <<PopSite/binary, Raise/binary>>,
    ?assertEqual(Expected, binary:part(Code, byte_size(Code), -byte_size(Expected))).

%% The comparison can raise an error: what was stored to x registers before it stays, even
%% if it is overwritten just after it
compare_terms_keeps_stores_test_() ->
    [
        ?_test(begin
            State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
            State1 = ?BACKEND:set_live_masks(State0, {#{42 => 0}, #{}}),
            State2 = ?BACKEND:move_to_vm_register(State1, 16#1F, {x_reg, 2}),
            State3 = Between(State2),
            State4 = ?BACKEND:move_to_vm_register(State3, 16#2F, {x_reg, 2}),
            <<Store:8/binary, _/binary>> = ?BACKEND:stream(State4),
            ?assertEqual(Kept, Store =:= jit_x86_64_asm:movq(16#1F, {16#68, r14}))
        end)
     || {Kept, Between} <- [
            {false, fun(State) -> State end},
            {true, fun(State) -> compare_terms(State, {{x_reg, 0}, '<', {x_reg, 1}}) end}
        ]
    ].

jump_to_label_if_block_preserves_cache_test() ->
    State0 = terminal_if_preserves_cached_x_reg0(unreachable_test_state(), fun(BSt0) ->
        ?BACKEND:jump_to_label(BSt0, 42)
    end),
    Stream = ?BACKEND:stream(State0),
    Dump = <<
        "   0:	b8 01 00 00 00       	mov    $0x1,%eax\n"
        "   5:	4d 8b 5e 58          	mov    0x58(%r14),%r11\n"
        "   9:	48 85 c0             	test   %rax,%rax\n"
        "   c:	75 05                	jne    0x13\n"
        "   e:	e9 fc ff ff ff       	jmp    0xf"
    >>,
    ?assertStream(x86_64, Dump, Stream).

jump_to_offset_if_block_preserves_cache_test() ->
    State0 = terminal_if_preserves_cached_x_reg0(unreachable_test_state(), fun(BSt0) ->
        ?BACKEND:jump_to_offset(BSt0, 16#100)
    end),
    Stream = ?BACKEND:stream(State0),
    Dump = <<
        "   0:	b8 01 00 00 00       	mov    $0x1,%eax\n"
        "   5:	4d 8b 5e 58          	mov    0x58(%r14),%r11\n"
        "   9:	48 85 c0             	test   %rax,%rax\n"
        "   c:	75 05                	jne    0x13\n"
        "   e:	e9 ed 00 00 00       	jmp    0x100"
    >>,
    ?assertStream(x86_64, Dump, Stream).

return_to_caller_if_block_preserves_cache_test() ->
    State0 = terminal_if_preserves_cached_x_reg0(unreachable_test_state(), fun(BSt0) ->
        ?BACKEND:return_to_caller(BSt0)
    end),
    Dump = <<
        "   0:	b8 01 00 00 00       	mov    $0x1,%eax\n"
        "   5:	4d 8b 5e 58          	mov    0x58(%r14),%r11\n"
        "   9:	48 85 c0             	test   %rax,%rax\n"
        "   c:	75 12                	jne    0x20\n"
        "   e:	49 8b 86 e0 00 00 00 	mov    0xe0(%r14),%rax\n"
        "  15:	48 85 c0             	test   %rax,%rax\n"
        "  18:	0f 8c fc ff ff ff    	jl     0x1a\n"
        "  1e:	ff e0                	jmp    *%rax"
    >>,
    ?assertStream(x86_64, Dump, ?BACKEND:stream(State0)).

move_array_element_x_reg_invalidates_vm_loc_cache_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    {State1, rax} = ?BACKEND:move_to_native_register(State0, {x_reg, 5}),
    {State2, r11} = ?BACKEND:move_to_native_register(State1, {x_reg, 0}),
    State3 = ?BACKEND:move_array_element(State2, r11, 0, {x_reg, 5}),
    {State4, _Reg} = ?BACKEND:move_to_native_register(State3, {x_reg, 5}),
    Stream = ?BACKEND:stream(State4),
    Dump = <<
        "   0:	49 8b 86 80 00 00 00 	mov    0x80(%r14),%rax\n"
        "   7:	4d 8b 5e 58          	mov    0x58(%r14),%r11\n"
        "   b:	4d 8b 13             	mov    (%r11),%r10\n"
        "   e:	4d 89 96 80 00 00 00 	mov    %r10,0x80(%r14)"
    >>,
    ?assertStream(x86_64, Dump, Stream).

%% The hp/e reload must sit past the untagged early-out: an untagged result is
%% another Context and this one may already have been freed by the primitive.
call_primitive_direct_reloads_after_early_out_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    State1 = ?BACKEND:call_primitive_direct(State0, ?PRIM_RETURN_DIRECT, [ctx, jit_state]),
    Stream = ?BACKEND:stream(State1),
    Dump =
        <<
            "   0:	50                   	push   %rax\n"
            "   1:	4d 89 66 18          	mov    %r12,0x18(%r14)\n"
            "   5:	4d 89 7e 50          	mov    %r15,0x50(%r14)\n"
            "   9:	48 8b 83 18 03 00 00 	mov    0x318(%rbx),%rax\n"
            "  10:	ff d0                	call   *%rax\n"
            "  12:	41 5b                	pop    %r11\n"
            "  14:	a8 01                	test   $0x1,%al\n"
            "  16:	74 0c                	je     0x24\n"
            "  18:	4d 8b 66 18          	mov    0x18(%r14),%r12\n"
            "  1c:	4d 8b 7e 50          	mov    0x50(%r14),%r15\n"
            "  20:	41 ff 65 08          	jmp    *0x8(%r13)\n"
            "  24:	c3                   	ret"
        >>,
    ?assertStream(x86_64, Dump, Stream).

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
                    ?assertEqual(rax, ResultReg),
                    State2 = ?BACKEND:return_if_not_equal_to_ctx(State1, {free, ResultReg}),
                    Stream = ?BACKEND:stream(State2),
                    Dump =
                        <<
                            "   0:	50                   	push   %rax\n"
                            "   1:	48 8b 3d d0 ff ff ff 	mov    -0x30(%rip),%rdi        # 0xffffffffffffffd8\n"
                            "   8:	4d 89 66 18          	mov    %r12,0x18(%r14)\n"
                            "   c:	4d 89 7e 50          	mov    %r15,0x50(%r14)\n"
                            "  10:	48 8b 83 a8 00 00 00 	mov    0xa8(%rbx),%rax\n"
                            "  17:	ff d0                	call   *%rax\n"
                            "  19:	41 5b                	pop    %r11\n"
                            "  1b:	4c 39 f0             	cmp    %r14,%rax\n"
                            "  1e:	74 01                	je     0x21\n"
                            "  20:	c3                   	ret\n"
                            "  21:	4d 8b 66 18          	mov    0x18(%r14),%r12\n"
                            "  25:	4d 8b 7e 50          	mov    0x50(%r14),%r15"
                        >>,
                    ?assertStream(x86_64, Dump, Stream)
                end),
                ?_test(begin
                    {State1, ResultReg} = ?BACKEND:call_primitive(
                        State0, ?PRIM_PROCESS_SIGNAL_MESSAGES, [
                            ctx, jit_state
                        ]
                    ),
                    ?assertEqual(rax, ResultReg),
                    {State2, OtherReg} = ?BACKEND:copy_to_native_register(State1, ResultReg),
                    ?assertEqual(r11, OtherReg),
                    State3 = ?BACKEND:return_if_not_equal_to_ctx(State2, {free, OtherReg}),
                    Stream = ?BACKEND:stream(State3),
                    Dump =
                        <<
                            "   0:	50                   	push   %rax\n"
                            "   1:	48 8b 3d d0 ff ff ff 	mov    -0x30(%rip),%rdi        # 0xffffffffffffffd8\n"
                            "   8:	4d 89 66 18          	mov    %r12,0x18(%r14)\n"
                            "   c:	4d 89 7e 50          	mov    %r15,0x50(%r14)\n"
                            "  10:	48 8b 83 a8 00 00 00 	mov    0xa8(%rbx),%rax\n"
                            "  17:	ff d0                	call   *%rax\n"
                            "  19:	41 5b                	pop    %r11\n"
                            "  1b:	49 89 c3             	mov    %rax,%r11\n"
                            "  1e:	4d 39 f3             	cmp    %r14,%r11\n"
                            "  21:	74 04                	je     0x27\n"
                            "  23:	4c 89 d8             	mov    %r11,%rax\n"
                            "  26:	c3                   	ret\n"
                            "  27:	4d 8b 66 18          	mov    0x18(%r14),%r12\n"
                            "  2b:	4d 8b 7e 50          	mov    0x50(%r14),%r15"
                        >>,
                    ?assertStream(x86_64, Dump, Stream)
                end)
            ]
        end}.

move_to_cp_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    State1 = ?BACKEND:move_to_cp(State0, {y_reg, 0}),
    Stream = ?BACKEND:stream(State1),
    Dump =
        <<
            "   0:	49 8b 07             	mov    (%r15),%rax\n"
            "   3:	49 89 86 e0 00 00 00 	mov    %rax,0xe0(%r14)"
        >>,
    ?assertStream(x86_64, Dump, Stream).

increment_sp_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    State1 = ?BACKEND:increment_sp(State0, 7),
    Stream = ?BACKEND:stream(State1),
    Dump =
        <<
            "   0:	49 83 c7 38          	add    $0x38,%r15"
        >>,
    ?assertStream(x86_64, Dump, Stream).

heap_bump_alloc_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    {State1, rax} = ?BACKEND:heap_bump_alloc(State0, 2),
    Stream = ?BACKEND:stream(State1),
    Dump =
        <<
            "   0:	4c 89 e0             	mov    %r12,%rax\n"
            "   3:	49 83 c4 10          	add    $0x10,%r12"
        >>,
    ?assertStream(x86_64, Dump, Stream).

%% test_heap 2 1: ctx->heap_slack_limit is compared with what is free besides
%% the 2 words, and the call of the primitive is after the function. The code
%% after the branch is the handler of the final OP_INT_CALL_END.
test_heap_test() ->
    Code = jit_tests_common:compile_opcodes(?BACKEND, ?TEST_HEAP_OPCODES),
    Dump =
        <<
            "   0:\t49 8d 47 f0          \tlea    -0x10(%r15),%rax\n"
            "   4:\t4c 29 e0             \tsub    %r12,%rax\n"
            "   7:\t49 3b 86 a0 01 00 00 \tcmp    0x1a0(%r14),%rax\n"
            "   e:\t0f 83 30 00 00 00    \tjae    0x44\n"
            "  14:\t4d 89 66 18          \tmov    %r12,0x18(%r14)\n"
            "  18:\t4d 89 7e 50          \tmov    %r15,0x50(%r14)\n"
            "  1c:\tff 63 50             \tjmp    *0x50(%rbx)\n"
            "  1f:\t50                   \tpush   %rax\n"
            "  20:\t4d 89 66 18          \tmov    %r12,0x18(%r14)\n"
            "  24:\t4d 89 7e 50          \tmov    %r15,0x50(%r14)\n"
            "  28:\t48 8b 83 18 03 00 00 \tmov    0x318(%rbx),%rax\n"
            "  2f:\tff d0                \tcall   *%rax\n"
            "  31:\t41 5b                \tpop    %r11\n"
            "  33:\ta8 01                \ttest   $0x1,%al\n"
            "  35:\t74 0c                \tje     0x43\n"
            "  37:\t4d 8b 66 18          \tmov    0x18(%r14),%r12\n"
            "  3b:\t4d 8b 7e 50          \tmov    0x50(%r14),%r15\n"
            "  3f:\t41 ff 65 08          \tjmp    *0x8(%r13)\n"
            "  43:\tc3                   \tret\n"
            "  44:\t50                   \tpush   %rax\n"
            "  45:\tbf 02 00 00 00       \tmov    $0x2,%edi\n"
            "  4a:\tbe 01 00 00 00       \tmov    $0x1,%esi\n"
            "  4f:\t4d 89 66 18          \tmov    %r12,0x18(%r14)\n"
            "  53:\t4d 89 7e 50          \tmov    %r15,0x50(%r14)\n"
            "  57:\t48 8b 43 60          \tmov    0x60(%rbx),%rax\n"
            "  5b:\tff d0                \tcall   *%rax\n"
            "  5d:\t41 5b                \tpop    %r11\n"
            "  5f:\t4d 8b 66 18          \tmov    0x18(%r14),%r12\n"
            "  63:\t4d 8b 7e 50          \tmov    0x50(%r14),%r15\n"
            "  67:\t84 c0                \ttest   %al,%al\n"
            "  69:\t0f 84 02 00 00 00    \tje     0x71\n"
            "  6f:\teb a3                \tjmp    0x14\n"
            "  71:\tb8 20 01 00 00       \tmov    $0x120,%eax\n"
            "  76:\t4c 8d 1d 63 fe ff ff \tlea    -0x19d(%rip),%r11\n"
            "  7d:\t4c 01 d8             \tadd    %r11,%rax\n"
            "  80:\t48 89 c7             \tmov    %rax,%rdi\n"
            "  83:\t4d 89 66 18          \tmov    %r12,0x18(%r14)\n"
            "  87:\t4d 89 7e 50          \tmov    %r15,0x50(%r14)\n"
            "  8b:\tff 63 30             \tjmp    *0x30(%rbx)"
        >>,
    ?assertStream(x86_64, Dump, Code).

allocate_frame_fast_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    State1 = ?BACKEND:allocate_frame_fast(State0, 2),
    Stream = ?BACKEND:stream(State1),
    Dump =
        <<
            "   0:	49 83 ef 18          	sub    $0x18,%r15\n"
            "   4:	49 8b 86 e0 00 00 00 	mov    0xe0(%r14),%rax\n"
            "   b:	49 89 47 10          	mov    %rax,0x10(%r15)"
        >>,
    ?assertStream(x86_64, Dump, Stream).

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
                        "   0:	49 8b 46 58          	mov    0x58(%r14),%rax\n"
                        "   4:	4d 8b 5e 60          	mov    0x60(%r14),%r11\n"
                        "   8:	48 85 c0             	test   %rax,%rax\n"
                        "   b:	7d 04                	jge    0x11\n"
                        "   d:	49 83 c3 02          	add    $0x2,%r11"
                    >>,
                    ?assertStream(x86_64, Dump, Stream),
                    ?assertEqual([RegB, RegA], ?BACKEND:used_regs(State1))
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
                        "   0:	49 8b 46 58          	mov    0x58(%r14),%rax\n"
                        "   4:	4d 8b 5e 60          	mov    0x60(%r14),%r11\n"
                        "   8:	4c 39 d8             	cmp    %r11,%rax\n"
                        "   b:	7d 04                	jge    0x11\n"
                        "   d:	49 83 c3 02          	add    $0x2,%r11"
                    >>,
                    ?assertStream(x86_64, Dump, Stream),
                    ?assertEqual([RegB, RegA], ?BACKEND:used_regs(State1))
                end),
                ?_test(begin
                    State1 = ?BACKEND:if_block(
                        State0,
                        {RegA, '(uint)>', 60},
                        fun(BSt0) ->
                            ?BACKEND:add(BSt0, RegB, 2)
                        end
                    ),
                    Stream = ?BACKEND:stream(State1),
                    Dump = <<
                        "   0:	49 8b 46 58          	mov    0x58(%r14),%rax\n"
                        "   4:	4d 8b 5e 60          	mov    0x60(%r14),%r11\n"
                        "   8:	48 83 f8 3c          	cmp    $0x3c,%rax\n"
                        "   c:	0f 86 04 00 00 00    	jbe    0x16\n"
                        "  12:	49 83 c3 02          	add    $0x2,%r11"
                    >>,
                    ?assertStream(x86_64, Dump, Stream),
                    ?assertEqual([RegB, RegA], ?BACKEND:used_regs(State1))
                end),
                ?_test(begin
                    State1 = ?BACKEND:if_block(
                        State0,
                        {RegA, '(uint)>', 16#4000000000000000},
                        fun(BSt0) ->
                            ?BACKEND:add(BSt0, RegB, 2)
                        end
                    ),
                    Stream = ?BACKEND:stream(State1),
                    Dump = <<
                        "   0:	49 8b 46 58          	mov    0x58(%r14),%rax\n"
                        "   4:	4d 8b 5e 60          	mov    0x60(%r14),%r11\n"
                        "   8:	49 ba 00 00 00 00 00 	movabs $0x4000000000000000,%r10\n"
                        "   f:	00 00 40 \n"
                        "  12:	4c 39 d0             	cmp    %r10,%rax\n"
                        "  15:	0f 86 04 00 00 00    	jbe    0x1f\n"
                        "  1b:	49 83 c3 02          	add    $0x2,%r11"
                    >>,
                    ?assertStream(x86_64, Dump, Stream),
                    ?assertEqual([RegB, RegA], ?BACKEND:used_regs(State1))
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
                        "   0:	49 8b 46 58          	mov    0x58(%r14),%rax\n"
                        "   4:	4d 8b 5e 60          	mov    0x60(%r14),%r11\n"
                        "   8:	48 85 c0             	test   %rax,%rax\n"
                        "   b:	75 04                	jne    0x11\n"
                        "   d:	49 83 c3 02          	add    $0x2,%r11"
                    >>,
                    ?assertStream(x86_64, Dump, Stream),
                    ?assertEqual([RegB, RegA], ?BACKEND:used_regs(State1))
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
                        "   0:	49 8b 46 58          	mov    0x58(%r14),%rax\n"
                        "   4:	4d 8b 5e 60          	mov    0x60(%r14),%r11\n"
                        "   8:	48 85 c0             	test   %rax,%rax\n"
                        "   b:	75 04                	jne    0x11\n"
                        "   d:	49 83 c3 02          	add    $0x2,%r11"
                    >>,
                    ?assertStream(x86_64, Dump, Stream),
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
                        "   0:	49 8b 46 58          	mov    0x58(%r14),%rax\n"
                        "   4:	4d 8b 5e 60          	mov    0x60(%r14),%r11\n"
                        "   8:	85 c0                	test   %eax,%eax\n"
                        "   a:	75 04                	jne    0x10\n"
                        "   c:	49 83 c3 02          	add    $0x2,%r11"
                    >>,
                    ?assertStream(x86_64, Dump, Stream),
                    ?assertEqual([RegB, RegA], ?BACKEND:used_regs(State1))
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
                        "   0:	49 8b 46 58          	mov    0x58(%r14),%rax\n"
                        "   4:	4d 8b 5e 60          	mov    0x60(%r14),%r11\n"
                        "   8:	85 c0                	test   %eax,%eax\n"
                        "   a:	75 04                	jne    0x10\n"
                        "   c:	49 83 c3 02          	add    $0x2,%r11"
                    >>,
                    ?assertStream(x86_64, Dump, Stream),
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
                        "   0:	49 8b 46 58          	mov    0x58(%r14),%rax\n"
                        "   4:	4d 8b 5e 60          	mov    0x60(%r14),%r11\n"
                        "   8:	48 85 c0             	test   %rax,%rax\n"
                        "   b:	74 04                	je     0x11\n"
                        "   d:	49 83 c3 02          	add    $0x2,%r11"
                    >>,
                    ?assertStream(x86_64, Dump, Stream),
                    ?assertEqual([RegB, RegA], ?BACKEND:used_regs(State1))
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
                        "   0:	49 8b 46 58          	mov    0x58(%r14),%rax\n"
                        "   4:	4d 8b 5e 60          	mov    0x60(%r14),%r11\n"
                        "   8:	85 c0                	test   %eax,%eax\n"
                        "   a:	74 04                	je     0x10\n"
                        "   c:	49 83 c3 02          	add    $0x2,%r11"
                    >>,
                    ?assertStream(x86_64, Dump, Stream),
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
                        "   0:	49 8b 46 58          	mov    0x58(%r14),%rax\n"
                        "   4:	4d 8b 5e 60          	mov    0x60(%r14),%r11\n"
                        "   8:	48 83 f8 3b          	cmp    $0x3b,%rax\n"
                        "   c:	74 04                	je     0x12\n"
                        "   e:	49 83 c3 02          	add    $0x2,%r11"
                    >>,
                    ?assertStream(x86_64, Dump, Stream),
                    ?assertEqual([RegB, RegA], ?BACKEND:used_regs(State1))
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
                        "   0:	49 8b 46 58          	mov    0x58(%r14),%rax\n"
                        "   4:	4d 8b 5e 60          	mov    0x60(%r14),%r11\n"
                        "   8:	48 83 f8 3b          	cmp    $0x3b,%rax\n"
                        "   c:	74 04                	je     0x12\n"
                        "   e:	49 83 c3 02          	add    $0x2,%r11"
                    >>,
                    ?assertStream(x86_64, Dump, Stream),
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
                        "   0:	49 8b 46 58          	mov    0x58(%r14),%rax\n"
                        "   4:	4d 8b 5e 60          	mov    0x60(%r14),%r11\n"
                        "   8:	83 f8 2a             	cmp    $0x2a,%eax\n"
                        "   b:	74 04                	je     0x11\n"
                        "   d:	49 83 c3 02          	add    $0x2,%r11"
                    >>,
                    ?assertStream(x86_64, Dump, Stream),
                    ?assertEqual([RegB, RegA], ?BACKEND:used_regs(State1))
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
                        "   0:	49 8b 46 58          	mov    0x58(%r14),%rax\n"
                        "   4:	4d 8b 5e 60          	mov    0x60(%r14),%r11\n"
                        "   8:	83 f8 2a             	cmp    $0x2a,%eax\n"
                        "   b:	74 04                	je     0x11\n"
                        "   d:	49 83 c3 02          	add    $0x2,%r11"
                    >>,
                    ?assertStream(x86_64, Dump, Stream),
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
                        "   0:	49 8b 46 58          	mov    0x58(%r14),%rax\n"
                        "   4:	4d 8b 5e 60          	mov    0x60(%r14),%r11\n"
                        "   8:	48 83 f8 3b          	cmp    $0x3b,%rax\n"
                        "   c:	75 04                	jne    0x12\n"
                        "   e:	49 83 c3 02          	add    $0x2,%r11"
                    >>,
                    ?assertStream(x86_64, Dump, Stream),
                    ?assertEqual([RegB, RegA], ?BACKEND:used_regs(State1))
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
                        "   0:	49 8b 46 58          	mov    0x58(%r14),%rax\n"
                        "   4:	4d 8b 5e 60          	mov    0x60(%r14),%r11\n"
                        "   8:	48 83 f8 3b          	cmp    $0x3b,%rax\n"
                        "   c:	75 04                	jne    0x12\n"
                        "   e:	49 83 c3 02          	add    $0x2,%r11"
                    >>,
                    ?assertStream(x86_64, Dump, Stream),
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
                        "   0:	49 8b 46 58          	mov    0x58(%r14),%rax\n"
                        "   4:	4d 8b 5e 60          	mov    0x60(%r14),%r11\n"
                        "   8:	83 f8 2a             	cmp    $0x2a,%eax\n"
                        "   b:	75 04                	jne    0x11\n"
                        "   d:	49 83 c3 02          	add    $0x2,%r11"
                    >>,
                    ?assertStream(x86_64, Dump, Stream),
                    ?assertEqual([RegB, RegA], ?BACKEND:used_regs(State1))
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
                        "   0:	49 8b 46 58          	mov    0x58(%r14),%rax\n"
                        "   4:	4d 8b 5e 60          	mov    0x60(%r14),%r11\n"
                        "   8:	83 f8 2a             	cmp    $0x2a,%eax\n"
                        "   b:	75 04                	jne    0x11\n"
                        "   d:	49 83 c3 02          	add    $0x2,%r11"
                    >>,
                    ?assertStream(x86_64, Dump, Stream),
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
                        "   0:	49 8b 46 58          	mov    0x58(%r14),%rax\n"
                        "   4:	4d 8b 5e 60          	mov    0x60(%r14),%r11\n"
                        "   8:	84 c0                	test   %al,%al\n"
                        "   a:	75 04                	jne    0x10\n"
                        "   c:	49 83 c3 02          	add    $0x2,%r11"
                    >>,
                    ?assertStream(x86_64, Dump, Stream),
                    ?assertEqual([RegB, RegA], ?BACKEND:used_regs(State1))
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
                        "   0:	49 8b 46 58          	mov    0x58(%r14),%rax\n"
                        "   4:	4d 8b 5e 60          	mov    0x60(%r14),%r11\n"
                        "   8:	84 c0                	test   %al,%al\n"
                        "   a:	75 04                	jne    0x10\n"
                        "   c:	49 83 c3 02          	add    $0x2,%r11"
                    >>,
                    ?assertStream(x86_64, Dump, Stream),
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
                        "   0:	49 8b 46 58          	mov    0x58(%r14),%rax\n"
                        "   4:	4d 8b 5e 60          	mov    0x60(%r14),%r11\n"
                        "   8:	84 c0                	test   %al,%al\n"
                        "   a:	74 04                	je     0x10\n"
                        "   c:	49 83 c3 02          	add    $0x2,%r11"
                    >>,
                    ?assertStream(x86_64, Dump, Stream),
                    ?assertEqual([RegB, RegA], ?BACKEND:used_regs(State1))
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
                        "   0:	49 8b 46 58          	mov    0x58(%r14),%rax\n"
                        "   4:	4d 8b 5e 60          	mov    0x60(%r14),%r11\n"
                        "   8:	84 c0                	test   %al,%al\n"
                        "   a:	74 04                	je     0x10\n"
                        "   c:	49 83 c3 02          	add    $0x2,%r11"
                    >>,
                    ?assertStream(x86_64, Dump, Stream),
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
                        "   0:	49 8b 46 58          	mov    0x58(%r14),%rax\n"
                        "   4:	4d 8b 5e 60          	mov    0x60(%r14),%r11\n"
                        "   8:	a8 07                	test   $0x7,%al\n"
                        "   a:	0f 84 04 00 00 00    	je     0x14\n"
                        "  10:	49 83 c3 02          	add    $0x2,%r11"
                    >>,
                    ?assertStream(x86_64, Dump, Stream),
                    ?assertEqual([RegB, RegA], ?BACKEND:used_regs(State1))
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
                        "   0:	49 8b 46 58          	mov    0x58(%r14),%rax\n"
                        "   4:	4d 8b 5e 60          	mov    0x60(%r14),%r11\n"
                        "   8:	a8 07                	test   $0x7,%al\n"
                        "   a:	0f 84 04 00 00 00    	je     0x14\n"
                        "  10:	49 83 c3 02          	add    $0x2,%r11"
                    >>,
                    ?assertStream(x86_64, Dump, Stream),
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
                        "   0:	49 8b 46 58          	mov    0x58(%r14),%rax\n"
                        "   4:	4d 8b 5e 60          	mov    0x60(%r14),%r11\n"
                        "   8:	4c 8d 50 f1          	lea    -0xf(%rax),%r10\n"
                        "   c:	41 f6 c2 0f          	test   $0xf,%r10b\n"
                        "  10:	0f 84 04 00 00 00    	je     0x1a\n"
                        "  16:	49 83 c3 02          	add    $0x2,%r11"
                    >>,
                    ?assertStream(x86_64, Dump, Stream),
                    ?assertEqual([RegB, RegA], ?BACKEND:used_regs(State1))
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
                        "   0:	49 8b 46 58          	mov    0x58(%r14),%rax\n"
                        "   4:	4d 8b 5e 60          	mov    0x60(%r14),%r11\n"
                        "   8:	24 0f                	and    $0xf,%al\n"
                        "   a:	80 f8 0f             	cmp    $0xf,%al\n"
                        "   d:	0f 84 04 00 00 00    	je     0x17\n"
                        "  13:	49 83 c3 02          	add    $0x2,%r11"
                    >>,
                    ?assertStream(x86_64, Dump, Stream),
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
                        "   0:	49 8b 46 58          	mov    0x58(%r14),%rax\n"
                        "   4:	4d 8b 5e 60          	mov    0x60(%r14),%r11\n"
                        "   8:	48 83 f8 64          	cmp    $0x64,%rax\n"
                        "   c:	7e 04                	jle    0x12\n"
                        "   e:	49 83 c3 02          	add    $0x2,%r11"
                    >>,
                    ?assertStream(x86_64, Dump, Stream),
                    ?assertEqual([RegB, RegA], ?BACKEND:used_regs(State1))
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
                        "   0:	49 8b 46 58          	mov    0x58(%r14),%rax\n"
                        "   4:	4d 8b 5e 60          	mov    0x60(%r14),%r11\n"
                        "   8:	48 83 f8 64          	cmp    $0x64,%rax\n"
                        "   c:	7e 04                	jle    0x12\n"
                        "   e:	49 83 c3 02          	add    $0x2,%r11"
                    >>,
                    ?assertStream(x86_64, Dump, Stream),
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
                        "   0:	49 8b 46 58          	mov    0x58(%r14),%rax\n"
                        "   4:	4d 8b 5e 60          	mov    0x60(%r14),%r11\n"
                        "   8:	48 83 f8 64          	cmp    $0x64,%rax\n"
                        "   c:	7d 04                	jge    0x12\n"
                        "   e:	49 83 c3 02          	add    $0x2,%r11"
                    >>,
                    ?assertStream(x86_64, Dump, Stream),
                    ?assertEqual([RegB, RegA], ?BACKEND:used_regs(State1))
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
                        "   0:	49 8b 46 58          	mov    0x58(%r14),%rax\n"
                        "   4:	4d 8b 5e 60          	mov    0x60(%r14),%r11\n"
                        "   8:	48 83 f8 64          	cmp    $0x64,%rax\n"
                        "   c:	7d 04                	jge    0x12\n"
                        "   e:	49 83 c3 02          	add    $0x2,%r11"
                    >>,
                    ?assertStream(x86_64, Dump, Stream),
                    ?assertEqual([RegB], ?BACKEND:used_regs(State1))
                end),
                ?_test(begin
                    State1 = ?BACKEND:if_block(
                        State0,
                        {RegA, '<', 16#100000000},
                        fun(BSt0) ->
                            ?BACKEND:add(BSt0, RegB, 2)
                        end
                    ),
                    Stream = ?BACKEND:stream(State1),
                    Dump = <<
                        "   0:	49 8b 46 58          	mov    0x58(%r14),%rax\n"
                        "   4:	4d 8b 5e 60          	mov    0x60(%r14),%r11\n"
                        "   8:	49 ba 00 00 00 00 01 	movabs $0x100000000,%r10\n"
                        "   f:	00 00 00 \n"
                        "  12:	4c 39 d0             	cmp    %r10,%rax\n"
                        "  15:	7d 04                	jge    0x1b\n"
                        "  17:	49 83 c3 02          	add    $0x2,%r11"
                    >>,
                    ?assertStream(x86_64, Dump, Stream),
                    ?assertEqual([RegB, RegA], ?BACKEND:used_regs(State1))
                end),
                ?_test(begin
                    State1 = ?BACKEND:if_block(
                        State0,
                        {{free, RegA}, '<', 16#100000000},
                        fun(BSt0) ->
                            ?BACKEND:add(BSt0, RegB, 2)
                        end
                    ),
                    Stream = ?BACKEND:stream(State1),
                    Dump = <<
                        "   0:	49 8b 46 58          	mov    0x58(%r14),%rax\n"
                        "   4:	4d 8b 5e 60          	mov    0x60(%r14),%r11\n"
                        "   8:	49 ba 00 00 00 00 01 	movabs $0x100000000,%r10\n"
                        "   f:	00 00 00 \n"
                        "  12:	4c 39 d0             	cmp    %r10,%rax\n"
                        "  15:	7d 04                	jge    0x1b\n"
                        "  17:	49 83 c3 02          	add    $0x2,%r11"
                    >>,
                    ?assertStream(x86_64, Dump, Stream),
                    ?assertEqual([RegB], ?BACKEND:used_regs(State1))
                end),
                ?_test(begin
                    State1 = ?BACKEND:if_block(
                        State0,
                        {16#100000000, '<', RegA},
                        fun(BSt0) ->
                            ?BACKEND:add(BSt0, RegB, 2)
                        end
                    ),
                    Stream = ?BACKEND:stream(State1),
                    Dump = <<
                        "   0:	49 8b 46 58          	mov    0x58(%r14),%rax\n"
                        "   4:	4d 8b 5e 60          	mov    0x60(%r14),%r11\n"
                        "   8:	49 ba 00 00 00 00 01 	movabs $0x100000000,%r10\n"
                        "   f:	00 00 00 \n"
                        "  12:	4c 39 d0             	cmp    %r10,%rax\n"
                        "  15:	7e 04                	jle    0x1b\n"
                        "  17:	49 83 c3 02          	add    $0x2,%r11"
                    >>,
                    ?assertStream(x86_64, Dump, Stream),
                    ?assertEqual([RegB, RegA], ?BACKEND:used_regs(State1))
                end),
                ?_test(begin
                    State1 = ?BACKEND:if_block(
                        State0,
                        {16#100000000, '<', {free, RegA}},
                        fun(BSt0) ->
                            ?BACKEND:add(BSt0, RegB, 2)
                        end
                    ),
                    Stream = ?BACKEND:stream(State1),
                    Dump = <<
                        "   0:	49 8b 46 58          	mov    0x58(%r14),%rax\n"
                        "   4:	4d 8b 5e 60          	mov    0x60(%r14),%r11\n"
                        "   8:	49 ba 00 00 00 00 01 	movabs $0x100000000,%r10\n"
                        "   f:	00 00 00 \n"
                        "  12:	4c 39 d0             	cmp    %r10,%rax\n"
                        "  15:	7e 04                	jle    0x1b\n"
                        "  17:	49 83 c3 02          	add    $0x2,%r11"
                    >>,
                    ?assertStream(x86_64, Dump, Stream),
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
            "   0:	49 8b 46 58          	mov    0x58(%r14),%rax\n"
            "   4:	4d 8b 5e 60          	mov    0x60(%r14),%r11\n"
            "   8:	48 83 f8 3b          	cmp    $0x3b,%rax\n"
            "   c:	75 09                	jne    0x17\n"
            "   e:	49 83 c3 02          	add    $0x2,%r11\n"
            "  12:	e9 04 00 00 00       	jmp    0x1b\n"
            "  17:	49 83 c3 04          	add    $0x4,%r11"
        >>,
    ?assertStream(x86_64, Dump, Stream).

shift_right_test_() ->
    [
        ?_test(begin
            State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
            {State1, Reg} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
            {State2, Reg} = ?BACKEND:shift_right(State1, {free, Reg}, 3),
            Stream = ?BACKEND:stream(State2),
            Dump =
                <<
                    "   0:	49 8b 46 58          	mov    0x58(%r14),%rax\n"
                    "   4:	48 c1 e8 03          	shr    $0x3,%rax"
                >>,
            ?assertStream(x86_64, Dump, Stream)
        end),
        ?_test(begin
            State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
            {State1, Reg} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
            {State2, OtherReg} = ?BACKEND:shift_right(State1, Reg, 3),
            ?assertNotEqual(OtherReg, Reg),
            Stream = ?BACKEND:stream(State2),
            Dump =
                <<
                    "   0:	49 8b 46 58          	mov    0x58(%r14),%rax\n"
                    "   4:	49 89 c3             	mov    %rax,%r11\n"
                    "   7:	49 c1 eb 03          	shr    $0x3,%r11"
                >>,
            ?assertStream(x86_64, Dump, Stream)
        end)
    ].

shift_left_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    {State1, Reg} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
    State2 = ?BACKEND:shift_left(State1, Reg, 3),
    Stream = ?BACKEND:stream(State2),
    Dump =
        <<
            "   0:	49 8b 46 58          	mov    0x58(%r14),%rax\n"
            "   4:	48 c1 e0 03          	shl    $0x3,%rax"
        >>,
    ?assertStream(x86_64, Dump, Stream).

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
            "   0:	e9 39 00 00 00       	jmp    0x3e\n"
            "   5:	e9 05 00 00 00       	jmp    0xf\n"
            "   a:	e9 25 00 00 00       	jmp    0x34\n"
            "   f:	41 ff 4d 10          	decl   0x10(%r13)\n"
            "  13:	0f 85 1b 00 00 00    	jne    0x34\n"
            "  19:	48 8d 05 14 00 00 00 	lea    0x14(%rip),%rax        # 0x34\n"
            "  20:	49 89 45 08          	mov    %rax,0x8(%r13)\n"
            "  24:	bf 01 00 00 00       	mov    $0x1,%edi\n"
            "  29:	4d 89 66 18          	mov    %r12,0x18(%r14)\n"
            "  2d:	4d 89 7e 50          	mov    %r15,0x50(%r14)\n"
            "  31:	ff 63 10             	jmp    *0x10(%rbx)\n"
            "  34:	4d 89 66 18          	mov    %r12,0x18(%r14)\n"
            "  38:	4d 89 7e 50          	mov    %r15,0x50(%r14)\n"
            "  3c:	ff 23                	jmp    *(%rbx)\n"
            "  3e:	4d 89 66 18          	mov    %r12,0x18(%r14)\n"
            "  42:	4d 89 7e 50          	mov    %r15,0x50(%r14)\n"
            "  46:	ff 63 08             	jmp    *0x8(%rbx)"
        >>,
    ?assertStream(x86_64, Dump, Stream).

call_only_or_schedule_next_known_label_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    State1 = ?BACKEND:jump_table(State0, 2),
    State2 = ?BACKEND:add_label(State1, 1),
    State3 = ?BACKEND:add_label(State2, 2, 16#30),
    State4 = ?BACKEND:call_only_or_schedule_next(State3, 2, 2#1),
    State5 = ?BACKEND:call_primitive_last(State4, 0, [ctx, jit_state]),
    % OP_INT_CALL_END
    State6 = ?BACKEND:add_label(State5, 0),
    State7 = ?BACKEND:call_primitive_last(State6, 1, [ctx, jit_state]),
    State8 = ?BACKEND:update_branches(State7),
    Stream = ?BACKEND:stream(State8),
    Dump =
        <<
            "   0:	e9 35 00 00 00       	jmp    0x3a\n"
            "   5:	e9 05 00 00 00       	jmp    0xf\n"
            "   a:	e9 21 00 00 00       	jmp    0x30\n"
            "   f:	41 ff 4d 10          	decl   0x10(%r13)\n"
            "  13:	75 1b                	jne    0x30\n"
            "  15:	48 8d 05 14 00 00 00 	lea    0x14(%rip),%rax        # 0x30\n"
            "  1c:	49 89 45 08          	mov    %rax,0x8(%r13)\n"
            "  20:	bf 01 00 00 00       	mov    $0x1,%edi\n"
            "  25:	4d 89 66 18          	mov    %r12,0x18(%r14)\n"
            "  29:	4d 89 7e 50          	mov    %r15,0x50(%r14)\n"
            "  2d:	ff 63 10             	jmp    *0x10(%rbx)\n"
            "  30:	4d 89 66 18          	mov    %r12,0x18(%r14)\n"
            "  34:	4d 89 7e 50          	mov    %r15,0x50(%r14)\n"
            "  38:	ff 23                	jmp    *(%rbx)\n"
            "  3a:	4d 89 66 18          	mov    %r12,0x18(%r14)\n"
            "  3e:	4d 89 7e 50          	mov    %r15,0x50(%r14)\n"
            "  42:	ff 63 08             	jmp    *0x8(%rbx)"
        >>,
    ?assertStream(x86_64, Dump, Stream).

call_bif_with_large_literal_integer_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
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
            "   0:	50                   	push   %rax\n"
            "   1:	48 8b 3d d0 ff ff ff 	mov    -0x30(%rip),%rdi        # 0xffffffffffffffd8\n"
            "   8:	be 02 00 00 00       	mov    $0x2,%esi\n"
            "   d:	48 8b 43 40          	mov    0x40(%rbx),%rax\n"
            "  11:	ff d0                	call   *%rax\n"
            "  13:	41 5b                	pop    %r11\n"
            "  15:	50                   	push   %rax\n"
            "  16:	48 bf cd ab 02 be ba 	movabs $0x7fcafebabe02abcd,%rdi\n"
            "  1d:	fe ca 7f\n"
            "  20:	4d 89 66 18          	mov    %r12,0x18(%r14)\n"
            "  24:	4d 89 7e 50          	mov    %r15,0x50(%r14)\n"
            "  28:	48 8b 43 78          	mov    0x78(%rbx),%rax\n"
            "  2c:	ff d0                	call   *%rax\n"
            "  2e:	49 89 c3             	mov    %rax,%r11\n"
            "  31:	58                   	pop    %rax\n"
            "  32:	4d 8b 66 18          	mov    0x18(%r14),%r12\n"
            "  36:	4d 8b 7e 50          	mov    0x50(%r14),%r15\n"
            "  3a:	50                   	push   %rax\n"
            "  3b:	4c 89 f7             	mov    %r14,%rdi\n"
            "  3e:	31 f6                	xor    %esi,%esi\n"
            "  40:	ba 01 00 00 00       	mov    $0x1,%edx\n"
            "  45:	49 8b 4e 58          	mov    0x58(%r14),%rcx\n"
            "  49:	4d 89 d8             	mov    %r11,%r8\n"
            "  4c:	4d 89 66 18          	mov    %r12,0x18(%r14)\n"
            "  50:	4d 89 7e 50          	mov    %r15,0x50(%r14)\n"
            "  54:	ff d0                	call   *%rax\n"
            "  56:	41 5b                	pop    %r11\n"
            "  58:	4d 8b 66 18          	mov    0x18(%r14),%r12\n"
            "  5c:	4d 8b 7e 50          	mov    0x50(%r14),%r15\n"
            "  60:	48 85 c0             	test   %rax,%rax\n"
            "  63:	75 12                	jne    0x77\n"
            "  65:	48 8d 3d f9 ff ff ff 	lea    -0x7(%rip),%rdi        # 0x65\n"
            "  6c:	4d 89 66 18          	mov    %r12,0x18(%r14)\n"
            "  70:	4d 89 7e 50          	mov    %r15,0x50(%r14)\n"
            "  74:	ff 63 30             	jmp    *0x30(%rbx)\n"
            "  77:	49 89 46 58          	mov    %rax,0x58(%r14)"
        >>,
    ?assertStream(x86_64, Dump, Stream).

get_list_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    {State1, Reg} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
    {State2, Reg} = ?BACKEND:and_(State1, {free, Reg}, -4),
    State3 = ?BACKEND:move_array_element(State2, Reg, 1, {y_reg, 1}),
    State4 = ?BACKEND:move_array_element(State3, Reg, 0, {y_reg, 0}),
    State5 = ?BACKEND:free_native_registers(State4, [Reg]),
    ?BACKEND:assert_all_native_free(State5),
    Stream = ?BACKEND:stream(State5),
    Dump = <<
        "   0:	49 8b 46 58          	mov    0x58(%r14),%rax\n"
        "   4:	48 83 e0 fc          	and    $0xfffffffffffffffc,%rax\n"
        "   8:	4c 8b 58 08          	mov    0x8(%rax),%r11\n"
        "   c:	4d 89 5f 08          	mov    %r11,0x8(%r15)\n"
        "  10:	4c 8b 18             	mov    (%rax),%r11\n"
        "  13:	4d 89 1f             	mov    %r11,(%r15)"
    >>,
    ?assertStream(x86_64, Dump, Stream).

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
        "   0:	e9 ff ff ff ff       	jmp    0x4\n"
        "   5:	e9 36 01 00 00       	jmp    0x140\n"
        "   a:	49 8b 46 58          	mov    0x58(%r14),%rax\n"
        "   e:	4c 8d 58 f1          	lea    -0xf(%rax),%r11\n"
        "  12:	41 f6 c3 0f          	test   $0xf,%r11b\n"
        "  16:	0f 84 24 00 00 00    	je     0x40\n"
        "  1c:	a8 01                	test   $0x1,%al\n"
        "  1e:	0f 84 05 00 00 00    	je     0x29\n"
        "  24:	e9 17 01 00 00       	jmp    0x140\n"
        "  29:	48 83 e0 fc          	and    $0xfffffffffffffffc,%rax\n"
        "  2d:	48 8b 00             	mov    (%rax),%rax\n"
        "  30:	24 3b                	and    $0x3b,%al\n"
        "  32:	80 f8 08             	cmp    $0x8,%al\n"
        "  35:	0f 84 05 00 00 00    	je     0x40\n"
        "  3b:	e9 00 01 00 00       	jmp    0x140"
    >>,
    ?assertStream(x86_64, Dump, Stream).

cond_jump_to_label(Cond, Label, MMod, MSt0) ->
    MMod:if_block(MSt0, Cond, fun(BSt0) ->
        MMod:jump_to_label(BSt0, Label)
    end).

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
        "   0:	e9 ff ff ff ff       	jmp    0x4\n"
        "   5:	e9 47 01 00 00       	jmp    0x151\n"
        "   a:	49 8b 46 58          	mov    0x58(%r14),%rax\n"
        "   e:	4c 8d 58 f1          	lea    -0xf(%rax),%r11\n"
        "  12:	41 f6 c3 0f          	test   $0xf,%r11b\n"
        "  16:	0f 84 35 00 00 00    	je     0x51\n"
        "  1c:	a8 01                	test   $0x1,%al\n"
        "  1e:	0f 84 05 00 00 00    	je     0x29\n"
        "  24:	e9 28 01 00 00       	jmp    0x151\n"
        "  29:	48 83 e0 fc          	and    $0xfffffffffffffffc,%rax\n"
        "  2d:	48 8b 00             	mov    (%rax),%rax\n"
        "  30:	49 89 c3             	mov    %rax,%r11\n"
        "  33:	41 80 e3 3b          	and    $0x3b,%r11b\n"
        "  37:	41 80 fb 08          	cmp    $0x8,%r11b\n"
        "  3b:	0f 84 10 00 00 00    	je     0x51\n"
        "  41:	24 3f                	and    $0x3f,%al\n"
        "  43:	80 f8 18             	cmp    $0x18,%al\n"
        "  46:	0f 84 05 00 00 00    	je     0x51\n"
        "  4c:	e9 00 01 00 00       	jmp    0x151"
    >>,
    ?assertStream(x86_64, Dump, Stream).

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
    Offset = ?BACKEND:offset(State4),
    State5 = ?BACKEND:add_label(State4, Label, Offset + 16#100),
    State6 = ?BACKEND:update_branches(State5),
    Stream = ?BACKEND:stream(State6),
    Dump = <<
        "   0:	e9 ff ff ff ff       	jmp    0x4\n"
        "   5:	e9 15 01 00 00       	jmp    0x11f\n"
        "   a:	49 8b 46 58          	mov    0x58(%r14),%rax\n"
        "   e:	48 83 f8 4b          	cmp    $0x4b,%rax\n"
        "  12:	74 0b                	je     0x1f\n"
        "  14:	48 83 f8 0b          	cmp    $0xb,%rax\n"
        "  18:	74 05                	je     0x1f\n"
        "  1a:	e9 00 01 00 00       	jmp    0x11f"
    >>,
    ?assertStream(x86_64, Dump, Stream).

%% After a call that returns (call_primitive_with_cp), code is reachable
%% again: a later if_else_block merge must intersect both arms' register
%% caches instead of taking one arm verbatim because the other is flagged
%% unreachable.
call_primitive_with_cp_resumes_reachable_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    State1 = ?BACKEND:call_primitive_with_cp(State0, 4, [ctx, jit_state]),
    % element 9 of #state{} is the regs cache
    RegsAfter = element(9, State1),
    Other = jit_regs:set_contents(jit_regs:new(0, 0), rdi, {y_reg, 0}),
    Merged = jit_regs:merge(Other, RegsAfter, 16#FFFF),
    ?assertEqual(#{}, jit_regs:get_all_contents(Merged)).

new_state() ->
    ?BACKEND:set_constants_counts(
        ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
        ?CONSTANTS_COUNTS
    ).

%% call_ext 0 3: whatever the function is, the code of the call is the same
call_import_test() ->
    State = ?BACKEND:call_import(new_state(), 3),
    ?BACKEND:assert_all_native_free(State),
    Dump = <<
        "   0:	48 8d 05 0d 00 00 00 	lea    0xd(%rip),%rax        # 0x14\n"
        "   7:	49 89 86 e0 00 00 00 	mov    %rax,0xe0(%r14)\n"
        "   e:	ff 25 0c 40 ff ff    	jmp    *-0xbff4(%rip)        # 0xffffffffffff4020"
    >>,
    ?assertStream(x86_64, Dump, ?BACKEND:stream(State)).

%% call_ext_only 0 3 and call_ext_last 0 3 1
call_import_last_test_() ->
    [
        {"call_ext_only", fun() ->
            Dump = <<
                "   0:	48 8d 35 06 00 00 00 	lea    0x6(%rip),%rsi        # 0xd\n"
                "   7:	ff 25 1b 40 ff ff    	jmp    *-0xbfe5(%rip)        # 0xffffffffffff4028\n"
                "   d:	00 00                	add    %al,(%rax)\n"
                "   f:	00 00                	add    %al,(%rax)"
            >>,
            ?assertStream(
                x86_64, Dump, ?BACKEND:stream(?BACKEND:call_import_last(new_state(), 3, -1))
            )
        end},
        {"call_ext_last", fun() ->
            Dump = <<
                "   0:	49 8b 47 08          	mov    0x8(%r15),%rax\n"
                "   4:	49 89 86 e0 00 00 00 	mov    %rax,0xe0(%r14)\n"
                "   b:	49 83 c7 10          	add    $0x10,%r15\n"
                "   f:	48 8d 35 06 00 00 00 	lea    0x6(%rip),%rsi        # 0x1c\n"
                "  16:	ff 25 0c 40 ff ff    	jmp    *-0xbff4(%rip)        # 0xffffffffffff4028\n"
                "  1c:	04 00                	add    $0x0,%al\n"
                "  1e:	00 00                	add    %al,(%rax)"
            >>,
            ?assertStream(
                x86_64, Dump, ?BACKEND:stream(?BACKEND:call_import_last(new_state(), 3, 1))
            )
        end}
    ].

%% The code of the calls of functions that are not known to have native code. jit.h
%% has the offsets of its parts:
%% - what calls a NIF, for calls (0) and for tail calls (0x5f);
%% - what calls the primitive, for calls (0xd4) and for tail calls, that have set rsi
%% (0xd6).
%% What follows a NIF that did not just return a term is last (0x107 and 0x109).
import_stubs_test() ->
    State0 = ?BACKEND:import_stubs(new_state()),
    ?BACKEND:assert_all_native_free(State0),
    {[{Ref, BodyFun}], State1} = ?BACKEND:take_deferred_stubs(State0),
    State2 = BodyFun(?BACKEND:reset_regs_fresh(?BACKEND:add_label(State1, Ref))),
    State = ?BACKEND:update_branches(State2),
    Dump = <<
        "   0:	49 8b 8e e0 00 00 00 	mov    0xe0(%r14),%rcx\n"
        "   7:	48 63 41 fc          	movslq -0x4(%rcx),%rax\n"
        "   b:	48 01 c8             	add    %rcx,%rax\n"
        "   e:	4d 89 66 18          	mov    %r12,0x18(%r14)\n"
        "  12:	4d 89 7e 50          	mov    %r15,0x50(%r14)\n"
        "  16:	56                   	push   %rsi\n"
        "  17:	8b 70 20             	mov    0x20(%rax),%esi\n"
        "  1a:	41 89 b6 2c 01 00 00 	mov    %esi,0x12c(%r14)\n"
        "  21:	4c 89 f7             	mov    %r14,%rdi\n"
        "  24:	49 8d 56 58          	lea    0x58(%r14),%rdx\n"
        "  28:	ff 50 18             	call   *0x18(%rax)\n"
        "  2b:	5e                   	pop    %rsi\n"
        "  2c:	31 c9                	xor    %ecx,%ecx\n"
        "  2e:	41 89 8e 2c 01 00 00 	mov    %ecx,0x12c(%r14)\n"
        "  35:	4d 8b 66 18          	mov    0x18(%r14),%r12\n"
        "  39:	4d 8b 7e 50          	mov    0x50(%r14),%r15\n"
        "  3d:	48 85 c0             	test   %rax,%rax\n"
        "  40:	0f 84 c1 00 00 00    	je     0x107\n"
        "  46:	49 8b 4e 08          	mov    0x8(%r14),%rcx\n"
        "  4a:	48 83 39 00          	cmpq   $0x0,(%rcx)\n"
        "  4e:	0f 85 b3 00 00 00    	jne    0x107\n"
        "  54:	49 89 46 58          	mov    %rax,0x58(%r14)\n"
        "  58:	41 ff a6 e0 00 00 00 	jmp    *0xe0(%r14)\n"
        "  5f:	48 63 46 fc          	movslq -0x4(%rsi),%rax\n"
        "  63:	48 01 f0             	add    %rsi,%rax\n"
        "  66:	8b 0e                	mov    (%rsi),%ecx\n"
        "  68:	48 c1 e1 02          	shl    $0x2,%rcx\n"
        "  6c:	49 29 cf             	sub    %rcx,%r15\n"
        "  6f:	4d 89 66 18          	mov    %r12,0x18(%r14)\n"
        "  73:	4d 89 7e 50          	mov    %r15,0x50(%r14)\n"
        "  77:	56                   	push   %rsi\n"
        "  78:	8b 70 18             	mov    0x18(%rax),%esi\n"
        "  7b:	41 89 b6 2c 01 00 00 	mov    %esi,0x12c(%r14)\n"
        "  82:	4c 89 f7             	mov    %r14,%rdi\n"
        "  85:	49 8d 56 58          	lea    0x58(%r14),%rdx\n"
        "  89:	ff 50 10             	call   *0x10(%rax)\n"
        "  8c:	5e                   	pop    %rsi\n"
        "  8d:	31 c9                	xor    %ecx,%ecx\n"
        "  8f:	41 89 8e 2c 01 00 00 	mov    %ecx,0x12c(%r14)\n"
        "  96:	4d 8b 66 18          	mov    0x18(%r14),%r12\n"
        "  9a:	4d 8b 7e 50          	mov    0x50(%r14),%r15\n"
        "  9e:	48 85 c0             	test   %rax,%rax\n"
        "  a1:	0f 84 62 00 00 00    	je     0x109\n"
        "  a7:	49 8b 4e 08          	mov    0x8(%r14),%rcx\n"
        "  ab:	48 83 39 00          	cmpq   $0x0,(%rcx)\n"
        "  af:	0f 85 54 00 00 00    	jne    0x109\n"
        "  b5:	49 89 46 58          	mov    %rax,0x58(%r14)\n"
        "  b9:	8b 0e                	mov    (%rsi),%ecx\n"
        "  bb:	48 c1 e1 02          	shl    $0x2,%rcx\n"
        "  bf:	49 01 cf             	add    %rcx,%r15\n"
        "  c2:	49 8b 86 e0 00 00 00 	mov    0xe0(%r14),%rax\n"
        "  c9:	48 85 c0             	test   %rax,%rax\n"
        "  cc:	0f 8c 3f 00 00 00    	jl     0x111\n"
        "  d2:	ff e0                	jmp    *%rax\n"
        "  d4:	31 f6                	xor    %esi,%esi\n"
        "  d6:	ba 01 00 00 00       	mov    $0x1,%edx\n"
        "  db:	50                   	push   %rax\n"
        "  dc:	48 8b 3d f5 fe ff ff 	mov    -0x10b(%rip),%rdi        # 0xffffffffffffffd8\n"
        "  e3:	4d 89 66 18          	mov    %r12,0x18(%r14)\n"
        "  e7:	4d 89 7e 50          	mov    %r15,0x50(%r14)\n"
        "  eb:	48 8b 83 80 03 00 00 	mov    0x380(%rbx),%rax\n"
        "  f2:	ff d0                	call   *%rax\n"
        "  f4:	41 5b                	pop    %r11\n"
        "  f6:	a8 01                	test   $0x1,%al\n"
        "  f8:	74 0c                	je     0x106\n"
        "  fa:	4d 8b 66 18          	mov    0x18(%r14),%r12\n"
        "  fe:	4d 8b 7e 50          	mov    0x50(%r14),%r15\n"
        " 102:	41 ff 65 08          	jmp    *0x8(%r13)\n"
        " 106:	c3                   	ret\n"
        " 107:	31 f6                	xor    %esi,%esi\n"
        " 109:	48 89 c2             	mov    %rax,%rdx\n"
        " 10c:	e9 ca ff ff ff       	jmp    0xdb\n"
        " 111:	50                   	push   %rax\n"
        " 112:	4d 89 66 18          	mov    %r12,0x18(%r14)\n"
        " 116:	4d 89 7e 50          	mov    %r15,0x50(%r14)\n"
        " 11a:	48 8b 83 18 03 00 00 	mov    0x318(%rbx),%rax\n"
        " 121:	ff d0                	call   *%rax\n"
        " 123:	41 5b                	pop    %r11\n"
        " 125:	a8 01                	test   $0x1,%al\n"
        " 127:	74 0c                	je     0x135\n"
        " 129:	4d 8b 66 18          	mov    0x18(%r14),%r12\n"
        " 12d:	4d 8b 7e 50          	mov    0x50(%r14),%r15\n"
        " 131:	41 ff 65 08          	jmp    *0x8(%r13)\n"
        " 135:	c3                   	ret"
    >>,
    ?assertStream(x86_64, Dump, ?BACKEND:stream(State)).

%% A module that imports nothing does not need them
import_stubs_no_import_test() ->
    State = ?BACKEND:import_stubs(?BACKEND:set_constants_counts(new_state(), {20, 0, 10})),
    ?assertEqual(<<>>, ?BACKEND:stream(State)).

call_ext_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    State1 = ?BACKEND:decrement_reductions_and_maybe_schedule_next(State0, 2#1),
    State2 = ?BACKEND:call_primitive_with_cp(State1, 4, [ctx, jit_state, 2, 5, -1]),
    ?BACKEND:assert_all_native_free(State2),
    Stream = ?BACKEND:stream(State2),
    Dump = <<
        "   0:	41 ff 4d 10          	decl   0x10(%r13)\n"
        "   4:	75 1b                	jne    0x21\n"
        "   6:	48 8d 05 14 00 00 00 	lea    0x14(%rip),%rax        # 0x21\n"
        "   d:	49 89 45 08          	mov    %rax,0x8(%r13)\n"
        "  11:	bf 01 00 00 00       	mov    $0x1,%edi\n"
        "  16:	4d 89 66 18          	mov    %r12,0x18(%r14)\n"
        "  1a:	4d 89 7e 50          	mov    %r15,0x50(%r14)\n"
        "  1e:	ff 63 10             	jmp    *0x10(%rbx)\n"
        "  21:	48 8d 05 2c 00 00 00 	lea    0x2c(%rip),%rax        # 0x54\n"
        "  28:	49 89 86 e0 00 00 00 	mov    %rax,0xe0(%r14)\n"
        "  2f:	48 8b 3d a2 ff ff ff 	mov    -0x5e(%rip),%rdi        # 0xffffffffffffffd8\n"
        "  36:	be 02 00 00 00       	mov    $0x2,%esi\n"
        "  3b:	ba 05 00 00 00       	mov    $0x5,%edx\n"
        "  40:	48 c7 c1 ff ff ff ff 	mov    $0xffffffffffffffff,%rcx\n"
        "  47:	4d 89 66 18          	mov    %r12,0x18(%r14)\n"
        "  4b:	4d 89 7e 50          	mov    %r15,0x50(%r14)\n"
        "  4f:	ff 63 20             	jmp    *0x20(%rbx)\n"
        "  52:	66 90                	xchg   %ax,%ax"
    >>,
    ?assertStream(x86_64, Dump, Stream).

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
    Dump = <<
        "   0:	41 ff 4d 10          	decl   0x10(%r13)\n"
        "   4:	75 1b                	jne    0x21\n"
        "   6:	48 8d 05 14 00 00 00 	lea    0x14(%rip),%rax        # 0x21\n"
        "   d:	49 89 45 08          	mov    %rax,0x8(%r13)\n"
        "  11:	bf 01 00 00 00       	mov    $0x1,%edi\n"
        "  16:	4d 89 66 18          	mov    %r12,0x18(%r14)\n"
        "  1a:	4d 89 7e 50          	mov    %r15,0x50(%r14)\n"
        "  1e:	ff 63 10             	jmp    *0x10(%rbx)\n"
        "  21:	49 8b 46 58          	mov    0x58(%r14),%rax\n"
        "  25:	49 89 c3             	mov    %rax,%r11\n"
        "  28:	41 f6 c3 01          	test   $0x1,%r11b\n"
        "  2c:	0f 84 1d 00 00 00    	je     0x4f\n"
        "  32:	48 8d 3d f9 ff ff ff 	lea    -0x7(%rip),%rdi\n"
        "  39:	be 8b 01 00 00       	mov    $0x18b,%esi\n"
        "  3e:	4c 89 da             	mov    %r11,%rdx\n"
        "  41:	4d 89 66 18          	mov    %r12,0x18(%r14)\n"
        "  45:	4d 89 7e 50          	mov    %r15,0x50(%r14)\n"
        "  49:	ff a3 98 00 00 00    	jmp    *0x98(%rbx)\n"
        "  4f:	49 83 e3 fc          	and    $0xfffffffffffffffc,%r11\n"
        "  53:	4d 8b 1b             	mov    (%r11),%r11\n"
        "  56:	4d 8d 53 ec          	lea    -0x14(%r11),%r10\n"
        "  5a:	41 f6 c2 3f          	test   $0x3f,%r10b\n"
        "  5e:	0f 84 1d 00 00 00    	je     0x81\n"
        "  64:	48 8d 3d f9 ff ff ff 	lea    -0x7(%rip),%rdi\n"
        "  6b:	be 8b 01 00 00       	mov    $0x18b,%esi\n"
        "  70:	4c 89 da             	mov    %r11,%rdx\n"
        "  73:	4d 89 66 18          	mov    %r12,0x18(%r14)\n"
        "  77:	4d 89 7e 50          	mov    %r15,0x50(%r14)\n"
        "  7b:	ff a3 98 00 00 00    	jmp    *0x98(%rbx)\n"
        "  81:	4c 8d 1d 1c 00 00 00 	lea    0x1c(%rip),%r11\n"
        "  88:	4d 89 9e e0 00 00 00 	mov    %r11,0xe0(%r14)\n"
        "  8f:	48 89 c7             	mov    %rax,%rdi\n"
        "  92:	31 f6                	xor    %esi,%esi\n"
        "  94:	4d 89 66 18          	mov    %r12,0x18(%r14)\n"
        "  98:	4d 89 7e 50          	mov    %r15,0x50(%r14)\n"
        "  9c:	ff a3 00 01 00 00    	jmp    *0x100(%rbx)\n"
        "  a2:	66 90                	xchg   %ax,%ax"
    >>,
    ?assertStream(x86_64, Dump, Stream).

%% A loop copies the terms that are in the fun to x registers. Its branch is the only
%% one that goes backward, and goes to the first of these instructions.
call_fun_copy_loop_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    {State1, FunReg} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
    State2 = ?BACKEND:call_fun_with_cp_direct(State1, ?PRIM_CALL_FUN_DIRECT, [
        ctx, jit_state, offset, {free, FunReg}, 0
    ]),
    ?BACKEND:assert_all_native_free(State2),
    Stream = ?BACKEND:stream(State2),
    Sub = jit_x86_64_asm:subq(1, rsi),
    [{SubOffset, SubSize}] = binary:matches(Stream, Sub),
    LoopEnd = SubOffset + SubSize + 2,
    <<_:(LoopEnd - 2)/binary, 16#75, Displacement:8/signed, _/binary>> = Stream,
    Loop = binary:part(Stream, LoopEnd, Displacement),
    Dump = <<
        "   0:	4d 8b 08             	mov    (%r8),%r9\n"
        "   3:	4c 89 09             	mov    %r9,(%rcx)\n"
        "   6:	49 83 c0 08          	add    $0x8,%r8\n"
        "   a:	48 83 c1 08          	add    $0x8,%rcx\n"
        "   e:	48 83 ee 01          	sub    $0x1,%rsi\n"
        "  12:	75 ec                	jne    0x0"
    >>,
    ?assertStream(x86_64, Dump, Loop).

decrement_reductions_invalidates_cache_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    {State1, Reg} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
    State2 = ?BACKEND:free_native_registers(State1, [Reg]),
    State3 = ?BACKEND:decrement_reductions_and_maybe_schedule_next(State2, 2#1),
    {State4, Reg} = ?BACKEND:move_to_native_register(State3, {x_reg, 0}),
    Stream = ?BACKEND:stream(State4),
    Dump = <<
        "   0:	49 8b 46 58          	mov    0x58(%r14),%rax\n"
        "   4:	41 ff 4d 10          	decl   0x10(%r13)\n"
        "   8:	75 1b                	jne    0x25\n"
        "   a:	48 8d 05 14 00 00 00 	lea    0x14(%rip),%rax        # 0x25\n"
        "  11:	49 89 45 08          	mov    %rax,0x8(%r13)\n"
        "  15:	bf 01 00 00 00       	mov    $0x1,%edi\n"
        "  1a:	4d 89 66 18          	mov    %r12,0x18(%r14)\n"
        "  1e:	4d 89 7e 50          	mov    %r15,0x50(%r14)\n"
        "  22:	ff 63 10             	jmp    *0x10(%rbx)\n"
        "  25:	49 8b 46 58          	mov    0x58(%r14),%rax"
    >>,
    ?assertStream(x86_64, Dump, Stream).

move_to_vm_register_test0(State, Source, Dest, Dump) ->
    State1 = ?BACKEND:move_to_vm_register(State, Source, Dest),
    Stream = ?BACKEND:stream(State1),
    ?assertStream(x86_64, Dump, Stream).

move_to_vm_register_test_() ->
    {setup,
        fun() ->
            ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0))
        end,
        fun(State0) ->
            [
                ?_test(begin
                    move_to_vm_register_test0(State0, 0, {x_reg, 0}, <<
                        "   0:	49 83 66 58 00       	andq   $0x0,0x58(%r14)"
                    >>)
                end),
                ?_test(begin
                    move_to_vm_register_test0(State0, 0, {x_reg, extra}, <<
                        "   0:	49 83 a6 d8 00 00 00 	andq   $0x0,0xd8(%r14)\n"
                        "   7:	00 "
                    >>)
                end),
                ?_test(begin
                    move_to_vm_register_test0(State0, 0, {ptr, r10}, <<
                        "   0:	49 83 22 00          	andq   $0x0,(%r10)"
                    >>)
                end),
                ?_test(begin
                    move_to_vm_register_test0(State0, 0, {y_reg, 2}, <<
                        "   0:	49 83 67 10 00       	andq   $0x0,0x10(%r15)"
                    >>)
                end),
                ?_test(begin
                    move_to_vm_register_test0(State0, 0, {y_reg, 20}, <<
                        "   0:	49 83 a7 a0 00 00 00 	andq   $0x0,0xa0(%r15)\n"
                        "   7:	00 "
                    >>)
                end),
                %% Test: Immediate to x_reg
                ?_test(begin
                    move_to_vm_register_test0(State0, 42, {x_reg, 0}, <<
                        "   0:	49 c7 46 58 2a 00 00 	movq   $0x2a,0x58(%r14)\n"
                        "   7:	00 "
                    >>)
                end),
                ?_test(begin
                    move_to_vm_register_test0(State0, 42, {x_reg, extra}, <<
                        "   0:	49 c7 86 d8 00 00 00 	movq   $0x2a,0xd8(%r14)\n"
                        "   7:	2a 00 00 00 "
                    >>)
                end),
                ?_test(begin
                    move_to_vm_register_test0(State0, 42, {y_reg, 2}, <<
                        "   0:	49 c7 47 10 2a 00 00 	movq   $0x2a,0x10(%r15)\n"
                        "   7:	00 "
                    >>)
                end),
                ?_test(begin
                    move_to_vm_register_test0(State0, 42, {y_reg, 20}, <<
                        "   0:	49 c7 87 a0 00 00 00 	movq   $0x2a,0xa0(%r15)\n"
                        "   7:	2a 00 00 00 "
                    >>)
                end),
                %% Test: Immediate to ptr
                ?_test(begin
                    move_to_vm_register_test0(State0, 99, {ptr, r10}, <<
                        "   0:	49 c7 02 63 00 00 00 	movq   $0x63,(%r10)"
                    >>)
                end),
                %% Test: x_reg to x_reg
                ?_test(begin
                    move_to_vm_register_test0(State0, {x_reg, 1}, {x_reg, 2}, <<
                        "   0:	49 8b 46 60          	mov    0x60(%r14),%rax\n"
                        "   4:	49 89 46 68          	mov    %rax,0x68(%r14)"
                    >>)
                end),
                %% Test: x_reg to ptr
                ?_test(begin
                    move_to_vm_register_test0(State0, {x_reg, 1}, {ptr, r8}, <<
                        "   0:	49 8b 46 60          	mov    0x60(%r14),%rax\n"
                        "   4:	49 89 00             	mov    %rax,(%r8)"
                    >>)
                end),
                %% Test: ptr to x_reg
                ?_test(begin
                    move_to_vm_register_test0(State0, {ptr, r9}, {x_reg, 3}, <<
                        "   0:	49 8b 01             	mov    (%r9),%rax\n"
                        "   3:	49 89 46 70          	mov    %rax,0x70(%r14)"
                    >>)
                end),
                %% Test: x_reg to y_reg
                ?_test(begin
                    move_to_vm_register_test0(State0, {x_reg, 0}, {y_reg, 1}, <<
                        "   0:	49 8b 46 58          	mov    0x58(%r14),%rax\n"
                        "   4:	49 89 47 08          	mov    %rax,0x8(%r15)"
                    >>)
                end),
                %% Test: y_reg to x_reg
                ?_test(begin
                    move_to_vm_register_test0(State0, {y_reg, 0}, {x_reg, 3}, <<
                        "   0:	49 8b 07             	mov    (%r15),%rax\n"
                        "   3:	49 89 46 70          	mov    %rax,0x70(%r14)"
                    >>)
                end),
                %% Test: y_reg to y_reg
                ?_test(begin
                    move_to_vm_register_test0(State0, {y_reg, 1}, {x_reg, 3}, <<
                        "   0:	49 8b 47 08          	mov    0x8(%r15),%rax\n"
                        "   4:	49 89 46 70          	mov    %rax,0x70(%r14)"
                    >>)
                end),
                %% Test: Native register to x_reg
                ?_test(begin
                    move_to_vm_register_test0(State0, rax, {x_reg, 0}, <<
                        "   0:	49 89 46 58          	mov    %rax,0x58(%r14)"
                    >>)
                end),
                ?_test(begin
                    move_to_vm_register_test0(State0, rax, {x_reg, extra}, <<
                        "   0:	49 89 86 d8 00 00 00 	mov    %rax,0xd8(%r14)"
                    >>)
                end),
                %% Test: Atom register to ptr
                ?_test(begin
                    move_to_vm_register_test0(State0, rax, {ptr, r10}, <<
                        "   0:	49 89 02             	mov    %rax,(%r10)"
                    >>)
                end),
                %% Test: Native register to y_reg
                ?_test(begin
                    move_to_vm_register_test0(State0, rax, {y_reg, 0}, <<
                        "   0:	49 89 07             	mov    %rax,(%r15)"
                    >>)
                end),
                %% Test: Large immediate to x_reg (movabsq)
                ?_test(begin
                    move_to_vm_register_test0(State0, 16#123456789abcdef0, {x_reg, 0}, <<
                        "   0:	48 b8 f0 de bc 9a 78 	movabs $0x123456789abcdef0,%rax\n"
                        "   7:	56 34 12 \n"
                        "   a:	49 89 46 58          	mov    %rax,0x58(%r14)"
                    >>)
                end),
                ?_test(begin
                    move_to_vm_register_test0(State0, 16#123456789abcdef0, {x_reg, extra}, <<
                        "   0:	48 b8 f0 de bc 9a 78 	movabs $0x123456789abcdef0,%rax\n"
                        "   7:	56 34 12 \n"
                        "   a:	49 89 86 d8 00 00 00 	mov    %rax,0xd8(%r14)"
                    >>)
                end),
                ?_test(begin
                    move_to_vm_register_test0(State0, 16#123456789abcdef0, {y_reg, 2}, <<
                        "   0:	48 b8 f0 de bc 9a 78 	movabs $0x123456789abcdef0,%rax\n"
                        "   7:	56 34 12 \n"
                        "   a:	49 89 47 10          	mov    %rax,0x10(%r15)"
                    >>)
                end),
                ?_test(begin
                    move_to_vm_register_test0(State0, 16#123456789abcdef0, {y_reg, 20}, <<
                        "   0:	48 b8 f0 de bc 9a 78 	movabs $0x123456789abcdef0,%rax\n"
                        "   7:	56 34 12 \n"
                        "   a:	49 89 87 a0 00 00 00 	mov    %rax,0xa0(%r15)"
                    >>)
                end),
                %% Test: Large immediate to ptr (movabsq)
                ?_test(begin
                    move_to_vm_register_test0(State0, 16#123456789abcdef0, {ptr, r10}, <<
                        "   0:	48 b8 f0 de bc 9a 78 	movabs $0x123456789abcdef0,%rax\n"
                        "   7:	56 34 12 \n"
                        "   a:	49 89 02             	mov    %rax,(%r10)"
                    >>)
                end),
                %% Test: x_reg to y_reg (high index)
                ?_test(begin
                    move_to_vm_register_test0(State0, {x_reg, 15}, {y_reg, 31}, <<
                        "   0:	49 8b 86 d0 00 00 00 	mov    0xd0(%r14),%rax\n"
                        "   7:	49 89 87 f8 00 00 00 	mov    %rax,0xf8(%r15)"
                    >>)
                end),
                ?_test(begin
                    move_to_vm_register_test0(State0, {x_reg, extra}, {y_reg, 31}, <<
                        "   0:	49 8b 86 d8 00 00 00 	mov    0xd8(%r14),%rax\n"
                        "   7:	49 89 87 f8 00 00 00 	mov    %rax,0xf8(%r15)"
                    >>)
                end),
                %% Test: y_reg to x_reg (high index)
                ?_test(begin
                    move_to_vm_register_test0(State0, {y_reg, 31}, {x_reg, 15}, <<
                        "   0:	49 8b 87 f8 00 00 00 	mov    0xf8(%r15),%rax\n"
                        "   7:	49 89 86 d0 00 00 00 	mov    %rax,0xd0(%r14)"
                    >>)
                end),
                %% Test: Negative immediate to x_reg
                ?_test(begin
                    move_to_vm_register_test0(State0, -1, {x_reg, 0}, <<
                        "   0:	49 c7 46 58 ff ff ff 	movq   $0xffffffffffffffff,0x58(%r14)\n"
                        "   7:	ff "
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
                        "   0:	49 8b 46 58          	mov    0x58(%r14),%rax\n"
                        "   4:	48 8b 40 08          	mov    0x8(%rax),%rax\n"
                        "   8:	4d 8b 5d 18          	mov    0x18(%r13),%r11\n"
                        "   c:	49 89 43 18          	mov    %rax,0x18(%r11)"
                    >>,
                    ?assertStream(x86_64, Dump, Stream)
                end)
            ]
        end}.

move_array_element_test0(State, Reg, Index, Dest, Dump) ->
    State1 = ?BACKEND:move_array_element(State, Reg, Index, Dest),
    Stream = ?BACKEND:stream(State1),
    ?assertStream(x86_64, Dump, Stream).

move_array_element_test_() ->
    {setup,
        fun() ->
            ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0))
        end,
        fun(State0) ->
            [
                %% move_array_element: reg[x] to x_reg
                ?_test(begin
                    move_array_element_test0(State0, r8, 2, {x_reg, 0}, <<
                        "   0:	49 8b 40 10          	mov    0x10(%r8),%rax\n"
                        "   4:	49 89 46 58          	mov    %rax,0x58(%r14)"
                    >>)
                end),
                %% move_array_element: reg[x] to ptr
                ?_test(begin
                    move_array_element_test0(State0, r8, 3, {ptr, r10}, <<
                        "   0:	49 8b 40 18          	mov    0x18(%r8),%rax\n"
                        "   4:	49 89 02             	mov    %rax,(%r10)"
                    >>)
                end),
                %% move_array_element: reg[x] to y_reg
                ?_test(begin
                    move_array_element_test0(State0, r8, 1, {y_reg, 2}, <<
                        "   0:	49 8b 40 08          	mov    0x8(%r8),%rax\n"
                        "   4:	49 89 47 10          	mov    %rax,0x10(%r15)"
                    >>)
                end),
                %% move_array_element: reg[x] to native reg (r10)
                ?_test(begin
                    move_array_element_test0(State0, r8, 1, r10, <<
                        "   0:	4d 8b 50 08          	mov    0x8(%r8),%r10"
                    >>)
                end),
                %% move_array_element: reg[x] to y_reg (high index)
                ?_test(begin
                    move_array_element_test0(State0, r8, 7, {y_reg, 31}, <<
                        "   0:	49 8b 40 38          	mov    0x38(%r8),%rax\n"
                        "   4:	49 89 87 f8 00 00 00 	mov    %rax,0xf8(%r15)"
                    >>)
                end),
                %% move_array_element: reg[x] to x_reg (high index)
                ?_test(begin
                    move_array_element_test0(State0, r8, 7, {x_reg, 15}, <<
                        "   0:	49 8b 40 38          	mov    0x38(%r8),%rax\n"
                        "   4:	49 89 86 d0 00 00 00 	mov    %rax,0xd0(%r14)"
                    >>)
                end),
                %% move_array_element: reg_x[reg_y] to x_reg
                ?_test(begin
                    {State1, Reg} = ?BACKEND:get_array_element(State0, r8, 4),
                    move_array_element_test0(State1, r8, {free, Reg}, {x_reg, 2}, <<
                        "   0:	49 8b 40 20          	mov    0x20(%r8),%rax\n"
                        "   4:	48 c1 e0 03          	shl    $0x3,%rax\n"
                        "   8:	4c 01 c0             	add    %r8,%rax\n"
                        "   b:	48 8b 00             	mov    (%rax),%rax\n"
                        "   e:	49 89 46 68          	mov    %rax,0x68(%r14)"
                    >>)
                end),
                %% move_array_element: reg_x[reg_y] to pointer (large x reg)
                ?_test(begin
                    {State1, Reg} = ?BACKEND:get_array_element(State0, r8, 4),
                    move_array_element_test0(State1, r8, {free, Reg}, {ptr, r10}, <<
                        "   0:	49 8b 40 20          	mov    0x20(%r8),%rax\n"
                        "   4:	48 c1 e0 03          	shl    $0x3,%rax\n"
                        "   8:	4c 01 c0             	add    %r8,%rax\n"
                        "   b:	48 8b 00             	mov    (%rax),%rax\n"
                        "   e:	49 89 02             	mov    %rax,(%r10)"
                    >>)
                end),
                %% move_array_element: reg_x[reg_y] to y_reg
                ?_test(begin
                    {State1, Reg} = ?BACKEND:get_array_element(State0, r8, 4),
                    move_array_element_test0(State1, r8, {free, Reg}, {y_reg, 31}, <<
                        "   0:	49 8b 40 20          	mov    0x20(%r8),%rax\n"
                        "   4:	48 c1 e0 03          	shl    $0x3,%rax\n"
                        "   8:	4c 01 c0             	add    %r8,%rax\n"
                        "   b:	48 8b 00             	mov    (%rax),%rax\n"
                        "   e:	49 89 87 f8 00 00 00 	mov    %rax,0xf8(%r15)"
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
                    {State1, Reg} = ?BACKEND:get_array_element(State0, r8, 4),
                    Stream = ?BACKEND:stream(State1),
                    Dump = <<
                        "   0:	49 8b 40 20          	mov    0x20(%r8),%rax"
                    >>,
                    ?assertStream(x86_64, Dump, Stream),
                    ?assertEqual(rax, Reg)
                end)
            ]
        end}.

%% The words of a boxed term are read through the term, without clearing its tag
tagged_base_test_() ->
    [
        ?_test(begin
            State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
            {State1, rax} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
            {State2, r11} = ?BACKEND:move_to_native_register(State1, {x_reg, 1}),
            State3 =
                case Dest of
                    new ->
                        {StateNew, r10} = ?BACKEND:get_array_element(State2, {boxed, rax}, Index),
                        StateNew;
                    _ ->
                        ?BACKEND:move_array_element(State2, {boxed, rax}, Index, Dest)
                end,
            <<_:8/binary, Code/binary>> = ?BACKEND:stream(State3),
            ?assertStream(x86_64, Dump, Code),
            %% The term is still in its register, that is not freed
            ?assert(lists:member(rax, ?BACKEND:used_regs(State3))),
            {State4, rax} = ?BACKEND:move_to_native_register(State3, {x_reg, 0}),
            ?assertEqual(?BACKEND:stream(State3), ?BACKEND:stream(State4))
        end)
     || {Index, Dest, Dump} <- [
            {0, new, <<"   0:	4c 8b 50 fe          	mov    -0x2(%rax),%r10">>},
            {1, new, <<"   0:	4c 8b 50 06          	mov    0x6(%rax),%r10">>},
            {16, new, <<"   0:	4c 8b 50 7e          	mov    0x7e(%rax),%r10">>},
            {17, new, <<"   0:	4c 8b 90 86 00 00 00 	mov    0x86(%rax),%r10">>},
            {2, {x_reg, 2}, <<
                "   0:	4c 8b 50 0e          	mov    0xe(%rax),%r10\n"
                "   4:	4d 89 56 68          	mov    %r10,0x68(%r14)"
            >>},
            {2, {y_reg, 3}, <<
                "   0:	4c 8b 50 0e          	mov    0xe(%rax),%r10\n"
                "   4:	4d 89 57 18          	mov    %r10,0x18(%r15)"
            >>},
            {2, {ptr, r11}, <<
                "   0:	4c 8b 50 0e          	mov    0xe(%rax),%r10\n"
                "   4:	4d 89 13             	mov    %r10,(%r11)"
            >>},
            {2, r11, <<"   0:	4c 8b 58 0e          	mov    0xe(%rax),%r11">>}
        ]
    ].

supports_boxed_base_test_() ->
    [?_assert(?BACKEND:supports_boxed_base(Index)) || Index <- [0, 1023, 1 bsl 24]].

%% The register of the term is freed with the last load. It keeps the term if it is
%% known to be the value of a VM register, as x0 here, and if there is another register
%% for the element.
free_tagged_base_test_() ->
    {setup,
        fun() ->
            State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
            {State1, rax} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
            State1
        end,
        fun(State1) ->
            [
                ?_test(begin
                    {State2, r11} = ?BACKEND:get_array_element(State1, {free, {boxed, rax}}, 1),
                    ?assertEqual([r11], ?BACKEND:used_regs(State2)),
                    {State3, rax} = ?BACKEND:move_to_native_register(State2, {x_reg, 0}),
                    Dump = <<
                        "   0:	49 8b 46 58          	mov    0x58(%r14),%rax\n"
                        "   4:	4c 8b 58 06          	mov    0x6(%rax),%r11"
                    >>,
                    ?assertStream(x86_64, Dump, ?BACKEND:stream(State3))
                end),
                ?_test(begin
                    {State2, r11} = ?BACKEND:get_array_element(State1, {free, {boxed, rax}}, 1),
                    {State3, r11} = ?BACKEND:get_array_element(State2, {free, {boxed, r11}}, 2),
                    ?assertEqual([r11], ?BACKEND:used_regs(State3)),
                    Dump = <<
                        "   0:	49 8b 46 58          	mov    0x58(%r14),%rax\n"
                        "   4:	4c 8b 58 06          	mov    0x6(%rax),%r11\n"
                        "   8:	4d 8b 5b 0e          	mov    0xe(%r11),%r11"
                    >>,
                    ?assertStream(x86_64, Dump, ?BACKEND:stream(State3))
                end),
                ?_test(begin
                    State2 = lists:foldl(
                        fun(X, AccSt) ->
                            case ?BACKEND:available_regs(AccSt) of
                                [] ->
                                    AccSt;
                                _ ->
                                    {AccSt1, _} = ?BACKEND:move_to_native_register(
                                        AccSt, {x_reg, X}
                                    ),
                                    AccSt1
                            end
                        end,
                        State1,
                        lists:seq(1, 15)
                    ),
                    ?assertEqual([], ?BACKEND:available_regs(State2)),
                    Used = ?BACKEND:used_regs(State2),
                    {State3, rax} = ?BACKEND:get_array_element(State2, {free, {boxed, rax}}, 1),
                    ?assertEqual(Used, ?BACKEND:used_regs(State3)),
                    %% rax is not known to be x0 any more
                    State4 = ?BACKEND:free_native_registers(State3, [rax]),
                    {State5, rax} = ?BACKEND:move_to_native_register(State4, {x_reg, 0}),
                    Size = byte_size(?BACKEND:stream(State2)),
                    <<_:Size/binary, Code/binary>> = ?BACKEND:stream(State5),
                    Dump = <<
                        "   0:	48 8b 40 06          	mov    0x6(%rax),%rax\n"
                        "   4:	49 8b 46 58          	mov    0x58(%r14),%rax"
                    >>,
                    ?assertStream(x86_64, Dump, Code)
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
                    State1 = ?BACKEND:move_to_array_element(State0, {x_reg, 0}, r8, 2),
                    Stream = ?BACKEND:stream(State1),
                    Dump = <<
                        "   0:	49 8b 46 58          	mov    0x58(%r14),%rax\n"
                        "   4:	49 89 40 10          	mov    %rax,0x10(%r8)"
                    >>,
                    ?assertStream(x86_64, Dump, Stream)
                end),
                %% move_to_array_element/5: x_reg to reg[x+offset]
                ?_test(begin
                    State1 = ?BACKEND:move_to_array_element(State0, {x_reg, 0}, r8, 2, 1),
                    Stream = ?BACKEND:stream(State1),
                    Dump = <<
                        "   0:	49 8b 46 58          	mov    0x58(%r14),%rax\n"
                        "   4:	49 89 40 18          	mov    %rax,0x18(%r8)"
                    >>,
                    ?assertStream(x86_64, Dump, Stream)
                end)
            ]
        end}.

%% Two returns: what is after the test of bit 63 of the address is emitted once
return_to_caller_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    State1 = ?BACKEND:return_to_caller(State0),
    ?BACKEND:assert_all_native_free(State1),
    State2 = ?BACKEND:return_to_caller(State1),
    {[{Ref, BodyFun}], State3} = ?BACKEND:take_deferred_stubs(State2),
    State4 = BodyFun(?BACKEND:reset_regs_fresh(?BACKEND:add_label(State3, Ref))),
    Dump = <<
        "   0:	49 8b 86 e0 00 00 00 	mov    0xe0(%r14),%rax\n"
        "   7:	48 85 c0             	test   %rax,%rax\n"
        "   a:	0f 8c 14 00 00 00    	jl     0x24\n"
        "  10:	ff e0                	jmp    *%rax\n"
        "  12:	49 8b 86 e0 00 00 00 	mov    0xe0(%r14),%rax\n"
        "  19:	48 85 c0             	test   %rax,%rax\n"
        "  1c:	0f 8c 02 00 00 00    	jl     0x24\n"
        "  22:	ff e0                	jmp    *%rax\n"
        "  24:	50                   	push   %rax\n"
        "  25:	4d 89 66 18          	mov    %r12,0x18(%r14)\n"
        "  29:	4d 89 7e 50          	mov    %r15,0x50(%r14)\n"
        "  2d:	48 8b 83 18 03 00 00 	mov    0x318(%rbx),%rax\n"
        "  34:	ff d0                	call   *%rax\n"
        "  36:	41 5b                	pop    %r11\n"
        "  38:	a8 01                	test   $0x1,%al\n"
        "  3a:	74 0c                	je     0x48\n"
        "  3c:	4d 8b 66 18          	mov    0x18(%r14),%r12\n"
        "  40:	4d 8b 7e 50          	mov    0x50(%r14),%r15\n"
        "  44:	41 ff 65 08          	jmp    *0x8(%r13)\n"
        "  48:	c3                   	ret"
    >>,
    ?assertStream(x86_64, Dump, ?BACKEND:stream(?BACKEND:update_branches(State4))).

%% The garbage collector takes addresses that are not aligned for terms, and
%% jit_call_import reads the 4 bytes that are before
return_points_test() ->
    Calls = [
        {"call", fun(St) -> ?BACKEND:call_or_schedule_next(St, 1, 0) end},
        {"primitive", fun(St) ->
            ?BACKEND:call_primitive_with_cp(St, ?PRIM_APPLY, [ctx, jit_state, offset, 0, 0, 0])
        end},
        {"call_ext", fun(St) -> ?BACKEND:call_import(St, 3) end}
    ],
    [
        begin
            St0 = ?BACKEND:debugger(new_state()),
            St1 = lists:foldl(fun(_, St) -> ?BACKEND:debugger(St) end, St0, lists:seq(1, N)),
            Start = ?BACKEND:offset(St1),
            St2 = Call(St1),
            End = ?BACKEND:offset(St2),
            ?assertEqual({Name, N, 0}, {Name, N, End rem 4}),
            %% lea to the end, then what stores it to ctx->cp
            <<_:Start/binary, Lea:3/binary, Distance:32/little-signed, Rest/binary>> =
                ?BACKEND:stream(St2),
            ?assertEqual(<<16#48, 16#8D, 16#05>>, Lea),
            ?assertEqual(End, Start + 7 + Distance),
            case Name of
                "call_ext" ->
                    Size = byte_size(Rest),
                    <<_:(Size - 6)/binary, 16#FF, 16#25, Slot:32/little-signed>> = Rest,
                    ?assertEqual(
                        jit_constants:code_import_offset(?CONSTANTS_COUNTS, 8, 3) +
                            jit_constants:import_field_offset(call),
                        End + Slot
                    );
                _ ->
                    ok
            end
        end
     || {Name, Call} <- Calls, N <- lists:seq(0, 3)
    ].

%% Test set_continuation_to_label with unknown label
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
            "   0:	e9 ff ff ff ff       	jmp    0x4\n"
            "   5:	e9 14 00 00 00       	jmp    0x1e\n"
            "   a:	e9 f1 00 00 00       	jmp    0x100\n"
            "   f:	e9 ff ff ff ff       	jmp    0x13\n"
            "  14:	e9 ff ff ff ff       	jmp    0x18\n"
            "  19:	e9 ff ff ff ff       	jmp    0x1d\n"
            "  1e:	48 8d 05 db 00 00 00 	lea    0xdb(%rip),%rax        # 0x100\n"
            "  25:	49 89 45 08          	mov    %rax,0x8(%r13)\n"
            "  29:	4d 89 66 18          	mov    %r12,0x18(%r14)\n"
            "  2d:	4d 89 7e 50          	mov    %r15,0x50(%r14)\n"
            "  31:	ff a3 e8 00 00 00    	jmp    *0xe8(%rbx)"
        >>,
    ?assertStream(x86_64, Dump, Stream).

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
            "   0:	e9 ff ff ff ff       	jmp    0x4\n"
            "   5:	e9 14 00 00 00       	jmp    0x1e\n"
            "   a:	e9 f1 00 00 00       	jmp    0x100\n"
            "   f:	e9 ff ff ff ff       	jmp    0x13\n"
            "  14:	e9 ff ff ff ff       	jmp    0x18\n"
            "  19:	e9 ff ff ff ff       	jmp    0x1d\n"
            "  1e:	48 8d 05 db 00 00 00 	lea    0xdb(%rip),%rax        # 0x100\n"
            "  25:	49 89 45 08          	mov    %rax,0x8(%r13)\n"
            "  29:	4d 89 66 18          	mov    %r12,0x18(%r14)\n"
            "  2d:	4d 89 7e 50          	mov    %r15,0x50(%r14)\n"
            "  31:	ff a3 e8 00 00 00    	jmp    *0xe8(%rbx)"
        >>,
    ?assertStream(x86_64, Dump, Stream).

%% Loading the same x_reg twice should skip the second load
cached_load_same_xreg_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    {State1, rax} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
    {State2, rax} = ?BACKEND:move_to_native_register(State1, {x_reg, 0}),
    Stream = ?BACKEND:stream(State2),
    Dump =
        <<
            "   0:	49 8b 46 58          	mov    0x58(%r14),%rax"
        >>,
    ?assertStream(x86_64, Dump, Stream).

%% Loading a different x_reg should emit a load, loading same again should skip
cached_load_different_xreg_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    {State1, rax} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
    {State2, r11} = ?BACKEND:move_to_native_register(State1, {x_reg, 1}),
    {State3, r11} = ?BACKEND:move_to_native_register(State2, {x_reg, 1}),
    Stream = ?BACKEND:stream(State3),
    Dump =
        <<
            "   0:	49 8b 46 58          	mov    0x58(%r14),%rax\n"
            "   4:	4d 8b 5e 60          	mov    0x60(%r14),%r11"
        >>,
    ?assertStream(x86_64, Dump, Stream).

%% Loading cp twice should skip the second load
cached_load_cp_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    {State1, rax} = ?BACKEND:move_to_native_register(State0, cp),
    {State2, rax} = ?BACKEND:move_to_native_register(State1, cp),
    Stream = ?BACKEND:stream(State2),
    Dump =
        <<
            "   0:	49 8b 86 e0 00 00 00 	mov    0xe0(%r14),%rax"
        >>,
    ?assertStream(x86_64, Dump, Stream).

%% After freeing a register, cache is preserved so reload is elided
cached_load_after_free_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    {State1, rax} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
    State2 = ?BACKEND:free_native_registers(State1, [rax]),
    {State3, rax} = ?BACKEND:move_to_native_register(State2, {x_reg, 0}),
    Stream = ?BACKEND:stream(State3),
    Dump =
        <<
            "   0:	49 8b 46 58          	mov    0x58(%r14),%rax"
        >>,
    ?assertStream(x86_64, Dump, Stream).

%% After storing a large immediate to an x_reg, the temp register holding the
%% immediate is cached so a subsequent load of the same value skips the movabsq
cached_move_to_vm_large_imm_reuse_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    State1 = ?BACKEND:move_to_vm_register(State0, 16#100000000, {x_reg, 0}),
    {State2, rax} = ?BACKEND:move_to_native_register(State1, 16#100000000),
    Stream = ?BACKEND:stream(State2),
    Dump = <<
        "   0:	48 b8 00 00 00 00 01 	movabs $0x100000000,%rax\n"
        "   7:	00 00 00 \n"
        "   a:	49 89 46 58          	mov    %rax,0x58(%r14)"
    >>,
    ?assertStream(x86_64, Dump, Stream).

%% After copying an x_reg to another vm location, the temp register holding the
%% x_reg value is cached so a subsequent load of the same x_reg skips the mov
cached_move_to_vm_x_reg_reuse_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    State1 = ?BACKEND:move_to_vm_register(State0, {x_reg, 1}, {x_reg, 0}),
    {State2, rax} = ?BACKEND:move_to_native_register(State1, {x_reg, 1}),
    Stream = ?BACKEND:stream(State2),
    Dump = <<
        "   0:	49 8b 46 60          	mov    0x60(%r14),%rax\n"
        "   4:	49 89 46 58          	mov    %rax,0x58(%r14)"
    >>,
    ?assertStream(x86_64, Dump, Stream).

%% After copying a y_reg to an x_reg, the temp register holding the y_reg value
%% is cached so a subsequent load of the same y_reg skips the movs
cached_move_to_vm_y_reg_reuse_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    State1 = ?BACKEND:move_to_vm_register(State0, {y_reg, 0}, {x_reg, 0}),
    {State2, rax} = ?BACKEND:move_to_native_register(State1, {y_reg, 0}),
    Stream = ?BACKEND:stream(State2),
    Dump = <<
        "   0:	49 8b 07             	mov    (%r15),%rax\n"
        "   3:	49 89 46 58          	mov    %rax,0x58(%r14)"
    >>,
    ?assertStream(x86_64, Dump, Stream).

%% After storing an x_reg value to an array element, the temp register holding
%% the x_reg value is cached so a subsequent load of that x_reg skips the mov
cached_move_to_array_element_x_reg_reuse_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    State1 = ?BACKEND:move_to_array_element(State0, {x_reg, 0}, r11, 2),
    {State2, rax} = ?BACKEND:move_to_native_register(State1, {x_reg, 0}),
    Stream = ?BACKEND:stream(State2),
    Dump = <<
        "   0:	49 8b 46 58          	mov    0x58(%r14),%rax\n"
        "   4:	49 89 43 10          	mov    %rax,0x10(%r11)"
    >>,
    ?assertStream(x86_64, Dump, Stream).

%% After an if_block with a large-immediate condition, the temp register loaded
%% with that immediate is cached, so the block body can reuse it without emitting
%% a redundant movabsq
if_block_large_cond_reuse_imm_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    {State1, rax} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
    State2 = ?BACKEND:if_block(State1, {rax, '<', 16#100000000}, fun(BSt0) ->
        {BSt1, _Reg} = ?BACKEND:move_to_native_register(BSt0, 16#100000000),
        BSt1
    end),
    Stream = ?BACKEND:stream(State2),
    Dump = <<
        "   0:	49 8b 46 58          	mov    0x58(%r14),%rax\n"
        "   4:	49 bb 00 00 00 00 01 	movabs $0x100000000,%r11\n"
        "   b:	00 00 00 \n"
        "   e:	4c 39 d8             	cmp    %r11,%rax\n"
        "  11:	7d 00                	jge    0x13"
    >>,
    ?assertStream(x86_64, Dump, Stream).

float_op_fadd_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    {State1, Reg} = ?BACKEND:float_op(State0, ?PRIM_FADD, 1, 2, 3),
    ?assertEqual(rax, Reg),
    Stream = ?BACKEND:stream(State1),
    Dump = <<
        "   0:	4d 8b 5d 18          	mov    0x18(%r13),%r11\n"
        "   4:	f2 41 0f 10 43 08    	movsd  0x8(%r11),%xmm0\n"
        "   a:	f2 41 0f 10 4b 10    	movsd  0x10(%r11),%xmm1\n"
        "  10:	f2 0f 58 c1          	addsd  %xmm1,%xmm0\n"
        "  14:	f2 41 0f 11 43 18    	movsd  %xmm0,0x18(%r11)\n"
        "  1a:	66 48 0f 7e c0       	movq   %xmm0,%rax\n"
        "  1f:	49 bb 00 00 00 00 00 	movabs $0x7ff0000000000000,%r11\n"
        "  26:	00 f0 7f \n"
        "  29:	4c 21 d8             	and    %r11,%rax\n"
        "  2c:	4c 31 d8             	xor    %r11,%rax\n"
        "  2f:	0f 95 c0             	setne  %al"
    >>,
    ?assertStream(x86_64, Dump, Stream).

float_op_fdiv_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    {State1, Reg} = ?BACKEND:float_op(State0, ?PRIM_FDIV, 1, 2, 3),
    ?assertEqual(rax, Reg),
    Stream = ?BACKEND:stream(State1),
    Dump = <<
        "   0:	4d 8b 5d 18          	mov    0x18(%r13),%r11\n"
        "   4:	f2 41 0f 10 43 08    	movsd  0x8(%r11),%xmm0\n"
        "   a:	f2 41 0f 10 4b 10    	movsd  0x10(%r11),%xmm1\n"
        "  10:	f2 0f 5e c1          	divsd  %xmm1,%xmm0\n"
        "  14:	f2 41 0f 11 43 18    	movsd  %xmm0,0x18(%r11)\n"
        "  1a:	66 48 0f 7e c0       	movq   %xmm0,%rax\n"
        "  1f:	49 bb 00 00 00 00 00 	movabs $0x7ff0000000000000,%r11\n"
        "  26:	00 f0 7f \n"
        "  29:	4c 21 d8             	and    %r11,%rax\n"
        "  2c:	4c 31 d8             	xor    %r11,%rax\n"
        "  2f:	0f 95 c0             	setne  %al"
    >>,
    ?assertStream(x86_64, Dump, Stream).

%% The single-precision (FLOAT32) variant has no inline support and must fall
%% back to the C primitive.
float_op_float32_unsupported_test() ->
    State0 = ?BACKEND:new(
        ?JIT_VARIANT_PIC bor ?JIT_VARIANT_FLOAT32, jit_stream_binary, jit_stream_binary:new(0)
    ),
    ?assertEqual(false, ?BACKEND:supports_fp(State0)).

float_op_supported_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    ?assertEqual(true, ?BACKEND:supports_fp(State0)).

float_conv_int_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    {State1, IntReg} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
    State2 = ?BACKEND:float_conv_int(State1, IntReg, 1),
    Stream = ?BACKEND:stream(State2),
    Dump = <<
        "   0:	49 8b 46 58          	mov    0x58(%r14),%rax\n"
        "   4:	4d 8b 5d 18          	mov    0x18(%r13),%r11\n"
        "   8:	f2 48 0f 2a c0       	cvtsi2sd %rax,%xmm0\n"
        "   d:	f2 41 0f 11 43 08    	movsd  %xmm0,0x8(%r11)"
    >>,
    ?assertStream(x86_64, Dump, Stream).

float_conv_float_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    {State1, BoxedReg} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
    State2 = ?BACKEND:float_conv_float(State1, {free, BoxedReg}, 1),
    Stream = ?BACKEND:stream(State2),
    Dump = <<
        "   0:	49 8b 46 58          	mov    0x58(%r14),%rax\n"
        "   4:	48 83 e0 fc          	and    $0xfffffffffffffffc,%rax\n"
        "   8:	f2 0f 10 40 08       	movsd  0x8(%rax),%xmm0\n"
        "   d:	4d 8b 5d 18          	mov    0x18(%r13),%r11\n"
        "  11:	f2 41 0f 11 43 08    	movsd  %xmm0,0x8(%r11)"
    >>,
    ?assertStream(x86_64, Dump, Stream).

%% jit.erl-driven test: compile a minimal BEAM code chunk through the real
%% jit:compile/8 and assert on the emitted body. This exercises jit.erl's
%% opcode dispatch and register orchestration around the backend emit calls,
%% as opposed to the per-op emission tests above which call ?BACKEND directly.
%%
%% Chunk: OP_LABEL 1 ; OP_MOVE x0 x1 ; OP_TEST_HEAP 2 2 ; OP_INT_CALL_END.
%% The test_heap with Live = 2 keeps x1 observed (GC root walk), so the
%% move must be emitted. Compact-term encodings: literal 1 = 16#10,
%% literal 2 = 16#20, {x_reg,0} = 16#03, {x_reg,1} = 16#13.
jit_move_x0_x1_test() ->
    Chunk =
        <<16:32, 0:32, ?OP_MOVE:32, 1:32, 1:32, ?OP_LABEL, 16#10, ?OP_MOVE, 16#03, 16#13,
            ?OP_TEST_HEAP, 16#20, 16#20, ?OP_INT_CALL_END>>,
    Code = jit_tests_common:compile_chunk(?BACKEND, Chunk),
    %% OP_MOVE x0,x1 emits: mov 0x58(%r14),%rax ; mov %rax,0x60(%r14)
    %%   49 8b 46 58   mov 0x58(%r14),%rax   (load x[0])
    %%   49 89 46 60   mov %rax,0x60(%r14)   (store x[1])
    ?assertMatch(
        {_, _},
        binary:match(Code, <<16#49, 16#8B, 16#46, 16#58, 16#49, 16#89, 16#46, 16#60>>)
    ).

%% Same chunk without the test_heap: nothing observes x1 before int_call_end,
%% so jit_liveness marks the move dead and jit.erl emits no code for it.
jit_dead_move_skipped_test() ->
    Chunk =
        <<16:32, 0:32, ?OP_MOVE:32, 1:32, 1:32, ?OP_LABEL, 16#10, ?OP_MOVE, 16#03, 16#13,
            ?OP_INT_CALL_END>>,
    Code = jit_tests_common:compile_chunk(?BACKEND, Chunk),
    ?assertEqual(
        nomatch,
        binary:match(Code, <<16#48, 16#8B, 16#47, 16#58, 16#48, 16#89, 16#47, 16#60>>)
    ).

%% A compile-time float constant is stored into fr[1] as its raw IEEE-754
%% bits: load the bits, load the fr array base (ctx->fr), store.
move_float_to_fp_reg_test() ->
    State0 = ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
    State1 = ?BACKEND:move_float_to_fp_reg(State0, 4.0, 1),
    Stream = ?BACKEND:stream(State1),
    Dump = <<
        "   0:	48 b8 00 00 00 00 00 	movabs $0x4010000000000000,%rax\n"
        "   7:	00 10 40 \n"
        "   a:	4d 8b 5d 18          	mov    0x18(%r13),%r11\n"
        "   e:	49 89 43 08          	mov    %rax,0x8(%r11)"
    >>,
    ?assertStream(x86_64, Dump, Stream).

%% The gc_bif func pointer is resolved inline rather than via the
%% PRIM_GET_IMPORTED_GCBIF primitive call: an inline extended-register
%% emptiness check (calling PRIM_TRIM_LIVE_REGS only when non-empty) followed
%% by module->imported_funcs[Bif]->bif0_ptr loads.
move_imported_gcbif_to_native_register_test() ->
    State0 = ?BACKEND:set_constants_counts(
        ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)),
        ?CONSTANTS_COUNTS
    ),
    {State1, rax} = ?BACKEND:move_imported_gcbif_to_native_register(State0, 2, 5),
    Stream = ?BACKEND:stream(State1),
    Dump = <<
        "   0:	49 8d 86 f8 00 00 00 	lea    0xf8(%r14),%rax\n"
        "   7:	4c 8b 18             	mov    (%rax),%r11\n"
        "   a:	49 39 c3             	cmp    %rax,%r11\n"
        "   d:	74 0e                	je     0x1d\n"
        "   f:	50                   	push   %rax\n"
        "  10:	bf 02 00 00 00       	mov    $0x2,%edi\n"
        "  15:	48 8b 43 38          	mov    0x38(%rbx),%rax\n"
        "  19:	ff d0                	call   *%rax\n"
        "  1b:	41 5b                	pop    %r11\n"
        "  1d:	48 8b 05 64 40 ff ff 	mov    -0xbf9c(%rip),%rax        # 0xffffffffffff4088"
    >>,
    ?assertStream(x86_64, Dump, Stream).

%% jit.erl-driven test: OP_FMOVE of a float literal into fr[0] resolves the
%% literal at compile time and embeds its IEEE-754 bits as an immediate (no
%% PRIM_MODULE_LOAD_LITERAL call).
%%
%% Chunk: OP_LABEL 1 ; OP_FMOVE literal[1] fr[0] ; OP_INT_CALL_END.
%% fmove encoding: extended-literal tag 16#47, literal 1 = 16#10,
%% extended-fp-register tag 16#27, fr 0 = 16#00.
jit_fmove_literal_test() ->
    Chunk =
        <<16:32, 0:32, ?OP_FMOVE:32, 1:32, 1:32, ?OP_LABEL, 16#10, ?OP_FMOVE, 16#47, 16#10, 16#27,
            16#00, ?OP_INT_CALL_END>>,
    Code = jit_tests_common:compile_chunk(
        ?BACKEND,
        Chunk,
        fun(_) -> undefined end,
        %% LiteralResolver
        fun(1) -> 4.0 end,
        fun(_) -> any end,
        fun(_) -> undefined end,
        fun(_) -> false end
    ),
    %% movabs $0x4010000000000000 (the bits of 4.0) must appear; its 8-byte
    %% little-endian immediate is distinctive.
    ?assertMatch(
        {_, _},
        binary:match(Code, <<0, 0, 0, 0, 0, 0, 16#10, 16#40>>)
    ).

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
                    "   0:	49 8b 46 58          	mov    0x58(%r14),%rax\n"
                    "   4:	4c 8b 98 00 20 00 00 	mov    0x2000(%rax),%r11"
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
                    "   0:	49 8b 46 58          	mov    0x58(%r14),%rax\n"
                    "   4:	4c 8b 98 00 20 00 00 	mov    0x2000(%rax),%r11\n"
                    "   b:	4d 89 5e 60          	mov    %r11,0x60(%r14)"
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
                    "   0:	49 8b 46 58          	mov    0x58(%r14),%rax\n"
                    "   4:	4c 8b 98 00 20 00 00 	mov    0x2000(%rax),%r11\n"
                    "   b:	4d 89 5f 08          	mov    %r11,0x8(%r15)"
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
                    "   0:	49 8b 46 58          	mov    0x58(%r14),%rax\n"
                    "   4:	4d 8b 5e 60          	mov    0x60(%r14),%r11\n"
                    "   8:	4c 89 98 00 20 00 00 	mov    %r11,0x2000(%rax)"
                >>
            )
        end},
        {"move_to_native_register from a deep y register", fun() ->
            State0 = large_operand_state(),
            {State2, _Reg} = ?BACKEND:move_to_native_register(State0, {y_reg, 200}),
            large_operand_dump(State2, <<"   0:	49 8b 87 40 06 00 00 	mov    0x640(%r15),%rax">>)
        end},
        {"move_to_vm_register to a deep y register", fun() ->
            State0 = large_operand_state(),
            {State1, Reg} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
            State2 = ?BACKEND:move_to_vm_register(State1, Reg, {y_reg, 200}),
            large_operand_dump(
                State2,
                <<
                    "   0:	49 8b 46 58          	mov    0x58(%r14),%rax\n"
                    "   4:	49 89 87 40 06 00 00 	mov    %rax,0x640(%r15)"
                >>
            )
        end},
        {"move_to_vm_register of a large immediate", fun() ->
            State0 = large_operand_state(),
            State2 = ?BACKEND:move_to_vm_register(State0, 16#12345678, {x_reg, 1}),
            large_operand_dump(
                State2, <<"   0:	49 c7 46 60 78 56 34 	movq   $0x12345678,0x60(%r14)\n   7:	12 ">>
            )
        end},
        {"and_ with a mask needing a literal", fun() ->
            State0 = large_operand_state(),
            {State1, Reg} = ?BACKEND:move_to_native_register(State0, {x_reg, 0}),
            {State2, _} = ?BACKEND:and_(State1, {free, Reg}, 16#12345),
            large_operand_dump(
                State2,
                <<
                    "   0:	49 8b 46 58          	mov    0x58(%r14),%rax\n"
                    "   4:	25 45 23 01 00       	and    $0x12345,%eax"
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
                    "   0:	49 8b 46 58          	mov    0x58(%r14),%rax\n"
                    "   4:	48 0d 45 23 01 00    	or     $0x12345,%rax"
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
                    "   0:	49 8b 46 58          	mov    0x58(%r14),%rax\n"
                    "   4:	48 35 45 23 01 00    	xor    $0x12345,%rax"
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
                    "   0:	49 8b 46 58          	mov    0x58(%r14),%rax\n"
                    "   4:	48 69 c0 39 30 00 00 	imul   $0x3039,%rax,%rax"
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
                    "   0:	49 8b 46 58          	mov    0x58(%r14),%rax\n"
                    "   4:	48 3d 78 56 34 12    	cmp    $0x12345678,%rax\n"
                    "   a:	75 05                	jne    0x11\n"
                    "   c:	49 83 66 60 00       	andq   $0x0,0x60(%r14)"
                >>
            )
        end}
    ].

large_operand_state() ->
    ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_binary, jit_stream_binary:new(0)).

large_operand_dump(State, Dump) ->
    ?assertStream(x86_64, Dump, ?BACKEND:stream(?BACKEND:flush(State))).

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
                    "   0:	49 8b 46 58          	mov    0x58(%r14),%rax\n"
                    "   4:	48 8b 80 00 20 00 00 	mov    0x2000(%rax),%rax"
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
                    "   0:	49 8b 46 58          	mov    0x58(%r14),%rax\n"
                    "   4:	48 c7 80 00 20 00 00 	movq   $0x2a,0x2000(%rax)\n"
                    "   b:	2a 00 00 00 "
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
                "   0:	50                   	push   %rax\n"
                "   1:	49 8b 7e 58          	mov    0x58(%r14),%rdi\n"
                "   5:	49 8b 76 60          	mov    0x60(%r14),%rsi\n"
                "   9:	49 8b 56 68          	mov    0x68(%r14),%rdx\n"
                "   d:	b9 03 00 00 00       	mov    $0x3,%ecx\n"
                "  12:	4d 89 66 18          	mov    %r12,0x18(%r14)\n"
                "  16:	4d 89 7e 50          	mov    %r15,0x50(%r14)\n"
                "  1a:	48 8b 83 70 03 00 00 	mov    0x370(%rbx),%rax\n"
                "  21:	ff d0                	call   *%rax\n"
                "  23:	41 5b                	pop    %r11\n"
                "  25:	4d 8b 66 18          	mov    0x18(%r14),%r12\n"
                "  29:	4d 8b 7e 50          	mov    0x50(%r14),%r15\n"
                "  2d:	48 85 c0             	test   %rax,%rax\n"
                "  30:	0f 84 33 00 00 00    	je     0x69\n"
                "  36:	49 89 07             	mov    %rax,(%r15)\n"
                "  39:	4d 89 66 18          	mov    %r12,0x18(%r14)\n"
                "  3d:	4d 89 7e 50          	mov    %r15,0x50(%r14)\n"
                "  41:	ff 63 50             	jmp    *0x50(%rbx)\n"
                "  44:	50                   	push   %rax\n"
                "  45:	4d 89 66 18          	mov    %r12,0x18(%r14)\n"
                "  49:	4d 89 7e 50          	mov    %r15,0x50(%r14)\n"
                "  4d:	48 8b 83 18 03 00 00 	mov    0x318(%rbx),%rax\n"
                "  54:	ff d0                	call   *%rax\n"
                "  56:	41 5b                	pop    %r11\n"
                "  58:	a8 01                	test   $0x1,%al\n"
                "  5a:	74 0c                	je     0x68\n"
                "  5c:	4d 8b 66 18          	mov    0x18(%r14),%r12\n"
                "  60:	4d 8b 7e 50          	mov    0x50(%r14),%r15\n"
                "  64:	41 ff 65 08          	jmp    *0x8(%r13)\n"
                "  68:	c3                   	ret\n"
                "  69:	b8 4d 01 00 00       	mov    $0x14d,%eax\n"
                "  6e:	4c 8d 1d 6b fe ff ff 	lea    -0x195(%rip),%r11\n"
                "  75:	4c 01 d8             	add    %r11,%rax\n"
                "  78:	48 89 c7             	mov    %rax,%rdi\n"
                "  7b:	4d 89 66 18          	mov    %r12,0x18(%r14)\n"
                "  7f:	4d 89 7e 50          	mov    %r15,0x50(%r14)\n"
                "  83:	ff 63 30             	jmp    *0x30(%rbx)"
            >>,
            ?assertStream(x86_64, Dump, Stream)
        end},
        {"M#{K := V}", fun() ->
            Stream = jit_tests_common:compile_opcodes(?BACKEND, ?PUT_MAP_EXACT_ONE_OPCODES),
            Dump = <<
                "   0:	50                   	push   %rax\n"
                "   1:	49 8b 7e 58          	mov    0x58(%r14),%rdi\n"
                "   5:	49 8b 76 60          	mov    0x60(%r14),%rsi\n"
                "   9:	49 8b 56 68          	mov    0x68(%r14),%rdx\n"
                "   d:	b9 03 00 00 00       	mov    $0x3,%ecx\n"
                "  12:	4d 89 66 18          	mov    %r12,0x18(%r14)\n"
                "  16:	4d 89 7e 50          	mov    %r15,0x50(%r14)\n"
                "  1a:	48 8b 83 78 03 00 00 	mov    0x378(%rbx),%rax\n"
                "  21:	ff d0                	call   *%rax\n"
                "  23:	41 5b                	pop    %r11\n"
                "  25:	4d 8b 66 18          	mov    0x18(%r14),%r12\n"
                "  29:	4d 8b 7e 50          	mov    0x50(%r14),%r15\n"
                "  2d:	a8 01                	test   $0x1,%al\n"
                "  2f:	0f 84 1c 00 00 00    	je     0x51\n"
                "  35:	48 83 f8 03          	cmp    $0x3,%rax\n"
                "  39:	0f 84 45 00 00 00    	je     0x84\n"
                "  3f:	48 8d 3d f9 ff ff ff 	lea    -0x7(%rip),%rdi\n"
                "  46:	4d 89 66 18          	mov    %r12,0x18(%r14)\n"
                "  4a:	4d 89 7e 50          	mov    %r15,0x50(%r14)\n"
                "  4e:	ff 63 30             	jmp    *0x30(%rbx)\n"
                "  51:	49 89 07             	mov    %rax,(%r15)\n"
                "  54:	4d 89 66 18          	mov    %r12,0x18(%r14)\n"
                "  58:	4d 89 7e 50          	mov    %r15,0x50(%r14)\n"
                "  5c:	ff 63 50             	jmp    *0x50(%rbx)\n"
                "  5f:	50                   	push   %rax\n"
                "  60:	4d 89 66 18          	mov    %r12,0x18(%r14)\n"
                "  64:	4d 89 7e 50          	mov    %r15,0x50(%r14)\n"
                "  68:	48 8b 83 18 03 00 00 	mov    0x318(%rbx),%rax\n"
                "  6f:	ff d0                	call   *%rax\n"
                "  71:	41 5b                	pop    %r11\n"
                "  73:	a8 01                	test   $0x1,%al\n"
                "  75:	74 0c                	je     0x83\n"
                "  77:	4d 8b 66 18          	mov    0x18(%r14),%r12\n"
                "  7b:	4d 8b 7e 50          	mov    0x50(%r14),%r15\n"
                "  7f:	41 ff 65 08          	jmp    *0x8(%r13)\n"
                "  83:	c3                   	ret\n"
                "  84:	b8 55 01 00 00       	mov    $0x155,%eax\n"
                "  89:	4c 8d 1d 50 fe ff ff 	lea    -0x1b0(%rip),%r11\n"
                "  90:	4c 01 d8             	add    %r11,%rax\n"
                "  93:	48 89 c7             	mov    %rax,%rdi\n"
                "  96:	be 0b 01 00 00       	mov    $0x10b,%esi\n"
                "  9b:	4d 89 66 18          	mov    %r12,0x18(%r14)\n"
                "  9f:	4d 89 7e 50          	mov    %r15,0x50(%r14)\n"
                "  a3:	ff 23                	jmp    *(%rbx)"
            >>,
            ?assertStream(x86_64, Dump, Stream)
        end},
        {"M#{K := V} in a guard", fun() ->
            Stream = jit_tests_common:compile_opcodes(
                ?BACKEND, ?PUT_MAP_EXACT_ONE_GUARD_OPCODES
            ),
            Dump = <<
                "   0:	50                   	push   %rax\n"
                "   1:	49 8b 7e 58          	mov    0x58(%r14),%rdi\n"
                "   5:	49 8b 76 60          	mov    0x60(%r14),%rsi\n"
                "   9:	49 8b 56 68          	mov    0x68(%r14),%rdx\n"
                "   d:	b9 03 00 00 00       	mov    $0x3,%ecx\n"
                "  12:	4d 89 66 18          	mov    %r12,0x18(%r14)\n"
                "  16:	4d 89 7e 50          	mov    %r15,0x50(%r14)\n"
                "  1a:	48 8b 83 78 03 00 00 	mov    0x378(%rbx),%rax\n"
                "  21:	ff d0                	call   *%rax\n"
                "  23:	41 5b                	pop    %r11\n"
                "  25:	4d 8b 66 18          	mov    0x18(%r14),%r12\n"
                "  29:	4d 8b 7e 50          	mov    0x50(%r14),%r15\n"
                "  2d:	a8 01                	test   $0x1,%al\n"
                "  2f:	0f 84 18 00 00 00    	je     0x4d\n"
                "  35:	48 83 f8 03          	cmp    $0x3,%rax\n"
                "  39:	74 c5                	je     0x0\n"
                "  3b:	48 8d 3d f9 ff ff ff 	lea    -0x7(%rip),%rdi\n"
                "  42:	4d 89 66 18          	mov    %r12,0x18(%r14)\n"
                "  46:	4d 89 7e 50          	mov    %r15,0x50(%r14)\n"
                "  4a:	ff 63 30             	jmp    *0x30(%rbx)\n"
                "  4d:	49 89 07             	mov    %rax,(%r15)\n"
                "  50:	4d 89 66 18          	mov    %r12,0x18(%r14)\n"
                "  54:	4d 89 7e 50          	mov    %r15,0x50(%r14)\n"
                "  58:	ff 63 50             	jmp    *0x50(%rbx)\n"
                "  5b:	50                   	push   %rax\n"
                "  5c:	4d 89 66 18          	mov    %r12,0x18(%r14)\n"
                "  60:	4d 89 7e 50          	mov    %r15,0x50(%r14)\n"
                "  64:	48 8b 83 18 03 00 00 	mov    0x318(%rbx),%rax\n"
                "  6b:	ff d0                	call   *%rax\n"
                "  6d:	41 5b                	pop    %r11\n"
                "  6f:	a8 01                	test   $0x1,%al\n"
                "  71:	74 0c                	je     0x7f\n"
                "  73:	4d 8b 66 18          	mov    0x18(%r14),%r12\n"
                "  77:	4d 8b 7e 50          	mov    0x50(%r14),%r15\n"
                "  7b:	41 ff 65 08          	jmp    *0x8(%r13)\n"
                "  7f:	c3                   	ret"
            >>,
            ?assertStream(x86_64, Dump, Stream)
        end}
    ].

load_literal_test_() ->
    [
        {"two literals", fun() ->
            Stream = jit_tests_common:compile_opcodes(?BACKEND, ?LOAD_LITERALS_OPCODES),
            Dump = <<
                "   0:	48 8b 05 39 43 ff ff 	mov    -0xbcc7(%rip),%rax        # 0xffffffffffff4340\n"
                "   7:	48 85 c0             	test   %rax,%rax\n"
                "   a:	0f 84 80 00 00 00    	je     0x90\n"
                "  10:	49 89 07             	mov    %rax,(%r15)\n"
                "  13:	48 8b 05 2e 43 ff ff 	mov    -0xbcd2(%rip),%rax        # 0xffffffffffff4348\n"
                "  1a:	48 85 c0             	test   %rax,%rax\n"
                "  1d:	0f 84 7c 00 00 00    	je     0x9f\n"
                "  23:	49 89 47 08          	mov    %rax,0x8(%r15)\n"
                "  27:	4d 89 66 18          	mov    %r12,0x18(%r14)\n"
                "  2b:	4d 89 7e 50          	mov    %r15,0x50(%r14)\n"
                "  2f:	ff 63 50             	jmp    *0x50(%rbx)\n"
                "  32:	50                   	push   %rax\n"
                "  33:	4d 89 66 18          	mov    %r12,0x18(%r14)\n"
                "  37:	4d 89 7e 50          	mov    %r15,0x50(%r14)\n"
                "  3b:	48 8b 83 18 03 00 00 	mov    0x318(%rbx),%rax\n"
                "  42:	ff d0                	call   *%rax\n"
                "  44:	41 5b                	pop    %r11\n"
                "  46:	a8 01                	test   $0x1,%al\n"
                "  48:	74 0c                	je     0x56\n"
                "  4a:	4d 8b 66 18          	mov    0x18(%r14),%r12\n"
                "  4e:	4d 8b 7e 50          	mov    0x50(%r14),%r15\n"
                "  52:	41 ff 65 08          	jmp    *0x8(%r13)\n"
                "  56:	c3                   	ret\n"
                "  57:	41 53                	push   %r11\n"
                "  59:	51                   	push   %rcx\n"
                "  5a:	41 50                	push   %r8\n"
                "  5c:	41 51                	push   %r9\n"
                "  5e:	41 52                	push   %r10\n"
                "  60:	52                   	push   %rdx\n"
                "  61:	56                   	push   %rsi\n"
                "  62:	57                   	push   %rdi\n"
                "  63:	48 8b 3d 4e fe ff ff 	mov    -0x1b2(%rip),%rdi        # 0xfffffffffffffeb8\n"
                "  6a:	48 89 c6             	mov    %rax,%rsi\n"
                "  6d:	4d 89 66 18          	mov    %r12,0x18(%r14)\n"
                "  71:	4d 89 7e 50          	mov    %r15,0x50(%r14)\n"
                "  75:	48 8b 43 70          	mov    0x70(%rbx),%rax\n"
                "  79:	ff d0                	call   *%rax\n"
                "  7b:	5f                   	pop    %rdi\n"
                "  7c:	5e                   	pop    %rsi\n"
                "  7d:	5a                   	pop    %rdx\n"
                "  7e:	41 5a                	pop    %r10\n"
                "  80:	41 59                	pop    %r9\n"
                "  82:	41 58                	pop    %r8\n"
                "  84:	59                   	pop    %rcx\n"
                "  85:	4d 8b 66 18          	mov    0x18(%r14),%r12\n"
                "  89:	4d 8b 7e 50          	mov    0x50(%r14),%r15\n"
                "  8d:	41 5b                	pop    %r11\n"
                "  8f:	c3                   	ret\n"
                "  90:	b8 01 00 00 00       	mov    $0x1,%eax\n"
                "  95:	e8 bd ff ff ff       	call   0x57\n"
                "  9a:	e9 71 ff ff ff       	jmp    0x10\n"
                "  9f:	b8 02 00 00 00       	mov    $0x2,%eax\n"
                "  a4:	e8 ae ff ff ff       	call   0x57\n"
                "  a9:	e9 75 ff ff ff       	jmp    0x23"
            >>,
            ?assertStream(x86_64, Dump, Stream)
        end},
        {"literals in use", fun() ->
            Stream = jit_tests_common:compile_opcodes(?BACKEND, ?LOAD_LIVE_LITERALS_OPCODES),
            Dump = <<
                "   0:	48 8b 05 39 43 ff ff 	mov    -0xbcc7(%rip),%rax        # 0xffffffffffff4340\n"
                "   7:	48 85 c0             	test   %rax,%rax\n"
                "   a:	0f 84 bc 00 00 00    	je     0xcc\n"
                "  10:	4c 8b 1d 31 43 ff ff 	mov    -0xbccf(%rip),%r11        # 0xffffffffffff4348\n"
                "  17:	4d 85 db             	test   %r11,%r11\n"
                "  1a:	0f 84 f5 00 00 00    	je     0x115\n"
                "  20:	4c 8b 15 29 43 ff ff 	mov    -0xbcd7(%rip),%r10        # 0xffffffffffff4350\n"
                "  27:	4d 85 d2             	test   %r10,%r10\n"
                "  2a:	0f 84 2f 01 00 00    	je     0x15f\n"
                "  30:	50                   	push   %rax\n"
                "  31:	48 89 c7             	mov    %rax,%rdi\n"
                "  34:	4c 89 de             	mov    %r11,%rsi\n"
                "  37:	4c 89 d2             	mov    %r10,%rdx\n"
                "  3a:	31 c9                	xor    %ecx,%ecx\n"
                "  3c:	4d 89 66 18          	mov    %r12,0x18(%r14)\n"
                "  40:	4d 89 7e 50          	mov    %r15,0x50(%r14)\n"
                "  44:	48 8b 83 70 03 00 00 	mov    0x370(%rbx),%rax\n"
                "  4b:	ff d0                	call   *%rax\n"
                "  4d:	41 5b                	pop    %r11\n"
                "  4f:	4d 8b 66 18          	mov    0x18(%r14),%r12\n"
                "  53:	4d 8b 7e 50          	mov    0x50(%r14),%r15\n"
                "  57:	48 85 c0             	test   %rax,%rax\n"
                "  5a:	0f 84 0f 01 00 00    	je     0x16f\n"
                "  60:	49 89 07             	mov    %rax,(%r15)\n"
                "  63:	4d 89 66 18          	mov    %r12,0x18(%r14)\n"
                "  67:	4d 89 7e 50          	mov    %r15,0x50(%r14)\n"
                "  6b:	ff 63 50             	jmp    *0x50(%rbx)\n"
                "  6e:	50                   	push   %rax\n"
                "  6f:	4d 89 66 18          	mov    %r12,0x18(%r14)\n"
                "  73:	4d 89 7e 50          	mov    %r15,0x50(%r14)\n"
                "  77:	48 8b 83 18 03 00 00 	mov    0x318(%rbx),%rax\n"
                "  7e:	ff d0                	call   *%rax\n"
                "  80:	41 5b                	pop    %r11\n"
                "  82:	a8 01                	test   $0x1,%al\n"
                "  84:	74 0c                	je     0x92\n"
                "  86:	4d 8b 66 18          	mov    0x18(%r14),%r12\n"
                "  8a:	4d 8b 7e 50          	mov    0x50(%r14),%r15\n"
                "  8e:	41 ff 65 08          	jmp    *0x8(%r13)\n"
                "  92:	c3                   	ret\n"
                "  93:	41 53                	push   %r11\n"
                "  95:	51                   	push   %rcx\n"
                "  96:	41 50                	push   %r8\n"
                "  98:	41 51                	push   %r9\n"
                "  9a:	41 52                	push   %r10\n"
                "  9c:	52                   	push   %rdx\n"
                "  9d:	56                   	push   %rsi\n"
                "  9e:	57                   	push   %rdi\n"
                "  9f:	48 8b 3d 12 fe ff ff 	mov    -0x1ee(%rip),%rdi\n"
                "  a6:	48 89 c6             	mov    %rax,%rsi\n"
                "  a9:	4d 89 66 18          	mov    %r12,0x18(%r14)\n"
                "  ad:	4d 89 7e 50          	mov    %r15,0x50(%r14)\n"
                "  b1:	48 8b 43 70          	mov    0x70(%rbx),%rax\n"
                "  b5:	ff d0                	call   *%rax\n"
                "  b7:	5f                   	pop    %rdi\n"
                "  b8:	5e                   	pop    %rsi\n"
                "  b9:	5a                   	pop    %rdx\n"
                "  ba:	41 5a                	pop    %r10\n"
                "  bc:	41 59                	pop    %r9\n"
                "  be:	41 58                	pop    %r8\n"
                "  c0:	59                   	pop    %rcx\n"
                "  c1:	4d 8b 66 18          	mov    0x18(%r14),%r12\n"
                "  c5:	4d 8b 7e 50          	mov    0x50(%r14),%r15\n"
                "  c9:	41 5b                	pop    %r11\n"
                "  cb:	c3                   	ret\n"
                "  cc:	b8 01 00 00 00       	mov    $0x1,%eax\n"
                "  d1:	e8 bd ff ff ff       	call   0x93\n"
                "  d6:	e9 35 ff ff ff       	jmp    0x10\n"
                "  db:	41 52                	push   %r10\n"
                "  dd:	51                   	push   %rcx\n"
                "  de:	41 50                	push   %r8\n"
                "  e0:	41 51                	push   %r9\n"
                "  e2:	50                   	push   %rax\n"
                "  e3:	52                   	push   %rdx\n"
                "  e4:	56                   	push   %rsi\n"
                "  e5:	57                   	push   %rdi\n"
                "  e6:	48 8b 3d cb fd ff ff 	mov    -0x235(%rip),%rdi\n"
                "  ed:	4c 89 de             	mov    %r11,%rsi\n"
                "  f0:	4d 89 66 18          	mov    %r12,0x18(%r14)\n"
                "  f4:	4d 89 7e 50          	mov    %r15,0x50(%r14)\n"
                "  f8:	48 8b 43 70          	mov    0x70(%rbx),%rax\n"
                "  fc:	ff d0                	call   *%rax\n"
                "  fe:	49 89 c3             	mov    %rax,%r11\n"
                " 101:	5f                   	pop    %rdi\n"
                " 102:	5e                   	pop    %rsi\n"
                " 103:	5a                   	pop    %rdx\n"
                " 104:	58                   	pop    %rax\n"
                " 105:	41 59                	pop    %r9\n"
                " 107:	41 58                	pop    %r8\n"
                " 109:	59                   	pop    %rcx\n"
                " 10a:	4d 8b 66 18          	mov    0x18(%r14),%r12\n"
                " 10e:	4d 8b 7e 50          	mov    0x50(%r14),%r15\n"
                " 112:	41 5a                	pop    %r10\n"
                " 114:	c3                   	ret\n"
                " 115:	41 bb 02 00 00 00    	mov    $0x2,%r11d\n"
                " 11b:	e8 bb ff ff ff       	call   0xdb\n"
                " 120:	e9 fb fe ff ff       	jmp    0x20\n"
                " 125:	41 53                	push   %r11\n"
                " 127:	51                   	push   %rcx\n"
                " 128:	41 50                	push   %r8\n"
                " 12a:	41 51                	push   %r9\n"
                " 12c:	50                   	push   %rax\n"
                " 12d:	52                   	push   %rdx\n"
                " 12e:	56                   	push   %rsi\n"
                " 12f:	57                   	push   %rdi\n"
                " 130:	48 8b 3d 81 fd ff ff 	mov    -0x27f(%rip),%rdi\n"
                " 137:	4c 89 d6             	mov    %r10,%rsi\n"
                " 13a:	4d 89 66 18          	mov    %r12,0x18(%r14)\n"
                " 13e:	4d 89 7e 50          	mov    %r15,0x50(%r14)\n"
                " 142:	48 8b 43 70          	mov    0x70(%rbx),%rax\n"
                " 146:	ff d0                	call   *%rax\n"
                " 148:	49 89 c2             	mov    %rax,%r10\n"
                " 14b:	5f                   	pop    %rdi\n"
                " 14c:	5e                   	pop    %rsi\n"
                " 14d:	5a                   	pop    %rdx\n"
                " 14e:	58                   	pop    %rax\n"
                " 14f:	41 59                	pop    %r9\n"
                " 151:	41 58                	pop    %r8\n"
                " 153:	59                   	pop    %rcx\n"
                " 154:	4d 8b 66 18          	mov    0x18(%r14),%r12\n"
                " 158:	4d 8b 7e 50          	mov    0x50(%r14),%r15\n"
                " 15c:	41 5b                	pop    %r11\n"
                " 15e:	c3                   	ret\n"
                " 15f:	41 ba 03 00 00 00    	mov    $0x3,%r10d\n"
                " 165:	e8 bb ff ff ff       	call   0x125\n"
                " 16a:	e9 c1 fe ff ff       	jmp    0x30\n"
                " 16f:	b8 77 01 00 00       	mov    $0x177,%eax\n"
                " 174:	4c 8d 1d 65 fd ff ff 	lea    -0x29b(%rip),%r11\n"
                " 17b:	4c 01 d8             	add    %r11,%rax\n"
                " 17e:	48 89 c7             	mov    %rax,%rdi\n"
                " 181:	4d 89 66 18          	mov    %r12,0x18(%r14)\n"
                " 185:	4d 89 7e 50          	mov    %r15,0x50(%r14)\n"
                " 189:	ff 63 30             	jmp    *0x30(%rbx)"
            >>,
            ?assertStream(x86_64, Dump, Stream)
        end},
        {"far literal", fun() ->
            Stream = jit_tests_common:compile_opcodes(?BACKEND, ?LOAD_FAR_LITERAL_OPCODES),
            Dump = <<
                "   0:	48 8b 05 71 df ff ff 	mov    -0x208f(%rip),%rax        # 0xffffffffffffdf78\n"
                "   7:	48 85 c0             	test   %rax,%rax\n"
                "   a:	0f 84 6c 00 00 00    	je     0x7c\n"
                "  10:	49 89 07             	mov    %rax,(%r15)\n"
                "  13:	4d 89 66 18          	mov    %r12,0x18(%r14)\n"
                "  17:	4d 89 7e 50          	mov    %r15,0x50(%r14)\n"
                "  1b:	ff 63 50             	jmp    *0x50(%rbx)\n"
                "  1e:	50                   	push   %rax\n"
                "  1f:	4d 89 66 18          	mov    %r12,0x18(%r14)\n"
                "  23:	4d 89 7e 50          	mov    %r15,0x50(%r14)\n"
                "  27:	48 8b 83 18 03 00 00 	mov    0x318(%rbx),%rax\n"
                "  2e:	ff d0                	call   *%rax\n"
                "  30:	41 5b                	pop    %r11\n"
                "  32:	a8 01                	test   $0x1,%al\n"
                "  34:	74 0c                	je     0x42\n"
                "  36:	4d 8b 66 18          	mov    0x18(%r14),%r12\n"
                "  3a:	4d 8b 7e 50          	mov    0x50(%r14),%r15\n"
                "  3e:	41 ff 65 08          	jmp    *0x8(%r13)\n"
                "  42:	c3                   	ret\n"
                "  43:	41 53                	push   %r11\n"
                "  45:	51                   	push   %rcx\n"
                "  46:	41 50                	push   %r8\n"
                "  48:	41 51                	push   %r9\n"
                "  4a:	41 52                	push   %r10\n"
                "  4c:	52                   	push   %rdx\n"
                "  4d:	56                   	push   %rsi\n"
                "  4e:	57                   	push   %rdi\n"
                "  4f:	48 8b 3d 62 fe ff ff 	mov    -0x19e(%rip),%rdi        # 0xfffffffffffffeb8\n"
                "  56:	48 89 c6             	mov    %rax,%rsi\n"
                "  59:	4d 89 66 18          	mov    %r12,0x18(%r14)\n"
                "  5d:	4d 89 7e 50          	mov    %r15,0x50(%r14)\n"
                "  61:	48 8b 43 70          	mov    0x70(%rbx),%rax\n"
                "  65:	ff d0                	call   *%rax\n"
                "  67:	5f                   	pop    %rdi\n"
                "  68:	5e                   	pop    %rsi\n"
                "  69:	5a                   	pop    %rdx\n"
                "  6a:	41 5a                	pop    %r10\n"
                "  6c:	41 59                	pop    %r9\n"
                "  6e:	41 58                	pop    %r8\n"
                "  70:	59                   	pop    %rcx\n"
                "  71:	4d 8b 66 18          	mov    0x18(%r14),%r12\n"
                "  75:	4d 8b 7e 50          	mov    0x50(%r14),%r15\n"
                "  79:	41 5b                	pop    %r11\n"
                "  7b:	c3                   	ret\n"
                "  7c:	b8 88 13 00 00       	mov    $0x1388,%eax\n"
                "  81:	e8 bd ff ff ff       	call   0x43\n"
                "  86:	eb 88                	jmp    0x10"
            >>,
            ?assertStream(x86_64, Dump, Stream)
        end}
    ].

%% The constants end 40 bytes before the code: with ?CONSTANTS_COUNTS, that are
%% 88 bytes of atoms, 30 functions and 6000 literals, they start at -49328.
module_constants_test_() ->
    [
        {"atom", fun() ->
            Dump = <<
                "   0:	8b 05 56 3f ff ff    	mov    -0xc0aa(%rip),%eax        # 0xffffffffffff3f5c"
            >>,
            ?assertStream(x86_64, Dump, constant_code(get_module_atom_term, 3, 0))
        end},
        {"imported BIF", fun() ->
            Dump = <<
                "   0:	48 8b 05 31 40 ff ff 	mov    -0xbfcf(%rip),%rax        # 0xffffffffffff4038"
            >>,
            ?assertStream(
                x86_64, Dump, constant_code(move_imported_bif_to_native_register, 3, 0)
            )
        end}
        | [
            {
                lists:flatten(io_lib:format("address of ~s ~p at ~p", [Function, Index, PC])),
                fun() ->
                    ?assertEqual(
                        Offset - 49328, decode_load(constant_code(Function, Index, PC), PC)
                    )
                end
            }
         || {Function, Index, Offset} <- [
                {get_module_atom_term, 1, 4},
                {get_module_atom_term, 20, 80},
                {move_imported_bif_to_native_register, 0, 88 + 24},
                {move_imported_bif_to_native_register, 29, 88 + 29 * 40 + 24}
            ],
            PC <- [0, 1, 4095, 4096, 100000000]
        ]
    ].

constant_code(Function, Index, PC) ->
    State0 = ?BACKEND:set_constants_counts(
        ?BACKEND:new(?JIT_VARIANT_PIC, jit_stream_offset_mock, jit_stream_offset_mock:new(0)),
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
decode_load(<<16#8B, 0:2, _:3, 5:3, Rel:32/little-signed, _/binary>>, PC) -> PC + 6 + Rel;
decode_load(<<_Rex, 16#8B, 0:2, _:3, 5:3, Rel:32/little-signed, _/binary>>, PC) -> PC + 7 + Rel.
