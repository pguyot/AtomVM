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

-module(jit_x86_64_asm_tests).

-include_lib("eunit/include/eunit.hrl").

-define(_assertAsmEqual(Bin, Str, Value),
    ?_assertEqual(jit_tests_common:asm(x86_64, Bin, Str), Value)
).

movq_test_() ->
    [
        ?_assertAsmEqual(
            <<16#48, 16#8B, 16#42, 16#30>>,
            "movq 0x30(%rdx), %rax",
            jit_x86_64_asm:movq({16#30, rdx}, rax)
        ),
        ?_assertAsmEqual(<<16#48, 16#89, 16#C0>>, "movq %rax, %rax", jit_x86_64_asm:movq(rax, rax)),
        ?_assertAsmEqual(<<16#49, 16#89, 16#C0>>, "movq %rax, %r8", jit_x86_64_asm:movq(rax, r8)),
        ?_assertAsmEqual(<<16#49, 16#89, 16#C1>>, "movq %rax, %r9", jit_x86_64_asm:movq(rax, r9)),
        ?_assertAsmEqual(<<16#49, 16#89, 16#C2>>, "movq %rax, %r10", jit_x86_64_asm:movq(rax, r10)),
        ?_assertAsmEqual(<<16#49, 16#89, 16#C3>>, "movq %rax, %r11", jit_x86_64_asm:movq(rax, r11)),
        ?_assertAsmEqual(<<16#48, 16#89, 16#C1>>, "movq %rax, %rcx", jit_x86_64_asm:movq(rax, rcx)),
        ?_assertAsmEqual(<<16#48, 16#89, 16#C2>>, "movq %rax, %rdx", jit_x86_64_asm:movq(rax, rdx)),
        ?_assertAsmEqual(<<16#48, 16#89, 16#C6>>, "movq %rax, %rsi", jit_x86_64_asm:movq(rax, rsi)),
        ?_assertAsmEqual(<<16#48, 16#89, 16#C7>>, "movq %rax, %rdi", jit_x86_64_asm:movq(rax, rdi)),

        % movq({0, SrcReg}, DestReg)
        ?_assertAsmEqual(
            <<16#48, 16#8B, 16#02>>, "movq (%rdx), %rax", jit_x86_64_asm:movq({0, rdx}, rax)
        ),
        ?_assertAsmEqual(
            <<16#4C, 16#8B, 16#00>>, "movq (%rax), %r8", jit_x86_64_asm:movq({0, rax}, r8)
        ),

        % movq({Offset, SrcReg}, DestReg) disp8
        ?_assertAsmEqual(
            <<16#48, 16#8B, 16#42, 16#7F>>,
            "movq 0x7f(%rdx), %rax",
            jit_x86_64_asm:movq({127, rdx}, rax)
        ),
        ?_assertAsmEqual(
            <<16#48, 16#8B, 16#42, 16#80>>,
            "movq -0x80(%rdx), %rax",
            jit_x86_64_asm:movq({-128, rdx}, rax)
        ),

        % movq({Offset, SrcReg}, DestReg) disp32
        ?_assertAsmEqual(
            <<16#48, 16#8B, 16#82, 16#78, 16#56, 16#34, 16#12>>,
            "movq 0x12345678(%rdx), %rax",
            jit_x86_64_asm:movq({305419896, rdx}, rax)
        ),

        % movq(DestReg, {0, SrcReg})
        ?_assertAsmEqual(
            <<16#48, 16#89, 16#02>>, "movq %rax, (%rdx)", jit_x86_64_asm:movq(rax, {0, rdx})
        ),
        ?_assertAsmEqual(
            <<16#4C, 16#89, 16#00>>, "movq %r8, (%rax)", jit_x86_64_asm:movq(r8, {0, rax})
        ),

        % movq(DestReg, {Offset, SrcReg}) disp8
        ?_assertAsmEqual(
            <<16#48, 16#89, 16#42, 16#7F>>,
            "movq %rax, 0x7f(%rdx)",
            jit_x86_64_asm:movq(rax, {127, rdx})
        ),
        ?_assertAsmEqual(
            <<16#48, 16#89, 16#42, 16#80>>,
            "movq %rax, -0x80(%rdx)",
            jit_x86_64_asm:movq(rax, {-128, rdx})
        ),

        % movq(DestReg, {Offset, SrcReg}) disp32
        ?_assertAsmEqual(
            <<16#48, 16#89, 16#82, 16#78, 16#56, 16#34, 16#12>>,
            "movq %rax, 0x12345678(%rdx)",
            jit_x86_64_asm:movq(rax, {305419896, rdx})
        ),

        % movq(SrcReg, DestReg) (register to register)
        ?_assertAsmEqual(<<16#48, 16#89, 16#C1>>, "movq %rax, %rcx", jit_x86_64_asm:movq(rax, rcx)),
        ?_assertAsmEqual(<<16#4C, 16#89, 16#C2>>, "movq %r8, %rdx", jit_x86_64_asm:movq(r8, rdx)),

        % movq(Imm, DestReg)
        ?_assertAsmEqual(
            <<16#48, 16#c7, 16#c0, 16#78, 16#56, 16#34, 16#12>>,
            "movq $0x12345678, %rax",
            jit_x86_64_asm:movq(305419896, rax)
        ),
        ?_assertAsmEqual(
            <<16#49, 16#c7, 16#c0, 16#78, 16#56, 16#34, 16#12>>,
            "movq $0x12345678, %r8",
            jit_x86_64_asm:movq(305419896, r8)
        ),

        % movq(Imm, {Offset, DestReg})
        ?_assertAsmEqual(
            <<16#48, 16#c7, 16#42, 16#10, 16#12345678:32/little>>,
            "movq $0x12345678, 0x10(%rdx)",
            jit_x86_64_asm:movq(16#12345678, {16, rdx})
        ),
        % movq $0x6ef, 16#80(%rdi)
        ?_assertAsmEqual(
            <<16#48, 16#c7, 16#87, 16#80, 0, 0, 0, 16#ef, 16#06, 0, 0>>,
            "movq $0x6ef, 0x80(%rdi)",
            jit_x86_64_asm:movq(16#6EF, {16#80, rdi})
        ),
        ?_assertAsmEqual(
            <<72, 137, 4, 10>>,
            "movq %rax,(%rdx,%rcx,1)",
            jit_x86_64_asm:movq(rax, {0, rdx, rcx, 1})
        ),
        ?_assertAsmEqual(
            <<72, 137, 4, 74>>,
            "movq %rax,(%rdx,%rcx,2)",
            jit_x86_64_asm:movq(rax, {0, rdx, rcx, 2})
        ),
        ?_assertAsmEqual(
            <<72, 137, 4, 138>>,
            "movq %rax,(%rdx,%rcx,4)",
            jit_x86_64_asm:movq(rax, {0, rdx, rcx, 4})
        ),
        ?_assertAsmEqual(
            <<72, 137, 4, 202>>,
            "movq %rax,(%rdx,%rcx,8)",
            jit_x86_64_asm:movq(rax, {0, rdx, rcx, 8})
        ),
        ?_assertAsmEqual(
            <<72, 137, 132, 74, 128, 0, 0, 0>>,
            "movq %rax,0x80(%rdx,%rcx,2)",
            jit_x86_64_asm:movq(rax, {128, rdx, rcx, 2})
        ),
        ?_assertAsmEqual(
            <<72, 137, 132, 138, 128, 0, 0, 0>>,
            "movq %rax,0x80(%rdx,%rcx,4)",
            jit_x86_64_asm:movq(rax, {128, rdx, rcx, 4})
        ),
        ?_assertAsmEqual(
            <<72, 137, 132, 202, 128, 0, 0, 0>>,
            "movq %rax,0x80(%rdx,%rcx,8)",
            jit_x86_64_asm:movq(rax, {128, rdx, rcx, 8})
        ),
        ?_assertAsmEqual(
            <<16#48, 16#C7, 16#84, 16#0A, 16#80:32/little, 16#42:32/little>>,
            "movq    $0x42,0x80(%rdx,%rcx,1)",
            jit_x86_64_asm:movq(16#42, {128, rdx, rcx, 1})
        ),
        ?_assertAsmEqual(
            <<72, 199, 132, 74, 128, 0, 0, 0, 66, 0, 0, 0>>,
            "movq $0x42,0x80(%rdx,%rcx,2)",
            jit_x86_64_asm:movq(16#42, {128, rdx, rcx, 2})
        ),
        ?_assertAsmEqual(
            <<72, 199, 132, 138, 128, 0, 0, 0, 66, 0, 0, 0>>,
            "movq $0x42,0x80(%rdx,%rcx,4)",
            jit_x86_64_asm:movq(16#42, {128, rdx, rcx, 4})
        ),
        ?_assertAsmEqual(
            <<16#48, 16#89, 16#44, 16#4A, 16#10>>,
            "movq %rax,0x10(%rdx,%rcx,2)",
            jit_x86_64_asm:movq(rax, {16, rdx, rcx, 2})
        ),
        ?_assertAsmEqual(
            <<16#4F, 16#89, 16#44, 16#91, 16#80>>,
            "movq %r8,-0x80(%r9,%r10,4)",
            jit_x86_64_asm:movq(r8, {-128, r9, r10, 4})
        ),
        ?_assertAsmEqual(
            <<16#4D, 16#89, 16#5C, 16#D0, 16#7F>>,
            "movq %r11,0x7f(%r8,%rdx,8)",
            jit_x86_64_asm:movq(r11, {127, r8, rdx, 8})
        ),
        ?_assertAsmEqual(
            <<16#48, 16#89, 16#8C, 16#3E, 16#78, 16#56, 16#34, 16#12>>,
            "movq %rcx,0x12345678(%rsi,%rdi,1)",
            jit_x86_64_asm:movq(rcx, {305419896, rsi, rdi, 1})
        ),
        ?_assertAsmEqual(
            <<72, 199, 68, 200, 24, 95, 0, 0, 0>>,
            "movq $0x5f,0x18(%rax,%rcx,8)",
            jit_x86_64_asm:movq(95, {16#18, rax, rcx, 8})
        ),
        ?_assertAsmEqual(
            <<16#48, 16#89, 16#44, 16#0A, 16#10>>,
            "movq %rax,0x10(%rdx,%rcx,1)",
            jit_x86_64_asm:movq(rax, {16, rdx, rcx, 1})
        ),
        ?_assertAsmEqual(
            <<72, 199, 68, 74, 32, 42, 0, 0, 0>>,
            "movq $0x2a,0x20(%rdx,%rcx,2)",
            jit_x86_64_asm:movq(42, {32, rdx, rcx, 2})
        ),
        ?_assertAsmEqual(
            <<72, 199, 68, 138, 48, 33, 0, 0, 0>>,
            "movq $0x21,0x30(%rdx,%rcx,4)",
            jit_x86_64_asm:movq(33, {48, rdx, rcx, 4})
        ),
        ?_assertAsmEqual(
            <<72, 199, 68, 10, 64, 55, 0, 0, 0>>,
            "movq $0x37,0x40(%rdx,%rcx,1)",
            jit_x86_64_asm:movq(55, {64, rdx, rcx, 1})
        ),
        ?_assertAsmEqual(
            <<72, 199, 132, 202, 128, 0, 0, 0, 153, 0, 0, 0>>,
            "movq $0x99,0x80(%rdx,%rcx,8)",
            jit_x86_64_asm:movq(16#99, {16#80, rdx, rcx, 8})
        )
    ].

movups_test_() ->
    [
        %% Verified byte-for-byte against clang -arch x86_64. The x86_64 asm
        %% cross-check needs an x86_64-prefixed binutils, which an Apple
        %% Silicon host does not have, so these encodings are the reference.
        ?_assertAsmEqual(
            <<16#41, 16#0F, 16#10, 16#46, 16#58>>,
            "movups 0x58(%r14), %xmm0",
            jit_x86_64_asm:movups(xmm0, {16#58, r14})
        ),
        ?_assertAsmEqual(
            <<16#0F, 16#11, 16#40, 16#08>>,
            "movups %xmm0, 0x8(%rax)",
            jit_x86_64_asm:movups({16#8, rax}, xmm0)
        ),
        ?_assertAsmEqual(
            <<16#0F, 16#10, 16#8B, 16#00, 16#01, 16#00, 16#00>>,
            "movups 0x100(%rbx), %xmm1",
            jit_x86_64_asm:movups(xmm1, {16#100, rbx})
        )
    ].

movabsq_test_() ->
    [
        ?_assertAsmEqual(
            <<16#48, 16#B8, 16#12345678:64/little>>,
            "movabsq $0x12345678,%rax",
            jit_x86_64_asm:movabsq(16#12345678, rax)
        ),
        ?_assertAsmEqual(
            <<73, 184, 120, 86, 52, 18, 0, 0, 0, 0>>,
            "movabsq $0x12345678,%r8",
            jit_x86_64_asm:movabsq(16#12345678, r8)
        ),
        ?_assertAsmEqual(
            <<73, 185, 120, 86, 52, 18, 0, 0, 0, 0>>,
            "movabsq $0x12345678,%r9",
            jit_x86_64_asm:movabsq(16#12345678, r9)
        ),
        ?_assertAsmEqual(
            <<73, 186, 120, 86, 52, 18, 0, 0, 0, 0>>,
            "movabsq $0x12345678,%r10",
            jit_x86_64_asm:movabsq(16#12345678, r10)
        ),
        ?_assertAsmEqual(
            <<73, 187, 120, 86, 52, 18, 0, 0, 0, 0>>,
            "movabsq $0x12345678,%r11",
            jit_x86_64_asm:movabsq(16#12345678, r11)
        )
    ].

movl_test_() ->
    [
        % movl(Imm, DestReg) - immediate to register (5 bytes for low regs, 6 for high)
        ?_assertAsmEqual(
            <<16#BA, 16#04, 16#00, 16#00, 16#00>>,
            "movl $0x4,%edx",
            jit_x86_64_asm:movl(4, rdx)
        ),
        ?_assertAsmEqual(
            <<16#B9, 16#09, 16#00, 16#00, 16#00>>,
            "movl $0x9,%ecx",
            jit_x86_64_asm:movl(9, rcx)
        ),
        ?_assertAsmEqual(
            <<16#B8, 16#78, 16#56, 16#34, 16#12>>,
            "movl $0x12345678,%eax",
            jit_x86_64_asm:movl(16#12345678, rax)
        ),
        ?_assertAsmEqual(
            <<16#41, 16#B8, 16#78, 16#56, 16#34, 16#12>>,
            "movl $0x12345678,%r8d",
            jit_x86_64_asm:movl(16#12345678, r8)
        ),
        ?_assertAsmEqual(
            <<16#41, 16#BB, 16#78, 16#56, 16#34, 16#12>>,
            "movl $0x12345678,%r11d",
            jit_x86_64_asm:movl(16#12345678, r11)
        ),

        % movl({0, SrcReg}, DestReg) - memory to register
        ?_assertAsmEqual(<<16#8b, 16#00>>, "movl (%rax),%eax", jit_x86_64_asm:movl({0, rax}, rax)),
        ?_assertAsmEqual(<<16#8b, 16#01>>, "movl (%rcx),%eax", jit_x86_64_asm:movl({0, rcx}, rax)),
        ?_assertAsmEqual(<<16#8b, 16#09>>, "movl (%rcx),%ecx", jit_x86_64_asm:movl({0, rcx}, rcx)),
        ?_assertAsmEqual(
            <<16#44, 16#8B, 16#00>>, "movl (%rax),%r8d", jit_x86_64_asm:movl({0, rax}, r8)
        ),
        ?_assertAsmEqual(
            <<16#44, 16#8B, 16#01>>, "movl (%rcx),%r8d", jit_x86_64_asm:movl({0, rcx}, r8)
        ),
        ?_assertAsmEqual(
            <<16#41, 16#8B, 16#00>>, "movl (%r8),%eax", jit_x86_64_asm:movl({0, r8}, rax)
        ),
        ?_assertAsmEqual(
            <<16#45, 16#8B, 16#01>>, "movl (%r9),%r8d", jit_x86_64_asm:movl({0, r9}, r8)
        )
    ].

shlq_test_() ->
    [
        ?_assertAsmEqual(
            <<16#48, 16#C1, 16#E0, 16#02>>, "shl $0x2,%rax", jit_x86_64_asm:shlq(2, rax)
        ),
        ?_assertAsmEqual(
            <<16#49, 16#C1, 16#E3, 16#02>>, "shl $0x2,%r11", jit_x86_64_asm:shlq(2, r11)
        ),
        % Variable shift by %cl
        ?_assertAsmEqual(<<16#48, 16#D3, 16#E0>>, "shl %cl,%rax", jit_x86_64_asm:shlq(cl, rax)),
        ?_assertAsmEqual(<<16#48, 16#D3, 16#E6>>, "shl %cl,%rsi", jit_x86_64_asm:shlq(cl, rsi)),
        ?_assertAsmEqual(<<16#49, 16#D3, 16#E3>>, "shl %cl,%r11", jit_x86_64_asm:shlq(cl, r11))
    ].

shrq_test_() ->
    [
        ?_assertAsmEqual(
            <<16#48, 16#C1, 16#E8, 16#02>>, "shr $0x2,%rax", jit_x86_64_asm:shrq(2, rax)
        ),
        ?_assertAsmEqual(
            <<16#49, 16#C1, 16#EB, 16#02>>, "shr $0x2,%r11", jit_x86_64_asm:shrq(2, r11)
        )
    ].

movzbq_test_() ->
    [
        ?_assertAsmEqual(
            <<16#48, 16#0F, 16#B6, 16#00>>,
            "movzbq (%rax),%rax",
            jit_x86_64_asm:movzbq({0, rax}, rax)
        ),
        ?_assertAsmEqual(
            <<16#49, 16#0F, 16#B6, 16#0A>>,
            "movzbq (%r10),%rcx",
            jit_x86_64_asm:movzbq({0, r10}, rcx)
        )
    ].

movzwq_test_() ->
    [
        ?_assertAsmEqual(
            <<16#48, 16#0F, 16#B7, 16#00>>,
            "movzwq (%rax),%rax",
            jit_x86_64_asm:movzwq({0, rax}, rax)
        ),
        ?_assertAsmEqual(
            <<16#4D, 16#0F, 16#B7, 16#0B>>,
            "movzwq (%r11),%r9",
            jit_x86_64_asm:movzwq({0, r11}, r9)
        )
    ].

movslq_test_() ->
    [
        ?_assertAsmEqual(
            <<16#48, 16#63, 16#41, 16#FC>>,
            "movslq -4(%rcx),%rax",
            jit_x86_64_asm:movslq({-4, rcx}, rax)
        ),
        ?_assertAsmEqual(
            <<16#48, 16#63, 16#06>>, "movslq (%rsi),%rax", jit_x86_64_asm:movslq({0, rsi}, rax)
        ),
        ?_assertAsmEqual(
            <<16#4D, 16#63, 16#9E, 16#2C, 16#01, 0, 0>>,
            "movslq 0x12c(%r14),%r11",
            jit_x86_64_asm:movslq({16#12C, r14}, r11)
        )
    ].

bswapl_test_() ->
    [
        ?_assertAsmEqual(<<16#0F, 16#C8>>, "bswap %eax", jit_x86_64_asm:bswapl(rax)),
        ?_assertAsmEqual(<<16#41, 16#0F, 16#CA>>, "bswap %r10d", jit_x86_64_asm:bswapl(r10))
    ].

movb_store_test_() ->
    [
        ?_assertAsmEqual(
            <<16#88, 16#07>>, "movb %al, (%rdi)", jit_x86_64_asm:movb_store(rax, {0, rdi})
        ),
        ?_assertAsmEqual(
            <<16#44, 16#88, 16#10>>, "movb %r10b, (%rax)", jit_x86_64_asm:movb_store(r10, {0, rax})
        ),
        ?_assertAsmEqual(
            <<16#41, 16#88, 16#09>>, "movb %cl, (%r9)", jit_x86_64_asm:movb_store(rcx, {0, r9})
        )
    ].

movw_store_test_() ->
    [
        ?_assertAsmEqual(
            <<16#66, 16#89, 16#07>>, "movw %ax, (%rdi)", jit_x86_64_asm:movw_store(rax, {0, rdi})
        ),
        ?_assertAsmEqual(
            <<16#66, 16#44, 16#89, 16#10>>,
            "movw %r10w, (%rax)",
            jit_x86_64_asm:movw_store(r10, {0, rax})
        )
    ].

movl_store_test_() ->
    [
        ?_assertAsmEqual(
            <<16#89, 16#07>>, "movl %eax, (%rdi)", jit_x86_64_asm:movl_store(rax, {0, rdi})
        ),
        ?_assertAsmEqual(
            <<16#44, 16#89, 16#10>>, "movl %r10d, (%rax)", jit_x86_64_asm:movl_store(r10, {0, rax})
        ),
        ?_assertAsmEqual(
            <<16#41, 16#89, 16#B6, 16#2C, 16#01, 0, 0>>,
            "movl %esi, 0x12c(%r14)",
            jit_x86_64_asm:movl_store(rsi, {16#12C, r14})
        ),
        ?_assertAsmEqual(
            <<16#89, 16#48, 16#10>>,
            "movl %ecx, 0x10(%rax)",
            jit_x86_64_asm:movl_store(rcx, {16, rax})
        )
    ].

rolw_test_() ->
    [
        ?_assertAsmEqual(
            <<16#66, 16#C1, 16#C0, 16#08>>, "rolw $8, %ax", jit_x86_64_asm:rolw(8, rax)
        ),
        ?_assertAsmEqual(
            <<16#66, 16#41, 16#C1, 16#C2, 16#08>>, "rolw $8, %r10w", jit_x86_64_asm:rolw(8, r10)
        )
    ].

testb_test_() ->
    [
        ?_assertAsmEqual(<<16#A8, 16#01>>, "test $0x1,%al", jit_x86_64_asm:testb(1, rax)),
        ?_assertAsmEqual(<<16#84, 16#C0>>, "test %al,%al", jit_x86_64_asm:testb(rax, rax)),
        ?_assertAsmEqual(<<16#84, 16#C0>>, "test %al,%al", jit_x86_64_asm:testb(rax, rax)),
        ?_assertAsmEqual(<<16#84, 16#C9>>, "test %cl,%cl", jit_x86_64_asm:testb(rcx, rcx)),
        ?_assertAsmEqual(<<16#45, 16#84, 16#C0>>, "test %r8b,%r8b", jit_x86_64_asm:testb(r8, r8)),
        ?_assertAsmEqual(<<16#45, 16#84, 16#C9>>, "test %r9b,%r9b", jit_x86_64_asm:testb(r9, r9)),
        % rsi/rdi need a bare REX to name sil/dil rather than dh/bh
        ?_assertAsmEqual(
            <<16#40, 16#84, 16#F6>>, "test %sil,%sil", jit_x86_64_asm:testb(rsi, rsi)
        ),
        ?_assertAsmEqual(
            <<16#40, 16#84, 16#FF>>, "test %dil,%dil", jit_x86_64_asm:testb(rdi, rdi)
        )
    ].

testb_imm_mem_test_() ->
    [
        ?_assertAsmEqual(
            <<16#F6, 16#00, 16#01>>, "testb $0x1,(%rax)", jit_x86_64_asm:testb(1, {0, rax})
        ),
        ?_assertAsmEqual(
            <<16#F6, 16#46, 16#FE, 16#3F>>,
            "testb $0x3f,-0x2(%rsi)",
            jit_x86_64_asm:testb(16#3F, {-2, rsi})
        ),
        ?_assertAsmEqual(
            <<16#41, 16#F6, 16#46, 16#58, 16#02>>,
            "testb $0x2,0x58(%r14)",
            jit_x86_64_asm:testb(2, {16#58, r14})
        ),
        ?_assertAsmEqual(
            <<16#41, 16#F6, 16#86, 16#80, 16#00, 16#00, 16#00, 16#02>>,
            "testb $0x2,0x80(%r14)",
            jit_x86_64_asm:testb(2, {16#80, r14})
        ),
        ?_assertAsmEqual(
            <<16#41, 16#F6, 16#07, 16#80>>,
            "testb $0x80,(%r15)",
            jit_x86_64_asm:testb(128, {0, r15})
        ),
        % r12 needs a SIB byte, and r13 a displacement
        ?_assertAsmEqual(
            <<16#41, 16#F6, 16#04, 16#24, 16#01>>,
            "testb $0x1,(%r12)",
            jit_x86_64_asm:testb(1, {0, r12})
        ),
        ?_assertAsmEqual(
            <<16#41, 16#F6, 16#45, 16#00, 16#01>>,
            "testb $0x1,0x0(%r13)",
            jit_x86_64_asm:testb(1, {0, r13})
        )
    ].

testb_imm_reg_test_() ->
    [
        % testb imm8, rax (no REX)
        ?_assertAsmEqual(<<16#A8, 16#01>>, "test $0x1,%al", jit_x86_64_asm:testb(1, rax)),
        % testb imm8, rcx (no REX)
        ?_assertAsmEqual(<<16#F6, 16#C1, 16#7F>>, "test $0x7f,%cl", jit_x86_64_asm:testb(127, rcx)),
        % testb imm8, rsi/rdi: a bare REX is required, otherwise rm 6/7 name
        % the legacy high-byte registers dh/bh instead of sil/dil
        ?_assertAsmEqual(
            <<16#40, 16#F6, 16#C6, 16#01>>, "test $0x1,%sil", jit_x86_64_asm:testb(1, rsi)
        ),
        ?_assertAsmEqual(
            <<16#40, 16#F6, 16#C7, 16#01>>, "test $0x1,%dil", jit_x86_64_asm:testb(1, rdi)
        ),
        % testb imm8, r8 (REX)
        ?_assertAsmEqual(
            <<16#41, 16#F6, 16#C0, 16#01>>, "test $0x1,%r8b", jit_x86_64_asm:testb(1, r8)
        ),
        % testb imm8, r9 (REX)
        ?_assertAsmEqual(
            <<16#41, 16#F6, 16#C1, 16#7F>>, "test $0x7f,%r9b", jit_x86_64_asm:testb(127, r9)
        ),
        ?_assertAsmEqual(
            <<16#41, 16#F6, 16#C1, 16#80>>, "test $0x80,%r9b", jit_x86_64_asm:testb(128, r9)
        )
    ].

testq_test_() ->
    [
        ?_assertAsmEqual(<<16#48, 16#85, 16#C0>>, "test %rax,%rax", jit_x86_64_asm:testq(rax, rax)),
        ?_assertAsmEqual(<<16#48, 16#85, 16#C9>>, "test %rcx,%rcx", jit_x86_64_asm:testq(rcx, rcx)),
        ?_assertAsmEqual(<<16#48, 16#85, 16#D2>>, "test %rdx,%rdx", jit_x86_64_asm:testq(rdx, rdx)),
        ?_assertAsmEqual(<<16#48, 16#85, 16#F6>>, "test %rsi,%rsi", jit_x86_64_asm:testq(rsi, rsi)),
        ?_assertAsmEqual(<<16#48, 16#85, 16#FF>>, "test %rdi,%rdi", jit_x86_64_asm:testq(rdi, rdi)),
        ?_assertAsmEqual(<<16#4D, 16#85, 16#C0>>, "test %r8,%r8", jit_x86_64_asm:testq(r8, r8)),
        ?_assertAsmEqual(<<16#4D, 16#85, 16#C9>>, "test %r9,%r9", jit_x86_64_asm:testq(r9, r9)),

        % testq imm32, rax (special encoding, always 4 bytes)
        ?_assertAsmEqual(
            <<16#48, 16#A9, 1, 0, 0, 0>>, "test $0x1,%rax", jit_x86_64_asm:testq(1, rax)
        ),
        ?_assertAsmEqual(
            <<16#48, 16#A9, 127, 0, 0, 0>>, "test $0x7f,%rax", jit_x86_64_asm:testq(127, rax)
        ),
        ?_assertAsmEqual(
            <<16#48, 16#A9, 128, 255, 255, 255>>, "test $-128,%rax", jit_x86_64_asm:testq(-128, rax)
        ),
        ?_assertAsmEqual(
            <<16#48, 16#A9, 16#78, 16#56, 16#34, 16#12>>,
            "test $0x12345678,%rax",
            jit_x86_64_asm:testq(16#12345678, rax)
        ),
        ?_assertAsmEqual(
            <<16#48, 16#A9, 16#88, 16#A9, 16#CB, 16#ED>>,
            "test $-0x12345678,%rax",
            jit_x86_64_asm:testq(-16#12345678, rax)
        ),
        % testq imm32, reg (all others, always 4 bytes)
        ?_assertAsmEqual(
            <<16#48, 16#F7, 16#C1, 127, 0, 0, 0>>, "test $0x7f,%rcx", jit_x86_64_asm:testq(127, rcx)
        ),
        ?_assertAsmEqual(
            <<16#48, 16#F7, 16#C2, 128, 255, 255, 255>>,
            "test $-128,%rdx",
            jit_x86_64_asm:testq(-128, rdx)
        ),
        ?_assertAsmEqual(
            <<16#49, 16#F7, 16#C0, 42, 0, 0, 0>>, "test $0x2a,%r8", jit_x86_64_asm:testq(42, r8)
        ),
        ?_assertAsmEqual(
            <<16#49, 16#F7, 16#C1, 16#78, 16#56, 16#34, 16#12>>,
            "test $0x12345678,%r9",
            jit_x86_64_asm:testq(16#12345678, r9)
        ),
        ?_assertAsmEqual(
            <<16#48, 16#F7, 16#C2, 16#88, 16#A9, 16#CB, 16#ED>>,
            "test $-0x12345678,%rdx",
            jit_x86_64_asm:testq(-16#12345678, rdx)
        )
    ].

testl_test_() ->
    [
        ?_assertAsmEqual(<<16#85, 16#C1>>, "testl %eax, %ecx", jit_x86_64_asm:testl(rax, rcx)),
        ?_assertAsmEqual(
            <<16#41, 16#85, 16#C8>>, "testl %ecx, %r8d", jit_x86_64_asm:testl(rcx, r8)
        ),
        ?_assertAsmEqual(
            <<16#44, 16#85, 16#C1>>, "testl %r8d, %ecx", jit_x86_64_asm:testl(r8, rcx)
        ),
        ?_assertAsmEqual(<<16#45, 16#85, 16#C0>>, "testl %r8d, %r8d", jit_x86_64_asm:testl(r8, r8))
    ].

jnz_test_() ->
    [
        ?_assertAsmEqual(<<16#75, 0>>, "jnz .+2", jit_x86_64_asm:jnz(2))
    ].

jnz_rel8_test_() ->
    [
        ?_assertEqual({1, <<16#75, 0>>}, jit_x86_64_asm:jnz_rel8(2))
    ].

jno_test_() ->
    [
        ?_assertAsmEqual(<<16#71, 0>>, "jno .+2", jit_x86_64_asm:jno(2))
    ].

jno_rel8_test_() ->
    [
        ?_assertEqual({1, <<16#71, 0>>}, jit_x86_64_asm:jno_rel8(2))
    ].

jno_rel32_test_() ->
    [
        % jno rel32 is 0F 81 + disp32; reloc offset is 2 (disp starts after 0F 81).
        % Placeholder (1): disp = 1 - 6 = -5.
        ?_assertEqual({2, <<16#0F, 16#81, 251, 255, 255, 255>>}, jit_x86_64_asm:jno_rel32(1)),
        % Offset 6 = instruction size -> disp 0.
        ?_assertEqual({2, <<16#0F, 16#81, 0:32/little>>}, jit_x86_64_asm:jno_rel32(6)),
        % Offset 206 -> disp 200 (0xC8): a forward jump skipping 200 bytes.
        ?_assertEqual({2, <<16#0F, 16#81, 16#C8, 0, 0, 0>>}, jit_x86_64_asm:jno_rel32(206))
    ].

%% The rel32 conditional jumps are asserted on their encoding rather than
%% against the assembler, which would shrink a short displacement to rel8.
ja_rel32_test_() ->
    [
        ?_assertEqual({2, <<16#0F, 16#87, 0:32/little>>}, jit_x86_64_asm:ja_rel32(6)),
        ?_assertEqual({2, <<16#0F, 16#87, 16#C8, 0, 0, 0>>}, jit_x86_64_asm:ja_rel32(206))
    ].

jae_rel32_test_() ->
    [
        ?_assertEqual({2, <<16#0F, 16#83, 0:32/little>>}, jit_x86_64_asm:jae_rel32(6)),
        ?_assertEqual({2, <<16#0F, 16#83, 16#C8, 0, 0, 0>>}, jit_x86_64_asm:jae_rel32(206))
    ].

jcc_test_() ->
    [
        [
            ?_assertAsmEqual(
                <<7:4, CC:4, 16#0E>>, Name ++ " .+16", jit_x86_64_asm:jcc(CC, 16)
            ),
            ?_assertAsmEqual(
                <<7:4, CC:4, 16#F4>>, Name ++ " .-10", jit_x86_64_asm:jcc(CC, -10)
            ),
            ?_assertEqual(
                {2,
                    jit_tests_common:asm(
                        x86_64, <<16#0F, 8:4, CC:4, 16#C8, 0, 0, 0>>, Name ++ " .+206"
                    )},
                jit_x86_64_asm:jcc_rel32(CC, 206)
            )
        ]
     || {CC, Name} <- [
            {0, "jo"},
            {1, "jno"},
            {2, "jb"},
            {3, "jae"},
            {4, "je"},
            {5, "jne"},
            {6, "jbe"},
            {7, "ja"},
            {8, "js"},
            {9, "jns"},
            {10, "jp"},
            {11, "jnp"},
            {12, "jl"},
            {13, "jge"},
            {14, "jle"},
            {15, "jg"}
        ]
    ].

jl_rel32_test_() ->
    [
        ?_assertEqual({2, <<16#0F, 16#8C, 0:32/little>>}, jit_x86_64_asm:jl_rel32(6)),
        ?_assertEqual({2, <<16#0F, 16#8C, 16#C8, 0, 0, 0>>}, jit_x86_64_asm:jl_rel32(206))
    ].

callq_rel32_test_() ->
    [
        %% `call .' assembles to e8 fb ff ff ff
        ?_assertEqual({1, <<16#E8, 251, 255, 255, 255>>}, jit_x86_64_asm:callq_rel32(0)),
        ?_assertEqual({1, <<16#E8, 0:32/little>>}, jit_x86_64_asm:callq_rel32(5))
    ].

%% SIB load with no displacement: the atom_table index_to_node[idx] lookup of
%% the compare stub.
movq_sib_load_test_() ->
    [
        ?_assertAsmEqual(
            <<16#49, 16#8B, 16#14, 16#D0>>,
            "movq (%r8,%rdx,8), %rdx",
            jit_x86_64_asm:movq({0, r8, rdx, 8}, rdx)
        ),
        ?_assertAsmEqual(
            <<16#48, 16#8B, 16#34, 16#C8>>,
            "movq (%rax,%rcx,8), %rsi",
            jit_x86_64_asm:movq({0, rax, rcx, 8}, rsi)
        )
    ].

jz_rel32_test_() ->
    [
        ?_assertEqual({2, <<16#0F, 16#84, 251, 255, 255, 255>>}, jit_x86_64_asm:jz_rel32(1)),
        ?_assertEqual({2, <<16#0F, 16#84, 0:32/little>>}, jit_x86_64_asm:jz_rel32(6)),
        ?_assertEqual({2, <<16#0F, 16#84, 16#C8, 0, 0, 0>>}, jit_x86_64_asm:jz_rel32(206))
    ].

jmp_rel32_test_() ->
    [
        % Test relocation placeholder (should produce -4 for relocation mechanism)
        ?_assertEqual({1, <<16#E9, 252, 255, 255, 255>>}, jit_x86_64_asm:jmp_rel32(1)),
        % Test other cases with automatic PC adjustment
        ?_assertEqual({1, <<16#E9, 0:32/little>>}, jit_x86_64_asm:jmp_rel32(5)),
        ?_assertEqual({1, <<16#E9, 246, 255, 255, 255>>}, jit_x86_64_asm:jmp_rel32(-5))
    ].

andq_test_() ->
    [
        ?_assertAsmEqual(<<72, 131, 224, 66>>, "and $0x42,%rax", jit_x86_64_asm:andq(16#42, rax)),
        % Test andq with offset addressing
        ?_assertAsmEqual(
            <<72, 131, 98, 16, 66>>, "andq $0x42,0x10(%rdx)", jit_x86_64_asm:andq(16#42, {16, rdx})
        ),
        ?_assertAsmEqual(
            <<73, 131, 96, 8, 127>>, "andq $0x7f,0x8(%r8)", jit_x86_64_asm:andq(16#7F, {8, r8})
        ),
        ?_assertAsmEqual(
            <<72, 131, 167, 144, 0, 0, 0, 0>>,
            "andq $0x0,0x90(%rdi)",
            jit_x86_64_asm:andq(0, {16#90, rdi})
        ),
        % andq imm32, reg (the cp offset mask of the cross-module return)
        ?_assertAsmEqual(
            <<16#48, 16#25, 16#FF, 16#FF, 16#FF, 16#00>>,
            "and $0xffffff,%rax",
            jit_x86_64_asm:andq(16#FFFFFF, rax)
        ),
        ?_assertAsmEqual(
            <<16#49, 16#81, 16#E3, 16#FF, 16#FF, 16#FF, 16#00>>,
            "and $0xffffff,%r11",
            jit_x86_64_asm:andq(16#FFFFFF, r11)
        ),
        % andq reg, reg
        ?_assertAsmEqual(
            <<16#48, 16#21, 16#C8>>,
            "and %rcx,%rax",
            jit_x86_64_asm:andq(rcx, rax)
        ),
        ?_assertAsmEqual(
            <<16#4C, 16#21, 16#C0>>,
            "and %r8,%rax",
            jit_x86_64_asm:andq(r8, rax)
        ),
        ?_assertAsmEqual(
            <<16#49, 16#21, 16#C0>>,
            "and %rax,%r8",
            jit_x86_64_asm:andq(rax, r8)
        )
    ].

andl_test_() ->
    [
        % andl imm8, r32 (no REX)
        ?_assertAsmEqual(<<16#83, 16#E0, 16#01>>, "andl $0x1, %eax", jit_x86_64_asm:andl(1, rax)),
        ?_assertAsmEqual(
            <<16#83, 16#E1, 16#7F>>, "andl $0x7f, %ecx", jit_x86_64_asm:andl(127, rcx)
        ),
        % andl imm8, r32 (REX)
        ?_assertAsmEqual(
            <<16#41, 16#83, 16#E0, 16#01>>, "andl $0x1, %r8d", jit_x86_64_asm:andl(1, r8)
        ),
        ?_assertAsmEqual(
            <<16#41, 16#83, 16#E1, 16#7F>>, "andl $0x7f, %r9d", jit_x86_64_asm:andl(127, r9)
        ),
        % andl imm32, r32 (no REX)
        ?_assertAsmEqual(
            <<16#25, 16#FF, 16#FF, 16#FF, 16#00>>,
            "andl $0xffffff, %eax",
            jit_x86_64_asm:andl(16#00FFFFFF, rax)
        ),
        ?_assertAsmEqual(
            <<16#81, 16#E1, 16#34, 16#12, 16#00, 16#00>>,
            "andl $0x1234, %ecx",
            jit_x86_64_asm:andl(16#1234, rcx)
        ),
        % andl imm32, r32 (REX)
        ?_assertAsmEqual(
            <<16#41, 16#81, 16#E0, 16#FF, 16#FF, 16#FF, 16#00>>,
            "andl $0xffffff, %r8d",
            jit_x86_64_asm:andl(16#00FFFFFF, r8)
        ),
        ?_assertAsmEqual(
            <<16#41, 16#81, 16#E1, 16#34, 16#12, 16#00, 16#00>>,
            "andl $0x1234, %r9d",
            jit_x86_64_asm:andl(16#1234, r9)
        )
    ].

cmpq_test_() ->
    [
        ?_assertAsmEqual(
            <<16#49, 16#3B, 16#86, 16#1A0:32/little>>,
            "cmpq 0x1a0(%r14),%rax",
            jit_x86_64_asm:cmpq({16#1A0, r14}, rax)
        ),
        ?_assertAsmEqual(
            <<16#4D, 16#3B, 16#5E, 16#08>>,
            "cmpq 0x8(%r14),%r11",
            jit_x86_64_asm:cmpq({8, r14}, r11)
        ),
        ?_assertAsmEqual(
            <<16#48, 16#3B, 16#00>>, "cmpq (%rax),%rax", jit_x86_64_asm:cmpq({0, rax}, rax)
        ),
        ?_assertAsmEqual(<<16#48, 16#39, 16#C1>>, "cmpq %rax, %rcx", jit_x86_64_asm:cmpq(rax, rcx)),
        ?_assertAsmEqual(<<16#49, 16#39, 16#C2>>, "cmpq %rax, %r10", jit_x86_64_asm:cmpq(rax, r10)),
        ?_assertAsmEqual(<<16#49, 16#39, 16#C3>>, "cmpq %rax, %r11", jit_x86_64_asm:cmpq(rax, r11)),
        ?_assertAsmEqual(<<16#48, 16#39, 16#C6>>, "cmpq %rax, %rsi", jit_x86_64_asm:cmpq(rax, rsi)),
        ?_assertAsmEqual(<<16#48, 16#39, 16#CE>>, "cmpq %rcx, %rsi", jit_x86_64_asm:cmpq(rcx, rsi)),
        ?_assertAsmEqual(<<16#48, 16#39, 16#C8>>, "cmpq %rcx, %rax", jit_x86_64_asm:cmpq(rcx, rax)),
        ?_assertAsmEqual(
            <<16#48, 16#83, 16#F8, 16#01>>, "cmpq $0x1, %rax", jit_x86_64_asm:cmpq(1, rax)
        ),
        ?_assertAsmEqual(
            <<16#48, 16#83, 16#FE, 16#02>>, "cmpq $0x2, %rsi", jit_x86_64_asm:cmpq(2, rsi)
        ),
        ?_assertAsmEqual(
            <<16#49, 16#83, 16#FB, 16#02>>, "cmpq $0x2, %r11", jit_x86_64_asm:cmpq(2, r11)
        ),
        % 32-bit immediates
        ?_assertAsmEqual(
            <<16#48, 16#3D, 16#78, 16#56, 16#34, 16#12>>,
            "cmpq $0x12345678,%rax",
            jit_x86_64_asm:cmpq(16#12345678, rax)
        ),
        ?_assertAsmEqual(
            <<16#48, 16#81, 16#FE, 16#78, 16#56, 16#34, 16#12>>,
            "cmpq $0x12345678,%rsi",
            jit_x86_64_asm:cmpq(16#12345678, rsi)
        ),
        ?_assertAsmEqual(
            <<16#49, 16#81, 16#FB, 16#78, 16#56, 16#34, 16#12>>,
            "cmpq $0x12345678,%r11",
            jit_x86_64_asm:cmpq(16#12345678, r11)
        ),
        ?_assertAsmEqual(
            <<16#48, 16#3D, 16#88, 16#A9, 16#CB, 16#ED>>,
            "cmpq $-0x12345678,%rax",
            jit_x86_64_asm:cmpq(-16#12345678, rax)
        )
    ].

cmpb_test_() ->
    [
        % cmpb rax, rax
        ?_assertAsmEqual(<<16#38, 16#C0>>, "cmpb %al, %al", jit_x86_64_asm:cmpb(rax, rax)),
        % cmpb rax, rcx
        ?_assertAsmEqual(<<16#38, 16#C1>>, "cmpb %al, %cl", jit_x86_64_asm:cmpb(rax, rcx)),
        % cmpb rcx, rax
        ?_assertAsmEqual(<<16#38, 16#C8>>, "cmpb %cl, %al", jit_x86_64_asm:cmpb(rcx, rax)),
        % cmpb r8, rax (REX prefix)
        ?_assertAsmEqual(<<16#44, 16#38, 16#C0>>, "cmpb %r8b, %al", jit_x86_64_asm:cmpb(r8, rax)),
        % cmpb rax, r8 (REX prefix)
        ?_assertAsmEqual(<<16#41, 16#38, 16#C0>>, "cmpb %al, %r8b", jit_x86_64_asm:cmpb(rax, r8)),
        % cmpb r8, r9 (REX prefix)
        ?_assertAsmEqual(<<16#45, 16#38, 16#C1>>, "cmpb %r8b, %r9b", jit_x86_64_asm:cmpb(r8, r9)),
        % rsi/rdi need a bare REX to name sil/dil rather than dh/bh
        ?_assertAsmEqual(<<16#40, 16#38, 16#F7>>, "cmpb %sil, %dil", jit_x86_64_asm:cmpb(rsi, rdi)),
        ?_assertAsmEqual(<<16#41, 16#38, 16#F0>>, "cmpb %sil, %r8b", jit_x86_64_asm:cmpb(rsi, r8)),
        ?_assertAsmEqual(
            <<16#40, 16#80, 16#FF, 16#42>>, "cmpb $0x42, %dil", jit_x86_64_asm:cmpb(16#42, rdi)
        ),
        % cmpb Imm, Reg
        ?_assertAsmEqual(
            <<16#80, 16#f9, 16#42>>, "cmpb $0x42, %cl", jit_x86_64_asm:cmpb(16#42, rcx)
        ),
        ?_assertAsmEqual(
            <<16#80, 16#f9, 16#ff>>, "cmpb $0xff, %cl", jit_x86_64_asm:cmpb(16#ff, rcx)
        ),
        ?_assertAsmEqual(
            <<16#41, 16#80, 16#f9, 16#42>>, "cmpb $0x42, %r9b", jit_x86_64_asm:cmpb(16#42, r9)
        )
    ].

addq_test_() ->
    [
        ?_assertAsmEqual(
            <<16#48, 16#83, 16#C0, 16#01>>, "addq $0x1, %rax", jit_x86_64_asm:addq(1, rax)
        ),
        ?_assertAsmEqual(
            <<16#48, 16#83, 16#C1, 16#01>>, "addq $0x1, %rcx", jit_x86_64_asm:addq(1, rcx)
        ),
        ?_assertAsmEqual(
            <<16#48, 16#83, 16#C2, 16#01>>, "addq $0x1, %rdx", jit_x86_64_asm:addq(1, rdx)
        ),
        ?_assertAsmEqual(
            <<16#48, 16#83, 16#C6, 16#01>>, "addq $0x1, %rsi", jit_x86_64_asm:addq(1, rsi)
        ),
        ?_assertAsmEqual(
            <<16#48, 16#83, 16#C7, 16#01>>, "addq $0x1, %rdi", jit_x86_64_asm:addq(1, rdi)
        ),
        ?_assertAsmEqual(
            <<16#49, 16#83, 16#C0, 16#01>>, "addq $0x1, %r8", jit_x86_64_asm:addq(1, r8)
        ),
        ?_assertAsmEqual(
            <<16#49, 16#83, 16#C1, 16#01>>, "addq $0x1, %r9", jit_x86_64_asm:addq(1, r9)
        ),
        ?_assertAsmEqual(
            <<16#49, 16#83, 16#C2, 16#01>>, "addq $0x1, %r10", jit_x86_64_asm:addq(1, r10)
        ),
        ?_assertAsmEqual(
            <<16#49, 16#83, 16#C3, 16#01>>, "addq $0x1, %r11", jit_x86_64_asm:addq(1, r11)
        ),
        % Register to register
        ?_assertAsmEqual(<<16#48, 16#01, 16#C1>>, "addq %rax, %rcx", jit_x86_64_asm:addq(rax, rcx)),
        ?_assertAsmEqual(<<16#49, 16#01, 16#C2>>, "addq %rax, %r10", jit_x86_64_asm:addq(rax, r10)),
        ?_assertAsmEqual(<<16#49, 16#01, 16#C3>>, "addq %rax, %r11", jit_x86_64_asm:addq(rax, r11)),
        ?_assertAsmEqual(<<16#48, 16#01, 16#C6>>, "addq %rax, %rsi", jit_x86_64_asm:addq(rax, rsi)),
        ?_assertAsmEqual(<<16#48, 16#01, 16#CE>>, "addq %rcx, %rsi", jit_x86_64_asm:addq(rcx, rsi)),
        ?_assertAsmEqual(<<16#48, 16#01, 16#C8>>, "addq %rcx, %rax", jit_x86_64_asm:addq(rcx, rax)),

        % 32-bit immediates
        ?_assertAsmEqual(
            <<16#48, 16#05, 16#78, 16#56, 16#34, 16#12>>,
            "addq $0x12345678,%rax",
            jit_x86_64_asm:addq(16#12345678, rax)
        ),
        ?_assertAsmEqual(
            <<16#48, 16#81, 16#C6, 16#78, 16#56, 16#34, 16#12>>,
            "addq $0x12345678,%rsi",
            jit_x86_64_asm:addq(16#12345678, rsi)
        ),
        ?_assertAsmEqual(
            <<16#49, 16#81, 16#C3, 16#78, 16#56, 16#34, 16#12>>,
            "addq $0x12345678,%r11",
            jit_x86_64_asm:addq(16#12345678, r11)
        ),
        ?_assertAsmEqual(
            <<16#48, 16#05, 16#88, 16#A9, 16#CB, 16#ED>>,
            "addq $-0x12345678,%rax",
            jit_x86_64_asm:addq(-16#12345678, rax)
        )
    ].

imulq_test_() ->
    [
        % imulq imm8, reg
        ?_assertAsmEqual(
            <<16#48, 16#6B, 16#C0, 16#05>>, "imulq $0x5, %rax", jit_x86_64_asm:imulq(5, rax)
        ),
        ?_assertAsmEqual(
            <<16#4D, 16#6B, 16#D2, 16#7F>>, "imulq $0x7f, %r10", jit_x86_64_asm:imulq(127, r10)
        ),
        ?_assertAsmEqual(
            <<16#48, 16#6B, 16#C9, 16#80>>, "imulq $-128, %rcx", jit_x86_64_asm:imulq(-128, rcx)
        ),
        % imulq imm32, reg
        ?_assertAsmEqual(
            <<16#48, 16#69, 16#C0, 16#78, 16#56, 16#34, 16#12>>,
            "imulq $0x12345678,%rax",
            jit_x86_64_asm:imulq(16#12345678, rax)
        ),
        ?_assertAsmEqual(
            <<16#4D, 16#69, 16#D2, 16#78, 16#56, 16#34, 16#12>>,
            "imulq $0x12345678,%r10",
            jit_x86_64_asm:imulq(16#12345678, r10)
        ),
        ?_assertAsmEqual(
            <<16#48, 16#69, 16#C9, 16#88, 16#A9, 16#CB, 16#ED>>,
            "imulq $-0x12345678,%rcx",
            jit_x86_64_asm:imulq(-16#12345678, rcx)
        ),
        % imulq reg, reg (register to register)
        ?_assertAsmEqual(
            <<16#48, 16#0F, 16#AF, 16#C1>>, "imul %rcx,%rax", jit_x86_64_asm:imulq(rcx, rax)
        ),
        ?_assertAsmEqual(
            <<16#49, 16#0F, 16#AF, 16#C2>>, "imul %r10,%rax", jit_x86_64_asm:imulq(r10, rax)
        ),
        ?_assertAsmEqual(
            <<16#4C, 16#0F, 16#AF, 16#D1>>, "imul %rcx,%r10", jit_x86_64_asm:imulq(rcx, r10)
        ),
        ?_assertAsmEqual(
            <<16#4D, 16#0F, 16#AF, 16#D2>>, "imul %r10,%r10", jit_x86_64_asm:imulq(r10, r10)
        )
    ].

cmpl_test_() ->
    [
        ?_assertAsmEqual(
            <<16#83, 16#F8, 16#42>>, "cmp $0x42,%eax", jit_x86_64_asm:cmpl(16#42, rax)
        ),
        ?_assertAsmEqual(
            <<16#83, 16#F9, 16#42>>, "cmp $0x42,%ecx", jit_x86_64_asm:cmpl(16#42, rcx)
        ),
        ?_assertAsmEqual(
            <<16#83, 16#FA, 16#42>>, "cmp $0x42,%edx", jit_x86_64_asm:cmpl(16#42, rdx)
        ),
        ?_assertAsmEqual(
            <<16#83, 16#FE, 16#42>>, "cmp $0x42,%esi", jit_x86_64_asm:cmpl(16#42, rsi)
        ),
        ?_assertAsmEqual(
            <<16#83, 16#FF, 16#42>>, "cmp $0x42,%edi", jit_x86_64_asm:cmpl(16#42, rdi)
        ),
        ?_assertAsmEqual(
            <<16#41, 16#83, 16#F8, 16#42>>, "cmp $0x42,%r8d", jit_x86_64_asm:cmpl(16#42, r8)
        ),
        ?_assertAsmEqual(
            <<16#41, 16#83, 16#F9, 16#42>>, "cmp $0x42,%r9d", jit_x86_64_asm:cmpl(16#42, r9)
        ),
        ?_assertAsmEqual(
            <<16#41, 16#83, 16#FA, 16#42>>, "cmp $0x42,%r10d", jit_x86_64_asm:cmpl(16#42, r10)
        ),
        ?_assertAsmEqual(
            <<16#41, 16#83, 16#FB, 16#42>>, "cmp $0x42,%r11d", jit_x86_64_asm:cmpl(16#42, r11)
        )
    ].

orq_test_() ->
    [
        ?_assertAsmEqual(
            <<16#48, 16#83, 16#C8, 16#01>>, "orq $0x1,%rax", jit_x86_64_asm:orq(1, rax)
        ),
        ?_assertAsmEqual(
            <<16#49, 16#83, 16#C8, 16#42>>, "orq $0x42,%r8", jit_x86_64_asm:orq(16#42, r8)
        ),
        ?_assertAsmEqual(
            <<16#49, 16#83, 16#C9, 16#42>>, "orq $0x42,%r9", jit_x86_64_asm:orq(16#42, r9)
        ),
        ?_assertAsmEqual(
            <<16#49, 16#83, 16#CA, 16#42>>, "orq $0x42,%r10", jit_x86_64_asm:orq(16#42, r10)
        ),
        ?_assertAsmEqual(
            <<16#49, 16#83, 16#CB, 16#42>>, "orq $0x42,%r11", jit_x86_64_asm:orq(16#42, r11)
        ),
        ?_assertAsmEqual(
            <<16#48, 16#83, 16#C9, 16#42>>, "orq $0x42,%rcx", jit_x86_64_asm:orq(16#42, rcx)
        ),
        ?_assertAsmEqual(
            <<16#48, 16#83, 16#CA, 16#42>>, "orq $0x42,%rdx", jit_x86_64_asm:orq(16#42, rdx)
        ),
        ?_assertAsmEqual(
            <<16#48, 16#83, 16#CE, 16#42>>, "orq $0x42,%rsi", jit_x86_64_asm:orq(16#42, rsi)
        ),
        ?_assertAsmEqual(
            <<16#48, 16#83, 16#CF, 16#42>>, "orq $0x42,%rdi", jit_x86_64_asm:orq(16#42, rdi)
        ),
        % Test for orq with a 32-bit immediate value
        ?_assertAsmEqual(
            <<16#48, 16#0D, 16#12345678:32/little>>,
            "orq $0x12345678,%rax",
            jit_x86_64_asm:orq(16#12345678, rax)
        ),
        ?_assertAsmEqual(
            <<16#48, 16#81, 16#C9, 16#12345678:32/little>>,
            "orq $0x12345678,%rcx",
            jit_x86_64_asm:orq(16#12345678, rcx)
        ),
        ?_assertAsmEqual(
            <<16#49, 16#81, 16#C8, 16#12345678:32/little>>,
            "orq $0x12345678,%r8",
            jit_x86_64_asm:orq(16#12345678, r8)
        ),
        % orq reg, reg
        ?_assertAsmEqual(
            <<16#48, 16#09, 16#C8>>,
            "or %rcx,%rax",
            jit_x86_64_asm:orq(rcx, rax)
        ),
        ?_assertAsmEqual(
            <<16#4C, 16#09, 16#C0>>,
            "or %r8,%rax",
            jit_x86_64_asm:orq(r8, rax)
        ),
        ?_assertAsmEqual(
            <<16#49, 16#09, 16#C0>>,
            "or %rax,%r8",
            jit_x86_64_asm:orq(rax, r8)
        )
    ].

xorq_test_() ->
    [
        % xorq imm8, reg
        ?_assertAsmEqual(
            <<16#48, 16#83, 16#F0, 16#0F>>,
            "xor $0xf,%rax",
            jit_x86_64_asm:xorq(16#0F, rax)
        ),
        ?_assertAsmEqual(
            <<16#49, 16#83, 16#F0, 16#0F>>,
            "xor $0xf,%r8",
            jit_x86_64_asm:xorq(16#0F, r8)
        ),
        % xorq negative imm8 (sign-extended)
        ?_assertAsmEqual(
            <<16#48, 16#83, 16#F0, 16#F0>>,
            "xor $0xfffffffffffffff0,%rax",
            jit_x86_64_asm:xorq(-16, rax)
        ),
        ?_assertAsmEqual(
            <<16#49, 16#83, 16#F3, 16#F0>>,
            "xor $0xfffffffffffffff0,%r11",
            jit_x86_64_asm:xorq(-16, r11)
        ),
        % xorq imm32, rax (short encoding)
        ?_assertAsmEqual(
            <<16#48, 16#35, 16#78, 16#56, 16#34, 16#12>>,
            "xor $0x12345678,%rax",
            jit_x86_64_asm:xorq(16#12345678, rax)
        ),
        % xorq imm32, reg (general encoding)
        ?_assertAsmEqual(
            <<16#49, 16#81, 16#F3, 16#78, 16#56, 16#34, 16#12>>,
            "xor $0x12345678,%r11",
            jit_x86_64_asm:xorq(16#12345678, r11)
        ),
        ?_assertAsmEqual(
            <<16#48, 16#81, 16#F1, 16#78, 16#56, 16#34, 16#12>>,
            "xor $0x12345678,%rcx",
            jit_x86_64_asm:xorq(16#12345678, rcx)
        ),
        % xorq uint32 immediates (0x80000000-0xFFFFFFFF, normalized to signed before encoding)
        ?_assertAsmEqual(
            <<16#48, 16#35, 16#00, 16#00, 16#00, 16#80>>,
            "xor $-0x80000000,%rax",
            jit_x86_64_asm:xorq(16#80000000, rax)
        ),
        ?_assertAsmEqual(
            <<16#48, 16#83, 16#F1, 16#FF>>,
            "xor $-1,%rcx",
            jit_x86_64_asm:xorq(16#FFFFFFFF, rcx)
        ),
        ?_assertAsmEqual(
            <<16#49, 16#81, 16#F3, 16#00, 16#00, 16#00, 16#80>>,
            "xor $-0x80000000,%r11",
            jit_x86_64_asm:xorq(16#80000000, r11)
        ),
        % xorq reg, reg
        ?_assertAsmEqual(
            <<16#48, 16#31, 16#C8>>,
            "xor %rcx,%rax",
            jit_x86_64_asm:xorq(rcx, rax)
        ),
        ?_assertAsmEqual(
            <<16#4C, 16#31, 16#C0>>,
            "xor %r8,%rax",
            jit_x86_64_asm:xorq(r8, rax)
        ),
        ?_assertAsmEqual(
            <<16#49, 16#31, 16#C0>>,
            "xor %rax,%r8",
            jit_x86_64_asm:xorq(rax, r8)
        )
    ].

xorl_test_() ->
    [
        % xorl reg, reg (rax-rdi: 2 bytes, no REX)
        ?_assertAsmEqual(
            <<16#31, 16#C0>>,
            "xor %eax,%eax",
            jit_x86_64_asm:xorl(rax, rax)
        ),
        ?_assertAsmEqual(
            <<16#31, 16#C9>>,
            "xor %ecx,%ecx",
            jit_x86_64_asm:xorl(rcx, rcx)
        ),
        % xorl with r8-r15 (3 bytes, needs REX)
        ?_assertAsmEqual(
            <<16#45, 16#31, 16#C0>>,
            "xor %r8d,%r8d",
            jit_x86_64_asm:xorl(r8, r8)
        ),
        ?_assertAsmEqual(
            <<16#45, 16#31, 16#DB>>,
            "xor %r11d,%r11d",
            jit_x86_64_asm:xorl(r11, r11)
        ),
        % cross-register xorl
        ?_assertAsmEqual(
            <<16#31, 16#C8>>,
            "xor %ecx,%eax",
            jit_x86_64_asm:xorl(rcx, rax)
        ),
        ?_assertAsmEqual(
            <<16#44, 16#31, 16#C0>>,
            "xor %r8d,%eax",
            jit_x86_64_asm:xorl(r8, rax)
        )
    ].

pushq_test_() ->
    [
        ?_assertAsmEqual(<<16#50>>, "push %rax", jit_x86_64_asm:pushq(rax)),
        ?_assertAsmEqual(<<16#41, 16#50>>, "push %r8", jit_x86_64_asm:pushq(r8))
    ].

popq_test_() ->
    [
        ?_assertAsmEqual(<<16#58>>, "pop %rax", jit_x86_64_asm:popq(rax)),
        ?_assertAsmEqual(<<16#41, 16#58>>, "pop %r8", jit_x86_64_asm:popq(r8))
    ].

callq_test_() ->
    [
        ?_assertAsmEqual(<<16#FF, 16#D0>>, "call *%rax", jit_x86_64_asm:callq({rax})),
        ?_assertAsmEqual(<<16#FF, 16#D1>>, "call *%rcx", jit_x86_64_asm:callq({rcx})),
        ?_assertAsmEqual(<<16#FF, 16#D2>>, "call *%rdx", jit_x86_64_asm:callq({rdx})),
        ?_assertAsmEqual(<<16#FF, 16#D6>>, "call *%rsi", jit_x86_64_asm:callq({rsi})),
        ?_assertAsmEqual(<<16#FF, 16#D7>>, "call *%rdi", jit_x86_64_asm:callq({rdi})),
        ?_assertAsmEqual(<<16#41, 16#FF, 16#D0>>, "call *%r8", jit_x86_64_asm:callq({r8})),
        ?_assertAsmEqual(<<16#41, 16#FF, 16#D1>>, "call *%r9", jit_x86_64_asm:callq({r9})),
        ?_assertAsmEqual(<<16#41, 16#FF, 16#D2>>, "call *%r10", jit_x86_64_asm:callq({r10})),
        ?_assertAsmEqual(<<16#41, 16#FF, 16#D3>>, "call *%r11", jit_x86_64_asm:callq({r11})),
        % callq to the address that is in memory
        ?_assertAsmEqual(<<16#FF, 16#10>>, "call *(%rax)", jit_x86_64_asm:callq({0, rax})),
        ?_assertAsmEqual(
            <<16#FF, 16#50, 16#18>>, "call *0x18(%rax)", jit_x86_64_asm:callq({24, rax})
        ),
        ?_assertAsmEqual(
            <<16#FF, 16#93, 16#80, 16#03, 0, 0>>,
            "call *0x380(%rbx)",
            jit_x86_64_asm:callq({16#380, rbx})
        ),
        ?_assertAsmEqual(
            <<16#41, 16#FF, 16#55, 16#08>>, "call *0x8(%r13)", jit_x86_64_asm:callq({8, r13})
        )
    ].

jmpq_test_() ->
    [
        ?_assertAsmEqual(<<16#FF, 16#E0>>, "jmp *%rax", jit_x86_64_asm:jmpq({rax})),
        ?_assertAsmEqual(<<16#FF, 16#E1>>, "jmp *%rcx", jit_x86_64_asm:jmpq({rcx})),
        ?_assertAsmEqual(<<16#FF, 16#E2>>, "jmp *%rdx", jit_x86_64_asm:jmpq({rdx})),
        ?_assertAsmEqual(<<16#FF, 16#E6>>, "jmp *%rsi", jit_x86_64_asm:jmpq({rsi})),
        ?_assertAsmEqual(<<16#FF, 16#E7>>, "jmp *%rdi", jit_x86_64_asm:jmpq({rdi})),
        ?_assertAsmEqual(<<16#41, 16#FF, 16#E0>>, "jmp *%r8", jit_x86_64_asm:jmpq({r8})),
        ?_assertAsmEqual(<<16#41, 16#FF, 16#E1>>, "jmp *%r9", jit_x86_64_asm:jmpq({r9})),
        ?_assertAsmEqual(<<16#41, 16#FF, 16#E2>>, "jmp *%r10", jit_x86_64_asm:jmpq({r10})),
        ?_assertAsmEqual(<<16#41, 16#FF, 16#E3>>, "jmp *%r11", jit_x86_64_asm:jmpq({r11})),
        % jmpq through an address relative to the next instruction
        ?_assertAsmEqual(
            <<16#FF, 16#25, 16#10, 0, 0, 0>>, "jmp *0x10(%rip)", jit_x86_64_asm:jmpq({rip, 16})
        ),
        ?_assertAsmEqual(
            <<16#FF, 16#25, 16#00, 16#F0, 16#FF, 16#FF>>,
            "jmp *-0x1000(%rip)",
            jit_x86_64_asm:jmpq({rip, -4096})
        ),
        % jmpq memory-indirect with zero offset
        ?_assertAsmEqual(<<16#FF, 16#22>>, "jmp *(%rdx)", jit_x86_64_asm:jmpq({0, rdx})),
        ?_assertAsmEqual(<<16#FF, 16#20>>, "jmp *(%rax)", jit_x86_64_asm:jmpq({0, rax})),
        ?_assertAsmEqual(<<16#41, 16#FF, 16#20>>, "jmp *(%r8)", jit_x86_64_asm:jmpq({0, r8})),
        % jmpq memory-indirect with sint8 offset
        ?_assertAsmEqual(
            <<16#FF, 16#62, 16#10>>, "jmp *0x10(%rdx)", jit_x86_64_asm:jmpq({16, rdx})
        ),
        ?_assertAsmEqual(
            <<16#41, 16#FF, 16#60, 16#08>>, "jmp *0x8(%r8)", jit_x86_64_asm:jmpq({8, r8})
        )
    ].

load_rip_test_() ->
    [
        ?_assertAsmEqual(
            <<16#48, 16#8B, 16#05, 16#F0, 16#FF, 16#FF, 16#FF>>,
            "movq -0x10(%rip),%rax",
            jit_x86_64_asm:movq({rip, -16}, rax)
        ),
        ?_assertAsmEqual(
            <<16#4C, 16#8B, 16#1D, 16#00, 16#00, 16#00, 16#00>>,
            "movq 0x0(%rip),%r11",
            jit_x86_64_asm:movq({rip, 0}, r11)
        ),
        ?_assertAsmEqual(
            <<16#8B, 16#0D, 16#F0, 16#FF, 16#FF, 16#FF>>,
            "movl -0x10(%rip),%ecx",
            jit_x86_64_asm:movl({rip, -16}, rcx)
        ),
        ?_assertAsmEqual(
            <<16#44, 16#8B, 16#05, 16#00, 16#10, 16#00, 16#00>>,
            "movl 0x1000(%rip),%r8d",
            jit_x86_64_asm:movl({rip, 4096}, r8)
        )
    ].

leaq_rel32_test_() ->
    [
        ?_assertEqual(
            {3, <<16#48, 16#8D, 16#0D, 16#10, 0, 0, 0>>},
            jit_x86_64_asm:leaq_rel32({16, rip}, rcx)
        ),
        ?_assertEqual(
            {3, <<16#4C, 16#8D, 16#05, 16#10, 0, 0, 0>>},
            jit_x86_64_asm:leaq_rel32({16, rip}, r8)
        ),
        ?_assertEqual(
            {3, <<16#4C, 16#8D, 16#1D, 16#10, 0, 0, 0>>},
            jit_x86_64_asm:leaq_rel32({16, rip}, r11)
        )
    ].

leaq_test_() ->
    [
        % leaq with disp8, low registers
        ?_assertAsmEqual(
            <<16#48, 16#8D, 16#47, 16#10>>,
            "leaq 0x10(%rdi),%rax",
            jit_x86_64_asm:leaq({16, rdi}, rax)
        ),
        ?_assertAsmEqual(
            <<16#48, 16#8D, 16#41, 16#20>>,
            "leaq 0x20(%rcx),%rax",
            jit_x86_64_asm:leaq({32, rcx}, rax)
        ),
        ?_assertAsmEqual(
            <<16#48, 16#8D, 16#71, 16#7F>>,
            "leaq 0x7f(%rcx),%rsi",
            jit_x86_64_asm:leaq({127, rcx}, rsi)
        ),
        ?_assertAsmEqual(
            <<16#48, 16#8D, 16#77, 16#80>>,
            "leaq -0x80(%rdi),%rsi",
            jit_x86_64_asm:leaq({-128, rdi}, rsi)
        ),

        % leaq with disp8, high registers
        ?_assertAsmEqual(
            <<16#4C, 16#8D, 16#47, 16#10>>,
            "leaq 0x10(%rdi),%r8",
            jit_x86_64_asm:leaq({16, rdi}, r8)
        ),
        ?_assertAsmEqual(
            <<16#4C, 16#8D, 16#49, 16#20>>,
            "leaq 0x20(%rcx),%r9",
            jit_x86_64_asm:leaq({32, rcx}, r9)
        ),

        % leaq with disp32, low registers
        ?_assertAsmEqual(
            <<16#48, 16#8D, 16#87, 16#78, 16#56, 16#34, 16#12>>,
            "leaq 0x12345678(%rdi),%rax",
            jit_x86_64_asm:leaq({305419896, rdi}, rax)
        ),
        % leaq with disp32, high registers
        ?_assertAsmEqual(
            <<16#4C, 16#8D, 16#87, 16#78, 16#56, 16#34, 16#12>>,
            "leaq 0x12345678(%rdi),%r8",
            jit_x86_64_asm:leaq({305419896, rdi}, r8)
        ),
        % leaq with RIP-relative addressing (low registers)
        ?_assertAsmEqual(
            <<16#48, 16#8D, 16#05, 16#00, 16#00, 16#00, 16#00>>,
            "leaq 0x0(%rip),%rax",
            jit_x86_64_asm:leaq({rip, 0}, rax)
        ),
        ?_assertAsmEqual(
            <<16#48, 16#8D, 16#0D, 16#34, 16#12, 16#00, 16#00>>,
            "leaq 0x1234(%rip),%rcx",
            jit_x86_64_asm:leaq({rip, 16#1234}, rcx)
        ),
        % leaq with RIP-relative addressing (high registers)
        ?_assertAsmEqual(
            <<16#4C, 16#8D, 16#05, 16#78, 16#56, 16#34, 16#12>>,
            "leaq 0x12345678(%rip),%r8",
            jit_x86_64_asm:leaq({rip, 16#12345678}, r8)
        ),
        % leaq with RIP-relative addressing (negative offset)
        ?_assertAsmEqual(
            <<16#48, 16#8D, 16#0D, 16#FC, 16#FF, 16#FF, 16#FF>>,
            "leaq -0x4(%rip),%rcx",
            jit_x86_64_asm:leaq({rip, -4}, rcx)
        )
    ].

jz_test_() ->
    [
        ?_assertAsmEqual(<<16#74, 16#fc>>, "jz .-2", jit_x86_64_asm:jz(-2)),
        ?_assertAsmEqual(<<16#74, 16#80>>, "jz .-126", jit_x86_64_asm:jz(-126)),
        ?_assertAsmEqual(<<16#74, 16#7f>>, "jz .+129", jit_x86_64_asm:jz(129))
    ].

jz_rel8_test_() ->
    [
        ?_assertEqual(
            {1, jit_tests_common:asm(x86_64, <<16#74, 16#fc>>, "jz .-2")},
            jit_x86_64_asm:jz_rel8(-2)
        )
    ].

jge_test_() ->
    [
        ?_assertAsmEqual(<<16#7d, 16#f4>>, "jge .-10", jit_x86_64_asm:jge(-10))
    ].

jge_rel8_test_() ->
    [
        ?_assertEqual(
            {1, jit_tests_common:asm(x86_64, <<16#7d, 16#05>>, "jge .+7")},
            jit_x86_64_asm:jge_rel8(7)
        )
    ].

jb_test_() ->
    [
        ?_assertAsmEqual(<<16#72, 16#f4>>, "jb .-10", jit_x86_64_asm:jb(-10))
    ].

jb_rel8_test_() ->
    [
        ?_assertEqual(
            {1, jit_tests_common:asm(x86_64, <<16#72, 16#05>>, "jb .+7")},
            jit_x86_64_asm:jb_rel8(7)
        )
    ].

jae_test_() ->
    [
        ?_assertAsmEqual(<<16#73, 16#f4>>, "jae .-10", jit_x86_64_asm:jae(-10))
    ].

jae_rel8_test_() ->
    [
        ?_assertEqual(
            {1, jit_tests_common:asm(x86_64, <<16#73, 16#05>>, "jae .+7")},
            jit_x86_64_asm:jae_rel8(7)
        )
    ].

jle_test_() ->
    [
        ?_assertAsmEqual(<<16#7e, 16#f4>>, "jle .-10", jit_x86_64_asm:jle(-10))
    ].

jbe_test_() ->
    [
        ?_assertAsmEqual(<<16#76, 16#f4>>, "jbe .-10", jit_x86_64_asm:jbe(-10))
    ].

jbe_rel8_test_() ->
    [
        ?_assertEqual(
            {1, jit_tests_common:asm(x86_64, <<16#76, 16#05>>, "jbe .+7")},
            jit_x86_64_asm:jbe_rel8(7)
        )
    ].

jle_rel8_test_() ->
    [
        ?_assertEqual(
            {1, jit_tests_common:asm(x86_64, <<16#7e, 16#05>>, "jle .+7")},
            jit_x86_64_asm:jle_rel8(7)
        )
    ].

jmp_rel8_test_() ->
    [
        ?_assertEqual(
            {1, jit_tests_common:asm(x86_64, <<16#eb, 16#05>>, "jmp .+7")},
            jit_x86_64_asm:jmp_rel8(7)
        )
    ].

jmp_test_() ->
    [
        % Test short jump (8-bit)
        ?_assertAsmEqual(<<16#eb, 16#05>>, "jmp .+7", jit_x86_64_asm:jmp(7)),
        % Test boundary cases for short vs near jump selection

        % Last short jump (positive)
        ?_assertAsmEqual(<<16#eb, 16#7f>>, "jmp .+129", jit_x86_64_asm:jmp(129)),
        % First near jump (positive)
        ?_assertAsmEqual(
            <<16#e9, 16#7d, 16#00, 16#00, 16#00>>, "jmp .+130", jit_x86_64_asm:jmp(130)
        ),
        % Last short jump (negative)
        ?_assertAsmEqual(<<16#eb, 16#80>>, "jmp .-126", jit_x86_64_asm:jmp(-126)),
        % First near jump (negative)
        ?_assertAsmEqual(
            <<16#e9, 16#7c, 16#ff, 16#ff, 16#ff>>, "jmp .-127", jit_x86_64_asm:jmp(-127)
        )
    ].

andb_test_() ->
    [
        ?_assertAsmEqual(<<16#24, 16#01>>, "andb $0x1, %al", jit_x86_64_asm:andb(1, rax)),
        ?_assertAsmEqual(<<16#24, 16#80>>, "andb $0x80, %al", jit_x86_64_asm:andb(128, rax)),
        ?_assertAsmEqual(<<16#24, 16#ff>>, "andb $0xff, %al", jit_x86_64_asm:andb(-1, rax)),
        ?_assertAsmEqual(<<16#24, 16#ff>>, "andb $0xff, %al", jit_x86_64_asm:andb(255, rax)),
        ?_assertAsmEqual(<<16#80, 16#e1, 16#7f>>, "andb $0x7f, %cl", jit_x86_64_asm:andb(127, rcx)),
        ?_assertAsmEqual(<<16#80, 16#e1, 16#80>>, "andb $0x80, %cl", jit_x86_64_asm:andb(128, rcx)),
        ?_assertAsmEqual(<<16#80, 16#e1, 16#ff>>, "andb $0xff, %cl", jit_x86_64_asm:andb(-1, rcx)),
        ?_assertAsmEqual(<<16#80, 16#e1, 16#ff>>, "andb $0xff, %cl", jit_x86_64_asm:andb(255, rcx)),
        ?_assertAsmEqual(
            <<16#41, 16#80, 16#e0, 16#01>>, "andb $0x1, %r8b", jit_x86_64_asm:andb(1, r8)
        ),
        ?_assertAsmEqual(
            <<16#41, 16#80, 16#e1, 16#7f>>, "andb $0x7f, %r9b", jit_x86_64_asm:andb(127, r9)
        ),
        % rsi/rdi need a bare REX to name sil/dil rather than dh/bh
        ?_assertAsmEqual(
            <<16#40, 16#80, 16#e6, 16#7f>>, "andb $0x7f, %sil", jit_x86_64_asm:andb(127, rsi)
        ),
        ?_assertAsmEqual(
            <<16#40, 16#80, 16#e7, 16#7f>>, "andb $0x7f, %dil", jit_x86_64_asm:andb(127, rdi)
        )
    ].

movb_store_byte_reg_test_() ->
    [
        ?_assertAsmEqual(
            <<16#88, 16#00>>, "movb %al,(%rax)", jit_x86_64_asm:movb_store(rax, {0, rax})
        ),
        % rsi/rdi as the stored byte need a bare REX
        ?_assertAsmEqual(
            <<16#40, 16#88, 16#30>>, "movb %sil,(%rax)", jit_x86_64_asm:movb_store(rsi, {0, rax})
        ),
        ?_assertAsmEqual(
            <<16#40, 16#88, 16#38>>, "movb %dil,(%rax)", jit_x86_64_asm:movb_store(rdi, {0, rax})
        )
    ].

subq_test_() ->
    [
        % 8-bit immediates
        ?_assertAsmEqual(
            <<16#48, 16#83, 16#E8, 16#01>>, "subq $0x1, %rax", jit_x86_64_asm:subq(1, rax)
        ),
        ?_assertAsmEqual(
            <<16#48, 16#83, 16#E9, 16#01>>, "subq $0x1, %rcx", jit_x86_64_asm:subq(1, rcx)
        ),
        ?_assertAsmEqual(
            <<16#48, 16#83, 16#EA, 16#01>>, "subq $0x1, %rdx", jit_x86_64_asm:subq(1, rdx)
        ),
        ?_assertAsmEqual(
            <<16#48, 16#83, 16#EE, 16#01>>, "subq $0x1, %rsi", jit_x86_64_asm:subq(1, rsi)
        ),
        ?_assertAsmEqual(
            <<16#48, 16#83, 16#EF, 16#01>>, "subq $0x1, %rdi", jit_x86_64_asm:subq(1, rdi)
        ),
        ?_assertAsmEqual(
            <<16#49, 16#83, 16#E8, 16#01>>, "subq $0x1, %r8", jit_x86_64_asm:subq(1, r8)
        ),
        ?_assertAsmEqual(
            <<16#49, 16#83, 16#E9, 16#01>>, "subq $0x1, %r9", jit_x86_64_asm:subq(1, r9)
        ),
        ?_assertAsmEqual(
            <<16#49, 16#83, 16#EA, 16#01>>, "subq $0x1, %r10", jit_x86_64_asm:subq(1, r10)
        ),
        ?_assertAsmEqual(
            <<16#49, 16#83, 16#EB, 16#01>>, "subq $0x1, %r11", jit_x86_64_asm:subq(1, r11)
        ),
        % Register to register
        ?_assertAsmEqual(<<16#48, 16#29, 16#c1>>, "subq %rax, %rcx", jit_x86_64_asm:subq(rax, rcx)),
        ?_assertAsmEqual(<<16#49, 16#29, 16#c2>>, "subq %rax, %r10", jit_x86_64_asm:subq(rax, r10)),
        ?_assertAsmEqual(<<16#4c, 16#29, 16#c1>>, "subq %r8, %rcx", jit_x86_64_asm:subq(r8, rcx)),
        % 32-bit immediates
        ?_assertAsmEqual(
            <<16#48, 16#2D, 16#78, 16#56, 16#34, 16#12>>,
            "subq $0x12345678,%rax",
            jit_x86_64_asm:subq(16#12345678, rax)
        ),
        ?_assertAsmEqual(
            <<16#48, 16#81, 16#EE, 16#78, 16#56, 16#34, 16#12>>,
            "subq $0x12345678,%rsi",
            jit_x86_64_asm:subq(16#12345678, rsi)
        ),
        ?_assertAsmEqual(
            <<16#49, 16#81, 16#EB, 16#78, 16#56, 16#34, 16#12>>,
            "subq $0x12345678,%r11",
            jit_x86_64_asm:subq(16#12345678, r11)
        ),
        ?_assertAsmEqual(
            <<16#48, 16#2D, 16#88, 16#A9, 16#CB, 16#ED>>,
            "subq $-0x12345678,%rax",
            jit_x86_64_asm:subq(-16#12345678, rax)
        ),
        % 8-bit immediate forms
        ?_assertAsmEqual(
            <<16#48, 16#83, 16#e8, 16#0a>>, "subq $10, %rax", jit_x86_64_asm:subq(10, rax)
        ),
        ?_assertAsmEqual(
            <<16#48, 16#83, 16#e9, 16#05>>, "subq $5, %rcx", jit_x86_64_asm:subq(5, rcx)
        ),
        ?_assertAsmEqual(
            <<16#49, 16#83, 16#ea, 16#08>>, "subq $8, %r10", jit_x86_64_asm:subq(8, r10)
        ),
        ?_assertAsmEqual(
            <<16#49, 16#83, 16#eb, 16#7f>>, "subq $127, %r11", jit_x86_64_asm:subq(127, r11)
        ),
        % 32-bit immediate, special short form for %rax
        ?_assertAsmEqual(
            <<16#48, 16#2d, 16#00, 16#01, 16#00, 16#00>>,
            "subq $256, %rax",
            jit_x86_64_asm:subq(256, rax)
        ),
        ?_assertAsmEqual(
            <<16#48, 16#2d, 16#00, 16#04, 16#00, 16#00>>,
            "subq $1024, %rax",
            jit_x86_64_asm:subq(1024, rax)
        ),
        % 32-bit immediate forms for other registers
        ?_assertAsmEqual(
            <<16#48, 16#81, 16#e9, 16#00, 16#01, 16#00, 16#00>>,
            "subq $256, %rcx",
            jit_x86_64_asm:subq(256, rcx)
        ),
        ?_assertAsmEqual(
            <<16#49, 16#81, 16#ea, 16#00, 16#04, 16#00, 16#00>>,
            "subq $1024, %r10",
            jit_x86_64_asm:subq(1024, r10)
        ),
        ?_assertAsmEqual(
            <<16#49, 16#81, 16#eb, 16#00, 16#10, 16#00, 16#00>>,
            "subq $4096, %r11",
            jit_x86_64_asm:subq(4096, r11)
        )
    ].

incl_test_() ->
    [
        ?_assertAsmEqual(<<16#ff, 16#c1>>, "incl %ecx", jit_x86_64_asm:incl(rcx)),
        ?_assertAsmEqual(<<16#41, 16#ff, 16#c0>>, "incl %r8d", jit_x86_64_asm:incl(r8))
    ].

%% 32-bit instructions with two registers, or one register and memory
two_operands_32_bits_test_() ->
    [
        ?_assertAsmEqual(<<16#89, 16#f9>>, "movl %edi, %ecx", jit_x86_64_asm:movl(rdi, rcx)),
        ?_assertAsmEqual(<<16#44, 16#89, 16#c2>>, "movl %r8d, %edx", jit_x86_64_asm:movl(r8, rdx)),
        ?_assertAsmEqual(<<16#41, 16#89, 16#c0>>, "movl %eax, %r8d", jit_x86_64_asm:movl(rax, r8)),
        ?_assertAsmEqual(<<16#09, 16#f1>>, "orl %esi, %ecx", jit_x86_64_asm:orl(rsi, rcx)),
        ?_assertAsmEqual(
            <<16#45, 16#09, 16#c3>>, "orl %r8d, %r11d", jit_x86_64_asm:orl(r8, r11)
        ),
        ?_assertAsmEqual(
            <<16#41, 16#0b, 16#4e, 16#60>>,
            "orl 0x60(%r14), %ecx",
            jit_x86_64_asm:orl({16#60, r14}, rcx)
        ),
        ?_assertAsmEqual(
            <<16#45, 16#0b, 16#07>>, "orl (%r15), %r8d", jit_x86_64_asm:orl({0, r15}, r8)
        ),
        ?_assertAsmEqual(<<16#21, 16#ca>>, "andl %ecx, %edx", jit_x86_64_asm:andl(rcx, rdx)),
        ?_assertAsmEqual(
            <<16#45, 16#21, 16#da>>, "andl %r11d, %r10d", jit_x86_64_asm:andl(r11, r10)
        ),
        ?_assertAsmEqual(
            <<16#41, 16#23, 16#4e, 16#58>>,
            "andl 0x58(%r14), %ecx",
            jit_x86_64_asm:andl({16#58, r14}, rcx)
        ),
        ?_assertAsmEqual(
            <<16#45, 16#23, 16#07>>, "andl (%r15), %r8d", jit_x86_64_asm:andl({0, r15}, r8)
        ),
        ?_assertAsmEqual(
            <<16#41, 16#23, 16#97, 16#00, 16#01, 16#00, 16#00>>,
            "andl 0x100(%r15), %edx",
            jit_x86_64_asm:andl({16#100, r15}, rdx)
        )
    ].

%% Memory operands with an index and a displacement
indexed_operand_test_() ->
    [
        ?_assertAsmEqual(
            <<16#4c, 16#8b, 16#44, 16#17, 16#fe>>,
            "movq -2(%rdi,%rdx,1), %r8",
            jit_x86_64_asm:movq({-2, rdi, rdx, 1}, r8)
        ),
        ?_assertAsmEqual(
            <<16#4c, 16#3b, 16#44, 16#16, 16#fe>>,
            "cmpq -2(%rsi,%rdx,1), %r8",
            jit_x86_64_asm:cmpq({-2, rsi, rdx, 1}, r8)
        ),
        ?_assertAsmEqual(
            <<16#48, 16#3b, 16#0c, 16#ca>>,
            "cmpq (%rdx,%rcx,8), %rcx",
            jit_x86_64_asm:cmpq({0, rdx, rcx, 8}, rcx)
        ),
        ?_assertAsmEqual(
            <<16#4b, 16#8b, 16#84, 16#83, 16#00, 16#02, 16#00, 16#00>>,
            "movq 0x200(%r11,%r8,4), %rax",
            jit_x86_64_asm:movq({16#200, r11, r8, 4}, rax)
        ),
        %% r13 cannot be a base without a displacement
        ?_assertAsmEqual(
            <<16#49, 16#8b, 16#44, 16#4d, 16#00>>,
            "movq 0(%r13,%rcx,2), %rax",
            jit_x86_64_asm:movq({0, r13, rcx, 2}, rax)
        )
    ].

decl_test_() ->
    [
        ?_assertAsmEqual(<<16#ff, 16#4e, 16#10>>, "decl 0x10(%rsi)", jit_x86_64_asm:decl({16, rsi}))
    ].

orq_rel32_test_() ->
    [
        ?_assertEqual(
            {2,
                jit_tests_common:asm(
                    x86_64, <<16#48, 16#0d, 16#78, 16#56, 16#34, 16#12>>, "orq $0x12345678, %rax"
                )},
            jit_x86_64_asm:orq_rel32(16#12345678, rax)
        ),
        ?_assertEqual(
            {3,
                jit_tests_common:asm(
                    x86_64,
                    <<16#48, 16#81, 16#c9, 16#78, 16#56, 16#34, 16#12>>,
                    "orq $0x12345678, %rcx"
                )},
            jit_x86_64_asm:orq_rel32(16#12345678, rcx)
        ),
        ?_assertEqual(
            {3,
                jit_tests_common:asm(
                    x86_64,
                    <<16#49, 16#81, 16#c8, 16#78, 16#56, 16#34, 16#12>>,
                    "orq $0x12345678, %r8"
                )},
            jit_x86_64_asm:orq_rel32(16#12345678, r8)
        )
    ].

retq_test_() ->
    [
        ?_assertAsmEqual(<<16#c3>>, "retq", jit_x86_64_asm:retq())
    ].

xchgq_test_() ->
    [
        ?_assertAsmEqual(<<16#90>>, "xchg %rax,%rax", jit_x86_64_asm:xchgq(rax, rax)),
        ?_assertAsmEqual(<<16#48, 16#91>>, "xchg %rax,%rcx", jit_x86_64_asm:xchgq(rax, rcx)),
        ?_assertAsmEqual(<<16#48, 16#92>>, "xchg %rax,%rdx", jit_x86_64_asm:xchgq(rax, rdx)),
        ?_assertAsmEqual(<<16#48, 16#96>>, "xchg %rax,%rsi", jit_x86_64_asm:xchgq(rax, rsi)),
        ?_assertAsmEqual(<<16#48, 16#97>>, "xchg %rax,%rdi", jit_x86_64_asm:xchgq(rax, rdi)),
        ?_assertAsmEqual(<<16#49, 16#90>>, "xchg %rax,%r8", jit_x86_64_asm:xchgq(rax, r8)),
        ?_assertAsmEqual(<<16#49, 16#91>>, "xchg %rax,%r9", jit_x86_64_asm:xchgq(rax, r9)),
        ?_assertAsmEqual(<<16#49, 16#92>>, "xchg %rax,%r10", jit_x86_64_asm:xchgq(rax, r10)),
        ?_assertAsmEqual(<<16#49, 16#93>>, "xchg %rax,%r11", jit_x86_64_asm:xchgq(rax, r11)),

        % xchg reg, rax - commutative, should use same short encoding
        ?_assertAsmEqual(<<16#48, 16#91>>, "xchg %rcx,%rax", jit_x86_64_asm:xchgq(rcx, rax)),
        ?_assertAsmEqual(<<16#48, 16#92>>, "xchg %rdx,%rax", jit_x86_64_asm:xchgq(rdx, rax)),
        ?_assertAsmEqual(<<16#49, 16#91>>, "xchg %r9,%rax", jit_x86_64_asm:xchgq(r9, rax)),

        % xchg reg, reg - general form (REX.W + 0x87 /r)
        ?_assertAsmEqual(
            <<16#48, 16#87, 16#D1>>, "xchg %rdx,%rcx", jit_x86_64_asm:xchgq(rdx, rcx)
        ),
        ?_assertAsmEqual(
            <<16#48, 16#87, 16#F2>>, "xchg %rsi,%rdx", jit_x86_64_asm:xchgq(rsi, rdx)
        ),
        ?_assertAsmEqual(
            <<16#4C, 16#87, 16#C1>>, "xchg %r8,%rcx", jit_x86_64_asm:xchgq(r8, rcx)
        ),
        ?_assertAsmEqual(
            <<16#4D, 16#87, 16#C8>>, "xchg %r9,%r8", jit_x86_64_asm:xchgq(r9, r8)
        ),
        ?_assertAsmEqual(
            <<16#4D, 16#87, 16#D1>>, "xchg %r10,%r9", jit_x86_64_asm:xchgq(r10, r9)
        )
    ].

cqo_test_() ->
    [
        ?_assertAsmEqual(<<16#48, 16#99>>, "cqto", jit_x86_64_asm:cqo())
    ].

idivq_test_() ->
    [
        ?_assertAsmEqual(<<16#48, 16#F7, 16#F8>>, "idivq %rax", jit_x86_64_asm:idivq(rax)),
        ?_assertAsmEqual(<<16#48, 16#F7, 16#F9>>, "idivq %rcx", jit_x86_64_asm:idivq(rcx)),
        ?_assertAsmEqual(<<16#48, 16#F7, 16#FA>>, "idivq %rdx", jit_x86_64_asm:idivq(rdx)),
        ?_assertAsmEqual(<<16#48, 16#F7, 16#FE>>, "idivq %rsi", jit_x86_64_asm:idivq(rsi)),
        ?_assertAsmEqual(<<16#48, 16#F7, 16#FF>>, "idivq %rdi", jit_x86_64_asm:idivq(rdi)),
        ?_assertAsmEqual(<<16#49, 16#F7, 16#F8>>, "idivq %r8", jit_x86_64_asm:idivq(r8)),
        ?_assertAsmEqual(<<16#49, 16#F7, 16#F9>>, "idivq %r9", jit_x86_64_asm:idivq(r9)),
        ?_assertAsmEqual(<<16#49, 16#F7, 16#FA>>, "idivq %r10", jit_x86_64_asm:idivq(r10)),
        ?_assertAsmEqual(<<16#49, 16#F7, 16#FB>>, "idivq %r11", jit_x86_64_asm:idivq(r11))
    ].

sarq_test_() ->
    [
        ?_assertAsmEqual(
            <<16#48, 16#C1, 16#F8, 16#04>>, "sarq $0x4,%rax", jit_x86_64_asm:sarq(4, rax)
        ),
        ?_assertAsmEqual(
            <<16#48, 16#C1, 16#F9, 16#04>>, "sarq $0x4,%rcx", jit_x86_64_asm:sarq(4, rcx)
        ),
        ?_assertAsmEqual(
            <<16#48, 16#C1, 16#FA, 16#04>>, "sarq $0x4,%rdx", jit_x86_64_asm:sarq(4, rdx)
        ),
        ?_assertAsmEqual(
            <<16#48, 16#C1, 16#FE, 16#04>>, "sarq $0x4,%rsi", jit_x86_64_asm:sarq(4, rsi)
        ),
        ?_assertAsmEqual(
            <<16#48, 16#C1, 16#FF, 16#04>>, "sarq $0x4,%rdi", jit_x86_64_asm:sarq(4, rdi)
        ),
        ?_assertAsmEqual(
            <<16#49, 16#C1, 16#F8, 16#04>>, "sarq $0x4,%r8", jit_x86_64_asm:sarq(4, r8)
        ),
        ?_assertAsmEqual(
            <<16#49, 16#C1, 16#F9, 16#04>>, "sarq $0x4,%r9", jit_x86_64_asm:sarq(4, r9)
        ),
        ?_assertAsmEqual(
            <<16#49, 16#C1, 16#FA, 16#04>>, "sarq $0x4,%r10", jit_x86_64_asm:sarq(4, r10)
        ),
        ?_assertAsmEqual(
            <<16#49, 16#C1, 16#FB, 16#04>>, "sarq $0x4,%r11", jit_x86_64_asm:sarq(4, r11)
        ),
        % Variable shift by %cl
        ?_assertAsmEqual(<<16#48, 16#D3, 16#F8>>, "sarq %cl,%rax", jit_x86_64_asm:sarq(cl, rax)),
        ?_assertAsmEqual(<<16#48, 16#D3, 16#FF>>, "sarq %cl,%rdi", jit_x86_64_asm:sarq(cl, rdi)),
        ?_assertAsmEqual(<<16#49, 16#D3, 16#FA>>, "sarq %cl,%r10", jit_x86_64_asm:sarq(cl, r10))
    ].

movsd_load_test_() ->
    [
        % disp 0
        ?_assertAsmEqual(
            <<16#F2, 16#0F, 16#10, 16#00>>,
            "movsd (%rax),%xmm0",
            jit_x86_64_asm:movsd(xmm0, {0, rax})
        ),
        % disp8
        ?_assertAsmEqual(
            <<16#F2, 16#0F, 16#10, 16#40, 16#08>>,
            "movsd 0x8(%rax),%xmm0",
            jit_x86_64_asm:movsd(xmm0, {8, rax})
        ),
        ?_assertAsmEqual(
            <<16#F2, 16#0F, 16#10, 16#48, 16#78>>,
            "movsd 0x78(%rax),%xmm1",
            jit_x86_64_asm:movsd(xmm1, {120, rax})
        ),
        % disp32
        ?_assertAsmEqual(
            <<16#F2, 16#0F, 16#10, 16#80, 16#00, 16#10, 16#00, 16#00>>,
            "movsd 0x1000(%rax),%xmm0",
            jit_x86_64_asm:movsd(xmm0, {16#1000, rax})
        ),
        % offset of ctx->fr field (0xe8) from rdi
        ?_assertAsmEqual(
            <<16#F2, 16#0F, 16#10, 16#8F, 16#E8, 16#00, 16#00, 16#00>>,
            "movsd 0xe8(%rdi),%xmm1",
            jit_x86_64_asm:movsd(xmm1, {16#E8, rdi})
        ),
        % REX.R (xmm8-15) + REX.B (r8-r11 base), disp8
        ?_assertAsmEqual(
            <<16#F2, 16#45, 16#0F, 16#10, 16#4B, 16#10>>,
            "movsd 0x10(%r11),%xmm9",
            jit_x86_64_asm:movsd(xmm9, {16, r11})
        ),
        % REX.R + REX.B, disp32
        ?_assertAsmEqual(
            <<16#F2, 16#45, 16#0F, 16#10, 16#8B, 16#00, 16#01, 16#00, 16#00>>,
            "movsd 0x100(%r11),%xmm9",
            jit_x86_64_asm:movsd(xmm9, {16#100, r11})
        )
    ].

movsd_store_test_() ->
    [
        ?_assertAsmEqual(
            <<16#F2, 16#0F, 16#11, 16#07>>,
            "movsd %xmm0,(%rdi)",
            jit_x86_64_asm:movsd({0, rdi}, xmm0)
        ),
        ?_assertAsmEqual(
            <<16#F2, 16#0F, 16#11, 16#40, 16#18>>,
            "movsd %xmm0,0x18(%rax)",
            jit_x86_64_asm:movsd({24, rax}, xmm0)
        ),
        % REX.R (xmm15) + REX.B (r11), disp 0
        ?_assertAsmEqual(
            <<16#F2, 16#45, 16#0F, 16#11, 16#3B>>,
            "movsd %xmm15,(%r11)",
            jit_x86_64_asm:movsd({0, r11}, xmm15)
        ),
        % REX.R (xmm9) + REX.B (r11), disp32
        ?_assertAsmEqual(
            <<16#F2, 16#45, 16#0F, 16#11, 16#8B, 16#00, 16#10, 16#00, 16#00>>,
            "movsd %xmm9,0x1000(%r11)",
            jit_x86_64_asm:movsd({16#1000, r11}, xmm9)
        )
    ].

addsd_test_() ->
    [
        ?_assertAsmEqual(
            <<16#F2, 16#0F, 16#58, 16#C1>>,
            "addsd %xmm1,%xmm0",
            jit_x86_64_asm:addsd(xmm0, xmm1)
        ),
        % REX.B (source xmm8)
        ?_assertAsmEqual(
            <<16#F2, 16#41, 16#0F, 16#58, 16#C0>>,
            "addsd %xmm8,%xmm0",
            jit_x86_64_asm:addsd(xmm0, xmm8)
        )
    ].

subsd_test_() ->
    [
        ?_assertAsmEqual(
            <<16#F2, 16#0F, 16#5C, 16#C1>>,
            "subsd %xmm1,%xmm0",
            jit_x86_64_asm:subsd(xmm0, xmm1)
        )
    ].

mulsd_test_() ->
    [
        ?_assertAsmEqual(
            <<16#F2, 16#0F, 16#59, 16#C1>>,
            "mulsd %xmm1,%xmm0",
            jit_x86_64_asm:mulsd(xmm0, xmm1)
        ),
        % REX.R (dest xmm8) + REX.B (source xmm15)
        ?_assertAsmEqual(
            <<16#F2, 16#45, 16#0F, 16#59, 16#C7>>,
            "mulsd %xmm15,%xmm8",
            jit_x86_64_asm:mulsd(xmm8, xmm15)
        )
    ].

divsd_test_() ->
    [
        ?_assertAsmEqual(
            <<16#F2, 16#0F, 16#5E, 16#C1>>,
            "divsd %xmm1,%xmm0",
            jit_x86_64_asm:divsd(xmm0, xmm1)
        ),
        % REX.R + REX.B (both xmm15)
        ?_assertAsmEqual(
            <<16#F2, 16#45, 16#0F, 16#5E, 16#FF>>,
            "divsd %xmm15,%xmm15",
            jit_x86_64_asm:divsd(xmm15, xmm15)
        )
    ].

movsd_to_gpr_test_() ->
    [
        ?_assertAsmEqual(
            <<16#66, 16#48, 16#0F, 16#7E, 16#C0>>,
            "movq %xmm0,%rax",
            jit_x86_64_asm:movsd_to_gpr(rax, xmm0)
        ),
        ?_assertAsmEqual(
            <<16#66, 16#48, 16#0F, 16#7E, 16#C1>>,
            "movq %xmm0,%rcx",
            jit_x86_64_asm:movsd_to_gpr(rcx, xmm0)
        ),
        ?_assertAsmEqual(
            <<16#66, 16#48, 16#0F, 16#7E, 16#C6>>,
            "movq %xmm0,%rsi",
            jit_x86_64_asm:movsd_to_gpr(rsi, xmm0)
        ),
        % REX.B (dest r11)
        ?_assertAsmEqual(
            <<16#66, 16#49, 16#0F, 16#7E, 16#C3>>,
            "movq %xmm0,%r11",
            jit_x86_64_asm:movsd_to_gpr(r11, xmm0)
        )
    ].

cvtsi2sd_test_() ->
    [
        ?_assertAsmEqual(
            <<16#F2, 16#48, 16#0F, 16#2A, 16#C0>>,
            "cvtsi2sd %rax,%xmm0",
            jit_x86_64_asm:cvtsi2sd(xmm0, rax)
        ),
        ?_assertAsmEqual(
            <<16#F2, 16#48, 16#0F, 16#2A, 16#C1>>,
            "cvtsi2sd %rcx,%xmm0",
            jit_x86_64_asm:cvtsi2sd(xmm0, rcx)
        ),
        ?_assertAsmEqual(
            <<16#F2, 16#48, 16#0F, 16#2A, 16#CE>>,
            "cvtsi2sd %rsi,%xmm1",
            jit_x86_64_asm:cvtsi2sd(xmm1, rsi)
        ),
        % REX.B (source r11)
        ?_assertAsmEqual(
            <<16#F2, 16#49, 16#0F, 16#2A, 16#C3>>,
            "cvtsi2sd %r11,%xmm0",
            jit_x86_64_asm:cvtsi2sd(xmm0, r11)
        ),
        % REX.R (dest xmm8)
        ?_assertAsmEqual(
            <<16#F2, 16#4C, 16#0F, 16#2A, 16#C0>>,
            "cvtsi2sd %rax,%xmm8",
            jit_x86_64_asm:cvtsi2sd(xmm8, rax)
        ),
        % REX.R + REX.B (dest xmm15, source r11)
        ?_assertAsmEqual(
            <<16#F2, 16#4D, 16#0F, 16#2A, 16#FB>>,
            "cvtsi2sd %r11,%xmm15",
            jit_x86_64_asm:cvtsi2sd(xmm15, r11)
        )
    ].

setne_test_() ->
    [
        % rax/rcx/rdx need no REX (al/cl/dl)
        ?_assertAsmEqual(<<16#0F, 16#95, 16#C0>>, "setne %al", jit_x86_64_asm:setne(rax)),
        ?_assertAsmEqual(<<16#0F, 16#95, 16#C1>>, "setne %cl", jit_x86_64_asm:setne(rcx)),
        ?_assertAsmEqual(<<16#0F, 16#95, 16#C2>>, "setne %dl", jit_x86_64_asm:setne(rdx)),
        % rsi/rdi need a REX prefix to address sil/dil
        ?_assertAsmEqual(<<16#40, 16#0F, 16#95, 16#C6>>, "setne %sil", jit_x86_64_asm:setne(rsi)),
        ?_assertAsmEqual(<<16#40, 16#0F, 16#95, 16#C7>>, "setne %dil", jit_x86_64_asm:setne(rdi)),
        % r8..r11 use REX.B
        ?_assertAsmEqual(<<16#41, 16#0F, 16#95, 16#C0>>, "setne %r8b", jit_x86_64_asm:setne(r8)),
        ?_assertAsmEqual(<<16#41, 16#0F, 16#95, 16#C1>>, "setne %r9b", jit_x86_64_asm:setne(r9)),
        ?_assertAsmEqual(<<16#41, 16#0F, 16#95, 16#C2>>, "setne %r10b", jit_x86_64_asm:setne(r10)),
        ?_assertAsmEqual(<<16#41, 16#0F, 16#95, 16#C3>>, "setne %r11b", jit_x86_64_asm:setne(r11))
    ].
