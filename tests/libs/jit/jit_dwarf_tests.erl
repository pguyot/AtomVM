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

-module(jit_dwarf_tests).

-include_lib("eunit/include/eunit.hrl").
-include("../../../libs/jit/src/opcodes.hrl").

basic_dwarf_state_test() ->
    % Create a basic DWARF state
    State = jit_dwarf:new(jit_armv6m, test_module, jit_stream_binary, 1024),

    % Add some test data
    State1 = jit_dwarf:opcode(State, ?OP_FUNC_INFO),
    State2 = jit_dwarf:function(State1, get_value, 2),
    State3 = jit_dwarf:line(State2, 42),

    % Verify state contains our data
    ?assert(is_tuple(State3)),

    % Test stream interface
    Stream = jit_dwarf:stream(State3),
    ?assert(is_binary(Stream)).

elf_generation_test() ->
    % Create state with some debug info
    State = jit_dwarf:new(jit_armv6m, test_module, jit_stream_binary, 1024),
    % Some opcode
    State1 = jit_dwarf:opcode(State, <<"test_opcode/2">>),
    State2 = jit_dwarf:function(State1, test_func, 1),
    State3 = jit_dwarf:line(State2, 100),

    % Generate ELF
    case jit_dwarf:elf(State3, <<>>) of
        false ->
            ok;
        {ok, _TextSectionOffset, ElfBinary} ->
            % Verify ELF magic
            <<127, $E, $L, $F, _Rest/binary>> = ElfBinary,

            % Verify ELF header structure
            ?assert(byte_size(ElfBinary) >= 52),

            % Extract and verify key header fields
            <<_Magic:4/binary, Class, Endian, _Version, _OSABI, _ABIVersion:8/binary,
                Type:16/little, Machine:16/little, _ElfVersion:32/little, _Entry:32/little,
                _PHOff:32/little, SHOff:32/little, _Flags:32/little, EHSize:16/little,
                _PHEntSize:16/little, _PHNum:16/little, _SHEntSize:16/little, SHNum:16/little,
                _SHStrNdx:16/little, _/binary>> = ElfBinary,

            % Verify basic ELF structure

            % ELFCLASS32
            ?assertEqual(1, Class),
            % ELFDATA2LSB
            ?assertEqual(1, Endian),
            % ET_REL
            ?assertEqual(1, Type),
            % EM_ARM
            ?assertEqual(40, Machine),
            % ELF header size
            ?assertEqual(52, EHSize),

            % Verify we have the expected sections

            % null + 4 debug sections + shstrtab
            ?assert(SHNum >= 6),
            % Section headers after ELF header
            ?assert(SHOff > 52),

            % Verify the ELF is complete (section headers exist)

            % Headers should exist
            ExpectedMinSize = SHOff + (SHNum * 40),
            ?assert(byte_size(ElfBinary) >= ExpectedMinSize)
    end.

section_header_test() ->
    State = jit_dwarf:new(jit_armv6m, test_module, jit_stream_binary, 1024),
    State1 = jit_dwarf:function(State, main, 0),

    case jit_dwarf:elf(State1, <<>>) of
        false ->
            ok;
        {ok, _TextSectionOffset, ElfBinary} ->
            % Extract section header info from ELF header (parse full header)
            <<_ElfMagic:16/binary, _Type:16/little, _Machine:16/little, _Version:32/little,
                _Entry:32/little, _PHOff:32/little, SHOff:32/little, _Flags:32/little,
                _EHSize:16/little, _PHEntSize:16/little, _PHNum:16/little, _SHEntSize:16/little,
                SHNum:16/little, _SHStrNdx:16/little, _Rest/binary>> = ElfBinary,

            % Verify we can read section headers
            SectionHeadersSize = SHNum * 40,
            SectionHeadersStart = SHOff,

            ?assert(byte_size(ElfBinary) >= SectionHeadersStart + SectionHeadersSize),

            % Extract first section header (should be null)
            <<_:SectionHeadersStart/binary, NullHeader:40/binary, _/binary>> = ElfBinary,
            % All zeros
            ?assertEqual(binary:copy(<<0>>, 40), NullHeader)
    end.

string_table_test() ->
    State = jit_dwarf:new(jit_armv6m, string_test, jit_stream_binary, 1024),

    case jit_dwarf:elf(State, <<>>) of
        false ->
            ok;
        {ok, _TextSectionOffset, ElfBinary} ->
            % Find string table section - parse ELF header
            <<_ElfMagic2:16/binary, _Type2:16/little, _Machine2:16/little, _Version2:32/little,
                _Entry2:32/little, _PHOff2:32/little, SHOff:32/little, _Flags2:32/little,
                _EHSize2:16/little, _PHEntSize2:16/little, _PHNum2:16/little, _SHEntSize2:16/little,
                _SHNum:16/little, SHStrNdx:16/little, _Rest2/binary>> = ElfBinary,

            % Extract string table section header
            StrTabHeaderOffset = SHOff + (SHStrNdx * 40),
            <<_:StrTabHeaderOffset/binary, _StrName:32/little, _StrType:32/little,
                _StrFlags:32/little, _StrAddr:32/little, StrOffset:32/little, StrSize:32/little,
                _/binary>> = ElfBinary,

            % Extract string table data
            <<_:StrOffset/binary, StringTable:StrSize/binary, _/binary>> = ElfBinary,

            % Verify string table contains expected section names
            StrTabStrings = binary:split(StringTable, <<0>>, [global]),

            ?assert(lists:member(<<".debug_info">>, StrTabStrings)),
            ?assert(lists:member(<<".shstrtab">>, StrTabStrings))
    end.

elf_with_text_test() ->
    % Test the new elf_with_text/2 function that creates complete ELF with .text section
    State = jit_dwarf:new(jit_x86_64, test_module, jit_stream_binary, 1024),

    % Some dummy x86_64 native code (mov rax, 1; ret)
    NativeCode = <<16#48, 16#c7, 16#c0, 16#01, 16#00, 16#00, 16#00, 16#c3>>,

    % Generate complete ELF with debug info and .text section
    case jit_dwarf:elf(State, NativeCode) of
        false ->
            ok;
        {ok, _TextSectionOffset, CombinedELF} ->
            % Verify ELF magic
            <<127, $E, $L, $F, _Rest/binary>> = CombinedELF,

            % Parse 64-bit ELF header to check section count
            % (null + .text + 5 debug sections + .symtab + .strtab + .shstrtab = 10)
            <<_ElfMagic:16/binary, _Type:16/little, _Machine:16/little, _Version:32/little,
                _Entry:64/little, _PHOff:64/little, _SHOff:64/little, _Flags:32/little,
                _EHSize:16/little, _PHEntSize:16/little, _PHNum:16/little, _SHEntSize:16/little,
                SHNum:16/little, _SHStrNdx:16/little, _/binary>> = CombinedELF,

            % Should have 11 sections total (null + .text + 5 debug + .debug_loc + .symtab + .strtab + .shstrtab)
            ?assertEqual(11, SHNum),

            % Verify the native code is present in the binary
            ?assert(binary:match(CombinedELF, NativeCode) =/= nomatch),

            % Verify ELF is larger due to added .text section
            {ok, _, DebugOnlyELF} = jit_dwarf:elf(State, <<>>),
            ?assert(byte_size(CombinedELF) > byte_size(DebugOnlyELF))
    end.

text_section_properties_test() ->
    % Test that the .text section has proper properties (use armv6m for 32-bit ELF)
    State = jit_dwarf:new(jit_armv6m, test_module, jit_stream_binary, 1024),

    % Some dummy native code
    NativeCode = <<16#00, 16#bf, 16#00, 16#bf>>,

    case jit_dwarf:elf(State, NativeCode) of
        false ->
            ok;
        {ok, _TextSectionOffset, CombinedELF} ->
            % Parse 32-bit ELF to find .text section
            <<_ElfMagic:16/binary, _Type:16/little, _Machine:16/little, _Version:32/little,
                _Entry:32/little, _PHOff:32/little, SHOff:32/little, _Flags:32/little,
                _EHSize:16/little, _PHEntSize:16/little, _PHNum:16/little, _SHEntSize:16/little,
                SHNum:16/little, SHStrNdx:16/little, RestOfFile/binary>> = CombinedELF,

            % Extract section headers
            SectionHeadersStart = SHOff - 52,
            <<_SectionData:SectionHeadersStart/binary, SectionHeaders/binary>> = RestOfFile,

            % Extract string table to find .text section by name
            StringTableHeaderOffset = SHStrNdx * 40,
            <<_:StringTableHeaderOffset/binary, _StrName:32/little, _StrType:32/little,
                _StrFlags:32/little, _StrAddr:32/little, StrOffset:32/little, StrSize:32/little,
                _/binary>> = SectionHeaders,

            % Extract string table content
            StrTableFileOffset = StrOffset - 52,
            <<_:StrTableFileOffset/binary, StringTable:StrSize/binary, _/binary>> = _SectionData,

            % Find .text section by scanning all section headers
            TextSectionFound = find_text_section(SectionHeaders, StringTable, SHNum, 0),
            ?assert(TextSectionFound =/= not_found),

            {TextType, TextFlags, TextSize, TextAddr} = TextSectionFound,

            % Verify .text section properties
            SHT_PROGBITS = 1,
            SHF_ALLOC = 2,
            SHF_EXECINSTR = 4,
            ExpectedFlags = SHF_ALLOC bor SHF_EXECINSTR,

            ?assertEqual(SHT_PROGBITS, TextType),
            ?assertEqual(ExpectedFlags, TextFlags),
            ?assertEqual(byte_size(NativeCode), TextSize),
            % Should be 0 for relocatable
            ?assertEqual(0, TextAddr)
    end.

different_architectures_test() ->
    % Test elf_with_text with different JIT backends
    Backends = [jit_x86_64, jit_aarch64, jit_armv6m, jit_riscv32],
    % Simple nop instruction
    NativeCode = <<16#90>>,

    lists:foreach(
        fun(Backend) ->
            State = jit_dwarf:new(Backend, test_module, jit_stream_binary, 1024),
            case jit_dwarf:elf(State, NativeCode) of
                false ->
                    ok;
                {ok, _TextSectionOffset, CombinedELF} ->
                    % Verify ELF magic and basic structure
                    <<127, $E, $L, $F, _Rest/binary>> = CombinedELF,
                    % Verify native code is present
                    ?assert(binary:match(CombinedELF, NativeCode) =/= nomatch)
            end
        end,
        Backends
    ).

% Regression test for the Context `x' array offset used in the synthetic DWARF
% type and the x-register location lists. This offset must match
% offsetof(Context, x), which is pinned to each backend's ?X_REG macro by static
% asserts in jit.c. When the Context layout changed (generational GC), these
% offsets drifted (0x30/0x18 vs the real 0x58/0x2C), which silently broke
% `ctx->x[N]' evaluation under lldb. Deriving from ?X_REG keeps them in sync.
dwarf_x_reg_offset_test() ->
    % {Backend, ExpectedXOffset} matching offsetof(Context, x) per word size.
    Expected = [
        {jit_x86_64, 16#58},
        {jit_aarch64, 16#58},
        {jit_armv6m, 16#2C},
        {jit_riscv32, 16#2C}
    ],
    lists:foreach(
        fun({Backend, XOffset}) ->
            ?assertEqual(XOffset, Backend:dwarf_x_reg_offset())
        end,
        Expected
    ).

% The x registers that are in CPU registers and not in memory while native code runs
% are always there for a debugger, as is a variable that is one of them. The others
% are in a CPU register only where the code says so.
x_reg_locations_test() ->
    State0 = jit_dwarf:new(jit_aarch64, test_module, jit_stream_binary, 1024),
    State1 = jit_dwarf:function(State0, test_func, 5),
    State2 = jit_dwarf:variables(State1, [
        {<<"InX3">>, {x, 3}}, {<<"InX4">>, {x, 4}}
    ]),
    % x4 is in r7 for the first opcode only
    State3 = jit_dwarf:append(jit_dwarf:opcode(State2, ?OP_MOVE, [{4, 7}]), <<0:64>>),
    State4 = jit_dwarf:append(jit_dwarf:opcode(State3, ?OP_MOVE, []), <<0:64>>),
    State5 = jit_dwarf:opcode(State4, ?OP_RETURN, []),
    NativeCode = jit_dwarf:stream(State5),
    % An opcode has at least 4 bytes
    CodeEnd = byte_size(NativeCode) + 4,
    Reg = fun(N) -> <<(16#50 + N)>> end,
    % DW_OP_breg21, that has ctx, and the offset of x4 in it as a SLEB128
    X4 = <<(16#70 + 21), 16#F8, 0>>,
    case jit_dwarf:elf(State5, NativeCode) of
        false ->
            ok;
        {ok, _TextSectionOffset, ELF} ->
            Lists = location_lists(find_section_64(<<".debug_loc">>, ELF)),
            ?assertEqual(
                [[{0, CodeEnd, Reg(N)}] || N <- [25, 26, 27, 28]],
                lists:sublist(Lists, 4)
            ),
            [{0, 8, X4First} | _] = lists:nth(5, Lists),
            ?assertEqual(Reg(7), X4First),
            [InX3, InX4] = lists:nthtail(length(Lists) - 2, Lists),
            ?assertEqual([{0, CodeEnd, Reg(28)}], InX3),
            ?assertEqual([{0, CodeEnd, X4}], InX4)
    end.

% A debugger finds ctx in its register, and the x registers from there: both follow the
% register that native code has ctx in, which is r9 on arm32.
arm32_ctx_register_test() ->
    State0 = jit_dwarf:new(jit_arm32, test_module, jit_stream_binary, 1024),
    State1 = jit_dwarf:function(State0, test_func, 1),
    % x0 is in memory for the first opcode, and in r6 for the second one
    State2 = jit_dwarf:append(jit_dwarf:opcode(State1, ?OP_MOVE, []), <<0:32>>),
    State3 = jit_dwarf:append(jit_dwarf:opcode(State2, ?OP_MOVE, [{0, 6}]), <<0:32>>),
    State4 = jit_dwarf:opcode(State3, ?OP_RETURN, []),
    case jit_dwarf:elf(State4, jit_dwarf:stream(State4)) of
        false ->
            ok;
        {ok, _TextSectionOffset, ELF} ->
            [_, <<_CtxType:32/little, ExprSize, CtxExpr:ExprSize/binary, _/binary>> | _] =
                binary:split(find_section_32(<<".debug_info">>, ELF), <<"ctx", 0>>, []),
            % DW_OP_reg9
            ?assertEqual(<<(16#50 + 9)>>, CtxExpr),
            % DW_OP_breg9 and the offset of x0 in ctx as a SLEB128, then DW_OP_reg6
            <<0:32, 4:32/little, 2:16/little, X0First:2/binary, 4:32/little, 8:32/little,
                1:16/little, X0Then:1/binary, _/binary>> = find_section_32(<<".debug_loc">>, ELF),
            ?assertEqual(<<(16#70 + 9), 16#2C>>, X0First),
            ?assertEqual(<<(16#50 + 6)>>, X0Then)
    end.

find_section_32(Name, ELF) ->
    <<_:32/binary, SHOff:32/little, _:12/binary, SHNum:16/little, SHStrNdx:16/little, _/binary>> =
        ELF,
    Section = fun(Index) ->
        Skip = SHOff + Index * 40,
        <<_:Skip/binary, NameOffset:32/little, _:12/binary, Offset:32/little, Size:32/little,
            _/binary>> = ELF,
        {NameOffset, binary:part(ELF, Offset, Size)}
    end,
    find_section(Name, Section, SHNum, SHStrNdx).

find_section_64(Name, ELF) ->
    <<_:40/binary, SHOff:64/little, _:12/binary, SHNum:16/little, SHStrNdx:16/little, _/binary>> =
        ELF,
    Section = fun(Index) ->
        Skip = SHOff + Index * 64,
        <<_:Skip/binary, NameOffset:32/little, _:20/binary, Offset:64/little, Size:64/little,
            _/binary>> = ELF,
        {NameOffset, binary:part(ELF, Offset, Size)}
    end,
    find_section(Name, Section, SHNum, SHStrNdx).

find_section(Name, Section, SHNum, SHStrNdx) ->
    {_, Names} = Section(SHStrNdx),
    [Content] = [
        Content
     || {NameOffset, Content} <- [Section(I) || I <- lists:seq(1, SHNum - 1)],
        extract_string_at_offset(Names, NameOffset) =:= Name
    ],
    Content.

location_lists(<<>>) ->
    [];
location_lists(DebugLoc) ->
    {List, Rest} = location_list(DebugLoc),
    [List | location_lists(Rest)].

location_list(<<0:64, 0:64, Rest/binary>>) ->
    {[], Rest};
location_list(<<Start:64/little, End:64/little, Size:16/little, Expr:Size/binary, Rest/binary>>) ->
    {List, Tail} = location_list(Rest),
    {[{Start, End, Expr} | List], Tail}.

% Helper function to find .text section in ELF
find_text_section(_Headers, _StringTable, 0, _Index) ->
    not_found;
find_text_section(Headers, StringTable, Remaining, Index) ->
    HeaderOffset = Index * 40,
    <<_:HeaderOffset/binary, NameOffset:32/little, Type:32/little, Flags:32/little, Addr:32/little,
        _Offset:32/little, Size:32/little, _/binary>> = Headers,

    % Extract section name from string table
    SectionName = extract_string_at_offset(StringTable, NameOffset),

    case SectionName of
        <<".text">> ->
            {Type, Flags, Size, Addr};
        _ ->
            find_text_section(Headers, StringTable, Remaining - 1, Index + 1)
    end.

% Helper function to extract null-terminated string at given offset
extract_string_at_offset(StringTable, Offset) ->
    <<_:Offset/binary, Rest/binary>> = StringTable,
    [String | _] = binary:split(Rest, <<0>>, []),
    String.
