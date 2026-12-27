%
% This file is part of AtomVM.
%
% Copyright 2026 Paul Guyot <pguyot@kallisys.net>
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

%%-----------------------------------------------------------------------------
%% @doc Layout of the constants of a module that generated code reads.
%%
%% The loader puts them in a single block (`module->constants', see
%% `struct Module' and `module_alloc_constants' in module.c), at offsets that
%% only depend on how many of each the module has:
%%
%% <ul>
%% <li>the terms of its atoms, 32 bits each on every architecture. Atoms are
%% numbered from 1, the first word is not used;</li>
%% <li>pointers to the functions it imports, aligned to the size of a
%% word;</li>
%% <li>its literals, a term each, that is 0 until the literal is first
%% loaded.</li>
%% </ul>
%%
%% On aarch64, x86_64 and arm32 the loader puts the block just before the code, and
%% generated code reads it relatively to its own address, at the offsets that the
%% `code_*' functions give, which are from the start of the code. There, what the
%% loader knows of the module itself is after the literals and, on 64-bit targets,
%% the block has a `struct ImportSlot' instead of a pointer for each imported
%% function.
%%
%% The numbers are stored with the native code and the loader compares them with
%% those of the module, so that code never runs with another layout than the one
%% it was compiled for.
%% @end
%%-----------------------------------------------------------------------------
-module(jit_constants).

-export([
    atom_offset/1,
    import_offset/3,
    literal_offset/3,
    size/2,
    size_before_code/2,
    code_atom_offset/3,
    code_import_offset/3,
    code_literal_offset/3,
    code_module_offset/2,
    import_field_offset/1,
    encode_counts/1
]).

-export_type([counts/0, import_field/0]).

%% Words of struct NativeCodeMapHeader in sys.h
-define(NATIVE_CODE_MAP_HEADER_WORDS, 2).

%% Words of struct ModuleCodeConstants in module.h
-define(MODULE_CODE_CONSTANTS_WORDS, 3).

%% Words of struct ImportSlot in module.h, that 64-bit targets have
-define(IMPORT_SLOT_WORDS, 5).

%% Numbers of atoms, imported functions and literals
-type counts() :: {non_neg_integer(), non_neg_integer(), non_neg_integer()}.

-type import_field() :: call | tail_call | module | function | arity.

%% @doc Offset of the term of an atom.
-spec atom_offset(Index :: non_neg_integer()) -> non_neg_integer().
atom_offset(Index) ->
    Index * 4.

%% @doc Offset of the pointer to an imported function.
-spec import_offset(counts(), WordSize :: 4 | 8, Index :: non_neg_integer()) -> non_neg_integer().
import_offset({AtomsCount, ImportsCount, _LiteralsCount}, WordSize, Index) when
    Index < ImportsCount
->
    imports_offset(AtomsCount, WordSize) + Index * WordSize.

%% @doc Offset of a literal.
-spec literal_offset(counts(), WordSize :: 4 | 8, Index :: non_neg_integer()) -> non_neg_integer().
literal_offset({AtomsCount, ImportsCount, LiteralsCount}, WordSize, Index) when
    Index < LiteralsCount
->
    imports_offset(AtomsCount, WordSize) + (ImportsCount + Index) * WordSize.

%% @doc Size of the block.
-spec size(counts(), WordSize :: 4 | 8) -> pos_integer().
size({AtomsCount, ImportsCount, LiteralsCount}, WordSize) ->
    imports_offset(AtomsCount, WordSize) + (ImportsCount + LiteralsCount) * WordSize.

%% @doc Size of all the constants that are before the code, for the backends that
%% have them there.
-spec size_before_code(counts(), WordSize :: 4 | 8) -> pos_integer().
size_before_code({AtomsCount, ImportsCount, LiteralsCount}, WordSize) ->
    Words =
        ImportsCount * code_import_words(WordSize) + LiteralsCount + ?MODULE_CODE_CONSTANTS_WORDS,
    imports_offset(AtomsCount, WordSize) + Words * WordSize.

%% @doc Offset of a field in the slot of an imported function: the addresses to
%% branch to for a call and for a tail call, the module they belong to (only the VM
%% reads it), the C function of a BIF, or of a NIF (aarch64), and the arity, that has
%% 32 bits.
-spec import_field_offset(import_field()) -> non_neg_integer().
import_field_offset(call) -> 0;
import_field_offset(tail_call) -> 8;
import_field_offset(module) -> 16;
import_field_offset(function) -> 24;
import_field_offset(arity) -> 32.

%% @doc Offset from the start of the code of the term of an atom, for the same
%% backends. The start of the code is aligned to 4 KiB at least.
-spec code_atom_offset(counts(), WordSize :: 4 | 8, Index :: non_neg_integer()) -> neg_integer().
code_atom_offset(Counts, WordSize, Index) ->
    code_offset(Counts, WordSize) + atom_offset(Index).

%% @doc Offset from the start of the code of the slot of an imported function (see
%% `import_field_offset/1'), or of the pointer to it on 32-bit targets, for the same
%% backends.
-spec code_import_offset(counts(), WordSize :: 4 | 8, Index :: non_neg_integer()) ->
    neg_integer().
code_import_offset({AtomsCount, ImportsCount, _LiteralsCount} = Counts, WordSize, Index) when
    Index < ImportsCount
->
    code_offset(Counts, WordSize) + imports_offset(AtomsCount, WordSize) +
        Index * code_import_words(WordSize) * WordSize.

%% @doc Offset from the start of the code of a literal, for the same backends.
-spec code_literal_offset(counts(), WordSize :: 4 | 8, Index :: non_neg_integer()) ->
    neg_integer().
code_literal_offset({AtomsCount, ImportsCount, LiteralsCount} = Counts, WordSize, Index) when
    Index < LiteralsCount
->
    code_offset(Counts, WordSize) + imports_offset(AtomsCount, WordSize) +
        (ImportsCount * code_import_words(WordSize) + Index) * WordSize.

%% @doc Offset from the start of the code of what the loader knows of the module,
%% for the same backends: its address, what continuation pointers to it start
%% from, and the catch id of its label 0, that has 32 bits.
-spec code_module_offset(module | cp_base | catch_labels_base, WordSize :: 4 | 8) -> neg_integer().
code_module_offset(cp_base, WordSize) -> -(?NATIVE_CODE_MAP_HEADER_WORDS + 1) * WordSize;
code_module_offset(catch_labels_base, WordSize) -> -(?NATIVE_CODE_MAP_HEADER_WORDS + 2) * WordSize;
code_module_offset(module, WordSize) -> -(?NATIVE_CODE_MAP_HEADER_WORDS + 3) * WordSize.

%% @doc The numbers as they are stored with native code.
-spec encode_counts(counts()) -> binary().
encode_counts({AtomsCount, ImportsCount, LiteralsCount}) ->
    <<AtomsCount:32, ImportsCount:32, LiteralsCount:32>>.

%% @private
%% The header of the memory the constants are mapped to is just before the code
code_offset(Counts, WordSize) ->
    -(size_before_code(Counts, WordSize) + ?NATIVE_CODE_MAP_HEADER_WORDS * WordSize).

%% @private
code_import_words(8) -> ?IMPORT_SLOT_WORDS;
code_import_words(4) -> 1.

%% @private
imports_offset(AtomsCount, WordSize) ->
    ((AtomsCount + 1) * 4 + WordSize - 1) band (-WordSize).
