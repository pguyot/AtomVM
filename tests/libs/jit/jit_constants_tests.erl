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

-module(jit_constants_tests).

-include_lib("eunit/include/eunit.hrl").

-include("jit/include/jit.hrl").

-export([use_constants/2]).

offsets_test_() ->
    [
        {"atoms", fun() ->
            ?assertEqual(4, jit_constants:atom_offset(1)),
            ?assertEqual(4000, jit_constants:atom_offset(1000))
        end},
        {"imported functions and literals, 32 bits", fun() ->
            ?assertEqual(16, jit_constants:import_offset({3, 2, 1}, 4, 0)),
            ?assertEqual(20, jit_constants:import_offset({3, 2, 1}, 4, 1)),
            ?assertEqual(24, jit_constants:literal_offset({3, 2, 1}, 4, 0)),
            ?assertEqual(20, jit_constants:import_offset({4, 2, 1}, 4, 0)),
            ?assertEqual(28, jit_constants:literal_offset({4, 2, 1}, 4, 0))
        end},
        {"imported functions and literals, 64 bits", fun() ->
            ?assertEqual(16, jit_constants:import_offset({3, 2, 1}, 8, 0)),
            ?assertEqual(24, jit_constants:import_offset({3, 2, 1}, 8, 1)),
            ?assertEqual(32, jit_constants:literal_offset({3, 2, 1}, 8, 0)),
            % Words are aligned after an even number of atoms
            ?assertEqual(24, jit_constants:import_offset({4, 2, 1}, 8, 0)),
            ?assertEqual(40, jit_constants:literal_offset({4, 2, 1}, 8, 0))
        end},
        {"a constant that the module does not have", fun() ->
            ?assertError(function_clause, jit_constants:import_offset({3, 2, 1}, 4, 2)),
            ?assertError(function_clause, jit_constants:literal_offset({3, 2, 1}, 4, 1)),
            ?assertError(function_clause, jit_constants:code_import_offset({3, 2, 1}, 8, 2)),
            ?assertError(function_clause, jit_constants:code_literal_offset({3, 2, 1}, 8, 1))
        end}
    ].

size_test_() ->
    [
        ?_assertEqual(28, jit_constants:size({3, 2, 1}, 4)),
        ?_assertEqual(40, jit_constants:size({3, 2, 1}, 8)),
        ?_assertEqual(48, jit_constants:size({4, 2, 1}, 8)),
        ?_assertEqual(8, jit_constants:size({1, 0, 0}, 8)),
        % 4 atoms, 2 slots of 5 words, a literal, and 3 words for the module
        ?_assertEqual(16 + 80 + 8 + 24, jit_constants:size_before_code({3, 2, 1}, 8)),
        ?_assertEqual(24 + 80 + 8 + 24, jit_constants:size_before_code({4, 2, 1}, 8)),
        % Pointers instead of slots
        ?_assertEqual(16 + 8 + 4 + 12, jit_constants:size_before_code({3, 2, 1}, 4))
    ].

%% Offsets from the start of the code, that a header of two words is just before
code_offsets_test_() ->
    [
        ?_assertEqual(-140, jit_constants:code_atom_offset({3, 2, 1}, 8, 1)),
        ?_assertEqual(-128, jit_constants:code_import_offset({3, 2, 1}, 8, 0)),
        ?_assertEqual(-88, jit_constants:code_import_offset({3, 2, 1}, 8, 1)),
        ?_assertEqual(-48, jit_constants:code_literal_offset({3, 2, 1}, 8, 0)),
        % What is after the atoms does not move, whatever their number is
        ?_assertEqual(-148, jit_constants:code_atom_offset({4, 2, 1}, 8, 1)),
        ?_assertEqual(-128, jit_constants:code_import_offset({4, 2, 1}, 8, 0)),
        ?_assertEqual(-48, jit_constants:code_literal_offset({4, 2, 1}, 8, 0)),
        ?_assertEqual(-40, jit_constants:code_module_offset(module, 8)),
        ?_assertEqual(-32, jit_constants:code_module_offset(catch_labels_base, 8)),
        ?_assertEqual(-24, jit_constants:code_module_offset(cp_base, 8))
    ].

import_field_offset_test_() ->
    [
        ?_assertEqual(Offset, jit_constants:import_field_offset(Field))
     || {Field, Offset} <- [{call, 0}, {tail_call, 8}, {module, 16}, {function, 24}]
    ].

%% Same on 32-bit targets, where the constants have no slots
code_offsets_32_bits_test_() ->
    [
        ?_assertEqual(-44, jit_constants:code_atom_offset({3, 2, 1}, 4, 1)),
        ?_assertEqual(-32, jit_constants:code_import_offset({3, 2, 1}, 4, 0)),
        ?_assertEqual(-28, jit_constants:code_import_offset({3, 2, 1}, 4, 1)),
        ?_assertEqual(-24, jit_constants:code_literal_offset({3, 2, 1}, 4, 0)),
        ?_assertEqual(-48, jit_constants:code_atom_offset({4, 2, 1}, 4, 1)),
        ?_assertEqual(-32, jit_constants:code_import_offset({4, 2, 1}, 4, 0)),
        ?_assertEqual(-20, jit_constants:code_module_offset(module, 4)),
        ?_assertEqual(-16, jit_constants:code_module_offset(catch_labels_base, 4)),
        ?_assertEqual(-12, jit_constants:code_module_offset(cp_base, 4))
    ].

%% The loader reads the numbers at the end of the header, whatever is before
header_test() ->
    <<Size:32, Info:Size/binary>> = jit:beam_chunk_header(
        12, ?JIT_ARCH_AARCH64, ?JIT_VARIANT_PIC, {300, 20, 1}
    ),
    OtherSize = Size - 12,
    ?assertMatch(<<12:32, _:(OtherSize - 4)/binary, 300:32, 20:32, 1:32>>, Info).

%% A copy of this module without native code is compiled when it is first called,
%% after it was loaded, unless the virtual machine interprets it.
compiled_at_run_time_test() ->
    case erlang:system_info(machine) of
        "BEAM" ->
            ok;
        "ATOM" ->
            Name = jit_constants_twice,
            ok = load_copy_without_native_code(Name),
            Self = self(),
            Pids = [
                spawn(fun() -> Self ! {self(), Name:use_constants(N, [N])} end)
             || N <- [1, 2, 3, 4, 5, 6, 7, 8]
            ],
            Results = [
                receive
                    {Pid, Result} -> Result
                end
             || Pid <- Pids
            ],
            % Literals are loaded now
            ?assertEqual(Results, [Name:use_constants(N, [N]) || N <- [1, 2, 3, 4, 5, 6, 7, 8]]),
            ?assertEqual({Name, one_atom, [1 | "a literal"], [1], #{"key" => 2}}, hd(Results))
    end.

%% Backends that read the constants just before the code need a stream with room for
%% them
compiled_without_room_test() ->
    case erlang:system_info(machine) =:= "ATOM" andalso erlang:system_info(emu_flavor) of
        jit ->
            compiled_without_room(jit:backend_module());
        _ ->
            ok
    end.

compiled_without_room(Backend) when
    Backend =:= jit_aarch64; Backend =:= jit_x86_64; Backend =:= jit_arm32
->
    Name = jit_constants_third,
    ok = load_copy_without_native_code(Name),
    Counts = code_server:constants_counts(Name),
    [
        ?assertError(badarg, code_server:set_native_code(Name, 1, Stream, Counts))
     || Stream <- [jit_stream_mmap:new(4096), jit_stream_mmap:new(4096, 0)]
    ],
    % It is still compiled when it is called
    ?assertMatch({Name, one_atom, _, _, _}, Name:use_constants(1, [1]));
compiled_without_room(_Backend) ->
    ok.

load_copy_without_native_code(Name) ->
    {?MODULE, Binary, _Filename} = code:get_object_code(?MODULE),
    % The names have the same length
    Renamed = binary:replace(
        Binary, atom_to_binary(?MODULE, utf8), atom_to_binary(Name, utf8), [global]
    ),
    Copy = binary:replace(Renamed, <<"avmN">>, <<"none">>, [global]),
    {module, Name} = code:load_binary(Name, atom_to_list(Name) ++ ".beam", Copy),
    ok.

use_constants(N, List) ->
    {?MODULE, one_atom, [N | "a literal"], lists:reverse(List), maps:put("key", N + 1, #{})}.
