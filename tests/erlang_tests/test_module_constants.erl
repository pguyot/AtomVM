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

-module(test_module_constants).

-export([start/0, call/1]).

%% Atoms, imported functions and literals are the last three integers of the
%% header of the native code
-define(COUNTS_SIZE, 12).

start() ->
    ok = module_constants_a:run(),
    ok = test_module_changes(3),
    {module_constants_a, Binary, _Filename} = code:get_object_code(module_constants_a),
    ok = test_copies(Binary),
    ok = test_concurrent_first_use(Binary),
    ok = test_reload(Binary),
    ok = test_other_counts(Binary),
    ok = test_other_versions(Binary),
    ok = test_other_variants(Binary),
    0.

%% Native code calls a function of another module by itself after the first time.
%% Each module must read its own constants there, and here when it returns.
test_module_changes(0) ->
    ok;
test_module_changes(N) ->
    {after_nif, ["abc", "after a NIF" | "cba"]} = module_constants_a:after_nif(<<"abc">>),
    {another_nif, "other literal"} = {binary_to_atom(<<"another_nif">>, utf8), "other literal"},
    [N | "tail"] = lists:reverse([$l, $i, $a, $t, N]),
    test_module_changes(N - 1).

%% Each module has its own constants, also if everything but the name is the same
test_copies(Binary) ->
    ok = load_copy(Binary, module_constants_b),
    ok = module_constants_b:run(),
    ok = module_constants_a:run(),
    module_constants_a = module_constants_a:name(),
    module_constants_b = module_constants_b:name(),
    true = module_constants_a:atoms() =:= module_constants_b:atoms(),
    true = module_constants_a:shared_literal() =:= module_constants_b:shared_literal(),
    ok.

%% Processes on several schedulers can need the same literal at the same time
test_concurrent_first_use(Binary) ->
    ok = load_copy(Binary, module_constants_c),
    Self = self(),
    Pids = [
        spawn_opt(
            fun() ->
                receive
                    go -> ok
                end,
                Self ! {self(), module_constants_c:run(), module_constants_c:shared_literal()}
            end,
            []
        )
     || _ <- [1, 2, 3, 4, 5, 6, 7, 8]
    ],
    [Pid ! go || Pid <- Pids],
    [
        receive
            {Pid, ok, {module_constants, [shared, "literal", <<"of the module">>]}} -> ok
        end
     || Pid <- Pids
    ],
    ok.

%% What was made with a module is still valid when it is loaded again
test_reload(Binary) ->
    Literal = module_constants_c:shared_literal(),
    ok = load_copy(Binary, module_constants_c),
    ok = module_constants_c:run(),
    true = Literal =:= module_constants_c:shared_literal(),
    ok.

%% Native code has the offsets of the constants, that depend on their numbers. If
%% they are not those of the module, the native code is not used: here it would
%% crash, as it is overwritten.
test_other_counts(Binary) ->
    case native_code_header(Binary) of
        none ->
            ok;
        Info ->
            OtherInfoSize = byte_size(Info) - ?COUNTS_SIZE,
            <<OtherInfo:OtherInfoSize/binary, Atoms:32, Imports:32, Literals:32>> = Info,
            true = Atoms > 0 andalso Imports > 0 andalso Literals > 0,
            [
                ok = test_other_header(
                    Binary, <<OtherInfo/binary, A:32, I:32, L:32>>, Copy
                )
             || {Copy, A, I, L} <- [
                    {module_constants_d, Atoms + 1, Imports, Literals},
                    {module_constants_e, Atoms, Imports - 1, Literals},
                    {module_constants_f, Atoms, Imports, Literals + 1},
                    {module_constants_g, 0, 0, 0}
                ]
            ],
            ok
    end.

%% Native code of another version of the format is not used, whether it is older or
%% newer than the virtual machine.
test_other_versions(Binary) ->
    case native_code_header(Binary) of
        none ->
            ok;
        <<Labels:32, Version:16, OtherInfo/binary>> ->
            [
                ok = test_other_header(
                    Binary, <<Labels:32, OtherVersion:16, OtherInfo/binary>>, Copy
                )
             || {Copy, OtherVersion} <- [
                    {module_constants_h, Version - 1},
                    {module_constants_i, Version + 1}
                ]
            ],
            ok
    end.

%% Native code that expects something else of the virtual machine is not used. Here,
%% the bits are ?JIT_VARIANT_X_REGS_IN_CPU, that aarch64 has and that the others do
%% not have, and ?JIT_VARIANT_POISON_X_REGS.
test_other_variants(Binary) ->
    case native_code_header(Binary) of
        none ->
            ok;
        <<Labels:32, Version:16, 1:16, Arch:16, Variant:16, OtherInfo/binary>> ->
            [
                ok = test_other_header(
                    Binary,
                    <<Labels:32, Version:16, 1:16, Arch:16, (Variant bxor Bit):16,
                        OtherInfo/binary>>,
                    Copy
                )
             || {Copy, Bit} <- [
                    {module_constants_j, 32},
                    {module_constants_k, 64}
                ]
            ],
            ok
    end.

native_code_header(Binary) ->
    case binary:match(Binary, <<"avmN">>) of
        nomatch ->
            none;
        {Pos, 4} ->
            <<_:Pos/binary, "avmN", _Size:32, InfoSize:32, Info:InfoSize/binary, _/binary>> =
                Binary,
            Info
    end.

%% Load a copy that has another header, and native code that crashes if it is used
test_other_header(Binary, Info, Copy) ->
    {Pos, 4} = binary:match(Binary, <<"avmN">>),
    InfoSize = byte_size(Info),
    <<Before:Pos/binary, "avmN", Size:32, InfoSize:32, _:InfoSize/binary, Rest/binary>> = Binary,
    CodeSize = Size - 4 - InfoSize,
    <<_Code:CodeSize/binary, After/binary>> = Rest,
    NoCode = binary:copy(<<0>>, CodeSize),
    % It is interpreted, or cannot be called by a virtual machine that has no
    % interpreter. One that has it does not load the module if there is no code to
    % interpret.
    true = lists:member(
        load_and_call(
            <<Before/binary, "avmN", Size:32, InfoSize:32, Info/binary, NoCode/binary,
                After/binary>>,
            Copy
        ),
        [ok, undef, not_loaded]
    ),
    ok.

load_and_call(Binary, Name) ->
    try load_copy(Binary, Name) of
        ok -> ?MODULE:call(Name)
    catch
        error:out_of_memory -> not_loaded
    end.

call(Module) ->
    try
        Module:run()
    catch
        error:undef -> undef
    end.

load_copy(Binary, Name) ->
    Copy = binary:replace(Binary, <<"module_constants_a">>, atom_to_binary(Name, utf8), [global]),
    {module, Name} = code:load_binary(Name, atom_to_list(Name) ++ ".beam", Copy),
    ok.
