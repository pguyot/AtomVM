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

%% Functions that match many values and write each of them to x16, an extended
%% register, where it is compared or copied. A native register that the JIT compiler
%% does not free after a match is lost for the next ones, until there is none left.
-module(test_bs_match_many_registers).

-export([start/0, id/1, floats/16, integers/16]).

-define(ARGS14, A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13, A14).
-define(ARGS15, ?ARGS14, A15).
-define(VALUES14, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14).
-define(VALUES15, ?VALUES14, 15).

start() ->
    ok = test_floats(),
    ok = test_integers(8),
    ok = test_integers(13),
    ok = test_integers(40),
    ok = test_binaries(),
    0.

test_floats() ->
    Floats = [1.5, 2.5, 3.5, 4.5, 5.5, 6.5, 7.5, 8.5, 9.5, 10.5, 11.5, 12.5],
    Bin = <<<<F:64/float>> || F <- ?MODULE:id(Floats)>>,
    {match, ?VALUES15} = ?MODULE:floats(Bin, ?VALUES15),
    {match, ?VALUES15} = ?MODULE:floats(<<Bin/binary, "tail">>, ?VALUES15),
    {no_match, ?VALUES15} = ?MODULE:floats(<<0, Bin/binary>>, ?VALUES15),
    {no_match, ?VALUES15} = ?MODULE:floats(binary:part(Bin, 0, 95), ?VALUES15),
    ok.

test_integers(Size) ->
    Bin = <<<<I:Size>> || I <- ?MODULE:id([1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12])>>,
    {match, ?VALUES14} = ?MODULE:integers(Bin, Size, ?VALUES14),
    {match, ?VALUES14} = ?MODULE:integers(<<Bin/bitstring, 1:3>>, Size, ?VALUES14),
    {no_match, ?VALUES14} = ?MODULE:integers(<<1:1, Bin/bitstring>>, Size, ?VALUES14),
    {no_match, ?VALUES14} = ?MODULE:integers(Bin, Size + 1, ?VALUES14),
    ok.

test_binaries() ->
    Bin = ?MODULE:id(<<"aabbccddeeffgghhiijjkkll">>),
    Expected =
        {<<"aa">>, <<"bb">>, <<"cc">>, <<"dd">>, <<"ee">>, <<"ff">>, <<"gg">>, <<"hh">>, <<"ii">>,
            <<"jj">>, <<"kk">>, <<"ll">>},
    Expected = test_bs_match_many_registers_asm:binaries(Bin),
    Expected = test_bs_match_many_registers_asm:binaries(<<Bin/binary, "tail">>),
    no_match = test_bs_match_many_registers_asm:binaries(binary:part(Bin, 0, 23)),
    ok.

floats(Bin, ?ARGS15) ->
    case Bin of
        <<1.5:64/float, 2.5:64/float, 3.5:64/float, 4.5:64/float, 5.5:64/float, 6.5:64/float,
            7.5:64/float, 8.5:64/float, 9.5:64/float, 10.5:64/float, 11.5:64/float, 12.5:64/float,
            _/binary>> ->
            {match, ?ARGS15};
        _ ->
            {no_match, ?ARGS15}
    end.

integers(Bin, Size, ?ARGS14) ->
    case Bin of
        <<1:Size, 2:Size, 3:Size, 4:Size, 5:Size, 6:Size, 7:Size, 8:Size, 9:Size, 10:Size, 11:Size,
            12:Size, _/bitstring>> ->
            {match, ?ARGS14};
        _ ->
            {no_match, ?ARGS14}
    end.

id(X) -> X.
