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

%% Type tests of a value in an extended register, one from x16 on. The functions
%% are in another module: the code that returns to a different module is shared by
%% the functions of a module, and relies on the state that the JIT compiler is in
%% at the end of all of them.
-module(test_extended_type_test).

-export([start/0, id/1]).

-define(EXT, test_extended_type_test_ext).

start() ->
    Values = [
        {is_map, id(#{a => 1})},
        {is_float, id(1.5)},
        {is_tuple, id({t})},
        {is_function, id(fun ?MODULE:id/1)},
        {is_integer, id(3)},
        {is_atom, id(a)},
        {is_binary, id(<<"b">>)},
        {is_list, id([l])}
    ],
    {1, x} = call(fun ?EXT:no_test/17, x),
    ok = check(tests(), Values, Values),
    0.

tests() ->
    [
        {is_map, fun ?EXT:is_map/17},
        {is_float, fun ?EXT:is_float/17},
        {is_tuple, fun ?EXT:is_tuple/17},
        {is_function, fun ?EXT:is_function/17},
        {is_integer, fun ?EXT:is_integer/17},
        {is_atom, fun ?EXT:is_atom/17},
        {is_binary, fun ?EXT:is_binary/17},
        {is_list, fun ?EXT:is_list/17}
    ].

check([], _, _) ->
    ok;
check([_ | Tests], [], Values) ->
    check(Tests, Values, Values);
check([{Name, Test} | _] = Tests, [{Type, Value} | T], Values) ->
    Expected = {Type =:= Name, 1},
    Expected = call(Test, Value),
    check(Tests, T, Values).

call(Fun, X) ->
    Fun(1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, X).

id(X) -> X.
