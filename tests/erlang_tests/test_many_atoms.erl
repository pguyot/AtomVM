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

% Operands that are atoms from the 2048th on, whose index does not fit in 11 bits.
% The compiler numbers atoms in the order of the functions: first_atom/1, that is
% generated, has the atoms that come before the ones of the other functions. It is
% exported so that the compiler keeps all its clauses, whatever the calls below.

-module(test_many_atoms).

-export([start/0, first_atom/1]).

-include("test_many_atoms_data.hrl").

start() ->
    first_atom_0 = first_atom(id(0)),
    first_atom_2047 = first_atom(id(2047)),
    ok = test_move(),
    ok = test_compare(),
    ok = test_select(),
    ok = test_build(),
    0.

test_move() ->
    "late_move" = atom_to_list(move()),
    ok.

move() ->
    late_move.

test_compare() ->
    true = compare(list_to_atom(id("late_compare"))),
    false = compare(first_atom(id(1))),
    ok.

compare(A) ->
    A =:= late_compare.

test_select() ->
    1 = select(list_to_atom(id("late_select_1"))),
    2 = select(list_to_atom(id("late_select_2"))),
    3 = select(list_to_atom(id("late_select_3"))),
    0 = select(list_to_atom(id("late_select_4"))),
    ok.

select(late_select_1) -> 1;
select(late_select_2) -> 2;
select(late_select_3) -> 3;
select(_) -> 0.

test_build() ->
    {Tuple, List, Map} = build(id(1)),
    "late_tuple" = atom_to_list(element(1, Tuple)),
    "late_list" = atom_to_list(hd(List)),
    1 = maps:get(list_to_atom(id("late_key")), Map),
    ok.

build(X) ->
    {{late_tuple, X}, [late_list, X], #{late_key => X}}.

id(X) -> X.
