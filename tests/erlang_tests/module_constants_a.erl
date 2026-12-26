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

%% Uses of the constants of a module: its atoms, the functions it imports and its
%% literals. test_module_constants loads copies of this module, that it renames by
%% replacing the name of the module in the beam file: no other atom can have it.
%%
%% A literal is built when it is first used: each one below is used at a single
%% place, so that the first call of run/0 has the literals that are not built and
%% the second one has those that are.
-module(module_constants_a).

-export([run/0, name/0, atoms/0, shared_literal/0, after_nif/1, id/1, echo/1]).

-record(rec, {tag, value, other}).

run() ->
    ok = check(),
    ok = check().

name() -> ?MODULE.

atoms() ->
    [one_atom_1, one_atom_2, one_atom_3].

shared_literal() -> {module_constants, [shared, "literal", <<"of the module">>]}.

%% Constants are used after a function that is written in C returns
after_nif(Binary) ->
    List = binary_to_list(Binary),
    {after_nif, [List, "after a NIF" | lists:reverse(List)]}.

id(X) -> X.

check() ->
    ok = check_moves(?MODULE:id(1)),
    ok = check_terms(?MODULE:id(2)),
    ok = check_compare(?MODULE:id({compared, [3]})),
    ok = check_bifs(?MODULE:id([4, 5, 6])),
    ok = check_maps(?MODULE:id(#{{key, "one"} => 1, {key, "two"} => 2})),
    ok = check_binaries(?MODULE:id(<<"abc">>)),
    ok = check_numbers(?MODULE:id(7)),
    ok = check_records(?MODULE:id(#rec{tag = module_constants_tag, value = 8})),
    ok = check_messages(),
    ok = check_exceptions(),
    ok = check_atoms(?MODULE:id(one_atom_2)),
    ok = check_imports(?MODULE:id([9, 8])),
    ok.

%% Literals as arguments, results and values that are live across a call
check_moves(One) ->
    A = {moved, [One | "a"]},
    B = [literal, "b"],
    C = ?MODULE:id({"literal", c}),
    {{moved, [1, $a]}, [literal, "b"], {"literal", c}, {result, "d"}} = {A, B, C, result(One)},
    ok = arguments({first, "e"}, One, ["second", f], {third, <<"g">>}),
    ok.

result(1) -> {result, "d"};
result(_) -> {other_result, "d"}.

arguments(A, 1, B, C) ->
    [{first, [$e]}, ["second", f], {third, <<$g>>}] = [?MODULE:id(X) || X <- [A, B, C]],
    ok.

%% Literals in the terms that are built
check_terms(Two) ->
    Tuple = {Two, {in, "tuple"}, Two},
    List = [Two, {in, "list"} | {improper, "tail"}],
    3 = tuple_size(Tuple),
    {in, [$t | _]} = element(2, Tuple),
    [2, {in, [$l | _]} | {improper, [$t | _]}] = List,
    Fun = fun(X) -> {X, Two, {in, "fun"}} end,
    {x, 2, {in, [$f | _]}} = Fun(x),
    ok.

check_compare(Compared) ->
    true = Compared =:= {compared, [3]},
    false = Compared =:= {compared, [4]},
    true = Compared =/= {compared, [5]},
    true = Compared == {compared, [3.0]},
    true = Compared < {compared, [6]},
    false = Compared > {compared, [7]},
    matched =
        case Compared of
            {compared, "a"} -> not_matched;
            {compared, [3]} -> matched
        end,
    ok.

check_bifs(List) ->
    3 = length(List),
    [4, 5, 6, 7 | "end"] = List ++ [7 | "end"],
    true = lists:member(List, [{not_a, "member"}, [4, 5, 6]]),
    3 = map_size(maps:from_list([{b, 1}, {"c", 2}, {<<"d">>, 3}])),
    in_guard = guard(List),
    ok.

guard(List) when hd(List) =:= hd("abc") -> not_in_guard;
guard(List) when List =:= [4, 5]; List =:= [4, 5, 6] -> in_guard;
guard(_) -> not_in_guard.

check_maps(Map) ->
    #{{key, "one"} := 1} = Map,
    2 = map_get({key, "two"}, Map),
    false = is_map_key({key, "three"}, Map),
    #{{key, "one"} := {new, "value"}, {key, "four"} := 4} =
        Map#{{key, "one"} := {new, "value"}, {key, "four"} => 4},
    N = map_size(Map),
    #{a := 2, "b" := c} = add_to_literal(N),
    ok.

add_to_literal(N) -> (id_map(#{"b" => c, d => e}))#{a => N}.

id_map(Map) -> Map.

check_binaries(Binary) ->
    <<"abc and a literal that is not a small binary, of more than 64 bytes of text">> =
        <<Binary/binary,
            " and a literal that is not a small binary, of more than 64 bytes of text">>,
    <<"abc", Rest/binary>> = <<Binary/binary, "def">>,
    <<"def">> = Rest,
    ok.

check_numbers(Seven) ->
    16#123456789ABCDEF7 = Seven + 16#123456789ABCDEF0,
    16#123456789ABCDEF0123456789ABCDEF = (Seven - 7) bor 16#123456789ABCDEF0123456789ABCDEF,
    8.5 = Seven + 1.5,
    true = Seven * 2.25 > 15.5,
    true = Seven < 1.0e100,
    ok.

check_records(#rec{tag = module_constants_tag, value = 8} = Rec) ->
    Rec1 = Rec#rec{other = {updated, "record"}},
    #rec{tag = module_constants_tag, value = 8, other = {updated, "record"}} = Rec1,
    #rec{tag = {new, "tag"}, value = 8, other = {updated, _}} = Rec1#rec{tag = {new, "tag"}},
    ok.

check_messages() ->
    Pid = spawn_opt(?MODULE, echo, [self()], []),
    Pid ! {sent, "literal", <<"message">>},
    receive
        {Pid, {sent, "literal", <<"message">>}} -> ok;
        {Pid, Other} -> {unexpected, Other}
    end.

echo(Parent) ->
    receive
        Message -> Parent ! {self(), Message}
    end.

check_exceptions() ->
    caught =
        try
            throw({thrown, "literal"})
        catch
            throw:{thrown, "literal"} -> caught
        end,
    {badmatch, {not_matching, "literal"}} =
        try
            {ok, _} = ?MODULE:id({not_matching, "literal"})
        catch
            error:Reason -> Reason
        end,
    exited =
        try
            exit({"exited", literal})
        catch
            exit:{"exited", literal} -> exited
        end,
    ok.

check_atoms(Atom) ->
    true = Atom =:= one_atom_2,
    false = Atom =:= one_atom_1,
    2 = atom_number(Atom),
    3 = atom_number(one_atom_3),
    0 = atom_number(module_constants_other_atom),
    [one_atom_1, Atom, one_atom_3] = atoms(),
    #{Atom := 2} = #{one_atom_1 => 1, one_atom_2 => 2},
    Atom = list_to_existing_atom("one_atom_" ++ "2"),
    ok.

atom_number(one_atom_1) -> 1;
atom_number(one_atom_2) -> 2;
atom_number(one_atom_3) -> 3;
atom_number(_) -> 0.

check_imports([9, 8] = List) ->
    [8, 9] = lists:reverse(List),
    Fun = fun lists:reverse/1,
    [8, 9] = Fun(List),
    true = is_pid(self()),
    true = is_atom(node()),
    9 = hd(List),
    17 = hd(List) + hd(tl(List)),
    <<9, 8>> = list_to_binary(List),
    <<8>> = binary_part(<<9, 8>>, ?MODULE:id(1), 1),
    3 = byte_size(<<"abc">>),
    -9 = -hd(List),
    2 = length(List),
    ok.
