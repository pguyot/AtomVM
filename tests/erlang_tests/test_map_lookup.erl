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

% Compares lookups, updates and removals with a list of associations that is
% searched with =:=, for pseudo-random maps of every type of key.
-module(test_map_lookup).

-export([start/0, id/1]).

% Around the sizes where the search is different, and where maps are backed by a
% trie when they grow
-define(SIZES, [0, 1, 2, 3, 5, 9, 31, 32, 33, 47, 48, 49]).

% From a list, maps are flat up to 128 associations. Only for some types of keys, as
% checking all the associations each time takes long.
-define(LARGE_SIZES, [127, 128, 129]).

start() ->
    ok = test_equality_is_exact(),
    ok = test_tuples_of_different_sizes(),
    ok = test_pids_and_ports(),
    ok = test_any_keys(),
    0.

id(X) -> X.

test_equality_is_exact() ->
    foreach(
        fun({Key, Others}) ->
            Map1 = put_all([{Key, found}], #{}),
            Map2 = put_all([{Other, other} || Other <- Others], #{}),
            Map3 = put_all([{Key, found}], Map2),
            ok = check_found(Map1, Key, found),
            ok = check_not_found(Map2, Key),
            ok = check_found(Map3, Key, found),
            true = map_size(Map3) =:= length(Others) + 1,
            foreach(
                fun(Other) ->
                    ok = check_not_found(Map1, Other),
                    ok = check_found(Map3, Other, other)
                end,
                Others
            )
        end,
        [
            {id(1), [1.0, {1}, <<1>>, [1], 1 + (1 bsl 28), 1 + (1 bsl 60), 1 + (1 bsl 64)]},
            {id(1.0), [1, {1.0}, 1.5]},
            {id(-1), [-1.0, 1, 1 bsl 27, -(1 bsl 27) - 1, 1 bsl 59, -(1 bsl 59) - 1]},
            {id([]), [{}, <<>>, [[]], #{}]},
            {id({a, 1}), [{a, 1.0}, {a, 1, 1}, {a}, {a, {1}}, {{a}, 1}, {b, 1}, {a, b}, {1, a}]},
            {id({1, 2}), [{1.0, 2}, {1, 2.0}, {1.0, 2.0}, {2, 1}, {1 bsl 60, 2}, {1, 1 bsl 60}]},
            {id({[], []}), [{[], {}}, {{}, []}, {[], [[]]}, {[]}, {[], [], []}]},
            {id({a, 1 bsl 60}), [{a, 1}, {a, (1 bsl 60) + 1}, {a, -(1 bsl 60)}, {a, 1.0e18}]},
            {id({a, <<"b">>}), [{a, b}, {a, <<"c">>}, {a, <<"b", 1:1>>}, {a, "b"}]}
        ]
    ).

% Tuples of two elements have a search of their own when the first and the last
% keys are such tuples.
test_tuples_of_different_sizes() ->
    Pairs = [{a, I} || I <- seq(1, 12)],
    Before = [1, -1.5, 1 bsl 64, atom, self(), make_ref(), {}, {z}, {<<"z">>}],
    After = [{a, 1, 1}, {a, 1, 1, 1}, #{a => 1}, [], [a, 1], <<"a">>],
    foreach(
        fun({First, Last}) ->
            Keys = First ++ Pairs ++ Last,
            Map = put_all(with_index(Keys), #{}),
            ok = check_all(Map, with_index(Keys)),
            foreach(
                fun(Key) -> ok = check_not_found(Map, Key) end,
                [{a, 0}, {a, 13}, {b, 1}, {a, 1.0}, {1, a}, {b}, {a, 1, 2}, {{a, 1}, 1}]
            )
        end,
        [{[], []}, {Before, []}, {[], After}, {Before, After}] ++
            [{[Key], []} || Key <- Before] ++
            [{[], [Key]} || Key <- After] ++
            [{[Key1], [Key2]} || Key1 <- Before, Key2 <- After]
    ).

% Two equal local pids or ports are the same immediate term, while external ones
% are compared by their contents. An external pid with the number of a local one
% is another key.
test_pids_and_ports() ->
    Locals = [self(), spawn_waiting(), spawn_waiting(), open_port({spawn, "echo"}, [])],
    Externals = [elsewhere(Local, 1) || Local <- Locals],
    Keys = Locals ++ Externals ++ [external_pid(1000), external_port(1000)],
    NotFound =
        [spawn_waiting(), open_port({spawn, "echo"}, []), external_pid(1001), external_port(1001)] ++
            [elsewhere(Local, 2) || Local <- Locals],
    foreach(
        fun({Size, Before}) ->
            % Integers and atoms are before pids and ports, binaries after
            After = Size - length(Keys) - Before,
            Others =
                [atom(I) || I <- seq(1, Before div 2)] ++ seq(Before div 2 + 1, Before) ++
                    [<<"key", I>> || I <- seq(1, After)],
            Entries = with_index(Others ++ Keys),
            Size = length(Entries),
            foreach(
                fun(Map) ->
                    ok = check_map(Map, Entries),
                    foreach(fun(Key) -> ok = check_not_found(Map, Key) end, NotFound),
                    foreach(
                        fun(Key) -> ok = check_put_and_remove(Map, Key, Entries) end,
                        Keys ++ NotFound
                    )
                end,
                [put_all(Entries, #{}), maps:from_list(Entries)]
            )
        end,
        [
            {Size, Before}
         || Size <- [10, 32, 33, 48, 49],
            Before <- [0, (Size - 10) div 2, Size - 10]
        ] ++ [{128, 59}, {129, 59}]
    ),
    ok.

check_put_and_remove(Map0, Key, Entries0) ->
    Map1 = Map0#{copy(Key) => updated},
    ok = check_map(Map1, store(Key, updated, Entries0)),
    Map2 = maps:remove(copy(Key), Map1),
    ok = check_map(Map2, delete(Key, Entries0)),
    check_not_found(Map2, Key).

test_any_keys() ->
    Terms = {
        {self(), spawn_waiting(), spawn_waiting(), external_pid(1), external_pid(2)},
        {make_ref(), make_ref(), external_ref(1), external_ref(2), make_ref()},
        {open_port({spawn, "echo"}, []), external_port(1), external_port(2), external_port(3)}
    },
    Pairs = [atom_and_integer, integer_and_atom, two_integers, two_atoms],
    OtherPairs = [pid_and_integer, port_and_nil, atom_and_other, other_and_integer],
    Numbers = [integer, negative, big_integer, float],
    Others = [atom, pid, port, reference, nil, list, binary, map, function],
    _ = foldl(
        fun(Types, Seed0) ->
            foldl(
                fun(Size, Seed) -> test_size(Size, Types, Terms, Seed) end,
                Seed0,
                case length(Types) of
                    1 -> ?SIZES ++ ?LARGE_SIZES;
                    _ -> ?SIZES
                end
            )
        end,
        20261226,
        [
            [integer],
            [atom],
            [atom_and_integer],
            Numbers,
            Pairs,
            Pairs ++ OtherPairs,
            [tuple1, tuple3] ++ Pairs,
            Numbers ++ Pairs,
            Others ++ Pairs,
            Numbers ++ Others ++ Pairs ++ OtherPairs ++ [tuple1, tuple3]
        ]
    ),
    ok.

test_size(Size, Types, Terms, Seed0) ->
    {Entries, Seed1} = entries(Size, Types, Terms, [], Seed0, 0),
    ok = check_map(put_all(Entries, #{}), Entries),
    Map = maps:from_list(Entries),
    ok = check_map(Map, Entries),
    test_operations(2, Map, Entries, Types, Terms, Seed1).

test_operations(0, _Map, _Entries, _Types, _Terms, Seed) ->
    Seed;
test_operations(N, Map0, Entries0, Types, Terms, Seed0) ->
    % Any key: it is in the map or not
    {Key1, Seed1} = random_key(Types, Terms, Seed0),
    Map1 = Map0#{Key1 => {assoc, N}},
    Entries1 = store(Key1, {assoc, N}, Entries0),
    ok = check_map(Map1, Entries1),
    ok = check_found(Map1, Key1, {assoc, N}),
    % The first map is not modified
    ok = check(Map0, Key1, Entries0),
    % A key of the map
    {Index, Seed2} = random(length(Entries1), Seed1),
    {Key2, _} = nth(Index + 1, Entries1),
    Map2 = Map1#{Key2 := {exact, N}},
    Entries2 = store(Key2, {exact, N}, Entries1),
    ok = check_map(Map2, Entries2),
    % Another one, that may have been removed before
    {Key3, Seed3} = random_key(Types, Terms, Seed2),
    Map3 = maps:remove(Key3, Map2),
    Entries3 = delete(Key3, Entries2),
    ok = check_map(Map3, Entries3),
    ok = check_not_found(Map3, Key3),
    ok = check_exact_update(Map3, Key3),
    % Keys that may not be in the map
    Seed4 = foldl(
        fun(_, Seed) ->
            {Key, NextSeed} = random_key(Types, Terms, Seed),
            ok = check(Map3, Key, Entries3),
            NextSeed
        end,
        Seed3,
        seq(1, 10)
    ),
    test_operations(N - 1, Map3, Entries3, Types, Terms, Seed4).

%%
%% Checks
%%

check_map(Map, Entries) ->
    true = map_size(Map) =:= length(Entries),
    % This also fails if the keys of a map are not in the expected order
    true = Map =:= maps:from_list(Entries),
    check_all(Map, Entries).

check_all(Map, Entries) ->
    foreach(
        fun({Key, Value}) ->
            ok = check_found(Map, Key, Value),
            ok = check_found(Map, copy(Key), Value)
        end,
        Entries
    ).

check(Map, Key, Entries) ->
    case find(Key, Entries) of
        {ok, Value} -> check_found(Map, Key, Value);
        error -> check_not_found(Map, Key)
    end.

check_found(Map, Key, Value) ->
    true = is_map_key(Key, Map),
    #{Key := Value1} = Map,
    true = Value1 =:= Value,
    true = map_get(Key, Map) =:= Value,
    true =
        case Map of
            #{Key := _} -> true;
            _ -> false
        end,
    true =
        if
            map_get(Key, Map) =:= Value -> true;
            true -> false
        end,
    ok.

check_not_found(Map, Key) ->
    false = is_map_key(Key, Map),
    not_found =
        case Map of
            #{Key := Value} -> {found, Value};
            _ -> not_found
        end,
    false =
        case Map of
            #{Key := _} -> true;
            _ -> false
        end,
    false =
        if
            map_get(Key, Map) =/= Map -> true;
            true -> false
        end,
    try map_get(Key, Map) of
        Found -> {found, Found}
    catch
        error:{badkey, Key1} when Key1 =:= Key -> ok
    end.

check_exact_update(Map, Key) ->
    try Map#{Key := value} of
        Updated -> {updated, Updated}
    catch
        error:{badkey, Key1} when Key1 =:= Key -> ok;
        % AtomVM does not tell which key is missing
        error:badarg -> ok
    end.

%%
%% Associations
%%

put_all(Entries, Map) ->
    foldl(fun({Key, Value}, Acc) -> Acc#{Key => Value} end, Map, Entries).

find(_Key, []) -> error;
find(Key, [{Key1, Value} | _]) when Key1 =:= Key -> {ok, Value};
find(Key, [_ | Tail]) -> find(Key, Tail).

store(Key, Value, Entries) -> [{Key, Value} | delete(Key, Entries)].

delete(_Key, []) -> [];
delete(Key, [{Key1, _} | Tail]) when Key1 =:= Key -> Tail;
delete(Key, [Entry | Tail]) -> [Entry | delete(Key, Tail)].

% Associations of Size different keys, or less if there are not enough of them
entries(Size, _Types, _Terms, Entries, Seed, Failures) when
    length(Entries) =:= Size orelse Failures > 200
->
    {Entries, Seed};
entries(Size, Types, Terms, Entries, Seed0, Failures) ->
    {Key, Seed1} = random_key(Types, Terms, Seed0),
    case find(Key, Entries) of
        {ok, _} ->
            entries(Size, Types, Terms, Entries, Seed1, Failures + 1);
        error ->
            entries(Size, Types, Terms, [{Key, length(Entries)} | Entries], Seed1, 0)
    end.

%%
%% Keys
%%

random_key(Types, Terms, Seed0) ->
    {TypeIndex, Seed1} = random(length(Types), Seed0),
    {N, Seed2} = random(100, Seed1),
    {key(nth(TypeIndex + 1, Types), N, Terms), Seed2}.

% These functions return a new term every time, so that keys that are equal are
% not the same term. Several types have equal numbers.
key(integer, N, _Terms) ->
    N;
key(negative, N, _Terms) ->
    -N;
key(big_integer, N, _Terms) ->
    % Around the limits of integers that are not boxed on 32-bit and 64-bit
    % systems, of 64-bit integers, and larger
    Offset = N div 10,
    case N rem 10 of
        0 -> (1 bsl 27) - 5 + Offset;
        1 -> -(1 bsl 27) - 5 + Offset;
        2 -> (1 bsl 31) - 5 + Offset;
        3 -> (1 bsl 59) - 5 + Offset;
        4 -> -(1 bsl 59) - 5 + Offset;
        5 -> (1 bsl 63) - 5 + Offset;
        6 -> -(1 bsl 63) - 5 + Offset;
        7 -> (1 bsl 64) + Offset;
        8 -> (1 bsl 100) + Offset;
        9 -> -(1 bsl 100) + Offset
    end;
key(float, N, _Terms) when N rem 2 =:= 0 -> float(N div 2 + 1);
key(float, N, _Terms) ->
    -N / 2;
key(atom, N, _Terms) ->
    atom(N);
key(pid, N, Terms) ->
    any_element(N, element(1, Terms));
key(reference, N, Terms) ->
    any_element(N, element(2, Terms));
key(port, N, Terms) ->
    any_element(N, element(3, Terms));
key(nil, _N, _Terms) ->
    [];
key(list, N, _Terms) ->
    case N rem 4 of
        0 -> [N];
        1 -> [N, atom(N)];
        2 -> [atom(N) | N];
        3 -> [{atom(N), N}]
    end;
key(binary, N, _Terms) ->
    case N rem 3 of
        0 -> <<N>>;
        1 -> <<"key", N>>;
        2 -> <<N:7>>
    end;
key(map, N, _Terms) ->
    #{N => N};
key(function, N, _Terms) ->
    fun() -> N end;
key(tuple1, N, _Terms) when N rem 10 =:= 0 -> {};
key(tuple1, N, _Terms) ->
    {N};
key(tuple3, N, _Terms) ->
    {atom(N rem 3), N, N rem 2};
key(atom_and_integer, N, _Terms) ->
    {atom(N rem 2), N};
key(integer_and_atom, N, _Terms) ->
    {N div 10, atom(N rem 10)};
key(two_integers, N, _Terms) ->
    {N div 10, 5 - N rem 10};
key(two_atoms, N, _Terms) ->
    {atom(N div 10), atom(N rem 10)};
key(pid_and_integer, N, Terms) ->
    {any_element(N, element(1, Terms)), N div 5};
key(port_and_nil, N, Terms) when N rem 2 =:= 0 -> {[], any_element(N, element(3, Terms))};
key(port_and_nil, N, Terms) ->
    {any_element(N, element(3, Terms)), []};
key(atom_and_other, N, Terms) ->
    {atom(N rem 2), other(N, Terms)};
key(other_and_integer, N, Terms) ->
    {other(N, Terms), N rem 2}.

other(N, Terms) ->
    Types = [big_integer, float, binary, list, tuple1, atom_and_integer, map, reference],
    key(nth(N rem length(Types) + 1, Types), N div 4, Terms).

any_element(N, Tuple) -> element(N rem tuple_size(Tuple) + 1, Tuple).

% An equal key which is another term, as are its elements
copy(Tuple) when is_tuple(Tuple) -> list_to_tuple(copy(tuple_to_list(Tuple)));
copy([Head | Tail]) ->
    [copy(Head) | copy(Tail)];
copy(Integer) when is_integer(Integer) -> id(Integer + 1) - 1;
copy(Float) when is_float(Float) -> id(Float * 2.0) / 2.0;
copy(Binary) when is_binary(Binary) -> list_to_binary(binary_to_list(Binary));
copy(<<N:7>>) ->
    <<(id(N)):7>>;
copy(Map) when is_map(Map) -> maps:remove(copy, Map#{copy => id(1)});
copy(Other) when is_pid(Other) orelse is_port(Other) orelse is_reference(Other) ->
    binary_to_term(term_to_binary(Other));
copy(Other) ->
    Other.

% The order of names is neither the one of numbers nor the one of creation.
atom(N) -> list_to_atom([$a + (N * 7) rem 26, $_, $0 + N div 10, $0 + N rem 10]).

external_pid(N) ->
    binary_to_term(<<131, 88, 119, 14, "test@test_node", N:32, 0:32, 1:32>>).

external_ref(N) ->
    binary_to_term(<<131, 90, 1:16, 119, 14, "test@test_node", 1:32, N:32>>).

external_port(N) ->
    binary_to_term(<<131, 120, 119, 14, "test@test_node", N:64, 1:32>>).

% A pid or a port of another node with the number of a local one
elsewhere(Local, Creation) ->
    Binary = term_to_binary(Local),
    Size = byte_size(Binary),
    case Binary of
        <<131, 88, _/binary>> ->
            NumberAndSerial = binary:part(Binary, Size - 12, 8),
            binary_to_term(
                <<131, 88, 119, 14, "test@test_node", NumberAndSerial/binary, Creation:32>>
            );
        <<131, 89, _/binary>> ->
            Number = binary:part(Binary, Size - 8, 4),
            binary_to_term(
                <<131, 120, 119, 14, "test@test_node", 0:32, Number/binary, Creation:32>>
            );
        <<131, 120, _/binary>> ->
            Number = binary:part(Binary, Size - 12, 8),
            binary_to_term(<<131, 120, 119, 14, "test@test_node", Number/binary, Creation:32>>)
    end.

spawn_waiting() ->
    spawn_opt(
        fun() ->
            receive
                stop -> ok
            end
        end,
        []
    ).

%%
%% Utilities
%%

random(Max, Seed) ->
    Next = (Seed * 1103515245 + 12345) band 16#7FFFFFFF,
    {(Next bsr 8) rem Max, Next}.

with_index(List) -> with_index(List, 1).

with_index([], _Index) -> [];
with_index([Head | Tail], Index) -> [{Head, Index} | with_index(Tail, Index + 1)].

seq(From, To) when From > To -> [];
seq(From, To) -> [From | seq(From + 1, To)].

nth(1, [Head | _]) -> Head;
nth(N, [_ | Tail]) -> nth(N - 1, Tail).

foldl(_Fun, Acc, []) -> Acc;
foldl(Fun, Acc, [Head | Tail]) -> foldl(Fun, Fun(Head, Acc), Tail).

foreach(_Fun, []) ->
    ok;
foreach(Fun, [Head | Tail]) ->
    Fun(Head),
    foreach(Fun, Tail).
