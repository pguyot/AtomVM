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

% erts_internal:map_next/3 returns several entries at once, as
% {K1, V1, {K2, V2, ... NextIterator}}. How many is not specified: these tests
% only follow the iterators.
-module(test_map_next).

-export([start/0, id/1, gc_walk/3, send_back/2]).

start() ->
    ok = test_walk(),
    ok = test_every_iterator_can_be_resumed(),
    ok = test_colliding_keys(),
    ok = test_ordered(),
    ok = test_other_process(),
    ok = test_external_term(),
    ok = test_badarg(),
    ok = test_any_path(),
    ok = test_gc(),
    0.

id(X) -> X.

% Around the number of entries returned at once and the number above which maps
% are backed by a trie, on AtomVM and on BEAM.
sizes() ->
    [0, 1, 2, 3, 7, 8, 9, 15, 16, 17, 31, 32, 33, 39, 40, 41, 72, 73, 127, 128, 129, 130, 1000].

test_walk() ->
    foreach(
        fun(N) ->
            Entries = entries(N),
            % A map built at once, a map that grew and a map that shrunk
            Map1 = maps:from_list(Entries),
            Map2 = put_all(Entries, #{}),
            Map3 = remove_all(seq(N + 1, N + 200), maps:from_list(entries(N + 200))),
            ok = check_walk(Map1, Map1),
            ok = check_walk(Map2, Map1),
            ok = check_walk(Map3, Map1),
            % A map that may be flat, whatever its size
            Map4 = maps:from_keys(seq(1, N), []),
            ok = check_walk(Map4, Map4)
        end,
        sizes()
    ).

check_walk(Map, Expected) ->
    Entries = walk([0 | Map]),
    true = length(Entries) =:= map_size(Expected),
    true = maps:from_list(Entries) =:= Expected,
    % The same entries in the same order each time
    Entries = walk([0 | Map]),
    ok.

test_every_iterator_can_be_resumed() ->
    foreach(
        fun(N) ->
            Map = maps:from_list(entries(N)),
            Iterators = iterators([0 | Map]),
            true = length(Iterators) >= N + 1,
            check_resume(Iterators, walk([0 | Map]))
        end,
        [1, 3, 9, 40, 41, 128, 129, 300]
    ).

% Iterators are the ones found on the way, and Remaining is what is left when
% following the first one.
check_resume([], _Remaining) ->
    ok;
check_resume([Iterator | Tail], Remaining) ->
    Remaining = walk(Iterator),
    NextRemaining =
        case Iterator of
            {K, V, _} ->
                [{K, V} | T] = Remaining,
                T;
            _ ->
                Remaining
        end,
    check_resume(Tail, NextRemaining).

% These integers have the same internal 32 bits hash in AtomVM. All of them are
% in a single node of the trie, and iterators stop in the middle of it.
test_colliding_keys() ->
    Keys = [
        395334298974425,
        524330247635021,
        1694855481964208,
        2085468593114742,
        2278763907807193,
        2376030331820595,
        3048022934981642,
        3210029720014057,
        3519445091340534,
        3863084983571487,
        3882792351273358,
        4253764452553127,
        5044129473364575,
        5296806306506383,
        5553406036982646,
        5788591347465316,
        6114308259816658,
        6311199724935904,
        6322204490184446,
        6454185051416476,
        6458560306654618,
        6657362501431361,
        6693097886131219,
        6828281934959506,
        7075570120341975,
        7080297022903262,
        7242190076092343,
        8516257815796694,
        8824373938951203,
        9248848053112767,
        10209733673639640,
        10550915436594803,
        10772643282046368,
        11163023970110151,
        11468986140747394,
        11783937879368094,
        11906630340111071,
        12044433726666299,
        12682096264697304,
        13015366804316678
    ],
    40 = length(Keys),
    Colliding = [{K, {collision, K}} || K <- ?MODULE:id(Keys)],
    foreach(
        fun(N) ->
            Map = put_all(Colliding, maps:from_list(entries(N))),
            true = map_size(Map) =:= N + 40,
            ok = check_walk(Map, Map),
            check_resume(iterators([0 | Map]), walk([0 | Map]))
        end,
        [0, 89, 200, 1000]
    ).

test_ordered() ->
    foreach(
        fun(N) ->
            Map = maps:from_list(entries(N)),
            Keys = seq(1, N),
            Entries = entries(N),
            Entries = walk([Keys | Map]),
            Reversed = lists:reverse(Entries),
            Reversed = walk([lists:reverse(Keys) | Map]),
            check_resume(iterators([Keys | Map]), Entries)
        end,
        [0, 1, 7, 8, 9, 16, 17, 40, 129, 200]
    ).

test_other_process() ->
    Map = maps:from_list(entries(300)),
    Expected = walk([0 | Map]),
    foreach(
        fun(Step) ->
            {Taken, Iterator} = take(Step, [0 | Map], []),
            Pid = spawn_opt(?MODULE, send_back, [self(), Iterator], []),
            Remaining =
                receive
                    {Pid, Entries} -> Entries
                end,
            Expected = Taken ++ Remaining,
            % The iterator can still be used here
            Expected = Taken ++ walk(Iterator)
        end,
        [0, 1, 7, 8, 9, 39, 40, 41, 150, 299, 300]
    ).

send_back(Pid, Iterator) ->
    Pid ! {self(), walk(Iterator)}.

% The representation of a map may not survive encoding. If so, an iterator is
% rejected rather than going on with the wrong entries.
test_external_term() ->
    foreach(
        fun(N) ->
            Map = maps:from_list(entries(N)),
            foreach(
                fun(Step) ->
                    {Taken, Iterator} = take(Step, [0 | Map], []),
                    Decoded = binary_to_term(term_to_binary(Iterator)),
                    try walk(Decoded) of
                        Remaining -> Map = maps:from_list(Taken ++ Remaining)
                    catch
                        error:badarg when N > 128, Step > 0 -> ok
                    end
                end,
                [0, 1, 8, 9, 40, 41, 100]
            )
        end,
        [100, 128, 129, 1000]
    ).

test_badarg() ->
    Small = maps:from_list(entries(5)),
    Large = maps:from_list(entries(1000)),
    foreach(
        fun(Map) ->
            foreach(
                fun(Path) ->
                    ok = check_badarg(Path, Map, iterator)
                end,
                [foo, 1.0, <<"0">>, {0}, {[]}, {0, 1}, self(), make_ref(), #{}, fun ?MODULE:id/1]
            ),
            ok = check_badarg(0, Map, foo),
            ok = check_badarg(0, Map, {iterator}),
            % Lists of keys. The error may not be raised by the first call.
            ok = check_walk_badarg([missing | Map]),
            ok = check_walk_badarg([[missing] | Map]),
            ok = check_walk_badarg([[1, 2, missing] | Map]),
            ok = check_walk_badarg([[1, 2 | 3] | Map]),
            ok = check_walk_badarg([[1 | #{}] | Map])
        end,
        [Small, Large]
    ),
    ok = check_badarg(-1, Small, iterator),
    ok = check_badarg(6, Small, iterator),
    ok = check_badarg(1 bsl 40, Small, iterator),
    ok = check_badarg(1 bsl 100, Small, iterator),
    ok = check_badarg(1, #{}, iterator),
    foreach(
        fun(NotAMap) ->
            ok = check_badarg(0, NotAMap, iterator),
            ok = check_badarg([], NotAMap, iterator),
            ok = check_badarg([a], NotAMap, iterator)
        end,
        [foo, [], 0, {}, {a, b, none}, [0 | #{a => b}], <<>>, self()]
    ).

check_badarg(Path, Map, Type) ->
    try erts_internal:map_next(?MODULE:id(Path), ?MODULE:id(Map), ?MODULE:id(Type)) of
        Result -> {unexpected, Path, Map, Type, Result}
    catch
        error:badarg -> ok
    end.

check_walk_badarg(Iterator) ->
    try walk(Iterator) of
        Result -> {unexpected, Iterator, Result}
    catch
        error:badarg -> ok
    end.

% Any integer is either rejected or is the path of an actual entry.
test_any_path() ->
    Map = maps:from_list(entries(1000)),
    ok = try_paths(-5000, 5000, 1, Map),
    ok = try_paths(-(1 bsl 63) - 3, -(1 bsl 63) + 3, 1, Map),
    ok = try_paths((1 bsl 63) - 3, (1 bsl 63) + 3, 1, Map),
    ok = try_paths(-(1 bsl 36), 1 bsl 36, 268435399, Map),
    ok = try_paths(-(1 bsl 27) - 3, -(1 bsl 27) + 3, 1, Map),
    ok = try_paths(-(1 bsl 59) - 3, -(1 bsl 59) + 3, 1, Map),
    ok.

try_paths(Path, Max, _Step, _Map) when Path > Max ->
    ok;
try_paths(Path, Max, Step, Map) ->
    try erts_internal:map_next(Path, Map, iterator) of
        {K, V, _} -> V = map_get(K, Map)
    catch
        error:badarg -> ok
    end,
    try_paths(Path + Step, Max, Step, Map).

% With a heap that is always almost full, all calls collect garbage. Both the
% entries and other terms are checked afterwards. The size of the garbage varies
% so that it also happens if the heap isn't full.
test_gc() ->
    Options =
        case erlang:system_info(machine) of
            "ATOM" -> [[], [{atomvm_heap_growth, minimum}], [{fullsweep_after, 0}]];
            "BEAM" -> [[], [{fullsweep_after, 0}]]
        end,
    foreach(
        fun(ProcessOptions) ->
            foreach(
                fun({N, Type}) ->
                    foreach(
                        fun(I) ->
                            % The heap is full at another point each time
                            Garbage = I * 5,
                            {Pid, Ref} = spawn_opt(
                                ?MODULE, gc_walk, [N, Type, Garbage], [monitor | ProcessOptions]
                            ),
                            receive
                                {'DOWN', Ref, process, Pid, Reason} -> normal = Reason
                            end
                        end,
                        seq(0, 8)
                    )
                end,
                % Flat maps, and one that is backed by a trie
                [{5, any}, {100, any}, {150, any}, {5, ordered}, {150, ordered}]
            )
        end,
        Options
    ).

gc_walk(N, Type, Garbage) ->
    Map = maps:from_list(entries(N)),
    Path =
        case Type of
            any -> 0;
            ordered -> seq(1, N)
        end,
    Live = make_live(N),
    Entries = gc_walk_loop([Path | Map], Garbage, Live, []),
    N = length(Entries),
    Map = maps:from_list(Entries),
    Live = make_live(N),
    ok.

gc_walk_loop({K, V, Next}, Garbage, Live, Acc) ->
    gc_walk_loop(Next, Garbage, Live, [{K, V} | Acc]);
gc_walk_loop(none, _Garbage, _Live, Acc) ->
    Acc;
gc_walk_loop([Path | Map], Garbage, {live, N, _, _} = Live, Acc) ->
    Garbage = length(seq(1, Garbage)),
    Next = erts_internal:map_next(Path, Map, iterator),
    Live = make_live(N),
    gc_walk_loop(Next, Garbage, Live, Acc).

make_live(N) ->
    {live, N, [N, {N, <<N:32>>}], #{N => [N], live => {N}}}.

%% Follow an iterator to its end

walk({K, V, Next}) ->
    [{K, V} | walk(Next)];
walk(none) ->
    [];
walk([Path | Map]) ->
    walk(erts_internal:map_next(Path, Map, iterator)).

%% All the iterators, including those that are not a tuple

iterators({_K, _V, Next} = Iterator) ->
    [Iterator | iterators(Next)];
iterators(none) ->
    [none];
iterators([Path | Map] = Iterator) ->
    [Iterator | iterators(erts_internal:map_next(Path, Map, iterator))].

take(0, Iterator, Acc) ->
    {lists:reverse(Acc), Iterator};
take(N, {K, V, Next}, Acc) ->
    take(N - 1, Next, [{K, V} | Acc]);
take(N, [Path | Map], Acc) ->
    take(N, erts_internal:map_next(Path, Map, iterator), Acc);
take(_N, none, Acc) ->
    {lists:reverse(Acc), none}.

%% There is no estdlib here

entries(N) ->
    [{I, {value, [I]}} || I <- seq(1, N)].

seq(From, To) when From > To ->
    [];
seq(From, To) ->
    [From | seq(From + 1, To)].

put_all([], Map) ->
    Map;
put_all([{K, V} | T], Map) ->
    put_all(T, Map#{K => V}).

remove_all([], Map) ->
    Map;
remove_all([K | T], Map) ->
    remove_all(T, maps:remove(K, Map)).

foreach(_Fun, []) ->
    ok;
foreach(Fun, [H | T]) ->
    _ = Fun(H),
    foreach(Fun, T).
