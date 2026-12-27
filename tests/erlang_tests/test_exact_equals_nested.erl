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

% Exact equality of nested terms, with =:= and =/=, and as keys of maps.
-module(test_exact_equals_nested).

-export([start/0, id/1]).

% Flat maps, with the search of small ones and the one of maps of more than 32
% associations, and a trie: maps that grow above 48 associations are backed by one
-define(SIZES, [1, 8, 33, 49]).

start() ->
    ok = foreach(fun check_same/1, same()),
    ok = foreach(fun check_different/1, different()),
    0.

id(X) -> X.

% Each term is compared with a copy, which has no word in common but immediates
same() ->
    [
        {{b_local, {b_literal, foo}, 2}, {b_local, {b_literal, foo}, 2}},
        {{get_hd, [{b_var, 1}]}, {get_hd, [{b_var, 1}]}},
        {{'=:=', {b_var, 1}, {b_literal, []}}, {'=:=', {b_var, 1}, {b_literal, []}}},
        {{{a, 1}, {b, 2}, {c, 3}}, {{a, 1}, {b, 2}, {c, 3}}},
        {[{a, 1}, {b, 2}, {c, 3}], [{a, 1}, {b, 2}, {c, 3}]},
        {[[a], [b], [c]], [[a], [b], [c]]},
        {{a, {b, {c, {d, {e, 1}}}}}, {a, {b, {c, {d, {e, 1}}}}}},
        {[a, [b, [c, [d, [e]]]]], [a, [b, [c, [d, [e]]]]]},
        {{{}, [], {{}}}, {{}, [], {{}}}},
        {[{a, 1} | b], [{a, 1} | b]},
        {[{a, 1} | {b, 1}], [{a, 1} | {b, 1}]},
        {{a, [{b, 1} | {c, 1}]}, {a, [{b, 1} | {c, 1}]}},
        {{x, #{{a, 1} => [b]}}, {x, #{{a, 1} => [b]}}},
        {{x, fun ?MODULE:id/1}, {x, fun ?MODULE:id/1}}
    ] ++
        [{wide_tuple(N, none), wide_tuple(N, none)} || N <- [7, 8, 9, 10, 20]] ++
        [{long_list(N, none), long_list(N, none)} || N <- [7, 8, 9, 10, 20]] ++
        [{{x, long_list(N, none)}, {x, long_list(N, none)}} || N <- [7, 8, 9, 10, 20]] ++
        [{{x, wide_tuple(N, none)}, {x, wide_tuple(N, none)}} || N <- [7, 8, 9, 10, 20]] ++
        lists_append([nested(A, B) || {A, B} <- same_leaves()]).

different() ->
    [
        % In the first, the second and the last element
        {{{a, 1}, {b, 2}, {c, 3}}, {{a, 9}, {b, 2}, {c, 3}}},
        {{{a, 1}, {b, 2}, {c, 3}}, {{a, 1}, {b, 9}, {c, 3}}},
        {{{a, 1}, {b, 2}, {c, 3}}, {{a, 1}, {b, 2}, {c, 9}}},
        {[{a, 1}, {b, 2}, {c, 3}], [{a, 9}, {b, 2}, {c, 3}]},
        {[{a, 1}, {b, 2}, {c, 3}], [{a, 1}, {b, 9}, {c, 3}]},
        {[{a, 1}, {b, 2}, {c, 3}], [{a, 1}, {b, 2}, {c, 9}]},
        {{b_local, {b_literal, foo}, 2}, {b_local, {b_literal, bar}, 2}},
        {{b_local, {b_literal, foo}, 2}, {b_local, {b_literal, foo}, 3}},
        {{get_hd, [{b_var, 1}]}, {get_hd, [{b_var, 2}]}},
        {{get_hd, [{b_var, 1}]}, {get_tl, [{b_var, 1}]}},
        {
            {get_tuple_element, [{b_var, 1}, {b_literal, 0}]},
            {get_tuple_element, [{b_var, 1}, {b_literal, 1}]}
        },
        % An equal pair, or one that is not decided at once, before a different one
        {{{a, {1}}, {b, 2}}, {{a, {1}}, {b, 3}}},
        {{{a, {1}}, b}, {{a, {1}}, c}},
        {{{a, {1}}, {b, {2}}, c}, {{a, {1}}, {b, {3}}, c}},
        {[{a, {1}}, {b, 2}], [{a, {1}}, {b, 3}]},
        {[{a, {1}} | b], [{a, {1}} | c]},
        {[{a, {1}}, {b, {2}}, c], [{a, {1}}, {b, {3}}, c]},
        % At depth 2 and 3
        {{a, {b, {c, 1}}}, {a, {b, {c, 2}}}},
        {{a, {b, {c, {d, 1}}}}, {a, {b, {c, {d, 2}}}}},
        {{a, {b, [c, 1]}}, {a, {b, [c, 2]}}},
        {{a, [{b, [c, 1]}]}, {a, [{b, [c, 2]}]}},
        {[a, [b, [c, 1]]], [a, [b, [c, 2]]]},
        {[a, [b, {c, {d, 1}}]], [a, [b, {c, {d, 2}}]]},
        % In size
        {{a, {b, 1}}, {a, {b, 1}, 1}},
        {{a, {b, 1}}, {a, {b, 1, 1}}},
        {{a, {b, {c, 1}}}, {a, {b, {c, 1, 1}}}},
        {{a, {}}, {a, {{}}}},
        {[{a, 1}], [{a, 1}, {a, 1}]},
        {{x, [{a, 1}]}, {x, [{a, 1}, {a, 1}]}},
        {{x, []}, {x, [{a, 1}]}},
        % In type
        {{x, {a, 1}}, {x, [a, 1]}},
        {{x, {a, 1}}, {x, #{a => 1}}},
        {{x, <<"a">>}, {x, "a"}},
        {{x, 1 bsl 64}, {x, {1, 64}}},
        {{x, 1 bsl 64}, {x, <<1, 0, 0, 0, 0, 0, 0, 0, 0>>}},
        {{x, #{{a, 1} => [b]}}, {x, #{{a, 1} => [c]}}},
        {{x, #{{a, 1} => [b]}}, {x, #{{a, 2} => [b]}}},
        {{x, fun ?MODULE:id/1}, {x, fun ?MODULE:start/0}},
        % In the tail
        {[{a, 1} | b], [{a, 1} | c]},
        {[{a, 1} | b], [{a, 1}]},
        {[{a, 1} | b], [{a, 1}, b]},
        {[{a, 1} | {b, 1}], [{a, 1} | {b, 2}]},
        {[{a, 1} | {b, 1}], [{a, 1}, {b, 1}]},
        {{x, [{a, 1} | {b, 1}]}, {x, [{a, 1} | {b, 2}]}}
    ] ++
        [{wide_tuple(N, none), wide_tuple(N, I)} || {N, I} <- places()] ++
        [{long_list(N, none), long_list(N, I)} || {N, I} <- places()] ++
        [{{x, long_list(N, none)}, {x, long_list(N, I)}} || {N, I} <- places()] ++
        [{{x, wide_tuple(N, none)}, {x, wide_tuple(N, I)}} || {N, I} <- places()] ++
        [{long_list(N, none), long_list(N + 1, none)} || N <- [1, 2, 7, 8, 9, 20]] ++
        [{long_list(N, none), long_list(N, none) ++ z} || N <- [1, 2, 7, 8, 9, 20]] ++
        lists_append([nested(A, B) || {A, B} <- signed_zeros() ++ different_leaves()]).

% The first, a middle and the last of N elements, and those around the 8th
places() ->
    [
        {N, I}
     || N <- [7, 8, 9, 10, 20],
        I <- [1, 4, 7, 8, 9, 10, 20],
        I =< N
    ].

% N elements that are compound, the one at Different having another value
wide_tuple(N, Different) ->
    list_to_tuple(long_list(N, Different)).

long_list(N, Different) ->
    [wide_element(I, Different) || I <- seq(1, N)].

wide_element(I, I) -> {e, -I};
wide_element(I, _) -> {e, I}.

% Terms that can be equal and not be the same word, although they are not compound
same_leaves() ->
    Big = <<"0123456789abcdefghijklmnopqrstuvwxyz0123456789abcdefghijklmnopqrstuvwxyz01234567">>,
    Small = <<"0123456789abcdefghijklmn">>,
    [
        {1.5, 1.5},
        {1 bsl 30, 1 bsl 30},
        {1 bsl 62, 1 bsl 62},
        {1 bsl 100, 1 bsl 100},
        {-(1 bsl 100), -(1 bsl 100)},
        {Small, part(<<"xx", Small/binary, "yy", Big/binary>>, 2, byte_size(Small))},
        {Big, part(<<"xx", Big/binary, "yy">>, 2, byte_size(Big))},
        {
            part(<<"xx", Big/binary, "yy">>, 2, byte_size(Big)),
            part(<<"z", Big/binary, "yyy">>, 1, byte_size(Big))
        },
        {<<5:3>>, bits(<<2:2, 5:3, 7:3>>, 2, 3)},
        {<<Small/binary, 5:3>>, bits(<<2:2, Small/binary, 5:3, 7:3>>, 2, 24 * 8 + 3)},
        {<<Big/binary, 5:3>>, bits(<<2:2, Big/binary, 5:3, 7:3>>, 2, 80 * 8 + 3)}
    ].

different_leaves() ->
    Big = <<"0123456789abcdefghijklmnopqrstuvwxyz0123456789abcdefghijklmnopqrstuvwxyz0123456">>,
    [
        {1.0, 1},
        {1.0, 1.5},
        {1.0e20, 100000000000000000000},
        {1 bsl 30, 1 bsl 31},
        {1 bsl 62, (1 bsl 62) + 1},
        {1 bsl 62, -(1 bsl 62)},
        {1 bsl 100, (1 bsl 100) + 1},
        {1 bsl 100, -(1 bsl 100)},
        {1 bsl 100, 1 bsl 200},
        {<<"abc">>, <<"abd">>},
        {<<"abc">>, <<"abcd">>},
        {<<Big/binary, "7">>, <<Big/binary, "8">>},
        {<<Big/binary, "7">>, part(<<"xx", Big/binary, "8yy">>, 2, byte_size(Big) + 1)},
        {<<5:3>>, <<4:3>>},
        {<<5:3>>, <<5:4>>},
        {<<5:3>>, <<5:3, 0:5>>},
        {<<Big/binary, 5:3>>, bits(<<2:2, Big/binary, 4:3, 7:3>>, 2, 79 * 8 + 3)}
    ].

% These are the same key before OTP 27
signed_zeros() ->
    <<Minus/float>> = id(<<1:1, 0:63>>),
    case get_otp_version() of
        Version when Version =:= atomvm orelse Version >= 27 -> [{id(0.0), Minus}];
        _ -> []
    end.

get_otp_version() ->
    case erlang:system_info(machine) of
        "BEAM" -> list_to_integer(erlang:system_info(otp_release));
        _ -> atomvm
    end.

% A leaf at every place that is looked at in a different way
nested(A, B) ->
    [
        {A, B},
        {{x, A}, {x, B}},
        {[A], [B]},
        {[x, A], [x, B]},
        {[{y, 1}, x | A], [{y, 1}, x | B]},
        {{x, {y, A}}, {x, {y, B}}},
        {{x, {y, A}, z}, {x, {y, B}, z}},
        {{x, [y, A]}, {x, [y, B]}},
        {{x, [{y, A}, z]}, {x, [{y, B}, z]}},
        {{x, {y, {z, A}}}, {x, {y, {z, B}}}},
        {[[[A]]], [[[B]]]}
    ].

part(Bin, Pos, Len) ->
    <<_:Pos/binary, Part:Len/binary, _/binary>> = id(Bin),
    Part.

bits(Bin, Pos, Len) ->
    <<_:Pos, Part:Len/bitstring, _/bitstring>> = id(Bin),
    Part.

check_same({A, B0}) ->
    B = copy(B0),
    ok = check_operators(A, B, true),
    ok = check_operators(B, A, true),
    ok = foreach(
        fun(Size) ->
            ok = check_key(A, B, Size),
            ok = check_key(B, A, Size)
        end,
        ?SIZES
    ).

check_different({A, B0}) ->
    B = copy(B0),
    ok = check_operators(A, B, false),
    ok = check_operators(B, A, false),
    ok = foreach(
        fun(Size) ->
            ok = check_no_key(A, B, Size),
            ok = check_no_key(B, A, Size)
        end,
        ?SIZES
    ).

check_operators(A, B, Same) ->
    Same = id(A) =:= id(B),
    Same = not (id(A) =/= id(B)),
    Same = same_guard(A, B),
    Same = is_member(A, [x, {x}, [x], B]),
    ok.

same_guard(A, B) when A =:= B -> true;
same_guard(A, B) when A =/= B -> false.

is_member(_, []) -> false;
is_member(X, [Y | _]) when X =:= Y -> true;
is_member(X, [_ | T]) -> is_member(X, T).

check_key(A, B, Size) ->
    Map = map_with(A, Size),
    #{B := here} = Map,
    true = is_map_key(B, Map),
    here = map_get(B, Map),
    here = maps:get(B, Map, none),
    Exact = Map#{B := there},
    Size = map_size(Exact),
    #{A := there} = Exact,
    Assoc = Map#{B => there},
    Size = map_size(Assoc),
    #{A := there} = Assoc,
    Removed = maps:remove(B, Map),
    true = map_size(Removed) =:= Size - 1,
    false = is_map_key(A, Removed),
    ok.

check_no_key(A, B, Size) ->
    Map = map_with(A, Size),
    not_found = find(B, Map),
    {found, here} = find(A, Map),
    false = is_map_key(B, Map),
    none = maps:get(B, Map, none),
    Both = Map#{B => there},
    true = map_size(Both) =:= Size + 1,
    {found, here} = find(A, Both),
    {found, there} = find(B, Both),
    Map = maps:remove(B, Both),
    ok.

find(Key, Map) ->
    case Map of
        #{Key := Value} -> {found, Value};
        #{} -> not_found
    end.

% The other keys have the shape of this one, as far as possible, so that they
% cannot be told apart from their first words
map_with(Key, Size) ->
    put_others(Key, Size - 1, #{Key => here}).

put_others(_Key, 0, Map) ->
    Map;
put_others(Key, N, Map) ->
    put_others(Key, N - 1, Map#{other(Key, N) => N}).

other(Key, N) when tuple_size(Key) > 0 ->
    setelement(1 + N rem tuple_size(Key), Key, {other, {N}});
other([_ | T], N) when N rem 2 =:= 0 ->
    [{other, {N}} | T];
other([H | _], N) ->
    [H, {other, {N}}];
other(_, N) ->
    {other, {N}}.

% No literal nor any part of the other term is shared
copy(T) when is_tuple(T) ->
    list_to_tuple(copy(tuple_to_list(T)));
copy([H | T]) ->
    [copy(H) | copy(T)];
copy(X) when is_float(X); is_integer(X) ->
    binary_to_term(term_to_binary(X));
copy(M) when is_map(M) ->
    binary_to_term(term_to_binary(M));
copy(X) ->
    % How a binary was made matters
    X.

foreach(_, []) ->
    ok;
foreach(F, [H | T]) ->
    F(H),
    foreach(F, T).

lists_append([]) -> [];
lists_append([H | T]) -> H ++ lists_append(T).

seq(From, To) when From > To -> [];
seq(From, To) -> [From | seq(From + 1, To)].
