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

%% Compare terms of all types with one another, with the instructions that a JIT compiler
%% has its own code for, and check that the results are those of the operators when they
%% are called as functions, which never use this code, and those of the order of terms:
%% terms/2 has the terms in this order.
%%
%% The operands are in x registers, in y registers, in extended registers (from x16 on),
%% just written to, or literals.
-module(test_term_comparison).

-export([start/0, id/1, compare_x/3, compare_y/3, compare_twice_y/2]).
-export([compare_extended/18, compare_mixed/18]).

%% Each guard is a comparison instruction. The results are not booleans, or the compiler
%% would call the operators instead.
-define(COMPARE(Op, A, B),
    case Op of
        '<' when A < B -> yes;
        '>=' when A >= B -> yes;
        '>' when A > B -> yes;
        '=<' when A =< B -> yes;
        '==' when A == B -> yes;
        '/=' when A /= B -> yes;
        '=:=' when A =:= B -> yes;
        '=/=' when A =/= B -> yes;
        _ -> no
    end
).

-define(LITERAL(Literal),
    {
        Literal,
        fun(Op, X) -> ?COMPARE(Op, X, Literal) end,
        fun(Op, X) -> ?COMPARE(Op, Literal, X) end
    }
).

-define(OPERATORS, ['<', '>=', '>', '=<', '==', '/=', '=:=', '=/=']).

start() ->
    Unique = {make_ref(), fun ?MODULE:id/1, open_port({spawn, "echo"}, []), self()},
    One = ?MODULE:id(1),
    Terms = number(1, terms(One, Unique)),
    %% The same terms at other addresses
    Copies = number(1, terms(One, Unique)),
    ok = each(fun(A) -> check_term(A, Copies) end, Terms),
    %% The same words
    ok = each(fun({_, Term} = A) -> check_pair(A, A, Term =:= Term) end, Terms),
    ok = check_literals(Terms),
    0.

%% Terms in increasing order. Those of the same list are equal, but not exactly equal if
%% they have different types. One is what integers are multiplied with, so that the
%% compiler does not know the terms.
%%
%% Some floats, large integers and binaries have a word that would be a small integer if
%% it was a term, and is not in the order of the terms: 16#1F and 16#2F end with its tag,
%% as the floats -0.58 and -0.33.
terms(One, {Ref, Fun, Port, Pid}) ->
    Large = id(<<"0123456789012345678901234567890123456789012345678901234567890123456789">>),
    %% The empty tuples and the binaries are made at run time: literals are the same word
    <<_:1/binary, SubBinary:66/binary, _/binary>> = Large,
    [
        [-(One bsl 70)],
        %% Smallest small integers and the integers before them, of 64-bit and 32-bit systems
        [-(One bsl 59) - 1],
        [-(One bsl 59)],
        [-(One bsl 27) - 1],
        [-(One bsl 27)],
        [-5.5 * One],
        [-5 * One, -5.0 * One],
        [-One],
        [-0.58 * One],
        [-0.33 * One],
        [0 * One, 0.0 * One],
        [0.5 * One],
        [One],
        [5 * One, 5.0 * One],
        [5.5 * One],
        [6 * One],
        [(One bsl 27) - 1],
        [One bsl 27, 134217728.0 * One],
        [(One bsl 40) + 16#2F],
        [16#123456789AB * One],
        [(One bsl 41) + 16#1F],
        [(One bsl 59) - 1],
        [One bsl 59],
        [One bsl 70],
        [(One bsl 71) + 16#2F],
        [(One bsl 72) + 16#1F],
        [1.0e30 * One],
        %% The first 8 bytes of some names are the same
        [id('')],
        [id(a)],
        [id(aa)],
        [id(abcdefgh)],
        [id(abcdefgh_x)],
        [id(abcdefgh_y)],
        [id(abcdefghi)],
        [id(b)],
        [id(true)],
        [id('é')],
        [Ref],
        [Fun],
        [Port],
        [Pid],
        [list_to_tuple(id([]))],
        [{One}, {1.0 * One}],
        [{2 * One}],
        [{id(a)}],
        [{Port}],
        [{list_to_tuple(id([]))}],
        [{id([])}],
        [{-One, 3}],
        [{One, 2}],
        [{5.0 * One, a}],
        [{5 * One, b}],
        [{One bsl 70, 1}],
        [{One bsl 70, 2}],
        [{id(a), 1}],
        [{id(a), 2}],
        [{id(a), {One}}],
        [{id(a), {One * 2}}],
        [{id(a), [One]}],
        [{id(a), [One * 2]}],
        [{id(a), <<(96 + One)>>}],
        [{id(a), <<(97 + One)>>}],
        [{id(abcdefgh_x), 1}],
        [{id(abcdefgh_y), 0}],
        [{id(b), 1}],
        [{{One}, 1}, {{1.0 * One}, 1}],
        [{{One * 2}, 0}],
        [{[One], 1}, {[1.0 * One], 1}],
        [{[One * 2], 0}],
        [{One, 2, 3}],
        [{One, 2, 4}],
        [{One, 3, 3}],
        [{One * 2, 2, 3}],
        [{{One, {a, One}}, 1, 1}],
        [{{One, {a, One * 2}}, 0, 0}],
        [id(#{})],
        [#{a => One}, #{a => 1.0 * One}],
        [#{a => One * 2}],
        [#{b => One}],
        [#{a => One, b => 1}],
        [id([])],
        [[One | 2]],
        [[One]],
        [[One, 2]],
        [[One, 3]],
        [[One * 2]],
        [[id(a)]],
        [[[One]]],
        [list_to_binary(id([]))],
        [<<(16#1E + One), 0, 0, 0, 0, 0, 0, 9>>],
        [<<(16#2E + One), 0, 0, 0, 0, 0, 0, 1>>],
        %% The same bytes, but not the same kind of boxed term
        [SubBinary, list_to_binary([SubBinary])],
        [<<(96 + One)>>],
        [<<(96 + One), $b>>],
        [<<(97 + One)>>]
    ].

literals() ->
    [
        ?LITERAL(-1),
        ?LITERAL(5),
        ?LITERAL(16#123456789AB),
        ?LITERAL(16#400000000000000000),
        ?LITERAL(5.0),
        ?LITERAL(abcdefgh_x),
        ?LITERAL({}),
        ?LITERAL({5, b}),
        ?LITERAL({a, {1}}),
        ?LITERAL(#{a => 1}),
        ?LITERAL([]),
        ?LITERAL([1, 2]),
        ?LITERAL(<<"ab">>)
    ].

number(_Position, []) -> [];
number(Position, [Equal | T]) -> [{Position, Term} || Term <- Equal] ++ number(Position + 1, T).

each(_Fun, []) ->
    ok;
each(Fun, [H | T]) ->
    Fun(H),
    each(Fun, T).

check_term(A, Terms) ->
    each(fun(B) -> check_pair(A, B, undefined) end, Terms).

check_pair({PositionA, A} = TermA, {PositionB, B} = TermB, Exact) ->
    each(
        fun(Op) ->
            Expected = expected(Op, A, B),
            check_order(Op, PositionA, PositionB, Exact, Expected, {A, B}),
            Results = [
                ?MODULE:compare_x(Op, A, B),
                compare_written(Op, {TermA, TermB}),
                ?MODULE:compare_y(Op, A, B),
                ?MODULE:compare_extended(
                    Op, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, A, B
                ),
                ?MODULE:compare_mixed(Op, A, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, B),
                ?MODULE:compare_mixed(
                    opposite(Op), B, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, A
                )
            ],
            check_results(Results, Expected, {Op, A, B})
        end,
        ?OPERATORS
    ),
    check_results([?MODULE:compare_twice_y(A, B)], expected('==', A, B), {twice, A, B}).

check_literals(Terms) ->
    each(
        fun({Literal, WithRight, WithLeft}) ->
            each(
                fun({_, Term}) ->
                    each(
                        fun(Op) ->
                            Right = [WithRight(Op, Term)],
                            check_results(Right, expected(Op, Term, Literal), {Op, Term, Literal}),
                            Left = [WithLeft(Op, Term)],
                            check_results(Left, expected(Op, Literal, Term), {Op, Literal, Term})
                        end,
                        ?OPERATORS
                    )
                end,
                Terms
            )
        end,
        literals()
    ).

expected(Op, A, B) ->
    case apply(erlang, Op, [A, B]) of
        true -> yes;
        false -> no
    end.

check_order('<', PositionA, PositionB, _Exact, Expected, Pair) ->
    check_position(PositionA < PositionB, Expected, Pair);
check_order('==', PositionA, PositionB, _Exact, Expected, Pair) ->
    check_position(PositionA =:= PositionB, Expected, Pair);
check_order('=:=', _PositionA, _PositionB, true, Expected, Pair) ->
    check_position(true, Expected, Pair);
check_order(_Op, _PositionA, _PositionB, _Exact, _Expected, _Pair) ->
    ok.

check_position(true, yes, _Pair) -> ok;
check_position(false, no, _Pair) -> ok;
check_position(_, _, Pair) -> exit({order, Pair}).

check_results([], _Expected, _Comparison) ->
    ok;
check_results([Expected | T], Expected, Comparison) ->
    check_results(T, Expected, Comparison);
check_results(Results, Expected, Comparison) ->
    exit({comparison, Comparison, {left, length(Results)}, {expected, Expected}}).

opposite('<') -> '>';
opposite('>') -> '<';
opposite('>=') -> '=<';
opposite('=<') -> '>=';
opposite(Op) -> Op.

compare_x(Op, A, B) ->
    ?COMPARE(Op, A, B).

%% Two comparisons, so that the second one finds what the first one has left
compare_written(Op, {{_, A}, {_, B}}) ->
    First = ?COMPARE(Op, A, B),
    case ?COMPARE(Op, A, B) of
        First -> First;
        _ -> different
    end.

compare_y(Op, A, B) ->
    ok = ?MODULE:id(ok),
    Result = ?COMPARE(Op, A, B),
    {Result, A, B} = ?MODULE:id({Result, A, B}),
    Result.

%% The second comparison finds the operands in the registers of the first one
compare_twice_y(A, B) ->
    ok = ?MODULE:id(ok),
    Result =
        if
            A =< B, B =< A -> yes;
            true -> no
        end,
    {Result, A, B} = ?MODULE:id({Result, A, B}),
    Result.

compare_extended(Op, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, A, B) ->
    ?COMPARE(Op, A, B).

compare_mixed(Op, A, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, B) ->
    ?COMPARE(Op, A, B).

id(X) -> X.
