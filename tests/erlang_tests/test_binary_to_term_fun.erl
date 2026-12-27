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

-module(test_binary_to_term_fun).

-export([start/0, make_fun/2, id/1]).

start() ->
    ok = test_same_fun(),
    ok = test_other_free_variables(),
    ok = test_round_trip(),
    0.

% One argument and two free variables
make_fun(A, B) -> fun(X) -> {X, A, B} end.

% Also hides arities from the compiler. If it knows the range of one, it tests
% is_function/2 with an instruction that has a register for the arity, and the JIT does
% not support this.
id(X) -> X.

test_same_fun() ->
    Fun = binary_to_term(encode_fun(1, [aaa, {bbb}])),
    true = is_function(Fun, 1),
    {x, aaa, {bbb}} = Fun(x),
    ok.

% The function has three parameters, and the module tells which ones are free variables
test_other_free_variables() ->
    ok = test_unknown_fun(2, [aaa]),
    ok = test_unknown_fun(0, [aaa, bbb, ccc]),
    ok = test_unknown_fun(3, []).

% As when the module has no such function, there is a fun but it cannot be called
test_unknown_fun(Arity, FreeVariables) ->
    Fun = binary_to_term(encode_fun(Arity, FreeVariables)),
    true = is_function(Fun, id(Arity)),
    false = is_function(Fun, 1),
    ok =
        try
            {unexpected, call(Fun, Arity)}
        catch
            error:{badfun, Fun} ->
                % BEAM
                ok;
            error:undef ->
                % AtomVM
                ok
        end,
    ok.

% A node that does not know a fun can send it to one that does
test_round_trip() ->
    ok = test_round_trip(encode_fun(1, [aaa, {bbb}]), 1),
    ok = test_round_trip(encode_fun(2, [aaa]), 2),
    ok = test_round_trip(encode_fun(0, [aaa, bbb, ccc]), 0),
    ok = test_round_trip(encode_fun(test_binary_to_term_no_module, 1, [aaa, {bbb}]), 1),
    ok = test_round_trip(encode_fun(test_binary_to_term_no_module, 3, [aaa]), 3),
    ok = test_round_trip(encode_fun(test_binary_to_term_no_module, 2, []), 2).

test_round_trip(Bin, Arity) ->
    Fun1 = binary_to_term(Bin),
    true = is_function(Fun1, id(Arity)),
    % The arity, the free variables and all the rest
    Bin = term_to_binary(Fun1),
    Fun2 = binary_to_term(Bin),
    true = is_function(Fun2, id(Arity)),
    true = Fun1 =:= Fun2,
    ok.

call(Fun, 0) -> Fun();
call(Fun, 2) -> Fun(x, x);
call(Fun, 3) -> Fun(x, x, x).

% The fun of make_fun/2, with another arity and other free variables
encode_fun(Arity, FreeVariables) ->
    encode_fun(?MODULE, Arity, FreeVariables).

encode_fun(Module, Arity, FreeVariables) ->
    A = id(aaa),
    B = id({bbb}),
    <<131, 112, _Size:32, 1, Uniq:16/binary, Index:32, 2:32, Rest/binary>> =
        term_to_binary(?MODULE:make_fun(A, B)),
    % Old index, old uniq and pid
    ModuleSize = byte_size(encode_terms([?MODULE])),
    CommonSize = byte_size(Rest) - ModuleSize - byte_size(encode_terms([A, B])),
    <<_:ModuleSize/binary, Common:CommonSize/binary, _/binary>> = Rest,
    Encoded =
        <<Arity, Uniq/binary, Index:32, (length(FreeVariables)):32, (encode_terms([Module]))/binary,
            Common/binary, (encode_terms(FreeVariables))/binary>>,
    <<131, 112, (byte_size(Encoded) + 4):32, Encoded/binary>>.

encode_terms([]) ->
    <<>>;
encode_terms([Term | Tail]) ->
    <<131, Encoded/binary>> = term_to_binary(Term),
    <<Encoded/binary, (encode_terms(Tail))/binary>>.
