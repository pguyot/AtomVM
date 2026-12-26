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
% Loaded again by test_code_load_running while its functions are running

-module(running_module).

-export([outer/1, imports/1, import_raise/1]).

outer(F) ->
    X = middle(F),
    {outer, X}.

middle(F) ->
    X = inner(F),
    {middle, X}.

inner(F) ->
    X = F(),
    {inner, X}.

% Functions of other modules, and NIFs, that this version of the module has not
% called before, from each kind of call
imports(X) ->
    A = test_code_load_running:id(X),
    B = tail_import(A),
    C = tail_import_framed(B),
    D = tail_nif_framed(C),
    X = binary_to_term(D),
    {imports, A, B, C}.

tail_import(X) -> test_code_load_running:tail_id(X).

tail_import_framed(X) ->
    Y = test_code_load_running:id(X),
    test_code_load_running:tail_id_framed(Y).

tail_nif_framed(X) ->
    Y = test_code_load_running:id(X),
    term_to_binary(Y).

import_raise(X) ->
    Y = test_code_load_running:raise(X),
    {import_raise, Y}.
