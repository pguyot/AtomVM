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

-module(test_code_server_imports_callee).

-export([
    f1/1,
    f2/1,
    f3/1,
    f4/1,
    f5/1,
    f6/1,
    f7/1,
    f8/1,
    f9/1,
    f10/1,
    f11/1,
    f12/1,
    f13/1,
    f14/1,
    f15/1,
    f16/1,
    f17/1,
    f18/1,
    f19/1,
    f20/1,
    f21/1,
    f22/1,
    f23/1,
    f24/1,
    f25/1,
    f26/1,
    f27/1,
    f28/1,
    f29/1,
    f30/1,
    f31/1,
    f32/1,
    f33/1,
    f34/1,
    f35/1,
    f36/1,
    f37/1,
    f38/1,
    f39/1,
    f40/1
]).

% Only test_code_server_imports calls these functions
f1(X) -> {1, X}.
f2(X) -> {2, X}.
f3(X) -> {3, X}.
f4(X) -> {4, X}.
f5(X) -> {5, X}.
f6(X) -> {6, X}.
f7(X) -> {7, X}.
f8(X) -> {8, X}.
f9(X) -> {9, X}.
f10(X) -> {10, X}.
f11(X) -> {11, X}.
f12(X) -> {12, X}.
f13(X) -> {13, X}.
f14(X) -> {14, X}.
f15(X) -> {15, X}.
f16(X) -> {16, X}.
f17(X) -> {17, X}.
f18(X) -> {18, X}.
f19(X) -> {19, X}.
f20(X) -> {20, X}.
f21(X) -> {21, X}.
f22(X) -> {22, X}.
f23(X) -> {23, X}.
f24(X) -> {24, X}.
f25(X) -> {25, X}.
f26(X) -> {26, X}.
f27(X) -> {27, X}.
f28(X) -> {28, X}.
f29(X) -> {29, X}.
f30(X) -> {30, X}.
f31(X) -> {31, X}.
f32(X) -> {32, X}.
f33(X) -> {33, X}.
f34(X) -> {34, X}.
f35(X) -> {35, X}.
f36(X) -> {36, X}.
f37(X) -> {37, X}.
f38(X) -> {38, X}.
f39(X) -> {39, X}.
f40(X) -> {40, X}.
