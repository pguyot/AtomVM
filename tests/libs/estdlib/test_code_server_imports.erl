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

-module(test_code_server_imports).

-export([count/0, call/2]).

% Number of functions that this module imports from test_code_server_imports_callee
count() -> 40.

% Each clause has the only call of its function
call(1, X) -> test_code_server_imports_callee:f1(X);
call(2, X) -> test_code_server_imports_callee:f2(X);
call(3, X) -> test_code_server_imports_callee:f3(X);
call(4, X) -> test_code_server_imports_callee:f4(X);
call(5, X) -> test_code_server_imports_callee:f5(X);
call(6, X) -> test_code_server_imports_callee:f6(X);
call(7, X) -> test_code_server_imports_callee:f7(X);
call(8, X) -> test_code_server_imports_callee:f8(X);
call(9, X) -> test_code_server_imports_callee:f9(X);
call(10, X) -> test_code_server_imports_callee:f10(X);
call(11, X) -> test_code_server_imports_callee:f11(X);
call(12, X) -> test_code_server_imports_callee:f12(X);
call(13, X) -> test_code_server_imports_callee:f13(X);
call(14, X) -> test_code_server_imports_callee:f14(X);
call(15, X) -> test_code_server_imports_callee:f15(X);
call(16, X) -> test_code_server_imports_callee:f16(X);
call(17, X) -> test_code_server_imports_callee:f17(X);
call(18, X) -> test_code_server_imports_callee:f18(X);
call(19, X) -> test_code_server_imports_callee:f19(X);
call(20, X) -> test_code_server_imports_callee:f20(X);
call(21, X) -> test_code_server_imports_callee:f21(X);
call(22, X) -> test_code_server_imports_callee:f22(X);
call(23, X) -> test_code_server_imports_callee:f23(X);
call(24, X) -> test_code_server_imports_callee:f24(X);
call(25, X) -> test_code_server_imports_callee:f25(X);
call(26, X) -> test_code_server_imports_callee:f26(X);
call(27, X) -> test_code_server_imports_callee:f27(X);
call(28, X) -> test_code_server_imports_callee:f28(X);
call(29, X) -> test_code_server_imports_callee:f29(X);
call(30, X) -> test_code_server_imports_callee:f30(X);
call(31, X) -> test_code_server_imports_callee:f31(X);
call(32, X) -> test_code_server_imports_callee:f32(X);
call(33, X) -> test_code_server_imports_callee:f33(X);
call(34, X) -> test_code_server_imports_callee:f34(X);
call(35, X) -> test_code_server_imports_callee:f35(X);
call(36, X) -> test_code_server_imports_callee:f36(X);
call(37, X) -> test_code_server_imports_callee:f37(X);
call(38, X) -> test_code_server_imports_callee:f38(X);
call(39, X) -> test_code_server_imports_callee:f39(X);
call(40, X) -> test_code_server_imports_callee:f40(X).
