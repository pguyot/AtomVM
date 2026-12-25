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

%% bs_init_bits and bs_append, which OTP 28 and later do not know, with a
%% destination in an extended register that is not live before them. Both may
%% collect garbage, which frees that register before it is written. The compiler
%% does not do this: it has them write to a live register.
%%
%% Both functions take an integer, a binary and a term, and return the new binary
%% followed by the arguments.

{module, test_legacy_bs_dest_asm}.

{exports, [{init, 3}, {append, 3}]}.

{attributes, []}.

{labels, 5}.

{function, init, 3, 2}.
{label, 1}.
{func_info, {atom, test_legacy_bs_dest_asm}, {atom, init}, 3}.
{label, 2}.
{bs_init_bits, {f, 0}, 40, 0, 3, {field_flags, []}, {x, 16}}.
{bs_put_integer, {f, 0}, {integer, 40}, 1, {field_flags, [unsigned, big]}, {x, 0}}.
{move, {x, 16}, {x, 3}}.
{test_heap, 5, 4}.
{put_tuple2, {x, 0}, {list, [{x, 3}, {x, 0}, {x, 1}, {x, 2}]}}.
return.

{function, append, 3, 4}.
{label, 3}.
{func_info, {atom, test_legacy_bs_dest_asm}, {atom, append}, 3}.
{label, 4}.
{bs_append, {f, 0}, {integer, 40}, 0, 3, 8, {x, 1}, {field_flags, []}, {x, 16}}.
{bs_put_integer, {f, 0}, {integer, 40}, 1, {field_flags, [unsigned, big]}, {x, 0}}.
{move, {x, 16}, {x, 3}}.
{test_heap, 5, 4}.
{put_tuple2, {x, 0}, {list, [{x, 3}, {x, 0}, {x, 1}, {x, 2}]}}.
return.
