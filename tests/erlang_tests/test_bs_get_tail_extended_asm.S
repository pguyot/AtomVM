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

%% This function takes a binary and another term, and returns the binary without its
%% first byte and this term. bs_get_tail reads the match context in x16, may
%% collect garbage, and reads the context again after that.

{module, test_bs_get_tail_extended_asm}.

{exports, [{get_tail, 2}]}.

{attributes, []}.

{labels, 4}.

{function, get_tail, 2, 2}.
{label, 1}.
{func_info, {atom, test_bs_get_tail_extended_asm}, {atom, get_tail}, 2}.
{label, 2}.
{test, bs_start_match3, {f, 3}, 2, [{x, 0}], {x, 0}}.
{move, {x, 0}, {x, 16}}.
{test, bs_skip_bits2, {f, 3}, [{x, 16}, {integer, 8}, 1, {field_flags, [unsigned, big]}]}.
{bs_get_tail, {x, 16}, {x, 0}, 2}.
{test_heap, 3, 2}.
{put_tuple2, {x, 0}, {list, [{x, 0}, {x, 1}]}}.
return.
{label, 3}.
{move, {atom, no_match}, {x, 0}}.
return.
