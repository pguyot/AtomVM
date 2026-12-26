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

%% Match 12 binaries, that are written to x16, with few live registers.

{module, test_bs_match_many_registers_asm}.

{exports, [{binaries, 1}]}.

{attributes, []}.

{labels, 4}.

{function, binaries, 1, 2}.
{label, 1}.
{func_info, {atom, test_bs_match_many_registers_asm}, {atom, binaries}, 1}.
{label, 2}.
{test, bs_start_match3, {f, 3}, 1, [{x, 0}], {x, 0}}.
{bs_match, {f, 3}, {x, 0}, {commands, [{ensure_at_least, 16, 8}, {binary, 1, {literal, []}, 2, 8, {x, 16}}]}}.
{move, {x, 16}, {x, 1}}.
{bs_match, {f, 3}, {x, 0}, {commands, [{ensure_at_least, 16, 8}, {binary, 2, {literal, []}, 2, 8, {x, 16}}]}}.
{move, {x, 16}, {x, 2}}.
{bs_match, {f, 3}, {x, 0}, {commands, [{ensure_at_least, 16, 8}, {binary, 3, {literal, []}, 2, 8, {x, 16}}]}}.
{move, {x, 16}, {x, 3}}.
{bs_match, {f, 3}, {x, 0}, {commands, [{ensure_at_least, 16, 8}, {binary, 4, {literal, []}, 2, 8, {x, 16}}]}}.
{move, {x, 16}, {x, 4}}.
{bs_match, {f, 3}, {x, 0}, {commands, [{ensure_at_least, 16, 8}, {binary, 5, {literal, []}, 2, 8, {x, 16}}]}}.
{move, {x, 16}, {x, 5}}.
{bs_match, {f, 3}, {x, 0}, {commands, [{ensure_at_least, 16, 8}, {binary, 6, {literal, []}, 2, 8, {x, 16}}]}}.
{move, {x, 16}, {x, 6}}.
{bs_match, {f, 3}, {x, 0}, {commands, [{ensure_at_least, 16, 8}, {binary, 7, {literal, []}, 2, 8, {x, 16}}]}}.
{move, {x, 16}, {x, 7}}.
{bs_match, {f, 3}, {x, 0}, {commands, [{ensure_at_least, 16, 8}, {binary, 8, {literal, []}, 2, 8, {x, 16}}]}}.
{move, {x, 16}, {x, 8}}.
{bs_match, {f, 3}, {x, 0}, {commands, [{ensure_at_least, 16, 8}, {binary, 9, {literal, []}, 2, 8, {x, 16}}]}}.
{move, {x, 16}, {x, 9}}.
{bs_match, {f, 3}, {x, 0}, {commands, [{ensure_at_least, 16, 8}, {binary, 10, {literal, []}, 2, 8, {x, 16}}]}}.
{move, {x, 16}, {x, 10}}.
{bs_match, {f, 3}, {x, 0}, {commands, [{ensure_at_least, 16, 8}, {binary, 11, {literal, []}, 2, 8, {x, 16}}]}}.
{move, {x, 16}, {x, 11}}.
{bs_match, {f, 3}, {x, 0}, {commands, [{ensure_at_least, 16, 8}, {binary, 12, {literal, []}, 2, 8, {x, 16}}]}}.
{move, {x, 16}, {x, 12}}.
{test_heap, 13, 13}.
{put_tuple2, {x, 0}, {list, [{x, 1}, {x, 2}, {x, 3}, {x, 4}, {x, 5}, {x, 6}, {x, 7}, {x, 8}, {x, 9}, {x, 10}, {x, 11}, {x, 12}]}}.
return.
{label, 3}.
{move, {atom, no_match}, {x, 0}}.
return.
