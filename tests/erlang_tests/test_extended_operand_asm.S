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

%% Instructions that read an operand in an extended register (from x16 on), and
%% use this register again afterwards: swap, whose operands are both read and
%% written, and bs_get_tail, which may collect garbage and reads the match context
%% again after that.
%%
%% The functions named after swap take 18 arguments and return a tuple of the 18
%% registers after the swap. Those with a y register have a copy of x2 in it, and
%% return it as well, at the end.
%%
%% The others take a binary and 15 other arguments, and return the binary without
%% its first byte followed by these arguments. The match context is in x16.

{module, test_extended_operand_asm}.

{exports, [
    {swap_x_ext, 18},
    {swap_ext_x, 18},
    {swap_ext_ext, 18},
    {swap_ext_ext_reversed, 18},
    {swap_same, 18},
    {swap_y_ext, 18},
    {swap_ext_y, 18},
    {get_tail, 16},
    {get_tail_same, 16}
]}.

{attributes, []}.

{labels, 21}.

{function, swap_x_ext, 18, 2}.
{label, 1}.
{func_info, {atom, test_extended_operand_asm}, {atom, swap_x_ext}, 18}.
{label, 2}.
{swap, {x, 1}, {x, 16}}.
{test_heap, 19, 18}.
{put_tuple2, {x, 0}, {list, [{x, 0}, {x, 1}, {x, 2}, {x, 3}, {x, 4}, {x, 5}, {x, 6}, {x, 7}, {x, 8}, {x, 9}, {x, 10}, {x, 11}, {x, 12}, {x, 13}, {x, 14}, {x, 15}, {x, 16}, {x, 17}]}}.
return.

{function, swap_ext_x, 18, 4}.
{label, 3}.
{func_info, {atom, test_extended_operand_asm}, {atom, swap_ext_x}, 18}.
{label, 4}.
{swap, {x, 16}, {x, 1}}.
{test_heap, 19, 18}.
{put_tuple2, {x, 0}, {list, [{x, 0}, {x, 1}, {x, 2}, {x, 3}, {x, 4}, {x, 5}, {x, 6}, {x, 7}, {x, 8}, {x, 9}, {x, 10}, {x, 11}, {x, 12}, {x, 13}, {x, 14}, {x, 15}, {x, 16}, {x, 17}]}}.
return.

{function, swap_ext_ext, 18, 6}.
{label, 5}.
{func_info, {atom, test_extended_operand_asm}, {atom, swap_ext_ext}, 18}.
{label, 6}.
{swap, {x, 16}, {x, 17}}.
{test_heap, 19, 18}.
{put_tuple2, {x, 0}, {list, [{x, 0}, {x, 1}, {x, 2}, {x, 3}, {x, 4}, {x, 5}, {x, 6}, {x, 7}, {x, 8}, {x, 9}, {x, 10}, {x, 11}, {x, 12}, {x, 13}, {x, 14}, {x, 15}, {x, 16}, {x, 17}]}}.
return.

{function, swap_ext_ext_reversed, 18, 8}.
{label, 7}.
{func_info, {atom, test_extended_operand_asm}, {atom, swap_ext_ext_reversed}, 18}.
{label, 8}.
{swap, {x, 17}, {x, 16}}.
{test_heap, 19, 18}.
{put_tuple2, {x, 0}, {list, [{x, 0}, {x, 1}, {x, 2}, {x, 3}, {x, 4}, {x, 5}, {x, 6}, {x, 7}, {x, 8}, {x, 9}, {x, 10}, {x, 11}, {x, 12}, {x, 13}, {x, 14}, {x, 15}, {x, 16}, {x, 17}]}}.
return.

{function, swap_same, 18, 10}.
{label, 9}.
{func_info, {atom, test_extended_operand_asm}, {atom, swap_same}, 18}.
{label, 10}.
{swap, {x, 16}, {x, 16}}.
{test_heap, 19, 18}.
{put_tuple2, {x, 0}, {list, [{x, 0}, {x, 1}, {x, 2}, {x, 3}, {x, 4}, {x, 5}, {x, 6}, {x, 7}, {x, 8}, {x, 9}, {x, 10}, {x, 11}, {x, 12}, {x, 13}, {x, 14}, {x, 15}, {x, 16}, {x, 17}]}}.
return.

{function, swap_y_ext, 18, 12}.
{label, 11}.
{func_info, {atom, test_extended_operand_asm}, {atom, swap_y_ext}, 18}.
{label, 12}.
{allocate, 1, 18}.
{move, {x, 2}, {y, 0}}.
{swap, {y, 0}, {x, 17}}.
{test_heap, 20, 18}.
{put_tuple2, {x, 0}, {list, [{x, 0}, {x, 1}, {x, 2}, {x, 3}, {x, 4}, {x, 5}, {x, 6}, {x, 7}, {x, 8}, {x, 9}, {x, 10}, {x, 11}, {x, 12}, {x, 13}, {x, 14}, {x, 15}, {x, 16}, {x, 17}, {y, 0}]}}.
{deallocate, 1}.
return.

{function, swap_ext_y, 18, 14}.
{label, 13}.
{func_info, {atom, test_extended_operand_asm}, {atom, swap_ext_y}, 18}.
{label, 14}.
{allocate, 1, 18}.
{move, {x, 2}, {y, 0}}.
{swap, {x, 17}, {y, 0}}.
{test_heap, 20, 18}.
{put_tuple2, {x, 0}, {list, [{x, 0}, {x, 1}, {x, 2}, {x, 3}, {x, 4}, {x, 5}, {x, 6}, {x, 7}, {x, 8}, {x, 9}, {x, 10}, {x, 11}, {x, 12}, {x, 13}, {x, 14}, {x, 15}, {x, 16}, {x, 17}, {y, 0}]}}.
{deallocate, 1}.
return.

{function, get_tail, 16, 16}.
{label, 15}.
{func_info, {atom, test_extended_operand_asm}, {atom, get_tail}, 16}.
{label, 16}.
{test, bs_start_match3, {f, 17}, 16, [{x, 0}], {x, 0}}.
{move, {x, 0}, {x, 16}}.
{test, bs_skip_bits2, {f, 17}, [{x, 16}, {integer, 8}, 1, {field_flags, [unsigned, big]}]}.
{bs_get_tail, {x, 16}, {x, 0}, 17}.
{test_heap, 17, 16}.
{put_tuple2, {x, 0}, {list, [{x, 0}, {x, 1}, {x, 2}, {x, 3}, {x, 4}, {x, 5}, {x, 6}, {x, 7}, {x, 8}, {x, 9}, {x, 10}, {x, 11}, {x, 12}, {x, 13}, {x, 14}, {x, 15}]}}.
return.
{label, 17}.
{move, {atom, no_match}, {x, 0}}.
return.

{function, get_tail_same, 16, 19}.
{label, 18}.
{func_info, {atom, test_extended_operand_asm}, {atom, get_tail_same}, 16}.
{label, 19}.
{test, bs_start_match3, {f, 20}, 16, [{x, 0}], {x, 0}}.
{move, {x, 0}, {x, 16}}.
{test, bs_skip_bits2, {f, 20}, [{x, 16}, {integer, 8}, 1, {field_flags, [unsigned, big]}]}.
{bs_get_tail, {x, 16}, {x, 16}, 17}.
{move, {x, 16}, {x, 0}}.
{test_heap, 17, 16}.
{put_tuple2, {x, 0}, {list, [{x, 0}, {x, 1}, {x, 2}, {x, 3}, {x, 4}, {x, 5}, {x, 6}, {x, 7}, {x, 8}, {x, 9}, {x, 10}, {x, 11}, {x, 12}, {x, 13}, {x, 14}, {x, 15}]}}.
return.
{label, 20}.
{move, {atom, no_match}, {x, 0}}.
return.
