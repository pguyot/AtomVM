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

%% Instructions that write their result to an extended register (from x16 on) that
%% is not live before them, and that may collect garbage. Extended registers that
%% are not live are freed before a collection, and the destination is one of them
%% until it is written.
%%
%% The functions of arity 3 have 3 live registers, A in x0, B in x1 and C in x2,
%% and return {Result, A, B, C}. Those of arity 18 have 18 live registers, two of
%% which are extended registers, A in x17, B in x1 and C in x16, and return
%% {Result, A, B, C, X15}. Where the type of A has to be tested first, this is done
%% in x0, which has a copy of it. Match contexts are in x1.

{module, test_extended_dest_asm}.

{exports, [
    {abs_3, 3},
    {abs_18, 18},
    {add_3, 3},
    {add_18, 18},
    {typed_add_3, 3},
    {typed_add_18, 18},
    {typed_div_3, 3},
    {typed_div_18, 18},
    {byte_size_3, 3},
    {byte_size_18, 18},
    {binary_part_3, 3},
    {binary_part_18, 18},
    {assoc_3, 3},
    {assoc_18, 18},
    {exact_3, 3},
    {exact_18, 18},
    {start_match3_3, 3},
    {start_match3_18, 18},
    {start_match4_3, 3},
    {start_match4_18, 18},
    {restart_match_3, 3},
    {restart_match_18, 18},
    {get_tail_3, 3},
    {get_tail_18, 18},
    {get_integer_3, 3},
    {get_integer_18, 18},
    {get_float_3, 3},
    {get_float_18, 18},
    {get_binary_3, 3},
    {get_binary_18, 18},
    {get_utf8_3, 3},
    {get_utf8_18, 18},
    {match_integer_3, 3},
    {match_integer_18, 18},
    {match_binary_3, 3},
    {match_binary_18, 18},
    {match_tail_3, 3},
    {match_tail_18, 18},
    {create_bin_3, 3},
    {create_bin_18, 18}
]}.

{attributes, []}.

{labels, 113}.

{function, abs_3, 3, 2}.
{label, 1}.
{func_info, {atom, test_extended_dest_asm}, {atom, abs_3}, 3}.
{label, 2}.
{gc_bif, abs, {f, 0}, 3, [{x, 0}], {x, 16}}.
{move, {x, 16}, {x, 3}}.
{test_heap, 5, 4}.
{put_tuple2, {x, 0}, {list, [{x, 3}, {x, 0}, {x, 1}, {x, 2}]}}.
return.

{function, abs_18, 18, 4}.
{label, 3}.
{func_info, {atom, test_extended_dest_asm}, {atom, abs_18}, 18}.
{label, 4}.
{gc_bif, abs, {f, 0}, 18, [{x, 17}], {x, 20}}.
{move, {x, 20}, {x, 18}}.
{test_heap, 6, 19}.
{put_tuple2, {x, 0}, {list, [{x, 18}, {x, 17}, {x, 1}, {x, 16}, {x, 15}]}}.
return.

{function, add_3, 3, 6}.
{label, 5}.
{func_info, {atom, test_extended_dest_asm}, {atom, add_3}, 3}.
{label, 6}.
{gc_bif, '+', {f, 0}, 3, [{x, 0}, {x, 1}], {x, 16}}.
{move, {x, 16}, {x, 3}}.
{test_heap, 5, 4}.
{put_tuple2, {x, 0}, {list, [{x, 3}, {x, 0}, {x, 1}, {x, 2}]}}.
return.

{function, add_18, 18, 8}.
{label, 7}.
{func_info, {atom, test_extended_dest_asm}, {atom, add_18}, 18}.
{label, 8}.
{gc_bif, '+', {f, 0}, 18, [{x, 17}, {x, 1}], {x, 20}}.
{move, {x, 20}, {x, 18}}.
{test_heap, 6, 19}.
{put_tuple2, {x, 0}, {list, [{x, 18}, {x, 17}, {x, 1}, {x, 16}, {x, 15}]}}.
return.

{function, typed_add_3, 3, 10}.
{label, 9}.
{func_info, {atom, test_extended_dest_asm}, {atom, typed_add_3}, 3}.
{label, 10}.
{test, is_integer, {f, 11}, [{x, 0}]}.
{test, is_integer, {f, 11}, [{x, 1}]}.
{gc_bif, '+', {f, 0}, 3, [{tr, {x, 0}, {t_integer, {-1000, 1000}}}, {tr, {x, 1}, {t_integer, {-1000, 1000}}}], {x, 16}}.
{move, {x, 16}, {x, 3}}.
{test_heap, 5, 4}.
{put_tuple2, {x, 0}, {list, [{x, 3}, {x, 0}, {x, 1}, {x, 2}]}}.
return.
{label, 11}.
{move, {atom, no_match}, {x, 0}}.
return.

{function, typed_add_18, 18, 13}.
{label, 12}.
{func_info, {atom, test_extended_dest_asm}, {atom, typed_add_18}, 18}.
{label, 13}.
{test, is_integer, {f, 14}, [{x, 0}]}.
{test, is_integer, {f, 14}, [{x, 1}]}.
{move, {x, 0}, {x, 17}}.
{gc_bif, '+', {f, 0}, 18, [{tr, {x, 17}, {t_integer, {-1000, 1000}}}, {tr, {x, 1}, {t_integer, {-1000, 1000}}}], {x, 20}}.
{move, {x, 20}, {x, 18}}.
{test_heap, 6, 19}.
{put_tuple2, {x, 0}, {list, [{x, 18}, {x, 17}, {x, 1}, {x, 16}, {x, 15}]}}.
return.
{label, 14}.
{move, {atom, no_match}, {x, 0}}.
return.

{function, typed_div_3, 3, 16}.
{label, 15}.
{func_info, {atom, test_extended_dest_asm}, {atom, typed_div_3}, 3}.
{label, 16}.
{test, is_integer, {f, 17}, [{x, 0}]}.
{test, is_integer, {f, 17}, [{x, 1}]}.
{gc_bif, 'div', {f, 0}, 3, [{tr, {x, 0}, {t_integer, {-1000, 1000}}}, {tr, {x, 1}, {t_integer, {-1000, 1000}}}], {x, 16}}.
{move, {x, 16}, {x, 3}}.
{test_heap, 5, 4}.
{put_tuple2, {x, 0}, {list, [{x, 3}, {x, 0}, {x, 1}, {x, 2}]}}.
return.
{label, 17}.
{move, {atom, no_match}, {x, 0}}.
return.

{function, typed_div_18, 18, 19}.
{label, 18}.
{func_info, {atom, test_extended_dest_asm}, {atom, typed_div_18}, 18}.
{label, 19}.
{test, is_integer, {f, 20}, [{x, 0}]}.
{test, is_integer, {f, 20}, [{x, 1}]}.
{move, {x, 0}, {x, 17}}.
{gc_bif, 'div', {f, 0}, 18, [{tr, {x, 17}, {t_integer, {-1000, 1000}}}, {tr, {x, 1}, {t_integer, {-1000, 1000}}}], {x, 20}}.
{move, {x, 20}, {x, 18}}.
{test_heap, 6, 19}.
{put_tuple2, {x, 0}, {list, [{x, 18}, {x, 17}, {x, 1}, {x, 16}, {x, 15}]}}.
return.
{label, 20}.
{move, {atom, no_match}, {x, 0}}.
return.

{function, byte_size_3, 3, 22}.
{label, 21}.
{func_info, {atom, test_extended_dest_asm}, {atom, byte_size_3}, 3}.
{label, 22}.
{test, is_binary, {f, 23}, [{x, 0}]}.
{gc_bif, byte_size, {f, 0}, 3, [{tr, {x, 0}, {t_bitstring, 8, false}}], {x, 16}}.
{move, {x, 16}, {x, 3}}.
{test_heap, 5, 4}.
{put_tuple2, {x, 0}, {list, [{x, 3}, {x, 0}, {x, 1}, {x, 2}]}}.
return.
{label, 23}.
{move, {atom, no_match}, {x, 0}}.
return.

{function, byte_size_18, 18, 25}.
{label, 24}.
{func_info, {atom, test_extended_dest_asm}, {atom, byte_size_18}, 18}.
{label, 25}.
{test, is_binary, {f, 26}, [{x, 0}]}.
{move, {x, 0}, {x, 17}}.
{gc_bif, byte_size, {f, 0}, 18, [{tr, {x, 17}, {t_bitstring, 8, false}}], {x, 20}}.
{move, {x, 20}, {x, 18}}.
{test_heap, 6, 19}.
{put_tuple2, {x, 0}, {list, [{x, 18}, {x, 17}, {x, 1}, {x, 16}, {x, 15}]}}.
return.
{label, 26}.
{move, {atom, no_match}, {x, 0}}.
return.

{function, binary_part_3, 3, 28}.
{label, 27}.
{func_info, {atom, test_extended_dest_asm}, {atom, binary_part_3}, 3}.
{label, 28}.
{gc_bif, binary_part, {f, 0}, 3, [{x, 0}, {x, 1}, {x, 2}], {x, 16}}.
{move, {x, 16}, {x, 3}}.
{test_heap, 5, 4}.
{put_tuple2, {x, 0}, {list, [{x, 3}, {x, 0}, {x, 1}, {x, 2}]}}.
return.

{function, binary_part_18, 18, 30}.
{label, 29}.
{func_info, {atom, test_extended_dest_asm}, {atom, binary_part_18}, 18}.
{label, 30}.
{gc_bif, binary_part, {f, 0}, 18, [{x, 17}, {x, 1}, {x, 16}], {x, 20}}.
{move, {x, 20}, {x, 18}}.
{test_heap, 6, 19}.
{put_tuple2, {x, 0}, {list, [{x, 18}, {x, 17}, {x, 1}, {x, 16}, {x, 15}]}}.
return.

{function, assoc_3, 3, 32}.
{label, 31}.
{func_info, {atom, test_extended_dest_asm}, {atom, assoc_3}, 3}.
{label, 32}.
{test, is_map, {f, 33}, [{x, 0}]}.
{put_map_assoc, {f, 0}, {x, 0}, {x, 16}, 3, {list, [{atom, a}, {x, 2}, {atom, new}, {x, 1}]}}.
{move, {x, 16}, {x, 3}}.
{test_heap, 5, 4}.
{put_tuple2, {x, 0}, {list, [{x, 3}, {x, 0}, {x, 1}, {x, 2}]}}.
return.
{label, 33}.
{move, {atom, no_match}, {x, 0}}.
return.

{function, assoc_18, 18, 35}.
{label, 34}.
{func_info, {atom, test_extended_dest_asm}, {atom, assoc_18}, 18}.
{label, 35}.
{test, is_map, {f, 36}, [{x, 0}]}.
{move, {x, 0}, {x, 17}}.
{put_map_assoc, {f, 0}, {x, 17}, {x, 20}, 18, {list, [{atom, a}, {x, 16}, {atom, new}, {x, 1}]}}.
{move, {x, 20}, {x, 18}}.
{test_heap, 6, 19}.
{put_tuple2, {x, 0}, {list, [{x, 18}, {x, 17}, {x, 1}, {x, 16}, {x, 15}]}}.
return.
{label, 36}.
{move, {atom, no_match}, {x, 0}}.
return.

{function, exact_3, 3, 38}.
{label, 37}.
{func_info, {atom, test_extended_dest_asm}, {atom, exact_3}, 3}.
{label, 38}.
{test, is_map, {f, 39}, [{x, 0}]}.
{put_map_exact, {f, 0}, {x, 0}, {x, 16}, 3, {list, [{atom, a}, {x, 2}, {atom, b}, {x, 1}]}}.
{move, {x, 16}, {x, 3}}.
{test_heap, 5, 4}.
{put_tuple2, {x, 0}, {list, [{x, 3}, {x, 0}, {x, 1}, {x, 2}]}}.
return.
{label, 39}.
{move, {atom, no_match}, {x, 0}}.
return.

{function, exact_18, 18, 41}.
{label, 40}.
{func_info, {atom, test_extended_dest_asm}, {atom, exact_18}, 18}.
{label, 41}.
{test, is_map, {f, 42}, [{x, 0}]}.
{move, {x, 0}, {x, 17}}.
{put_map_exact, {f, 0}, {x, 17}, {x, 20}, 18, {list, [{atom, a}, {x, 16}, {atom, b}, {x, 1}]}}.
{move, {x, 20}, {x, 18}}.
{test_heap, 6, 19}.
{put_tuple2, {x, 0}, {list, [{x, 18}, {x, 17}, {x, 1}, {x, 16}, {x, 15}]}}.
return.
{label, 42}.
{move, {atom, no_match}, {x, 0}}.
return.

{function, start_match3_3, 3, 44}.
{label, 43}.
{func_info, {atom, test_extended_dest_asm}, {atom, start_match3_3}, 3}.
{label, 44}.
{test, bs_start_match3, {f, 45}, 3, [{x, 0}], {x, 16}}.
{move, {x, 16}, {x, 1}}.
{bs_get_tail, {x, 1}, {x, 16}, 3}.
{move, {atom, ctx}, {x, 1}}.
{move, {x, 16}, {x, 3}}.
{test_heap, 5, 4}.
{put_tuple2, {x, 0}, {list, [{x, 3}, {x, 0}, {x, 1}, {x, 2}]}}.
return.
{label, 45}.
{move, {atom, no_match}, {x, 0}}.
return.

{function, start_match3_18, 18, 47}.
{label, 46}.
{func_info, {atom, test_extended_dest_asm}, {atom, start_match3_18}, 18}.
{label, 47}.
{test, bs_start_match3, {f, 48}, 18, [{x, 17}], {x, 20}}.
{move, {x, 20}, {x, 1}}.
{bs_get_tail, {x, 1}, {x, 20}, 18}.
{move, {atom, ctx}, {x, 1}}.
{move, {x, 20}, {x, 18}}.
{test_heap, 6, 19}.
{put_tuple2, {x, 0}, {list, [{x, 18}, {x, 17}, {x, 1}, {x, 16}, {x, 15}]}}.
return.
{label, 48}.
{move, {atom, no_match}, {x, 0}}.
return.

{function, start_match4_3, 3, 50}.
{label, 49}.
{func_info, {atom, test_extended_dest_asm}, {atom, start_match4_3}, 3}.
{label, 50}.
{bs_start_match4, {f, 51}, 3, {x, 0}, {x, 16}}.
{move, {x, 16}, {x, 1}}.
{bs_get_tail, {x, 1}, {x, 16}, 3}.
{move, {atom, ctx}, {x, 1}}.
{move, {x, 16}, {x, 3}}.
{test_heap, 5, 4}.
{put_tuple2, {x, 0}, {list, [{x, 3}, {x, 0}, {x, 1}, {x, 2}]}}.
return.
{label, 51}.
{move, {atom, no_match}, {x, 0}}.
return.

{function, start_match4_18, 18, 53}.
{label, 52}.
{func_info, {atom, test_extended_dest_asm}, {atom, start_match4_18}, 18}.
{label, 53}.
{bs_start_match4, {f, 54}, 18, {x, 17}, {x, 20}}.
{move, {x, 20}, {x, 1}}.
{bs_get_tail, {x, 1}, {x, 20}, 18}.
{move, {atom, ctx}, {x, 1}}.
{move, {x, 20}, {x, 18}}.
{test_heap, 6, 19}.
{put_tuple2, {x, 0}, {list, [{x, 18}, {x, 17}, {x, 1}, {x, 16}, {x, 15}]}}.
return.
{label, 54}.
{move, {atom, no_match}, {x, 0}}.
return.

{function, restart_match_3, 3, 56}.
{label, 55}.
{func_info, {atom, test_extended_dest_asm}, {atom, restart_match_3}, 3}.
{label, 56}.
{test, bs_start_match3, {f, 57}, 3, [{x, 0}], {x, 1}}.
{test, bs_start_match3, {f, 57}, 3, [{x, 1}], {x, 16}}.
{move, {x, 16}, {x, 1}}.
{bs_get_tail, {x, 1}, {x, 16}, 3}.
{move, {atom, ctx}, {x, 1}}.
{move, {x, 16}, {x, 3}}.
{test_heap, 5, 4}.
{put_tuple2, {x, 0}, {list, [{x, 3}, {x, 0}, {x, 1}, {x, 2}]}}.
return.
{label, 57}.
{move, {atom, no_match}, {x, 0}}.
return.

{function, restart_match_18, 18, 59}.
{label, 58}.
{func_info, {atom, test_extended_dest_asm}, {atom, restart_match_18}, 18}.
{label, 59}.
{test, bs_start_match3, {f, 60}, 18, [{x, 17}], {x, 1}}.
{test, bs_start_match3, {f, 60}, 18, [{x, 1}], {x, 20}}.
{move, {x, 20}, {x, 1}}.
{bs_get_tail, {x, 1}, {x, 20}, 18}.
{move, {atom, ctx}, {x, 1}}.
{move, {x, 20}, {x, 18}}.
{test_heap, 6, 19}.
{put_tuple2, {x, 0}, {list, [{x, 18}, {x, 17}, {x, 1}, {x, 16}, {x, 15}]}}.
return.
{label, 60}.
{move, {atom, no_match}, {x, 0}}.
return.

{function, get_tail_3, 3, 62}.
{label, 61}.
{func_info, {atom, test_extended_dest_asm}, {atom, get_tail_3}, 3}.
{label, 62}.
{test, bs_start_match3, {f, 63}, 3, [{x, 0}], {x, 1}}.
{test, bs_skip_bits2, {f, 63}, [{x, 1}, {integer, 8}, 1, {field_flags, [unsigned, big]}]}.
{bs_get_tail, {x, 1}, {x, 16}, 3}.
{move, {atom, ctx}, {x, 1}}.
{move, {x, 16}, {x, 3}}.
{test_heap, 5, 4}.
{put_tuple2, {x, 0}, {list, [{x, 3}, {x, 0}, {x, 1}, {x, 2}]}}.
return.
{label, 63}.
{move, {atom, no_match}, {x, 0}}.
return.

{function, get_tail_18, 18, 65}.
{label, 64}.
{func_info, {atom, test_extended_dest_asm}, {atom, get_tail_18}, 18}.
{label, 65}.
{test, bs_start_match3, {f, 66}, 18, [{x, 17}], {x, 1}}.
{test, bs_skip_bits2, {f, 66}, [{x, 1}, {integer, 8}, 1, {field_flags, [unsigned, big]}]}.
{bs_get_tail, {x, 1}, {x, 20}, 18}.
{move, {atom, ctx}, {x, 1}}.
{move, {x, 20}, {x, 18}}.
{test_heap, 6, 19}.
{put_tuple2, {x, 0}, {list, [{x, 18}, {x, 17}, {x, 1}, {x, 16}, {x, 15}]}}.
return.
{label, 66}.
{move, {atom, no_match}, {x, 0}}.
return.

{function, get_integer_3, 3, 68}.
{label, 67}.
{func_info, {atom, test_extended_dest_asm}, {atom, get_integer_3}, 3}.
{label, 68}.
{test, bs_start_match3, {f, 69}, 3, [{x, 0}], {x, 1}}.
{test, bs_get_integer2, {f, 69}, 3, [{x, 1}, {integer, 64}, 1, {field_flags, [unsigned, big]}], {x, 16}}.
{move, {atom, ctx}, {x, 1}}.
{move, {x, 16}, {x, 3}}.
{test_heap, 5, 4}.
{put_tuple2, {x, 0}, {list, [{x, 3}, {x, 0}, {x, 1}, {x, 2}]}}.
return.
{label, 69}.
{move, {atom, no_match}, {x, 0}}.
return.

{function, get_integer_18, 18, 71}.
{label, 70}.
{func_info, {atom, test_extended_dest_asm}, {atom, get_integer_18}, 18}.
{label, 71}.
{test, bs_start_match3, {f, 72}, 18, [{x, 17}], {x, 1}}.
{test, bs_get_integer2, {f, 72}, 18, [{x, 1}, {integer, 64}, 1, {field_flags, [unsigned, big]}], {x, 20}}.
{move, {atom, ctx}, {x, 1}}.
{move, {x, 20}, {x, 18}}.
{test_heap, 6, 19}.
{put_tuple2, {x, 0}, {list, [{x, 18}, {x, 17}, {x, 1}, {x, 16}, {x, 15}]}}.
return.
{label, 72}.
{move, {atom, no_match}, {x, 0}}.
return.

{function, get_float_3, 3, 74}.
{label, 73}.
{func_info, {atom, test_extended_dest_asm}, {atom, get_float_3}, 3}.
{label, 74}.
{test, bs_start_match3, {f, 75}, 3, [{x, 0}], {x, 1}}.
{test, bs_get_float2, {f, 75}, 3, [{x, 1}, {integer, 64}, 1, {field_flags, [unsigned, big]}], {x, 16}}.
{move, {atom, ctx}, {x, 1}}.
{move, {x, 16}, {x, 3}}.
{test_heap, 5, 4}.
{put_tuple2, {x, 0}, {list, [{x, 3}, {x, 0}, {x, 1}, {x, 2}]}}.
return.
{label, 75}.
{move, {atom, no_match}, {x, 0}}.
return.

{function, get_float_18, 18, 77}.
{label, 76}.
{func_info, {atom, test_extended_dest_asm}, {atom, get_float_18}, 18}.
{label, 77}.
{test, bs_start_match3, {f, 78}, 18, [{x, 17}], {x, 1}}.
{test, bs_get_float2, {f, 78}, 18, [{x, 1}, {integer, 64}, 1, {field_flags, [unsigned, big]}], {x, 20}}.
{move, {atom, ctx}, {x, 1}}.
{move, {x, 20}, {x, 18}}.
{test_heap, 6, 19}.
{put_tuple2, {x, 0}, {list, [{x, 18}, {x, 17}, {x, 1}, {x, 16}, {x, 15}]}}.
return.
{label, 78}.
{move, {atom, no_match}, {x, 0}}.
return.

{function, get_binary_3, 3, 80}.
{label, 79}.
{func_info, {atom, test_extended_dest_asm}, {atom, get_binary_3}, 3}.
{label, 80}.
{test, bs_start_match3, {f, 81}, 3, [{x, 0}], {x, 1}}.
{test, bs_get_binary2, {f, 81}, 3, [{x, 1}, {integer, 5}, 8, {field_flags, [unsigned, big]}], {x, 16}}.
{move, {atom, ctx}, {x, 1}}.
{move, {x, 16}, {x, 3}}.
{test_heap, 5, 4}.
{put_tuple2, {x, 0}, {list, [{x, 3}, {x, 0}, {x, 1}, {x, 2}]}}.
return.
{label, 81}.
{move, {atom, no_match}, {x, 0}}.
return.

{function, get_binary_18, 18, 83}.
{label, 82}.
{func_info, {atom, test_extended_dest_asm}, {atom, get_binary_18}, 18}.
{label, 83}.
{test, bs_start_match3, {f, 84}, 18, [{x, 17}], {x, 1}}.
{test, bs_get_binary2, {f, 84}, 18, [{x, 1}, {integer, 5}, 8, {field_flags, [unsigned, big]}], {x, 20}}.
{move, {atom, ctx}, {x, 1}}.
{move, {x, 20}, {x, 18}}.
{test_heap, 6, 19}.
{put_tuple2, {x, 0}, {list, [{x, 18}, {x, 17}, {x, 1}, {x, 16}, {x, 15}]}}.
return.
{label, 84}.
{move, {atom, no_match}, {x, 0}}.
return.

{function, get_utf8_3, 3, 86}.
{label, 85}.
{func_info, {atom, test_extended_dest_asm}, {atom, get_utf8_3}, 3}.
{label, 86}.
{test, bs_start_match3, {f, 87}, 3, [{x, 0}], {x, 1}}.
{test, bs_get_utf8, {f, 87}, 3, [{x, 1}, {field_flags, [unsigned, big]}], {x, 16}}.
{move, {atom, ctx}, {x, 1}}.
{move, {x, 16}, {x, 3}}.
{test_heap, 5, 4}.
{put_tuple2, {x, 0}, {list, [{x, 3}, {x, 0}, {x, 1}, {x, 2}]}}.
return.
{label, 87}.
{move, {atom, no_match}, {x, 0}}.
return.

{function, get_utf8_18, 18, 89}.
{label, 88}.
{func_info, {atom, test_extended_dest_asm}, {atom, get_utf8_18}, 18}.
{label, 89}.
{test, bs_start_match3, {f, 90}, 18, [{x, 17}], {x, 1}}.
{test, bs_get_utf8, {f, 90}, 18, [{x, 1}, {field_flags, [unsigned, big]}], {x, 20}}.
{move, {atom, ctx}, {x, 1}}.
{move, {x, 20}, {x, 18}}.
{test_heap, 6, 19}.
{put_tuple2, {x, 0}, {list, [{x, 18}, {x, 17}, {x, 1}, {x, 16}, {x, 15}]}}.
return.
{label, 90}.
{move, {atom, no_match}, {x, 0}}.
return.

{function, match_integer_3, 3, 92}.
{label, 91}.
{func_info, {atom, test_extended_dest_asm}, {atom, match_integer_3}, 3}.
{label, 92}.
{test, bs_start_match3, {f, 93}, 3, [{x, 0}], {x, 1}}.
{bs_match, {f, 93}, {x, 1}, {commands, [{ensure_at_least, 64, 1}, {integer, 3, {literal, []}, 64, 1, {x, 16}}]}}.
{move, {atom, ctx}, {x, 1}}.
{move, {x, 16}, {x, 3}}.
{test_heap, 5, 4}.
{put_tuple2, {x, 0}, {list, [{x, 3}, {x, 0}, {x, 1}, {x, 2}]}}.
return.
{label, 93}.
{move, {atom, no_match}, {x, 0}}.
return.

{function, match_integer_18, 18, 95}.
{label, 94}.
{func_info, {atom, test_extended_dest_asm}, {atom, match_integer_18}, 18}.
{label, 95}.
{test, bs_start_match3, {f, 96}, 18, [{x, 17}], {x, 1}}.
{bs_match, {f, 96}, {x, 1}, {commands, [{ensure_at_least, 64, 1}, {integer, 18, {literal, []}, 64, 1, {x, 20}}]}}.
{move, {atom, ctx}, {x, 1}}.
{move, {x, 20}, {x, 18}}.
{test_heap, 6, 19}.
{put_tuple2, {x, 0}, {list, [{x, 18}, {x, 17}, {x, 1}, {x, 16}, {x, 15}]}}.
return.
{label, 96}.
{move, {atom, no_match}, {x, 0}}.
return.

{function, match_binary_3, 3, 98}.
{label, 97}.
{func_info, {atom, test_extended_dest_asm}, {atom, match_binary_3}, 3}.
{label, 98}.
{test, bs_start_match3, {f, 99}, 3, [{x, 0}], {x, 1}}.
{bs_match, {f, 99}, {x, 1}, {commands, [{ensure_at_least, 40, 1}, {binary, 3, {literal, []}, 40, 1, {x, 16}}]}}.
{move, {atom, ctx}, {x, 1}}.
{move, {x, 16}, {x, 3}}.
{test_heap, 5, 4}.
{put_tuple2, {x, 0}, {list, [{x, 3}, {x, 0}, {x, 1}, {x, 2}]}}.
return.
{label, 99}.
{move, {atom, no_match}, {x, 0}}.
return.

{function, match_binary_18, 18, 101}.
{label, 100}.
{func_info, {atom, test_extended_dest_asm}, {atom, match_binary_18}, 18}.
{label, 101}.
{test, bs_start_match3, {f, 102}, 18, [{x, 17}], {x, 1}}.
{bs_match, {f, 102}, {x, 1}, {commands, [{ensure_at_least, 40, 1}, {binary, 18, {literal, []}, 40, 1, {x, 20}}]}}.
{move, {atom, ctx}, {x, 1}}.
{move, {x, 20}, {x, 18}}.
{test_heap, 6, 19}.
{put_tuple2, {x, 0}, {list, [{x, 18}, {x, 17}, {x, 1}, {x, 16}, {x, 15}]}}.
return.
{label, 102}.
{move, {atom, no_match}, {x, 0}}.
return.

{function, match_tail_3, 3, 104}.
{label, 103}.
{func_info, {atom, test_extended_dest_asm}, {atom, match_tail_3}, 3}.
{label, 104}.
{test, bs_start_match3, {f, 105}, 3, [{x, 0}], {x, 1}}.
{bs_match, {f, 105}, {x, 1}, {commands, [{ensure_at_least, 8, 1}, {skip, 8}, {get_tail, 3, 1, {x, 16}}]}}.
{move, {atom, ctx}, {x, 1}}.
{move, {x, 16}, {x, 3}}.
{test_heap, 5, 4}.
{put_tuple2, {x, 0}, {list, [{x, 3}, {x, 0}, {x, 1}, {x, 2}]}}.
return.
{label, 105}.
{move, {atom, no_match}, {x, 0}}.
return.

{function, match_tail_18, 18, 107}.
{label, 106}.
{func_info, {atom, test_extended_dest_asm}, {atom, match_tail_18}, 18}.
{label, 107}.
{test, bs_start_match3, {f, 108}, 18, [{x, 17}], {x, 1}}.
{bs_match, {f, 108}, {x, 1}, {commands, [{ensure_at_least, 8, 1}, {skip, 8}, {get_tail, 18, 1, {x, 20}}]}}.
{move, {atom, ctx}, {x, 1}}.
{move, {x, 20}, {x, 18}}.
{test_heap, 6, 19}.
{put_tuple2, {x, 0}, {list, [{x, 18}, {x, 17}, {x, 1}, {x, 16}, {x, 15}]}}.
return.
{label, 108}.
{move, {atom, no_match}, {x, 0}}.
return.

{function, create_bin_3, 3, 110}.
{label, 109}.
{func_info, {atom, test_extended_dest_asm}, {atom, create_bin_3}, 3}.
{label, 110}.
{bs_create_bin, {f, 0}, 0, 3, 8, {x, 16}, {list, [{atom, binary}, 1, 8, nil, {x, 0}, {atom, all}, {atom, integer}, 2, 1, nil, {integer, 7}, {integer, 16}]}}.
{move, {x, 16}, {x, 3}}.
{test_heap, 5, 4}.
{put_tuple2, {x, 0}, {list, [{x, 3}, {x, 0}, {x, 1}, {x, 2}]}}.
return.

{function, create_bin_18, 18, 112}.
{label, 111}.
{func_info, {atom, test_extended_dest_asm}, {atom, create_bin_18}, 18}.
{label, 112}.
{bs_create_bin, {f, 0}, 0, 18, 8, {x, 20}, {list, [{atom, binary}, 1, 8, nil, {x, 17}, {atom, all}, {atom, integer}, 2, 1, nil, {integer, 7}, {integer, 16}]}}.
{move, {x, 20}, {x, 18}}.
{test_heap, 6, 19}.
{put_tuple2, {x, 0}, {list, [{x, 18}, {x, 17}, {x, 1}, {x, 16}, {x, 15}]}}.
return.
