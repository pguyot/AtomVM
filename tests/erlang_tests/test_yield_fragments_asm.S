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

%% Loops that the compiler does not generate. They read 64-bit integers from the
%% binary in x0.
%%
%% jump_loop/2 and test_heap_loop/2 have jumps and no call. They return
%% {Last, Term}, where Last is the last integer and Term is what x1 had.
%% jump_forever/1 has jumps and no call either, and does not return.
%%
%% unused_argument/5 calls unused_step/5 for each integer, with an argument in x4 that
%% it does not read. Native code does not store this argument, as x4 is written again
%% after the call, but this is only done after the last call. What x4 had first is
%% garbage by then, as unused_argument/5 collects garbage where x4 is not a root. It
%% returns {Count, Term}, where Count is the number of integers and Term is what x1
%% had. What x2 and x3 have does not matter.

{module, test_yield_fragments_asm}.

{exports, [{jump_loop, 2}, {test_heap_loop, 2}, {jump_forever, 1}, {unused_argument, 5}]}.

{attributes, []}.

{labels, 20}.

{function, jump_loop, 2, 2}.
{label, 1}.
{func_info, {atom, test_yield_fragments_asm}, {atom, jump_loop}, 2}.
{label, 2}.
{test, bs_start_match3, {f, 1}, 2, [{x, 0}], {x, 0}}.
{move, {integer, 0}, {x, 2}}.
{label, 3}.
{test, bs_get_integer2, {f, 4}, 3, [{x, 0}, {integer, 64}, 1, {field_flags, [unsigned, big]}], {x, 2}}.
{jump, {f, 3}}.
{label, 4}.
{test_heap, 3, 3}.
{put_tuple2, {x, 0}, {list, [{x, 2}, {x, 1}]}}.
return.

%% The tuple of an iteration is garbage in the next one.
{function, test_heap_loop, 2, 6}.
{label, 5}.
{func_info, {atom, test_yield_fragments_asm}, {atom, test_heap_loop}, 2}.
{label, 6}.
{test, bs_start_match3, {f, 5}, 2, [{x, 0}], {x, 0}}.
{move, {integer, 0}, {x, 3}}.
{label, 7}.
{test, bs_get_integer2, {f, 8}, 2, [{x, 0}, {integer, 64}, 1, {field_flags, [unsigned, big]}], {x, 2}}.
{test_heap, 3, 3}.
{put_tuple2, {x, 3}, {list, [{x, 2}, {x, 1}]}}.
{jump, {f, 7}}.
{label, 8}.
{move, {x, 3}, {x, 0}}.
return.

{function, jump_forever, 1, 10}.
{label, 9}.
{func_info, {atom, test_yield_fragments_asm}, {atom, jump_forever}, 1}.
{label, 10}.
{test, bs_start_match3, {f, 9}, 1, [{x, 0}], {x, 0}}.
{bs_get_position, {x, 0}, {x, 1}, 1}.
{label, 11}.
{bs_set_position, {x, 0}, {x, 1}}.
{test, bs_get_integer2, {f, 9}, 2, [{x, 0}, {integer, 64}, 1, {field_flags, [unsigned, big]}], {x, 2}}.
{jump, {f, 11}}.

{function, unused_argument, 5, 13}.
{label, 12}.
{func_info, {atom, test_yield_fragments_asm}, {atom, unused_argument}, 5}.
{label, 13}.
{test, bs_start_match3, {f, 12}, 2, [{x, 0}], {x, 0}}.
{allocate_heap, 3, 100, 2}.
{move, {x, 0}, {y, 0}}.
{move, {x, 1}, {y, 1}}.
{move, {integer, 0}, {y, 2}}.
{label, 14}.
{move, {atom, unused}, {x, 3}}.
{move, {y, 2}, {x, 2}}.
{move, {y, 1}, {x, 1}}.
{move, {y, 0}, {x, 0}}.
{move, {y, 1}, {x, 4}}.
{call, 5, {f, 18}}.
{test, is_atom, {f, 15}, [{x, 0}]}.
{move, {y, 1}, {x, 4}}.
{move, {atom, unused}, {x, 3}}.
{move, {atom, unused}, {x, 2}}.
{move, {atom, unused}, {x, 1}}.
{test_heap, 3, 5}.
{put_tuple2, {x, 0}, {list, [{y, 2}, {x, 4}]}}.
{deallocate, 3}.
return.
{label, 15}.
{move, {x, 0}, {y, 2}}.
{test, is_atom, {f, 14}, [{x, 0}]}.
{move, {atom, error}, {x, 0}}.
{deallocate, 3}.
return.

%% The next integer in the match context in x0: x2 + 1, or done if there is none.
{function, unused_step, 5, 18}.
{label, 17}.
{func_info, {atom, test_yield_fragments_asm}, {atom, unused_step}, 5}.
{label, 18}.
{'%', {var_info, {x, 0}, [accepts_match_context]}}.
{test, bs_start_match3, {f, 19}, 3, [{x, 0}], {x, 0}}.
{test, bs_get_integer2, {f, 19}, 3, [{x, 0}, {integer, 64}, 1, {field_flags, [unsigned, big]}], {x, 3}}.
{gc_bif, '+', {f, 0}, 3, [{x, 2}, {integer, 1}], {x, 0}}.
return.
{label, 19}.
{move, {atom, done}, {x, 0}}.
return.
