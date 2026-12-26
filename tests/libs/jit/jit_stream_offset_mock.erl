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

-module(jit_stream_offset_mock).

% A binary stream that starts at an offset: what is generated far from the start of
% the code can be tested without the bytes before it. It only has what is needed to
% append code.
%
% Beside the memory, the number of bits of a binary of 100 MB is not a small integer
% on a 32-bit AtomVM, which then cannot build it as <<0:Size>>.

-export([
    new/1,
    offset/1,
    append/2
]).

%% The argument is the offset of the first byte, and not a maximum size.
new(Offset) ->
    {Offset, <<>>}.

offset({Start, Bin}) ->
    Start + byte_size(Bin).

append({Start, Bin}, Binary) ->
    {Start, <<Bin/binary, Binary/binary>>}.
