%
% This file is part of AtomVM.
%
% Copyright 2025 Paul Guyot <pguyot@kallisys.net>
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

-module(jit_stream_mmap).

% Stream implementation using mmap, suitable for generic_unix

-export([
    new/1,
    new/2,
    offset/1,
    committed_offset/1,
    append/2,
    replace/3,
    reset/2,
    map/4,
    flush/1
]).

%% Additional nif
-export([
    read/3
]).

-export_type([stream/0]).

-type stream() :: binary().

%%-----------------------------------------------------------------------------
%% @returns An empty binary
%% @param   MaxSize maximum size of the stream
%% @doc     Create a new stream, i.e. return an empty binary
%% @end
%%-----------------------------------------------------------------------------
-spec new(MaxSize :: pos_integer()) -> stream().
new(_MaxSize) ->
    erlang:nif_error(undefined).

%%-----------------------------------------------------------------------------
%% @returns An empty binary
%% @param   MaxSize maximum size of the stream
%% @param   ConstantsSize size of the constants of the module, see jit_constants
%% @doc     Create a new stream, with room for the constants before the code on
%%          the architectures that have them there.
%% @end
%%-----------------------------------------------------------------------------
-spec new(MaxSize :: pos_integer(), ConstantsSize :: non_neg_integer()) -> stream().
new(_MaxSize, _ConstantsSize) ->
    erlang:nif_error(undefined).

%%-----------------------------------------------------------------------------
%% @param Stream    stream to get the offset from
%% @returns The current offset
%% @doc     Get the current offset in the stream
%% @end
%%-----------------------------------------------------------------------------
-spec offset(stream()) -> non_neg_integer().
offset(_Stream) ->
    erlang:nif_error(undefined).

%%-----------------------------------------------------------------------------
%% @param Stream    stream to get the backtrack horizon from
%% @returns 0
%% @doc     Backtrack horizon of the stream (see jit:compile's backtrack loop).
%%          Nothing is committed until the code is executed after flush, and
%%          reset/2 can rewind the write cursor, so the whole module can always
%%          be re-emitted: the horizon is 0. Exporting this opts mmap streams
%%          into optimistic forward fused branches.
%% @end
%%-----------------------------------------------------------------------------
-spec committed_offset(stream()) -> 0.
committed_offset(_Stream) ->
    0.

%%-----------------------------------------------------------------------------
%% @param Stream    stream to append to
%% @param Binary    binary to append to the stream
%% @returns The updated stream
%% @doc     Append a binary to the stream
%% @end
%%-----------------------------------------------------------------------------
-spec append(stream(), binary()) -> stream().
append(_Stream, _Binary) ->
    erlang:nif_error(undefined).

%%-----------------------------------------------------------------------------
%% @param Stream    stream to rewind
%% @param Offset    offset to rewind the write cursor to
%% @returns The updated stream
%% @doc     Rewind the write cursor so the stream can be re-emitted from
%%          Offset (the mmap region is externally stateful, unlike the binary
%%          stream whose checkpoint term is enough). Used by the backtrack
%%          loop through the backend's rewind_stream/2.
%% @end
%%-----------------------------------------------------------------------------
-spec reset(stream(), non_neg_integer()) -> stream().
reset(_Stream, _Offset) ->
    erlang:nif_error(undefined).

%%-----------------------------------------------------------------------------
%% @param Stream        stream to update
%% @param Offset        offset to update from
%% @param Replacement   binary to write at offset
%% @returns The updated stream
%% @doc     Replace bytes at a given offset
%% @end
%%-----------------------------------------------------------------------------
-spec replace(stream(), non_neg_integer(), binary()) -> stream().
replace(_Stream, _Offset, _Replacement) ->
    erlang:nif_error(undefined).

%%-----------------------------------------------------------------------------
%% @param Stream        stream to update
%% @param Offset        offset to update from
%% @param Length        length of the section to update
%% @param MapFunction   function that updates the binary
%% @returns The updated stream
%% @doc     Replace bytes at a given offset calling a map function
%% @end
%%-----------------------------------------------------------------------------
-spec map(stream(), non_neg_integer(), pos_integer(), fun((binary()) -> binary())) -> stream().
map(Stream, Offset, Length, MapFunction) ->
    Binary = ?MODULE:read(Stream, Offset, Length),
    Mapped = MapFunction(Binary),
    ?MODULE:replace(Stream, Offset, Mapped).

%%-----------------------------------------------------------------------------
%% @param Stream        stream to read from
%% @param Offset        offset to read from
%% @param Length        number of bytes to read
%% @returns The binary data read from the stream
%% @doc     Read bytes at a given offset
%%
%% @end
%%-----------------------------------------------------------------------------
-spec read(stream(), non_neg_integer(), pos_integer()) -> binary().
read(_Stream, _Offset, _Length) ->
    erlang:nif_error(undefined).

%%-----------------------------------------------------------------------------
%% @param Stream        stream to flush
%% @returns The stream flushed
%% @doc     Flush the stream. Typically invalidates instruction cache.
%%
%% @end
%%-----------------------------------------------------------------------------
-spec flush(stream()) -> stream().
flush(_Stream) ->
    erlang:nif_error(undefined).
