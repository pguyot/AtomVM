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

-module(test_leader_killed).

-export([start/0]).

%% The first process is killed by another one. It has to look, for test.c, as if
%% it had called exit/1 with the same reason: see test_leader_exit.
start() ->
    Leader = self(),
    Killer = spawn_opt(
        fun() ->
            receive
                {go, Leader} -> ok
            end,
            % What the leader sent is the last thing that it had in x0, and it
            % does not need it any longer. This frees it.
            erlang:garbage_collect(Leader),
            exit(Leader, {42, [killed, by, a, child]})
        end,
        []
    ),
    Killer ! {go, Leader},
    receive
        never -> 0
    end.
