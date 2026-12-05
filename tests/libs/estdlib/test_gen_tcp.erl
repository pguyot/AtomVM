%
% This file is part of AtomVM.
%
% Copyright 2019-2022 Fred Dushin <fred@dushin.net>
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

-module(test_gen_tcp).

-export([test/0]).

-include("etest.hrl").

test() ->
    ok = test_echo_server(),
    ok = test_echo_server(true),
    ok = test_listen_connect_parameters(),
    ok = test_connect_parameters(),
    ok = test_connect_bad_address(),
    ok = test_tcp_double_close(),
    case erlang:system_info(machine) of
        "ATOM" ->
            ok = test_send_backpressure(),
            ok = test_recv_negative_length();
        "BEAM" ->
            ok
    end,
    ok = test_accept_timeout(),
    ok = test_send_to_a_slow_reader(),
    ok.

% accept/2 must return {error, timeout} when no connection arrives
% within Timeout; a bounded receive keeps the suite from hanging on
% builds where the timeout is ignored and accept blocks forever.
test_accept_timeout() ->
    {ok, ListenSocket} = gen_tcp:listen(0, []),
    Self = self(),
    Start = erlang:monotonic_time(millisecond),
    Pid = spawn(fun() ->
        Self ! {accept_result, gen_tcp:accept(ListenSocket, 200)}
    end),
    Result =
        receive
            {accept_result, R} -> R
        after 5000 ->
            exit(Pid, kill),
            accept_did_not_return
        end,
    Elapsed = erlang:monotonic_time(millisecond) - Start,
    case Result of
        {error, timeout} when Elapsed >= 200 ->
            ok;
        {error, timeout} ->
            gen_tcp:close(ListenSocket),
            throw({accept_timeout_too_early, Elapsed, ?LINE});
        Other ->
            gen_tcp:close(ListenSocket),
            throw({unexpected_accept_result, Other, ?LINE})
    end,
    % the listening socket must still accept connections after a timed
    % out accept (and a cancelled accepter must not swallow this one)
    {ok, {_ListenAddress, Port}} = inet:sockname(ListenSocket),
    spawn(fun() ->
        Self ! {late_accept, gen_tcp:accept(ListenSocket, 5000)}
    end),
    {ok, ClientSocket} = gen_tcp:connect({127, 0, 0, 1}, Port, [{active, false}]),
    ok =
        receive
            {late_accept, {ok, _ServerSide}} -> ok;
            {late_accept, Unexpected} -> throw({unexpected_late_accept, Unexpected, ?LINE})
        after 5000 ->
            throw({late_accept_did_not_return, ?LINE})
        end,
    gen_tcp:close(ClientSocket),
    gen_tcp:close(ListenSocket),
    ok.

test_echo_server() ->
    test_echo_server(false).

test_echo_server(SpawnControllingProcess) ->
    {ok, ListenSocket} = gen_tcp:listen(0, []),
    {ok, {_Address, Port}} = inet:sockname(ListenSocket),

    Self = self(),
    spawn(
        fun() ->
            Self ! ready,
            accept(Self, ListenSocket, SpawnControllingProcess)
        end
    ),
    receive
        ready ->
            ok
    after 5000 -> throw({timeout, test_echo_server, ?LINE})
    end,

    test_send_receive(Port, 10, SpawnControllingProcess),

    %% TODO bug closing listening socket
    % gen_tcp:close(ListenSocket),

    ok.

accept(Pid, ListenSocket, SpawnControllingProcess) ->
    case gen_tcp:accept(ListenSocket) of
        {ok, Socket} ->
            spawn(fun() -> accept(Pid, ListenSocket, SpawnControllingProcess) end),
            case SpawnControllingProcess of
                false ->
                    echo(Pid, Socket);
                true ->
                    NewPid = spawn_link(fun() ->
                        echo(Pid, Socket)
                    end),
                    ok = gen_tcp:controlling_process(Socket, NewPid),
                    Pid ! echo_ready
            end;
        {error, closed} ->
            ok
    end.

echo(Pid, Socket) ->
    receive
        {tcp_closed, _Socket} ->
            Pid ! server_closed,
            ok;
        {tcp, Socket, Packet} ->
            ok = gen_tcp:send(Socket, Packet),
            echo(Pid, Socket);
        SomethingElse ->
            erlang:display({echo, unexpected_message, SomethingElse}),
            Pid ! server_closed
    after 5000 -> throw({timeout, echo, ?LINE})
    end.

test_send_receive(Port, N, SpawnControllingProcess) ->
    {ok, Socket} = gen_tcp:connect({127, 0, 0, 1}, Port, [{active, true}]),
    case SpawnControllingProcess of
        false ->
            loop(Socket, N);
        true ->
            receive
                echo_ready -> ok
            after 5000 -> throw({timeout, test_send_receive_echo_ready, ?LINE})
            end,
            Pid = spawn_link(fun() ->
                receive
                    {Parent, go} ->
                        loop(Socket, N),
                        Parent ! done
                after 5000 -> throw({timeout, test_send_receive, ?LINE})
                end
            end),
            gen_tcp:controlling_process(Socket, Pid),
            Pid ! {self(), go},
            receive
                done -> ok
            after 5000 -> throw({timeout, test_send_receive, ?LINE})
            end
    end,

    gen_tcp:close(Socket),
    receive
        server_closed -> ok
    after 5000 -> throw({timeout, waiting, recv, server_closed})
    end.

loop(_Socket, 0) ->
    ok;
loop(Socket, I) ->
    Packet = list_to_binary(pid_to_list(self()) ++ ":" ++ integer_to_list(I)),
    ok = gen_tcp:send(Socket, Packet),
    receive
        {tcp_closed, _OtherSocket} ->
            ok;
        {tcp, _OtherSocket, _OtherPacket} ->
            loop(Socket, I - 1)
    after 5000 -> throw({timeout, loop, ?LINE})
    end.

test_listen_connect_parameters() ->
    ok = test_listen_connect_parameters(socket, socket),
    ok = test_listen_connect_parameters(inet, inet),
    ok.

test_listen_connect_parameters(InetClientBackend, InetServerBackend) ->
    Results = [
        test_listen_connect_parameters(
            InetClientBackend,
            InetServerBackend,
            ListenMode,
            ConnectMode,
            ListenActive,
            ConnectActive
        )
     || ListenMode <- [binary, list],
        ConnectMode <- [binary, list],
        ListenActive <- [false, true],
        ConnectActive <- [false, true]
    ],
    [] = [Error || Error <- Results, Error =/= ok],
    ok.

test_listen_connect_parameters(
    InetClientBackend, InetServerBackend, ListenMode, ConnectMode, ListenActive, ConnectActive
) ->
    etest:flush_msg_queue(),
    ServerBackendOption = [{inet_backend, InetServerBackend}],
    ClientBackendOption = [{inet_backend, InetClientBackend}],

    io:format(
        "GEN_TCP-TEST> ServerBackendOption=~p ClientBackendOption=~p ListenMode=~p ConnectMode=~p ListenActive=~p ConnectActive=~p~n",
        [
            ServerBackendOption,
            ClientBackendOption,
            ListenMode,
            ConnectMode,
            ListenActive,
            ConnectActive
        ]
    ),

    NumMessages = 10,

    {ok, ListenSocket} = gen_tcp:listen(
        0,
        ServerBackendOption ++ [ListenMode, {active, ListenActive}, {buffer, 32}]
    ),
    {ok, {_Address, Port}} = inet:sockname(ListenSocket),

    Self = self(),
    ServerPid = spawn(fun() ->
        Self ! {self(), ready},
        Result = test_listen_connect_parameters_accept(
            ListenMode, ListenActive, ListenSocket, NumMessages, Self
        ),
        Self ! {self(), Result}
    end),
    receive
        {ServerPid, ready} ->
            ok
    after 10000 ->
        error({timeout, ?MODULE, ?LINE})
    end,

    {ok, Socket} = gen_tcp:connect(
        {127, 0, 0, 1},
        Port,
        ClientBackendOption ++ [ConnectMode, {active, ConnectActive}]
    ),
    ok = test_listen_connect_parameters_client_loop(
        Socket, ConnectMode, ConnectActive, NumMessages
    ),

    %% race condition in active receive; client might
    %% close connection before service has consumed (and delivered)
    %% all messages to active recipient process.  So we need
    %% to wait until the server has actually processed all the
    %% messages it is expected to.
    receive
        server_done ->
            ok
    after 30000 -> throw({timeout, test_listen_connect_parameters, ?LINE})
    end,

    ok = gen_tcp:close(Socket),

    receive
        {ServerPid, Result} ->
            ok = gen_tcp:close(ListenSocket),
            Result
    after 30000 ->
        throw({timeout, waiting, recv, server_closed})
    end.

test_listen_connect_parameters_client_loop(_Socket, _Mode, _Active, 0) ->
    ok;
test_listen_connect_parameters_client_loop(Socket, Mode, Active, I) ->
    Packet = list_to_binary(pid_to_list(self()) ++ ":" ++ integer_to_list(I)),
    ok = gen_tcp:send(Socket, Packet),
    test_listen_connect_parameters_client_loop0(Socket, Mode, Active, I).

test_listen_connect_parameters_client_loop0(Socket, Mode, true = Active, I) ->
    receive
        {tcp_closed, _Socket} ->
            ok;
        {tcp, _Socket, Packet} ->
            if
                Mode =:= binary andalso is_binary(Packet) ->
                    test_listen_connect_parameters_client_loop(Socket, Mode, Active, I - 1);
                Mode =:= list andalso is_list(Packet) ->
                    test_listen_connect_parameters_client_loop(Socket, Mode, Active, I - 1);
                true ->
                    {error,
                        {unexpected_packet_format, client, active_receive, Packet, Mode, Active}}
            end;
        {error, _Reason} = Error ->
            {error, {unexpected_message, client, active_receive, Error}}
    after 10000 ->
        {error, {timeout, client, active_receive, Mode, I}}
    end;
test_listen_connect_parameters_client_loop0(Socket, Mode, false = Active, I) ->
    case gen_tcp:recv(Socket, 0, 10000) of
        {error, closed} ->
            ok;
        {ok, Packet} ->
            if
                Mode =:= binary andalso is_binary(Packet) ->
                    test_listen_connect_parameters_client_loop(Socket, Mode, Active, I - 1);
                Mode =:= list andalso is_list(Packet) ->
                    test_listen_connect_parameters_client_loop(Socket, Mode, Active, I - 1);
                true ->
                    {error, {unexpected_packet_format, client, passive_receive, Packet, Mode}}
            end;
        Other ->
            {error, {unexpected_result, client, passive_receive, Other}}
    end.

test_listen_connect_parameters_accept(
    ListenMode, ListenActive, ListenSocket, NumMessages, WaitingPid
) ->
    {ok, Socket} = gen_tcp:accept(ListenSocket),
    try
        test_listen_connect_parameters_server_loop(
            ListenMode, ListenActive, Socket, NumMessages, WaitingPid
        )
    after
        ok = gen_tcp:close(Socket)
    end.

test_listen_connect_parameters_server_loop(
    _ListenMode, true = _ListenActive, Socket, 0, WaitingPid
) ->
    WaitingPid ! server_done,
    receive
        {tcp_closed, Socket} ->
            ok
    after 10000 ->
        {error, {timeout, server, active_receive, waiting_for_close}}
    end;
test_listen_connect_parameters_server_loop(ListenMode, true = ListenActive, Socket, I, WaitingPid) ->
    receive
        {tcp_closed, _Socket} ->
            {error, {unexpected_close, server, active_receive}};
        {tcp, Socket, Packet} ->
            ok = gen_tcp:send(Socket, Packet),
            if
                ListenMode =:= binary andalso is_binary(Packet) ->
                    test_listen_connect_parameters_server_loop(
                        ListenMode, ListenActive, Socket, I - 1, WaitingPid
                    );
                ListenMode =:= list andalso is_list(Packet) ->
                    test_listen_connect_parameters_server_loop(
                        ListenMode, ListenActive, Socket, I - 1, WaitingPid
                    );
                true ->
                    {error, {unexpected_packet_format, server, active_receive, Packet, ListenMode}}
            end;
        Other ->
            {error, {unexpected_message, server, active_receive, Other}}
    after 10000 ->
        {error, {timeout, server, active_receive, ListenMode}}
    end;
test_listen_connect_parameters_server_loop(
    _ListenMode, false = _ListenActive, Socket, 0, WaitingPid
) ->
    WaitingPid ! server_done,
    case gen_tcp:recv(Socket, 0, 10000) of
        {error, closed} ->
            ok;
        {error, timeout} ->
            {error, {timeout, server, passive_receive, waiting_for_close}}
    end;
test_listen_connect_parameters_server_loop(ListenMode, false = ListenActive, Socket, I, WaitingPid) ->
    case gen_tcp:recv(Socket, 0, 10000) of
        {error, closed} ->
            {error, {unexpected_close, server, passive_receive}};
        {ok, Packet} ->
            ok = gen_tcp:send(Socket, Packet),
            if
                ListenMode =:= binary andalso is_binary(Packet) ->
                    test_listen_connect_parameters_server_loop(
                        ListenMode, ListenActive, Socket, I - 1, WaitingPid
                    );
                ListenMode =:= list andalso is_list(Packet) ->
                    test_listen_connect_parameters_server_loop(
                        ListenMode, ListenActive, Socket, I - 1, WaitingPid
                    );
                true ->
                    {error, {unexpected_packet_format, server, passive_receive, Packet, ListenMode}}
            end;
        Other ->
            {error, {unexpected_result, server, passive_receive, Other}}
    end.

% gen_tcp:send/2 answers for the whole packet or not at all. An accepted
% socket is non-blocking, so its send takes only what fits in the socket
% buffer, and a peer that is not draining fills that buffer up: what is left
% has to go out on a later send, not be dropped or reported as an error. A
% server writing a response larger than the buffer to a browser -- which
% reads at its own pace -- is the shape that caught this.
test_send_to_a_slow_reader() ->
    ok = test_send_to_a_slow_reader([]),
    ok = test_send_to_a_slow_reader([{inet_backend, socket}]),
    ok.

test_send_to_a_slow_reader(Opts) ->
    Chunk = binary:copy(<<"a">>, 8192),
    Chunks = 512,
    Expected = Chunks * byte_size(Chunk),
    {ok, ListenSocket} = gen_tcp:listen(0, Opts ++ [{active, false}, binary]),
    {ok, {_ListenAddress, Port}} = inet:sockname(ListenSocket),
    Self = self(),
    Sender = spawn(fun() ->
        {ok, ServerSocket} = gen_tcp:accept(ListenSocket),
        Self ! {sent, send_chunks(ServerSocket, Chunk, Chunks)},
        gen_tcp:close(ServerSocket)
    end),
    {ok, ClientSocket} = gen_tcp:connect({127, 0, 0, 1}, Port, Opts ++ [{active, false}, binary]),
    % let the sender fill the socket buffer before reading a single byte
    receive
    after 1000 -> ok
    end,
    Received = drain_slowly(ClientSocket, 0),
    SendResult =
        receive
            {sent, R} -> R
        after 10000 ->
            exit(Sender, kill),
            throw({sender_did_not_answer, ?LINE})
        end,
    gen_tcp:close(ClientSocket),
    gen_tcp:close(ListenSocket),
    case {SendResult, Received} of
        {ok, Expected} ->
            ok;
        Other ->
            throw({short_send, Opts, Other, {expected, Expected}, ?LINE})
    end.

send_chunks(_Socket, _Chunk, 0) ->
    ok;
send_chunks(Socket, Chunk, N) ->
    case gen_tcp:send(Socket, Chunk) of
        ok -> send_chunks(Socket, Chunk, N - 1);
        Other -> {error_after, N, Other}
    end.

% reading in small steps keeps the sender against a full buffer for the whole
% transfer rather than just at the start
drain_slowly(Socket, Acc) ->
    case gen_tcp:recv(Socket, 0) of
        {ok, Data} ->
            receive
            after 2 -> ok
            end,
            drain_slowly(Socket, Acc + byte_size(Data));
        {error, closed} ->
            Acc
    end.

% Connecting used to be dialled at www.github.com and www.atomvm.org, which
% made the suite depend on the runner's egress: a lossy one answers ECONNRESET
% and the job goes red for no fault of the VM. A listener of our own on the
% loopback covers the same two client paths -- an address handed over as a
% tuple, and one the resolver has to turn into an address first -- without
% leaving the host.
test_connect_parameters() ->
    Hostname = "localhost",
    IP =
        case inet:getaddr(Hostname, inet) of
            {ok, IPAddress} ->
                IPAddress;
            Error ->
                io:format(
                    "Unable to resolve ~s, ~p; unable to complete connection tests.~n",
                    [Hostname, Error]
                ),
                throw(Error)
        end,
    {ok, ListenSocket} = gen_tcp:listen(0, [{active, false}]),
    {ok, {_ListenAddress, Port}} = inet:sockname(ListenSocket),
    Acceptor = spawn(fun() -> test_connect_parameters_accept_loop(ListenSocket) end),
    OptTests = [
        [{active, true}],
        [{active, false}],
        [{inet_backend, socket}, {active, true}],
        [{inet_backend, socket}, {active, false}]
    ],
    try
        test_connect_parameters(OptTests, IP, Hostname, Port, [])
    after
        exit(Acceptor, kill),
        gen_tcp:close(ListenSocket)
    end.

% Every connection the test opens is closed again right away, so the server
% side has nothing to do but take it and drop it.
test_connect_parameters_accept_loop(ListenSocket) ->
    case gen_tcp:accept(ListenSocket) of
        {ok, Socket} ->
            gen_tcp:close(Socket),
            test_connect_parameters_accept_loop(ListenSocket);
        {error, _Reason} ->
            ok
    end.

test_connect_parameters([], _IP, _Host, _Port, Results) ->
    case lists:flatten(Results) of
        [] ->
            ok;
        ErrorList ->
            ErrorList
    end;
test_connect_parameters([Test | TestOpts], IP, Host, Port, Results) ->
    io:format("GEN_TCP_CONNECT-TEST> IP Address=~p ClientConnectOptions=~p~n", [IP, Test]),
    IpResult =
        case gen_tcp:connect(IP, Port, Test) of
            {ok, Soc0} ->
                ok = gen_tcp:close(Soc0),
                [];
            IpErr ->
                {error, IpErr, {ip_connect, Test}}
        end,
    io:format("GEN_TCP_CONNECT-TEST> Hostname=~p ClientConnectOptions=~p~n", [Host, Test]),
    HostResult =
        case gen_tcp:connect(Host, Port, Test) of
            {ok, Soc1} ->
                ok = gen_tcp:close(Soc1),
                [];
            HostErr ->
                {error, HostErr, {hostname_connect, Test}}
        end,
    test_connect_parameters(TestOpts, IP, Host, Port, [Results, IpResult, HostResult]).

test_connect_bad_address() ->
    InetTest = test_connect_bad_address(inet_backend, []),
    SocketTest = test_connect_bad_address(socket_backend, [{inet_backend, socket}]),
    Result = [InetTest, SocketTest],
    case Result of
        [ok, ok] ->
            ok;
        _ ->
            Result
    end.

test_connect_bad_address(Tag, Opts) ->
    T0 =
        try gen_tcp:connect({532, 0, 0, 1}, 80, Opts) of
            {ok, Port0} ->
                gen_tcp:close(Port0),
                {addr_bad_range_test, Tag, failed, invalid_ipaddr_accepted};
            {error, einval} ->
                case Tag of
                    socket_backend ->
                        ok;
                    _ ->
                        {addr_bad_range_test, Tag, unexpected, {error, einval}}
                end;
            Error0 ->
                {addr_bad_range_test, Tag, unexpected, Error0}
        catch
            _:badarg ->
                case Tag of
                    inet_backend ->
                        ok;
                    _ ->
                        {addr_bad_range_test, Tag, caught, badarg}
                end
        end,
    T1 =
        try gen_tcp:connect({10, 1}, 80, Opts) of
            {ok, Port1} ->
                gen_tcp:close(Port1),
                {addr_bad_tuple_test, Tag, error, invalid_ipaddr_accepted};
            {error, einval} ->
                case Tag of
                    socket_backend ->
                        ok;
                    _ ->
                        {addr_bad_tuple_test, Tag, unexpected, {error, einval}}
                end;
            Error1 ->
                {addr_bad_tuple_test, Tag, unexpected, Error1}
        catch
            _:badarg ->
                case Tag of
                    inet_backend ->
                        ok;
                    _ ->
                        {addr_bad_tuple_test, Tag, caught, badarg}
                end
        end,
    T2 =
        try gen_tcp:connect({127.0, 0, 0, 1.0}, 80, Opts) of
            {ok, Port2} ->
                gen_tcp:close(Port2),
                {addr_float_test, Tag, error, invalid_ipaddr_accepted};
            {error, einval} ->
                case Tag of
                    socket_backend ->
                        ok;
                    _ ->
                        {addr_float_test, Tag, unexpected, {error, einval}}
                end;
            Error2 ->
                {addr_float_test, Tag, unexpected, Error2}
        catch
            _:badarg ->
                case Tag of
                    inet_backend ->
                        ok;
                    _ ->
                        {addr_float_test, Tag, caught, badarg}
                end
        end,
    T3 =
        case gen_tcp:connect("foo.bar.flurtleblurb", 80, Opts) of
            {error, nxdomain} ->
                ok;
            Error3 ->
                {inet_unresolvable_test, Tag, unexpected, Error3}
        end,

    Results = [T0, T1, T2, T3],
    if
        [ok, ok, ok, ok] =:= Results -> ok;
        true -> Results
    end.

test_tcp_double_close() ->
    {ok, Socket} = gen_tcp:listen(10543, [{active, false}]),
    ok = gen_tcp:close(Socket),
    ok = gen_tcp:close(Socket),
    {error, closed} = gen_tcp:recv(Socket, 512, 5000),
    ok.

test_recv_negative_length() ->
    Options = [{inet_backend, inet}, binary, {active, false}],
    {ok, ListenSocket} = gen_tcp:listen(0, Options),
    {ok, {_Address, Port}} = inet:sockname(ListenSocket),
    {ok, Client} = gen_tcp:connect({127, 0, 0, 1}, Port, Options),
    {ok, Server} = gen_tcp:accept(ListenSocket),
    ok = gen_tcp:send(Server, <<"hello">>),
    {error, badarg} = gen_tcp:recv(Client, -1, 5000),
    {ok, <<"hello">>} = gen_tcp:recv(Client, 5, 5000),
    ok = gen_tcp:close(Client),
    ok = gen_tcp:close(Server),
    ok = gen_tcp:close(ListenSocket).

%% gen_tcp:send/2 on a socket whose peer does not read blocks the sender, but
%% not the process serving the socket: another process can still use the
%% socket, and closing it unblocks the sender with {error, closed}.
test_send_backpressure() ->
    etest:flush_msg_queue(),
    Options = [{inet_backend, socket}, {active, false}],
    {ok, ListenSocket} = gen_tcp:listen(0, Options),
    {ok, {_Address, Port}} = inet:sockname(ListenSocket),
    Self = self(),
    Acceptor = spawn_link(fun() ->
        {ok, ServerSocket} = gen_tcp:accept(ListenSocket),
        Self ! {accepted, self()},
        receive
            close_server -> ok = gen_tcp:close(ServerSocket)
        end
    end),
    {ok, Socket} = gen_tcp:connect({127, 0, 0, 1}, Port, Options),
    receive
        {accepted, Acceptor} -> ok
    after 5000 -> throw({timeout, test_send_backpressure, ?LINE})
    end,
    %% Much more than the socket buffers can hold: the sender blocks.
    Data = binary:copy(<<0>>, 64 * 1024 * 1024),
    Sender = spawn(fun() ->
        Self ! {send_result, self(), gen_tcp:send(Socket, Data)}
    end),
    {error, timeout} = gen_tcp:recv(Socket, 0, 500),
    {error, timeout} = gen_tcp:recv(Socket, 0, 500),
    ok = gen_tcp:close(Socket),
    ok =
        receive
            {send_result, Sender, {error, closed}} -> ok;
            {send_result, Sender, Other} -> {unexpected_send_result, Other}
        after 5000 -> throw({timeout, test_send_backpressure, ?LINE})
        end,
    Acceptor ! close_server,
    ok = gen_tcp:close(ListenSocket),
    ok.
