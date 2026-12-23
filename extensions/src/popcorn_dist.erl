%% Erlang distribution over Popcorn's JavaScript bridge. Vibecoded.
%% Sends distribution events using `Popcorn.JS.send_extension/2` and expects to
%% receive `{wasm, Event}`. The events are:
%%
%%   #{type => connect, connection, to}          opens a connection to node To
%%   #{type => message, connection, data}        data on the connection
%%   #{type => disconnect, connection}           the connection is closed
%%
%% The router also tells the extension the node's name, as
%% #{type => node, name => Node}, with null once distribution stops.
%%

-module(popcorn_dist).

-export([listen/2, accept/1, accept_connection/5, setup/5, close/1, select/1,
         is_node_name/1, address/0]).
-export([setopts/2, getopts/2]).
-export([register_extension/0]).

%% Internal exports
-export([router_init/0, accept_loop/1, do_accept/6, do_setup/6, controller_init/2,
         reader_init/0]).

-include_lib("kernel/include/net_address.hrl").
-include_lib("kernel/include/dist.hrl").
-include_lib("kernel/include/dist_util.hrl").
-include_lib("kernel/include/logger.hrl").

-define(ROUTER, popcorn_dist).
-define(EXTENSION, popcorn_dist).
-define(FAMILY, popcorn).
-define(PROTOCOL, popcorn).

%% As in gen_tcp_dist: no lingering signal binaries
-define(SPAWN_OPTS, [{message_queue_data, off_heap}, {fullsweep_after, 0}]).

%% ------------------------------------------------------------------
%% The extension
%% ------------------------------------------------------------------

%% Registers the extension, once: registering it again does nothing. Raises
%% Popcorn.JS.Error if the registration fails, such as when the page's
%% transport isn't a function, in the caller rather than in the router.
%% Distribution can start before, as when kernel starts it as the VM boots, and
%% then the router announces the node as the extension registers. The node
%% connects to others only once the extension is registered.
register_extension() ->
    case call(start_router(), register_extension) of
        ok -> ok;
        {error, Error} -> error(Error)
    end.

%% ------------------------------------------------------------------
%% Distribution module API
%% ------------------------------------------------------------------

%% Every node name with a host is ours: JavaScript resolves them
select(Node) -> is_node_name(Node).

is_node_name(Node) when is_atom(Node) ->
    case string:split(atom_to_list(Node), "@") of
        [Name, Host] when Name =/= [], Host =/= [] -> true;
        _ -> false
    end;
is_node_name(_Node) ->
    false.

address() ->
    #net_address{host = "popcorn", protocol = ?PROTOCOL, family = ?FAMILY}.

listen(Name, Host) ->
    Router = start_router(),
    Node = list_to_atom(atom_to_list(Name) ++ "@" ++ Host),
    {ok, {Router, (address())#net_address{address = Node, host = Host}, creation()}}.

%% net_kernel stops, or failed to set the node name while starting, before
%% anything was announced. The router learns that distribution stopped from
%% net_kernel going down, as net_kernel doesn't call this for a node that
%% doesn't listen.
close(_Router) ->
    ok.

%% Incoming connections, which the router announces. The node is announced
%% only now, once it can accept them, and again when net_kernel restarts the
%% acceptor. net_kernel calls this, so self() is net_kernel.
accept(Router) ->
    Acceptor = spawn_opt(?MODULE, accept_loop, [self()], [link, {priority, max}]),
    Router ! {accepting, self(), node(), Acceptor},
    Acceptor.

accept_loop(Kernel) ->
    receive
        {incoming, Ctrl} ->
            Kernel ! {accept, self(), Ctrl, ?FAMILY, ?PROTOCOL},
            receive
                {Kernel, controller, Pid} ->
                    %% The transport may have closed the connection meanwhile,
                    %% taking the controller down: then the handshake fails at
                    %% once, rather than waiting for this
                    try call(Ctrl, {supervisor, Pid})
                    catch exit:{?MODULE, _Reason} -> ok
                    end,
                    Pid ! {self(), controller};
                {Kernel, unsupported_protocol} ->
                    exit(unsupported_protocol)
            end,
            accept_loop(Kernel)
    end.

accept_connection(AcceptPid, Ctrl, MyNode, Allowed, SetupTime) ->
    spawn_opt(?MODULE, do_accept, [self(), AcceptPid, Ctrl, MyNode, Allowed, SetupTime],
              dist_util:net_ticker_spawn_options()).

do_accept(Kernel, AcceptPid, Ctrl, MyNode, Allowed, SetupTime) ->
    receive
        {AcceptPid, controller} ->
            Timer = dist_util:start_timer(SetupTime),
            HSData = (hs_data(Ctrl))#hs_data{kernel_pid = Kernel,
                                             this_node = MyNode,
                                             socket = Ctrl,
                                             timer = Timer,
                                             this_flags = 0,
                                             allowed = Allowed},
            dist_util:handshake_other_started(HSData)
    end.

%% Outgoing connections: JavaScript opens the connection, or closes it if it
%% can't reach the node. The router may not run yet, if the node doesn't
%% listen (`-dist_listen false`), and net_kernel calls this, as it does
%% listen/2, so starting it here doesn't race. Such a node is announced only
%% now, before its first connection, so that JavaScript can close its
%% connections when the VM exits. Announcing it again changes nothing. A
%% dynamic name, undefined@Host, isn't the node's: the first handshake gives
%% the node its name, which the router announces then.
setup(Node, Type, MyNode, LongOrShortNames, SetupTime) ->
    Router = start_router(),
    Router ! {connecting, self(), MyNode},
    spawn_opt(?MODULE, do_setup, [self(), Node, Type, MyNode, LongOrShortNames, SetupTime],
              dist_util:net_ticker_spawn_options()).

do_setup(Kernel, Node, Type, MyNode, _LongOrShortNames, SetupTime) ->
    %% Fails at once, rather than when the setup times out
    case call_router(extension) of
        true ->
            ok;
        false ->
            ?LOG_WARNING("~p can't connect to ~p, as popcorn_dist's extension isn't "
                         "registered: see PopcornExtensions.Distribution.register/0",
                         [MyNode, Node]),
            ?shutdown2(Node, extension_not_registered)
    end,
    Timer = dist_util:start_timer(SetupTime),
    Connection = new_connection(),
    {Ctrl, Reader} = spawn_connection(Connection),
    call(Ctrl, {supervisor, self()}),
    ok = call_router({route, Connection, Ctrl, Reader}),
    to_js(#{type => connect, connection => Connection, to => atom_to_binary(Node)}),
    HSData = (hs_data(Ctrl))#hs_data{kernel_pid = Kernel,
                                     other_node = Node,
                                     this_node = MyNode,
                                     socket = Ctrl,
                                     timer = Timer,
                                     this_flags = 0,
                                     other_version = ?ERL_DIST_VER_HIGH,
                                     request_type = Type},
    dist_util:handshake_we_started(HSData).

setopts(_Router, _Opts) -> ok.

getopts(_Router, _Opts) -> {ok, []}.

%% ------------------------------------------------------------------
%% Router: the endpoint JavaScript sends to, which dispatches the events of
%% each connection to the processes handling it
%% ------------------------------------------------------------------

%% Both net_kernel and the process that registers the extension start it, so
%% one of them may lose the race to register its name
start_router() ->
    case whereis(?ROUTER) of
        undefined ->
            Self = self(),
            {Pid, Ref} = spawn_monitor(fun() ->
                                           true = register(?ROUTER, self()),
                                           Self ! {?ROUTER, started},
                                           router_init()
                                       end),
            receive
                {?ROUTER, started} ->
                    demonitor(Ref, [flush]),
                    Pid;
                {'DOWN', Ref, process, Pid, _Reason} ->
                    start_router()
            end;
        Pid ->
            Pid
    end.

router_init() ->
    process_flag(trap_exit, true),
    router(#{kernel => undefined, acceptor => undefined, connections => #{},
             extension => false}).

router(State) ->
    receive
        %% The router announces the node, so that the announcements keep their
        %% order, and it watches net_kernel, which runs the node
        {accepting, Kernel, Node, Acceptor} ->
            State1 = watch_kernel(Kernel, State),
            announce_node(Node, State1),
            router(State1#{acceptor := Acceptor});

        {connecting, Kernel, Node} ->
            State1 = watch_kernel(Kernel, State),
            announce_node(Node, State1),
            router(State1);

        {named, Node} ->
            case State of
                #{kernel := {_, _}} -> announce_node(Node, State);
                #{} -> ok
            end,
            router(State);

        %% The router registers the extension, as the extension sends to the
        %% router's pid
        {Ref, From, register_extension} ->
            {Result, State1} = install_extension(State),
            From ! {Ref, Result},
            router(State1);

        {Ref, From, extension} ->
            From ! {Ref, maps:get(extension, State)},
            router(State);

        {wasm, Event} ->
            router(incoming(Event, State));

        %% A connection's data goes to its reader
        {Ref, From, {route, Connection, Ctrl, Reader}} ->
            From ! {Ref, ok},
            router(watch(Connection, Ctrl, Reader, State));

        {'DOWN', Ref, process, _Pid, _Reason} ->
            router(down(Ref, State));

        _Other ->
            router(State)
    end.

%% Distribution stopped, as net_kernel stopped
down(Ref, State = #{kernel := {_Kernel, Ref}}) ->
    announce(null, State),
    State#{kernel := undefined, acceptor := undefined};
%% A connection is down, which the other end learns from JavaScript. The
%% reader is linked to the controller, unless the controller died before it
%% could link.
down(Ref, State = #{connections := Connections}) ->
    case [C || C := #{ref := R} <- Connections, R =:= Ref] of
        [Connection] ->
            #{Connection := #{reader := Reader}} = Connections,
            exit(Reader, connection_closed),
            to_js(#{type => disconnect, connection => Connection}),
            State#{connections := maps:remove(Connection, Connections)};
        [] ->
            State
    end.

%% Events from the transport
incoming(#{<<"type">> := <<"connect">>, <<"connection">> := Connection, <<"to">> := To},
         State = #{acceptor := Acceptor, connections := Connections})
  when is_binary(Connection), not is_map_key(Connection, Connections) ->
    case atom_to_binary(node()) of
        To when is_pid(Acceptor) ->
            {Ctrl, Reader} = spawn_connection(Connection),
            Acceptor ! {incoming, Ctrl},
            watch(Connection, Ctrl, Reader, State);
        %% A node that doesn't listen refuses at once, rather than when the
        %% connection setup times out
        To ->
            to_js(#{type => disconnect, connection => Connection}),
            State;
        _ ->
            State
    end;
incoming(#{<<"type">> := <<"message">>, <<"connection">> := Connection, <<"data">> := Data},
         State = #{connections := Connections}) when is_binary(Data) ->
    case Connections of
        #{Connection := #{reader := Reader}} -> Reader ! {?ROUTER, data, Data};
        #{} -> ok
    end,
    State;
incoming(#{<<"type">> := <<"disconnect">>, <<"connection">> := Connection},
         State = #{connections := Connections}) ->
    case Connections of
        #{Connection := #{ctrl := Ctrl, reader := Reader}} ->
            exit(Ctrl, connection_closed),
            exit(Reader, connection_closed),
            unwatch(Connection, State);
        #{} ->
            State
    end;
incoming(_Event, State) ->
    State.

%% A new net_kernel has no acceptor until it registers one. It can only start
%% once the previous one stopped, even if the router hasn't seen that yet.
watch_kernel(Kernel, State = #{kernel := {Kernel, _Ref}}) ->
    State;
watch_kernel(Kernel, State = #{kernel := Previous}) ->
    case Previous of
        {_, PreviousRef} ->
            demonitor(PreviousRef, [flush]),
            announce(null, State);
        undefined ->
            ok
    end,
    State#{kernel := {Kernel, monitor(process, Kernel)}, acceptor := undefined}.

%% The router announces nothing until the extension is registered, as there's
%% nothing to announce to yet, and then it announces the node, if distribution
%% runs. Until then, the node has no connections, as their setups fail.
install_extension(State = #{extension := true}) ->
    {ok, State};
install_extension(State) ->
    Path = filename:join(code:priv_dir(popcorn_extensions), "popcorn_dist.js"),
    {ok, Code} = file:read_file(Path),
    try 'Elixir.Popcorn.JS':register_extension(?EXTENSION, Code, #{router => self()}) of
        ok ->
            State1 = State#{extension := true},
            case State1 of
                #{kernel := {_, _}} -> announce_node(node(), State1);
                #{} -> ok
            end,
            {ok, State1}
    catch
        %% For the caller to raise, rather than the router
        error:#{'__struct__' := 'Elixir.Popcorn.JS.Error'} = Error ->
            {{error, Error}, State}
    end.

%% A dynamic name, undefined@Host, isn't the node's
announce_node(Node, State) ->
    case atom_to_list(Node) of
        "undefined@" ++ _ -> ok;
        _ -> announce(Node, State)
    end.

watch(Connection, Ctrl, Reader, State = #{connections := Connections}) ->
    Entry = #{ctrl => Ctrl, reader => Reader, ref => monitor(process, Ctrl)},
    State#{connections := Connections#{Connection => Entry}}.

unwatch(Connection, State = #{connections := Connections}) ->
    case Connections of
        #{Connection := #{ref := Ref}} ->
            demonitor(Ref, [flush]),
            State#{connections := maps:remove(Connection, Connections)};
        #{} ->
            State
    end.

call_router(Request) ->
    call(whereis(?ROUTER), Request).

%% ------------------------------------------------------------------
%% Connection processes: the controller writes, and the reader reads, so
%% that neither waits for the other, as in gen_tcp_dist. erts lets only the
%% controller fetch outgoing data, and another process handle incoming data.
%% The reader gets all the connection's data, from the start: it serves
%% dist_util's reads during the handshake, then hands the data to the VM.
%% ------------------------------------------------------------------

spawn_connection(Connection) ->
    Reader = spawn_opt(?MODULE, reader_init, [], [{priority, max} | ?SPAWN_OPTS]),
    Ctrl = spawn_opt(?MODULE, controller_init, [Connection, Reader],
                     [{priority, max} | ?SPAWN_OPTS]),
    {Ctrl, Reader}.

controller_init(Connection, Reader) ->
    link(Reader),
    handshake_loop(#{connection => Connection, reader => Reader, supervisor => undefined}).

handshake_loop(State = #{connection := Connection, reader := Reader}) ->
    receive
        %% dist_util's packets during the handshake, which TCP distribution
        %% frames with 2-byte lengths, as with {packet, 2}
        {Ref, From, {send, Packet}} ->
            send_message(Connection, [<<(iolist_size(Packet)):16>>, Packet]),
            From ! {Ref, ok},
            handshake_loop(State);

        {Ref, From, reader} ->
            From ! {Ref, Reader},
            handshake_loop(State);

        {Ref, From, {supervisor, Pid}} ->
            From ! {Ref, link(Pid)},
            handshake_loop(State#{supervisor := Pid});

        {Ref, From, getll} ->
            From ! {Ref, {ok, self()}},
            handshake_loop(State);

        {Ref, From, {address, Node}} ->
            [_Name, Host] = string:split(atom_to_list(Node), "@"),
            From ! {Ref, (address())#net_address{address = Node, host = Host}},
            handshake_loop(State);

        {Ref, From, Nodeup} when Nodeup =:= pre_nodeup; Nodeup =:= post_nodeup ->
            From ! {Ref, ok},
            handshake_loop(State);

        %% The node has its name by now, even a dynamic one
        {Ref, From, {handshake_complete, _Node, DHandle}} ->
            From ! {Ref, ok},
            ?ROUTER ! {named, node()},
            ok = erlang:dist_ctrl_input_handler(DHandle, Reader),
            Reader ! {handshake_complete, DHandle},
            %% As in gen_tcp_dist: no longer at max priority, as it sends all
            %% the data now
            process_flag(priority, normal),
            erlang:dist_ctrl_get_data_notification(DHandle),
            output_loop(DHandle, Connection)
    end.

output_loop(DHandle, Connection) ->
    receive
        dist_data ->
            try send_data(DHandle, Connection)
            catch _:_ -> death_row()
            end,
            output_loop(DHandle, Connection);
        %% The connection supervisor asks for a tick when nothing was sent lately
        tick ->
            send_message(Connection, packet(<<>>)),
            output_loop(DHandle, Connection);
        _Other ->
            output_loop(DHandle, Connection)
    end.

send_data(DHandle, Connection) ->
    case erlang:dist_ctrl_get_data(DHandle) of
        none ->
            erlang:dist_ctrl_get_data_notification(DHandle);
        Data ->
            send_message(Connection, packet(Data)),
            send_data(DHandle, Connection)
    end.

reader_init() ->
    handshake_reader(#{buffer => <<>>, waiting => undefined}).

%% dist_util asks for one packet at a time during the handshake
handshake_reader(State = #{buffer := Buffer}) ->
    receive
        {?ROUTER, data, Data} ->
            handshake_reader(deliver(State#{buffer := <<Buffer/binary, Data/binary>>}));

        {Ref, From, {recv, _Length, Timeout}} ->
            Timer = case Timeout of
                        infinity -> undefined;
                        _ -> erlang:send_after(Timeout, self(), {recv_timeout, Ref})
                    end,
            handshake_reader(deliver(State#{waiting := {Ref, From, Timer}}));

        {recv_timeout, Ref} ->
            case State of
                #{waiting := {Ref, From, _Timer}} ->
                    From ! {Ref, {error, timeout}},
                    handshake_reader(State#{waiting := undefined});
                #{} ->
                    handshake_reader(State)
            end;

        %% From now on the data goes to the VM: what the reader has first,
        %% then what arrives
        {handshake_complete, DHandle} ->
            process_flag(priority, normal),
            input_loop(DHandle, put_packets(DHandle, Buffer))
    end.

%% Only the packets dist_util asks for, with 2-byte lengths, as the ones after
%% the handshake have 4-byte lengths
deliver(State = #{waiting := {Ref, From, Timer},
                  buffer := <<Size:16, Packet:Size/binary, Rest/binary>>}) ->
    cancel_timer(Timer),
    From ! {Ref, {ok, binary_to_list(Packet)}},
    State#{waiting := undefined, buffer := Rest};
deliver(State) ->
    State.

cancel_timer(undefined) -> ok;
cancel_timer(Timer) -> erlang:cancel_timer(Timer).

input_loop(DHandle, Buffer) ->
    receive
        {?ROUTER, data, Data} ->
            input_loop(DHandle, put_packets(DHandle, <<Buffer/binary, Data/binary>>));
        _Other ->
            input_loop(DHandle, Buffer)
    end.

%% The whole packets, which TCP distribution frames with 4-byte lengths after
%% the handshake, as with {packet, 4}. Empty ones are ticks.
put_packets(DHandle, <<Size:32, Packet:Size/binary, Rest/binary>>) ->
    put_data(DHandle, Packet),
    put_packets(DHandle, Rest);
put_packets(_DHandle, Rest) ->
    Rest.

put_data(DHandle, Packet) ->
    try erlang:dist_ctrl_put_data(DHandle, Packet)
    catch _:_ -> death_row()
    end.

%% As in gen_tcp_dist: wait to be taken down with the connection supervisor
death_row() ->
    receive after 5000 -> exit(connection_closed) end.

%% ------------------------------------------------------------------
%% Helpers
%% ------------------------------------------------------------------

%% Reads go to the reader. Asking the controller for it also fails the
%% handshake at once, if the controller is gone.
hs_data(Ctrl) ->
    Reader = call(Ctrl, reader),
    #hs_data{f_send = fun(C, Packet) -> call(C, {send, Packet}) end,
             f_recv = fun(_C, Length, Timeout) -> call(Reader, {recv, Length, Timeout}) end,
             f_setopts_pre_nodeup = fun(C) -> call(C, pre_nodeup) end,
             f_setopts_post_nodeup = fun(C) -> call(C, post_nodeup) end,
             f_getll = fun(C) -> call(C, getll) end,
             f_handshake_complete = fun(C, Node, DHandle) ->
                                            call(C, {handshake_complete, Node, DHandle})
                                    end,
             f_address = fun(C, Node) -> call(C, {address, Node}) end,
             mf_tick = fun(C) -> C ! tick end,
             mf_setopts = fun(_C, _Opts) -> ok end,
             mf_getopts = fun(_C, _Opts) -> {ok, []} end}.

call(Pid, Request) ->
    Ref = monitor(process, Pid),
    Pid ! {Ref, self(), Request},
    receive
        {Ref, Result} ->
            demonitor(Ref, [flush]),
            Result;
        {'DOWN', Ref, process, Pid, Reason} ->
            exit({popcorn_dist, Reason})
    end.

send_message(Connection, Data) ->
    to_js(#{type => message, connection => Connection,
            data => wasm:bytes(iolist_to_binary(Data))}).

%% A packet after the handshake, framed as TCP distribution does
packet(Data) ->
    [<<(iolist_size(Data)):32>>, Data].

to_js(Event) ->
    'Elixir.Popcorn.JS':send_extension(?EXTENSION, Event).

%% This instance's node name, or null when distribution stops
announce(Node, #{extension := true}) ->
    to_js(#{type => node, name => Node});
announce(_Node, #{extension := false}) ->
    ok.

%% Random rather than sequential, so that a rebooted node doesn't reuse the
%% connections its peers still have
new_connection() ->
    binary:encode_hex(rand:bytes(16), lowercase).

%% As net_kernel's: not 0 to 3
creation() ->
    rand:uniform((1 bsl 32) - 5) + 3.
