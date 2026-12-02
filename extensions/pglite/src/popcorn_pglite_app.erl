%% Postgres in the page: as it starts, the application runs priv/popcorn_pglite.js,
%% which returns a connector to PGlite, and serves the host "pglite" with it.
%% Postgrex then connects with `socket_options: [tcp_module: :popcorn_tcp]`.

-module(popcorn_pglite_app).
-behaviour(application).
-behaviour(supervisor).

-export([start/2, stop/1]).
-export([init/1]).

-define(HOST, <<"pglite">>).

start(_Type, _Args) ->
    Path = filename:join(code:priv_dir(popcorn_pglite), "popcorn_pglite.js"),
    {ok, Code} = file:read_file(Path),
    case 'Elixir.Popcorn.JS':run(Code, #{}) of
        {ok, Connector} ->
            ok = popcorn_tcp:serve(?HOST, Connector),
            supervisor:start_link(?MODULE, []);
        {error, Reason} ->
            {error, {popcorn_pglite, Reason}}
    end.

stop(_State) ->
    ok.

%% The application has no processes: popcorn_tcp's router keeps the connector
init([]) ->
    {ok, {#{}, []}}.
