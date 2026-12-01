# popcorn_tcp

TCP connections for Popcorn's VM. The browser has no sockets, so `gen_tcp`
can't open connections there. `popcorn_tcp` is a `gen_tcp` module that carries
them over Popcorn's JavaScript bridge to the page instead. There, its Popcorn
extension hands each connection to a connector, which opens the other end, for
example to a server reached through a WebSocket, or to one that runs in the
page, like [popcorn_pglite](../pglite)'s Postgres.

## Usage

Add the package to your deps:

```elixir
{:popcorn_tcp, path: "../extensions/tcp"}
```

`gen_tcp` uses the module for the connections it opens with the `tcp_module`
option:

```erlang
{ok, Socket} = gen_tcp:connect("pglite", 5432, [binary, {tcp_module, popcorn_tcp}]).
```

The same goes for libraries that take socket options, like Postgrex:

```elixir
Postgrex.start_link(hostname: "pglite", socket_options: [tcp_module: :popcorn_tcp])
```

The page doesn't import anything: popcorn_tcp's router runs its JavaScript,
`priv/popcorn_tcp.js`, with `Popcorn.JS.run/3` as it starts. That listens to
the page's event that the router emits the connections' events as.

A connection goes to the connector that serves its host, and the extension
refuses connections to other hosts, which makes `gen_tcp:connect` return
`{error, econnrefused}`. A connector is a JavaScript function, which
`Popcorn.JS.run/3` returns as a tracked value, and `popcorn_tcp:serve/2` serves
a host with it:

```elixir
{:ok, connector} = Popcorn.JS.run("() => new TrackedValue(connector)")
:ok = :popcorn_tcp.serve("db.example.com", connector)
```

The connector gets each connection's address and the VM's end of it, the
peer. It returns the JavaScript end, or throws (rejects) to refuse the
connection:

- `peer.deliver(bytes)` delivers data to the VM's socket, and `peer.close()`
  closes it, as when a server closes a connection.
- The connection's `send(bytes)` receives the data that the VM sends, in
  order, and its `close()` is called when the VM closes the socket, or when the
  VM stops.

For example, a connector that carries the connections over WebSockets, to a
proxy that opens the TCP connections:

```js
() => new TrackedValue(({ host, port }, peer) =>
  new Promise((resolve, reject) => {
    const socket = new WebSocket(`wss://proxy.example/${host}/${port}`);
    socket.binaryType = "arraybuffer";
    socket.onopen = () =>
      resolve({ send: (bytes) => socket.send(bytes), close: () => socket.close() });
    socket.onerror = reject;
    socket.onmessage = ({ data }) => peer.deliver(new Uint8Array(data));
    socket.onclose = () => peer.close();
  }))
```

## Limits

- Connections only go out: `gen_tcp:listen/2` isn't supported.
- Connectors serve host names as the VM passes them, without resolving them.
- Only `{packet, raw}` is supported. Options that the JavaScript side decides,
  like buffer sizes and `send_timeout`, are ignored.

## Tree-shaking

Only the `tcp_module` option names the module, so Popcorn's tree-shaking
doesn't see that it's used. If you turn tree-shaking on, keep it:

```elixir
config :popcorn, treeshake: [keep: [mod: :popcorn_tcp]]
```

## How it works

Sockets are `{'$inet', popcorn_tcp, Pid}`, which `gen_tcp` and `inet` pass to
the module's functions. A process holds each connection, as a port does for
`gen_tcp`'s own sockets: it buffers the data and delivers it to the
controlling process, in passive or active mode. The connections' events go to
the page with `Popcorn.JS.emit/2`, as events of a name of the router's own, as
the page's VMs share its `window`. They come back to the router, which
dispatches them to the socket processes and keeps the connectors, see
[src/popcorn_tcp.erl](src/popcorn_tcp.erl). The router keeps the extension's
tracked value too, which stops it when the router exits or the VM stops.
