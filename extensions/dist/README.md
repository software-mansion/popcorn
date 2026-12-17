# popcorn_dist

Erlang distribution for Popcorn's VMs. The browser has no sockets, so
`popcorn_dist`, the distribution carrier that Popcorn's VMs select with
`-proto_dist popcorn`, carries the nodes' connections over Popcorn's JavaScript
bridge to the page instead. There, its Popcorn extension connects the page's
nodes.

## Usage

Add the package to your deps:

```elixir
{:popcorn_dist, path: "../extensions/dist"}
```

A bundle that includes it has distribution: kernel starts distribution's
processes, and tree-shaking keeps their modules. A VM becomes a node with a
name and a cookie, as any Erlang node does, or with `Node.start/2` while it
runs.

The page decides which nodes connect. Instances that get the same cluster, an
extension shared state from `@swmansion/popcorn`, in the extension's
configuration connect through a relay that the extension keeps in it:

```js
import { extensionSharedState, Popcorn } from "@swmansion/popcorn";

const cluster = extensionSharedState();
const node = (name) =>
  Popcorn.init({
    extensions: { popcorn_dist: { cluster } },
    beam: { extraArgs: ["-name", name, "-setcookie", "secret"] },
  });
const a = await node("a@popcorn");
const b = await node("b@popcorn");
```

A node with neither a cluster nor a transport connects to nothing.

### Transports

A page connects its nodes in another way, like to nodes in its other tabs,
with a transport, which it passes instead of a cluster:

```js
Popcorn.init({ extensions: { popcorn_dist: { transport } } });
```

A transport is a `DistTransport`, as `@swmansion/popcorn` types it: it's called
with the VM's endpoint and returns a handler for the VM's events.

- The handler gets `node_started` and `node_stopped`, with the node's name, and
  the connections' events: `connect` (`connection`, `from`, `to`), `message`
  (`connection`, `data`) and `disconnect` (`connection`).
- It delivers the connections' events to the other end's endpoint, with
  `endpoint.deliver(event)`. A `connect` goes to the node named `to`, which
  answers with the connection's other events.
- Delivering `disconnect` for a `connect` to a node that isn't there refuses
  it at once, rather than when its setup times out.

## How it works

Kernel starts the carrier as distribution starts. Before the carrier's router
gets any connection, it registers the extension, `priv/popcorn_dist.js`, with
`Popcorn.JS.register_extension/4`, which works while the VM boots too. The
router then sends it the connections' events and the node's name with
`Popcorn.JS.send_extension/2`, and the extension sends the other nodes' events
back to the router's pid. See [src/popcorn_dist.erl](src/popcorn_dist.erl).

The extension stops with the VM, which tells the transport that the node
stopped, so that its peers learn it at once, rather than when its ticks stop.

## Limits

- Nodes only connect through the page: a node outside the browser would need
  a server that relays the connections, which Popcorn doesn't provide.
- All the connected nodes must be trusted: neither Erlang nor Popcorn guards
  against a malicious node.
- A Popcorn instance whose VM had distribution can't restart with `boot()`,
  as its extension stays with the VM: create a new instance instead.
