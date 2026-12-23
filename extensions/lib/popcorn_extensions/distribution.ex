defmodule PopcornExtensions.Distribution do
  @moduledoc """
  Erlang distribution between Popcorn's VMs, passed through JS.

  ## Usage

  Register the extension as your application starts:

  ```
  PopcornExtensions.Distribution.register()
  ```

  On the JS side, you need to pass name and cookie and configure the extension.
  The easiest way is to pass the same `extensionSharedState()` as the
  `cluster` option in multiple popcorn instances. The example below connects
  two nodes together:

  ```
  import { extensionSharedState, Popcorn } from "@swmansion/popcorn";

  const cluster = extensionSharedState();
  const node = (name) =>
    Popcorn.init({
      beam: { extraArgs: ["-name", name, "-setcookie", "secret"] },
      extensions: { popcorn_dist: { cluster } },
    });
  const a = await node("a@popcorn");
  const b = await node("b@popcorn");
  ```

  The `cluster` option only works for nodes running on the same page. For connecting
  across pages, you can use a custom transport.

  ## Transports

  A transport is a function, called with each of the VM's distribution events
  and the VM's endpoint. It can be passed instead of `cluster`:

  ```
  const transport = (event, endpoint) => {
    // event arrived through endpoint
  }

  Popcorn.init({ extensions: { popcorn_dist: { transport } } });
  ```

  Events can be passed to endpoints with `endpoint.deliver(event)`. Code that can call
  it and knows the distribution cookie can connect to the VM. Note that the distribution
  cookie shouldn't be used as a security mechanism.

  The events are the following:

  - node events - tell when a node starts or stops,
  - connection events - should be forwarded between nodes via their endpoints.

  ### Node events

  Node events indicate Erlang distribution node change:

  - `{type: "node_started", name}` - new node is ready to send/receive connection events,
  - `{type: "node_stopped", name}` - node's distribution or its VM stopped - all its
    connections should be disconnected

  ### Connection events

  An event of an Erlang distribution connection between two nodes:

  - `{type: "connect", connection, to}` - opens a new connection to the node
    `to`, should be forwarded there
  - `{type: "message", connection, data}` - piece of data for the
    other end of the connection, should be forwarded there
  - `{type: "disconnect", connection}` - removes the connection,
    should be forwarded to the other end of the connection

  A `connect` to a node that isn't there should be refused with a `disconnect`
  back. If events can no longer be forwarded, the connection should be removed
  by sending a `disconnect` event to each end, if possible.
  """

  @spec register() :: :ok
  def register, do: :popcorn_dist.register_extension()
end
