// popcorn_dist's extension, which carries the VM's Erlang distribution in the
// page. popcorn_dist's router runs this function with Popcorn.JS.run/3 as it
// starts, see src/popcorn_dist.erl, which evaluates the file as an expression.
// It registers as the extension popcorn_dist, which the router sends the
// distribution's events to.
//
// A transport connects the page's nodes: the one in the extension's
// configuration, `Popcorn.init({ extensions: { popcorn_dist: { transport } } })`,
// or a relay that the page's VMs share, which connects nodes in the page.

/**
 * Connects the VM's node to other nodes: called with the VM's endpoint, it
 * returns a handler for the VM's events, as Popcorn's `DistTransport` type
 * describes. The handler gets `node_started` and `node_stopped`, and the
 * connections' events, which it delivers to the other ends' endpoints.
 *
 * @typedef {(endpoint: { deliver: (event: object) => void }) => (event: object) => void} Transport
 */

(_args, { registerExtension }) => {
  // The process that routes the VM's connections, see popcorn_dist.erl
  const ROUTER = "popcorn_dist";
  let node = null;
  let handle = () => {};

  const { send, config } = registerExtension("popcorn_dist", {
    onMessage(event) {
      if (event.type === "node") {
        setNode(event.name);
      } else {
        handle(event);
      }
    },
    // The VM's node is gone with it
    onStop() {
      setNode(null);
    },
  });

  /** @type {Transport} */
  const transport =
    config?.transport ?? (globalThis.popcornDistRelay ??= createRelay());
  handle = transport(Object.freeze({ deliver: (event) => send(ROUTER, event) }));

  function setNode(name) {
    const previous = node;
    if (name === previous) return;
    node = name;
    if (previous !== null) handle({ type: "node_stopped", name: previous });
    if (name !== null) handle({ type: "node_started", name });
  }

  /** @returns {Transport} */
  function createRelay() {
    const nodes = new Map();
    const connections = new Map();

    const otherEnd = (endpoint, connection) => {
      const ends = connections.get(connection);
      if (ends === undefined) return null;
      return ends[0] === endpoint ? ends[1] : ends[0];
    };

    const disconnect = (endpoint, connection) => {
      otherEnd(endpoint, connection)?.deliver({ type: "disconnect", connection });
      connections.delete(connection);
    };

    return (endpoint) => (event) => {
      switch (event.type) {
        case "node_started":
          nodes.set(event.name, endpoint);
          return;
        case "node_stopped":
          if (nodes.get(event.name) === endpoint) nodes.delete(event.name);
          for (const [connection, ends] of connections) {
            if (ends.includes(endpoint)) disconnect(endpoint, connection);
          }
          return;
        case "connect": {
          const peer = nodes.get(event.to);
          if (peer === undefined) {
            // Refuses at once, rather than when the connection setup times out
            const { connection } = event;
            endpoint.deliver({ type: "disconnect", connection });
            return;
          }
          connections.set(event.connection, [endpoint, peer]);
          peer.deliver(event);
          return;
        }
        case "message":
          otherEnd(endpoint, event.connection)?.deliver(event);
          return;
        case "disconnect":
          disconnect(endpoint, event.connection);
          return;
      }
    };
  }
}
