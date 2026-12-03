// popcorn_dist's extension, which carries the VM's Erlang distribution in the
// page. popcorn_dist's router registers this function as the extension
// popcorn_dist with Popcorn.JS.register_extension/4 as it starts, see
// src/popcorn_dist.erl, and sends the extension the distribution's events. The
// page evaluates the file as an expression.
//
// A transport connects the page's nodes: the one in the extension's
// configuration, `Popcorn.init({ extensions: { popcorn_dist: { transport } } })`,
// or the relay of a cluster, an `ExtensionSharedState` from Popcorn's
// `extensionSharedState()` that the page passes to the instances whose nodes
// connect, `{ popcorn_dist: { cluster } }`. Without either, the node connects
// to nothing.

/**
 * Connects the VM's node to other nodes: called with the VM's endpoint, it
 * returns a handler for the VM's events, as Popcorn's `DistTransport` type
 * describes. The handler gets `node_started` and `node_stopped`, and the
 * connections' events, which it delivers to the other ends' endpoints.
 *
 * @typedef {(endpoint: { deliver: (event: object) => void }) => (event: object) => void} Transport
 */

// `router` is the pid of the process that routes the VM's connections, see
// popcorn_dist.erl
({ router }, { trySend, config }) => {
  let node = null;

  /** @type {Transport} */
  const transport = config?.transport ?? clusterRelay(config?.cluster);
  // To this router's pid, so that a router that replaces it doesn't get the
  // events of connections from before. Once the router is gone, its events
  // are too.
  const deliver = (event) => void trySend(router, event);
  const handle = transport(Object.freeze({ deliver }));

  /** @returns {Transport} */
  function clusterRelay(cluster) {
    if (cluster === undefined) return refuse;
    if (typeof cluster?.get !== "function") {
      throw new Error(
        "popcorn_dist's cluster must come from extensionSharedState()",
      );
    }
    return cluster.get("relay", createRelay);
  }

  // A node with no transport refuses its connections at once, rather than when
  // their setup times out
  /** @type {Transport} */
  function refuse(endpoint) {
    return (event) => {
      if (event.type === "connect") {
        endpoint.deliver({ type: "disconnect", connection: event.connection });
      }
    };
  }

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

  return {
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
  };
}
