// `router` is the pid of the process that routes the VM's connections, see
// popcorn_dist.erl
({ router }, { trySend, config }) => {
  let node = null;

  const transport = configuredTransport(config ?? {});
  // To this router's pid, so that a router that replaces it doesn't get the
  // events of connections from before. Once the router is gone, its events
  // are too.
  const deliver = (event) => void trySend(router, event);
  const endpoint = Object.freeze({ deliver });
  const handle = (event) => transport(event, endpoint);

  function configuredTransport({ transport, cluster }) {
    if (transport !== undefined && cluster !== undefined) {
      throw new Error(
        "popcorn_dist takes either a transport or a cluster, not both",
      );
    }
    if (transport !== undefined) {
      if (typeof transport !== "function") {
        throw new Error("popcorn_dist's transport must be a function");
      }
      return transport;
    }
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
  function refuse(event, endpoint) {
    if (event.type === "connect") {
      endpoint.deliver({ type: "disconnect", connection: event.connection });
    }
  }

  function setNode(name) {
    const previous = node;
    if (name === previous) return;
    node = name;
    if (previous !== null) handle({ type: "node_stopped", name: previous });
    if (name !== null) handle({ type: "node_started", name });
  }

  function createRelay() {
    const nodes = new Map();
    const connections = new Map();

    const otherEnd = (endpoint, connection) => {
      const ends = connections.get(connection);
      if (ends === undefined) return null;
      return ends[0] === endpoint ? ends[1] : ends[0];
    };

    const disconnect = (endpoint, connection) => {
      otherEnd(endpoint, connection)?.deliver({
        type: "disconnect",
        connection,
      });
      connections.delete(connection);
    };

    return (event, endpoint) => {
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
