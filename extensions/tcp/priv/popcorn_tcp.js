// popcorn_tcp's extension, which carries the TCP connections that the VM's
// gen_tcp opens with the {tcp_module, popcorn_tcp} option. popcorn_tcp's
// router runs this function with Popcorn.JS.run/3 as it starts, see
// src/popcorn_tcp.erl, which evaluates the file as an expression. The
// connections' events come as the page's `event` events, which the router
// emits, and the extension stops with the tracked value it returns, which the
// router keeps.
//
// The VM has no sockets of its own, so the extension hands each connection to
// the connector that serves its host, which the connect event has: see
// popcorn_tcp:serve/2. A connector reaches a server through a WebSocket, for
// example, or runs one in the page.

/**
 * The VM's end of a TCP connection, which a {@link TcpConnector} gets.
 *
 * Stops delivering once the connection or the VM closes.
 *
 * @typedef {object} TcpPeer
 * @property {(data: Uint8Array) => void} deliver Delivers data to the VM's socket.
 * @property {() => void} close Closes the VM's socket, as when a server closes
 *   a connection.
 */

/**
 * The JavaScript end of a TCP connection, which a {@link TcpConnector} opens.
 *
 * @typedef {object} TcpConnection
 * @property {(data: Uint8Array) => void} send Receives the data that the VM
 *   sends, in order.
 * @property {() => void} close Called when the VM closes the socket, or stops.
 */

/**
 * Opens a TCP connection of the VM. Returns the connection, or throws (rejects)
 * to refuse it: gen_tcp then returns {error, econnrefused}.
 *
 * @callback TcpConnector
 * @param {{ host: string, port: number }} address
 * @param {TcpPeer} peer
 * @returns {TcpConnection | Promise<TcpConnection>}
 */

({ event: eventName }, { trySend }) => {
  // The process that routes the VM's connections, see popcorn_tcp.erl
  const ROUTER = "popcorn_tcp";
  // The VM's connections, until they close. A connection has its connector's
  // end once the connector opened it.
  const connections = new Map();

  function onEvent({ detail: event }) {
    switch (event.type) {
      case "connect":
        connect(event);
        return;
      case "data":
        connections.get(event.connection)?.connection?.send(event.data);
        return;
      case "close": {
        const entry = connections.get(event.connection);
        if (entry === undefined) return;
        connections.delete(event.connection);
        entry.closed = true;
        entry.connection?.close();
        return;
      }
    }
  }

  // When the router exits, or the VM stops: the VM's sockets are gone with it
  function stop() {
    removeEventListener(eventName, onEvent);
    const entries = [...connections.values()];
    connections.clear();
    for (const entry of entries) {
      entry.closed = true;
      try {
        entry.connection?.close();
      } catch (error) {
        console.error("[popcorn_tcp] A connection failed to close:", error);
      }
    }
  }

  /** @param {{ connection: string, host: string, port: number, connector: TcpConnector }} event */
  function connect({ connection: id, host, port, connector }) {
    // Lost once the VM stops
    const toRouter = (event) => void trySend(ROUTER, { ...event, connection: id });
    const entry = { connection: null, closed: false };
    connections.set(id, entry);
    const close = (reason) => {
      if (entry.closed) return;
      entry.closed = true;
      connections.delete(id);
      toRouter({ type: "closed", reason });
    };

    const peer = Object.freeze({
      deliver: (data) => {
        if (!entry.closed) toRouter({ type: "data", data });
      },
      close: () => close("closed"),
    });

    Promise.resolve()
      .then(() => connector({ host, port }, peer))
      .then(
        (connection) => {
          if (entry.closed) {
            connection.close();
            return;
          }
          entry.connection = connection;
          toRouter({ type: "connected" });
        },
        (error) => {
          console.warn(`[popcorn_tcp] The connection to ${host}:${port} was refused:`, error);
          close("econnrefused");
        },
      );
  }

  addEventListener(eventName, onEvent);
  return new TrackedValue(null, stop);
}
