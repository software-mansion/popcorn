# popcorn_pglite

Postgres in the page for Popcorn's VM: [PGlite](https://pglite.dev), Postgres
compiled to WebAssembly. The VM connects to it with Postgrex, over
[popcorn_tcp](../tcp)'s connections, and so can use Ecto and Oban.

The page loads PGlite from jsDelivr on the first connection (5.1 MB with
brotli). It has one database, in memory, which the page's VMs share.

## Usage

Add the package to your deps. It brings `popcorn_tcp` along. The page doesn't
import anything: as the application starts, it runs its JavaScript in the
page, and serves popcorn_tcp's connections to the host `pglite` with it.

```elixir
{:popcorn_pglite, path: "../extensions/pglite"}
```

The application starts with the entrypoint application that depends on it.
In a package without an entrypoint, start it with
`Application.ensure_all_started(:popcorn_pglite)`.

Connect to the host `pglite`:

```elixir
Postgrex.start_link(
  hostname: "pglite",
  socket_options: [tcp_module: :popcorn_tcp],
  database: "postgres",
  username: "postgres",
  password: "postgres",
  prepare: :unnamed
)
```

An Ecto repo takes the same options, and `pool_size: 1`.

## Limits

PGlite has a single session, which the connections share. A connection has it
from its first message until Postgres is ready for a query out of a
transaction. So:

- A connection that waits for another while in a transaction waits forever, as
  Ecto's migration lock and Postgrex's type server would with a bigger pool:
  repos need `pool_size: 1`, and migrations `migration_lock: false`.
- Named prepared statements are shared too, so connections need
  `prepare: :unnamed`.
- PGlite doesn't send notifications to other connections, so Oban needs its
  `Oban.Notifiers.PG` notifier.

## How it works

`priv/popcorn_pglite.js` returns a connector, for `popcorn_tcp:serve/2`,
which passes Postgres' wire protocol to PGlite. It queues the connections'
messages and runs them one session owner at a time. It answers SSL requests
with "no", ignores cancel requests, and treats Terminate as the connection
leaving, rolling back what it left. Set
`globalThis.PGLITE_DEBUG = true` in the console to log each message's wait and
run times.
