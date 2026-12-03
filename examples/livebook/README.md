# Livebook in Popcorn

Runs [Livebook](https://livebook.dev) in the browser via Popcorn. Play with it at [popbook.swmansion.com](https://popbook.swmansion.com).

What works:

- `Mix.install`
- Kino
- Req and httpc (CORS limitations apply)
- Distribution across browser tabs
- Files (via a virtual file system)

What doesn't work:

- Native code (NIFs)
- Running programs, like `System.cmd`
- Plain TCP/UDP
- Persistence (all the changes are lost on reload)

## Running locally

This demo requires Popcorn from the main branch, so you need the following steps:

- Clone the repo
- Build the runtime:

```sh
pnpm install
pnpm -F ./popcorn/js build
scripts/build-beam.sh --with-crypto release
```

- Build this project:

```sh
cd examples/livebook
mix deps.get
mix cook
```

- Run it with

```sh
elixir serve.exs
```

and open [localhost:4000](http://localhost:4000).
