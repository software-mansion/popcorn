# popcorn_extensions

Popcorn's extensions: libraries for Popcorn's VMs whose JavaScript side runs in
the page, as a Popcorn extension. A project that depends on the package gets
all of them, and registers the ones it uses, usually as its application
starts. An extension that the project doesn't register stays inactive.

Add the package to your deps:

```elixir
{:popcorn_extensions, path: "../extensions"}
```

The page configures a registered extension by its name, with the `extensions`
option of `Popcorn.init`.

Currently the only available extension is distribution, see `PopcornExtensions.Distribution`.
