defmodule PopcornPglite.MixProject do
  use Mix.Project

  # Postgres in the page for Popcorn's VM: PGlite, Postgres compiled to
  # WebAssembly, which priv/popcorn_pglite.js runs in the page. The
  # application serves popcorn_tcp's connections to "pglite" with it as it
  # starts. See README.md.
  def project do
    [
      app: :popcorn_pglite,
      version: "0.1.0",
      elixir: "~> 1.19",
      deps: deps()
    ]
  end

  def application do
    [mod: {:popcorn_pglite_app, []}]
  end

  defp deps do
    [{:popcorn_tcp, path: "../tcp"}]
  end
end
