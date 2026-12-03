defmodule PopcornDist.MixProject do
  use Mix.Project

  # Erlang distribution for Popcorn's VM: the popcorn_dist carrier, which
  # `-proto_dist popcorn` selects, carries it over Popcorn's JavaScript bridge
  # to the page, where the extension in priv/popcorn_dist.js connects the
  # page's nodes. See README.md.
  def project do
    [
      app: :popcorn_dist,
      version: "0.1.0",
      elixir: "~> 1.19",
      deps: []
    ]
  end
end
