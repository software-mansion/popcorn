defmodule PopcornTcp.MixProject do
  use Mix.Project

  # TCP connections for Popcorn's VM, which has no sockets: gen_tcp's
  # `{tcp_module, popcorn_tcp}` option carries them over Popcorn's JavaScript
  # bridge to the page, where the extension in priv/popcorn_tcp.js opens them.
  # See README.md.
  def project do
    [
      app: :popcorn_tcp,
      version: "0.1.0",
      elixir: "~> 1.19",
      deps: []
    ]
  end
end
