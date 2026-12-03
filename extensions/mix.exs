defmodule PopcornExtensions.MixProject do
  use Mix.Project

  # Popcorn's extensions: libraries whose JavaScript side runs in the page, which
  # a project registers to use them. See README.md.
  def project do
    [
      app: :popcorn_extensions,
      version: "0.1.0",
      elixir: "~> 1.19",
      deps: deps()
    ]
  end

  defp deps() do
    [
      {:popcorn, path: "../popcorn/elixir"},
      {:ex_doc, ">= 0.0.0", only: :dev, runtime: false}
    ]
  end
end
