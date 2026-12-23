defmodule NotebookVM.MixProject do
  use Mix.Project

  # The package of the notebooks' VMs, apart from Livebook's. Livebook's
  # `mix popcorn.dev` cooks it into ../public/notebook_vm.
  def project do
    [
      app: :notebook_vm,
      version: "0.1.0",
      elixir: "~> 1.20",
      deps: deps(),
      aliases: aliases()
    ]
  end

  def application do
    [
      # Mix for Mix.install/2, Leex and Yecc and syntax_tools for the Erlang
      # packages it compiles, like parse_trans's parse transforms, EEx for the
      # Elixir ones that compile templates, like Ecto's Mix tasks, IEx for the
      # ones that call its helpers, like Kino, and ExUnit for Livebook's
      # doctests
      extra_applications: [:logger, :mix, :parsetools, :syntax_tools, :eex, :iex, :ex_unit],
      mod: {NotebookVM.Application, []}
    ]
  end

  defp deps do
    [
      {:popcorn, path: "../../../popcorn/elixir"},
      {:popcorn_extensions, path: "../../../extensions"}
    ]
  end

  defp aliases do
    ["popcorn.cook": [&copy_hex/1, "popcorn.cook"]]
  end

  # The VM's Hex. Hex 2.8 requires hex.pm's registry files to come with their
  # x-hex-freshness header, which jsDelivr's mirror, see NotebookVM.MixInstall,
  # doesn't pass on, so that Mix.install/2 fails.
  @hex_version "2.7.0"

  # Hex is a Mix archive rather than a dependency. Popcorn packages the build's
  # applications, so it's copied among them for Mix.install/2 in the VM, from
  # an archive of its own, apart from the machine's.
  defp copy_hex(_args) do
    archives = Path.join(Mix.Project.build_path(), "hex_archives")
    ebin = Path.join(archives, "hex-#{@hex_version}/hex-#{@hex_version}/ebin")

    unless File.dir?(ebin) do
      # Outside of the project, which Mix would load
      {_, status} =
        System.cmd("mix", ["local.hex", @hex_version, "--force"],
          env: [{"MIX_ARCHIVES", archives}],
          cd: System.tmp_dir!(),
          into: IO.stream()
        )

      if status != 0, do: Mix.raise("Installing Hex #{@hex_version} failed")
    end

    # Without the modules of the Hex that a previous build copied
    app_ebin = Path.join(Mix.Project.build_path(), "lib/hex/ebin")
    File.rm_rf!(app_ebin)
    File.mkdir_p!(Path.dirname(app_ebin))
    File.cp_r!(ebin, app_ebin)
  end
end
