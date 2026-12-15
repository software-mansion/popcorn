defmodule LivebookWasm.MixProject do
  use Mix.Project

  def project do
    [
      app: :livebook_wasm,
      version: "0.1.0",
      elixir: "~> 1.20",
      start_permanent: Mix.env() == :prod,
      deps: deps(),
      aliases: aliases()
    ]
  end

  def application do
    [
      extra_applications: [:logger],
      mod: {LivebookWasm.Application, []}
    ]
  end

  # Livebook is started by LivebookWasm.Application, once its stand-ins run
  defp deps do
    [
      {:popcorn, path: "../../popcorn/elixir"},
      {:popcorn_extensions, path: "../../extensions"},
      {:livebook, "~> 0.19.10", runtime: false},
      # Supports LivebookWasm.Plug's WebSockets from 0.7.1. Livebook's Phoenix
      # 1.8.7 requires ~> 0.5.3.
      {:websock_adapter, "~> 0.7.1", override: true}
    ]
  end

  defp aliases do
    [
      "popcorn.dev": [&copy_livebook_static/1, &cook_notebook_vm/1, "popcorn.dev"],
      # Builds public/ as `mix popcorn.dev` does, for a static host
      cook: [&copy_livebook_static/1, &cook_notebook_vm/1, "popcorn.cook"],
      # The application starts Livebook, which the tests don't need
      test: "test --no-start"
    ]
  end

  # The notebooks' VMs boot a package of their own, which this task doesn't
  # watch: rerun it after changing notebook_vm/
  defp cook_notebook_vm(_args) do
    command = "mix do deps.get + popcorn.cook --out-dir ../public/notebook_vm"

    case Mix.shell().cmd(command, cd: "notebook_vm") do
      0 -> pack_notebook_vm_docs("public/notebook_vm")
      status -> Mix.raise("Cooking notebook_vm/ failed with status #{status}")
    end
  end

  # Elixir's and Erlang's docs, for Livebook's code completion and docs in the
  # notebooks. Popcorn's package leaves them out, so they're in a tar of their
  # own, which the VMs load after boot: see NotebookVM.Docs. They're the host's
  # docs of the modules in the package's Elixir and OTP applications, as chunk
  # files, where Code.fetch_docs/1 looks for docs that `.beam` files don't have.
  # Hosts serve the tar's gzipped copy, which the browser decompresses.
  defp pack_notebook_vm_docs(dir) do
    manifest = Path.join(dir, "otp/manifest.json") |> File.read!() |> JSON.decode!()
    stdlib = Path.join([dir, "otp", manifest["bundles"]["stdlib"]["tar"]])
    {:ok, files} = :erl_tar.table(String.to_charlist(stdlib))

    chunks =
      for path <- files,
          ["lib", app, "ebin", file] <- [Path.split(to_string(path))],
          Path.extname(file) == ".beam",
          module = Path.rootname(file),
          {:docs_v1, _, _, _, _, _, _} = docs <- [Code.fetch_docs(String.to_atom(module))] do
        chunk = :erlang.term_to_binary(docs, [:deterministic])
        {~c"lib/#{app}/doc/chunks/#{module}.chunk", chunk}
      end

    # The same docs make the same files, which browsers have cached
    tar = Path.join(dir, "docs.tar")
    opts = [mtime: 0, atime: 0, ctime: 0, uid: 0, gid: 0]
    :ok = :erl_tar.create(String.to_charlist(tar), chunks, opts)
    File.write!(tar <> ".gz", :zlib.gzip(File.read!(tar)))
  end

  # The browser loads Livebook's static files from the network, not the VM.
  #
  # Livebook's assets go in a directory named by their hash, like
  # public/assets/<hash>/app.js, where its pages find them through
  # priv/cache_manifest.json, see config/config.exs. Hosts like Cloudflare
  # have browsers keep .js and .css files for months, whatever the server
  # says, so another Livebook's page would load the earlier one's scripts.
  # Their scripts and stylesheets refer to each other by relative paths, like
  # ./mermaid.core.js, so they move together.
  defp copy_livebook_static(_args) do
    static = "deps/livebook/priv/static"
    assets = Path.join("assets", dir_hash(Path.join(static, "assets")))
    dirs = [{"assets", assets} | for(dir <- ~w(images favicons iframe), do: {dir, dir})]

    # Without the earlier Livebook's assets
    File.rm_rf!("public/assets")

    for {dir, target} <- dirs do
      target = Path.join("public", target)
      File.mkdir_p!(Path.dirname(target))
      File.cp_r!(Path.join(static, dir), target)
    end

    # Livebook has many of its files only gzipped, for Plug.Static's `gzip`.
    # Static hosts serve files that are there as they are, see
    # docker/popbook.nginx.conf.
    for {dir, target} <- dirs,
        gzipped <- Path.wildcard(Path.join([static, dir, "**/*.gz"])),
        file = Path.rootname(gzipped),
        not File.exists?(file) do
      path = Path.join(["public", target, Path.relative_to(file, Path.join(static, dir))])
      File.write!(path, gzipped |> File.read!() |> :zlib.gunzip())
    end

    # The manifest of `mix phx.digest`, without the digests, which Phoenix
    # needs only for Subresource Integrity
    latest =
      for path <- Path.wildcard(Path.join(["public", assets, "**"])),
          File.regular?(path),
          Path.extname(path) not in ~w(.gz .br),
          file = Path.relative_to(path, Path.join("public", assets)),
          into: %{},
          do: {"assets/#{file}", "#{assets}/#{file}"}

    manifest = %{"version" => 1, "latest" => latest, "digests" => %{}}
    File.write!("priv/cache_manifest.json", JSON.encode!(manifest))
  end

  # The hash of a directory's files, with their paths, for its URL
  defp dir_hash(dir) do
    dir
    |> Path.join("**")
    |> Path.wildcard()
    |> Enum.filter(&File.regular?/1)
    |> Enum.sort()
    |> Enum.reduce(:crypto.hash_init(:sha256), fn path, hash ->
      :crypto.hash_update(hash, [Path.relative_to(path, dir), 0, File.read!(path)])
    end)
    |> :crypto.hash_final()
    |> Base.encode16(case: :lower)
    |> binary_part(0, 16)
  end
end
