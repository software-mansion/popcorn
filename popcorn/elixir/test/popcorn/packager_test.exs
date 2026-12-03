defmodule Popcorn.PackagerTest do
  use ExUnit.Case, async: true

  import ExUnit.CaptureIO

  alias Popcorn.Packager

  @moduletag :tmp_dir

  @export_script Path.expand("../../../../scripts/export-otp-apps.escript", __DIR__)

  # The host's OTP applications stand in for the ones Popcorn ships, so the
  # fake runtime's OTP is the host's. They're compiled once, for all tests.
  setup_all do
    dir = Path.expand(Path.join("tmp", inspect(__MODULE__)))
    otp_apps_dir = Path.join(dir, "otp-apps")
    otp_apps_cache = Path.join(dir, "otp-apps-cache")

    {output, status} =
      System.cmd("escript", [@export_script, to_string(:code.root_dir()), otp_apps_dir],
        stderr_to_stdout: true
      )

    assert status == 0, output

    assert {:ok, otp_apps} = Popcorn.Packager.OtpApps.compile(otp_apps_dir, otp_apps_cache)

    %{otp_apps_dir: otp_apps_dir, otp_apps_cache: otp_apps_cache, otp_apps_build: otp_apps.dir}
  end

  setup %{tmp_dir: tmp_dir} = context do
    static_dir = Path.join(tmp_dir, "static")
    build_path = Path.join(tmp_dir, "build/lib")
    app_dir = Path.join(build_path, "popcorn")
    out_dir = Path.join(app_dir, "priv/static/popcorn")
    File.mkdir_p!(app_dir)

    File.cp_r!(
      Path.join(Mix.Project.build_path(), "lib/popcorn/ebin"),
      Path.join(app_dir, "ebin")
    )

    # The packager rewrites some .app files, which must stay readable
    popcorn_app = Path.join(app_dir, "ebin/popcorn.app")
    {:ok, [{:application, :popcorn, props}]} = :file.consult(popcorn_app)
    write_app(popcorn_app, :popcorn, Keyword.put(props, :description, ~c"Popcorn, café"))

    File.mkdir_p!(Path.join(app_dir, "priv/nested"))
    File.write!(Path.join(app_dir, "priv/nested/fixture.txt"), "from priv")

    File.mkdir_p!(static_dir)
    for file <- ["index.mjs", "worker.mjs"], do: File.write!(Path.join(static_dir, file), file)

    for {variant, crypto} <- [core: false, crypto: true] do
      runtime_dir = Path.join(static_dir, "runtimes/#{variant}")
      File.mkdir_p!(runtime_dir)
      File.write!(Path.join(runtime_dir, "beam.wasm"), "beam.wasm")
      File.write!(Path.join(runtime_dir, "beam.emu.mjs"), "beam.emu.mjs // #{variant}")

      manifest = %{
        vm: %{
          version: host_otp_version(),
          capabilities: %{crypto: crypto}
        }
      }

      File.write!(Path.join(runtime_dir, "manifest.json"), JSON.encode!(manifest))
    end

    for app <- [:user_app, :extra_app] do
      ebin = Path.join([build_path, to_string(app), "ebin"])
      File.mkdir_p!(ebin)

      props = [
        description: ~c"#{app}, café",
        vsn: ~c"1.0",
        modules: [],
        registered: [],
        applications: [:kernel, :stdlib, :elixir, :popcorn]
      ]

      write_app(Path.join(ebin, "#{app}.app"), app, props)
      File.mkdir_p!(Path.join([build_path, to_string(app), "priv"]))
      File.write!(Path.join([build_path, to_string(app), "priv/data.txt"]), "#{app}'s")
    end

    options = [
      build_path: build_path,
      out_dir: out_dir,
      app: :user_app,
      static_dir: static_dir,
      otp_apps_dir: context.otp_apps_dir,
      otp_apps_cache: context.otp_apps_cache
    ]

    {:ok, options: options, build_path: build_path, out_dir: out_dir}
  end

  describe "build/1" do
    test "missing runtime resource", %{options: options, out_dir: out_dir} do
      source = Path.join(options[:static_dir], "runtimes/core/beam.emu.mjs")
      File.rm!(source)

      assert Packager.build(options) ==
               {:error, %{code: "missing_runtime_resource", path: source, reason: "enoent"}}

      refute File.exists?(out_dir)
    end

    test "complete output", %{options: options, build_path: build_path, out_dir: out_dir} do
      app_dir = Path.join(build_path, "popcorn")
      File.mkdir_p!(Path.join(app_dir, "priv/static"))
      File.write!(Path.join(app_dir, "priv/static/index.mjs"), "Popcorn's JS")
      File.mkdir_p!(Path.join(app_dir, "priv/otp-apps"))
      File.write!(Path.join(app_dir, "priv/otp-apps/OTP_VERSION"), "Popcorn's OTP sources")
      File.write!(Path.join(app_dir, "priv/nested/native.so"), "native")
      File.mkdir_p!(Path.join(app_dir, "priv/lib/arch"))
      File.write!(Path.join(app_dir, "priv/lib/nif.so"), "native")
      File.write!(Path.join(app_dir, "priv/lib/arch/driver.dylib"), "native")
      File.mkdir_p!(Path.join(app_dir, "priv/plts"))
      File.write!(Path.join(app_dir, "priv/plts/dialyzer.plt"), "PLT")
      File.write!(Path.join(app_dir, "priv/nested/notes.tmp"), "excluded")
      File.mkdir_p!(Path.join(app_dir, "priv/docs"))
      File.write!(Path.join(app_dir, "priv/docs/guide.md"), "excluded")

      options =
        Keyword.merge(options,
          extra_apps: [:extra_app],
          exclude_priv: [{:popcorn, "docs"}, "nested/*.tmp"]
        )

      assert {:ok, report} = Packager.build(options)
      assert "core" = report.runtimeVariant
      assert %{popcorn: _app} = report.apps

      # The VM's files have their hashes in their names and are referenced from
      # otp/manifest.json alongside the bundles.
      wasm_hash = :crypto.hash(:sha256, "beam.wasm") |> Base.encode16(case: :lower)
      wasm = "otp/vm/beam.#{wasm_hash}.wasm"

      script_contents = "beam.emu.mjs // core"
      script_hash = :crypto.hash(:sha256, script_contents) |> Base.encode16(case: :lower)
      vm_script = "otp/vm/beam.emu.#{script_hash}.mjs"

      for file <- ["index.mjs", "worker.mjs", vm_script, wasm],
          variant <- ["", ".gz", ".br"] do
        assert File.regular?(Path.join(out_dir, file <> variant))
      end

      refute File.exists?(Path.join(out_dir, "beam.emu.mjs"))
      refute File.exists?(Path.join(out_dir, "beam.wasm"))
      refute File.exists?(Path.join(out_dir, "otp/vm/beam.emu.mjs"))
      refute File.exists?(Path.join(out_dir, "otp/vm/beam.wasm"))

      assert File.read!(Path.join(out_dir, "worker.mjs")) == "worker.mjs"
      assert File.read!(Path.join(out_dir, vm_script)) == script_contents

      runtime_dir = Path.join(options[:static_dir], "runtimes/core")

      assert File.read!(Path.join(runtime_dir, "beam.emu.mjs")) == script_contents
      assert File.read!(Path.join(runtime_dir, "beam.wasm")) == "beam.wasm"

      assert out_dir |> Path.join(vm_script <> ".gz") |> File.read!() |> :zlib.gunzip() ==
               script_contents

      assert "beam.wasm" = out_dir |> Path.join(wasm <> ".gz") |> File.read!() |> :zlib.gunzip()

      manifest = read_manifest(out_dir)
      assert manifest["vm"]["sha256"] == wasm_hash
      assert manifest["vm"]["wasm"] == "vm/beam.#{wasm_hash}.wasm"
      assert manifest["vm"]["script"] == "vm/beam.emu.#{script_hash}.mjs"

      assert Map.keys(manifest["bundles"]) |> Enum.sort() == ["app", "deps", "stdlib"]
      assert manifest["apps"]["user_app"]["bundle"] == "app"
      assert manifest["apps"]["extra_app"]["bundle"] == "deps"
      assert manifest["apps"]["popcorn"]["bundle"] == "deps"
      assert manifest["apps"]["elixir"]["bundle"] == "stdlib"
      assert manifest["apps"]["kernel"]["bundle"] == "stdlib"
      # Popcorn needs sasl only to make the boot script
      refute Map.has_key?(manifest["apps"], "sasl")
      refute File.exists?(Path.join(out_dir, "otp/bin"))

      # The app archive has the boot script, which loads the applications from
      # their specs and turns off distribution, so that booting doesn't need the
      # Erlang parser
      user_archive = read_archive(bundle_path(out_dir, "app"))
      boot = Map.fetch!(user_archive, "bin/vm.boot")
      {:script, _id, commands} = :erlang.binary_to_term(boot)

      assert {:apply, {:application, :load, [{:application, :popcorn, popcorn_spec}]}} =
               Enum.find(
                 commands,
                 &match?({:apply, {:application, :load, [{_, :popcorn, _}]}}, &1)
               )

      # From the staged .app file, not the build's
      assert Popcorn.JS in popcorn_spec[:modules]
      refute Enum.any?(popcorn_spec[:modules], &build_tool?/1)

      # Without the host's idea of the runtime's preloaded modules
      refute Enum.any?(commands, &match?({:preLoaded, _modules}, &1))

      # Popcorn.Boot starts the entrypoint, and the archives have no versions
      assert [:kernel, :stdlib] =
               for({:apply, {:application, :start_boot, [app, _type]}} <- commands, do: app)

      for {:path, dirs} <- commands, dir <- dirs do
        assert [_root, "lib", app, "ebin"] = dir |> to_string() |> Path.split()
        refute app =~ "-"
      end

      assert [{:application, :kernel, kernel_spec}] =
               for(
                 {:kernelProcess, :application_controller, {_m, _f, args}} <- commands,
                 do: args
               )
               |> List.flatten()

      assert kernel_spec[:env][:start_distribution] == false
      assert length(report.tarPaths) == 3

      for {group, bundle} <- manifest["bundles"] do
        assert %{"tar" => tar, "sha256" => expected_hash} = bundle
        path = Path.join(out_dir, "otp/" <> tar)
        contents = File.read!(path)
        hash = :crypto.hash(:sha256, contents) |> Base.encode16(case: :lower)
        assert expected_hash == hash
        assert tar == "lib/#{group}.#{hash}.tar"
        assert :zlib.gunzip(File.read!(path <> ".gz")) == contents
        assert {:ok, ^contents} = :brotli.decode(File.read!(path <> ".br"))
      end

      assert Map.has_key?(user_archive, "lib/user_app/priv/data.txt")
      refute Map.has_key?(user_archive, "lib/extra_app/priv/data.txt")

      archive = read_archive(bundle_path(out_dir, "deps"))
      assert Map.has_key?(archive, "lib/extra_app/priv/data.txt")
      assert Map.has_key?(archive, "lib/popcorn/ebin/Elixir.Popcorn.JS.beam")
      assert "from priv" = Map.fetch!(archive, "lib/popcorn/priv/nested/fixture.txt")
      refute Enum.any?(Map.keys(archive), &String.starts_with?(&1, "lib/popcorn/priv/static"))
      refute Enum.any?(Map.keys(archive), &String.starts_with?(&1, "lib/popcorn/priv/otp-apps"))

      # Native libraries and PLT files are left out, and so are the excluded files
      refute Map.has_key?(archive, "lib/popcorn/priv/nested/native.so")
      refute Enum.any?(Map.keys(archive), &String.starts_with?(&1, "lib/popcorn/priv/lib"))
      refute Enum.any?(Map.keys(archive), &String.starts_with?(&1, "lib/popcorn/priv/plts"))
      refute Map.has_key?(archive, "lib/popcorn/priv/nested/notes.tmp")
      refute Enum.any?(Map.keys(archive), &String.starts_with?(&1, "lib/popcorn/priv/docs"))

      refute Map.has_key?(archive, "lib/popcorn/ebin/Elixir.Popcorn.Packager.beam")
      refute Map.has_key?(archive, "lib/popcorn/ebin/Elixir.Popcorn.Packager.BeamPatcher.beam")
      refute Map.has_key?(archive, "lib/popcorn/ebin/Elixir.Treeshake.beam")
      refute Map.has_key?(archive, "lib/popcorn/ebin/Elixir.Treeshake.Shaker.beam")
      refute Map.has_key?(archive, "lib/popcorn/ebin/treeshake_helper.beam")
      refute Map.has_key?(archive, "lib/popcorn/ebin/Elixir.Mix.Tasks.Popcorn.Cook.beam")

      # The boot script has the applications' specs
      refute Enum.any?(Map.keys(user_archive) ++ Map.keys(archive), &(Path.extname(&1) == ".app"))

      assert %{"runtimeVariant" => "core", "entrypoint" => "user_app"} = manifest
    end

    test "cache boundaries", %{options: options, build_path: build_path, out_dir: out_dir} do
      app_file = Path.join(build_path, "user_app/priv/data.txt")
      dep_file = Path.join(build_path, "popcorn/priv/nested/fixture.txt")

      assert {:ok, _report} = Packager.build(options)
      before = read_manifest(out_dir)
      File.touch!(app_file, 1_000_000)
      File.touch!(dep_file, 2_000_000)
      assert {:ok, _report} = Packager.build(options)
      assert read_manifest(out_dir) == before

      File.write!(app_file, File.read!(app_file) <> "\n")
      assert {:ok, _report} = Packager.build(options)
      after_app = read_manifest(out_dir)
      refute after_app["bundles"]["app"] == before["bundles"]["app"]
      assert after_app["bundles"]["deps"] == before["bundles"]["deps"]
      assert after_app["bundles"]["stdlib"] == before["bundles"]["stdlib"]
      assert after_app["vm"] == before["vm"]
    end

    test "read-only installations", %{options: options, build_path: build_path} do
      ebin_dir = Path.join(build_path, "popcorn/ebin")
      priv_file = Path.join(build_path, "popcorn/priv/nested/fixture.txt")

      for file <- [priv_file | Path.wildcard(Path.join(ebin_dir, "*"))] do
        File.chmod!(file, 0o444)
      end

      File.chmod!(ebin_dir, 0o555)
      on_exit(fn -> File.chmod!(ebin_dir, 0o755) end)

      assert {:ok, %{apps: %{popcorn: _app}}} =
               Packager.build(Keyword.put(options, :treeshake, true))
    end

    test "symlinked ebin", %{options: options, build_path: build_path, tmp_dir: tmp_dir} do
      # Like Mix links the ebin of make deps, relative to the build
      source_ebin = Path.join(tmp_dir, "deps/linked_app/ebin")
      File.mkdir_p!(source_ebin)

      write_app(Path.join(source_ebin, "linked_app.app"), :linked_app,
        description: ~c"linked_app",
        vsn: ~c"1.0",
        modules: [],
        registered: [],
        applications: [:kernel, :stdlib]
      )

      source_app = File.read!(Path.join(source_ebin, "linked_app.app"))
      build_ebin = Path.join(build_path, "linked_app/ebin")
      File.mkdir_p!(Path.dirname(build_ebin))
      File.ln_s!(Path.relative_to(source_ebin, Path.dirname(build_ebin), force: true), build_ebin)

      options = Keyword.merge(options, extra_apps: [:linked_app], treeshake: true)
      assert {:ok, %{apps: %{linked_app: _app}}} = Packager.build(options)
      assert File.ls!(source_ebin) == ["linked_app.app"]
      assert File.read!(Path.join(source_ebin, "linked_app.app")) == source_app
    end

    test "the treeshake option is true, false or options", %{options: options} do
      for treeshake <- [:yes, [:keep], %{keep: []}] do
        assert_raise ArgumentError, ~r/true, false or a keyword list of options/, fn ->
          Packager.build(Keyword.put(options, :treeshake, treeshake))
        end
      end

      assert_raise ArgumentError, ~r/unknown keys \[:enable\]/, fn ->
        Packager.build(Keyword.put(options, :treeshake, enable: true))
      end

      assert {:ok, %{treeshake: nil}} = Packager.build(Keyword.put(options, :treeshake, false))

      assert {:ok, %{treeshake: %{modules_removed: [_ | _]}}} =
               Packager.build(Keyword.put(options, :treeshake, true))
    end

    # A package with popcorn_dist, distribution's carrier, from the
    # popcorn_extensions package, has distribution: kernel starts its processes,
    # and tree-shaking keeps their modules, with the carrier
    test "distribution", %{options: options, build_path: build_path, out_dir: out_dir} do
      distribution_beams = [
        "lib/popcorn_extensions/ebin/popcorn_dist.beam",
        "lib/kernel/ebin/erl_distribution.beam",
        "lib/kernel/ebin/dist_util.beam",
        "lib/kernel/ebin/global.beam",
        "lib/kernel/ebin/rpc.beam"
      ]

      for distribution <- [false, true] do
        if distribution, do: write_carrier_app(build_path)
        extra_apps = if distribution, do: [:popcorn_extensions], else: []
        options = Keyword.merge(options, treeshake: true, extra_apps: extra_apps)
        assert {:ok, _report} = Packager.build(options)
        assert kernel_spec(out_dir)[:env][:start_distribution] == distribution

        archives =
          for {group, _bundle} <- read_manifest(out_dir)["bundles"], reduce: %{} do
            archives -> Map.merge(archives, read_archive(bundle_path(out_dir, group)))
          end

        packaged = Enum.filter(distribution_beams, &Map.has_key?(archives, &1))
        assert packaged == if(distribution, do: distribution_beams, else: [])

        # Tree-shaking can't see these called: kernel starts net_kernel from a
        # child spec, and other nodes run erpc's functions by name
        if distribution do
          for {beam, function} <- [
                {"lib/kernel/ebin/net_kernel.beam", {:start_link, 1}},
                {"lib/kernel/ebin/net_kernel.beam", {:start, 2}},
                {"lib/kernel/ebin/erpc.beam", {:execute_call, 4}}
              ] do
            {:ok, {_module, [exports: exports]}} = :beam_lib.chunks(archives[beam], [:exports])
            assert function in exports, "#{beam} doesn't export #{inspect(function)}"
          end
        end
      end
    end

    # For code that the browser compiles, which includes them. Tree-shaken
    # packages can't compile code.
    test "headers", %{options: options, build_path: build_path, out_dir: out_dir} do
      File.mkdir_p!(Path.join(build_path, "user_app/include"))
      File.write!(Path.join(build_path, "user_app/include/user_app.hrl"), "-define(ANSWER, 42).")
      options = Keyword.put(options, :extra_apps, [:public_key])

      headers = [
        "lib/user_app/include/user_app.hrl",
        # Popcorn's build of kernel has none, so they're the host's
        "lib/kernel/include/file.hrl",
        "lib/public_key/include/public_key.hrl"
      ]

      for {treeshake, expected} <- [{false, headers}, {true, []}] do
        assert {:ok, _report} = Packager.build(Keyword.put(options, :treeshake, treeshake))

        archives =
          for bundle <- ["app", "deps", "stdlib"], reduce: %{} do
            archives -> Map.merge(archives, read_archive(bundle_path(out_dir, bundle)))
          end

        assert Enum.filter(headers, &Map.has_key?(archives, &1)) == expected, inspect(treeshake)
      end
    end

    test "keeping modules that aren't packaged", %{options: options} do
      keep = [mod: NotPackaged, mfa: {:not_packaged, :run, 0}, mod: Popcorn.Boot]
      options = Keyword.put(options, :treeshake, keep: keep)

      assert capture_io(:stderr, fn -> assert {:ok, _report} = Packager.build(options) end) =~
               "keep names modules that aren't packaged: NotPackaged, :not_packaged\n"
    end

    test "leaving out priv files of applications that aren't packaged", %{options: options} do
      options = Keyword.put(options, :exclude_priv, phoneix: "static")

      assert capture_io(:stderr, fn -> assert {:ok, _report} = Packager.build(options) end) =~
               "exclude_priv names applications that aren't packaged: phoneix"
    end

    test "sasl, when an application needs it", %{options: options, build_path: build_path} do
      app_file = Path.join(build_path, "user_app/ebin/user_app.app")
      {:ok, [{:application, :user_app, props}]} = :file.consult(app_file)
      write_app(app_file, :user_app, Keyword.update!(props, :applications, &[:sasl | &1]))

      assert {:ok, %{apps: %{sasl: _app}}} = Packager.build(options)
    end

    test "httpc, which makes requests with fetch", %{
      options: options,
      build_path: build_path,
      out_dir: out_dir
    } do
      # Applications that aren't packaged aren't patched, and Popcorn's module for
      # httpc isn't packaged either
      httpc_module = "lib/popcorn/ebin/Elixir.Popcorn.Fetch.HTTPC.beam"
      assert {:ok, report} = Packager.build(options)
      refute Map.has_key?(report.apps, :inets)
      refute Map.has_key?(read_archive(bundle_path(out_dir, "deps")), httpc_module)

      app_file = Path.join(build_path, "user_app/ebin/user_app.app")
      {:ok, [{:application, :user_app, props}]} = :file.consult(app_file)
      write_app(app_file, :user_app, Keyword.update!(props, :applications, &[:inets | &1]))
      assert {:ok, %{apps: %{inets: %{bundle: bundle}}}} = Packager.build(options)

      httpc = Map.fetch!(read_archive(bundle_path(out_dir, bundle)), "lib/inets/ebin/httpc.beam")

      {:ok, {:httpc, [atoms: atoms, exports: exports]}} =
        :beam_lib.chunks(httpc, [:atoms, :exports])

      assert Enum.any?(atoms, &match?({_index, Popcorn.Fetch.HTTPC}, &1))
      assert Map.has_key?(read_archive(bundle_path(out_dir, "deps")), httpc_module)

      # The rest of httpc is OTP's, which inets uses
      {:ok, {:httpc, [exports: original]}} = :beam_lib.chunks(:code.which(:httpc), [:exports])
      assert Enum.sort(exports) == Enum.sort(original)
    end

    # Mix.install/2 can install Req, and then installs the adapter
    test "Req's adapter, with Req or Mix", %{
      options: options,
      build_path: build_path,
      out_dir: out_dir
    } do
      adapter = "lib/popcorn/ebin/Elixir.Popcorn.Fetch.Req.beam"

      build = fn options ->
        assert {:ok, _report} = Packager.build(options)

        archives =
          for bundle <- ["deps", "stdlib"], reduce: %{} do
            archives -> Map.merge(archives, read_archive(bundle_path(out_dir, bundle)))
          end

        packaged = Map.has_key?(archives, adapter)
        assert packaged == Popcorn.Fetch.Req in boot_specs(out_dir).popcorn[:modules]
        {packaged, archives}
      end

      assert {false, _archives} = build.(options)

      assert {true, archives} = build.(Keyword.put(options, :extra_apps, [:mix]))
      mix = Map.fetch!(archives, "lib/mix/ebin/Elixir.Mix.beam")
      {:ok, {Mix, [atoms: atoms]}} = :beam_lib.chunks(mix, [:atoms])
      assert Enum.any?(atoms, &match?({_index, Popcorn.Fetch}, &1))

      req_ebin = Path.join(build_path, "req/ebin")
      File.mkdir_p!(req_ebin)

      write_app(Path.join(req_ebin, "req.app"), :req,
        description: ~c"req",
        vsn: ~c"0.8.0",
        modules: [],
        registered: [],
        applications: [:kernel, :stdlib]
      )

      assert {true, _archives} = build.(options)
    end

    test "config", %{options: options, out_dir: out_dir} do
      config = [
        user_app: [answer: 42],
        logger: [level: :warning],
        popcorn: [strip: true],
        not_packaged: [key: :value]
      ]

      assert {:ok, _report} = Packager.build(Keyword.put(options, :config, config))

      # In the boot script, which loads the applications from their specs
      specs = boot_specs(out_dir)
      assert specs.user_app[:env][:answer] == 42
      assert specs.logger[:env][:level] == :warning
      refute Keyword.has_key?(specs.popcorn[:env], :strip)
      refute Map.has_key?(specs, :not_packaged)
    end

    test "without an entrypoint", %{options: options, out_dir: out_dir} do
      assert {:ok, report} = Packager.build(Keyword.put(options, :app, nil))
      assert %{popcorn: _app} = report.apps
      assert report.entrypoint == nil
      # JSON's null, which the JS reads as no entrypoint
      assert read_manifest(out_dir)["entrypoint"] == nil
    end

    test "booting requires Popcorn", %{tmp_dir: tmp_dir} = context do
      ebin_dir = Path.join(tmp_dir, "build/app/ebin")
      File.mkdir_p!(ebin_dir)
      app = {:application, :app, [vsn: ~c"0.1.0", modules: [], applications: [:kernel, :stdlib]]}
      File.write!(Path.join(ebin_dir, "app.app"), :io_lib.format(~c"~p.~n", [app]))

      for entrypoint <- [:app, nil] do
        assert {:error, %{code: "missing_boot_app", app: :popcorn}} =
                 Packager.build(
                   build_path: Path.join(tmp_dir, "build"),
                   out_dir: Path.join(tmp_dir, "out"),
                   app: entrypoint,
                   otp_apps_dir: context.otp_apps_dir,
                   otp_apps_cache: context.otp_apps_cache
                 )
      end
    end

    # Not the host's, which are tied to its emulator
    test "OTP applications compiled from Popcorn's sources", %{options: options} = context do
      assert {:ok, _report} = Packager.build(Keyword.put(options, :strip, false))
      archive = read_archive(bundle_path(context.out_dir, "stdlib"))

      for beam <- [
            "kernel/ebin/code.beam",
            "stdlib/ebin/lists.beam",
            "compiler/ebin/compile.beam"
          ] do
        assert Map.fetch!(archive, "lib/" <> beam) ==
                 File.read!(Path.join(context.otp_apps_build, beam))
      end

      # With no docs, which Popcorn doesn't ship
      assert {:error, :beam_lib, {:missing_chunk, _, ~c"Docs"}} =
               :beam_lib.chunks(Map.fetch!(archive, "lib/stdlib/ebin/lists.beam"), [~c"Docs"])
    end

    test "the host's OTP release", %{options: options, tmp_dir: tmp_dir} do
      otp_apps_dir = Path.join(tmp_dir, "otp-apps")
      export = %{otp_version: "1.0", apps: [], modules: []}
      File.mkdir_p!(otp_apps_dir)

      File.write!(
        Path.join(otp_apps_dir, "otp-apps.zst"),
        :zstd.compress(:erlang.term_to_binary(export))
      )

      options = Keyword.put(options, :otp_apps_dir, otp_apps_dir)

      assert {:error, %{code: "unsupported_otp", runtime: "1.0"} = error} =
               Packager.build(options)

      assert Packager.format_error(error) =~
               ~r/^Packaging requires OTP 1 on the host, .+ OTP 1\.0\./
    end

    test "the runtime and the OTP applications are built together", %{options: options} do
      manifest_path = Path.join(options[:static_dir], "runtimes/core/manifest.json")
      manifest = manifest_path |> File.read!() |> JSON.decode!()
      File.write!(manifest_path, JSON.encode!(put_in(manifest["vm"]["version"], "0.0.0")))

      assert {:error, %{code: "mismatched_otp_apps", runtime: "0.0.0"}} = Packager.build(options)
    end

    # The runtime can't load NIF libraries
    test "dynamic NIFs", %{options: options, build_path: build_path} do
      ebin = Path.join(build_path, "user_app/ebin")
      source = Path.join(ebin, "user_nif.erl")

      File.write!(source, """
      -module(user_nif).
      -on_load(init/0).
      init() -> erlang:load_nif("user_nif", 0).
      """)

      {:ok, :user_nif} = :compile.file(to_charlist(source), outdir: to_charlist(ebin))
      File.rm!(source)

      assert {:ok, %{notes: notes}} = Packager.build(options)
      assert [%{code: "dynamic_nifs_loading", app: :user_app, beams: ["user_nif.beam"]}] = notes
    end

    # Its NIFs are bound by Popcorn's crypto, which a runtime build without
    # crypto doesn't export
    test "the crypto runtime", %{options: options, tmp_dir: tmp_dir} = context do
      app_file = Path.join(context.build_path, "user_app/ebin/user_app.app")
      {:ok, [{:application, :user_app, props}]} = :file.consult(app_file)
      write_app(app_file, :user_app, Keyword.update!(props, :applications, &[:crypto | &1]))

      # Popcorn's crypto, whose NIFs are linked into the runtime
      assert {:ok, %{runtimeVariant: "crypto", notes: notes}} =
               Packager.build(Keyword.put(options, :strip, false))

      refute Enum.any?(notes, &(&1.app in [:crypto, :asn1]))
      crypto = "crypto/ebin/crypto.beam"

      assert Map.fetch!(read_archive(bundle_path(context.out_dir, "stdlib")), "lib/" <> crypto) ==
               File.read!(Path.join(context.otp_apps_build, crypto))

      export =
        context.otp_apps_dir
        |> Path.join("otp-apps.zst")
        |> File.read!()
        |> :zstd.decompress()
        |> IO.iodata_to_binary()
        |> :erlang.binary_to_term()

      without_crypto = %{
        export
        | apps: Enum.reject(export.apps, &(elem(&1, 1) in [:crypto, :asn1])),
          modules: Enum.reject(export.modules, &(&1.app in [:crypto, :asn1]))
      }

      otp_apps_dir = Path.join(tmp_dir, "otp-apps")
      File.mkdir_p!(otp_apps_dir)

      File.write!(
        Path.join(otp_apps_dir, "otp-apps.zst"),
        :zstd.compress(:erlang.term_to_binary(without_crypto))
      )

      options =
        Keyword.merge(options,
          otp_apps_dir: otp_apps_dir,
          otp_apps_cache: Path.join(tmp_dir, "otp-apps-cache")
        )

      assert {:error, %{code: "otp_apps_without_crypto"} = error} = Packager.build(options)
      assert Packager.format_error(error) =~ "from a runtime build without crypto"
    end

    test "exporting OTP applications requires kernel, stdlib and compiler", %{tmp_dir: tmp_dir} do
      File.write!(Path.join(tmp_dir, "OTP_VERSION"), "29.0.6\n")
      out_dir = Path.join(tmp_dir, "out")

      assert {output, 1} =
               System.cmd("escript", [@export_script, tmp_dir, out_dir], stderr_to_stdout: true)

      assert output =~ "kernel isn't built"
      refute File.exists?(out_dir)
    end

    test "missing OTP applications", %{options: options, tmp_dir: tmp_dir} do
      missing = Path.join(tmp_dir, "missing")

      assert {:error, %{code: "missing_otp_apps", path: ^missing}} =
               Packager.build(Keyword.put(options, :otp_apps_dir, missing))
    end
  end

  # Like Mix writes them, in UTF-8
  defp write_app(path, app, props) do
    File.write!(
      path,
      IO.chardata_to_string(:io_lib.format(~c"~tp.~n", [{:application, app, props}]))
    )
  end

  # The package of distribution's carrier, whose module only has listen/2,
  # which kernel calls by name
  defp write_carrier_app(build_path) do
    ebin = Path.join(build_path, "popcorn_extensions/ebin")
    File.mkdir_p!(ebin)

    forms = [
      {:attribute, 1, :module, :popcorn_dist},
      {:attribute, 1, :export, [listen: 2]},
      {:function, 1, :listen, 2,
       [{:clause, 1, [{:var, 1, :_}, {:var, 1, :_}], [], [{:atom, 1, :ok}]}]}
    ]

    {:ok, :popcorn_dist, beam} = :compile.forms(forms, [:debug_info])

    File.write!(Path.join(ebin, "popcorn_dist.beam"), beam)

    write_app(Path.join(ebin, "popcorn_extensions.app"), :popcorn_extensions,
      description: ~c"popcorn_extensions",
      vsn: ~c"0.1.0",
      modules: [:popcorn_dist],
      registered: [],
      applications: [:kernel, :stdlib]
    )
  end

  defp read_manifest(out_dir) do
    out_dir |> Path.join("otp/manifest.json") |> File.read!() |> JSON.decode!()
  end

  defp bundle_path(out_dir, group) do
    tar = read_manifest(out_dir)["bundles"][group]["tar"]
    Path.join(out_dir, "otp/" <> tar)
  end

  defp boot_specs(out_dir) do
    archive = read_archive(bundle_path(out_dir, "app"))
    {:script, _id, commands} = archive |> Map.fetch!("bin/vm.boot") |> :erlang.binary_to_term()

    for {:apply, {:application, :load, [{:application, app, props}]}} <- commands,
        into: %{},
        do: {app, props}
  end

  # application_controller starts with kernel's spec
  defp kernel_spec(out_dir) do
    archive = read_archive(bundle_path(out_dir, "app"))
    {:script, _id, commands} = archive |> Map.fetch!("bin/vm.boot") |> :erlang.binary_to_term()

    [{:application, :kernel, spec}] =
      for {:kernelProcess, :application_controller, {_m, _f, [spec]}} <- commands, do: spec

    spec
  end

  defp read_archive(path) do
    {:ok, entries} = :erl_tar.extract(to_charlist(path), [:memory])
    Map.new(entries, fn {name, contents} -> {to_string(name), contents} end)
  end

  defp build_tool?(module) do
    name = Atom.to_string(module)

    String.starts_with?(name <> ".", [
      "Elixir.Popcorn.Packager.",
      "Elixir.Treeshake.",
      "treeshake_helper.",
      "Elixir.Mix.Tasks.Popcorn."
    ])
  end

  defp host_otp_version do
    [to_string(:code.root_dir()), "releases", System.otp_release(), "OTP_VERSION"]
    |> Path.join()
    |> File.read!()
    |> String.trim()
  end
end
