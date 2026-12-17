defmodule Popcorn.JS.FakeBridge do
  @moduledoc false
  # Stands in for the runtime's `:wasm` module, which only exists in the
  # browser, so `Popcorn.JS` can be tested on the host. Raises what the real
  # one raises (see `wasm.erl`), and replies to requests as Popcorn's
  # JavaScript would.
  #
  # `Popcorn.Fetch`'s JavaScript is not executed; instead a canned response set
  # with `stub_fetch/1` is pushed into the target's mailbox in the shape the
  # real bridge delivers.

  def request(%{name: "await_ready"}, opts) do
    Process.put(:await_ready_opts, opts)
    if opts[:timeout] == 0, do: :erlang.error(:request_timeout)
    ok(true)
  end

  def request(%{name: "run_js", args: run}, opts), do: run_js(run, opts)

  def request(%{name: "register_extension", args: registration}, opts) do
    Process.put(:registered_extension, {registration, opts})

    case registration.args do
      %{mode: :timeout} -> :erlang.error(:request_timeout)
      %{mode: :js_error} -> error("TypeError: x")
      %{} -> ok(nil)
    end
  end

  defp run_js(%{args: %{mode: :timeout}}, _opts), do: :erlang.error(:request_timeout)
  defp run_js(%{args: %{mode: :js_error}}, _opts), do: error("TypeError: x")

  defp run_js(%{args: %{mode: :unserializable}}, _opts),
    do: error(%{"unserializable" => "lossy-int"})

  defp run_js(%{args: %{mode: :badarg}}, _opts), do: :erlang.error(:badarg)
  defp run_js(%{args: %{mode: :raise}}, _opts), do: raise("boom")

  defp run_js(%{args: %{popcorn_fetch: id} = args}, _opts) do
    Process.put(:fetch_request, args)
    Enum.each(events(id), &Kernel.send(args.target, {:wasm, &1}))
    ok({:__wasm_tracked_value__, {self(), make_ref()}})
  end

  # Any process can abort a fetch, such as the relay of Req's `:self` mode, so
  # the process that started it learns it from a message
  defp run_js(%{args: %{controller: {:__wasm_tracked_value__, {starter, _ref}}}}, _opts) do
    Kernel.send(starter, {__MODULE__, :fetch_aborted})
    ok(nil)
  end

  defp run_js(run, opts), do: ok(%{"args" => run.args, "opts" => opts})

  defp ok(value), do: %{"ok" => true, "value" => value}
  defp error(reason), do: %{"ok" => false, "error" => reason}

  def bytes(binary), do: {:__wasm_bytes__, binary}

  def send(message) do
    Process.put(:sent, message)
    :ok
  end

  @doc """
  Sets what the next fetch replies with.

  Takes `status:`, `headers:` and `chunks:`, or `error:` for a rejected fetch.
  `nil` makes the bridge reply with nothing at all, so the caller times out.
  """
  def stub_fetch(response), do: Process.put(:fetch_response, response)

  @doc "The args the last fetch was started with."
  def fetch_request, do: Process.get(:fetch_request)

  @doc "Whether a fetch that this process started was aborted, by any process."
  def fetch_aborted? do
    receive do
      {__MODULE__, :fetch_aborted} ->
        Process.put(:fetch_aborted, true)
        fetch_aborted?()
    after
      0 -> Process.get(:fetch_aborted, false)
    end
  end

  defp events(id) do
    response = Process.get(:fetch_response) || raise "no fetch stubbed, call stub_fetch/1"
    marker = %{"popcorn_fetch" => id}

    case response do
      :never_replies ->
        []

      %{error: message} ->
        [Map.merge(marker, %{"event" => "error", "error" => message})]

      %{} ->
        head = %{
          "event" => "status",
          "status" => Map.get(response, :status, 200),
          "headers" =>
            Enum.map(Map.get(response, :headers, []), fn {name, value} -> [name, value] end)
        }

        chunks =
          for chunk <- Map.get(response, :chunks, []) do
            %{"event" => "chunk", "data" => chunk}
          end

        events =
          if Map.get(response, :done, true) do
            [head | chunks] ++ [%{"event" => "done"}]
          else
            [head | chunks]
          end

        Enum.map(events, &Map.merge(marker, &1))
    end
  end
end
