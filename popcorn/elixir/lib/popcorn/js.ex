defmodule Popcorn.JS.Error do
  @moduledoc """
  Raised by `Popcorn.JS.run!/3` when JavaScript fails or the reply times out.

  The `:reason` field contains the reason from the `{:error, reason}` result of `Popcorn.JS.run/3`.
  """

  @type t :: %__MODULE__{reason: :timeout | {:js, term()}}

  defexception [:reason]

  @impl true
  def message(%__MODULE__{reason: :timeout}), do: "JS didn't reply in time"

  def message(%__MODULE__{reason: {:js, reason}}), do: "JS raised: '#{format(reason)}'"

  defp format(reason) when is_binary(reason), do: reason
  defp format(reason), do: inspect(reason)
end

defmodule Popcorn.JS.Mock do
  @moduledoc false

  def await_ready(_opts), do: :ok
  def run_js(_code, _args, _opts), do: nil
  def request(_message, _opts), do: %{"ok" => true, "value" => nil}
  def send(_message), do: :ok
  def bytes(binary), do: {:__wasm_bytes__, binary}
end

defmodule Popcorn.JS do
  @moduledoc """
  Connects Elixir processes to JavaScript in the browser page.

  ## Receiving messages

  JavaScript calls to `popcorn.send(target, payload)` deliver `{:wasm, payload}` to the target process.
  Use `is_message/1` in guards to match it.
  Use `Popcorn.Proxy` for GenServer calls and casts.

  ## Values

  Messages and `run/3` arguments and results are converted between Elixir and JavaScript.
  See [Sharing values across languages](values.md) for supported types and conversions.
  Use a `t:tracked_value/0` to keep a JavaScript value's identity, and `bytes/1` to send a
  binary as bytes.

  ## Events

  `emit/2` dispatches a [`CustomEvent`](https://developer.mozilla.org/docs/Web/API/CustomEvent)
  on the page's `window`, with a message as its `detail`. The page listens with
  `addEventListener`:

  ```js
  addEventListener("my_app:saved", ({detail}) => console.log(detail));
  ```

  `subscribe/1` sends the page's events to a process, which can be the page's own
  `CustomEvent`s or the browser's.

  ### Extensions

  A library that needs the page, like one that opens connections only the page can, can
  run its JavaScript side with `run/3` as it starts. The function listens to an event that
  the library emits, and replies with its `send` helper:

  ```elixir
  # The page's VMs share `window`, so each extension needs an event of its own
  event = "my_lib:" <> Base.encode16(:rand.bytes(8))

  {:ok, extension} =
    Popcorn.JS.run(
      \"""
      ({event}, {trySend}) => {
        const listener = ({detail}) => trySend("my_lib_server", {echo: detail});
        addEventListener(event, listener);
        return new TrackedValue(listener, () => removeEventListener(event, listener));
      }
      \""",
      %{event: event}
    )

  Popcorn.JS.emit(event, "hello")
  ```

  The returned `t:tracked_value/0` ties the listener to the process that keeps it: its
  cleanup removes the listener when the VM stops, or once the process exits.

  The library can ship the function in its `priv` directory, which the package includes,
  and read it with `Application.app_dir/2`. `run/3` evaluates it as an expression, so it
  can't have `import` or `export` statements, and it runs for each VM: state that the
  page's VMs share belongs on `globalThis`.

  ## Outside the browser

  Use `available?/0` to check if your code is running natively or in the browser.
  On a native VM, JavaScript calls use a no-op mock so Popcorn applications can run in tests.
  """

  # The runtime provides `:wasm`, so the compiler never sees it. Silencing the
  # warning here means code calling this module compiles without doing the same.
  @compile {:no_warn_undefined, :wasm}

  @typedoc """
  An opaque handle that keeps a JavaScript value alive.

  Return `new TrackedValue(value, cleanup)` from a JavaScript function to create a handle.
  The cleanup function has the signature `() => void`.
  Pass the handle in `run/3` arguments to access the original value.

  The runtime calls the `cleanup` function after BEAM garbage collection releases the handle, or when the VM stops.

  Note:
  Garbage collection does not guarantee prompt cleanup.
  For time-sensitive resources, call an idempotent cleanup function explicitly. This ensures you can call it yourself or it can be called by Popcorn.
  """
  @opaque tracked_value :: {:__wasm_tracked_value__, reference()}

  @typedoc """
  A binary that JavaScript receives as a `Uint8Array`. See `bytes/1`.
  """
  @opaque bytes :: {:__wasm_bytes__, binary()}

  @typedoc """
  A JavaScript message with a payload decoded into Elixir terms.
  """
  @type message :: {:wasm, payload :: term()}

  @type run_opts :: [{:timeout, timeout()}]

  @doc """
  Matches a `t:message/0` sent from JavaScript.
  """
  defguard is_message(message)
           when is_tuple(message) and tuple_size(message) == 2 and elem(message, 0) == :wasm

  @doc """
  Returns `true` if running in the browser.
  """
  @spec available?() :: boolean()
  def available? do
    Code.ensure_loaded?(:wasm) and function_exported?(:wasm, :run_js, 3)
  end

  @doc """
  Waits until the JavaScript `Popcorn` instance has finished booting.

  Use this only from asynchronous work whose process startup has already been
  acknowledged, such as the body of a supervised `Task`:

  ```elixir
  children = [
    {Task, &MyApp.API.run/0}
  ]

  def run do
    with :ok <- Popcorn.JS.await_ready(),
         {:ok, _value} <- Popcorn.JS.run("() => initializeBrowser()") do
      :ok
    end
  end
  ```

  ## Options

  - `:timeout` - the reply timeout, or `:infinity`. Defaults to `5_000` ms.

  ## Notes
  - Do not call this function from `Application.start/2`, `c:GenServer.init/1`, a
  child `start_link` path that has not returned, or an OTP start phase — it will deadlock.


  """
  @spec await_ready(run_opts()) :: :ok | {:error, :timeout}
  def await_ready(opts \\ []) when is_list(opts) do
    bridge().await_ready(opts)
  catch
    :error, :await_ready_timeout -> {:error, :timeout}
  end

  @doc """
  Runs a JavaScript function on the page and waits for its result.

  `code` defines a function with the signature `(args, {send, call, cast}) => result`.
  The bridge converts the `args` map to JavaScript values and awaits any returned promise.
  It returns `{:ok, value}` with the result converted to Elixir terms or `{:error, {:js, reason}}`.
  A timeout returns `{:error, :timeout}` and does not cancel JavaScript execution.

  The page's Content Security Policy must permit JavaScript evaluation with `unsafe-eval`.

  ## JS

  The `send` helper sends a message to a BEAM process.
  The `call` and `cast` helpers use `Popcorn.Proxy` to contact GenServers.
  These helpers return values or reject on failure, like their [JavaScript API](JSLib.Popcorn.html) counterparts.
  Use `trySend`, `tryCall`, or `tryCast` to receive result objects for expected failures.

  Notes:
  - Calls during application startup run before `popcorn.boot()` resolves.
  - Do not await a `call` to the process that executes `run/3`. It will cause deadlocks.

  ## Options

  - `:timeout` - the reply timeout, or `:infinity`. Defaults to `5_000` ms.

  ## Examples

  ```elixir
  Popcorn.JS.run("({n}) => n + 1", %{n: 1})
  #=> {:ok, 2}
  ```

  Use a `t:tracked_value/0` for values such as DOM elements:

  ```elixir
  {:ok, element} = Popcorn.JS.run("() => new TrackedValue(document.body)")
  Popcorn.JS.run!("({element}) => { element.textContent = 'Ready'; }", %{element: element})
  ```
  """
  @spec run(String.t(), map(), run_opts()) ::
          {:ok, term()} | {:error, :timeout | {:js, term()}}
  def run(code, args \\ %{}, opts \\ []) when is_binary(code) and is_map(args) do
    {:ok, bridge().run_js(code, args, opts)}
  catch
    # Bridge own errors. `rescue` normalizes into structs which we *don't* want.
    :error, :run_js_timeout -> {:error, :timeout}
    :error, {:run_js, reason} -> {:error, {:js, reason}}
  end

  @doc """
  See `run/3`.
  """
  @spec run!(String.t(), map(), run_opts()) :: term()
  def run!(code, args \\ %{}, opts \\ []) when is_binary(code) and is_map(args) do
    case run(code, args, opts) do
      {:ok, value} -> value
      {:error, reason} -> raise Popcorn.JS.Error, reason: reason
    end
  end

  @doc """
  Marks a binary to reach JavaScript as a `Uint8Array`, even when it's valid UTF-8.

  JavaScript otherwise receives binaries that are valid UTF-8 as strings.
  Use it in `send/1` messages and `run/3` arguments, at any depth.

  ```elixir
  Popcorn.JS.send(%{image: Popcorn.JS.bytes(png)})
  ```
  """
  @spec bytes(binary()) :: bytes()
  def bytes(binary) when is_binary(binary) do
    bridge().bytes(binary)
  end

  @doc """
  Sends a message to the JavaScript callbacks registered with `popcorn.onEvent()`.
  """
  @spec send(term()) :: :ok
  def send(message) do
    bridge().send(message)
  end

  @doc """
  Dispatches a `CustomEvent` named `name` on the page's `window`, with `detail`.

  Doesn't wait for the page's listeners, and works while the VM boots. Events without
  listeners are lost. See [Events](#module-events).

  ```elixir
  Popcorn.JS.emit("my_app:saved", %{id: 1})
  ```
  """
  @spec emit(String.t(), term()) :: :ok
  def emit(name, detail) when is_binary(name) do
    bridge().send(%{"_popcorn" => %{"t" => "event", "name" => name, "payload" => detail}})
  end

  @doc """
  Sends the page's events named `name` to the calling process.

  The process receives `{:wasm, %{"event" => name, "detail" => detail}}` for each one.
  Events without a `detail`, like the browser's own, have a `nil` one. Subscribing again
  changes nothing. The subscription ends with `unsubscribe/1`, the process, or the VM:
  the process keeps it in its dictionary.

  The page listens before `subscribe/1` returns, so before it gets anything the process
  sends after it, like a message telling the page that the process is ready.

  ```elixir
  :ok = Popcorn.JS.subscribe("my_app:clicked")

  receive do
    {:wasm, %{"event" => "my_app:clicked", "detail" => detail}} -> detail
  end
  ```

  The page dispatches the events on `window`:

  ```js
  dispatchEvent(new CustomEvent("my_app:clicked", {detail: {id: 1}}));
  ```
  """
  @spec subscribe(String.t()) :: :ok | {:error, :timeout | {:js, term()}}
  def subscribe(name) when is_binary(name) do
    key = subscription_key(name)

    case Process.get(key) do
      nil ->
        # A tracked value of the page's listener, which stops with it
        with {:ok, subscription} <- request("subscribe", %{name: name, pid: self()}, []) do
          Process.put(key, subscription)
          :ok
        end

      _subscription ->
        :ok
    end
  end

  @doc """
  Ends the calling process's subscription to the page's events named `name`, see
  `subscribe/1`.

  Events the page dispatched before can still arrive.
  """
  @spec unsubscribe(String.t()) :: :ok
  def unsubscribe(name) when is_binary(name) do
    case Process.delete(subscription_key(name)) do
      nil ->
        :ok

      subscription ->
        bridge().send(%{"_popcorn" => %{"t" => "unsubscribe", "payload" => subscription}})
    end
  end

  defp subscription_key(name), do: {__MODULE__, :subscription, name}

  # A request to Popcorn's JavaScript, which replies without running code
  defp request(name, args, opts) do
    case bridge().request(%{name: name, args: args}, opts) do
      %{"ok" => true, "value" => value} -> {:ok, value}
      %{"ok" => false, "error" => error} -> {:error, {:js, error}}
    end
  catch
    :error, :request_timeout -> {:error, :timeout}
  end

  defp bridge do
    Application.get_env(:popcorn, :wasm_bridge) || default_bridge()
  end

  defp default_bridge do
    if available?(), do: :wasm, else: Popcorn.JS.Mock
  end
end
