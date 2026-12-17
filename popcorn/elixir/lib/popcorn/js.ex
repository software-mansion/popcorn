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

  ## Extensions

  A library that needs the page, like one that opens connections only the page can, can
  ship its JavaScript side as an extension. The library registers it with
  `register_extension/4`, often as it starts, and sends to it with `send_extension/2`,
  without waiting for a reply:

  ```elixir
  :ok =
    Popcorn.JS.register_extension(:my_lib, \"""
    (_args, {send}) => ({
      onMessage: (message) => send("my_lib_server", {echo: message}),
      onStop: () => {},
    })
    \""")

  Popcorn.JS.send_extension(:my_lib, "hello")
  ```

  The extension's code is a function that returns the extension. `onMessage` receives
  the messages in order. The extension sends to the VM with the helpers that the function
  gets, `run/3`'s, like `send`. Both work while the VM boots. `onStop` is called when the
  VM stops, or when another extension registers with the same name. Sending to a pid, rather than a name, keeps an extension's
  late messages from reaching a process that took the name over, like a restarted server.
  Messages to a name that nothing registered are dropped. A Popcorn instance whose VM
  registered an extension can't restart with `boot()`: the next VM needs a new instance.

  The page can configure an extension with the `extensions` option of `Popcorn.init`, by
  name, and the extension's function gets its configuration as `config`, next to the
  helpers:

  ```js
  Popcorn.init({extensions: {my_lib: {endpoint: "/api"}}})
  ```

  ```js
  (_args, {config}) => ({onMessage: ...})
  ```

  The configuration stays in the page, so it can hold any value, like functions. For the
  extensions of several instances to share values, the page passes them the same
  `ExtensionSharedState`, from `extensionSharedState()`, which keeps values by
  key:

  ```js
  const cluster = extensionSharedState();
  Popcorn.init({extensions: {my_lib: {cluster}}})
  ```

  ```js
  const relay = config.cluster.get("relay", () => createRelay());
  ```

  Settings that must be the same for all the instances, unlike their configurations, go
  to the state, as `extensionSharedState(options)`, and the extension reads them
  as `config.cluster.options`.

  The library can ship the function in its `priv` directory, which the package includes,
  and read it with `Application.app_dir/2`. The page evaluates it as an expression, so it
  can't have `import` or `export` statements, and it's evaluated for each VM: state that
  the page's VMs share belongs in an `ExtensionSharedState`.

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

  defguardp is_extension_name(name)
            when (is_atom(name) and name not in [nil, true, false]) or is_binary(name)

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
    Code.ensure_loaded?(:wasm) and function_exported?(:wasm, :request, 2)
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
    with {:ok, _ready} <- request("await_ready", %{}, opts), do: :ok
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
    request("run_js", %{code: code, args: args}, opts)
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
  Registers a JavaScript extension as `name`, which `send_extension/2` sends messages to.

  `code` defines a function with the signature `(args, context) => extension`, which the
  page evaluates and calls like `run/3`'s, with the `args` map converted to JavaScript
  values. `context` has `run/3`'s helpers, like `send`, which keep working after the
  function returns, and `config`, the page's configuration for the extension. The
  function returns the extension, an object with the optional `onMessage` and `onStop`,
  rather than a promise. An extension registered with the same name before stops.

  Returns `:ok` once the extension is registered, so it gets the messages that
  `send_extension/2` sends after that. Returns `{:error, {:js, reason}}` if the function
  fails, and `{:error, :timeout}` like `run/3`. See [Extensions](#module-extensions).

  ## Options

  - `:timeout` - the reply timeout, or `:infinity`. Defaults to `5_000` ms.
  """
  @spec register_extension(atom() | String.t(), String.t(), map(), run_opts()) ::
          :ok | {:error, :timeout | {:js, term()}}
  def register_extension(name, code, args \\ %{}, opts \\ [])
      when is_extension_name(name) and is_binary(code) and is_map(args) do
    with {:ok, _} <- request("register_extension", %{name: name, code: code, args: args}, opts),
         do: :ok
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
  Sends a message to the JavaScript extension registered as `name`.

  Doesn't wait for delivery. See [Extensions](#module-extensions).
  """
  @spec send_extension(atom() | String.t(), term()) :: :ok
  def send_extension(name, message) when is_extension_name(name) do
    bridge().send(%{"_popcorn" => %{"t" => "extension", "name" => name, "payload" => message}})
  end

  defp request(name, args, opts) do
    case bridge().request(%{name: name, args: args}, opts) do
      %{"ok" => true, "value" => value} ->
        {:ok, value}

      %{"ok" => false, "error" => %{"unserializable" => reason}} ->
        {:error, {:js, {:unserializable, parse_reason(reason)}}}

      %{"ok" => false, "error" => error} ->
        {:error, {:js, error}}
    end
  catch
    :error, :request_timeout -> {:error, :timeout}
  end

  defp parse_reason("cyclic-object"), do: :cyclic_object
  defp parse_reason("non-plain-object"), do: :non_plain_object
  defp parse_reason("lossy-int"), do: :lossy_int
  defp parse_reason("non-finite-float"), do: :non_finite_float
  defp parse_reason("unsupported"), do: :unsupported

  defp bridge do
    Application.get_env(:popcorn, :wasm_bridge) || default_bridge()
  end

  defp default_bridge do
    if available?(), do: :wasm, else: Popcorn.JS.Mock
  end
end
