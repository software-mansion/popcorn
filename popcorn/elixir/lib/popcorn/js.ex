defmodule Popcorn.JS.Error do
  @moduledoc """
  Raised by `Popcorn.JS.run!/3` and `Popcorn.JS.register_extension/4` when JavaScript fails
  or the reply times out.

  The `:reason` field contains the reason, as in the `{:error, reason}` result of
  `Popcorn.JS.run/3`.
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
  @moduledoc ~S'''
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

  Extensions allow registering a piece of JS code and communicating with it directly.
  They're especially useful for building libraries on top of Popcorn.

  Here's a simple extension that logs messages to the console and echoes them back:

  ```elixir
  Popcorn.JS.register_extension(:my_lib, """
  (_args, {send}) => ({
    onMessage: (message) => {
      console.log("echo extension", message)
      send("my_lib_server", {echo: message})
    },
    onStop: () => {},
  })
  """)

  Popcorn.JS.send_extension(:my_lib, "hello")
  ```

  See `register_extension/4` and `send_extension/2` for details.

  The page can configure an extension with the `extensions` option of
  [`Popcorn.init`](`JSLib.Popcorn.init/1`), by name:

  ```
  Popcorn.init({extensions: {my_lib: {endpoint: "/api"}}})
  ```

  Then, the extension's function gets its configuration as `config`:

  ```
  (_args, {config}) => ({onMessage: ...})
  ```

  For extensions that share state between Popcorn instances, you can use
  [`extensionSharedState`](`JSLib.extensionSharedState/1`).

  ## Outside the browser

  Use `available?/0` to check if your code is running natively or in the browser.
  On a native VM, JavaScript calls use a no-op mock so Popcorn applications can run in tests.
  '''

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
  Registers a JavaScript extension (see [Extensions](#module-extensions)).

  `name` identifies the extension and is used to send messages with `send_extension/2`.
  Registering another extension with the same name replaces the one before

  `code` is a JS function which receives `args` (converted to JS values) and context.
  `context.send(target, message)` sends messages back to Elixir, and `context.config`
  contains the extension's configuration passed through
  [`Popcorn.init()`](`JSLib.Popcorn.init/1`). Except `config`, the context is the same
  as in `run/3`.

  `code` should return an [`Extension`](`t:JSLib.extension/0`). The extension is an object
  with two (optional) handlers: `onMessage(message)`, that receives messages, and `onStop()`,
  that should do any cleanup necessary.

  ## Options

  - `:timeout` - the reply timeout, or `:infinity`. Defaults to `5_000` ms.
  """
  @spec register_extension(atom() | String.t(), String.t(), map(), run_opts()) :: :ok
  def register_extension(name, code, args \\ %{}, opts \\ [])
      when is_extension_name(name) and is_binary(code) and is_map(args) do
    case request("register_extension", %{name: name, code: code, args: args}, opts) do
      {:ok, _} -> :ok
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
  Sends a message to the JavaScript extension registered as `name`.

  See [Extensions](#module-extensions).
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
