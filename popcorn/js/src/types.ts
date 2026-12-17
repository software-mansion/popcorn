export type CreateModuleFn<Mod> = (overrides?: Partial<Mod>) => Promise<Mod>;

/**
 * A value exchanged with BEAM. Containers convert their contents recursively.
 *
 * See [Sharing values across languages](values.html) for supported types and conversions.
 */
export type AnyValue = unknown;

declare const pidBrand: unique symbol;
/**
 * An opaque BEAM process identifier received from the VM.
 *
 * Valid only with the Popcorn instance and boot that produced it.
 */
export type Pid = { readonly [pidBrand]: true };

/**
 * An event of an Erlang distribution connection between two nodes:
 *
 * - `connect` - opens a new connection between two nodes,
 * - `message` - piece of data for the other end of the connection,
 * - `disconnect` - removes the connection
 *
 * All these events must be forwarded to the other end of the connection.
 * If they can no longer be forwarded, the connection should be removed
 * by sending a `disconnect` event to each end, if possible.
 */
export type DistConnectionEvent =
  | { type: "connect"; connection: string; from: string; to: string }
  | { type: "message"; connection: string; data: Uint8Array }
  | { type: "disconnect"; connection: string };

/**
 * Indicates Erlang distribution node change:
 * - `node_started` - new node is ready to send/receive `DistConnectionEvent`s,
 * - `node_stopped` - node is terminated or left the cluster - all its connections
 *                    should be disconnected
 */
export type DistNodeEvent = {
  type: "node_started" | "node_stopped";
  name: string;
};

export type DistEndpoint = {
  /**
   * Delivers a {@link DistConnectionEvent} from the other end of the
   * connection, or `disconnect` when the other end is gone.
   *
   * Code that can call it can connect to the VM, only the distribution
   * cookie protects it. It stops delivering when the VM shuts down.
   */
  readonly deliver: (event: DistConnectionEvent) => void;
};

/**
 * Accepts {@link DistEndpoint} and returns function - a handler for
 * distribution events sent by the VM. The `popcorn_dist` package's extension
 * takes it as its configuration,
 * `Popcorn.init({ extensions: { popcorn_dist: { transport } } })`, and calls
 * it when the VM's distribution starts, with the VM's endpoint.
 *
 * The events are the following:
 * - {@link DistNodeEvent} - tells when a node starts or stops,
 * - {@link DistConnectionEvent} - should be forwarded between nodes via their
 *   {@link DistEndpoint}s.
 *
 * See documentation for {@link DistEndpoint}, {@link DistNodeEvent}
 * and {@link DistConnectionEvent} for details.
 */
export type DistTransport = (
  endpoint: DistEndpoint,
) => (event: DistNodeEvent | DistConnectionEvent) => void;

/**
 * JavaScript that the VM's code sends messages to by name, such as the
 * JavaScript side of a library that needs the page. The library registers it
 * with `Popcorn.JS.register_extension/4`, often as it starts, and sends to it
 * with `Popcorn.JS.send_extension/2`:
 *
 * ```elixir
 * Popcorn.JS.register_extension(:my_lib, """
 * (_args, {send}) => ({
 *   onMessage: (message) => send("my_lib_server", {echo: message}),
 * })
 * """)
 *
 * Popcorn.JS.send_extension(:my_lib, "hello")
 * ```
 *
 * The extension's code is a function of `register_extension`'s `args` and an
 * `ExtensionContext`, which returns the extension.
 * {@link Extension.onMessage} receives the messages, rather than `onEvent`
 * handlers. Messages to a name that nothing registered are dropped. The
 * extension sends to the VM with the context's `send`.
 *
 * An instance whose VM registered an extension can't restart with `boot()`:
 * the next VM needs a new instance, from `Popcorn.init()`.
 */
export type Extension = {
  /** Receives the VM's messages to the extension, in order. */
  readonly onMessage?: (message: AnyValue) => void;
  /**
   * Called once when the extension stops: when the VM stops, however it stops,
   * or when the VM's code registers another extension with its name.
   */
  readonly onStop?: () => void;
};

/**
 * Values that the extensions of several Popcorn instances share, as the page
 * passes the state to each of them in their configuration. Each VM runs its
 * extension's code anew, so the state is where the runs find the same values.
 *
 * A state is meant for one extension: extensions that share one could use the
 * same keys. Create it with `extensionSharedState()`.
 */
export type ExtensionSharedState = {
  /**
   * The settings that the page created the state with, or `undefined`. They
   * are the same for all the instances, unlike the extension's configuration,
   * and only the extension interprets them.
   */
  readonly options: unknown;
  /**
   * Returns the value under `key`, which `create` makes the first time.
   */
  readonly get: <T>(key: string, create: () => T) => T;
};

/** Internal wire target. The public `send` accepts `string | Pid` instead. */
export type BeamTarget = { name: string } | { pid: Uint8Array };

export type BeamSendPayload = {
  target: BeamTarget;
  etf: Uint8Array<ArrayBuffer>;
};

export type BeamBootOptions = {
  otpAssetsRoot: string;
  vmAssetsRoot: string;
  /** Set to `false` to skip Cross-Origin Storage. */
  crossOriginStorage?: boolean;
  /** Temporary transport for page-only COS extensions. */
  extensionPort?: MessagePort;
  /**
   * Emulator flags before `--`.
   *
   * Use `schedulers()` to set thread counts.
   */
  emulatorArgs?: string[];
  /** Erlang arguments after the boot arguments, such as `-eval` expressions. */
  extraArgs?: string[];
  /** VM environment variables. */
  env?: Record<string, string>;
  /** Resolved maximum Wasm linear memory in bytes. */
  maxMemoryBytes: number;
  ttySize: TtySize;
  noshell: boolean;
  emit: (event: BeamEvent) => void;
  onAssetsReady: () => void;
  onVmReady: () => void;
};

export type BeamEvent =
  | { type: "otp:stdout"; payload: Uint8Array }
  | { type: "otp:stderr"; payload: Uint8Array }
  | { type: "otp:stdin-consumed"; payload: number }
  | { type: "otp:error"; payload: OtpErrorPayload }
  | { type: "otp:message"; payload: AnyValue }
  | { type: "otp:request"; payload: VmRequest }
  | { type: "otp:tracked-value-delete"; payload: number };

export type VmRequest = { data?: AnyValue; replyTo: Uint8Array };

/**
 * VM shutdown notification.
 *
 * An `exit` carries a status code, including zero for a normal exit.
 */
export type OtpErrorPayload =
  | { kind: "abort"; data: string }
  | { kind: "error"; data: string }
  | { kind: "exit"; data: number };

/** Terminal dimensions in character cells, from 1 to 65,535 per dimension. */
export type TtySize = {
  columns: number;
  rows: number;
};

/** Emscripten Module interface (subset exposed after instantiation). */
export type EmscriptenModule = {
  wasmMemory?: WebAssembly.Memory;
  instantiateWasm?: (
    imports: WebAssembly.Imports,
    receive: (
      instance: WebAssembly.Instance,
      module: WebAssembly.Module,
    ) => void,
  ) => WebAssembly.Exports;
  ENV: Record<string, string>;
  FS_mkdirTree: (path: string) => void;
  FS_createDataFile: (
    parent: string,
    name: string | null,
    data: Uint8Array,
    canRead: boolean,
    canWrite: boolean,
    canOwn: boolean,
  ) => void;
  ccall: (
    ident: string,
    returnType: string | null,
    argTypes: string[],
    args: unknown[],
  ) => AnyValue;
  print: (text: string) => void;
  printErr: (text: string) => void;
  onExit: (code: number) => void;
  onAbort: (text: string) => void;
  arguments: string[];
  preRun: ((mod: EmscriptenModule) => void)[];
  _malloc: (size: number) => number;
  _free: (ptr: number) => void;
  /** Read by the runtime, as -sPTHREAD_POOL_SIZE=Module.pthreadPoolSize. */
  pthreadPoolSize: number;
  onBeamMessage?: (text: string) => void | Promise<void>;
  onError?: (text: string) => void | Promise<void>;
  onStdinConsumed?: (size: number) => void;
  onTrackedValueDelete?: (key: number) => void;
  onTtyChunk?: (fd: number, chunk: Uint8Array) => void;
  addRunDependency: (id: string) => void;
  removeRunDependency: (id: string) => void;
};
