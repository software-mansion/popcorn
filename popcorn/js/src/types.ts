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
 * JavaScript that the VM's code registers by name and sends messages to. See
 * [Extensions](Popcorn.JS.html#module-extensions) in `Popcorn.JS`.
 */
export type Extension = {
  readonly onMessage?: (message: AnyValue) => void;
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
