import { Assets } from "./assets";
import { parseMemorySize } from "./beam";
import { PopcornError, err, unwrap, type Result } from "./errors";
import { RawTerm, atom, tuple, type Mapper } from "./etf";
import {
  readWorkerEvent,
  serializeSendPayload,
  toVm,
  type PopcornEvent,
  type SendCompletionPayload,
} from "./events";
import type {
  AnyValue,
  BeamBootOptions,
  BeamSendPayload,
  BeamTarget,
  DistConnectionEvent,
  DistEndpoint,
  DistNodeEvent,
  DistTransport,
  OtpErrorPayload,
  Pid,
  TtySize,
  VmRequest,
} from "./types";
import { base64ToBytes, check, objectWithKeys, unreachable } from "./utils";

export { schedulers, type SchedulerOptions } from "./beam";

type TrackedEntry = { value: unknown; cleanup?: () => void };
type PendingTracked = TrackedEntry & { key: number };

const TRACKED_REF_KEY = "popcorn_ref";
const PID_REF_KEY = "popcorn_pid";
const UTF8 = new TextEncoder();
const STDIN_QUEUE_CAPACITY_BYTES = 64 * 1024;
const DEFAULT_TTY_SIZE: TtySize = { columns: 80, rows: 24 };

type MemoryLimits = {
  mobile?: `${number}${"M" | "G"}`;
  desktop?: `${number}${"M" | "G"}`;
};

/** Output type for a terminal. */
type TtyOutput = "text" | "bytes";
type OutputChunk<Output extends TtyOutput> = Output extends "bytes"
  ? Uint8Array
  : string;

/** Browser VM configuration. */
export type PopcornOpts<Output extends TtyOutput = "text"> = {
  beam?: Pick<BeamBootOptions, "emulatorArgs" | "extraArgs" | "env"> & {
    /**
     * Maximum Wasm linear memory by platform. Omitted keys default to
     * mobile: "256M", desktop: "2G". M and G mean MiB and GiB.
     * Limits must be in 64 KiB increments between 64 MiB and 2 GiB.
     */
    maxMemory?: MemoryLimits;
    /**
     * Asset directory URL.
     *
     * Must end with `/`. Defaults to `otp/` next to the worker.
     */
    otpAssetsRoot?: string;
    /**
     * Looks up the runtime and tarballs in Cross-Origin Storage by hash, and
     * stores downloaded responses in the background. Has no effect without
     * `navigator.crossOriginStorage` support. Defaults to `true`.
     */
    crossOriginStorage?: boolean;
  };
  tty?: {
    /** Initial terminal size. Defaults to 80 columns and 24 rows. */
    size?: TtySize;
    /** Output callback format. Defaults to `text` with streamed UTF-8 decoding. Use `bytes` for raw chunks. */
    output?: Output;
  };
  timeoutsMs?: {
    /**
     * Maximum wait for the VM bridge after assets finish downloading.
     *
     * Defaults to 10 000 ms.
     */
    boot?: number;
    /**
     * Maximum wait for entrypoint startup after bridge readiness.
     *
     * Defaults to 60 000 ms.
     */
    appStartup?: number;
    /**
     * Maximum wait for a send resolving its process target.
     *
     * Defaults to 5 000 ms.
     */
    send?: number;
  };

  /**
   * Receives stdout.
   *
   * Defaults to `console.log`.
   * Receives `Uint8Array` when `tty.output` is "bytes", and `string` otherwise.
   */
  onStdout?: (chunk: OutputChunk<Output>) => void;
  /**
   * Receives stderr.
   *
   * Defaults to `console.error`.
   * Receives `Uint8Array` when `tty.output` is "bytes", and `string` otherwise.
   */
  onStderr?: (chunk: OutputChunk<Output>) => void;
  /**
   * Receives VM errors and exits before shutdown.
   *
   * Defaults to console output.
   */
  onError?: (event: OtpErrorPayload) => void;
  /** Receives BEAM message payloads, including messages sent during startup. */
  onEvent?: (event: PopcornEvent) => void;
  /**
   * Transport for connecting VM's Erlang distribution to other nodes.
   * See {@link DistTransport}.
   *
   * To connect nodes within one page, you can use `createDistributionRelay`
   * instead of implementing a transport manually.
   */
  distribution?: DistTransport;
  /**
   * Module worker URL.
   *
   * Defaults to the worker included with the package.
   */
  workerUrl?: string | URL;
};

type ResolvedTimeouts = Required<NonNullable<PopcornOpts["timeoutsMs"]>>;
type OutputHandlers = {
  stdout: (chunk: Uint8Array) => void;
  stderr: (chunk: Uint8Array) => void;
};
const DEFAULT_TIMEOUTS_MS: ResolvedTimeouts = {
  boot: 10_000,
  appStartup: 60_000,
  send: 5_000,
};

const LOG_PREFIX = "[Popcorn]";

const DEFAULT_PROXY_NAME = "popcorn_proxy";
const DEFAULT_CALL_TIMEOUT_MS = 5_000;
const MAX_TIMEOUT_MS = 0x7fffffff;
const INVALID_TIMEOUT_MSG = `timeoutMs must be an integer between 0 and ${MAX_TIMEOUT_MS}`;

/** The process of the VM's distribution carrier, popcorn_dist. */
const DIST_ROUTER = "popcorn_dist";

type VmExitReason =
  | { reason: "deinit" }
  | { reason: "abort"; data: string }
  | { reason: "error"; data: string }
  | { reason: "exit"; data: number };

type PopcornState =
  | { status: "created" }
  | { status: "booting" }
  | { status: "booted" }
  | { status: "closed"; error: PopcornError<"vm:exited"> };
type PendingSend = (result: Result<null>) => void;
type TrySendFn = (
  target: string | Pid,
  payload?: AnyValue,
) => Promise<Result<null>>;
type RunJsActions = {
  send: (target: string | Pid, payload?: AnyValue) => Promise<void>;
  trySend: TrySendFn;
  events: EventTarget;
} & GenServer;
type RunJsFn = (args: AnyValue, actions: RunJsActions) => AnyValue;

type CallOpts = { timeoutMs?: number; proxy?: string };
type PendingCall = {
  settle: (result: Result<AnyValue>) => void;
  reject: (error: Error) => void;
  target: string | Pid;
  timeoutMs: number;
};
type ProxyReply =
  | { ok: true; value: AnyValue }
  | {
      ok: false;
      error:
        | { kind: "noproc" }
        | { kind: "exit"; reason: string }
        | { kind: "proxy"; reason: string }
        | { kind: "unserializable" }
        | { kind: "timeout" };
    };
export type GenServer = Pick<Popcorn, "call" | "cast" | "tryCall" | "tryCast">;

function createPidClass() {
  return class {
    public constructor(public readonly bytes: Uint8Array) {}
  };
}

function assertRunJsFn(value: unknown): asserts value is RunJsFn {
  check(typeof value === "function");
}

function isEventTarget(value: unknown): value is EventTarget {
  const target = value as Partial<EventTarget> | null;
  return (
    typeof target?.addEventListener === "function" &&
    typeof target.dispatchEvent === "function"
  );
}

/**
 * A BEAM VM in a browser worker.
 *
 * Use {@link Popcorn.init} to create and start an instance.
 **/
export class Popcorn<Output extends TtyOutput = "text"> {
  /** The VM's events: `Popcorn.JS.emit/3` dispatches on it and `Popcorn.JS.subscribe/2` listens to it, unless given another target. */
  public readonly events = new EventTarget();
  /** Receives stdout. Can be replaced at any time; `undefined` restores the default output handler. */
  public onStdout?: (chunk: OutputChunk<Output>) => void;
  /** Receives stderr. Can be replaced at any time; `undefined` restores the default output handler. */
  public onStderr?: (chunk: OutputChunk<Output>) => void;

  private vmWorker!: Worker;
  private assetsRelay: ReturnType<typeof Assets.extension>;
  private state: PopcornState = { status: "created" };
  private readonly opts: PopcornOpts<Output>;
  private readonly maxMemoryBytes: number;
  private readonly ttySize: TtySize;
  private output: OutputHandlers;
  private requestSeq = 0;
  private settleBoot: ((result: Result<Popcorn<Output>>) => void) | null = null;
  private readonly eventHandlers = new Set<(event: PopcornEvent) => void>();
  private distNode: string | null = null;
  private distHandler:
    | ((event: DistNodeEvent | DistConnectionEvent) => void)
    | null = null;
  private readonly pendingSends = new Map<string, PendingSend>();
  private readonly pendingCalls = new Map<string, PendingCall>();
  private readonly readyWaiters: (() => void)[] = [];
  private callSeq = 0;
  private readonly trackedValues = new Map<number, TrackedEntry>();
  private trackedKeySeq = 0;
  private io = createIoState();

  /** Calls a GenServer and returns its reply. See {@link tryCall} for a result instead of throwing. */
  public async call(
    target: string | Pid,
    request?: AnyValue,
    opts?: CallOpts,
  ): Promise<AnyValue> {
    return unwrap(await this.tryCall(target, request, opts));
  }

  /** Sends a cast through the proxy. See {@link tryCast} for a result instead of throwing. */
  public async cast(
    target: string | Pid,
    request?: AnyValue,
    opts?: { proxy?: string },
  ): Promise<void> {
    unwrap(await this.tryCast(target, request, opts));
  }

  private readonly TrackedValue = class {
    public constructor(
      public readonly value: unknown,
      public readonly cleanup?: () => void,
    ) {}
  };

  private Pid = createPidClass();
  private readonly onWorkerMessage = (event: MessageEvent<unknown>) => {
    const data = readWorkerEvent(event.data);

    switch (data.type) {
      case "popcorn:boot-assets-ready":
      case "popcorn:boot-vm-ready":
      case "popcorn:boot-end":
      case "popcorn:boot-fail":
        return;
      case "otp:message":
        this.emit(this.reviveHandles(data.payload));
        return;
      case "otp:request":
        void this.handleRequest(data.payload);
        return;
      case "otp:tracked-value-delete":
        this.deleteTrackedValue(data.payload);
        return;
      case "otp:stdout":
        this.handleStdout(data.payload);
        return;
      case "otp:stderr":
        this.handleStderr(data.payload);
        return;
      case "otp:stdin-consumed":
        check(data.payload > 0 && data.payload <= this.io.stdin.reservedBytes);
        this.io.stdin.reservedBytes -= data.payload;
        return;
      case "otp:error":
        this.handleOtpError(data.payload);
        return;
      case "popcorn:send-end": {
        this.completeSend(data.payload);
        return;
      }
      default:
        unreachable();
    }
  };

  /**
   * Creates the worker.
   *
   * Call {@link boot} to start the VM.
   **/
  public constructor(opts: PopcornOpts<Output> = {}) {
    const ttySize = opts.tty?.size ?? DEFAULT_TTY_SIZE;
    check(isValidTtySize(ttySize));
    check(
      opts.beam?.otpAssetsRoot === undefined ||
        opts.beam.otpAssetsRoot.endsWith("/"),
      "otpAssetsRoot must end with a slash",
    );
    const { maxMemory, ...beam } = opts.beam ?? {};
    this.maxMemoryBytes = resolveMaxMemory(maxMemory);
    this.opts = { ...opts, beam };
    this.ttySize = { ...ttySize };
    this.onStdout = opts.onStdout;
    this.onStderr = opts.onStderr;
    this.output = resolveOutputHandlers(this.opts, this);
    if (opts.onEvent) this.onEvent(opts.onEvent);
    this.spawnWorker();
  }

  private readonly onWorkerError = (event: ErrorEvent) => {
    const payload = { kind: "error", data: event.message } as const;
    try {
      (this.opts.onError ?? defaultOnError)(payload);
    } finally {
      this.deinit(exitReason(payload));
    }
  };

  private spawnWorker(): void {
    this.vmWorker = this.opts.workerUrl
      ? new Worker(this.opts.workerUrl, { type: "module" })
      : // Keep this as one expression so Vite recognizes and bundles the worker.
        new Worker(new URL("./worker.mjs", import.meta.url), {
          type: "module",
        });
    this.vmWorker.addEventListener("message", this.onWorkerMessage);
    this.vmWorker.addEventListener("error", this.onWorkerError);
  }

  /**
   * Creates an instance and waits for {@link boot}.
   *
   * Use `opts.onEvent` to receive messages sent during startup.
   *
   * @returns The instance. Rejects on failure.
   *
   * @see {@link PopcornOpts}
   */
  public static async init<Output extends TtyOutput = "text">(
    opts: PopcornOpts<Output> = {},
  ): Promise<Popcorn<Output>> {
    if (!canEval()) {
      throw err("runtime:eval-unavailable", {});
    }

    const popcorn = new Popcorn(opts);
    return await popcorn.boot();
  }

  /**
   * Starts the VM and waits for its bridge and entrypoint application.
   *
   * Without an entrypoint, waits only for the bridge.
   *
   * boot() should be only called once. Calling it after VM shuts down
   * is deprecated, create a new instance with {@link init} instead.
   *
   * @returns This instance. Rejects on failure.
   *
   * @example
   * ```ts
   * const popcorn = new Popcorn({});
   * popcorn.onEvent((message) => console.log(message));
   * await popcorn.boot();
   * ```
   */
  public async boot(): Promise<Popcorn<Output>> {
    if (this.state.status === "booted") return this;
    check(this.state.status !== "booting", "Boot already in progress");

    const reboot = this.state.status === "closed";
    if (reboot) {
      console.warn(
        `${LOG_PREFIX} Restarting a stopped instance with boot() is deprecated, create a new one with Popcorn.init() instead`,
      );
      this.spawnWorker();
    }

    this.Pid = createPidClass();
    this.io = createIoState();
    this.output = resolveOutputHandlers(this.opts, this);
    check(this.readyWaiters.length === 0);
    this.state = { status: "booting" };
    this.assetsRelay = Assets.extension(this.opts.beam?.crossOriginStorage);

    return await new Promise<Popcorn<Output>>((resolve, reject) => {
      const timeoutsMs = { ...DEFAULT_TIMEOUTS_MS, ...this.opts.timeoutsMs };
      let timer: ReturnType<typeof setTimeout> | undefined;

      const settle = (result: Result<Popcorn<Output>>) => {
        if (this.settleBoot === null) return;
        clearTimeout(timer);
        cleanup();
        if (!result.ok) {
          this.deinit();
        }
        if (result.ok) resolve(result.data);
        else reject(result.error);
      };
      this.settleBoot = settle;

      const startPhase = (timeoutMs: number) => {
        clearTimeout(timer);
        timer = setTimeout(() => {
          const error = err("timeout", { operation: "init", timeoutMs });
          settle({ ok: false, error });
        }, timeoutMs);
      };

      // Asset downloads have no timeout and rely on fetch/browser network
      // errors. Once assets are loaded, the VM phase covers module
      // instantiation and bridge readiness; the app phase covers the
      // entrypoint's application tree, which runs arbitrary user startup
      // code and can be much slower.
      const onBootMessage = (event: MessageEvent<unknown>) => {
        const data = readWorkerEvent(event.data);

        switch (data.type) {
          case "popcorn:boot-assets-ready":
            startPhase(timeoutsMs.boot);
            break;
          case "popcorn:boot-vm-ready":
            startPhase(timeoutsMs.appStartup);
            break;
          case "popcorn:boot-end":
            this.state = { status: "booted" };
            this.flushReadyWaiters();
            settle({ ok: true, data: this });
            break;
          case "popcorn:boot-fail": {
            const error = PopcornError.deserialize(data.payload);
            settle({ ok: false, error });
            break;
          }
          default:
            // user-level VM events are handled by the main worker listener.
            break;
        }
      };

      const cleanup = () => {
        this.settleBoot = null;
        this.vmWorker.removeEventListener("message", onBootMessage);
      };

      this.vmWorker.addEventListener("message", onBootMessage);
      toVm(
        this.vmWorker,
        {
          type: "popcorn:boot",
          payload: {
            ...this.opts.beam,
            maxMemoryBytes: this.maxMemoryBytes,
            ttySize: this.ttySize,
            noshell: this.opts.tty === undefined,
            extensionPort: this.assetsRelay?.port,
          },
        },
        this.assetsRelay ? [this.assetsRelay.port] : [],
      );
      try {
        this.setupDist();
      } catch (error) {
        // A transport that fails to set up fails the boot
        this.deinit({ reason: "error", data: String(error) });
      }
    });
  }

  /**
   * Queues terminal input.
   *
   * Encodes strings as UTF-8 and copies byte arrays. Does not append a newline.
   *
   * Throws `stdio:overflow` if the chunk exceeds the remaining 64 KiB queue capacity.
   * An overflow leaves the queue unchanged.
   */
  public writeStdin(chunk: string | Uint8Array): void {
    if (this.state.status === "closed") throw this.state.error;
    check(this.state.status === "booted");

    const bytes = toBytes(chunk);
    check(bytes.byteLength > 0);

    const attemptedBytes = this.io.stdin.reservedBytes + bytes.byteLength;
    if (attemptedBytes > STDIN_QUEUE_CAPACITY_BYTES) {
      const error = err("stdio:overflow", {
        capacityBytes: STDIN_QUEUE_CAPACITY_BYTES,
        attemptedBytes,
      });
      throw error;
    }

    this.io.stdin.reservedBytes = attemptedBytes;
    const event = { type: "popcorn:stdin", payload: { chunk: bytes } } as const;
    toVm(this.vmWorker, event, [bytes.buffer]);
  }

  /**
   * Sends new terminal dimensions to a booted VM.
   *
   * Each dimension must be between 1 and 65,535.
   *
   * Throws on failure.
   */
  public resizeTty(columns: number, rows: number): void {
    if (this.state.status === "closed") throw this.state.error;
    check(this.state.status === "booted");
    check(isValidTtySize({ columns, rows }));

    toVm(this.vmWorker, {
      type: "popcorn:tty-resize",
      payload: { columns, rows },
    });
  }

  /**
   * Sends a payload to a registered process name or a {@link Pid} from this VM boot.
   *
   * The process receives `{wasm, Payload}`.
   * A send timeout does not cancel delivery.
   * Uses the value conversions in {@link AnyValue}. An omitted, `null`, or `undefined` payload becomes an empty map.
   *
   * @returns Rejects on failure.
   *
   * @example
   * Send an Erlang `{ok, <<"value">>}` tuple to a registered `receiver` process.
   *
   * ```ts
   * await popcorn.send("receiver", tuple(atom("ok"), "value"));
   * ```
   *
   * @see {@link AnyValue}
   * @see {@link atom}
   * @see {@link tuple}
   *
   * @see {@link trySend} for a result instead of throwing on expected failures.
   */
  public async send(
    rawTarget: string | Pid,
    payload?: AnyValue,
  ): Promise<void> {
    unwrap(await this.trySend(rawTarget, payload));
  }

  /** See {@link send}. */
  public async trySend(
    rawTarget: string | Pid,
    payload?: AnyValue,
  ): Promise<Result<null>> {
    if (this.state.status !== "booted") {
      if (this.state.status === "closed") {
        return { ok: false, error: this.state.error };
      }
      return { ok: false, error: err("bridge:not-started", {}) };
    }

    return await this.sendBridge(rawTarget, payload);
  }

  private async sendBridge(
    rawTarget: string | Pid,
    payload?: AnyValue,
  ): Promise<Result<null>> {
    let target: BeamTarget;
    if (typeof rawTarget === "string" && rawTarget.length > 0) {
      target = { name: rawTarget };
    } else if (rawTarget instanceof this.Pid) {
      target = { pid: rawTarget.bytes };
    } else {
      return { ok: false, error: err("bridge:invalid-target", {}) };
    }

    const command = this.serializeMessage(target, payload ?? {});
    if (!command.ok) {
      return command;
    }

    const requestId = this.nextRequestId();
    const timeoutMs = { ...DEFAULT_TIMEOUTS_MS, ...this.opts.timeoutsMs }.send;

    return await new Promise<Result<null>>((resolve) => {
      const timer = setTimeout(() => {
        const wasMessageStale = this.pendingSends.delete(requestId);
        if (wasMessageStale) {
          resolve({
            ok: false,
            error: err("timeout", { operation: "send", timeoutMs }),
          });
        }
      }, timeoutMs);

      this.pendingSends.set(requestId, (result) => {
        clearTimeout(timer);
        resolve(result);
      });
      toVm(
        this.vmWorker,
        {
          type: "popcorn:send",
          payload: { id: requestId, message: command.data },
        },
        [command.data.etf.buffer],
      );
    });
  }

  /**
   * Registers a handler for BEAM message payloads.
   *
   * Messages with no handlers are lost. Startup messages can arrive before {@link boot} resolves.
   * VM errors and terminal output use the callbacks in {@link PopcornOpts}.
   *
   * @returns a function that removes the handler.
   */
  public onEvent(handler: (event: PopcornEvent) => void): () => void {
    this.eventHandlers.add(handler);
    return () => {
      this.eventHandlers.delete(handler);
    };
  }

  private setupDist(): void {
    const transport = this.opts.distribution;
    if (transport === undefined) return;

    const worker = this.vmWorker;
    const endpoint: DistEndpoint = Object.freeze({
      deliver: (event: DistConnectionEvent) => {
        const message = serializeSendPayload({ name: DIST_ROUTER }, event);
        // Send directly to worker, so that stale endpoint doesn't send to new worker
        if (message.ok) sendBridgeReply(worker, message.data);
      },
    });
    this.distHandler = transport(endpoint);
  }

  /**
   * Stops the worker and completes pending sends and calls with `vm:exited`.
   *
   * Releases tracked values and runs their cleanup callbacks.
   * Repeated calls have no effect.
   * Calling {@link boot} after deinit is deprecated, create
   * a new instance with {@link init} instead.
   */
  public deinit(reason: VmExitReason = { reason: "deinit" }): void {
    if (this.state.status === "closed") {
      return;
    }

    const error = err("vm:exited", reason);
    if (this.settleBoot !== null) {
      this.settleBoot({ ok: false, error });
      return;
    }

    this.state = { status: "closed", error };
    this.readyWaiters.length = 0;
    for (const resolve of this.pendingSends.values()) {
      resolve({ ok: false, error });
    }
    this.pendingSends.clear();
    for (const pending of this.pendingCalls.values()) {
      pending.settle({ ok: false, error });
    }
    this.pendingCalls.clear();
    this.clearTrackedValues();
    this.vmWorker.removeEventListener("message", this.onWorkerMessage);
    this.vmWorker.removeEventListener("error", this.onWorkerError);
    this.vmWorker.terminate();
    this.assetsRelay?.close();
    this.assetsRelay = undefined;
    try {
      this.handleNodeChange(null);
    } finally {
      this.distHandler = null;
    }
    // we keep onEvent() callbacks across reboots
  }

  private clearTrackedValues(): void {
    for (const entry of this.trackedValues.values()) {
      try {
        entry.cleanup?.();
      } catch {}
    }
    this.trackedValues.clear();
  }

  private emit(event: PopcornEvent): void {
    const popcorn = objectWithKeys(event, ["_popcorn"])?._popcorn;
    const envelope = objectWithKeys(popcorn, ["t", "payload"]);

    if (envelope !== null) {
      switch (envelope.t) {
        case "proxy": {
          const call = objectWithKeys(envelope, ["id"]);
          check(call !== null);
          this.completeCall(call.id as string, envelope.payload);
          return;
        }
        case "dist":
          this.emitDistEvent(envelope.payload as DistConnectionEvent);
          return;
        case "dist_node":
          this.handleNodeChange(envelope.payload as string | null);
          return;
        case "event":
          this.dispatchPageEvent(envelope);
          return;
        case "unsubscribe":
          check(envelope.payload instanceof AbortController);
          envelope.payload.abort();
          return;
        default:
          unreachable();
      }
    }

    if (this.eventHandlers.size === 0) {
      console.warn(
        `${LOG_PREFIX} Dropped message with no event handlers`,
        event,
      );
    }
    for (const handler of this.eventHandlers) {
      handler(event);
    }
  }

  private handleNodeChange(node: string | null): void {
    const previous = this.distNode;
    if (node === previous) return;
    this.distNode = node;
    if (previous !== null) {
      this.emitDistEvent({ type: "node_stopped", name: previous });
    }
    if (node !== null) {
      this.emitDistEvent({ type: "node_started", name: node });
    }
  }

  private emitDistEvent(event: DistNodeEvent | DistConnectionEvent): void {
    this.distHandler?.(event);
  }

  private dispatchPageEvent(envelope: Record<"payload", unknown>): void {
    const event = objectWithKeys(envelope, ["name", "target"]);
    check(typeof event?.name === "string");
    let target: EventTarget;
    try {
      target = this.eventTarget(event.target);
    } catch (error) {
      console.warn(`${LOG_PREFIX} Dropped the event ${event.name}:`, error);
      return;
    }
    target.dispatchEvent(
      new CustomEvent(event.name, { detail: envelope.payload }),
    );
  }

  private eventTarget(target: unknown): EventTarget {
    if (target === null || target === undefined) return this.events;
    if (target === "window") return window;
    if (target === "document") return document;
    if (typeof target === "string") {
      const element = document.querySelector(target);
      if (element === null) throw new Error(`No element matches ${target}`);
      return element;
    }
    if (isEventTarget(target)) return target;
    throw new Error("The target isn't an EventTarget");
  }

  private async handleRequest(request: VmRequest): Promise<void> {
    let reply: AnyValue;
    try {
      const value = await this.answer(this.reviveHandles(request.data));
      reply = { ok: true, value: value ?? null };
    } catch (error) {
      reply = { ok: false, error: String(error) };
    }
    this.sendReply(request.replyTo, reply);
  }

  private async answer(message: unknown): Promise<unknown> {
    const request = objectWithKeys(message, ["name", "args"]);
    switch (request?.name) {
      case "run_js":
        return await this.runJs(request.args);
      case "await_ready":
        await this.whenBooted();
        return true;
      case "subscribe": {
        const subscriber = objectWithKeys(request.args, [
          "name",
          "pid",
          "target",
        ]);
        return this.subscribe(
          subscriber?.name,
          subscriber?.pid,
          subscriber?.target,
        );
      }
      default:
        throw new Error(`Unknown request: ${String(request?.name)}`);
    }
  }

  private subscribe(name: unknown, pid: unknown, on: unknown): unknown {
    check(typeof name === "string" && pid instanceof this.Pid);
    const eventTarget = this.eventTarget(on);
    const target = { pid: pid.bytes };
    const subscription = new AbortController();
    const listener = (event: Event) => {
      const detail = (event as Partial<CustomEvent>).detail ?? null;
      const command = this.serializeMessage(target, { event: name, detail });
      if (!command.ok) {
        const message = `${LOG_PREFIX} Dropped the event ${name}:`;
        console.warn(message, command.error);
        return;
      }
      sendBridgeReply(this.vmWorker, command.data);
    };
    eventTarget.addEventListener(name, listener, {
      signal: subscription.signal,
    });
    return new this.TrackedValue(subscription, () => subscription.abort());
  }

  private completeCall(id: string, payload: unknown): void {
    const pending = this.pendingCalls.get(id);
    const lateReply = pending === undefined;
    if (lateReply) return;

    this.pendingCalls.delete(id);
    const reply = payload as ProxyReply;
    if (!reply.ok && reply.error.kind === "proxy") {
      pending.reject(new Error(`Proxy request failed: ${reply.error.reason}`));
      return;
    }
    pending.settle(this.parseCallReply(pending, payload));
  }

  private parseCallReply(
    pending: PendingCall,
    payload: unknown,
  ): Result<AnyValue> {
    const reply = payload as ProxyReply;
    if (reply.ok) return { ok: true, data: reply.value };

    switch (reply.error.kind) {
      case "noproc": {
        const rawTarget = pending.target;
        const isName = typeof rawTarget === "string";
        const target = isName ? rawTarget : "<pid>";
        return {
          ok: false,
          error: err("genserver:noproc", { target }),
        };
      }
      case "exit":
        return {
          ok: false,
          error: err("genserver:exit", { reason: reply.error.reason }),
        };
      case "unserializable":
        return { ok: false, error: err("genserver:unserializable", {}) };
      case "timeout":
        return {
          ok: false,
          error: err("timeout", {
            operation: "call",
            timeoutMs: pending.timeoutMs,
          }),
        };
      default:
        unreachable();
    }
  }

  /**
   * Calls a GenServer by registered name or {@link Pid} and waits for its reply.
   *
   * @param opts - `timeoutMs` defaults to 5 000 ms. `proxy` allows to select another registered proxy (see `Popcorn.Proxy`).
   * @returns A {@link Result} with the reply or a bridge, VM, timeout, or GenServer error.
   *
   * GenServer failures use `genserver:noproc`, `genserver:exit`, or `genserver:unserializable`.
   * A call timeout does not cancel server work.
   */
  public async tryCall(
    rawTarget: string | Pid,
    request?: AnyValue,
    opts?: CallOpts,
  ): Promise<Result<AnyValue>> {
    if (this.state.status !== "booted") {
      if (this.state.status === "closed") {
        return { ok: false, error: this.state.error };
      }
      return { ok: false, error: err("bridge:not-started", {}) };
    }

    return await this.callBridge(rawTarget, request, opts);
  }

  private async callBridge(
    rawTarget: string | Pid,
    request: AnyValue,
    opts?: CallOpts,
  ): Promise<Result<AnyValue>> {
    const timeoutMs = opts?.timeoutMs ?? DEFAULT_CALL_TIMEOUT_MS;
    check(isValidTimeoutMs(timeoutMs), INVALID_TIMEOUT_MSG);
    const proxy = opts?.proxy ?? DEFAULT_PROXY_NAME;
    const id = this.nextCallId();

    const result = new Promise<Result<AnyValue>>((resolve, reject) => {
      const timer = setTimeout(() => {
        const isUnresolved = this.pendingCalls.delete(id);
        if (isUnresolved) {
          resolve({
            ok: false,
            error: err("timeout", { operation: "call", timeoutMs }),
          });
        }
      }, timeoutMs);

      this.pendingCalls.set(id, {
        target: rawTarget,
        timeoutMs,
        settle: (settled) => {
          clearTimeout(timer);
          resolve(settled);
        },
        reject: (error) => {
          clearTimeout(timer);
          reject(error);
        },
      });
    });

    const sent = await this.sendBridge(proxy, {
      kind: "call",
      id,
      target: rawTarget,
      request: request,
      timeout_ms: timeoutMs,
    });

    if (!sent.ok) {
      const pending = this.pendingCalls.get(id);
      this.pendingCalls.delete(id);
      pending?.settle({ ok: false, error: sent.error });
    }

    return result;
  }

  /**
   * Sends a cast through the proxy.
   *
   * Success confirms delivery to the proxy
   * @see {@link tryCall}
   * @param opts - `proxy` allows to select another registered proxy.
   */
  public async tryCast(
    rawTarget: string | Pid,
    request?: AnyValue,
    opts?: { proxy?: string },
  ): Promise<Result<null>> {
    if (this.state.status !== "booted") {
      if (this.state.status === "closed") {
        return { ok: false, error: this.state.error };
      }
      return { ok: false, error: err("bridge:not-started", {}) };
    }

    return await this.castBridge(rawTarget, request, opts);
  }

  private async castBridge(
    rawTarget: string | Pid,
    request: AnyValue,
    opts?: { proxy?: string },
  ): Promise<Result<null>> {
    const proxy = opts?.proxy ?? DEFAULT_PROXY_NAME;
    return await this.sendBridge(proxy, {
      kind: "cast",
      target: rawTarget,
      request: request,
    });
  }

  private nextCallId(): string {
    this.callSeq += 1;
    return `call:${this.callSeq}`;
  }

  private async runJs(request: unknown): Promise<unknown> {
    const run = objectWithKeys(request, ["code", "args"]);
    check(typeof run?.code === "string");
    const fn = this.jsWithCurrentEnv(run.code);
    assertRunJsFn(fn);
    const actions: RunJsActions = {
      send: async (target, payload) => {
        unwrap(await this.sendBridge(target, payload));
      },
      call: async (target, payload, opts) =>
        unwrap(await this.callBridge(target, payload, opts)),
      cast: async (target, payload, opts) => {
        unwrap(await this.castBridge(target, payload, opts));
      },
      trySend: (target, payload) => this.sendBridge(target, payload),
      tryCall: (target, payload, opts) =>
        this.callBridge(target, payload, opts),
      tryCast: (target, payload, opts) =>
        this.castBridge(target, payload, opts),
      events: this.events,
    };
    try {
      return await fn(run.args, actions);
    } catch (error) {
      if (error instanceof Error) throw error;
      const misuse = new Error(
        `JS.run/3 must throw an Error instance. Received: ${String(error)}`,
      );
      reportError(misuse);
      throw misuse;
    }
  }

  private sendReply(replyTo: Uint8Array, payload: AnyValue): void {
    const target = { pid: replyTo };
    const command = this.serializeMessage(target, payload);
    if (command.ok) {
      sendBridgeReply(this.vmWorker, command.data);
      return;
    }

    const failure = serializeSendPayload(target, {
      ok: false,
      error: { unserializable: command.error.data.reason },
    });
    check(failure.ok);
    sendBridgeReply(this.vmWorker, failure.data);
  }

  private async whenBooted(): Promise<void> {
    if (this.state.status === "booted") return;
    check(this.state.status === "booting");
    await new Promise<void>((resolve) => this.readyWaiters.push(resolve));
  }

  private flushReadyWaiters(): void {
    for (const resolve of this.readyWaiters) resolve();
    this.readyWaiters.length = 0;
  }

  private jsWithCurrentEnv(code: string): unknown {
    const make = new Function(
      "TrackedValue",
      `"use strict"; return (${code});`,
    );
    return make(this.TrackedValue);
  }

  private reviveHandles(value: unknown): unknown {
    const marker = objectWithKeys(value, ["popcorn_value"]);
    if (marker !== null && Object.keys(marker).length === 1) {
      return this.reviveValueTag(marker.popcorn_value);
    }
    const key = trackedRefKey(value);
    if (key !== null) {
      const entry = this.trackedValues.get(key);
      check(entry !== undefined);
      return entry.value;
    }
    const pidToken = pidRefToken(value);
    if (pidToken !== null) {
      return new this.Pid(base64ToBytes(pidToken));
    }
    if (Array.isArray(value)) {
      return value.map((item) => this.reviveHandles(item));
    }
    const obj = objectWithKeys(value, []);
    if (obj !== null) {
      const entries = Object.entries(obj).map(([key, item]) => [
        key,
        this.reviveHandles(item),
      ]);
      return Object.fromEntries(entries);
    }
    return value;
  }

  private reviveValueTag(payload: unknown): unknown {
    check(Array.isArray(payload) && payload.length === 2);
    const [tag, data] = payload;
    switch (tag) {
      case "binary":
        check(typeof data === "string");
        return base64ToBytes(data);
      case "integer": {
        const integer = readInteger(data);
        const safe =
          integer >= BigInt(Number.MIN_SAFE_INTEGER) &&
          integer <= BigInt(Number.MAX_SAFE_INTEGER);
        if (safe) return Number(integer);
        return integer;
      }
      case "datetime": {
        const milliseconds = readInteger(data);
        const inRange =
          milliseconds >= -377705116800000n && milliseconds <= 253402300799999n;
        check(inRange);
        return new Date(Number(milliseconds));
      }
      case "set":
        check(Array.isArray(data));
        return new Set(data.map((item) => this.reviveHandles(item)));
      case "object": {
        check(Array.isArray(data));
        const entries: [string, unknown][] = [];
        for (const entry of data) {
          check(Array.isArray(entry) && entry.length === 2);
          const [key, value] = entry;
          check(typeof key === "string");
          entries.push([key, this.reviveHandles(value)]);
        }
        const object = Object.fromEntries(entries);
        check(Object.keys(object).length === entries.length);
        return object;
      }
      default:
        check(false, "unknown popcorn value tag");
    }
  }

  /** Maps pids and `TrackedValue`s during encoding, collecting handles into
   * `tracked` for the caller to register once encoding succeeds. */
  private handleMapper(tracked: PendingTracked[]): Mapper {
    return (value) => {
      if (value instanceof this.Pid) {
        return RawTerm.fromExternal(value.bytes);
      }
      if (value instanceof this.TrackedValue) {
        const key = (this.trackedKeySeq += 1);
        tracked.push({ key, value: value.value, cleanup: value.cleanup });
        return { [TRACKED_REF_KEY]: key };
      }
      return value;
    };
  }

  private serializeMessage(
    target: BeamTarget,
    payload: AnyValue,
  ): Result<BeamSendPayload, "bridge:unserializable"> {
    const tracked: PendingTracked[] = [];
    const command = serializeSendPayload(
      target,
      payload,
      this.handleMapper(tracked),
    );
    if (command.ok) {
      for (const { key, value, cleanup } of tracked) {
        this.trackedValues.set(key, { value, cleanup });
      }
    }
    return command;
  }

  private deleteTrackedValue(key: number): void {
    const entry = this.trackedValues.get(key);
    check(entry !== undefined);
    try {
      entry.cleanup?.();
    } finally {
      this.trackedValues.delete(key);
    }
  }

  private completeSend(payload: SendCompletionPayload): void {
    const resolve = this.pendingSends.get(payload.id) ?? null;

    const didTimeout = resolve === null;
    if (didTimeout) return;

    this.pendingSends.delete(payload.id);
    const result = payload.result;
    resolve(
      result.ok
        ? { ok: true, data: null }
        : { ok: false, error: PopcornError.deserialize(result.error) },
    );
  }

  private nextRequestId(): string {
    this.requestSeq += 1;
    return `send:${this.requestSeq}`;
  }

  private handleStdout(chunk: Uint8Array): void {
    this.output.stdout(chunk);
  }

  private handleStderr(chunk: Uint8Array): void {
    this.output.stderr(chunk);
  }

  private handleOtpError(payload: OtpErrorPayload): void {
    const onError = this.opts.onError ?? defaultOnError;
    onError(payload);

    check(this.state.status === "booting" || this.state.status === "booted");

    // if failed while booting, settle early
    const booting = this.state.status === "booting";
    if (booting) {
      check(this.settleBoot !== null);

      const error = err("vm:exited", exitReason(payload));
      this.settleBoot({ ok: false, error });
      return;
    }

    this.deinit(exitReason(payload));
  }
}

function sendBridgeReply(worker: Worker, message: BeamSendPayload): void {
  toVm(worker, { type: "popcorn:bridge-reply", payload: { message } }, [
    message.etf.buffer,
  ]);
}

function resolveMaxMemory(limits: MemoryLimits | undefined): number {
  const mobileLimit = parseMemorySize(limits?.mobile ?? "256M");
  const desktopLimit = parseMemorySize(limits?.desktop ?? "2G");
  const mobile = /Android|Mobile|iPad|iPhone|iPod/.test(navigator.userAgent);
  const ipad =
    /Macintosh/.test(navigator.userAgent) && navigator.maxTouchPoints > 1;
  return mobile || ipad ? mobileLimit : desktopLimit;
}

function isValidTimeoutMs(timeoutMs: number): boolean {
  return (
    Number.isInteger(timeoutMs) && timeoutMs >= 0 && timeoutMs <= MAX_TIMEOUT_MS
  );
}

function isValidTtySize({ columns, rows }: TtySize): boolean {
  const colInRange = 0 < columns && columns <= 0xffff;
  const rowInRange = 0 < rows && rows <= 0xffff;
  return colInRange && rowInRange;
}

function resolveOutputHandlers<Output extends TtyOutput>(
  opts: PopcornOpts<Output>,
  callbacks: Pick<PopcornOpts<Output>, "onStdout" | "onStderr">,
): OutputHandlers {
  type BytesHandler = (chunk: Uint8Array) => void;
  type TextHandler = (chunk: string) => void;

  if (opts.tty?.output === "bytes") {
    return {
      stdout: (chunk) =>
        (
          (callbacks.onStdout as BytesHandler | undefined) ??
          defaultOnStdoutBytes
        )(chunk),
      stderr: (chunk) =>
        (
          (callbacks.onStderr as BytesHandler | undefined) ??
          defaultOnStderrBytes
        )(chunk),
    };
  }

  const stdoutDecoder = new TextDecoder();
  const stderrDecoder = new TextDecoder();
  return {
    stdout: (chunk) =>
      decodeOutput(
        stdoutDecoder,
        (callbacks.onStdout as TextHandler | undefined) ?? defaultOnStdout,
        chunk,
      ),
    stderr: (chunk) =>
      decodeOutput(
        stderrDecoder,
        (callbacks.onStderr as TextHandler | undefined) ?? defaultOnStderr,
        chunk,
      ),
  };
}

function decodeOutput(
  decoder: TextDecoder,
  onOutput: (chunk: string) => void,
  chunk: Uint8Array,
): void {
  const output = decoder.decode(chunk, { stream: true });
  if (output.length > 0) onOutput(output);
}

function createIoState() {
  return {
    stdin: {
      reservedBytes: 0,
    },
  };
}

function toBytes(chunk: string | Uint8Array): Uint8Array {
  return typeof chunk === "string" ? UTF8.encode(chunk) : chunk.slice();
}

function exitReason(payload: OtpErrorPayload): VmExitReason {
  switch (payload.kind) {
    case "abort":
      return { reason: "abort", data: payload.data };
    case "error":
      return { reason: "error", data: payload.data };
    case "exit":
      return { reason: "exit", data: payload.data };
    default:
      return unreachable();
  }
}

function trackedRefKey(value: unknown): number | null {
  const marker = objectWithKeys(value, [TRACKED_REF_KEY]);
  const hasOnlyMarker = marker !== null && Object.keys(marker).length === 1;
  if (!hasOnlyMarker) {
    return null;
  }
  const key = marker[TRACKED_REF_KEY];
  check(typeof key === "number");
  return key;
}

function pidRefToken(value: unknown): string | null {
  const marker = objectWithKeys(value, [PID_REF_KEY]);
  const hasOnlyMarker = marker !== null && Object.keys(marker).length === 1;
  if (!hasOnlyMarker) {
    return null;
  }
  const token = marker[PID_REF_KEY];
  check(typeof token === "string");
  return token;
}

// https://developer.mozilla.org/en-US/docs/Web/JavaScript/Reference/Global_Objects/eval#direct_and_indirect_eval
function indirectEval(code: string): unknown {
  return (0, eval)(code);
}

function canEval(): boolean {
  try {
    indirectEval("0");
    return true;
  } catch {
    return false;
  }
}

function defaultOnStdout(chunk: string): void {
  console.log(`${LOG_PREFIX} stdout:`, chunk);
}

function defaultOnStderr(chunk: string): void {
  console.error(`${LOG_PREFIX} stderr:`, chunk);
}

function defaultOnStdoutBytes(chunk: Uint8Array): void {
  console.log(`${LOG_PREFIX} stdout:`, chunk);
}

function defaultOnStderrBytes(chunk: Uint8Array): void {
  console.error(`${LOG_PREFIX} stderr:`, chunk);
}

function defaultOnError(payload: OtpErrorPayload): void {
  switch (payload.kind) {
    case "abort":
      console.error(`${LOG_PREFIX} abort:`, payload.data);
      return;
    case "error":
      console.error(`${LOG_PREFIX} error:`, payload.data);
      return;
    case "exit":
      console.info(`${LOG_PREFIX} exit:`, payload.data);
      return;
    default:
      unreachable();
  }
}

function readInteger(value: unknown): bigint {
  check(typeof value === "string");
  check(/^-?(0|[1-9][0-9]*)$/.test(value));
  return BigInt(value);
}
