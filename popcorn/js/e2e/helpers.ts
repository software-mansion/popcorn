import assert from "node:assert/strict";
import { randomUUID } from "node:crypto";
import {
  expect,
  test as base,
  type JSHandle,
  type Page,
} from "@playwright/test";
import type {
  atom,
  ExtensionSharedState,
  Popcorn,
  PopcornOpts,
  PopcornEvent,
  OtpErrorPayload,
  Pid,
  PopcornError,
  SerializedError,
  extensionSharedState,
  tuple,
} from "@swmansion/popcorn";

// A transport of popcorn_dist, the extension of popcorn_extensions, which
// PopcornExtensions.Distribution describes
type DistConnectionEvent =
  | { type: "connect"; connection: string; to: string }
  | { type: "message"; connection: string; data: Uint8Array }
  | { type: "disconnect"; connection: string };
type DistNodeEvent = { type: "node_started" | "node_stopped"; name: string };
type DistEndpoint = { deliver: (event: DistConnectionEvent) => void };
type DistTransport = (
  event: DistNodeEvent | DistConnectionEvent,
  endpoint: DistEndpoint,
) => void;

declare global {
  // eslint-disable-next-line @typescript-eslint/consistent-type-definitions
  interface Window {
    Popcorn: typeof Popcorn;
    popcorn: {
      atom: typeof atom;
      extensionSharedState: typeof extensionSharedState;
      tuple: typeof tuple;
    };
    distTransports?: Map<string, DistTransport>;
    distClusters?: Map<string, ExtensionSharedState>;
  }
}

/** The e2e page's transport for the distribution, as functions can't be
 * passed to it: the relay of popcorn_dist's cluster, a shared state that the
 * page keeps by the `cluster` option's name, a MessageChannel between two
 * instances, as a custom transport would, or none */
export type DistTransportName = "relay" | "channel" | "none";
type InitOptions = PopcornOpts & {
  transport?: DistTransportName;
  cluster?: string;
};
type BootResult = Result<null>;
type CallOptions = { timeoutMs?: number };
type EventWaiter = (event: PopcornEvent) => void;
export type OtpFactory = (id?: string) => Promise<OtpHandle>;
type Otp = {
  id: string;
  events: PopcornEvent[];
  errors: OtpErrorPayload[];
  waitForError(): Promise<OtpErrorPayload>;
  tryBoot(options: InitOptions): Promise<BootResult>;
  trySend(target: string | Pid, payload?: unknown): Promise<BootResult>;
  tryCall(
    target: string | Pid,
    request?: unknown,
    options?: CallOptions,
  ): Promise<Result<unknown>>;
  tryCast(target: string | Pid, request?: unknown): Promise<BootResult>;
  waitForEvent(name: string): Promise<PopcornEvent>;
  eventValue(name: string): unknown;
  deinit(): void;
};

export type Result<T> =
  { ok: true; data: T } | { ok: false; error: SerializedError };

export { assert, expect };

export function evalOpts(code: string): PopcornOpts {
  return {
    beam: {
      extraArgs: ["-eval", trimLeft(code)],
    },
  };
}

export const test = base.extend<Fixtures>({
  page: async ({ page }, use) => {
    await page.goto("/");
    await page.waitForFunction(() => window.Popcorn !== undefined);
    await use(page);
  },
  createOtp: async ({ page }, use) => {
    const handles = new Set<OtpHandle>();
    const createOtp = async (id = randomOtpId()) => {
      const otp = await OtpHandle.create(page, id);
      handles.add(otp);
      return otp;
    };

    await use(createOtp);
    await Promise.all(Array.from(handles, (otp) => otp.dispose()));
  },
  otp: async ({ createOtp }, use) => {
    const otp = await createOtp();
    await use(otp);
  },
});

export class OtpHandle {
  public readonly events = new Set<PopcornEvent>();
  public readonly errors: OtpErrorPayload[] = [];
  public readonly tryCall = async (
    target: string | JSHandle<Pid>,
    request?: unknown,
    options?: CallOptions,
  ): Promise<Result<unknown>> =>
    await this.otp.evaluate(
      (otp, args) => otp.tryCall(args.target, args.request, args.options),
      { target, request, options },
    );
  public readonly tryCast = async (
    target: string | JSHandle<Pid>,
    request?: unknown,
  ): Promise<BootResult> =>
    await this.otp.evaluate(
      (otp, args) => otp.tryCast(args.target, args.request),
      { target, request },
    );
  private otpHandle: JSHandle<Otp> | null;

  private constructor(
    public readonly id: string,
    otp: JSHandle<Otp>,
  ) {
    this.otpHandle = otp;
  }

  public static async create(page: Page, id: string): Promise<OtpHandle> {
    const otp = await page.evaluateHandle(createOtp, id);
    return new OtpHandle(id, otp);
  }

  public async tryBoot(options: InitOptions): Promise<BootResult> {
    const result = await this.otp.evaluate(
      (otp, initOptions) => otp.tryBoot(initOptions),
      options,
    );
    await this.syncState();
    return result;
  }

  public async trySend(
    target: string | JSHandle<Pid>,
    payload?: unknown,
  ): Promise<BootResult> {
    const result = await this.otp.evaluate(
      (otp, args) => otp.trySend(args.target, args.payload),
      { target, payload },
    );
    await this.syncState();
    return result;
  }

  public async waitForEvent(name: string): Promise<PopcornEvent> {
    const event = await this.otp.evaluate(
      (otp, eventName) => otp.waitForEvent(eventName),
      name,
    );
    await this.syncState();
    return event;
  }

  public async waitForError(): Promise<OtpErrorPayload> {
    const error = await this.otp.evaluate((otp) => otp.waitForError());
    await this.syncState();
    return error;
  }

  public async eventValueHandle<T>(name: string): Promise<JSHandle<T>> {
    await this.waitForEvent(name);
    return await this.otp.evaluateHandle(
      (otp, eventName) => otp.eventValue(eventName) as T,
      name,
    );
  }

  public async deinit(): Promise<void> {
    await this.otp.evaluate((otp) => otp.deinit());
  }

  public async dispose(): Promise<void> {
    const otp = this.otpHandle;
    this.otpHandle = null;

    if (otp === null) return;
    await otp.evaluate((browserOtp) => browserOtp.deinit());
    await otp.dispose();
  }

  private get otp(): JSHandle<Otp> {
    assert(this.otpHandle !== null, "OTP has been disposed");
    return this.otpHandle;
  }

  private async syncState(): Promise<void> {
    const { events, errors } = await this.otp.evaluate((otp) => ({
      events: otp.events,
      errors: otp.errors,
    }));
    this.errors.splice(0, this.errors.length, ...errors);
    this.events.clear();
    for (const event of events) {
      this.events.add(event);
    }
  }
}

function createOtp(id: string): Otp {
  function logOtpError(logPrefix: string, payload: OtpErrorPayload): void {
    switch (payload.kind) {
      case "abort":
        console.error(`${logPrefix} abort:`, payload.data);
        return;
      case "error":
        console.error(`${logPrefix} error:`, payload.data);
        return;
      case "exit":
        console.info(`${logPrefix} exit:`, payload.data);
        return;
    }
  }

  function check(condition: boolean, message: string): asserts condition {
    if (!condition) throw new Error(message);
  }

  // The page has one channel, which its two instances share
  function sharedChannelTransport(): DistTransport {
    window.distTransports ??= new Map();
    let transport = window.distTransports.get("channel");
    if (transport === undefined) {
      transport = channelTransport();
      window.distTransports.set("channel", transport);
    }
    return transport;
  }

  function sharedCluster(name: string): ExtensionSharedState {
    window.distClusters ??= new Map();
    let cluster = window.distClusters.get(name);
    if (cluster === undefined) {
      cluster = window.popcorn.extensionSharedState();
      window.distClusters.set(name, cluster);
    }
    return cluster;
  }

  function distConfig(
    transport: DistTransportName,
    cluster: string,
  ): Record<string, unknown> {
    switch (transport) {
      case "relay":
        return { popcorn_dist: { cluster: sharedCluster(cluster) } };
      case "channel":
        return { popcorn_dist: { transport: sharedChannelTransport() } };
      case "none":
        return {};
    }
  }

  // Carries the connection events of two instances over a MessageChannel.
  // When an instance shuts down, the other one learns it when its ticks stop.
  function channelTransport(): DistTransport {
    const { port1, port2 } = new MessageChannel();
    const free = [port1, port2];
    // Each instance's end of the channel, which it takes with its first event,
    // as its node starts
    const ports = new Map<DistEndpoint, MessagePort>();
    return (event, endpoint) => {
      let port = ports.get(endpoint);
      if (port === undefined) {
        port = free.shift();
        check(port !== undefined, "A channel connects two instances");
        port.onmessage = (message: MessageEvent<DistConnectionEvent>) => {
          endpoint.deliver(message.data);
        };
        ports.set(endpoint, port);
      }
      if (event.type !== "node_started" && event.type !== "node_stopped") {
        port.postMessage(event);
      }
    };
  }

  function hasKey(
    value: unknown,
    key: string,
  ): value is Record<string, unknown> {
    return (
      typeof value === "object" && value !== null && Object.hasOwn(value, key)
    );
  }

  class Otp {
    public readonly id = id;
    public readonly events: PopcornEvent[] = [];
    public readonly errors: OtpErrorPayload[] = [];
    public readonly tryCall = async (
      target: string | Pid,
      request?: unknown,
      options?: CallOptions,
    ): Promise<Result<unknown>> => {
      const result = await this.popcorn.tryCall(target, request, options);
      if (result.ok) return result;
      return { ok: false, error: result.error.serialize() };
    };
    public readonly tryCast = async (
      target: string | Pid,
      request?: unknown,
    ): Promise<BootResult> => {
      const result = await this.popcorn.tryCast(target, request);
      if (result.ok) return result;
      return { ok: false, error: result.error.serialize() };
    };

    private popcornHandle: Popcorn | null = null;
    private errorWaiter: ((error: OtpErrorPayload) => void) | null = null;
    private readonly eventWaiters = new Map<string, Array<EventWaiter>>();

    public async tryBoot(options: InitOptions): Promise<BootResult> {
      check(this.popcornHandle === null, "OTP is already booted");

      this.popcornHandle = new window.Popcorn(this.withLogHandlers(options));
      this.popcornHandle.onEvent((event) => {
        this.recordEvent(event);
      });

      try {
        await this.popcornHandle.boot();
        return { ok: true, data: null };
      } catch (error) {
        check(
          error instanceof Error && "serialize" in error,
          "Expected PopcornError",
        );
        const result: BootResult = {
          ok: false,
          error: (error as PopcornError).serialize(),
        };
        this.deinit();
        return result;
      }
    }

    public async trySend(
      target: string | Pid,
      payload?: unknown,
    ): Promise<BootResult> {
      const result = await this.popcorn.trySend(target, payload);
      if (result.ok) return { ok: true, data: null };
      return { ok: false, error: result.error.serialize() };
    }

    public async waitForEvent(name: string): Promise<PopcornEvent> {
      const event = this.findEvent(name);
      if (event !== null) return event;

      return await new Promise<PopcornEvent>((resolve) => {
        const waiters = this.eventWaiters.get(name) ?? [];
        waiters.push(resolve);
        this.eventWaiters.set(name, waiters);
      });
    }

    public async waitForError(): Promise<OtpErrorPayload> {
      if (this.errors.length > 0) {
        return this.errors[0];
      }
      check(this.errorWaiter === null, "Already waiting for an error");
      return await new Promise<OtpErrorPayload>((resolve) => {
        this.errorWaiter = resolve;
      });
    }

    public eventValue(name: string): unknown {
      const event = this.findEvent(name);
      check(event !== null, `Missing event: ${name}`);
      check(hasKey(event, name), `Missing event value: ${name}`);
      return event[name];
    }

    public deinit(): void {
      const popcorn = this.popcornHandle;
      this.popcornHandle = null;
      popcorn?.deinit();
    }

    private get popcorn() {
      const popcorn = this.popcornHandle;
      check(popcorn !== null, "Popcorn has not been booted");
      return popcorn;
    }

    private get logPrefix(): string {
      return `[Popcorn-${this.id}]`;
    }

    private withLogHandlers(options: InitOptions): PopcornOpts {
      const { transport, cluster, ...popcornOptions } = options;
      return {
        ...popcornOptions,
        extensions: {
          ...popcornOptions.extensions,
          ...distConfig(transport ?? "none", cluster ?? "default"),
        },
        onStdout: (text) => console.log(`${this.logPrefix} stdout:`, text),
        onStderr: (text) => console.error(`${this.logPrefix} stderr:`, text),
        onError: (event) => {
          this.errors.push(event);
          this.errorWaiter?.(event);
          this.errorWaiter = null;
          logOtpError(this.logPrefix, event);
        },
      };
    }

    private recordEvent(event: PopcornEvent): void {
      this.events.push(event);

      for (const [name, waiters] of this.eventWaiters) {
        if (hasKey(event, name)) {
          this.eventWaiters.delete(name);
          for (const resolve of waiters) {
            resolve(event);
          }
        }
      }
    }

    private findEvent(name: string): PopcornEvent | null {
      return this.events.find((event) => hasKey(event, name)) ?? null;
    }
  }

  return new Otp();
}

type Fixtures = {
  createOtp: OtpFactory;
  otp: OtpHandle;
};

function randomOtpId(): string {
  return `otp-${randomUUID().slice(0, 8)}`;
}

export function trimLeft(text: string): string {
  const leadingBlanks = /^(?:[ \t]*\n)+/;
  const trailingBlanks = /(?:\n[ \t]*)+$/;
  const trimmedText = text
    .replace(leadingBlanks, "")
    .replace(trailingBlanks, "");
  const lines = trimmedText.split("\n");
  const nonBlank = lines.filter((line) => line.trim() !== "");
  assert(nonBlank.length > 0);

  const indents = nonBlank.map((line) => {
    const trimmedLine = line.trimStart();
    return line.length - trimmedLine.length;
  });
  const indentN = Math.min(...indents);

  const trimmedLines = lines.map((line) => line.slice(indentN));
  return trimmedLines.join("\n");
}
