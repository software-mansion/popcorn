import type { AnyValue, Extension, ExtensionSharedState } from "./types";
import { check } from "./utils";

const LOG_PREFIX = "[Popcorn]";

export class Extensions {
  private readonly registered = new Map<string, Extension>();
  private readonly configs: ReadonlyMap<string, unknown>;
  private registeredAny = false;

  public constructor(configs: Readonly<Record<string, unknown>> = {}) {
    this.configs = new Map(Object.entries(configs));
  }

  public get used(): boolean {
    return this.registeredAny;
  }

  /** Registers what `create` returns from the extension's configuration. */
  public register(name: unknown, create: (config: unknown) => unknown): void {
    check(
      typeof name === "string" && name.length > 0,
      "An extension's name must be a non-empty string",
    );
    const extension = create(this.configs.get(name));
    check(
      typeof extension === "object" && extension !== null,
      "An extension's function must return the extension, an object",
    );
    check(
      typeof (extension as { then?: unknown }).then !== "function",
      "An extension's function must return the extension rather than a promise",
    );

    this.registeredAny = true;
    const previous = this.registered.get(name);
    this.registered.set(name, extension);
    if (previous !== undefined) stop(name, previous);
  }

  public deliver(name: string, message: AnyValue): void {
    const extension = this.registered.get(name);
    if (extension?.onMessage === undefined) {
      console.warn(
        `${LOG_PREFIX} Dropped message for extension ${name}, which isn't registered or receives none`,
        message,
      );
      return;
    }
    try {
      extension.onMessage(message);
    } catch (error) {
      console.error(
        `${LOG_PREFIX} Extension ${name} failed to receive a message:`,
        error,
      );
    }
  }

  public stop(): void {
    const registered = [...this.registered];
    this.registered.clear();
    for (const [name, extension] of registered) stop(name, extension);
  }
}

function stop(name: string, extension: Extension): void {
  try {
    extension.onStop?.();
  } catch (error) {
    console.error(`${LOG_PREFIX} Extension ${name} failed to stop:`, error);
  }
}

/**
 * Creates an {@link ExtensionSharedState}, for the page to pass to the
 * extensions of several instances in their configuration. `options` are the
 * settings that are the same for all of them, which the extension reads as the
 * state's `options`.
 *
 * @example
 * ```ts
 * const cluster = extensionSharedState();
 * const node = (name: string) =>
 *   Popcorn.init({
 *     extensions: { popcorn_dist: { cluster } },
 *     beam: { extraArgs: ["-name", name, "-setcookie", "secret"] },
 *   });
 * const a = await node("a@popcorn");
 * const b = await node("b@popcorn");
 * ```
 */
export function extensionSharedState(
  options?: unknown,
): ExtensionSharedState {
  const values = new Map<string, unknown>();
  return Object.freeze({
    options,
    get<T>(key: string, create: () => T): T {
      if (!values.has(key)) values.set(key, create());
      return values.get(key) as T;
    },
  });
}
