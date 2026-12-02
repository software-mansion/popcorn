import type { AnyValue, Extension } from "./types";
import { check } from "./utils";

const LOG_PREFIX = "[Popcorn]";

export class Extensions {
  private readonly registered = new Map<string, Extension>();
  private registeredAny = false;

  public get used(): boolean {
    return this.registeredAny;
  }

  /** Registers what `create` returns. */
  public register(name: unknown, create: () => unknown): void {
    check(
      typeof name === "string" && name.length > 0,
      "An extension's name must be a non-empty string",
    );
    const extension = create();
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
