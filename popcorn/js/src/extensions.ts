import type { AnyValue, Extension, ExtensionContext } from "./types";
import { check } from "./utils";

const LOG_PREFIX = "[Popcorn]";

type Registration = { readonly extension: Extension };

export class Extensions {
  private readonly registered = new Map<string, Registration>();
  private registeredAny = false;

  public constructor(
    private readonly send: (name: string, message: AnyValue) => void,
  ) {}

  public get used(): boolean {
    return this.registeredAny;
  }

  public register(
    name: unknown,
    extension: unknown,
    configs: Readonly<Record<string, unknown>> = {},
  ): ExtensionContext {
    check(
      typeof name === "string" && name.length > 0,
      "An extension's name must be a non-empty string",
    );
    check(
      typeof extension === "object" && extension !== null,
      "An extension must be an object",
    );

    this.registeredAny = true;
    const registration: Registration = { extension };
    const previous = this.registered.get(name);
    this.registered.set(name, registration);
    if (previous !== undefined) stop(name, previous.extension);

    return Object.freeze({
      send: (target: string, message: AnyValue) => {
        if (this.registered.get(name) === registration) {
          this.send(target, message);
        }
      },
      config: Object.hasOwn(configs, name) ? configs[name] : undefined,
    });
  }

  public deliver(name: string, message: AnyValue): void {
    const extension = this.registered.get(name)?.extension;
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
    for (const [name, { extension }] of registered) stop(name, extension);
  }
}

function stop(name: string, extension: Extension): void {
  try {
    extension.onStop?.();
  } catch (error) {
    console.error(`${LOG_PREFIX} Extension ${name} failed to stop:`, error);
  }
}
