import {
  Popcorn,
  PopcornError,
  extensionSharedState,
  type Extension,
  type ExtensionContext,
  type ExtensionSharedState,
} from "@swmansion/popcorn";
import { popcorn as vite } from "@swmansion/popcorn/vite";
import { popcorn as rollup } from "@swmansion/popcorn/rollup";
import { popcorn as esbuild } from "@swmansion/popcorn/esbuild";

export const initialize: typeof Popcorn.init = Popcorn.init;
export const ErrorClass = PopcornError;
export const plugins = [
  vite({ rootDir: "." }),
  rollup({ rootDir: "." }),
  esbuild({ rootDir: "." }),
];
export const logExtension: Extension = {
  onMessage: (message) => console.log(message),
  onStop: () => {},
};
export const idleExtension: Extension = {};
export const echoExtension = (
  _args: unknown,
  { send, config }: ExtensionContext,
): Extension => ({
  onMessage: (message) => void send("echo", { message, config }),
});
Popcorn.init({ extensions: { config: { greeting: "hi" } } });
export const cluster: ExtensionSharedState = extensionSharedState();
export const relay: number = cluster.get("relay", () => 1);
export const clusterOptions: unknown = extensionSharedState({
  size: 2,
}).options;
Popcorn.init({ extensions: { popcorn_dist: { cluster } } });

// @ts-expect-error PopcornError is a constructor.
export const invalidError: symbol = PopcornError;
// @ts-expect-error Initialization options must be recognized.
Popcorn.init({ unknownOption: 123 });
// @ts-expect-error Vite requires a project directory.
vite({});
// @ts-expect-error Rollup requires a project directory.
rollup({});
// @ts-expect-error esbuild requires a project directory.
esbuild({});
// @ts-expect-error A shared state's value comes from a function.
cluster.get("relay", 1);
