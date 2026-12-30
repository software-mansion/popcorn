// Reports the example's failures to Sentry, once docker/popbook.Dockerfile has
// set a DSN in index.html: the shell page's JavaScript errors, the VMs that
// boot or don't, or crash, the WebSockets of Livebook's page whose socket
// processes in Livebook's VM failed, and the browsers that can't run the demo.
//
// Notebooks run their code in VMs of their own, and their outputs' JavaScript
// in frames of their own, so their errors aren't the shell page's. A notebook's
// code can crash its VM, like when it runs out of memory, and set the VM's
// message, so a notebook's VM's crash says only what failed, see exitReason.
// The reports carry no code, output or VMs' messages: Sentry gets no
// breadcrumbs, as the console has the VMs' output and fetch() the notebooks'
// HTTP requests, and no pages' queries, like /import?url=…

const SDK = {
  src: "https://browser.sentry-cdn.com/10.74.0/bundle.min.js",
  integrity:
    "sha384-ekhFYbUiD5vrs1pT5Kty50wAgPsq9eoEDo+hUVl7VahsXkikMcPAq0W0HCoTjGTY",
};

// The VMs' workers, like /out/otp/vm/beam.emu.<hash>.mjs, whose errors the
// browser passes to the page without their stacks when a VM crashes. The
// crashes are reported by reportVmCrash instead.
const VM_WORKERS = /\/out\/(worker|otp\/vm\/beam\.emu\.[0-9a-f]+)\.mjs/;

const NAMES = { livebook: "Livebook's VM", notebook: "A notebook's VM" };

const setting = (name) =>
  document.querySelector(`meta[name="sentry-${name}"]`)?.content || undefined;

let sentry = null;

export function startSentry() {
  const dsn = setting("dsn");
  if (!dsn) return;
  sentry = new Promise((resolve, reject) => {
    const script = Object.assign(document.createElement("script"), {
      src: SDK.src,
      integrity: SDK.integrity,
      crossOrigin: "anonymous",
    });
    script.addEventListener("load", () => resolve(init(window.Sentry, dsn)));
    script.addEventListener("error", () =>
      reject(new Error("Sentry's SDK didn't load")),
    );
    document.head.append(script);
  }).catch((error) => console.warn(`[shell] ${error.message}`));
}

function init(Sentry, dsn) {
  Sentry.init({
    dsn,
    environment: setting("environment") || "development",
    release: setting("release"),
    sendDefaultPii: false,
    integrations: (defaults) =>
      defaults.filter(({ name }) => name !== "Breadcrumbs"),
    initialScope: { tags: { app: "popbook" } },
    beforeSend: scrub,
  });
  return Sentry;
}

function scrub(event, hint) {
  const frames = (event.exception?.values ?? []).flatMap(
    ({ stacktrace }) => stacktrace?.frames ?? [],
  );
  if (frames.some(({ filename }) => VM_WORKERS.test(filename ?? "")))
    return null;
  // The calls to a VM that has exited, which reportVmCrash reports
  if (hint?.originalException?.t === "vm:exited") return null;
  // The errors of code that something in the browser, like an extension, runs
  // in the page or its workers, from blob: URLs, which none of the page's code
  // runs from
  const files = frames.flatMap(({ filename }) => (filename ? [filename] : []));
  if (files.length > 0 && files.every((file) => file.startsWith("blob:"))) {
    event.tags = { ...event.tags, source: "injected" };
  }
  for (const frame of frames)
    if (frame.filename) frame.filename = withoutQuery(frame.filename);
  if (event.request) {
    if (event.request.url) event.request.url = withoutQuery(event.request.url);
    delete event.request.headers?.Referer;
  }
  return event;
}

function withoutQuery(url) {
  return url.replace(/[?#].*/, "");
}

// A VM's boot, against which to count its failures, with how long it took,
// and whether its files loaded only the second time, see reportBootRetry
export function reportBoot(vm, ms, { retried = false } = {}) {
  report((Sentry) =>
    Sentry.captureMessage(`${NAMES[vm]} booted`, {
      level: "info",
      tags: { vm, ...(retried && { retried: "yes" }) },
      contexts: { boot: { ms: Math.round(ms), retried } },
    }),
  );
}

// The VM's allocator's message when the VM runs out of memory, see
// erl_alloc.c, like: eheap_alloc: Cannot allocate 1234 bytes of memory (of
// type "heap").
const VM_OUT_OF_MEMORY =
  /^\w+: Cannot (re)?allocate \d+ bytes of memory \(of type "\w+"\)\.$/;

// A VM thread's error, the browser's, like "Uncaught RuntimeError: memory
// access out of bounds", or "RangeError: Out of memory" when it runs out of
// memory, or Popcorn's, without one, see its beam.ts
const THREAD_ERROR =
  /^((Uncaught )?[A-Z]\w*Error: |A VM thread's worker failed$)/;
const THREAD_OUT_OF_MEMORY = /out of memory|allocation failed/i;

// What a VM's exit says, by its kind, and whether it ran out of memory: an
// abort's message, Emscripten's, or an error's, the VM's or its thread's. The
// VM's own can hold its processes' data, so only its start is reported, and
// a notebook's code can set it, like with :erlang.halt("…"), so a notebook's
// VM's isn't, unless the VM ran out of memory.
function exitReason(vm, kind, data) {
  if (kind === "abort") return { reason: String(data).slice(0, 200) };
  if (kind !== "error") return {};
  const message = String(data).trim();
  if (VM_OUT_OF_MEMORY.test(message))
    return { reason: message, outOfMemory: true };
  if (THREAD_ERROR.test(message)) {
    return {
      reason: message.slice(0, 200),
      outOfMemory: THREAD_OUT_OF_MEMORY.test(message),
    };
  }
  if (vm === "notebook") return {};
  return { reason: message.split("(")[0].trim().slice(0, 100) };
}

// A VM's exit after it booted, from Popcorn's onError, unless it's a normal
// one. A notebook's VM's are warnings, as its code can make it run out of
// memory.
export function reportVmCrash(vm, { kind, data }) {
  if (kind === "exit" && data === 0) return;
  const { reason, outOfMemory = false } = exitReason(vm, kind, data);
  const what = outOfMemory
    ? "ran out of memory"
    : {
        abort: "aborted",
        error: "exited with an error",
        exit: `exited with status ${data}`,
      }[kind];
  report((Sentry) =>
    Sentry.captureMessage(`${NAMES[vm]} ${what}`, {
      level: vm === "livebook" ? "fatal" : "warning",
      tags: { vm, exit: kind, ...(reason && { exit_reason: reason }) },
      contexts: {
        vm: { kind, reason, status: kind === "exit" ? data : undefined },
      },
    }),
  );
}

// A PopcornError from Popcorn.init, by its tag, with its details and tags. It's
// before the VM runs any notebook's code, so its message, whole unlike a
// crash's, can't hold any data of the notebooks: it's the VM's, like "Cannot
// allocate … bytes of memory (of type "heap")", or the browser's, like
// "WebAssembly is not defined" or "Failed to load wasm: '…': Load failed".
// It's a tag too, for Sentry's breakdown of an issue's events.
function bootError(error) {
  const tag = error?.t ?? error?.name ?? "unknown";
  const message = (text) =>
    text === undefined ? undefined : String(text).trim().slice(0, 200);
  let details = {};
  if (tag === "timeout") details = error.data;
  else if (tag === "vm:exited") {
    const { reason, data } = error.data;
    details =
      reason === "exit"
        ? { reason, status: data }
        : { reason, message: message(data) };
  } else if (tag === "asset:load")
    details = { ...error.data, message: message(error.message) };
  else details = { message: message(error?.message ?? error) };
  return {
    tag,
    details,
    tags: {
      boot: tag,
      ...(details.message && { boot_error: details.message }),
    },
  };
}

// A VM's failure to boot, also after its files loaded once more, see
// reportBootRetry
export function reportBootFailure(vm, error, { retried = false } = {}) {
  const { tag, details, tags } = bootError(error);
  report((Sentry) =>
    Sentry.captureMessage(`${NAMES[vm]} didn't boot: ${tag}`, {
      level: "error",
      tags: { vm, ...tags, ...(retried && { retried: "yes" }) },
      contexts: { boot: { ...details, retried } },
    }),
  );
}

// A VM's files that didn't load, usually as the connection dropped, which then
// load once more. The boot or the failure to boot that follows is tagged as
// retried, so that Sentry counts how often that helps.
export function reportBootRetry(vm, error) {
  const { details, tags } = bootError(error);
  report((Sentry) =>
    Sentry.captureMessage(`${NAMES[vm]}'s files didn't load, retrying`, {
      level: "warning",
      tags: { vm, ...tags },
      contexts: { boot: details },
    }),
  );
}

// A notebook's VM that didn't boot after Livebook had stopped waiting for it,
// and whether that's as its runtime was disconnected
export function reportRuntimeGone(details) {
  report((Sentry) =>
    Sentry.captureMessage(
      "A notebook's VM didn't boot after Livebook stopped waiting for it",
      {
        level: "warning",
        tags: { vm: "notebook" },
        contexts: { runtime: details },
      },
    ),
  );
}

// The WebSockets of Livebook's page, see index.html, by their paths, like
// /live/websocket, with their ages and close codes

// A socket process that was gone without closing its socket, so that the page
// would have only learned it at Phoenix's heartbeat timeout
export function reportSocketGone(socket) {
  report((Sentry) =>
    Sentry.captureMessage(
      "A WebSocket's socket process was gone without closing it",
      {
        level: "error",
        tags: { socket: socket.socket },
        contexts: { socket },
      },
    ),
  );
}

// A socket's handler that raised in Livebook's VM, which logs the error
export function reportSocketCrash(socket) {
  report((Sentry) =>
    Sentry.captureMessage("A WebSocket's handler crashed in Livebook's VM", {
      level: "error",
      tags: { socket: socket.socket },
      contexts: { socket },
    }),
  );
}

// A browser that lacks APIs that the demo needs, like Service Workers in apps'
// built-in browsers or in Apple's Lockdown Mode, or WebAssembly with
// JavaScript optimization turned off, so that the demo doesn't start
export function reportUnsupported(missing) {
  report((Sentry) =>
    Sentry.captureMessage(`Unsupported browser: no ${missing.join(" or ")}`, {
      level: "warning",
      tags: { unsupported: missing.join(", ") },
    }),
  );
}

function report(send) {
  sentry?.then((Sentry) => Sentry && send(Sentry));
}
