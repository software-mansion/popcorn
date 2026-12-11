// What the shell page reports to Sentry, with a DSN that the tests set in the
// page, and the requests to Sentry routed to them. In a context of their own,
// as routing requests disables the HTTP cache, which livebook.spec.js checks.
import { expect, test } from "@playwright/test";

test.describe.configure({ mode: "serial" });

const DSN = "https://public@sentry.invalid/1";

let context;
let page;
let app;
// The events that the page sent to Sentry
const events = [];

test.beforeAll(async ({ browser }, testInfo) => {
  const { baseURL, viewport } = testInfo.project.use;
  context = await browser.newContext({ baseURL, viewport });
  await context.route(
    (url) => url.pathname === "/",
    async (route) => {
      const response = await route.fetch();
      const body = (await response.text()).replace(
        'name="sentry-dsn" content=""',
        `name="sentry-dsn" content="${DSN}"`,
      );
      await route.fulfill({ response, body });
    },
  );
  await context.route("https://sentry.invalid/**", async (route) => {
    events.push(...eventsOf(route.request().postData() ?? ""));
    await route.fulfill({ status: 200, body: "{}" });
  });
  page = await context.newPage();
  app = page.frameLocator("#livebook");
});

test.afterAll(async () => {
  await context?.close();
});

// An envelope's events: after its header, each item has a header and a payload
function eventsOf(envelope) {
  const lines = envelope.split("\n");
  const found = [];
  for (let i = 1; i + 1 < lines.length; i += 2) {
    if (JSON.parse(lines[i]).type === "event")
      found.push(JSON.parse(lines[i + 1]));
  }
  return found;
}

const reports = (message) =>
  events.filter((event) => event.message === message);

const cell = () => app.locator("[data-el-cell][data-type='code']").last();
const sessionFrame = () =>
  page.frames().find((frame) => frame.url().includes("/sessions/"));

// Evaluates the code in the notebook's last code cell, like a person, see
// livebook.spec.js
async function run(code) {
  await cell().locator(".cm-content").click();
  await page.keyboard.press("ControlOrMeta+A");
  await page.keyboard.type(code);
  await page.waitForTimeout(500);
  await page.keyboard.press("ControlOrMeta+Enter");
}

// Phoenix's heartbeats, until Livebook's page has a socket other than the
// given one
async function reconnect(session, conn) {
  await expect
    .poll(
      () =>
        session.evaluate((conn) => {
          const socket = window.liveSocket.getSocket();
          if (socket.conn === window[conn]) socket.sendHeartbeat();
          return socket.conn !== window[conn] && socket.isConnected();
        }, conn),
      { message: "the page reconnected", timeout: 20_000 },
    )
    .toBe(true);
}

test("the VMs' boots are reported", async () => {
  await page.goto("/");
  await page.waitForFunction(() => window.livebookStarted, null, {
    timeout: 180_000,
  });
  // Once Livebook's page has connected, and rendered its layout, as the
  // button has a hidden copy
  await expect(app.locator(".phx-connected").first()).toBeVisible();
  const newNotebook = app
    .getByText("New notebook")
    .filter({ visible: true })
    .first();
  await expect(newNotebook).toBeVisible();
  await newNotebook.click();
  await run("1 + 1");
  await expect(
    cell()
      .locator("[data-el-outputs-container]")
      .getByText("2")
      .filter({ visible: true })
      .first(),
  ).toBeVisible({ timeout: 120_000 });

  await expect.poll(() => reports("Livebook's VM booted").length).toBe(1);
  await expect.poll(() => reports("A notebook's VM booted").length).toBe(1);
});

// Killed from the notebook's VM, with no close event, see livebook.spec.js
test("a socket process gone without closing its socket is reported", async () => {
  const session = sessionFrame();
  await session.evaluate(() => {
    window.killedConn = window.liveSocket.getSocket().conn;
  });
  await run(
    `livebook = Enum.find(Node.list(:hidden), &String.starts_with?(Atom.to_string(&1), "livebook_"))\n` +
      `for pid <- :erpc.call(livebook, Process, :list, []), ` +
      `{:current_function, {LivebookWasm.Plug.Socket, _, _}} <- [:erpc.call(livebook, Process, :info, [pid, :current_function])], ` +
      `do: Process.exit(pid, :kill)`,
  );
  await reconnect(session, "killedConn");

  const message = "A WebSocket's socket process was gone without closing it";
  await expect
    .poll(() => reports(message).map((event) => event.tags.socket), {
      timeout: 15_000,
    })
    .toContain("/live/websocket");
  const [report] = reports(message);
  expect(report.level).toBe("error");
  expect(report.contexts.socket.ageMs).toBeGreaterThan(0);
});

// A frame that Phoenix's socket can't decode raises in its handler
test("a socket handler that crashes is reported", async () => {
  const session = sessionFrame();
  await session.evaluate(() => {
    window.crashedConn = window.liveSocket.getSocket().conn;
    window.crashedConn.send("{");
  });
  await reconnect(session, "crashedConn");

  const message = "A WebSocket's handler crashed in Livebook's VM";
  await expect.poll(() => reports(message).length).toBe(1);
  const [report] = reports(message);
  expect(report.level).toBe("error");
  expect(report.tags.socket).toBe("/live/websocket");
  expect(report.contexts.socket.code).toBe(1011);
});

// As with JavaScript optimization turned off, see livebook.spec.js
test("a browser that lacks WebAssembly is reported as unsupported", async () => {
  const unsupported = await context.newPage();
  await unsupported.addInitScript(() => delete globalThis.WebAssembly);
  try {
    await unsupported.goto("/");
    const message = "Unsupported browser: no WebAssembly";
    await expect.poll(() => reports(message).length).toBe(1);
    const [report] = reports(message);
    expect(report.level).toBe("warning");
    expect(report.tags.unsupported).toBe("WebAssembly");
  } finally {
    await unsupported.close();
  }
});

// A VM that fails to boot, with the error's message: the VM exits, as an
// application that fails to start does, here kernel with an invalid setting,
// or the browser fails to download the VM's WebAssembly module
for (const [tag, fail, error] of [
  [
    "vm:exited",
    (page) =>
      page.route(
        (url) => url.pathname === "/",
        async (route) => {
          const response = await route.fetch();
          const page = await response.text();
          const args = `extraArgs: ["-livebook_wasm_base_path", base]`;
          expect(page).toContain(args);
          const body = page
            .replace(
              'name="sentry-dsn" content=""',
              `name="sentry-dsn" content="${DSN}"`,
            )
            .replace(
              args,
              args.replace("]", `, "-kernel", "logger_level", "bogus"]`),
            );
          await route.fulfill({ response, body });
        },
      ),
    "Kernel pid terminated (application_controller)",
  ],
  [
    "worker:load",
    (page) => page.route("**/out/otp/vm/*.wasm", (route) => route.abort()),
    "Failed to fetch",
  ],
]) {
  test(`a VM that doesn't boot is reported with its error's message: ${tag}`, async () => {
    const failing = await context.newPage();
    await fail(failing);
    try {
      await failing.goto("/");
      const message = `Livebook's VM didn't boot: ${tag}`;
      await expect.poll(() => reports(message).length).toBe(1);
      const [report] = reports(message);
      expect(report.level).toBe("error");
      expect(report.contexts.boot.message).toContain(error);
      expect(report.tags.boot_error).toBe(report.contexts.boot.message);
    } finally {
      await failing.close();
    }
  });
}

test("nothing else is reported as an error", async () => {
  const expected = [
    "A WebSocket's socket process was gone without closing it",
    "A WebSocket's handler crashed in Livebook's VM",
    "Livebook's VM didn't boot: vm:exited",
    "Livebook's VM didn't boot: worker:load",
  ];
  const errors = events
    .filter((event) => ["error", "fatal"].includes(event.level))
    .map((event) => event.message ?? event.exception?.values?.[0]?.value);
  expect(errors.filter((error) => !expected.includes(error))).toEqual([]);
});
