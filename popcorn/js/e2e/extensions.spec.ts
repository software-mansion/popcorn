import { assert, evalOpts, expect, test } from "./helpers";

// Registers the extension `echo`, which sends #{reply_to => Name, echo => Message}
// back to Name as #{echo => Message}
const REGISTER_ECHO = `
  ok = 'Elixir.Popcorn.JS':register_extension(echo, <<"(_args, {send}) => ({
    onMessage: ({reply_to, echo}) => send(reply_to, {echo}),
    onStop: () => { globalThis.echoStopped = true; },
  })">>),
`;

test.describe("extensions", () => {
  test("an extension gets the VM's messages to it, and sends to the VM", async ({
    otp,
  }) => {
    const boot = await otp.tryBoot(
      evalOpts(`
        true = register(extension_test, self()),
        ${REGISTER_ECHO}
        ok = 'Elixir.Popcorn.JS':send_extension(echo, #{reply_to => extension_test, echo => <<"hello">>}),
        Echo = receive {wasm, Message} -> Message after 10000 -> timeout end,
        ok = wasm:send(#{echoed => Echo}),
        receive stop -> ok end.
      `),
    );
    assert(boot.ok);

    expect(await otp.waitForEvent("echoed")).toEqual({
      echoed: { echo: "hello" },
    });
    // Rather than to onEvent handlers
    expect([...otp.events]).toEqual([{ echoed: { echo: "hello" } }]);
  });

  test("an extension works while the VM boots", async ({ otp }) => {
    const boot = await otp.tryBoot({
      beam: { env: { POPCORN_STARTUP_EVENT: "extension" } },
    });
    assert(boot.ok);

    expect(await otp.waitForEvent("startup_echo")).toEqual({
      startup_echo: { echo: "booting" },
    });
  });

  test("an extension gets the tracked values in the VM's messages", async ({
    otp,
  }) => {
    const boot = await otp.tryBoot(
      evalOpts(`
        true = register(extension_test, self()),
        {ok, Greet} = 'Elixir.Popcorn.JS':run(<<"() => new TrackedValue((name) => 'Hello, ' + name)">>, #{}),
        ok = 'Elixir.Popcorn.JS':register_extension(greeter, <<"(_args, {send}) => ({
          onMessage: ({reply_to, greet, name}) => send(reply_to, {greeting: greet(name)}),
        })">>),
        ok = 'Elixir.Popcorn.JS':send_extension(greeter, #{reply_to => extension_test, greet => Greet, name => <<"Popcorn">>}),
        Greeting = receive {wasm, Message} -> Message after 10000 -> timeout end,
        ok = wasm:send(#{greeted => Greeting}),
        receive stop -> ok end.
      `),
    );
    assert(boot.ok);

    expect(await otp.waitForEvent("greeted")).toEqual({
      greeted: { greeting: "Hello, Popcorn" },
    });
  });

  test("an extension stops with the VM", async ({ otp, page }) => {
    const stopped = async () =>
      await page.evaluate(
        () => (globalThis as { echoStopped?: boolean }).echoStopped ?? false,
      );
    const boot = await otp.tryBoot(
      evalOpts(`
        ${REGISTER_ECHO}
        ok = wasm:send(#{registered => true}),
        receive stop -> ok end.
      `),
    );
    assert(boot.ok);
    await otp.waitForEvent("registered");
    expect(await stopped()).toBe(false);

    await otp.deinit();
    expect(await stopped()).toBe(true);
  });

  test("an extension that registers with a name replaces and stops the one before", async ({
    otp,
  }) => {
    const boot = await otp.tryBoot(
      evalOpts(`
        true = register(extension_test, self()),
        Register = fun(Tag) ->
          ok = 'Elixir.Popcorn.JS':register_extension(echo, <<"({tag}, {send}) => ({
            onMessage: ({reply_to}) => send(reply_to, {tag}),
            onStop: () => (globalThis.stopped ??= []).push(tag),
          })">>, #{tag => Tag})
        end,
        Register(<<"first">>),
        Register(<<"second">>),
        ok = 'Elixir.Popcorn.JS':send_extension(echo, #{reply_to => extension_test}),
        Tag = receive {wasm, #{<<"tag">> := T}} -> T after 10000 -> timeout end,
        {ok, Stopped} = 'Elixir.Popcorn.JS':run(<<"() => globalThis.stopped">>, #{}),
        ok = wasm:send(#{replaced => #{tag => Tag, stopped => Stopped}}),
        receive stop -> ok end.
      `),
    );
    assert(boot.ok);

    expect(await otp.waitForEvent("replaced")).toEqual({
      replaced: { tag: "second", stopped: ["first"] },
    });
  });

  test("an extension that fails to register leaves the one before", async ({
    otp,
  }) => {
    const boot = await otp.tryBoot(
      evalOpts(`
        true = register(extension_test, self()),
        ${REGISTER_ECHO}
        Errors = [try 'Elixir.Popcorn.JS':register_extension(echo, Code) of
                      ok -> registered
                  catch
                      error:#{'__struct__' := 'Elixir.Popcorn.JS.Error', reason := {js, Reason}} ->
                          Reason
                  end || Code <- [<<"() => { throw new Error('failed'); }">>,
                                  <<"() => null">>,
                                  <<"async () => ({})">>,
                                  <<"({})">>]],
        ok = 'Elixir.Popcorn.JS':send_extension(echo, #{reply_to => extension_test, echo => <<"still">>}),
        Echo = receive {wasm, Message} -> Message after 10000 -> timeout end,
        ok = wasm:send(#{failed => #{errors => Errors, echo => Echo}}),
        receive stop -> ok end.
      `),
    );
    assert(boot.ok);

    expect(await otp.waitForEvent("failed")).toEqual({
      failed: {
        errors: [
          "Error: failed",
          "Error: An extension's function must return the extension, an object",
          "Error: An extension's function must return the extension rather than a promise",
          "Error: An extension's code must be a function that returns the extension",
        ],
        echo: { echo: "still" },
      },
    });
  });

  test("the VM's messages to an extension that isn't registered are dropped", async ({
    otp,
  }) => {
    const boot = await otp.tryBoot(
      evalOpts(`
        ok = 'Elixir.Popcorn.JS':send_extension(missing, lost),
        ok = wasm:send(#{after_drop => true}),
        receive stop -> ok end.
      `),
    );
    assert(boot.ok);

    expect(await otp.waitForEvent("after_drop")).toEqual({ after_drop: true });
    expect([...otp.events]).toEqual([{ after_drop: true }]);
  });

  test("an extension gets the page's configuration for it", async ({ otp }) => {
    const boot = await otp.tryBoot({
      ...evalOpts(`
        true = register(extension_test, self()),
        Configs = [begin
                     ok = 'Elixir.Popcorn.JS':register_extension(Name, <<"({name}, {send, config}) => ({
                       onMessage: ({reply_to}) => send(reply_to, {[name]: config ?? null}),
                     })">>, #{name => Name}),
                     ok = 'Elixir.Popcorn.JS':send_extension(Name, #{reply_to => extension_test}),
                     receive {wasm, Config} -> Config after 10000 -> timeout end
                   end || Name <- [configured, unconfigured, <<"toString">>]],
        ok = wasm:send(#{configs => Configs}),
        receive stop -> ok end.
      `),
      extensions: { configured: { greeting: "hi" } },
    });
    assert(boot.ok);

    // Rather than what the configuration's prototype has
    expect(await otp.waitForEvent("configs")).toEqual({
      configs: [
        { configured: { greeting: "hi" } },
        { unconfigured: null },
        { toString: null },
      ],
    });
  });

  test("an instance whose VM registered an extension can't restart", async ({
    page,
  }) => {
    const code = `
      ok = 'Elixir.Popcorn.JS':register_extension(echo, <<"() => ({})">>),
      ok = wasm:send(#{registered => true}).
    `;
    const restart = await page.evaluate(async (code) => {
      const popcorn = new window.Popcorn({ beam: { extraArgs: ["-eval", code] } });
      const registered = new Promise<void>((resolve) => {
        popcorn.onEvent(() => resolve());
      });
      await popcorn.boot();
      await registered;
      popcorn.deinit();
      try {
        await popcorn.boot();
        return "restarted";
      } catch (error) {
        return String(error);
      }
    }, code);

    expect(restart).toContain(
      "An instance whose VM registered extensions can't restart",
    );
  });
});
