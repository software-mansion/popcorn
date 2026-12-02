import { assert, evalOpts, expect, test } from "./helpers";

type Emitted = { n: number; called: string };

test.describe("events", () => {
  test("the VM emits events to the instance's listeners, with tracked values", async ({
    otp,
    page,
  }) => {
    const boot = await otp.tryBoot(
      evalOpts(`
        true = register(e2e_emitter, self()),
        ok = wasm:send(#{ready => true}),
        receive {wasm, <<"go">>} -> ok end,
        {ok, F} = 'Elixir.Popcorn.JS':run(<<"() => new TrackedValue(() => 'called')">>, #{}),
        ok = 'Elixir.Popcorn.JS':emit(<<"e2e:emitted">>, #{n => 1, f => F}),
        ok = wasm:send(#{emitted => true}),
        receive stop -> ok end.
      `),
    );
    assert(boot.ok);
    await otp.waitForEvent("ready");

    const events = await otp.eventTarget();
    await events.evaluate((target) => {
      target.addEventListener("e2e:emitted", (event) => {
        const { detail } = event as CustomEvent<{ n: number; f: () => string }>;
        (globalThis as { emitted?: Emitted }).emitted = {
          n: detail.n,
          called: detail.f(),
        };
      });
    });
    await page.evaluate(() => {
      addEventListener("e2e:emitted", () => {
        (globalThis as { onWindow?: boolean }).onWindow = true;
      });
    });
    assert((await otp.trySend("e2e_emitter", "go")).ok);
    await otp.waitForEvent("emitted");

    expect(
      await page.evaluate(() => ({
        emitted: (globalThis as { emitted?: Emitted }).emitted,
        onWindow: (globalThis as { onWindow?: boolean }).onWindow ?? false,
      })),
    ).toEqual({ emitted: { n: 1, called: "called" }, onWindow: false });
    // Rather than to onEvent handlers
    expect([...otp.events]).toEqual([{ ready: true }, { emitted: true }]);
  });

  test("a listener gets the VM's events while the VM boots", async ({
    otp,
  }) => {
    const boot = await otp.tryBoot({
      beam: { env: { POPCORN_STARTUP_EVENT: "emit" } },
    });
    assert(boot.ok);

    expect(await otp.waitForEvent("startup_echo")).toEqual({
      startup_echo: { echo: "booting" },
    });
  });

  test("the VM subscribes to the instance's events", async ({ otp, page }) => {
    const boot = await otp.tryBoot(
      evalOpts(`
        ok = 'Elixir.Popcorn.JS':subscribe(<<"e2e:clicked">>),
        % Once, still
        ok = 'Elixir.Popcorn.JS':subscribe(<<"e2e:clicked">>),
        ok = wasm:send(#{subscribed => true}),
        Details = [receive {wasm, #{<<"event">> := <<"e2e:clicked">>, <<"detail">> := D}} -> D
                   after 10000 -> timeout end || _ <- [1, 2]],
        ok = wasm:send(#{clicked => Details}),
        receive stop -> ok end.
      `),
    );
    assert(boot.ok);
    await otp.waitForEvent("subscribed");

    // Not the instance's
    await page.evaluate(() => {
      dispatchEvent(new CustomEvent("e2e:clicked", { detail: "window" }));
    });
    const events = await otp.eventTarget();
    await events.evaluate((target) => {
      target.dispatchEvent(new CustomEvent("e2e:clicked", { detail: { id: 1 } }));
      // Like the browser's own events
      target.dispatchEvent(new Event("e2e:clicked"));
    });
    expect(await otp.waitForEvent("clicked")).toEqual({
      clicked: [{ id: 1 }, null],
    });
  });

  test("the VM emits and subscribes to other targets", async ({
    otp,
    page,
  }) => {
    await page.evaluate(() => {
      const element = document.createElement("div");
      element.id = "e2e-target";
      document.body.append(element);
      document.addEventListener("e2e:emitted", (event) => {
        (globalThis as { onDocument?: unknown }).onDocument = (
          event as CustomEvent
        ).detail;
      });
    });

    const boot = await otp.tryBoot(
      evalOpts(`
        JS = 'Elixir.Popcorn.JS',
        {ok, Element} = JS:run(<<"() => new TrackedValue(document.querySelector('#e2e-target'))">>, #{}),
        {ok, NotTarget} = JS:run(<<"() => new TrackedValue({})">>, #{}),
        ok = JS:subscribe(<<"e2e:window">>, [{target, <<"window">>}]),
        ok = JS:subscribe(<<"e2e:selected">>, [{target, <<"#e2e-target">>}]),
        ok = JS:subscribe(<<"e2e:tracked">>, [{target, Element}]),
        {error, {js, Missing}} = JS:subscribe(<<"e2e:missing">>, [{target, <<"#e2e-missing">>}]),
        {error, {js, Invalid}} = JS:subscribe(<<"e2e:invalid">>, [{target, NotTarget}]),
        ok = JS:emit(<<"e2e:emitted">>, 1, [{target, <<"document">>}]),
        ok = wasm:send(#{subscribed => #{missing => Missing, invalid => Invalid}}),
        Events = [receive {wasm, #{<<"event">> := E}} -> E after 10000 -> timeout end
                  || _ <- [1, 2, 3]],
        ok = wasm:send(#{received => Events}),
        receive stop -> ok end.
      `),
    );
    assert(boot.ok);
    expect(await otp.waitForEvent("subscribed")).toEqual({
      subscribed: {
        missing: "Error: No element matches #e2e-missing",
        invalid: "Error: The target isn't an EventTarget",
      },
    });
    expect(
      await page.evaluate(
        () => (globalThis as { onDocument?: unknown }).onDocument,
      ),
    ).toBe(1);

    await page.evaluate(() => {
      const element = document.querySelector("#e2e-target");
      dispatchEvent(new CustomEvent("e2e:window"));
      element?.dispatchEvent(new CustomEvent("e2e:selected"));
      element?.dispatchEvent(new CustomEvent("e2e:tracked"));
    });
    expect(await otp.waitForEvent("received")).toEqual({
      received: ["e2e:window", "e2e:selected", "e2e:tracked"],
    });
  });

  test("the page listens to an event for each of the VM's subscribers", async ({
    otp,
    page,
  }) => {
    // Counts the listeners of e2e:counted, which aborting removes too
    await page.evaluate(() => {
      type Listening = { listener: unknown; signal?: AbortSignal };
      let listening: Listening[] = [];
      const proto = EventTarget.prototype;
      const add = proto.addEventListener;
      const remove = proto.removeEventListener;
      proto.addEventListener = function (type, listener, options) {
        if (type === "e2e:counted") {
          const signal = typeof options === "object" ? options.signal : undefined;
          listening.push({ listener, signal });
        }
        add.call(this, type, listener, options);
      };
      proto.removeEventListener = function (type, listener, options) {
        if (type === "e2e:counted") {
          listening = listening.filter((entry) => entry.listener !== listener);
        }
        remove.call(this, type, listener, options);
      };
      (globalThis as { listeners?: () => number }).listeners = () =>
        listening.filter(({ signal }) => signal?.aborted !== true).length;
    });

    const boot = await otp.tryBoot(
      evalOpts(`
        Listeners = fun() ->
          {ok, N} = 'Elixir.Popcorn.JS':run(<<"() => globalThis.listeners()">>, #{}),
          N
        end,
        % Until there are N listeners: the page learns that a process exited
        % from its subscription's cleanup, after the process is gone
        Until = fun Until(N, Tries) ->
          case Listeners() of
            N -> N;
            _Other when Tries > 0 -> timer:sleep(20), Until(N, Tries - 1);
            Other -> Other
          end
        end,
        Name = <<"e2e:counted">>,
        Parent = self(),
        {Other, Ref} = spawn_monitor(fun() ->
          ok = 'Elixir.Popcorn.JS':subscribe(Name),
          Parent ! subscribed,
          receive stop -> ok end
        end),
        receive subscribed -> ok end,
        ok = 'Elixir.Popcorn.JS':subscribe(Name),
        Both = Listeners(),
        exit(Other, kill),
        receive {'DOWN', Ref, process, Other, killed} -> ok end,
        Remaining = Until(1, 100),
        ok = 'Elixir.Popcorn.JS':unsubscribe(Name),
        None = Listeners(),
        ok = 'Elixir.Popcorn.JS':subscribe(Name),
        Again = Listeners(),
        ok = wasm:send(#{counts => [Both, Remaining, None, Again]}),
        receive stop -> ok end.
      `),
    );
    assert(boot.ok);
    expect(await otp.waitForEvent("counts")).toEqual({ counts: [2, 1, 0, 1] });

    // And none once the VM stops
    await otp.deinit();
    expect(
      await page.evaluate(() =>
        (globalThis as unknown as { listeners: () => number }).listeners(),
      ),
    ).toBe(0);
  });

  test("unsubscribing ends a subscription", async ({ otp }) => {
    const boot = await otp.tryBoot(
      evalOpts(`
        ok = 'Elixir.Popcorn.JS':subscribe(<<"e2e:ping">>),
        ok = 'Elixir.Popcorn.JS':subscribe(<<"e2e:pong">>),
        ok = 'Elixir.Popcorn.JS':unsubscribe(<<"e2e:ping">>),
        {ok, _} = 'Elixir.Popcorn.JS':run(<<"(_args, {events}) => {
          events.dispatchEvent(new CustomEvent('e2e:ping'));
          events.dispatchEvent(new CustomEvent('e2e:pong'));
        }">>, #{}),
        First = receive {wasm, #{<<"event">> := Event}} -> Event after 10000 -> timeout end,
        ok = wasm:send(#{first => First}),
        receive stop -> ok end.
      `),
    );
    assert(boot.ok);

    // Ping's listener would have sent first
    expect(await otp.waitForEvent("first")).toEqual({ first: "e2e:pong" });
  });
});
