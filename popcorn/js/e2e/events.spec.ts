import { assert, evalOpts, expect, test } from "./helpers";

type Emitted = { n: number; called: string };

test.describe("events", () => {
  test("the VM emits events to the page's listeners, with tracked values", async ({
    otp,
    page,
  }) => {
    await page.evaluate(() => {
      addEventListener("e2e:emitted", (event) => {
        const { detail } = event as CustomEvent<{ n: number; f: () => string }>;
        (globalThis as { emitted?: Emitted }).emitted = {
          n: detail.n,
          called: detail.f(),
        };
      });
    });

    const boot = await otp.tryBoot(
      evalOpts(`
        {ok, F} = 'Elixir.Popcorn.JS':run(<<"() => new TrackedValue(() => 'called')">>, #{}),
        ok = 'Elixir.Popcorn.JS':emit(<<"e2e:emitted">>, #{n => 1, f => F}),
        ok = wasm:send(#{emitted => true}),
        receive stop -> ok end.
      `),
    );
    assert(boot.ok);
    await otp.waitForEvent("emitted");

    expect(
      await page.evaluate(
        () => (globalThis as { emitted?: Emitted }).emitted,
      ),
    ).toEqual({ n: 1, called: "called" });
    // Rather than to onEvent handlers
    expect([...otp.events]).toEqual([{ emitted: true }]);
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

  test("the VM subscribes to the page's events", async ({ otp, page }) => {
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

    await page.evaluate(() => {
      dispatchEvent(new CustomEvent("e2e:clicked", { detail: { id: 1 } }));
      // Like the browser's own events
      dispatchEvent(new Event("e2e:clicked"));
    });
    expect(await otp.waitForEvent("clicked")).toEqual({
      clicked: [{ id: 1 }, null],
    });
  });

  test("the page listens to an event for each of the VM's subscribers", async ({
    otp,
    page,
  }) => {
    // Counts the page's listeners of e2e:counted, which aborting removes too
    await page.evaluate(() => {
      type Listening = { listener: unknown; signal?: AbortSignal };
      const scope = globalThis as unknown as {
        addEventListener: (...args: unknown[]) => void;
        removeEventListener: (...args: unknown[]) => void;
        listeners?: () => number;
      };
      let listening: Listening[] = [];
      const add = scope.addEventListener.bind(globalThis);
      const remove = scope.removeEventListener.bind(globalThis);
      scope.addEventListener = (...args) => {
        const [type, listener, options] = args as [
          string,
          unknown,
          { signal?: AbortSignal } | undefined,
        ];
        if (type === "e2e:counted") {
          listening.push({ listener, signal: options?.signal });
        }
        add(...args);
      };
      scope.removeEventListener = (...args) => {
        if (args[0] === "e2e:counted") {
          listening = listening.filter(({ listener }) => listener !== args[1]);
        }
        remove(...args);
      };
      scope.listeners = () =>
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
        {ok, _} = 'Elixir.Popcorn.JS':run(<<"() => {
          dispatchEvent(new CustomEvent('e2e:ping'));
          dispatchEvent(new CustomEvent('e2e:pong'));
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
