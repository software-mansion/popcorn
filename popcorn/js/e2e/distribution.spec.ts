import {
  assert,
  expect,
  test,
  type DistTransportName,
  type OtpFactory,
} from "./helpers";

// Popcorn's VM uses the popcorn_dist carrier, from the package that the
// fixture depends on, so kernel starts distribution's processes, like rex,
// which serves rpc calls. The nodes share a cookie, and by default a cluster.
const distOpts = (
  code: string,
  transport: DistTransportName = "relay",
  cluster?: string,
) => ({
  beam: { extraArgs: ["-setcookie", "popcorn", "-eval", code.trim()] },
  transport,
  cluster,
});

// Registers distribution's extension, becomes the node and runs the rest of the
// code, which receives the test's messages
const node = (name: string, code: string) => `
  true = register(dist_test, self()),
  ok = 'Elixir.PopcornExtensions.Distribution':register(),
  {ok, _} = net_kernel:start('${name}', #{name_domain => longnames}),
  ${code}
`;

// a connects to b, exchanges messages with it, then sees it disconnect
async function connectAndDisconnect(
  createOtp: OtpFactory,
  transport: DistTransportName,
): Promise<void> {
  const [a, b] = await Promise.all([createOtp(), createOtp()]);

  const bootB = await b.tryBoot(
    distOpts(
      node(
        "b@popcorn",
        `
        Echo = spawn(fun Loop() ->
                         receive {From, Msg} -> From ! {echo, node(), Msg}, Loop() end
                     end),
        true = register(echo, Echo),
        ok = wasm:send(#{node_started => node()}),
        receive {wasm, <<"disconnect">>} -> ok end,
        true = erlang:disconnect_node('a@popcorn'),
        receive stop -> ok end.
        `,
      ),
      transport,
    ),
  );
  assert(bootB.ok);

  const bootA = await a.tryBoot(
    distOpts(
      node(
        "a@popcorn",
        `
        ok = wasm:send(#{node_started => node()}),
        receive {wasm, <<"connect">>} -> ok end,
        true = net_kernel:connect_node('b@popcorn'),
        ok = net_kernel:monitor_nodes(true),
        {echo, 'b@popcorn'} ! {self(), hello},
        Echo = receive {echo, From, Msg} -> [From, Msg] after 10000 -> timeout end,
        Rpc = rpc:call('b@popcorn', erlang, node, []),
        ok = wasm:send(#{connected => #{nodes => nodes(), echo => Echo, rpc => Rpc}}),
        Down = receive {nodedown, Node} -> Node after 10000 -> timeout end,
        ok = wasm:send(#{down => #{node => Down, nodes => nodes()}}),
        receive stop -> ok end.
        `,
      ),
      transport,
    ),
  );
  assert(bootA.ok);

  expect(await a.waitForEvent("node_started")).toEqual({
    node_started: "a@popcorn",
  });
  expect(await b.waitForEvent("node_started")).toEqual({
    node_started: "b@popcorn",
  });

  assert((await a.trySend("dist_test", "connect")).ok);
  expect(await a.waitForEvent("connected")).toEqual({
    connected: {
      nodes: ["b@popcorn"],
      echo: ["b@popcorn", "hello"],
      rpc: "b@popcorn",
    },
  });

  assert((await b.trySend("dist_test", "disconnect")).ok);
  expect(await a.waitForEvent("down")).toEqual({
    down: { node: "b@popcorn", nodes: [] },
  });
}

test.describe("distribution", () => {
  test("two instances in one page", async ({ createOtp }) => {
    await connectAndDisconnect(createOtp, "relay");
  });

  test("two instances through a custom transport", async ({ createOtp }) => {
    await connectAndDisconnect(createOtp, "channel");
  });

  // Rather than when the connection setup times out, after 7 seconds
  test("the relay refuses missing nodes at once", async ({ otp }) => {
    const boot = await otp.tryBoot(
      distOpts(
        node(
          "a@popcorn",
          `
          Started = erlang:monotonic_time(millisecond),
          Connected = net_kernel:connect_node('c@popcorn'),
          Ms = erlang:monotonic_time(millisecond) - Started,
          ok = wasm:send(#{missing => #{connected => Connected, fast => Ms < 3000}}),
          receive stop -> ok end.
          `,
        ),
      ),
    );
    assert(boot.ok);

    expect(await otp.waitForEvent("missing")).toEqual({
      missing: { connected: false, fast: true },
    });
  });

  // c's cluster has no b, and a has no transport, so both are refused at once
  test("only nodes that share a cluster connect", async ({ createOtp }) => {
    const [a, b, c] = await Promise.all([
      createOtp(),
      createOtp(),
      createOtp(),
    ]);
    const connectToB = `
      ok = wasm:send(#{node_started => node()}),
      receive {wasm, <<"connect">>} -> ok end,
      Started = erlang:monotonic_time(millisecond),
      Connected = net_kernel:connect_node('b@popcorn'),
      Ms = erlang:monotonic_time(millisecond) - Started,
      ok = wasm:send(#{refused => #{connected => Connected, fast => Ms < 3000}}),
      receive stop -> ok end.
    `;
    const bootB = await b.tryBoot(
      distOpts(
        node(
          "b@popcorn",
          `ok = wasm:send(#{node_started => node()}), receive stop -> ok end.`,
        ),
      ),
    );
    assert(bootB.ok);
    await b.waitForEvent("node_started");
    const bootC = await c.tryBoot(
      distOpts(node("c@popcorn", connectToB), "relay", "other"),
    );
    assert(bootC.ok);
    const bootA = await a.tryBoot(
      distOpts(node("a@popcorn", connectToB), "none"),
    );
    assert(bootA.ok);

    for (const otp of [a, c]) {
      await otp.waitForEvent("node_started");
      assert((await otp.trySend("dist_test", "connect")).ok);
      expect(await otp.waitForEvent("refused")).toEqual({
        refused: { connected: false, fast: true },
      });
    }
  });

  // Rather than when b's ticks stop, after 45 to 75 seconds
  test("the relay disconnects the peers of an instance that shuts down", async ({
    createOtp,
  }) => {
    const [a, b] = await Promise.all([createOtp(), createOtp()]);
    const bootB = await b.tryBoot(
      distOpts(
        node(
          "b@popcorn",
          `
          ok = wasm:send(#{node_started => node()}),
          receive stop -> ok end.
          `,
        ),
      ),
    );
    assert(bootB.ok);
    const bootA = await a.tryBoot(
      distOpts(
        node(
          "a@popcorn",
          `
          ok = wasm:send(#{node_started => node()}),
          receive {wasm, <<"connect">>} -> ok end,
          true = net_kernel:connect_node('b@popcorn'),
          ok = net_kernel:monitor_nodes(true),
          ok = wasm:send(#{connected => nodes()}),
          Down = receive {nodedown, Node} -> Node after 10000 -> timeout end,
          ok = wasm:send(#{down => Down}),
          receive stop -> ok end.
          `,
        ),
      ),
    );
    assert(bootA.ok);

    await Promise.all([
      a.waitForEvent("node_started"),
      b.waitForEvent("node_started"),
    ]);
    assert((await a.trySend("dist_test", "connect")).ok);
    expect(await a.waitForEvent("connected")).toEqual({
      connected: ["b@popcorn"],
    });

    await b.deinit();
    expect(await a.waitForEvent("down")).toEqual({ down: "b@popcorn" });
  });

  // a only connects out, and is hidden, as nodes that don't listen are. It's
  // announced with its first connection, so that its VM refuses connections
  // at once, rather than when their setup times out, and the relay
  // disconnects its peers when its instance shuts down.
  test("a node that doesn't listen", async ({ createOtp }) => {
    const [a, b] = await Promise.all([createOtp(), createOtp()]);
    const bootB = await b.tryBoot(
      distOpts(
        node(
          "b@popcorn",
          `
          ok = wasm:send(#{node_started => node()}),
          receive {wasm, <<"connect">>} -> ok end,
          Started = erlang:monotonic_time(millisecond),
          Connected = net_kernel:connect_node('a@popcorn'),
          Ms = erlang:monotonic_time(millisecond) - Started,
          ok = wasm:send(#{refused => #{connected => Connected, fast => Ms < 3000}}),
          receive {wasm, <<"monitor">>} -> ok end,
          ok = net_kernel:monitor_nodes(true, [{node_type, all}]),
          ok = wasm:send(#{monitoring => nodes(connected)}),
          Down = receive {nodedown, Node, _} -> Node after 10000 -> timeout end,
          ok = wasm:send(#{down => Down}),
          receive stop -> ok end.
          `,
        ),
      ),
    );
    assert(bootB.ok);
    const bootA = await a.tryBoot(
      distOpts(`
        true = register(dist_test, self()),
        ok = 'Elixir.PopcornExtensions.Distribution':register(),
        Opts = #{name_domain => longnames, dist_listen => false},
        {ok, _} = net_kernel:start('a@popcorn', Opts),
        ok = wasm:send(#{node_started => node()}),
        receive {wasm, <<"connect">>} -> ok end,
        true = net_kernel:connect_node('b@popcorn'),
        ok = wasm:send(#{connected => nodes(connected)}),
        receive {wasm, <<"disconnect">>} -> ok end,
        true = erlang:disconnect_node('b@popcorn'),
        ok = wasm:send(#{disconnected => nodes(connected)}),
        receive {wasm, <<"connect">>} -> ok end,
        true = net_kernel:connect_node('b@popcorn'),
        ok = wasm:send(#{reconnected => nodes(connected)}),
        receive stop -> ok end.
      `),
    );
    assert(bootA.ok);

    await Promise.all([
      a.waitForEvent("node_started"),
      b.waitForEvent("node_started"),
    ]);
    assert((await a.trySend("dist_test", "connect")).ok);
    expect(await a.waitForEvent("connected")).toEqual({
      connected: ["b@popcorn"],
    });
    assert((await a.trySend("dist_test", "disconnect")).ok);
    expect(await a.waitForEvent("disconnected")).toEqual({ disconnected: [] });

    assert((await b.trySend("dist_test", "connect")).ok);
    expect(await b.waitForEvent("refused")).toEqual({
      refused: { connected: false, fast: true },
    });

    assert((await a.trySend("dist_test", "connect")).ok);
    expect(await a.waitForEvent("reconnected")).toEqual({
      reconnected: ["b@popcorn"],
    });
    assert((await b.trySend("dist_test", "monitor")).ok);
    expect(await b.waitForEvent("monitoring")).toEqual({
      monitoring: ["a@popcorn"],
    });

    await a.deinit();
    expect(await b.waitForEvent("down")).toEqual({ down: "a@popcorn" });
  });

  // The relay forgets a node whose instance stopped, and connects a new
  // instance with its name like a new node
  test("the relay connects a node's new instance", async ({ createOtp }) => {
    const [a, b, newB] = await Promise.all([
      createOtp(),
      createOtp(),
      createOtp(),
    ]);
    const bCode = node(
      "b@popcorn",
      `
      Echo = spawn(fun Loop() ->
                       receive {From, Msg} -> From ! {echo, node(), Msg}, Loop() end
                   end),
      true = register(echo, Echo),
      ok = wasm:send(#{node_started => node()}),
      receive stop -> ok end.
      `,
    );
    // a replies with the event named as the ping's key
    const ping = async (key: string) => {
      assert((await a.trySend("dist_test", key)).ok);
      return await a.waitForEvent(key);
    };

    assert((await b.tryBoot(distOpts(bCode))).ok);
    await b.waitForEvent("node_started");
    const bootA = await a.tryBoot(
      distOpts(
        node(
          "a@popcorn",
          `
          ok = wasm:send(#{node_started => node()}),
          Loop = fun Loop() ->
                     receive {wasm, Key} -> ok end,
                     true = net_kernel:connect_node('b@popcorn'),
                     {echo, 'b@popcorn'} ! {self(), hello},
                     Echo = receive {echo, From, Msg} -> [From, Msg] after 10000 -> timeout end,
                     ok = wasm:send(#{Key => Echo}),
                     Loop()
                 end,
          Loop().
          `,
        ),
      ),
    );
    assert(bootA.ok);
    await a.waitForEvent("node_started");
    expect(await ping("before")).toEqual({ before: ["b@popcorn", "hello"] });

    await b.deinit();
    assert((await newB.tryBoot(distOpts(bCode))).ok);
    await newB.waitForEvent("node_started");
    expect(await ping("after")).toEqual({ after: ["b@popcorn", "hello"] });
  });

  // net_kernel doesn't tell the carrier when a node that doesn't listen
  // stops, so the carrier watches net_kernel. The relay then forgets the
  // node, and refuses connections to it at once, rather than when their setup
  // times out.
  test("a node that doesn't listen stops", async ({ createOtp }) => {
    const [a, b] = await Promise.all([createOtp(), createOtp()]);
    const bootB = await b.tryBoot(
      distOpts(
        node(
          "b@popcorn",
          `
          ok = wasm:send(#{node_started => node()}),
          receive {wasm, <<"connect">>} -> ok end,
          Started = erlang:monotonic_time(millisecond),
          Connected = net_kernel:connect_node('a@popcorn'),
          Ms = erlang:monotonic_time(millisecond) - Started,
          ok = wasm:send(#{refused => #{connected => Connected, fast => Ms < 3000}}),
          receive stop -> ok end.
          `,
        ),
      ),
    );
    assert(bootB.ok);
    const bootA = await a.tryBoot(
      distOpts(`
        true = register(dist_test, self()),
        ok = 'Elixir.PopcornExtensions.Distribution':register(),
        Opts = #{name_domain => longnames, dist_listen => false},
        {ok, _} = net_kernel:start('a@popcorn', Opts),
        ok = wasm:send(#{ready => node()}),
        receive {wasm, <<"connect">>} -> ok end,
        true = net_kernel:connect_node('b@popcorn'),
        ok = net_kernel:stop(),
        ok = wasm:send(#{stopped => true}),
        receive stop -> ok end.
      `),
    );
    assert(bootA.ok);

    await Promise.all([
      a.waitForEvent("ready"),
      b.waitForEvent("node_started"),
    ]);
    assert((await a.trySend("dist_test", "connect")).ok);
    expect(await a.waitForEvent("stopped")).toEqual({ stopped: true });
    assert((await b.trySend("dist_test", "connect")).ok);
    expect(await b.waitForEvent("refused")).toEqual({
      refused: { connected: false, fast: true },
    });
  });

  // a gets its name from its first connection, and is announced only then,
  // so that its next connection doesn't announce a new name, which would
  // make the relay disconnect the first one
  test("a node with a dynamic name", async ({ createOtp }) => {
    const [a, b, c] = await Promise.all([
      createOtp(),
      createOtp(),
      createOtp(),
    ]);
    const echo = `
      Echo = spawn(fun Loop() ->
                       receive {From, Msg} -> From ! {echo, node(), Msg}, Loop() end
                   end),
      true = register(echo, Echo),
      ok = wasm:send(#{node_started => node()}),
    `;
    const bootB = await b.tryBoot(
      distOpts(
        node(
          "b@popcorn",
          `${echo}
          receive {wasm, <<"check">>} -> ok end,
          ok = wasm:send(#{peers => length(nodes(connected))}),
          receive stop -> ok end.
          `,
        ),
      ),
    );
    assert(bootB.ok);
    const bootC = await c.tryBoot(
      distOpts(node("c@popcorn", `${echo} receive stop -> ok end.`)),
    );
    assert(bootC.ok);
    const bootA = await a.tryBoot(
      distOpts(`
        true = register(dist_test, self()),
        ok = 'Elixir.PopcornExtensions.Distribution':register(),
        Opts = #{name_domain => longnames, dist_listen => false},
        {ok, _} = net_kernel:start('undefined@popcorn', Opts),
        ok = wasm:send(#{dynamic => node()}),
        receive {wasm, <<"connect">>} -> ok end,
        true = net_kernel:connect_node('b@popcorn'),
        true = net_kernel:connect_node('c@popcorn'),
        timer:sleep(500),
        {echo, 'b@popcorn'} ! {self(), hello},
        Echo = receive {echo, From, Msg} -> [From, Msg] after 5000 -> timeout end,
        Named = lists:suffix("@popcorn", atom_to_list(node()))
                    andalso node() =/= 'undefined@popcorn',
        ok = wasm:send(#{connected => #{named => Named, echo => Echo,
                                        nodes => lists:sort(nodes(connected))}}),
        receive stop -> ok end.
      `),
    );
    assert(bootA.ok);

    await Promise.all([
      a.waitForEvent("dynamic"),
      b.waitForEvent("node_started"),
      c.waitForEvent("node_started"),
    ]);
    assert((await a.trySend("dist_test", "connect")).ok);
    expect(await a.waitForEvent("connected")).toEqual({
      connected: {
        named: true,
        echo: ["b@popcorn", "hello"],
        nodes: ["b@popcorn", "c@popcorn"],
      },
    });
    assert((await b.trySend("dist_test", "check")).ok);
    expect(await b.waitForEvent("peers")).toEqual({ peers: 1 });
  });

  // A configuration that the extension refuses makes its registration raise,
  // in the process that registers it rather than in the VM
  test("a configuration that the extension refuses", async ({ page }) => {
    const results = await page.evaluate(async () => {
      const refused = async (config: Record<string, unknown>) => {
        const popcorn = new window.Popcorn({
          beam: {
            extraArgs: [
              "-eval",
              `true = register(dist_test, self()),
               {ok, _} = net_kernel:start('a@popcorn', #{name_domain => longnames}),
               Raised = try 'Elixir.PopcornExtensions.Distribution':register() of
                   ok -> nothing
               catch
                   error:#{'__struct__' := Exception} = Error ->
                       #{exception => Exception, message => 'Elixir.Exception':message(Error)}
               end,
               ok = wasm:send(#{raised => Raised}),
               receive stop -> ok end.`,
            ],
          },
          extensions: { popcorn_dist: config },
        });
        const raised = new Promise<unknown>((resolve) => {
          popcorn.onEvent((event) => {
            if (typeof event === "object" && event !== null && "raised" in event) {
              resolve(event.raised);
            }
          });
        });
        await popcorn.boot();
        const result = {
          raised: await raised,
          sendAfterFailure: (await popcorn.trySend("dist_test")).ok,
        };
        popcorn.deinit();
        return result;
      };

      return [
        await refused({ transport: "not a function" }),
        await refused({
          transport: () => {},
          cluster: window.popcorn.extensionSharedState(),
        }),
      ];
    });

    const refusal = (reason: string) => ({
      raised: {
        exception: "Elixir.Popcorn.JS.Error",
        message: `JS raised: 'Error: ${reason}'`,
      },
      // The VM keeps running
      sendAfterFailure: true,
    });
    expect(results).toEqual([
      refusal("popcorn_dist's transport must be a function"),
      refusal("popcorn_dist takes either a transport or a cluster, not both"),
    ]);
  });

  // A transport that throws can't stop the VM, or its shutdown when it's told
  // that the node stopped
  test("a transport that throws", async ({ page }) => {
    const result = await page.evaluate(async () => {
      let events = 0;
      const popcorn = new window.Popcorn({
        beam: {
          extraArgs: [
            "-eval",
            `ok = 'Elixir.PopcornExtensions.Distribution':register(),
             {ok, _} = net_kernel:start('a@popcorn', #{name_domain => longnames}),
             Loop = fun L() -> ok = wasm:send(#{tick => true}), timer:sleep(50), L() end,
             Loop().`,
          ],
        },
        extensions: {
          popcorn_dist: {
            transport: () => {
              throw new Error("transport failed");
            },
          },
        },
        onEvent: () => {
          events += 1;
        },
      });
      await popcorn.boot();
      await new Promise((resolve) => setTimeout(resolve, 500));
      let thrown = null;
      try {
        popcorn.deinit();
      } catch (error) {
        thrown = String(error);
      }
      const eventsAtDeinit = events;
      await new Promise((resolve) => setTimeout(resolve, 500));
      const sendAfterDeinit = await popcorn.trySend("dist_test");

      return {
        thrown,
        eventsAfterDeinit: events - eventsAtDeinit,
        sendAfterDeinit: sendAfterDeinit.ok,
      };
    });

    expect(result).toEqual({
      thrown: null,
      eventsAfterDeinit: 0,
      sendAfterDeinit: false,
    });
  });

  // a's connections fail at once until it registers the extension, which then
  // announces the node, so that b connects to it. Registering it again does
  // nothing.
  test("a node that registers the extension once it runs", async ({
    createOtp,
  }) => {
    const [a, b] = await Promise.all([createOtp(), createOtp()]);
    const bootB = await b.tryBoot(
      distOpts(
        node(
          "b@popcorn",
          `
          ok = wasm:send(#{node_started => node()}),
          receive {wasm, <<"connect">>} -> ok end,
          ok = wasm:send(#{connected => net_kernel:connect_node('a@popcorn')}),
          receive stop -> ok end.
          `,
        ),
      ),
    );
    assert(bootB.ok);
    await b.waitForEvent("node_started");
    const bootA = await a.tryBoot(
      distOpts(`
        {ok, _} = net_kernel:start('a@popcorn', #{name_domain => longnames}),
        Started = erlang:monotonic_time(millisecond),
        Connected = net_kernel:connect_node('b@popcorn'),
        Ms = erlang:monotonic_time(millisecond) - Started,
        ok = 'Elixir.PopcornExtensions.Distribution':register(),
        ok = 'Elixir.PopcornExtensions.Distribution':register(),
        ok = wasm:send(#{registered => #{connected => Connected, fast => Ms < 3000}}),
        receive stop -> ok end.
      `),
    );
    assert(bootA.ok);

    expect(await a.waitForEvent("registered")).toEqual({
      registered: { connected: false, fast: true },
    });
    assert((await b.trySend("dist_test", "connect")).ok);
    expect(await b.waitForEvent("connected")).toEqual({ connected: true });
  });

  // b becomes a node as kernel starts, and its entrypoint application registers
  // the extension and connects to a, which is only possible if b receives
  // distribution messages while it boots
  test("a node that connects while it boots", async ({ createOtp }) => {
    const [a, b] = await Promise.all([createOtp(), createOtp()]);
    const bootA = await a.tryBoot(
      distOpts(
        node(
          "a@popcorn",
          `
          ok = wasm:send(#{node_started => node()}),
          receive stop -> ok end.
          `,
        ),
      ),
    );
    assert(bootA.ok);
    await a.waitForEvent("node_started");

    const bootB = await b.tryBoot({
      beam: {
        extraArgs: [
          ...["-name", "b@popcorn", "-setcookie", "popcorn"],
        ],
        env: { POPCORN_STARTUP_EVENT: "dist_connect" },
      },
      transport: "relay",
    });
    assert(bootB.ok);
    expect(await b.waitForEvent("startup_connected")).toEqual({
      startup_connected: true,
    });
  });
});
