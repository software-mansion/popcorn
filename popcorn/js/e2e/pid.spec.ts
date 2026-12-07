import type { Pid } from "@swmansion/popcorn";
import { assert, evalOpts, expect, test } from "./helpers";

test.describe("pid", () => {
  test("delayed send", async ({ otp }) => {
    const boot = await otp.tryBoot(
      evalOpts(`
          true = register(controller, self()),
          'Elixir.Popcorn.JS':'run!'(
            <<"(args, {trySend}) => {
              setTimeout(() => trySend('controller', {delayed: true}), 10);
              return null;
            }">>,
            #{}
          ),
          receive
            {wasm, #{<<"delayed">> := true}} ->
              ok = wasm:send(#{named_send => true})
          end.
        `),
    );
    assert(boot.ok);

    expect(await otp.waitForEvent("named_send")).toEqual({ named_send: true });
  });

  test("round trip", async ({ otp }) => {
    const boot = await otp.tryBoot(
      evalOpts(`
          Self = self(),
          Self = 'Elixir.Popcorn.JS':'run!'(<<"({target}) => target">>, #{target => Self}),
          #{<<"nested">> := #{<<"pid">> := Self}, <<"list">> := [Self]} =
            'Elixir.Popcorn.JS':'run!'(
              <<"({target}) => ({nested: {pid: target}, list: [target]})">>,
              #{target => Self}
            ),
          'Elixir.Popcorn.JS':'run!'(
            <<"(args, {trySend}) => {
              trySend(args.target, {forwarded: args.target});
              return null;
            }">>,
            #{target => Self}
          ),
          receive
            {wasm, #{<<"forwarded">> := Self}} ->
              ok = wasm:send(#{pid_roundtrip => true})
          end.
        `),
    );
    assert(boot.ok);

    expect(await otp.waitForEvent("pid_roundtrip")).toEqual({
      pid_roundtrip: true,
    });
  });

  test("invalid", async ({ createOtp, otp }) => {
    const deadBoot = await otp.tryBoot(
      evalOpts(`
          Dead = spawn(fun() -> ok end),
          Ref = erlang:monitor(process, Dead),
          receive {'DOWN', Ref, process, Dead, _} -> ok end,
          Ok = 'Elixir.Popcorn.JS':'run!'(
            <<"(args, {trySend}) => trySend(args.target, {}).then(result => result.ok)">>,
            #{target => Dead}
          ),
          ok = wasm:send(#{dead => Ok}).
        `),
    );
    assert(deadBoot.ok);
    expect(await otp.waitForEvent("dead")).toEqual({ dead: false });

    const pidOpts = evalOpts(`
      ok = wasm:send(#{pid => self()}),
      receive _ -> ok end.
    `);
    const [owner, foreign] = await Promise.all([createOtp(), createOtp()]);
    const [ownerBoot, foreignBoot] = await Promise.all([
      owner.tryBoot(pidOpts),
      foreign.tryBoot(pidOpts),
    ]);
    assert(ownerBoot.ok);
    assert(foreignBoot.ok);
    const pid = await owner.eventValueHandle<Pid>("pid");

    assert((await owner.trySend(pid, {})).ok);
    expect(await foreign.trySend(pid, {})).toEqual({
      ok: false,
      error: { t: "bridge:invalid-target", data: {} },
    });

    await owner.deinit();
    assert((await owner.tryBoot(pidOpts)).ok);
    expect(await owner.trySend(pid, {})).toEqual({
      ok: false,
      error: { t: "bridge:invalid-target", data: {} },
    });
  });
});
