defmodule Popcorn.JSTest do
  use ExUnit.Case

  require Popcorn.JS
  alias Popcorn.JS
  alias Popcorn.JS.FakeBridge

  describe "available?/0" do
    test "is false on the host, where the runtime module is absent" do
      refute JS.available?()
    end
  end

  describe "await_ready/1" do
    setup :use_fake_bridge

    test "waits until JS is ready" do
      assert :ok = JS.await_ready(timeout: 10)
      assert [timeout: 10] = Process.get(:await_ready_opts)
      assert {:error, :timeout} = JS.await_ready(timeout: 0)
      assert_raise FunctionClauseError, fn -> apply(JS, :await_ready, [:infinity]) end
    end
  end

  describe "is_message/1" do
    test "matches messages from JS" do
      assert JS.is_message({:wasm, %{"a" => 1}})
    end

    test "rejects other terms" do
      refute JS.is_message({:wasm, :payload, :meta})
      refute JS.is_message({:other, :payload, :meta})
      refute JS.is_message(:wasm)
      refute JS.is_message("wasm")
    end

    test "is usable in a guard" do
      assert match?(msg when JS.is_message(msg), {:wasm, :payload})
    end
  end

  describe "run/3" do
    setup :use_fake_bridge

    test "wraps the bridge result in :ok and forwards args and opts" do
      assert {:ok, %{"args" => %{n: 1}, "opts" => [timeout: 10]}} =
               JS.run("f", %{n: 1}, timeout: 10)
    end

    test "translates a bridge timeout" do
      assert JS.run("f", %{mode: :timeout}) == {:error, :timeout}
    end

    test "translates a JS exception" do
      assert JS.run("f", %{mode: :js_error}) == {:error, {:js, "TypeError: x"}}
    end

    test "translates an unserializable result" do
      assert JS.run("f", %{mode: :unserializable}) ==
               {:error, {:js, {:unserializable, :lossy_int}}}
    end

    test "lets other errors propagate untranslated" do
      assert_raise ArgumentError, fn -> JS.run("f", %{mode: :badarg}) end
      assert_raise RuntimeError, "boom", fn -> JS.run("f", %{mode: :raise}) end
    end

    test "rejects invalid arguments loudly" do
      assert_raise FunctionClauseError, fn -> JS.run("f", :not_a_map) end
      assert_raise FunctionClauseError, fn -> JS.run(:not_a_binary, %{}) end
    end
  end

  describe "run!/3" do
    setup :use_fake_bridge

    test "returns the result directly" do
      assert %{"args" => %{n: 1}} = JS.run!("f", %{n: 1})
    end

    test "raises Popcorn.JS.Error on a timeout" do
      assert_raise JS.Error, "JS didn't reply in time", fn ->
        JS.run!("f", %{mode: :timeout})
      end
    end

    test "raises Popcorn.JS.Error on a JS exception" do
      assert_raise JS.Error, "JS raised: 'TypeError: x'", fn ->
        JS.run!("f", %{mode: :js_error})
      end
    end

    test "carries the reason run/3 would have returned" do
      e = assert_raise JS.Error, fn -> JS.run!("f", %{mode: :js_error}) end
      assert e.reason == {:js, "TypeError: x"}
      assert JS.run("f", %{mode: :js_error}) == {:error, e.reason}
    end

    test "is rescuable by name" do
      result =
        try do
          JS.run!("f", %{mode: :timeout})
        rescue
          e in JS.Error -> e.reason
        end

      assert result == :timeout
    end

    test "lets other errors propagate untranslated" do
      assert_raise ArgumentError, fn -> JS.run!("f", %{mode: :badarg}) end
      assert_raise RuntimeError, "boom", fn -> JS.run!("f", %{mode: :raise}) end
    end
  end

  describe "Popcorn.JS.Error" do
    test "inspects a non-binary JS reason" do
      assert Exception.message(%JS.Error{reason: {:js, %{"a" => 1}}}) ==
               ~s(JS raised: '%{"a" => 1}')
    end
  end

  describe "send/1" do
    setup :use_fake_bridge

    test "delegates to the bridge" do
      assert JS.send(%{hello: "js"}) == :ok
      assert Process.get(:sent) == %{hello: "js"}
    end
  end

  describe "emit/3" do
    setup :use_fake_bridge

    test "sends the event to the page, for the instance's target or another" do
      assert JS.emit("my_app:saved", %{id: 1}) == :ok

      assert Process.get(:sent) == %{
               "_popcorn" => %{
                 "t" => "event",
                 "name" => "my_app:saved",
                 "target" => nil,
                 "payload" => %{id: 1}
               }
             }

      tracked = {:__wasm_tracked_value__, make_ref()}

      for target <- ["window", "#editor", tracked] do
        assert JS.emit("my_app:saved", %{id: 1}, target: target) == :ok
        assert %{"_popcorn" => %{"target" => ^target}} = Process.get(:sent)
      end
    end

    test "takes a string name and a target" do
      assert_raise FunctionClauseError, fn -> apply(JS, :emit, [:saved, %{}]) end
      assert_raise FunctionClauseError, fn -> JS.emit("saved", %{}, target: :window) end
    end
  end

  describe "subscribe/2 and unsubscribe/2" do
    setup :use_fake_bridge

    test "subscribe runs the page's listener for the calling process, once" do
      key = {JS, :subscription, nil, "test:a"}
      assert JS.subscribe("test:a") == :ok
      assert %{"args" => %{name: "test:a", pid: pid, target: nil}} = Process.get(key)
      assert pid == self()

      # Subscribing again keeps the subscription
      Process.put(key, :kept)
      assert JS.subscribe("test:a") == :ok
      assert Process.get(key) == :kept
    end

    test "a subscription to another target is another subscription" do
      assert JS.subscribe("test:c") == :ok
      assert JS.subscribe("test:c", target: "window") == :ok

      assert %{"args" => %{target: "window"}} =
               Process.get({JS, :subscription, "window", "test:c"})

      assert JS.unsubscribe("test:c", target: "window") == :ok
      assert Process.get({JS, :subscription, "window", "test:c"}) == nil
      assert Process.get({JS, :subscription, nil, "test:c"}) != nil
    end

    test "unsubscribe ends the subscription" do
      assert JS.subscribe("test:b") == :ok
      subscription = Process.get({JS, :subscription, nil, "test:b"})
      assert JS.unsubscribe("test:b") == :ok
      assert Process.get({JS, :subscription, nil, "test:b"}) == nil

      # The page aborts the listener, without a reply
      assert Process.get(:sent) == %{
               "_popcorn" => %{"t" => "unsubscribe", "payload" => subscription}
             }

      # Without a subscription
      assert JS.unsubscribe("test:b") == :ok
    end

    test "take a string name and a target" do
      assert_raise FunctionClauseError, fn -> apply(JS, :subscribe, [:clicked]) end
      assert_raise FunctionClauseError, fn -> apply(JS, :unsubscribe, [:clicked]) end
      assert_raise FunctionClauseError, fn -> JS.subscribe("clicked", target: :window) end
      assert_raise FunctionClauseError, fn -> JS.unsubscribe("clicked", target: :window) end
    end
  end

  describe "host fallback" do
    test "uses a no-op mock" do
      assert :ok = JS.await_ready(timeout: 10)
      assert {:ok, nil} = JS.run("f", %{n: 1})
      assert is_nil(JS.run!("f", %{n: 1}))
      assert :ok = JS.send(%{hello: "js"})
      assert :ok = JS.emit("my_app:saved", %{id: 1})
      assert :ok = JS.subscribe("my_app:clicked")
    end
  end

  defp use_fake_bridge(_context) do
    Application.put_env(:popcorn, :wasm_bridge, FakeBridge)
    on_exit(fn -> Application.delete_env(:popcorn, :wasm_bridge) end)
  end
end
