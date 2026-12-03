# Compatibility and limits

Popcorn uses OTP/BEAM directly which gives a lot of things for free. However, some things can't work with the browser's sandbox model or need to be worked around.

## Compatibility

Popcorn uses fairly new versions of OTP/BEAM, and your local toolchain compiles the applications it runs. The OTP applications tied to the VM's built-in modules and NIFs, `kernel`, `stdlib`, `compiler`, `crypto` and `asn1`, come with Popcorn as abstract code, from the OTP the VM is built from. Packaging compiles them with your toolchain too, so it must be the VM's major OTP version, like OTP 29, but any release of it works.

Other OTP applications, like `public_key` and `ssl`, are taken from your computer. On a newer release than the VM's, they may call functions that Popcorn's `kernel`, `stdlib` or `crypto` don't have yet.

## Limits

### Dynamic NIF loading

Unsupported. All NIFs are statically linked to the VM at compilation time. This includes crypto, which is selected automatically and can be overridden by setting `config :popcorn, runtime_variant: :crypto` (or `:core`) in `config/config.exs`.

### `SharedArrayBuffer` and JavaScript evaluation

The shared buffer is required for Popcorn to function. We also evaluate JavaScript as strings when running `Popcorn.JS.run/3` and `Popcorn.JS.register_extension/4`.

You need to have the following headers set:

```text
Cross-Origin-Opener-Policy: same-origin
Cross-Origin-Embedder-Policy: require-corp
Content-Security-Policy: script-src 'unsafe-eval'
```

### TCP/UDP sockets

Browsers don't allow applications to create raw sockets so `:gen_tcp` and `:gen_udp` won't work. For HTTP, use [`Popcorn.Fetch`, `Req` or `:httpc`](http.md), which make requests with the browser's `fetch()`.

We're tracking alternatives in https://github.com/software-mansion/popcorn/issues/789.

### Spawning OS processes

Popcorn doesn't support spawning OS processes. The VM machinery for starting those processes has been removed. BEAM processes are supported.

### Distribution

Popcorn instances can connect via Erlang distribution with the `popcorn_dist` package, which carries the connections over the page. Instances in one page connect when the page gives them the same cluster, an extension shared state from `extensionSharedState()`, and a page can pass a transport to connect them in other ways. Browsers can’t open TCP connections, so connecting to nodes outside the browser would require a relay server, which Popcorn doesn’t provide. All nodes connected via distribution must be trusted: neither Erlang nor Popcorn guards against malicious nodes.

## Memory

Each VM starts with 64 MiB of shared Wasm linear memory. It can grow to 256 MiB on phones and tablets, or 2 GiB on desktop. We use heuristics to detect the type of device.

Configure the limits for an application that needs a different budget:

```typescript
const popcorn = await Popcorn.init({
  beam: { maxMemory: { mobile: "512M", desktop: "1G" } },
});
```

Omit `maxMemory` to keep the defaults. Each key can be overridden separately.
A browser can refuse an allocation below the configured limit and can refuse to load the `.wasm` file if it requests too much memory (even when the application doesn't use that much).
