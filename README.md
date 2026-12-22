<!-- markdownlint-disable MD033 MD060 -->

# distribute

<p align="center">
  <img src="https://raw.githubusercontent.com/lupodevelop/distribute/235b69a/assets/img/logo.png" alt="logo" height="218" />
</p>

Typed distributed messaging for Gleam on the BEAM.

[![Package Version](https://img.shields.io/hexpm/v/distribute)](https://hex.pm/packages/distribute)
[![Hex Docs](https://img.shields.io/badge/hex-docs-ffaff3)](https://hexdocs.pm/distribute/)

`distribute` is a thin typed safety layer over Erlang's distribution
primitives. It puts binary codecs in front of `:global` and `Subject` so
the compiler catches protocol mismatches before messages leave the
process. Payload size and dead-target detection are enforced at every
I/O boundary, so an oversized message or a dead peer surfaces as a typed
error.

## Install

```sh
gleam add distribute
```

Requires Gleam 1.16 or newer, Erlang target only.

## 30-second taste

```gleam
import distribute
import distribute/codec
import distribute/receiver
import gleam/io

let greeter = distribute.named("greeter", codec.string())

let assert Ok(_gs) =
  distribute.start_registered(greeter, Nil, fn(msg, _state) {
    io.println("got: " <> msg)
    receiver.Continue(Nil)
  })

let assert Ok(target) = distribute.lookup(greeter)
let assert Ok(Nil) = distribute.send(target, "hello")
```

For the full walkthrough see [docs/quickstart.md](./docs/quickstart.md).

## Documentation

All long-form docs live in [`docs/`](./docs/README.md):

- [Quickstart](./docs/quickstart.md). Boot, configure, send.
- [Recipes](./docs/recipes.md). Counter, pool, versioned protocol,
  cluster events, custom records.
- [Actors and registry](./docs/actors_and_registry.md).
- [Messaging](./docs/messaging.md). `send` / `receive` / `call`.
- [Codecs and types](./docs/codecs_and_types.md). Wire format, custom
  records, tagged messages.
- [Safety and limits](./docs/safety_and_limits.md). Payload limits,
  threat model, recommended sizing.

## What you get

- **Typed boundary.** `TypedName(msg)` binds a name to a codec.
  Registration and lookup share the same `msg` type, and the compiler
  rejects mismatches.
- **Hard payload caps.** `max_payload_size_bytes` is enforced before
  encode and before decode on every path: `send`, `receive`, `call`,
  `reply`, actor handlers, selectors.
- **Fast-fail calls.** `global.call` monitors the target. A dead target
  returns `Error(TargetDown)` immediately. Late replies and DOWN
  messages are drained from the caller's mailbox.
- **OTP-native.** Real OTP gen_server-flavored actors via
  `gleam_otp/actor`, real supervisors, real child specs. `observer`,
  `sys:get_status`, restart strategies all work. No magic.
- **Single-source codec.** Encoding and decoding happen through one
  `Codec(a)` value. Combinators (`map`, `list`, `option`, `tuple`,
  `tagged`) cover the common cases without macros.

### Custom Type Codecs

Seamlessly encode and decode your Algebraic Data Types (enums) with a fluent builder.

```gleam
pub type MyMessage {
  Text(String)
  Ping
}

import distribute/codec
import distribute/codec/variant

let my_codec = 
  variant.new()
  |> variant.add(0, "Text", codec.string(), Text, fn(m) {
    case m { Text(s) -> Ok(s); _ -> Error(Nil) }
  })
  |> variant.unit(1, "Ping", Ping, fn(m) { m == Ping })
  |> variant.build()
```

### Cluster Monitoring

Subscribe to cluster events (`NodeUp`, `NodeDown`) to react to node topology changes.

```gleam
import distribute
import distribute/cluster_monitor
import gleam/erlang/process
import gleam/io

let assert Ok(monitor) = distribute.start_monitor()
let events = process.new_subject()
distribute.subscribe(monitor, events)

// In the process that created `events`
case process.receive(events, 5000) {
  Ok(cluster_monitor.NodeUp(node)) -> io.println("Node joined: " <> node)
  Ok(cluster_monitor.NodeDown(node)) -> io.println("Node left: " <> node)
  Error(Nil) -> Nil
}

// Later
distribute.unsubscribe(monitor, events)
```

## Caveats

- **Two codebases, one wire.** `TypedName` enforces type safety inside
  one codebase. Mismatched codecs across separate codebases produce
  runtime decode errors, not compile errors.
- **No auto-derive.** Gleam has no macros, so complex codecs are
  manual. The combinators keep them short.
- **`terminate` caveat in `gleam_otp/actor` 1.x.** External shutdown
  paths do not currently invoke an OTP-style `terminate` callback. If
  an actor owns files, sockets, ETS tables, ports, or other external
  resources, use the linked resource-owner pattern documented in
  [docs/recipes.md](./docs/recipes.md) and
  [docs/safety_and_limits.md](./docs/safety_and_limits.md).
- **One internal coupling.** We construct `Subject` from a remote PID
  via [one Erlang FFI function](src/distribute_ffi_utils.erl). That is
  the single point that depends on `gleam_erlang`'s subject layout.

## Development

```sh
epmd -daemon        # enable real-peer tests
gleam test          # unavailable peer prerequisites print SKIP locally
DISTRIBUTE_REQUIRE_MULTINODE=1 gleam test  # require real-peer coverage (CI default)
gleam dev           # multi-node playground
gleam docs build    # local API docs
```

CI fails if real-peer prerequisites are unavailable. Local runs report the
test and reason on stderr when distribution or peer startup is unavailable.
Once peers are running, connection, registration and synchronization failures
fail the test in every mode.

CI covers Gleam 1.16.0 / OTP 27.0 and Gleam 1.19.2 / OTP 29.1.2.
Formatting and documentation checks run on the newer toolchain. Action
revisions are pinned and updated manually.

## License

MIT. See [LICENSE](./LICENSE).
