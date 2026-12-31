# A typed Theater actor in Granite

A Theater actor is a wasm module. Theater calls the functions it exports (`init` once, then
one for each message or timer tick), and it reaches the world only through the functions it
imports. In Granite both are ordinary typed functions, checked when you compile.

This one, [examples/theater-actor.wisp](../examples/theater-actor.wisp), logs, answers a
message, keeps state between messages and has a timer:

```lisp
(import theater:simple/self log ((msg string)) unit)
(import theater:simple/timer set-interval ((name string) (interval-ms u64)) result<string string>)
(import theater:simple/message-server-host register () result<unit string>)

; State lives in the module. A global starts as an integer constant, so init sets this one.
(global $last-caller string mut 0)

(export "theater:simple/actor.init"
  (fn init ((config any)) result<unit string>
    (begin
      (global.set $last-caller "nobody")
      (log "greeter: started")
      (match (register)
        ((err why) (err unit string why))
        ((ok _)
          (match (set-interval "heartbeat" 60000u64)
            ((err why) (err unit string why))
            ((ok _) (ok unit string (tuple)))))))))

(export "theater:simple/message-server-client.handle-request"
  (fn handle-request ((request-id string) (message list<u8>)) result<option<list<u8>> string>
    (let (name (string-from-bytes message))
    (let (reply (string-append "hello " (string-append name
                  (string-append ", after " (global.get $last-caller)))))
      (begin
        (log (string-append "greeter: " reply))
        (global.set $last-caller name)
        (ok option<list<u8>> string (some list<u8> (string-to-bytes reply))))))))

(export "theater:simple/timer.handle-tick"
  (fn handle-tick ((name string)) result<unit string>
    (begin
      (log (string-append "greeter: tick " name))
      (ok unit string (tuple)))))
```

Its manifest, [theater-actor.toml](../examples/theater-actor.toml), names it and its module:

```toml
name = "greeter"
version = "0.1.0"
package = "compiled/theater-actor.wasm"
```

An actor may use the host interfaces its spawner has. A `[[handler]]` block for a type narrows
one, and with `deny = true` takes it away:

```toml
[[handler]]
type = "timer"
deny = true
```

## Build and run it

You need `granite` and `theater-repl` ([install](../README.md#install)). In a folder with the
two files:

```sh
granite compile theater-actor.wisp    # writes compiled/theater-actor.wasm
theater-repl serve                    # the folder's daemon, which runs here until Ctrl-C
```

From another terminal, in the same folder:

```sh
theater-repl eval - <<'LISP'
(define greeter
  (match (spawn-actor "theater-actor.toml") ((ok id) id) ((err e) (error e))))
(match (msg-request greeter "Ada") ((ok reply) (bytes->string reply)) ((err e) (error e)))
LISP
# hello Ada, after nobody
```

Send another name, and the reply remembers Ada. What the actor logs is printed where the daemon
runs:

```
[2f1c9a04] greeter: started
[2f1c9a04] greeter: tick heartbeat
[2f1c9a04] greeter: hello Ada, after nobody
```

The daemon's actors end when it does.

## Host functions

Import each one with exactly the types Theater gives it. Its `.pact` files are the reference:
`crates/theater-handler-*/*.pact` in [Theater](https://github.com/colinrozzi/theater) for what
an actor imports, and `pact/` for most of what it exports. In Granite's types:

| In the `.pact` | In Granite |
| --- | --- |
| `log: func(msg: string)` | `(import theater:simple/self log ((msg string)) unit)` |
| `set-interval: func(name: string, interval-ms: u64) -> result<string, string>` | `(import theater:simple/timer set-interval ((name string) (interval-ms u64)) result<string string>)` |
| `register: func() -> result<_, string>` | `(import theater:simple/message-server-host register () result<unit string>)` |

- **No result, or `_`, is `unit`.** Its value is written `(tuple)`.
- **A wrong type is refused at spawn,** not when compiling: `Interface hash mismatch for
  'theater:simple/self'`. It doesn't say what was expected, so compare with the `.pact`.
- **Messages arrive only after `register`,** and ticks after `set-interval`. The first tick
  comes at once.

## Functions of your own

An actor can also export functions of its own, with their own types, for other actors to call.
[examples/label-store.wisp](../examples/label-store.wisp) exports four, and keeps what they are
given in the host's content store:

```lisp
(export "example:label-store/labels.get-label"
  (fn get-label ((name string)) result<option<string> string>
    ...))
```

A session calls one by its full name: `(call id "example:label-store/labels.get-label" "greeting")`.

## Errors

An `err` from a handler is an answer to its caller, and the actor carries on. An `err` from
`init` fails the spawn. A trap ends the actor for good
([PRINCIPLES.md](../PRINCIPLES.md#a-trapped-actor-never-runs-again)).

[typed_actor.rs](../wisp/actor/theater-repl/tests/typed_actor.rs) runs all of this against the
Theater that `theater-repl` is built with.

It also spawns every other Granite actor in `examples/`, so a new one there needs its manifest
beside it, with the same name: `NAME.wisp` and `NAME.toml`.
