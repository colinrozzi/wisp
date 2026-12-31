# Wisp interpreter actor

A Wisp-written evaluator running as a real Theater actor. One actor owns one
persistent session. The local host supplies immutable source bundles and routes
calls through Theater's mailbox; it does not evaluate Wisp itself.

The actor's source and shareable package live in the directory above; see [its README](../README.md).
`build.rs` compiles `../actor.wisp` whenever the actor's source or the compiler
changes, so a plain `cargo build` here is all a fresh clone needs. `actor.wasm` is
generated and not in git. `repl` and `serve` compile nothing at run time.

This crate has its own Cargo workspace and lockfile. `Cargo.toml` follows
Theater's `main`, as keeper and ntwk do, and `Cargo.lock` pins the commit. Packr, which
composes bundles, is pinned by exact version. Granite pins its own Packr in the root `Cargo.toml`, so this lockfile
holds two versions of it.

To move to Theater's newest commit, run `cargo update theater` here. Every `theater*`
crate comes from the one repo, so they move together. Commit the `Cargo.lock`.

The lockfile also locks `granite` (the root crate, a path dependency). When the
root `Cargo.toml` changes its dependencies, commit this `Cargo.lock` as it was
after a build here. Otherwise every later build rewrites it. That happened when
5772328 removed `wit-component` and `wit-parser` from granite; the lock was
corrected in ticket 0037.

## Run

From the repository root:

```sh
nix develop .#theater
cargo run --locked --manifest-path wisp/actor/theater-repl/Cargo.toml -- repl
```

```text
wisp> (define add-two (lambda (x) (+ x 2)))
#<closure>
wisp> (add-two 40)
42
wisp> :quit
```

Build just the actor, without building this crate:

```sh
bash wisp/actor/build.sh
```

Either way `wisp/actor/actor.wasm` appears beside the tracked manifest, interfaces,
and bundle. The binary embeds its own copy; `--actor-dir DIR` before the subcommand
loads `DIR/manifest.toml` and its package from disk instead (`actor.wasm` must be
built first). The Wasm requires the `wisp-source` handler below: stock `theater
spawn` does not register this project-specific handler. Use this host or register
`SourceBundle` in the embedding runtime.

### How the build behaves

Granite is a build-dependency of this crate, so `build.rs` compiles the actor
in-process, with no nested `cargo`. That matters with a shared build lock such as
the experiment's `lib/shims/cargo`: the outer `cargo` holds the lock for the whole
build, and a nested one would wait on it forever. Compiling the actor needs no
lock of its own. Each worktree has its own `target/` and its own `actor.wasm`, and
`build.rs` replaces the file by rename, so concurrent worktrees can't touch each
other and a reader never sees half a file. Cargo itself serializes two builds in
the same worktree.

## The daemon, and who owns it

```sh
cargo run --locked --manifest-path wisp/actor/theater-repl/Cargo.toml -- serve -p 7777
```

One connection is one request and one answer, each a line of JSON (`src/transport.rs`). It
listens on loopback only. A daemon belongs to whoever started it and ends with it; nothing
detaches one.

- **In a terminal,** `serve` is an ordinary foreground process.
- **For a program,** `serve --owned` (`src/owner.rs`) ends when its stdin does. The program,
  such as `theater-repl-mcp`, holds the other end of that pipe and writes nothing. The
  system closes it however the program ends, on Linux and macOS alike, so no signal handler
  or `prctl` is involved. The daemon writes one line to stdout, `{"port":N,"log":"PATH"}` once
  it listens or `{"error":"..."}` if it can't, then logs to `PORT.log` and leaves both of the
  owner's streams alone, so that no actor reads the pipe.
- **Its port** is the folder's, or a free one if that is taken, which only `--owned` allows:
  the owner is told the port, and a person at a terminal would have to go and look for it.
- **Going down** takes at most 3 seconds. After that a session still in a long evaluation is
  cut off.

`theater-repl-mcp` itself ends when its stdin does, once it has answered what it was asked, or
at once if nothing reads its stdout any more. `tests/mcp.rs` has a test for each way to end.

## Actor contract and control-dev handoff

- `theater:simple/actor.init(config: value) -> result<unit, string>` accepts the
  runtime's real init argument. Config is currently ignored; a fresh Wasm
  instance is an empty session. Calling init again does not reset definitions.
- `theater:simple/wisp.evaluate(source: string) -> string` returns a printed Wisp
  value or `error: ...`. Transport/trap failures remain Theater errors.
- `theater:simple/wisp.evaluate-data(source: string) -> evaluation` is the same with the
  value's type, or the error's place, as fields. The daemon uses it for a request with
  `"data": true`, and `evaluate` when a session's interpreter doesn't export it.
- `rpc.describe` discovers the namespaced export and its string parameter/result.
  Call it via `rpc.call(actor-id, "theater:simple/wisp.evaluate", source, options)`.
  Retain the actor ID across calls; spawn a new actor for a new session.
- Register `source::SourceBundle` in the host's `HandlerRegistry`. The library
  also exposes `Runtime`, `Session`, and `adapter::build` for embedding.

The evaluator's state stays inside Wasm. The adapter only supplies the lifecycle
ABI, namespaced exports, metadata, and memory bound. It performs checked edits
to compiler-produced WAT because Wisp does not yet express Pack's dynamic
`value` init argument and its compiled unit construction is incomplete.

## Bundled source and limits

The host loads `sources.json` from the actor directory once at startup.
Optionally supply `--bundle PATH` before `repl` or `serve` to override it. The
file is a JSON object mapping logical paths to source strings:

```json
{"lib/math.wisp": "(fn increment ((x s32)) s32 (i32.add x 1))"}
```

Then evaluate `(include "lib/math.wisp") (increment 41)`. Relative includes
resolve within the bundle; `..` cannot escape its root. Bundle reads never touch
the host filesystem. The host registers `resolve-path` and `read-source` through
Theater's import registry, so their responses are recorded and replayable.

The standard library (`wisp/std/*.wisp`) is compiled into the binary and added to
every bundle as `std/list.wisp`, `std/str.wisp`, `std/result.wisp` and `std/http.wisp`; an entry
for the same path in `sources.json` or `--bundle` replaces it.

`(require NAME "path")` and `(reload NAME)` read the filesystem capability first
and fall back to the bundle on any failed read (`read-source-at` in
`wisp/interpreter/modules.wisp`). So `(require list "std/list.wisp")` works on a
daemon with any filesystem root or none, and a file at `std/list.wisp` under the
root shadows the bundled one. A file that exists but cannot be read also falls
through to the bundle. `(include …)` reads only the bundle. URLs never fall back.

Limits: 4096 source bytes per evaluation, 32 KiB socket frames, 256 bundle files,
64 KiB per file, and 1 MiB total bundle. The evaluator limits depth, steps and memory: 256 MiB
an evaluation, 1 GiB a session (`wisp/interpreter/limits.wisp`); the host sets no memory limit
of its own, so past those is wasm's 4 GiB. Theater's
epoch deadlines are 60 seconds for init and 300 seconds for other guest calls;
the local Rust REPL's additional 20-million-fuel policy is not installed here.
The heap is reference counted, so a session frees what it no longer holds, but wasm
memory never shrinks: recreate a session to give its pages back. Language errors
are recoverable, and so is meeting one of the evaluator's limits. A trap is not: Theater never runs a
trapped actor again, so the session ends and its definitions are gone. `repl` says so and
exits 1; `eval` answers `error: session ended: …`, and the session's name is free again.

## Validation

```sh
cargo test --locked --manifest-path wisp/actor/theater-repl/Cargo.toml
cargo clippy --locked --manifest-path wisp/actor/theater-repl/Cargo.toml --all-targets -- -D warnings
cargo fmt --manifest-path wisp/actor/theater-repl/Cargo.toml -- --check
```

Integration tests exercise real actor spawn/init, persistent closures, isolation,
relative includes, failure recovery, limits, guest-to-guest RPC, typed discovery,
the daemon and its readers (`daemon.rs`, `inbox.rs`). Replay drives the recorded call sequence
through a fresh actor with Theater's replay interceptor and an empty source
bundle, asserting every event hash matches. It does not yet provide a user-facing
chain archive or resume command.
