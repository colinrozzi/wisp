# The boundary between Granite and Wisp

**Status:** the survey, and the API that came of it, built in the same PR (ticket t-789c9d,
step 2). Splitting the repo is step 3.

Granite moves to a repo of its own, colinrozzi/granite, and colinrozzi/wisp keeps `wisp/`
(Colin, 2026-12-31): they are separate projects, and Granite should be usable without Wisp.
So Wisp has to use Granite as any other project would. This page says what it used, what it
uses now, and what the split still has to do.

## What it was

The dependency ran both ways.

| Where | What crossed |
|---|---|
| `src/compiler/wisp_emit.rs`, `wisp_contract.rs`, `wisp_read.rs`, a third of `mod.rs`'s first 400 lines | **Wisp's compiler was in Granite's crate.** It used the crate's insides: `SExpr`, `Type`, `Span`, `CompileError`, the tokenizer |
| `src/interpreter.rs` | a host for Wisp's interpreter, in Granite's crate, with `wisp/std/*.wisp` built in |
| `src/compiler/type_syntax.rs` | a unit test that built Wisp's interpreter |
| `wisp/actor/theater-repl` | `granite` by path: `compile`, `compile_keeping`, the Wisp compiler above, `Checker`, and Granite's evaluator (`Host`, `ReplSession`) |
| `tests/` | 12 test files, and part of 3 more, were Wisp's, with 30 or so fixtures |
| `wisp/`'s own tests | the interpreter's compared it with `examples/` and `std/`, and the daemon's read the compiled Wisp fixtures in the root's `tests/` |
| CI, `.actions/`, the flake | one of each, for both |

The type checker and codegen were never used directly: only through `compile`.

## What it is now

`wisp/compiler/` is a crate, `wisp-compiler`, in a workspace of its own, with a lock file of
its own. It has the Wisp compiler (`read.rs`, `emit.rs`, `contract.rs`, `package.rs`), the
interpreter's local host (`interpreter.rs`) and the tests of both. Nothing in Granite's crate,
its tests or its build reads a file under `wisp/`, but for one test (below).

```
granite  <-  wisp-compiler  <-  theater-repl
    ^------------------------------'
```

### Granite's API

What is at the root of the `granite` crate (`src/lib.rs`). This is all of it that Wisp uses:

| | Who uses it |
|---|---|
| `compile(source, out, EmitOptions) -> CompileArtifacts` | `wisp-compiler`, the daemon and its build.rs |
| `compile_keeping(source, out, options, keep)`, which leaves out host interfaces not in `keep` | `theater-repl bundle` |
| `Host`, `Value`, `Outcome`, `ReplSession`, `eval_source_with_host` | the daemon's `EvalSession` and `TheaterHost`, which no command uses yet |
| `shared_syntax::{READS, FAILS}` | a test that Wisp's reader reads as Granite does |

The rest of the root (`eval_source`, `Contracts`, `Type`, ...) belongs to the same calls.
`granite::compiler`, the compiler itself, is still public, for Granite's own tests and
`wisp-repl`. It has the whole AST in it, so it changes whenever the compiler does, and nothing
in `wisp/` may use it. `wisp/compiler/tests/boundary.rs` checks that, and that no source under
`wisp/` names a path outside it.

Three choices made it this small (decided in building, ticket t-789c9d):

- **`wisp-compiler` emits text,** as it did, and has its own type for a form it read (`Form`).
  Sharing Granite's `SExpr` would have put the AST, spans and hygiene scopes in the API, for a
  type of six cases.
- **Wisp's reader reads the interpreter's host files too.** The emitter needs the records they
  declare, and used Granite's tokenizer for that alone. The two languages have one surface syntax.
- **What they share in syntax is a table in the crate,** not a copy on each side. A copy would
  let them drift, which PRINCIPLES.md ("Wisp has one reader") is there to prevent.

### What isn't in the crate's API, and is still a promise

A new Granite can break Wisp with no function changed. Wisp's tests are what finds it, so a
newer Granite is taken in a PR that runs all of them.

- **The language.** `wisp/interpreter/` and `wisp/actor/*.wisp` are about 50 Granite files. A
  new builtin's name can clash with one of their functions.
- **The low-level builtins:** `raw-invoke`, `heap-alloc`, `heap-free`, `heap-stats`,
  `string-addr`, `string-from-addr`, `any-addr`, `any-from-addr`, `list-push!`, `list-set!`,
  `list-truncate!`.
- **Memory layout.** `values.wisp`, `primitives.wisp`, `printer.wisp`, `marshal.wisp` and
  `host-crypto.wisp` read and write a string as `[length: u32][bytes]`. `marshal.wisp` writes
  CGRF itself, after the same length. `limits.wisp` and `rpc.wisp` read `heap-stats`: live
  bytes at 0, pages at 12.
- **Reference counting.** The interpreter needs it (its environments are shared), so
  `GRANITE_RC=0` is refused by the daemon's build.rs. `GRANITE_DEBUG_HEAP` and
  `GRANITE_CONTRACTS` reach Wisp's builds too.
- **What a package exports and expects:** `memory`, `__pack_alloc`, the
  `(in, in_len, out, out_len) -> status` calls, tail calls on, and 8 MiB of wasm stack for the
  interpreter.
- **The CGRF version.** `granite` and `wisp-compiler` have packr 0.24.2, and the daemon has 0.25.3.
  No packr type is in either crate's API, so they needn't move together. The bytes have to agree.

## The split (step 3)

It is files, and a few lines:

1. `git filter-repo --path wisp/ --invert-paths` makes colinrozzi/granite. The `v0.1.*` tags
   are `theater-repl` releases, so they stay with Wisp.
2. In colinrozzi/wisp, everything outside `wisp/` that is Granite's goes. `wisp/` can stay a
   folder: every path in it is relative to it.
3. `granite = { path = ... }`, in `wisp/compiler/Cargo.toml` once and in the daemon's twice,
   becomes a git tag of colinrozzi/granite. All three have to name the same one, or the
   daemon builds two Granites. A git tag to begin with: crates.io needs the name to be free, and
   a promise about versions that `granite::compiler` isn't ready for.

| Now | Granite | Wisp |
|---|---|---|
| `src/`, `std/`, `examples/`, `tests/`, `wisp-repl/` (a REPL for Granite, whatever its name), `Cargo.*` | all | |
| `wisp/`, `install.sh`, `.github/workflows/release.yml`, `next-release-tag.sh`, `.actions/release.toml`, `next-tag` | | all |
| `ci.yml`, `.actions/checks.toml` | steps for `.` | steps for `wisp/`, `granite-crypto pin` |
| `flake.nix` | `packages.default`, `granite` | `theater-repl-static`, `binaryen`, `theater`; both need the dev shell |
| `README.md`, `CLAUDE.md`, `AGENTS.md`, `CONTRIBUTING.md`, `PRINCIPLES.md` | each needs its half | each needs its half |
| `docs/` | the rest | `INTERPRETER-THEATER`, `REPL-ERGONOMICS`, `REPL-MIGRATION`, `LIVE-REPL-DYNAMIC-LINKING`, `WISP-COMPILER`, `WISP-DISTRIBUTION`, `WISP-MODULES`, `WISP-REPL-ARCHITECTURE`, `RELOAD-DECLARATIONS`, `SESSION-INBOX`, `THEATER-INTEGRATION`, `WISP-MACRO-EXPORTS`, `WISP-RETENTION` |

`nix profile install github:colinrozzi/wisp` installs Granite today, so that line in the README
changes. A commit to Granite no longer releases `theater-repl`: moving Wisp to it does.

### Left to do before it

Other PRs had these files open when this was written:

- **`tests/heap.rs`, `actor_memory_is_growable`** compiles `wisp/actor/actor.wisp`. It is a test of
  the actor, and moves to `wisp/compiler/tests/`.
- **`wisp/actor/theater-repl/tests/typed_actor.rs`** runs `examples/theater-actor.wisp`, as
  `docs/TYPED-ACTOR.md` tells it, in the daemon's runtime. The example and the guide are
  Granite's. Granite needs its own way to run an actor on Theater, a test crate outside its
  workspace, so that the compiler doesn't depend on Theater. That matters more as Granite gets
  more example actors.
- **`tests/call_lists.rs`** there still says `granite::compiler::compile`.
- **`SExpr::Bytes`** in Granite was only ever made by Wisp's reader, and can go.

### Kept twice

`wisp/compiler/tests/fixtures/granite/` has copies of six of `examples/` and of
`std/{list,num}.wisp`: Granite programs the interpreter must run as compiled code does. Granite's
`tests/fixtures/self_hosted/` has copies of eight of those fixtures, for the frozen self-hosted
compiler. `tests/support/cgrf_guest.rs` is on both sides. They are inputs to tests, and needn't agree.
