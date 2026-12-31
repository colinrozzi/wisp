# Granite + Wisp

This repo holds **two languages**, and the one-liner is: **Granite compiles Wisp.**

**[PRINCIPLES.md](PRINCIPLES.md)** holds the decisions that shape Granite and Wisp, with the reason for each. Read it before changing how things work.

**Granite** is a statically typed, ahead-of-time language that compiles
S-expressions to WebAssembly — WASM instructions nearly 1:1, plus variants and
records, exhaustive `match`, hygienic macros, traits and generics, substructural
linearity, unforgeable capabilities, and type-state. It has S-expression *syntax* but
not Lisp *semantics* (no runtime `eval`, no closures). Granite is the compiler at the
repo root (the `granite` crate + `granite` CLI).

**Wisp** is a small dynamic **Lisp** (closures, a runtime reader, dynamic eval, runtime
macros) written *in* Granite and compiled by it. It lives under `wisp/` and runs as a
Theater actor. This is the actual Lisp. Both languages are first-class.

## Install

The `granite` compiler, with [Nix](https://nixos.org/) (flakes enabled):

```sh
nix profile install github:colinrozzi/wisp
```

or with a recent stable Rust toolchain and a C compiler:

```sh
cargo install --locked --git https://github.com/colinrozzi/wisp granite
```

Either builds it from source, which takes a few minutes, and gives you `granite`:

```sh
granite --version
granite compile prog.wisp                  # writes compiled/prog.wasm
granite run compiled/prog.wasm factorial 5 # calls a function it exports
```

(`install.sh` installs `theater-repl`, the Wisp daemon, not the compiler.)

## Getting started

To work on Granite itself, or run the samples in this repo, enter the
development environment with [Nix](https://nixos.org/):

```sh
nix develop
cargo build --workspace
cargo test --workspace
```

The Nix shell provides Rust, Wasmtime, and native build dependencies. With an
existing recent stable Rust toolchain, Cargo can also be used directly;
native dependencies include a C/C++ toolchain, pkg-config, and OpenSSL.

Compile the sample program (`cargo run -p granite --` runs the compiler you just
built; an installed `granite` takes the same arguments):

```sh
cargo run -p granite -- compile examples/prog.wisp
```

This writes `examples/compiled/prog.wasm`. Call any function it exports, by name:

```sh
cargo run -p granite -- run examples/compiled/prog.wasm factorial 5
# 120
```

Arguments are read by the types the function declares: numbers, `true`/`false`, and
strings. A wrong name or argument is answered with the signatures the module has. A
function whose parameter is a list, record or other compound can't be called from the
command line; export one that builds the value and calls it. Results of any type print.

The compiler embeds interface metadata in the module. Request readable output
explicitly:

```sh
cargo run -p granite -- compile examples/prog.wisp target/prog --emit-wat --emit-pact
```

An explicit output stem is relative to the current working directory. Without
one, outputs go into `compiled/` beside the source.

## Language

Functions declare parameter and return types; Wasm instructions are directly
available as expressions:

```lisp
(export
  (fn double ((x s32)) s32
    (i32.mul x (i32.const 2))))

(export
  (fn factorial ((n s32)) s32
    (if (i32.eq n (i32.const 0))
      (i32.const 1)
      (i32.mul n (factorial (i32.sub n (i32.const 1)))))))
```

Granite supports:

- Numeric types (`s32`, `s64`, `f32`, `f64`, `u8`, `u16`, `u32`, `u64`), `bool`,
  strings, lists, tuples, `unit` (its value is `(tuple)`), records, variants, options, and
  results. See [Numbers and bool](#numbers-and-bool).
- Lexical bindings, conditionals, pattern matching, recursion, memory operations,
  globals, and function imports/exports.
- `defmacro`, hygienic `syntax-rules`, and procedural `syntax-case` macros.
- Traits, instances, generic specialization, and derived record equality.
- Contracts on functions, `(requires ...)` and `(ensures (r) ...)`, checked at run time
  but not proved yet ([the plan](docs/proposals/VERIFICATION.md)). See
  [Contracts](#contracts).
- Typed Theater actors: [docs/TYPED-ACTOR.md](docs/TYPED-ACTOR.md) is a small one, from
  source to a running actor.
- `(include "relative/path.wisp")` for source inclusion. The numeric standard
  library in `std/num.wisp` supplies operators such as `+` through traits.

### Types

A type with arguments is written `name<argument ...>`, with spaces between the arguments:

```lisp
(fn map<T U> ((f fn<T -> U>) (xs list<T>)) list<U>
  (map-go f xs (i32.const 0) (list-new U)))

(fn sum<T> ((xs list<T>)) T
  (where Add<T> Zero<T>)
  (fold + (zero) xs))

(variant tree<T> (leaf T) (branch list<tree<T>>))
```

- `fn<T U -> V>` is the type of a function, and `(fn name<T> ...)` declares type
  parameters. Constraints on them go in `where`, after the return type.
- `<` opens type arguments only right after a name, with no space. `(< a b)`, `(<= a b)`
  and names like `string->bytes` are what they look like. So a name can't contain `<`
  after its first character.
- It is another way to write a list: `list<T>` reads as `(list T)`, `fn<T -> U>` as
  `(-> T U)`, and `(fn f<T> (params) ret body)` as `(fn f (params) ret (where T) body)`.
  Macros see the lists, and code written that way still compiles.

Wisp reads the same syntax.

See [examples/](examples/), [test fixtures](tests/fixtures/), and the
[standard library](std/) for executable examples.

`examples/wisp-compiler.wisp` is a Granite compiler written in Granite. It is a bootstrap
demo, frozen at its fixpoint: it compiles itself to byte-identical output, and does not
get the Rust compiler's new features
([details](docs/changes/SELF-HOSTED-PARITY.md)).

### Numbers and bool

- **Literals:** `5` is `s32` and `2.5` is `f64`; a suffix picks another type (`5s64`,
  `2.5f32`, `5u8`, `5u16`, `5u32`, `18446744073709551615u64`), and an unsigned literal
  must be in its type's range. `true` and `false` are `bool`.
- **`u32` and `u64`** use the Wasm instructions of their width: `(i64.add a b)` on two
  `u64`s gives a `u64`. Signed and unsigned operands don't mix, and an instruction that
  reads a sign (`i32.lt_s`, `i64.div_s`) refuses unsigned ones: use `i32.lt_u`,
  `i64.div_u`.
- **`u8`, `u16` and `bool`** are read as `s32` by the `i32` instructions. The result is
  an `s32`; a cast brings it back, wrapping: `(u16 (i32.add a b))`.
- **Comparisons give `s32`** (1 or 0), whatever they compare. `if` takes that or a
  `bool`; to return or store one as a `bool`, write `(bool (i32.lt_s a b))`. Combine
  them with `i32.and`, `i32.or` and `i32.xor`.
- **Casts** `(u64 x)` convert between any two of these types.
- `std/num.wisp` has `+ - * / < > =`, `zero` and `one` for `s32`, `s64`, `f32` and
  `f64`. `std/unsigned.wisp` includes it and adds the unsigned types, which wrap at
  their own width, and `=` for `bool`.

### Match

```lisp
(record point (x s32) (y s32))
(variant shape (dot point) (line point point) (blank))

(fn f ((r result<shape string>)) s32
  (match r
    ((ok (dot (point x y))) (i32.add x y))
    ((ok other) 1)
    ((err e) (string-len e))))
```

- A part of a pattern is a name, which takes whatever is there, `_`, which takes it and binds
  nothing, or a pattern it has to match.
  A record is matched as a one-case variant named after it.
- The first arm that matches is taken, and the wildcard `(_)` only when no other does.
- Every value needs an arm: without `((ok other) 1)`, that one is refused with
  `non-exhaustive match: missing (ok (line _ _))`.

### Contracts

```lisp
(fn half ((n s32)) s32
  (requires (> n 0))
  (ensures (r) (== (* 2 r) n))
  (i32.div_s n 2))
```

A call that breaks one stops: `granite eval` reports an error, and compiled code traps in
a function named after the clause, which any wasm backtrace shows:

```
contract failed: requires (> n 0) of 'half', at prog.wisp:2:13
```

`--contracts`, on `compile` and `eval`, says which are checked: `off`, `requires` (the
default) or `all`, which adds `ensures`. `GRANITE_CONTRACTS` overrides it.

## Memory

Compiled code (`granite compile`) manages its heap itself: each object carries a
small header with a reference count, and an object is freed when its last
reference goes (on by default; `--no-rc` or `GRANITE_RC=0` builds the old heap,
which never frees; see [docs/proposals/MEMORY.md](docs/proposals/MEMORY.md)). The memory starts small
and grows as the heap needs it. For a program this means:

- **Values are immutable.** `(list-push xs v)` returns a list with `v` added and
  leaves `xs` unchanged; it writes in place only when nothing else can see `xs`
  (its count is 1), so threading an accumulator through a loop costs O(1) per
  push. `string-append` works the same way.
- **The heap has no cycles,** and that is what lets reference counting reclaim
  everything: an object only ever points at objects that existed when it was
  built.
- **No mutable cells without a cycle plan.** A feature that lets a value be
  changed after it is built (a `set!`, a mutable box or list, `letrec`) could
  make a cycle (closure → environment → box → closure), and reference counting
  never frees a cycle. Such a feature must refer back *by name* through a table a
  global owns (as top-level recursion does today), or bring its own cycle
  collector.
- **In-place list writes are the one exception.** `(list-set! xs i v)`,
  `(list-push! xs v)` and `(list-truncate! xs n)` change a list in place whatever
  its count, so every reference sees the change, and each gives the new length.
  `list-set!` traps on an index out of range; `list-truncate!` drops the cut
  elements. They are for a container that owns its list outright and copies it
  on the way out (Wisp's vectors and maps). Their cycle plan is none: a list
  that comes to hold itself is never freed. The tree-walking `granite eval` has
  no shared lists and refuses them.
- **Raw memory is manual.** `heap-alloc` returns a block the program frees with
  `heap-free`; raw blocks are never counted. `string-addr`/`any-addr` give the
  address of a counted object, valid until the end of the enclosing `let` (or the
  function); `string-from-addr`/`any-from-addr` copy bytes into a new object.
- **Debugging:** `--debug-heap` (or `GRANITE_DEBUG_HEAP=1`) poisons freed blocks,
  traps on a use after free or a double free, and with reference counting checks
  every count against the heap after each export call (`__granite_heap_verify`).
  `__granite_heap_stats` reports live bytes and blocks.

## Wisp — the interpreted Lisp

**Wisp** is a small dynamic Lisp written in Granite (`wisp/interpreter/`), running inside
one persistent Wasm instance:

```sh
cargo run --manifest-path wisp/compiler/Cargo.toml --example interpreter
# wisp> (define add-two (lambda (x) (+ x 2)))
# #<closure>
# wisp> (add-two 40)
# 42
```

This local interpreter has no Theater under it. The standard library is built in
(`(require list "std/list.wisp")`), but verbs that need a host, such as `(log "hi")` or
`(now)`, answer `(err ...)`; for those, use the `theater-repl` daemon below.

It supports lexical closures, persistent definitions, typed functions, records,
variants and pattern matching, s32/s64/f32/f64 and u8/u16/u32/u64 arithmetic and casts, unit, recursion,
typed lists/options/results/tuples, Lisp lists, typed globals, and recoverable errors.
Generic functions, trait instances, and higher-order arguments run directly in the
interpreter, including the algorithms in `std/list.wisp`. Record equality can be
derived with `(derive Eq Type)`.
Persistent `defmacro` templates support quasiquotation and splicing; hygienic
`syntax-rules` supports literal patterns and nested ellipses. Procedural
`syntax-case-lambda` adds guards and computation during expansion.
Source files can be loaded as command-line arguments, with relative `include`
directives resolved from each file's directory.

Wisp values are immutable like Granite's: `(list-push xs v)` returns the longer
list and leaves `xs` as it was, so use the result.
The exceptions are vectors and hash maps, which change in place and are
shared, as in Scheme (`vector-set!`, `map-set!`; see
[wisp/interpreter/README.md](wisp/interpreter/README.md#vectors-and-hash-maps)).

Wisp is deliberately *not* a full Scheme: no `set!`, `call/cc`, `letrec`/named-let,
varargs/`apply`, or numeric tower (fixed-width numerics only). It is closures + macros
+ runtime `eval` over a tagged dynamic value, shaped to echo Granite's surface.

The [Wisp Theater actor](wisp/actor/README.md) runs the same evaluator through a real
actor mailbox, with a local socket REPL and RPC discovery — the `theater-repl` daemon
drives it. In any folder, run
`theater-repl serve` in one terminal and `theater-repl eval '(+ 1 2)'` in another; an agent
uses `theater-repl-mcp`, which runs the daemon for as long as the agent does. See [wisp/interpreter/README.md](wisp/interpreter/README.md).

## Execution and ABI status

The current compiler emits **raw Wasm modules using the Pack/Graph ABI**.
Exported functions exchange encoded values through memory using four pointer/
length parameters; they do not expose their source-language signatures directly
to `wasmtime --invoke`.

The CLI has two execution commands:

- `run` calls an export of a module `compile` wrote, converting arguments and result
  by the interface embedded in it. `--dep math=path/to/math.wasm` satisfies the
  imports from `math` with another compiled module.
- `run-module` runs any core Wasm module, with raw i32 arguments. For a compiled
  module it passes nothing, or one string with `--input`. Prefer `run`.

The compiler metadata encoder, both runners, and Rust-backed REPL use CGRF v3
through Packr (imported as `pack`). The version is pinned once, in the root
`Cargo.toml` under `[workspace.dependencies]`. Recompile older `.wasm` artifacts
before using them with these runners; changing an old artifact's header alone
does not update its generated encoding code.

For example, execute a string-returning export or start the REPL:

```sh
cargo run -p granite -- compile examples/string-return-test.wisp target/greet
cargo run -p granite -- run target/greet.wasm greet
# Hello from wisp!
cargo run -p wisp-repl
# wisp> (i32.add 40 2)
# S32(42)
```

Every type above crosses an export or import, nested up to 128 levels; a variant may
also contain itself. What can't cross is refused when compiling: a record that
contains itself other than through a variant, a resource or capability, and an `any`
anywhere but as the whole result or an export's one parameter.

A host calls an export with a tuple of its arguments. An only argument may also come
without the tuple around it, unless it is itself a tuple: a function of one
`tuple<string s32>` takes `(("a", 1))`, and refuses `("a", 1)`, which is two arguments.
Imports send their arguments by the same rule.

Primitive lists use packed CGRF Array nodes; lists of compound values use graph
nodes. Packr map/set values are not yet Wisp language types.

## Project layout

| Path | Purpose |
| --- | --- |
| `src/compiler/` | Granite compiler pipeline (one file per stage) + the `eval` back-end |
| `src/lib.rs` | Public compiler library (`granite` crate) |
| `src/main.rs` | The `granite` CLI (`compile`, `eval`, `run`); `src/run.rs` is `run` |
| `examples/wisp-compiler.wisp` | Self-hosted Granite compiler (Granite in Granite), a frozen bootstrap demo |
| `std/` | Granite standard library sources |
| `tests/` | Granite language + self-hosting integration tests |
| `wisp-repl/` | Granite's host-side typed REPL |
| `wisp/interpreter/` | **Wisp** — the dynamic Lisp, written in Granite |
| `wisp/compiler/` | The `wisp-compiler` crate: compiled Wisp, and a local host for the interpreter |
| `wisp/actor/` | The Wisp Theater actor + the `theater-repl` daemon |
| `docs/changes/`, `docs/proposals/` | Implementation notes and design proposals |

The root workspace contains `granite` and `wisp-repl`. Wisp is outside it and uses Granite as
another project would ([docs/proposals/GRANITE-BOUNDARY.md](docs/proposals/GRANITE-BOUNDARY.md)):
`wisp/compiler/` is a workspace of its own, and so is the Wisp Theater daemon
(`wisp/actor/theater-repl/`), so its Theater dependencies do not
prevent building or testing Granite.

## Development checks

```sh
cargo fmt --all -- --check
cargo clippy --workspace --all-targets --all-features -- -D warnings
cargo test --workspace
```

Run a focused suite with `cargo test -p granite --test generics`. The self-hosting
suite includes `test_bootstrap_fixpoint`, which checks that two successive
generations of the self-hosted compiler produce byte-identical WAT:

```sh
cargo test -p granite --test self_hosted test_bootstrap_fixpoint -- --nocapture
```

Self-hosting tests need substantially more memory and stack than ordinary
language tests. Build and scratch outputs belong under `target/`; generated
`compiled/` directories and local `.direnv/` state are ignored. Keep intentional
WAT/WIT snapshots under `tests/fixtures/`.
