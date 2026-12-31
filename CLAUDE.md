# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working with code in this repository.

## Project Overview

This repo holds **two languages**, and the one-liner is: **Granite compiles Wisp.**

- **Granite** — a statically typed, ahead-of-time language that compiles
  S-expressions to WebAssembly. It has S-expression *syntax* but not Lisp
  *semantics*: no runtime `eval`, no first-class closures, everything is checked and
  compiled ahead of time. It exposes WASM instructions nearly 1:1, plus scalar types
  (s32/s64/f32/f64/u8/u16/u32/u64/bool), variants and records, exhaustive `match`,
  generics, traits/instances, substructural linearity (`lin`/`aff`), unforgeable
  capabilities, and type-state. **Granite is the compiler at the repo root** (the
  `granite` crate + `granite` CLI). It is the foundation.
- **Wisp** — a small dynamic **Lisp** (runtime reader, closures, dynamic values,
  runtime macros) that is *written in Granite and compiled by it*. It lives under
  `wisp/` and runs as a Theater actor. This is the dynamic Lisp. It is deliberately
  *not* a full Scheme — no `set!`, `call/cc`, `letrec`/named-let, varargs/`apply`, or
  numeric tower (fixed-width `s32/s64/f32/f64` only); closures + macros + runtime
  `eval` over a tagged value type, shaped to echo Granite's surface.

Both are first-class, on purpose: Wisp for fast interactive/exploratory work and
short-lived actors; Granite for typed actors built to last. (The name "Granite" is for
New Hampshire, the Granite State.)

### Repository layout

- `src/` — the **Granite** compiler (Rust): the `granite` crate + `granite` CLI.
- `std/`, `examples/`, `tests/` — Granite's stdlib, examples, and test suite.
- `wisp-repl/` — Granite's host-side typed REPL (Rust).
- `wisp/interpreter/` — **Wisp**, the dynamic Lisp, implemented in Granite (reader,
  values, evaluator, printer, macros, …).
- `wisp/compiler/` — the `wisp-compiler` crate (its own workspace): compiled Wisp, a local host
  for the interpreter, and the tests of both. All of Wisp uses Granite only by what is at the
  `granite` crate's root (`docs/proposals/GRANITE-BOUNDARY.md`); a test there holds it to that.
- `wisp/actor/` — the Wisp Theater actor (`actor.wisp` → `actor.wasm`, which
  `(include)`s `wisp/interpreter/evaluator.wisp`) and the `theater-repl` daemon
  (`wisp/actor/theater-repl/`, crate `theater-repl`, its own workspace).
- `wisp/std/`, `wisp/examples/` — Wisp's standard library (built into the daemon) and
  example services.

### Pack Packages (Not WASM Components)

Granite targets **Pack packages**, not standard WebAssembly Components:

| Aspect | Standard WASM Components | Pack Packages |
|--------|-------------------------|---------------|
| **ABI** | Canonical ABI | Graph ABI (CGRF) |
| **Types** | WIT | wit+ (recursive types) |
| **Runtime** | wasmtime component model | Pack/Theater |

**Why Pack?** Recursive types like `variant sexpr { sym(string), lst(list<sexpr>) }`
are essential for a Lisp (and for Granite's own ADTs). Pack's wit+ and Graph ABI
support this natively. See the [Pack crate](../pack) for the runtime.

## Common Commands

```bash
# --- Granite (the compiler, at the repo root) ---

# Compile a source file to a .wasm Pack package (-> <dir>/compiled/<stem>.wasm)
cargo run -- compile <source.wisp> [out-stem]
cargo run -- compile <source.wisp> --emit-wat --emit-pact   # also write readable views

# Evaluate a source file with the tree-walking interpreter (no compile step).
# Runs the full front/middle (so the type system still applies), then interprets a
# nullary entry (default `main`). Imported calls hit a built-in stdio host.
cargo run -- eval <source.wisp> [--entry NAME]

# Call an exported function of a compiled package; arguments (numbers, bools, strings)
# are read by the types it declares
cargo run -- run <package.wasm> <function-name> <args...> [--dep <module>=<dep.wasm>]

# Granite's host-side typed REPL
cargo run -p wisp-repl

# --- Wisp (the dynamic Lisp, as a Theater actor) ---

# Rebuild the Wisp actor (wisp/actor/actor.wasm, generated, not in git) without
# building the daemon. Building the daemon generates it too (its build.rs).
bash wisp/actor/build.sh

# Interactive Dynamic Wisp REPL (spawns the Wisp actor, evaluates the Lisp live)
cargo run --manifest-path wisp/actor/theater-repl/Cargo.toml -- repl

# --- Development ---
cargo fmt --all && cargo clippy --locked --workspace --all-targets --all-features -- -D warnings
cargo test --workspace            # Granite's suite (root crate + wisp-repl)
cargo test --manifest-path wisp/compiler/Cargo.toml   # Wisp's: the interpreter, compiled Wisp
```

The installed binary is `granite`; `cargo run --` at the root invokes it (the one
root bin). The two interpreters are distinct: `granite eval` / `wisp-repl` run
**Granite** (typed, no closures); `theater-repl repl` runs **Wisp** (the dynamic
Lisp — `(define f (lambda (x) (+ x 2)))` → `#<closure>`).

## Architecture (Granite compiler)

### Pipeline

`src/main.rs` is the CLI (`compile`, `eval`, `run`, `run-module` subcommands) and the
wasmtime runtime under the last two; `src/run.rs` is `run`, which reads the interface
embedded in the module to convert arguments and results.

`src/compiler/` is the pipeline, one file per stage (each submodule does
`use super::*` and keeps items `pub(crate)`):

- `mod.rs` — the AST / data model (`Type`, `Expr`, `SExpr`, `Program`, …), `compile()`,
  `analyze()` (the shared front/middle: tokenize → parse → expand → lower →
  type-check → typed `Program`), and shared helpers.
- `tokenizer.rs` — `tokenize()`: source → `Token` stream.
- `parser.rs` — `parse_sexpr()` → `SExpr`; `parse_program()`/`parse_expr()` → typed
  `Program`/`Expr`.
- `type_syntax.rs` — the `<>` forms, read as lists: `list<T>` → `(list T)`; its tests hold
  Granite to the table of what it shares with Wisp's reader (`src/shared_syntax.rs`).
- `macros.rs` — defmacro, syntax-rules, syntax-case, pattern matching.
- `patterns.rs` — a `match` pattern inside a pattern, or on a record: what it binds, and whether
  every value has an arm. Both back-ends try the arms in order (`match_arms`).
- `lower.rs` — `expand_generics()`/`Lowering`: monomorphize generics/traits, expand
  `derive`, resolve generic ADTs by name.
- `typecheck.rs` — `check_expr()` (inference with numeric widening; its errors are placed
  by the `Expr::At` locations `parse_expr` leaves, stripped before either back-end) and
  `check_fn_linearity()`/`linear_uses()` (the substructural checker).
- `contracts.rs` — `requires`/`ensures`: their operators (`ContractOp`), parsing, typing and
  the purity check. (Wisp's contract-out is in `wisp/compiler/src/contract.rs`.)
- `contract_checks.rs` — writes contracts into the typed `Program` as ordinary code, before
  either back-end (`contract_int.wisp`: their integers beyond 64 bits).
- `codegen.rs` — `generate_wat_pack()` (the one code generator), `generate_pact()`, CGRF/Pack encode+decode glue.
- `heap.rs` — the heap runtime it emits: block headers, size-class allocator, growth, debug heap.
- `rc.rs` — reference counting: ownership, borrowing, drop functions, the heap verifier.
- `eval.rs` — the tree-walking **back-end**: the dual of codegen. `analyze()` + eval.
  `Value`, `Host` (imported calls dispatch here), `eval_source*`, `eval_repl_expr*`.
- `repl.rs` — `ReplSession`: the shared REPL abstraction (accumulate `(fn)`/`(define)`,
  evaluate expressions, host supplied per-`feed`). Used by `wisp-repl`.

`compile()` = `analyze()` + codegen; `eval_source()` = `analyze()` + eval. So the
compiled and interpreted paths share the entire front/middle and type system; only the
back-end differs.

### Key data structures

- **Type** — `S32`/`S64`/`F32`/`F64`, `U8`/`U16`/`U32`/`U64`/`Bool`, `Str`,
  `Record(name)`, `Variant(name)`, `Option`/`Result`/`List`/`Tuple`, `Resource`,
  `Borrow`.
- **Expr** — the AST (literals, `Var`, `Call`, `WasmInstr`, `If`, `Let`, `Match`,
  record/variant construction + access, list/string ops, `WithCap`/`BorrowCap`, …).
- **Program** — functions, imports, exports, globals, records, variants, resources,
  capabilities, data segments.
- **Parameter** carries a `Multiplicity` (`Un`/`Aff`/`Lin`) for the substructural axis.

## Language Features (Granite)

Functions: `(fn name ((param type) ...) return-type body)`
**Types with arguments:** `list<T>`, `result<list<u8> string>`, `fn<T U -> V>`; spaces between arguments, not commas. Reader sugar for `(list T)` and `(-> T U V)`, which stay valid and are all that macros and later stages see (`type_syntax.rs`; Wisp's `reader.wisp` has the same rules). A `<` opens type arguments only right after a name, so `(< a b)`, `<=` and `string->bytes` are symbols.
Generics: `(fn name<T U> (params) ret body)` is a template, monomorphized per concrete type. Constraints go in a clause after the return type: `(where Ord<T> Convert<T U>)`. The sugar puts `T` in that clause too, so the list form is `(fn name (params) ret (where T U) body)`.
Higher-order functions: a parameter typed `fn<arg... -> ret>` takes a function *name*, resolved at compile time — `(map f xs)` specializes to `map--f--T` with `f` inlined (defunctionalization; no runtime closures).
Imports/Exports: `(import module func ((param type) ...) return-type)`; `(export name)` or `(export (fn ...))`.
**Variants/records:** `(variant name (case payload...) ...)`, `(record name (field type) ...)`; both may be generic (`(variant Name<T ...> ...)`), monomorphized by name in lowering.
**Match:** `(match e ((case part...) body) ...)` — exhaustive; a part is a name, `_` (binds nothing) or a pattern, `((ok (point x y)) body)`; a record is matched as a one-case variant. The first arm that matches is taken, the wildcard `(_)` only when no other does.
**Traits/instances:** `(trait Name<T ...> (fn method (params) : ret) ...)` + `(instance Name<Type ...> (fn method ... body) ...)`; resolve at compile time, expected type disambiguates return-typed methods.
**Deriving:** `(derive Trait Type)` generates an instance at compile time (`Eq` on records and variants).
**Substructural:** `lin<T>` = used exactly once, `aff<T>` = at most once; checker-only (erases to `T`). A variant case payload may be `lin<T>`/`aff<T>` — type-state (a linear value whose structural type narrows on `match`).
**Contracts:** `(requires c ...)` then `(ensures (r) c ...)` between the return type (and `where`) and the body. Checked at run time in both back-ends: `requires` by default, `ensures` with `--contracts all` (`GRANITE_CONTRACTS` overrides). Inside one: `and or not ==> ==`, `+ - *` and `< <= > >=` on unbounded integers, `(forall (i lo hi) c)`, `(exists (x xs) c)`; no impure calls. See `docs/proposals/VERIFICATION.md` §2.
**Capabilities:** `(capability Name)` declares an unforgeable linear resource; `(with-cap (c Name) body)` mints it (RAII, released strictly last), `(& c)` borrows without consuming, `(release-cap c)` is the terminal consumer.
**Macros:** `(defmacro name (params...) template)`; quasiquote `` `expr ``, unquote `,expr`, splice `,@expr`.
**Globals:** `(global $name type mut|const init-value)`, `(global.get $name)`, `(global.set $name value)`.
**WASM ops (explicit, exact-type):** arithmetic `(i32.add a b)`; comparisons `(i32.lt_s a b)` (→ s32 0/1); constants `(i32.const 42)`; conversions `(i64.extend_i32_s x)`; memory `(i32.load addr)`, `(memory.grow pages)`.
Conditionals: `(if cond then else)` — cond must be s32 or bool. Let: `(let (name value) body)`.
Casts: `(s32 expr)`, `(f64 expr)`, … Includes: `(include "path.wisp")` (relative to the including file; e.g. `(include "std/num.wisp")`). Comments: `; to end of line`.
Strings: `"..."` with escapes `\n \t \r \e \0 \" \\` and `\xHH`. The compiler keeps literals as UTF-8 text, so `\x80`–`\xFF` become the two-byte UTF-8 encoding of U+0080–U+00FF, not one raw byte (the Wisp reader gives one raw byte). Any other escape, and an unclosed string, is an error.
Raw strings: `#"..."#` is everything up to the first `"#`, exactly, with no escapes; `##"..."##` (any number of `#`, the same at both ends) for text that contains `"#`. Both languages have them (`raw_string` in `tokenizer.rs`, `raw-hashes` in Wisp's `reader.wisp`).

### Type system notes
- Numeric literal defaults: integers `s32`, floats `f64`. Suffixes: `42s64`, `3.14f32`, `5u8`/`5u16`/`5u32`/`5u64` (range-checked). `true`/`false` are `bool`.
- WASM instructions require exact type matches — no implicit unification. `(i32.add x y)` needs both `s32` or both `u32` (and gives that type back; `lookup_wasm_instr_for`); `_s` instructions refuse unsigned operands. `u8`/`u16`/`bool` are read as `s32`.
- Comparisons return `s32` 0/1; `(bool (i32.lt_s a b))` makes one a `bool`.
- Type checking (and the substructural checker) run before codegen *and* before eval.

## Wisp (the dynamic Lisp)

`wisp/interpreter/` is a small dynamic Lisp written in Granite (closures + macros +
runtime eval over a tagged value type; not a full Scheme — see the overview):
- `reader.wisp` parses S-expressions from a string **at runtime** (what makes it dynamic),
  and is the one definition of Wisp's syntax: the compiler reads Wisp with it too,
- `values.wisp` defines the dynamic `(variant value …)` with `closure`/`symbol`/`builtin`/…,
- `evaluator.wisp` is an environment-based tree-walking `eval`/`apply` with closures.

`wisp/compiler/` compiles a Wisp module: `read.rs` reads it by running Wisp's own `reader.wisp`,
compiled to wasm (`read-module.wisp`), `emit.rs` turns those forms into Granite source, and
`contract.rs` and `package.rs` make its contracted provides a package's exports.

`wisp/actor/actor.wisp` wraps it as a Theater actor: it exports `evaluate(source)` plus
inbound-event callbacks (`handle-tick`, `handle-send`, tcp `on-data`/`on-close`,
lifecycle `handle-actor-event`) that dispatch to user-defined handlers in the live
session (`interpreter/rpc.wisp`). The `theater-repl` daemon (`wisp/actor/theater-repl/`)
spawns this actor and drives it; because the session *is* a Theater actor, inbound
events and host calls are native.

Granite's `Host`/`EvalSession`/`TheaterHost` infra (in the daemon crate and
`src/compiler/eval.rs`) is dormant groundwork for a possible future "live Granite in a
Theater actor" — not currently on the `theater-repl` path.

## Testing

`cargo test --workspace` runs Granite's suite from `tests/*.rs` (tokenizer, parser,
pattern_match, codegen, string_ops, eval, repl, type_state, linearity, capabilities,
generics, derive, cgrf, …). `wisp/compiler/tests/` has the `interpreter_*` tests that compile the
Wisp Lisp, and compiled Wisp's.
Each compiles source to `.wasm` and runs it under wasmtime (or evaluates it), checking
the result. The `theater-repl` daemon has its own suite (`cargo test --manifest-path
wisp/actor/theater-repl/Cargo.toml --test theater_host`).

- **Output ABI**: an exported function is called as `(in_ptr, in_len, out_ptr_ptr,
  out_len_ptr)`. The callee allocates the output buffer, writes its address into
  `out_ptr_ptr` and length into `out_len_ptr`. The result is CGRF-encoded: after the
  pointer, an s32 payload sits at `+24` (16-byte CGRF header + 8-byte node header); a
  string has length at `+24`, bytes at `+28`.
- **Big stack**: the Wisp interpreter recurses deeply (the reader recurses per
  character), so the `interpreter_*`/`self_hosted` tests run on a 1 GiB thread via
  `run_big_stack` rather than the default 2 MiB test stack.

Test fixtures live in `tests/fixtures/` for manual `cargo run -- compile` checks.

CI runs quick checks on pull requests and everything on main; see `CONTRIBUTING.md`.

## Coding Style

- Rust 2024 edition, standard formatting (4-space indent).
- snake_case for functions/variables, CamelCase for types.
- Helper grouping: `tokenize_*`, `parse_*`, `gen_*`, `check_*`.
- Short imperative commit messages (~50 chars): "add s64 support", "fix type widening".
- Keep compiler stages clearly separated: tokenize → parse → type-check → codegen/eval.

## Output Files

By default, compiling `examples/prog.wisp` writes one file, in a `compiled/` subfolder
next to the source (Racket-style), so source directories stay clean:
- `examples/compiled/prog.wasm` — the Pack package. It embeds the interface metadata
  (CGRF), so it is the one true artifact.

Two optional human-readable **views** (off by default; derivable from the wasm):
- `--emit-wat` → `examples/compiled/prog.wat` — readable WAT disassembly.
- `--emit-pact` → `examples/compiled/prog.pact` — text interface (also embedded as CGRF).

An explicit out-stem (`compile prog.wisp path/name`) is used verbatim (relative to the
current directory), bypassing the `compiled/` default. The output directory is created
if missing. `compiled/` is gitignored.
