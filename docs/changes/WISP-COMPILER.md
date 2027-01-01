# Wisp Compiler (compile a Wisp module to a Pack package; import packages into Wisp)

**Status**: M0 to M3 shipped (2026-12-06 to 12-09): a Wisp module with contracts compiles
to a package, composed into its bundle by `theater-repl bundle --compile F`. "What
shipped" is next. The plan it was built from (2026-12-06, ticket 0319) follows, lightly
corrected, and below that the October design and B0 (wisp #56), kept as history.
**Related**: [WISP-MODULES.md](WISP-MODULES.md), [WISP-DISTRIBUTION.md](WISP-DISTRIBUTION.md),
granite-crypto (github.com/colinrozzi/granite-crypto: the composition pattern), experiment
doc/wisp-packages (bundles, `--manifest`).

## What shipped

| Milestone | PRs | What |
|---|---|---|
| M0 | #182 | `contract-out` on provides, checked between modules, blaming whoever broke the contract (`wisp/interpreter/contracts.wisp`) |
| M1 | #183 | the runtime split: `wisp/interpreter/runtime.wisp` compiles and runs without the reader or evaluator |
| M2 | #186, #189, #190 | the emitter (`wisp/compiler/src/emit.rs`), contracted provides as typed exports (`wisp/compiler/src/contract.rs`), `bundle --compile F`, and `require` binding a compiled module |
| M3 | #192, #196, #197, #199, #203 | host calls under the actor's grants (`--compile F=iface,iface`), one copy of a module's state, a module's top level run at `require`, strings crossing as bytes |

Usage is in [wisp/actor/README.md](../../wisp/actor/README.md#bundled-packages).

- **Measured** (#186, field's event parser): ~236 µs and 371 steps per event compiled,
  ~6,300 µs and ~6,335 steps interpreted, so ~27x faster and ~17x fewer steps. The
  package was ~700 KB after `wasm-opt`: builtins reached by name keep everything
  reachable.
- **Contracts the compiled boundary carries:** `s32 s64 u16 u32 u64 bool string`, `list<c>`,
  `option<c>`, `result<c e>` and records. Not yet: floats, `u8`, `bytes`, `tuple<c ...>`,
  variants and refinements (`and`, `one-of`). Never: `(or c ...)` outside a variant.
- **A provide the package can't export is refused** when the bundle is built (t-060483): a
  function with no contract, a value (interpreted code would get a copy), a name the module
  only requires, or an accessor without its record. Between modules compiled into one
  package, everything provided is there, as interpreted.
- **An unsuffixed number literal** takes a constructor field's type, `(ticket "c0ffee" 2)`
  for a `u32`, only as the argument itself. Interpreted, it also does inside an `if`, `let` or
  `begin`, and in `list-push`. Compiled, write the suffix there: `2u32`.
- **The shared frontend** reads and expands a module, checks contract shapes and
  resolves lexical bindings. The emitter accepts the forms listed in `emit.rs`.
- **Private macros** can use `defmacro`, `syntax-rules` and `syntax-case` when
  the expansion is in the compiled subset. Compiled modules reject macro exports.
  Importing a transformer would require its definition environment and a link to
  the module that owns its free identifiers.

- **Not built:** importing a package that isn't compiled Wisp
  (`(require x (package "path/to/m.wasm"))`).

## Shared lexical IR

The REPL, module loader, live edits and compiler call `lower-form` in
[`program-ir.wisp`](../../wisp/interpreter/program-ir.wisp). The compiler runs
this code through [the Wasm frontend](../../wisp/interpreter/read-module.wisp)
before Rust sees a module. Expansion runs with the module's own macro table.
It never runs a module initializer. Both execution paths retain source order
and perform initialization in their respective runtimes.

For example, consider `(define (f x) (let (x (+ x 1)) (lambda () x)))`.
The frontend lowers the header to a lambda. Its parameter gets slot 0.
The initializer reads slot 0. The let binds slot 1, and the returned closure
captures slot 1. Renaming either binder leaves these references unchanged.

[`lexical.wisp`](../../wisp/interpreter/lexical.wisp) resolves hygiene keys
before assigning slots. Each slot has a display name and a separate key.
The evaluator uses the key in its lexical environment. The compiled wire
format distinguishes `form-local` from `form-name`. A missing local is an
error. A nested scope allocates above all enclosing slots, so the emitter
can collect captures by intersecting referenced slots with the surrounding
environment. Sibling scopes can reuse slots. Pattern constructors, wildcards
and quoted data introduce no references.

The source checker uses the same resolver on unexpanded function bodies.
It preserves the original let spelling to keep warning offsets accurate,
and skips uses of file-local macros because generated nodes lack source spans.

[`contract-syntax.wisp`](../../wisp/interpreter/contract-syntax.wisp) checks
contract structure before publication. Type lookup, module linking, and the
choice of runtime checks or Pack conversion still belong to each backend.
Module references stay symbolic for recursion and live replacement. A slot
identifies a binder within a scope. It has no meaning across program versions.
The content-addressed root and recursive definition groups in
[Live Wisp programs](../proposals/LIVE-PROGRAMS.md) remain proposals.

## The plan (2026-12-06)

### Summary

Compile a Wisp module to a Pack package, and import Pack packages into Wisp modules (colin, 12-06). A module opts in by stating its interface as **contracts on its provides**, Racket's contract-out: the contracts are checked at the boundary when the module is interpreted, and become the package's pact interface when it is compiled, so a module gives the same answers either way. Inside, it stays ordinary untyped Wisp. Packages link into an actor at bundle time by Pack composition, as granite-crypto does; REPL sessions use a module's source, interpreted, under the same contracts.

Order: **(1)** split the runtime from the evaluator and **(2)** contract-out in require, side by side (they are independent), then **(3)** compile field's eventmodel.wisp to a package and import it in the node bundle, and measure speed and size; **then** decide how far to take the compiler. Ticket 0319; wisp #56 (B0) is the starting point.

### Contracts: a module's interface

A module's interface is its provides with contracts:

    (provide (contract-out
      (event-encode fn<string string string string list<string> list<string> string -> string>)
      (scope-covers? fn<string string -> bool>)))

**The contract language** is the mapping between Wisp values and Pack types, one to one: `s32 s64 f64 bool string bytes`, `list<c>`, `option<c>`, `result<c e>`, `tuple<c ...>`, and the module's own records and variants. **Refinements** (`(and string (max-len 200))`, `(one-of "a" "b")`) are checked at run time in both modes; the pact gets their base type. **`(or c ...)` is interpreted-only**: it describes a value of several shapes, which no Pack type does except a variant, so the compiler refuses a provided function whose contract has an `or` outside a variant. A module to be compiled gives such a function a Pack-shaped interface instead: eventmodel's `event-parse` used to answer either a nine-field list or `(list "error: why")`, and for M2 became `fn<string string string -> result<event string>>` with `event` a record, so neither an error nor a field can be misread by its shape. **Not in contracts:** lambdas, maps, vectors, symbols, untyped values; a provided function whose contract names one can't compile (it can still be provided without a contract, interpreted only). No function contracts inside an argument at first: a callback can't cross a package boundary.

**Checked only between modules,** never within one (as Racket): a call inside a module costs nothing extra. A violation is an error that says who broke the contract: `event-parse: store.wisp passed s32 where string was promised`, or `event-parse returned (list s32 ...) where (list string) was promised` (the module's fault).

### Compiling a module to a package

A module with a contract-out compiles to a Pack package:

- **Exports:** each contracted provide becomes `wisp:<module>/<name>` with the contract's pact signature. The boundary converts by the declared type (marshal.wisp's codec, driven by the contract, not by inspecting values), so a Rust or Granite caller sees an ordinary interface.
- **Inside:** the module's code over the `value` type, specializing the interpreter (wisp #56): emitted as Granite source that calls the runtime directly, compiled by Granite. Closures are data plus a generated dispatch over function ids (Granite has no indirect calls; a switch needs none). Tail calls are Granite's `return_call`.
- **What it carries:** the value type, the heap and refcounting, the builtins its code calls, the codec for its contract's types. Measured: B0's one-function package is 23 KB, 9 KB after wasm-opt -O2; the interpreter's 1.7 MB is nearly all reader, evaluator and dispatch, which a package doesn't carry.
- **Pure AOT** (#56): no reader, no eval in a package. A module that needs `eval` stays interpreted.
- **State:** a module's top-level state lives in its package, one copy per actor that imports it.

### Importing a package into a Wisp module

`(require x (package "path/to/m.wasm"))` imports a package into a Wisp module. Its embedded pact metadata says what it exports; the module sees ordinary functions with those contracts.

- **In a bundle** (`theater-repl bundle`): the bundler composes the package into the actor (Pack's compose, multi-memory, as granite-crypto is composed today) and generates the imports and the calling wrappers from the metadata. Calls are internal: not host calls, not on the chain.
- **In a REPL session:** a running session can't link new wasm into itself. A session requires the module's **source** instead and runs it interpreted, under the same contracts, with the same answers. (A package without source is for bundles only.)
- **Packages from elsewhere:** any Pack package with a pact interface can be imported, Rust or Granite, as long as its types are in the contract language.
- **Pinning:** an imported package is named by path and checked by sha256, as the bundle pins granite-crypto.

### Steps

The step limit bounds a package as it bounds the interpreter: compiled code charges **one step per function call and per loop iteration** (each `return_call` back to itself), from the same budget. A call into an imported package passes the caller's remaining steps and gets back what it used, so `(step-limit N)` still bounds everything an evaluation does, compiled or not. A package that runs out returns an error the caller sees as `evaluation step limit`.

**Compiled code never runs unmetered** (the step limit is each call's DoS bound; lux, tova 12-06). Wisp has no loop construct but recursion, so every loop is a function calling itself, and every function entry charges a step: the emitter has no way to produce a loop that doesn't. Non-tail recursion is bounded by the nesting guard, as in the interpreter (4096). A builtin's internal loop is bounded by the size of its input. One that copies (`list-push`, `cdr`, `string-append`, ...) also charges for what it copies, a step for 64 items or 4096 bytes, compiled or interpreted: otherwise a loop that grows a list takes time by its square on few steps. A scan (`string-index`) is one step at any length. A builtin whose cost isn't bounded by its input must charge per iteration: `equal?` and hashing a map key charge a step for each list they visit, as a list held twice is visited twice. A test for each milestone: a compiled infinite loop ends with `evaluation step limit`, within its budget.

Compiled code does more per step than interpreted code (one step per call, not per form), so a module that ran out interpreted (12-06: a 64-event pull page in eventmodel) fits easily compiled, with the limit still meaningful.

### Memory

Every function entry also checks the package's heap: a call that takes it 256 MiB past where it started, or past 1 GiB, ends with `evaluation memory limit (256 MiB)` or `session memory limit (1 GiB)`, as interpreted code does (`wisp/interpreter/limits.wisp`, t-fae8e2). A package has its own memory, so its limit is its own, beside the interpreter's.

### What a package may do inside an actor (lux, 12-06)

A composed package runs inside the actor, with the actor's grants and the actor's step budget. So:

1. **Its bound can't depend on its cooperation.** The per-call charge holds only for code our compiler emits; a Rust or Granite package charges nothing, and one call into it could loop unbounded. **Until the host bounds the whole actor** (wasmtime fuel or epoch interruption, enforced by Theater: a theater change, for colin), a bundle imports **only Wisp-compiled packages**, plus packages it names explicitly as reviewed: granite-crypto, whose every function's cost is bounded by its input and whose scrypt is bounded by its own limits. Once host fuel exists it is the real bound for all compiled code, and the per-call charge becomes accounting.
2. **It imports only what the bundle names for it.** A package's own host imports would be satisfied by the actor's grants, so a third-party package importing tcp or keys would get them silently. The bundle lists each package's allowed imports (default none: pure computation, like granite-crypto), and the bundler refuses a package that imports more. Same rule as #176's packages: an import nobody granted is refused, not answered.
3. **Its exports stay inside the bundle.** A compiled module's `wisp:<module>/<name>` exports are for the actor's own code. The composite exports only what the actor exports, never a package's: no contract boundary becomes an entry point Theater offers to rpc callers. (compose already scopes a non-entry component's exports; a test checks the built actor's export list.)
4. **Contracts are checks, not trust.** The compiled boundary converts by the declared type and still validates: a malformed or wrong-typed value from a foreign package is an error, never undefined behaviour in the codec. A test feeds the codec wrong-typed CGRF for each contract type.

### Core Wisp work first

Core Wisp work first, each useful on its own:

1. **Split the runtime from the evaluator.** Builtins sit behind one dispatch chain in evaluator.wisp (`apply-builtin`: a string compare per builtin, per call) and are spread through primitives, containers and rpc. A runtime library with one function per builtin, separate from the reader and evaluator, is what compiled code calls; the interpreter can dispatch builtins by number instead of by name.
2. **contract-out in require:** the checks, the error that names the culprit, tests. Useful at once: store.wisp ↔ eventmodel.wisp, the site's modules.
3. **Module semantics pinned down:** what a module's top-level defines and state mean when it is required twice, or compiled into a package (one copy per importing actor).

### Milestones

- **M0: contract-out** in the interpreter (another agent can take it, with this document as spec) and **M1: the runtime split** (beck), in parallel: neither needs the other.
- **M2: compile eventmodel.wisp** to a package: its four provides contracted (`event-parse` and `event-read` answering `result<event string>`, `scope-covers?` a `bool`), its code first-order plus the lambdas it passes to fold. store.wisp imports it in the node bundle. **Done when:** the interpreted and compiled module give identical answers on field's parser cases (the 47 canonical-form cases and the 35 header-rule cases), the node bundle passes field's tests, and the 12-06 pull page fits the step limit with room. **Measured:** speed per event, package size, bundle size.
- **Then decide,** with M2's numbers: the full compiler (every builtin, closures throughout, records and variants), import of non-Wisp packages, the site's modules.

### Risks and what is unknown

- **Speed is unmeasured.** Compiled code over the dynamic `value` type still allocates and dispatches; the gain could be 3x or 50x. M2 measures it before more is built.
- **Contract checks cost** O(data) per cross-module call, interpreted. Only at module boundaries; small next to parsing.
- **The boundary copies.** A package call copies its arguments and result. Fine for an event; a module passing large data back and forth should stay in one package.
- **No callbacks across packages.** A module that takes a function from its caller (a fold over the caller's lambda) can't be compiled as written; it needs a data interface instead.
- **0213 still applies:** a package runs within the actor's grants: never more, and only the imports its bundle names (above).

---

# History: the October design and B0 (wisp #56)

**Status then**: B0 done (target proven). B1 (the emitter) next.
**Started**: 2026-10-11

## Objective

Give **Wisp** a second back-end: compile a module to a **Pack package** (the same
artifact Granite emits), so a dynamic Lisp gets a stable, distributable binary. A
compiled module slots into the exact `require`/distribution boundary already built. The
strategic bet: nail the foundational compile capability, then let others build the
ecosystem (standard library included) on top of stable artifacts.

Mirror Granite's own shape: one shared front-end feeding two back-ends.
`analyze → {codegen, eval}` for Granite; **reader + macros → {tree-walker, wasm}** for
Wisp. Only the back-end differs; the reader (`reader.wisp`) and macro expander are
reused unchanged.

## Decision: pure AOT (not a bundled dynamic image)

A compiled artifact contains the **value representation, allocator, `apply` (dynamic
dispatch), the builtins used, and closure machinery** — but **drops the runtime reader
and evaluator**. Rationale:

- **It loses nothing today.** Wisp has no user-callable `eval`/`read` (only the host
  `evaluate` entry — the REPL's read-eval boundary). Macros are **compile-time**
  (expanded in the shared front-end). So functions + macros all compile; a compiled
  library is identical in power to the same library interpreted.
- **It's what makes compiling worth it.** Bundling the reader+evaluator would make an
  artifact ≈ *the interpreter + a few precompiled functions* — barely different from
  today's actor (interpreter + embedded source), forfeiting the lean-artifact payoff.
- **The dynamic story stays with the interpreter.** Interpret for dynamic/exploratory
  work (the actor we ship); compile for durable/distributable libraries. This is the
  Granite/Wisp philosophy applied *inside* Wisp.
- **Clean future line:** if a runtime `(eval …)` is ever added, modules needing it stay
  interpreted ("needs eval → interpret") — the Granite/Wisp split in miniature.

## Architecture: specialize the interpreter

The runtime already exists. The tagged `value` type (`values.wisp`), `apply-value`, the
builtins, and closures-as-data are all written in Granite in the interpreter. So
**compiling ≈ specializing the interpreter**: for each form, emit code that calls the
runtime with the AST baked in, instead of walking it at runtime. A compiled
`(define add1 (lambda (x) (+ x 1)))` becomes, in spirit, a function over `value` that
builds the argument and calls the runtime numeric primitive — exactly what the
interpreter does per node, minus the dispatch.

### Two grounded constraints (from recon, 2026-10-11)

1. **The runtime must be bundled in-module.** `run --dep` links packages via the
   wasmtime component model with the Graph ABI (CGRF) across the boundary — values are
   **serialized, not shared pointers**. So a `value` cannot be passed by reference to a
   separate "runtime" component. The value/apply/builtins runtime therefore lives in the
   **same module** as the compiled code (pure-AOT keeps that bundle minimal by dropping
   reader/eval). A shared-runtime dependency would require core-wasm module linking with
   shared memory — a possible far-future optimization, not the path.
2. **Closures need indirection Granite source lacks.** Granite's surface exposes no
   `call_indirect`/tables/funcref. First-order code (B0/B1) needs none, so the compiler
   emits **Granite source** there and Granite produces the Pack package. Closures (B2)
   need either a minimal Granite extension (function tables + indirect call — a
   foundational addition that keeps one pipeline and free Pack output) or direct WAT
   emission. **Decided at B2**, with B0/B1 experience.

### Emit strategy

- **B0/B1 — emit Granite source.** The Wisp front-end (reader+macros) yields the AST; a
  codegen walks it and emits a Granite program that `include`s the runtime and defines
  each `define`/first-order `lambda` as a `fn` over `value`, exporting the provided
  ones. Granite compiles it → Pack package. No new Granite features; reuses the real
  runtime and the whole codegen/Pack pipeline.
- **B2+ — closures.** Choose the indirection mechanism (Granite extension vs WAT) once
  first-order compilation is proven end to end.

### Artifact = Pack package

A `(module m (provide f g) …)` compiles to a Pack package exporting `f`, `g`; the
`provide` set is the interface, privates don't escape. It joins the same distribution
story as Granite packages and the `require` boundary (B5).

## Bricks

- **B0 — scaffold + value ABI. DONE.** Proved the target by hand (no emitter yet):
  `wisp/compiler/tests/fixtures/wisp-compiled-add1.wisp` expresses `(lambda (x) (+ x 1))` specialized
  over the real `value` type, `include`s `values.wisp`, compiles to a Pack package, and
  runs → **42** (`wisp/compiler/tests/wisp_compiler.rs`). Findings:
  - `values.wisp` **is includable standalone** — the value runtime is reusable without
    the evaluator (open question resolved).
  - The compile/run path works via `run-module` (core module), not `run` (component
    parser rejects the core-module Pack package).
  - **Boundary finding:** a *raw recursive* `value` return does **not** round-trip the
    plain CGRF decoder ("Root index out of range"); unwrapping to a scalar works. This is
    why the interpreter's `evaluate` export returns a *string*. Compiled modules will
    expose their provided functions through the actor's existing marshal/`any` bridge
    (`marshal.wisp`) rather than raw `value` — settle this boundary in B1/B5.
- **B1 — first-order functions.** Arithmetic, `if`, `let`, calls to other defs + runtime
  builtins, over `value`. No closures, no `eval`. The emitter covers the first-order
  subset of a `(module …)`.
- **B2 — closures.** Closure-conversion (code reference + captured env); decide the
  indirection mechanism (Granite function tables vs WAT). Dynamic `apply`.
- **B3 — tail calls** (`return_call`) so recursion/iteration don't grow the stack.
- **B4 — coverage** to the compilable subset: records/variants/match, traits-as-used,
  strings, the full builtin surface.
- **B5 — wire into distribution.** A compiled module is a Pack package; teach `require`
  to load compiled modules, not just source (and the compiled module's `provide` set is
  its interface). Shares the capability-bounded loader.

## Open questions (tracked, not blocking)

- **Runtime extraction.** Can `values.wisp` + the needed runtime fns be `include`d into
  a standalone Granite program cleanly, or does the runtime need factoring into an
  includable core? (Answered in B0.)
- **Closure indirection (B2):** extend Granite with function tables / indirect call
  (one pipeline, Pack output free) vs emit WAT directly (full control, hand-built
  linkage). Lean toward the Granite extension if it's small.
- **Compiler host:** written in Granite now (natural — the interpreter is); self-hosting
  in Wisp is a later possibility.
- **Driver shape:** where the Wisp front-end runs to produce the AST the emitter
  consumes (reuse the interpreter to read+expand, vs a Rust-side driver).
