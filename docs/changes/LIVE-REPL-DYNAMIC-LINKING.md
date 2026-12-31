# Live REPL via WASM dynamic linking

> **`crates/` is gone** (removed 2026-12-31, ticket t-2b1b5e): it no longer built. What this
> file says about it is history; the code is [in git at 05f62a6](https://github.com/colinrozzi/wisp/tree/05f62a6bb0401000d4bcc3828903711966f146b1/crates).
> For a REPL now, see [wisp/actor](../../wisp/actor/README.md) or run `cargo run -p wisp-repl`.

**Status**: M1 ✅ + M2 ✅ + M3 ✅ + M4 ✅ — live image complete
**Started**: 2026-08-22
**Related**: [WISP-REPL-ARCHITECTURE.md](WISP-REPL-ARCHITECTURE.md) (the current REPL),
[GENERICS-AND-TRAITS.md](GENERICS-AND-TRAITS.md) / [DERIVING.md](DERIVING.md) (the
language features the image must keep supporting).

## Objective

Turn the REPL into a **live image**: definitions and values survive between lines, and
each new line compiles **only itself** and joins a world that never resets.

```
wisp> (define p (point 1 2))
wisp> (point.x p)      ; reads the SAME p, still on the heap
=> 1
```

This is a Lisp/Smalltalk image built on WebAssembly. It also *drives wisp*: it forces
imported memory, a shared heap, and cross-module linking — muscles a serious language
needs anyway.

## Why the current REPL is not live

`eval_expression` (`crates/test-runtime/src/main.rs`, ~3033) **recompiles the whole
world every line**:

- each `(define x 5)` is re-inlined as `(i32.const 5)` into the next expression
  (main.rs ~3173), so only *constants* survive — never a record, list, or mutated value;
- every prior `(fn …)` is re-accumulated as source text (main.rs ~3047) and recompiled;
- each eval builds a **fresh** `Engine`/`Store`/`Instance` (main.rs ~3375) whose module
  **defines its own memory**, so the heap is wiped every line.

Two costs: no real state, and O(n) recompile per line (O(n²) per session).

## Why WASM makes an image hard — and the way through

Two WASM facts cause the problem:

1. **A module is closed after instantiation** — you cannot add a function to a running
   instance. So a new `(fn …)` cannot be injected into the running world.
2. **Each instance owns its own linear memory** — a fresh module gets a fresh, zeroed
   heap, and a wisp pointer is just an `i32` offset into *one* memory.

The escape is that **memory, globals, and functions can be imported**. So:

- one **shared `Memory`** (host-owned) is imported by every line → the heap persists;
- one **shared `$__heap_ptr` mutable global** (host-owned) is imported by every line →
  the bump allocator never resets, so allocations keep growing across lines;
- prior definitions are reached by **imports wired, at instantiation, to the exported
  functions of the still-alive prior instances** — the host's symbol table is the
  image's namespace, and the shared memory makes cross-instance pointer arguments valid.

### The linking seam already exists

The self-hosted compiler (`examples/wisp-compiler.wisp`) returns its output as a **WAT
string**; the host assembles it with `wat::parse_str` (main.rs ~3370). The host already
rewrites that string — exporting memory, injecting globals, adding data segments,
wiring Pack imports (main.rs ~3209–3361). Dynamic linking is **more of the same
rewrite**, so the first milestones need **no change to the self-hosted compiler**.

### Facts this plan relies on (verified 2026-08-22)

- Self-hosted compiler emits `(memory (export "memory") 1)` and
  `(global $__heap_ptr (mut i32) (i32.const 49152))`; the bump heap starts at byte
  **49152** (`examples/wisp-compiler.wisp` ~1498, ~1513).
- Below 49152 the REPL places **string data segments** at fixed low addresses
  (`preprocess_string_literals`) — this region must be reserved and, for the image, its
  allocation pointer must also persist (see M1 risk).
- The compiler already emits plain `(import iface name (params) ret)` WAT for host
  imports (main.rs ~3143), and the host wires those to `wasmtime::Func`s — exactly the
  mechanism M2 reuses to reach prior definitions.

## Milestones (each is a real part of A — nothing is thrown away)

### M1 — Shared, persistent heap ✅ DONE
Implemented in `crates/test-runtime/src/main.rs`: a `ReplSession` holds one `Engine`,
`Store`, `Memory` (16 pages, growable), and a mutable `$__heap_ptr` `Global` (init 49152),
created once in `run_repl`. `eval_expression` now runs `rewrite_for_shared_memory` on the
final WAT (memory + heap-ptr become `env` imports, memory re-exported), instantiates every
line into the session `Store` via a name-based `Linker`, and continues the string arena
from `session.next_string_addr`. Proven live: two `(point …)` lines allocated at 0xC000
then 0xC008 then 0xC010 — one heap, never reset — via a new `(heap)` REPL command. Tests:
`m1_shared_memory_tests` (WAT rewrite + shared-heap instantiation) and `spike_shared_heap`.

Original plan:

- Host owns one `Memory` and one `$__heap_ptr` `Global`, both created **once per REPL
  session** in **one persistent `Store`** (today it is one Store per eval).
- Post-process WAT: rewrite the memory definition to `(import "env" "memory" …)` and the
  heap global to `(import "env" "__heap_ptr" (global (mut i32)))`; provide both in the
  imports list.
- All per-line instances live in the one session Store, so they share those objects.
- **Proof**: allocate a value on line 1, read it back through its pointer on line 2.
- *Risk*: the low-memory string-data region uses fixed addresses per compile; with a
  shared memory those would collide. Reserve a data arena and persist a data pointer
  (or move strings above a per-session watermark). Track here.

### M2 — Incremental function linking ✅ DONE
Implemented in `crates/test-runtime/src/main.rs`. `ReplSession.image_fns: name → ImageFn
{ func, params, ret }`. `eval_expression` grew an `EvalMode` (`Expr` | `DefineFn`): both
modes share the whole compile→post-process→`rewrite_for_shared_memory`→Linker→instantiate
pipeline. A `(fn …)` that `parse_fn_header` accepts (monomorphic) is compiled once into
the session, exported, and registered as an `ImageFn`; generic/unparseable fns fall back
to the old inline `functions` path. An expression (or fn body) referencing a prior image
fn emits `(import wisp:image name (params) ret)` and the `Func` is wired by name through
the `Linker` — prior bodies are never recompiled. `infer_return_type` now consults
`image_fns` so a compound-returning image fn decodes correctly. `(clear)` resets the whole
session; `(list)` shows image vs inline fns. Proven live: `(add1 (sq 6))` = 37 (two image
fns composed by import), `quad`→`double` (fn→fn link at define time), `fact` recursion
(local self-call), and record pointers passed across image fns via the shared memory.
Known follow-ups: generics stay on the inline path; calling a cleared fn shows a raw WAT
error (pre-existing error-quality issue, not M2).

Original plan / ABI verdict below.

**ABI verdict (probed 2026-08-22): no compiler changes needed.** The self-hosted
compiler already emits everything plainly (`examples/wisp-compiler.wisp`):
- local fn → `(func $name (param $x i32) … (result i32) …)`; compound params are i32
  pointers (`compile-fn-def` ~1305, `compile-param` ~1185, `type-to-wat` ~1178);
- local call → plain `call $name`, args on the stack (`compile-fn-call` ~802);
- import → `(import "mod" "name" (func $name (param …) (result …)))`, called with the
  **same** plain `call` — **no CGRF bridge** (`compile-import` ~1149);
- export → `(func $eval …) (export "eval" (func $eval))`, natural signature, plain
  (`compile-export-simple` ~1369); this is why the REPL calls `eval` with no args for a
  direct i32.

So a `fn` exported by line A is ABI-compatible with an `(import … name …)` in line B —
plain `call`, matching signature — and M1's shared memory makes pointer args valid across
them. The "unique names" caveat only applies if modules are *merged*; we keep separate
instances and wire by name via the `Linker`, so it does not bite.

**Design.**
- Session symbol table `image_fns: name → ImageFn { func: Func, params: String, ret:
  String }` on `ReplSession`.
- On `(fn name (params) ret body)`: assemble a unit = prepended type defs + `(import
  "wisp:image" f (…) …)` for each prior fn the body references + the fn itself + `(export
  (fn name (params) ret body))`; compile once, `rewrite_for_shared_memory`, instantiate
  into the session store (Linker wires shared memory + heap + referenced image Funcs),
  grab the exported `Func`, store it. Self-calls stay local (recursion needs no import).
- On an expression: same, but the unit imports only the fns the expression references and
  exports `eval`; **no prior fn bodies are recompiled** — the O(1)-per-line win.
- Factor the shared pipeline (assemble → compile via PackInstance → WAT post-process →
  rewrite → Linker+instantiate) so both paths reuse it; the expression path adds result
  extraction, the fn path grabs the export.
- Open sub-question: generics/traits are templates (no callable until specialized) — scope
  M2 to monomorphic fns first; a generic `(fn … (where …) …)` can keep the inline path.
- **Proof**: define `sq` on line 2; call it on line 5 without recompiling line 2; O(1)
  compile per line.

### M3 — `define` as a live value ✅ DONE
Implemented in `crates/test-runtime/src/main.rs`. `(define name expr)` evaluates `expr`
via a new `EvalMode::DefineValue` that returns the raw scalar/pointer + type instead of
decoding. A **scalar** result is kept in `bindings` and inlined as `(i32.const v)` (the old
bare-int shorthand `(define x 10)` still works). A **compound** result (record / variant /
string) is a heap pointer; because the heap persists (M1), the value is registered as a
*nullary image function* returning that pointer, typed — reusing M2's linking. References
are rewritten by `substitute_defines`: scalars → their constant, values → a nullary call
`p` → `(p)`, so the compiler emits a typed `call` and everything type-checks. `(clear)`
resets the image; redefining rebinds. Proven live: `(define p (point 1 2))` then
`(point.x p)` / `(point.y p)` on later lines ⇒ 1 / 2; a string `define` reads back on its
own line; `(define q p)` aliases, `(getx p)` passes a value to an image fn, and after
redefining `p` the old alias `q` still reads its captured value (value semantics). Known
limit: `s64`/`f64` scalar and Pack-compound `define`s are not supported yet (the `eval`
wrapper is `s32`); `set!` is future work.

### M4 — Strings as heap values ✅ DONE (no compiler change needed!)
**Investigation surprise**: the self-hosted compiler *already* lowers a string literal
`"…"` to a heap allocation — `compile-string` (`examples/wisp-compiler.wisp` ~750-767)
bump-allocates `len+4` off `$__heap_ptr`, writes the length + bytes, returns the pointer;
its tokenizer already reads `"…"`. Raw strings in the REPL already heap-allocated. The low
arena was used *only* because the host intercepted `(str.const "…")` first. So M4 was a
**removal**, not a compiler change: `preprocess_string_literals` now just unwraps
`(str.const "X")` → `"X"` and lets the compiler allocate on the shared heap;
`infer_return_type` recognizes a bare `"…"` literal; `next_string_addr` and the `(heap)`
arena readout are gone (the data-segment post-processing stays only for the Pack path, on
an always-empty string list). Proven: `(define g "persisted")` reads back on a later line;
`(string-append g (str.const "!"))` = `"persisted!"` composes a prior-line string on the
heap; `string_arena` never moves. A string is now just another heap value in the one image.

---

Historical plan (superseded by the above):
The principled removal of the low string arena. Today string literals are a **host-side
text shim** (`preprocess_string_literals`): each `(str.const "…")` is placed at a fixed
low address `[0x100, 49152)` via an active data segment — a second, parallel memory
region that sits *below* the heap. M1 only persists that arena's bump pointer so it stops
colliding; the region itself remains.

For a live image there is **one shared heap**, so the coherent end state is "**a string is
just another heap value**" — a pointer into the shared heap, reachable across lines like a
record or a list. That deletes the arena, its 49152 ceiling, and the exception it carves
out of the one-heap model.

- **Home**: the compiler, not the host. The self-hosted compiler
  (`examples/wisp-compiler.wisp`) should lower a literal to a heap allocation directly, so
  the host shim **disappears**. This means editing Wisp and re-bootstrapping (the heavy
  loop), so pair it with M2 — we are already in the compiler teaching it linking mode.
- **Do NOT** build the intermediate host-side `memory.init` / passive-segment shim: it is
  genuinely throwaway (deleted the moment the compiler owns strings). The cheap M1 counter
  is fine until then; the compiler-native version is the real landing.
- **Proof**: a string `define`d on one line reads back correctly on a later line with the
  low arena removed entirely; a session with >48 KB of string literals no longer risks the
  heap ceiling.

### Later
- Dedupe monomorphized specializations by mangled name (avoid re-emitting per line).
- Garbage collection (the image grows monotonically until then — acceptable first).
- Fold the second `theater-repl` path in, or retire it.

## Open questions
- Imported **mutable** global needs the mutable-globals feature (standard in wasmtime) —
  confirm it is enabled for the session engine.
- Data/string arena persistence — M1 persists the low-arena bump pointer (cheap); the
  principled fix is M4 (strings as heap values, in the compiler). Do not build the
  host-side `memory.init` shim in between.
- Whether M2 wiring can reuse the host-import path wholesale, or needs a distinct
  "internal import" tag to keep the plain-call ABI.
