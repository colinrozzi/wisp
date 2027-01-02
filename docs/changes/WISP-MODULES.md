# Wisp Modules (Racket-modeled)

**Status**: Agreed — ready to implement (decisions settled 2026-10-11; v1 scope below)
**Started**: 2026-10-11
**Related**: [../../wisp/interpreter/](../../wisp/interpreter/) (the interpreter this
extends), the Wisp dual-back-end direction (a module is the compilation unit the future
Wisp→wasm compiler turns into a Pack package).

## Objective

Give **Wisp** (the dynamic Lisp) a real module system: encapsulation, an explicit
public interface, and a Racket-style `provide`/`require` import algebra — scaled to
Wisp's tree-walking interpreter. Modules replace the current single flat global
namespace (`$bindings`), where everything a session `define`s or `(include)`s lands in
one bucket and any two libraries defining the same name collide.

This is **load-bearing core**, built as a real structure (not a naming-convention
hack over the flat env), for two reasons:

1. **Namespacing can't be retrofitted.** Once people publish libraries against a flat
   namespace, adding modules later breaks all of them. The substrate has to exist
   before the ecosystem does.
2. **A module is the compilation unit.** When Wisp gains a wasm back-end, a
   `(module m (provide …) …)` compiles to a Pack package whose interface *is* its
   provides. Designing the boundary now means the compiler inherits a real interface
   instead of inventing one.

The model is **Racket's**, because it is a proven, small-core-big-reach design:
private-by-default, explicit `provide`, and an import algebra (`only-in`, `prefix-in`,
`rename-in`, `except-in`) that is pure front-end sugar over one primitive — "resolve
name N against module M's exports."

## Surface

A library explicitly wraps itself in a module and declares its interface:

```lisp
(module list
  (require core)                 ; dependencies (other modules)
  (provide map filter fold)      ; the public interface

  (define (map f xs) ...)        ; exported (it's in provide)
  (define (fold f acc xs) ...)   ; exported
  (define (helper x) ...))       ; PRIVATE — not provided, invisible to requirers
```

- `(module NAME form ...)` — defines a module. Its forms evaluate in the module's own
  fresh environment. Definitions are **private by default**.
- `(provide name ...)` — adds names to the module's export set. A record's name brings its
  accessors: `(provide point)` provides `point.x` and `point.y` too, unless `only-in` leaves
  them out.
- `(require spec ...)` — import from other modules (see the algebra below).

The REPL session, and any plain top-level file, is itself a module (the implicit
`main`/user module); `require` brings libraries into it.

### `require` algebra

**v1 (core):**
- `(require m)` — bring `m`'s provided names into the requiring module, **unqualified**.
  Two requires that bring the same name is a **conflict error** (Racket semantics) —
  resolve it with the forms below. (This keeps simple programs clean and makes clashes
  loud rather than silently shadowing.)

**Import sets (done, 2026-12-25):**
- `(require (only-in m a b))` — bring only `a`, `b`. A name `m` doesn't provide is an
  error.
- `(require (prefix-in p m))` — bring exports with a prefix (this is also how you get
  *qualified* access, e.g. `(require (prefix-in list/ list))` → `list/map`). The prefix
  is any symbol, used as written.
- They nest, `(prefix-in s/ (only-in str split))`, and the source stays the require's
  second argument: `(require (prefix-in s/ str) "std/str.wisp")`.

**Record types and aliases**

A record type is identified by its declaring module and name. For example,
if `geometry` declares `(record box (p pt))`, the field keeps the meaning of
`pt` in `geometry`. Declaring another `pt` at the REPL cannot change what
`box` accepts. A prefixed import such as `(require (prefix-in g/ geometry))`
lets you write `g/box` in a field, a contract, or a typed list. Re-exporting
the constructor preserves its original identity. Use the qualified spelling
when several providers have records with the same name. Private record
names from other modules are unavailable. A bare spelling is accepted
when it identifies a single visible record. A direct constructor alias
such as `(define point pt)` can be used as a type. The compiler follows
these direct aliases in source order without evaluating initializers. An
exported alias preserves the original record identity across subsequent
imports. A field can use the alias only after its definition.

Each expansion of a macro that introduces a record gets a private
constructor and accessors. Patterns and errors retain the source spelling.
To make the record available outside the expansion, let the caller name it.

```lisp
(define-syntax named-cell
  (syntax-rules () ((_ name) (record name (x s32)))))
(named-cell cell)
(cell.x (cell 9))  ; 9
```

When a top-level macro expands to a `begin` with a private record and
caller-named `define` or `fn` declarations, both front ends identify the
record by the enclosing module, the macro's defining module and name,
the ordered caller-supplied declaration names, and the record's spelling.
For example, inserting `(def make-other get-other)` before
`(def make-cell get-cell)` leaves the latter's identity intact. The
expander still generates fresh lexical keys on every invocation.

Reload reuses a runtime type ID only if the schema also agrees. Renaming
or reordering the generated public bindings changes the declaration site.
Repeating an invocation with the same declaration names at the prompt
is a duplicate declaration, like repeating an ordinary record declaration.

When a module macro exports no named definitions, the site uses its caller
identifiers instead. For example, inserting `(install other)` leaves the
record stored by `(install reg)` alone. Uses with identical identifiers
are numbered within that group, starting over for each module load.
Reordering otherwise indistinguishable uses can therefore change which
value belongs to which site. Use distinct registry or binding names when
those values must survive reordering.

The interpreter resolves contract types at the end of the module body so
`provide` can precede a type declaration. The compiler links schemas in
dependency order. Both construct the same runtime nominal reference.
A package includes the schemas of private records reachable from its public
interface without exporting their constructors.

A session definition can shadow an imported value. Requiring the same
import again keeps the session definition. A different provider trying
to bind that name gets a conflict naming the session definition.

**Layered later (designed-for; pure desugaring over the core resolver — no rebuild):**
- `(require (rename-in m (old new)))` — import with renaming.
- `(require (except-in m x))` — everything except `x`.
- `(require (combine-in …))`, re-export via `(provide (all-from-out m))`, etc.

## Model (the structure)

### A module is first-class

```
Module = {
  name     : string
  env      : list<binding>      ; the module's own definitions (private)
  exports  : list<string>       ; names made public via provide
  imports  : list<imported>     ; names brought in: as what, from which module, its name there
  requires : list<string>       ; dependency module names (for load-once + cycles)
}
```

A **module registry** maps name → Module. Modules are **instantiated once** (a second
`require` reuses the loaded instance), and the dependency graph is **cycle-checked**
(reusing the `include-seen` pattern already in `loading.wisp`).

### Resolution

Inside module `M`, a bare name resolves in order:
1. `M`'s own `env` (its private + its own defines),
2. `M`'s `imports` (names brought in by `require`),
3. the **prelude** (builtins + the base namespace everyone sees unqualified).

It can never reach another module's private `env` — only its `exports`, and only via
an `import`. `provide` is enforced: requiring a non-exported name is an error.

### Interpreter changes

- **`eval` gains a current-module context.** Today it threads `env`/`depth`/`top`; add
  the module so `define` writes into the right module `env` and unqualified lookup
  resolves module-locally. This is the real structural change vs. flat-global — and the
  part that is painful to add later, which is the argument for doing it now.
- **A module registry global**, structured (replacing the single flat `$bindings`
  root; the prelude becomes a base module).
- **`require` loads**: resolve source (via the existing host `resolve-path` /
  `read-source`), evaluate the module's forms in a fresh module env, register it,
  load-once, cycle-check.
- **`(include "…")` stays** as a raw textual splice into the *current* module — for
  multi-file single-module programs. `require` is the module boundary; `include` is
  not. (Clean split: `include` = "more of my own source"; `require` = "someone else's
  module.")

### The compiler seam (future)

A module is the natural **compilation unit**: `(module m (provide f g) …)` → a Pack
package exporting `f`, `g`. The `provide` set is the package interface; privates don't
escape. Nothing here needs the compiler to exist yet — but getting the boundary right
now means the back-end compiles a module straight to a package.

## Scope

**v1 (this campaign):** `module` / `provide` / `require m`; the module registry;
current-module in `eval`; private-by-default resolution with conflict detection;
load-once + cycle detection; REPL-and-top-level-file as a module; the prelude as a base
module.

**Layered later (hang off the v1 core without rebuilding it):** the `only-in` /
`prefix-in` (both done) / `rename-in` / `except-in` algebra; `provide` of macros (done,
[WISP-MACRO-EXPORTS.md](../proposals/WISP-MACRO-EXPORTS.md)); re-export; submodules; versioning + fetch/registry (how
a library's *source* reaches the bundle in the first place — the separate "distribution
layer").

## Decisions (agreed 2026-10-11)

1. **`require` default — Racket semantics: unqualified, with conflict = error.**
   `(require m)` brings `m`'s provided names in unqualified; two imports of the same
   name is an error, resolved with `only-in` or `prefix-in` (`rename-in` and `except-in`
   are still to come). A local `define` may shadow an import (REPL ergonomics); two
   *imports* colliding is the error case. The core resolver supports qualified access
   too — it's just spelled `(require (prefix-in …))`.
2. **Qualifier/prefix character — the requirer's choice (settled with `prefix-in`,
   2026-12-25).** The prefix is any symbol, separator included, and the reader already
   takes both `list/map` and `list:map` as symbols, so the language fixes none. The docs
   write `/`.
3. **Locating a module's source — by name → bundle path** (like `include`
   resolution), not an explicit file path, so programs don't hardcode file layout.
4. **Macros across modules — deferred from v1, then built (2026-12-26).** `provide` and
   `require` take `define-syntax` macros by name; the design is
   [WISP-MACRO-EXPORTS.md](../proposals/WISP-MACRO-EXPORTS.md).

## Implementation plan (grounded in the interpreter)

The top-level namespace today is a single flat global, `$bindings : list<binding>`,
written **only** through one function —
`publish name v = (global.set $bindings (list-push (global.get $bindings) (binding name v)))`
— and read through `lookup` (local env → `$bindings` → builtins). `$bindings` is
touched in just three files (evaluator, types, rpc). That narrowness is the leverage.

**Key seam: `$bindings` already _is_ "the current module's env."** So rather than
rewrite `publish`/`lookup` (and every top-level binder that routes through `publish` —
`define`, `fn`, `record`/`variant` fields+ctors, trait methods, generics), keep them
untouched and make `$bindings` hold the *current* module's env, backed by a registry:

- `$modules : list<module>` — the registry; `module = { name, env, exports }` (the
  saved env per non-current module). `$current-module : string` (default `"main"`).
- The implicit top level / REPL session is the `main` module — identical to today.
- `enter-module name`: save `$bindings` into the registry under `$current-module`,
  set `$current-module = name`, point `$bindings` at that module's env (fresh if new).
  `exit-module`: restore. Module context is thus a **dynamically-scoped global,
  save/restored at module boundaries** — refining the doc's "threaded context" to
  Wisp's existing global-session style (no new param on every `eval*`), same semantics
  (context changes only at module/require boundaries, never per-expression).
- `publish`/`lookup` stay **exactly as they are** — always targeting `$bindings` = the
  current module. That is why existing behavior is preserved.

### Bricks

- **A — registry + `(module …)` + `(provide …)` (the structural brick). DONE (#50).**
  `wisp/interpreter/modules.wisp`: the `module` record + registry (`$modules`), the
  current-module globals, `switch-module` (save/restore at module boundaries), and the
  `module`/`provide` dispatch. `(module NAME body…)` runs `body` in a fresh env and
  restores on exit (even on error); `(provide …)` records exports. `publish`/`lookup`
  are untouched — `$bindings` simply *is* the current module's env. Tested:
  encapsulation, isolation, and the top-level/symbol guards.
- **B — `(require m)`. DONE.** `require` instantiates `m` once — reusing an already
  loaded instance from `$modules`, else resolving `m`'s source by name → bundle path
  (`loading.wisp`'s `resolve-path`/`read-source`, a `$loading` cycle guard) and
  evaluating it — then binds `m`'s `provide`d names into the requiring module
  **unqualified**. Imports are tracked per module (`Module.imports`), so re-requiring
  the same module is idempotent and only a *different* module providing the same name
  is a conflict; privates are never bound; a provided-but-undefined name errors.
  Tested: cross-module use, privates invisible, conflict errors, idempotent reload,
  the require-self guard, and file-based load-once (engine suite).
- **Import sets: `only-in` and `prefix-in`. DONE (2026-12-25).** An import set becomes a
  list of (local name, module, provided name) before anything is bound
  (`import-set-of`, `modules.wisp`), and each import is recorded that way, so:
  - A `require` that fails binds nothing. Before, a clash left the names ahead of it bound.
  - Requiring the same provide under the same name again is idempotent. The same provide
    may also be bound under several names, and `reload` refreshes each, reporting a lost
    one by its local name.
  - A record's constructor and accessors take the prefix (`g/point`, `g/point.x`). Its
    name as a type or in a `match` pattern doesn't: types are session-wide.
  - Contract blame uses the provided name.
  - Compiled modules (`wisp/compiler/src/emit.rs`) take the same sets and refuse the same clashes; a
    clash there used to compile, with the later require winning.
- **Later layers** (separate bricks, no core rebuild): `rename-in`/`except-in`;
  re-export; the distribution layer
  (how a library's source reaches the bundle: fetch/registry/versioning).
- **C — `(provide (contract-out (name contract) ...))`. DONE (M0 of
  WISP-COMPILER.md; `wisp/interpreter/contracts.wisp`).** A contracted name is
  provided like any other, and recorded in `$contracts` (module, name, the quoted
  `(-> ...)` form) for the compiler to read later. `bind-exports` and a reload's
  `rebind-imports` bind it into the importer wrapped (`contracted target contract
  name provider`), so every call from another module checks the arguments, then the
  result; the module's own calls use the plain function and cost nothing.
  Behaviour, tested in `tests/interpreter.rs` (`contract_out`) and
  `wisp/compiler/tests/interpreter_engine.rs` (`contract_reload_session`), 2026-12-06:
  - **Blame.** `NAME: CALLER passed TYPE where C was promised (argument N)` names
    the module making the call: the module whose code is running when the call
    happens (a closure runs in its home module, so a helper in `c` that calls it
    blames `c`, not whoever called the helper). `NAME: PROVIDER returned TYPE where
    C was promised` blames the providing module. Wrong argument counts blame the
    caller. An error the function itself returns passes through unchanged.
  - **Contract language.** `s32 s64 u16 u32 u64 f32 f64 bool string bytes`, `list<c>`,
    `option<c>`, `result<c e>`, `tuple<c ...>`, records and variants by name
    (by nominal type id, so a record of the same shape from elsewhere is refused),
    `(and c (max-len n) (one-of v ...))`, and `(or c ...)` (interpreted only: beck,
    12-06; the compiler must refuse it outside a variant, M2). An s32 is admitted
    where s64 is promised, because an integer literal reads as s32. A `tuple`
    contract admits only a tuple, never a list of the right length. `list<c>`
    admits an untyped list, a typed list, or bytes whose items all meet `c`. A
    function contract inside an argument or result is refused.
  - **When checked.** The shape of a contract is checked at `provide`; type names
    are checked when the module's body is done (records usually follow `provide`),
    so an unknown type fails the module's load, or its reload.
  - **Required twice.** `require` loads a module once per session
    (`ensure-module-loaded`, modules.wisp): its top-level forms run once, and every
    importer shares that one instance, its defines and any state they hold (a map
    or vector one module changes, another sees), and one contract per name; the
    second `require` binds the same wrapped value. Only `reload` runs the body
    again. A module compiled into a package (M2) is one copy per actor that
    bundles it, so state is per actor there, as it is per session here. Re-providing an imported contracted name from
    another module passes the wrapper on: calls through it still blame against the
    original provider. A hand copy (`(define g f)`) of an import is the wrapper
    too, and stays on the contract it was copied under.
  - **Reload.** Evaluating a module's body afresh forgets its old contracts, so the
    new version's contracts replace them: importers are rebound with the new
    contract, a name provided without one stops being checked, and a failed reload
    restores the old contracts with the old module.
