# Live Wisp programs

**Design proposal for review · January 2027 · No language changes adopted**

Can we edit a running Wisp program, give the result a single ID, and send
that ID to someone who can build the same program without replaying our REPL
session?

We propose that **each program version is an immutable graph of definitions**.
One ID identifies the graph from its root. A workspace chooses which root to
run. Editing produces a new root. A file, a REPL session, or a signed event
can all describe an edit. The program can stand on its own without an edit log.

The decision for reviewers is whether this should be the common representation
for the Wisp interpreter, compiler, and development tools. The examples below
describe proposed behavior. The storage format and command names are open.

## Start with the experience

Wisp is a Lisp that runs interactively in a Theater actor. It can also be
compiled through Granite to WebAssembly. A developer should be able to move
between those environments without translating the program by hand.

Suppose a game awards points for completing rounds. Here is the entire module.

```lisp
(module points
  (provide (contract-out (score (-> s32 s32))))

  ; Points earned per completed round.
  (define bonus 2)

  (define (score rounds)
    (if (<= rounds 0)
        0
        (+ bonus (score (- rounds 1))))))
```

A developer wants to try a different award. Today a definition entered in
the main session can shadow an imported name while the original function
continues to use its own module's bindings. We propose an explicit editing
context so the developer can change the private definition at its source.

```lisp
(require points "points.wisp")
(score 3)                      ; 6

(in-module points (define bonus 5))
(in-module points (diff))      ; one definition changed, 2 → 5
(score 3)                      ; 15, through the existing import
(in-module points (save))      ; write the revised source
```

After the session ends, loading the saved file and compiling it should both
produce 15 for the same input. A teammate with the old root and its objects
should still get 6. Neither person needs to know which experiments preceded
the edit.

## What changed when we edited one number?

A **content ID** identifies an immutable object by a digest of its canonical
encoding. A definition's encoding includes references to the definitions it
uses. Following those references from a root yields a directed acyclic graph,
often called a Merkle DAG. Several roots can share unchanged objects.

The short labels below stand for IDs. Arrows mean “depends on.”

```text
Before     P0 ──▶ score S0 ──▶ bonus B0 (2)
                       │
                       ├─────▶ shared primitives (+, -, <=)
                       │
After      P1 ──▶ score S1 ──▶ bonus B1 (5)
```

Only one line of source changed. The ID of score also changed because it
now points to B1. A build cache keyed only by the text of score would miss
that difference. A cache keyed by its resolved definition can see it.

The root includes the entry points or public interface, initialization plan,
and language and primitive versions needed to interpret the references.
A caller can select a single function as an entry point. Any required
initialization must travel with it. The root identifies the program. Running
it also requires access to the referenced objects, an appropriate runtime,
inputs, and any granted capabilities.

## How can a recursive function have an ID?

The call to score inside score looks like a circular dependency. Requiring
the final ID of score inside its own encoding would indeed be circular.

Lisp already gives us a way to express the call. Just as the argument
rounds is bound by the surrounding function, the name score can be bound
by an enclosing recursive scope. This is the idea behind Scheme's letrec.

Here is the same function in illustrative intermediate representation (IR),
the structured form consumed by the interpreter and compiler.

```text
recursive group
  member 0 = function(argument 0)
    if argument 0 <= 0
      then 0
      else external(B1) + call member 0(argument 0 - 1)
```

The recursive call says “call member 0 of this group.” That instruction
fits in a finite object. Its encoding contains no copy of its own digest.
The function can call itself as many times as execution permits.

For mutually recursive functions such as even? and odd?, put both in one
group. Each can refer to the other by position. Outside the group a reference
consists of the group's ID and a member index. The frontend discovers groups
by finding definitions that can reach each other through references, the
graph's strongly connected components. Ordinary functions can use the same
representation with one member.

This solves representation. The evaluator and compiler still have to implement
tail calls, closure capture, and the rules for reading a binding before its
initializer has finished. Grouping definitions must never reorder effects.

## What belongs to the program?

| Layer | What it holds | What changes it |
| --- | --- | --- |
| Source | Names, comments, formatting, macro calls, exact file bytes | Editing text |
| Resolved program | Bindings, executable expressions, contracts, dependencies, initialization order | Changing the resolved program |
| Workspace | Selected root, source associations, unsaved edits, optional history | Editing, saving, switching versions |
| Running actor | Mutable values, closures, open resources, active calls | Execution |

Keep a source map from resolved expressions to their original forms. Two
source snapshots can describe the same executable graph. A comment edit
should survive saving without invalidating a build. Exact source recovery
requires retaining the source snapshot as well as the program ID.

A public rename can change the module interface even if the function body
is identical. Private names can be omitted from executable identity only
where the language cannot observe them. For an initial format, preserve
declared member order within a recursive group. This may give reordered
definitions different IDs. The design requires deterministic encoding,
not a proof that two arbitrary programs are equivalent.

## One language, two ways to run it

Wisp already has one reader. The Rust compiler runs the same reader as
the interpreter by compiling it to Wasm. We propose extending that boundary
to a shared frontend written in Granite.

```text
Source or interactive edit
          │
          ▼
Read → expand macros → resolve bindings and contracts → group definitions
          │
          ▼
Resolved program root
          ├──▶ Interpreter evaluates the selected version
          ├──▶ Compiler lowers a pinned version through Granite to Wasm
          └──▶ Tools inspect references, dependencies and source origins
```

The frontend owns the meaning of a reference. Backends choose how to
execute it. The compiler can resolve a call directly where the interpreter
would perform a lookup. Both should agree on results, observable effects,
errors, and their order for supported programs. Unsupported compiled forms
must produce a diagnostic.

Initialization is a useful test case. The interpreter evaluates top-level
values in order when a module loads. A compiled module has a start that does
the same, and keeps the first failure. In a bundle the start runs when the
module is required. A direct call to an export runs it first if nothing has.
We propose specifying this order in the IR and testing both paths against the
same examples, including when effects happen and how often.

## What happens to live state?

Wisp state is usually a vector or map held by a `define`. Content alone
cannot identify it: two definitions of `(hash-map)` have the same code and
must still be two maps. Each actor therefore keeps a table of **live
bindings**, identified by module and name. The graph says how to initialize
a binding. The actor holds its current value. The program ID includes the logical
address of each referenced state binding so writes to two distinct maps
remain distinguishable. Actor-specific handles and mutable contents stay
out of the ID.

An edit treats each binding by what happened to it.

| What happened | What the edit does |
| --- | --- |
| Its own definition was edited | Run the new initializer. If that would discard a live map or an open resource, stop and require confirmation |
| Only something it depends on changed | Keep the value, flag it as possibly stale, and offer a reset or migration |
| Neither changed | Keep the value and do not run the initializer |

Changing `bonus` from 2 to 5 is the first case, so `score` gives 15. A value
defined as `(* 10 bonus)` is the second. An untouched cache is the third.

- `(define b a)` shares a's map. Definitions with equal code never share one
  because their code is equal.
- An explicit rename carries the binding forward. Deleting and adding again
  makes a new one.
- Entering an unchanged definition again keeps its value. Starting over is
  an explicit reset.
- All versions of the code running in one actor share its live bindings.
  Isolation means starting a separate instance.

The third row changes what reload does today. Reloading an unchanged module
currently gives each map held by a `define` a fresh, empty value.

One part is open. Open resources are held as plain ID strings, so a value
does not show that it refers to one. The session's own list of open handles
may be enough to warn from.

## What happens during a live edit?

1. Resolve the edit in the selected module against the current root. Keep
   module selection local to the client or explicit in each tool request.
2. Build a candidate graph. Re-expand affected macro uses, update dependent
   references, and validate the result. Show which values would be
   reinitialized and which would become stale.
3. Publish the new root at an evaluation boundary. A running call finishes
   with its original version. The next top-level evaluation or callback
   resolves imports against the new root.
4. Save by patching the affected source ranges. Check for external changes
   before replacing a file. If the file changed, keep the live edits and
   present a conflict. Discard restores the saved selection.

A candidate can contain **unresolved references**, as when `even?` is entered
before `odd?`. Each keeps the module and macro scope it was written in, so a
definition elsewhere cannot complete it by accident. Reaching one while
running is an error, as it is today. Compiling a root, or publishing it as
runnable, is refused if its exports or required initializers can reach one.
The error gives the dependency path and source location. Unfinished work
elsewhere in the workspace does not block the build, and an incomplete draft
can still be shared for review.

A saved function value behaves as it does today. It keeps its own body and
lexical captures, and the top-level names in that body follow the workspace.
**Pinning** is explicit, and also fixes the helpers and constants the function
uses. It does not copy state. A pinned callback uses the actor's live
bindings, and sees the new map after a reset.

For example, take `(define (f x) (+ x bonus))` with `bonus` 2, and save a
copy of f. Then change `bonus` to 5 and make f multiply. For input 3, a fresh
lookup of f gives 15, the saved copy gives 8, and a copy pinned before the
edit gives 5.

A failed structural edit must leave the old root usable. Changing the root
cannot undo a sent message or an opened resource. A changed helper never
causes a resource to be reopened. If a migration would break an active
callback, the caller drains it or starts a separate instance first. If an edit
requires restarting the actor, explain why before applying it.

## Where events and ntwk fit

The core operation takes a root and an edit and produces a candidate root or
a diagnostic. A local workspace can implement undo by retaining prior roots.
A compiler can start with one root and no history at all.

An optional ntwk application can publish a signed event saying that an
author proposes moving a project from P0 to P1. A recipient fetches missing
objects, checks their IDs, and decides whether to accept P1. If two authors
publish different successors to P0, both versions remain available. Arrival
order alone does not decide which version to run.

A build record can link P1, compiler version, flags and Wasm artifact ID.
A Theater execution chain can then reference that build. These links let a
reviewer trace a run back to the exact program. A program ID alone cannot
establish who ran it, what the outside world returned, or whether it is safe
to execute.

## How we would decide whether to ship

The [implementation plan](SHARED-WISP-IR-PLAN.md) refines this original
sequence by compiling a selected root before moving sessions onto the graph.
Work in stages behind the existing development interfaces. Each stage is
tested on its own, and the first three are useful even if the work stops there.

1. **Editing.** Add `in-module`, `diff`, `discard` and `save` to today's
   evaluator, with the live-binding rules above. Test with a live map from the
   start, so that discard cannot restore the text and silently lose the map.
2. **Shared macro expansion.** Use the interpreter's expander in the compiler,
   as planned in [WISP-MACRO-EXPORTS.md](WISP-MACRO-EXPORTS.md). This is the
   first measure of what a shared frontend costs.
3. **Resolver.** Compute program IDs for diffs and build caching. Nothing runs
   from them yet.
4. **Running from a root,** with pinning and retained versions.
5. **An evaluator over the IR,** only if the earlier stages show a need.
   Compare it with the current evaluator before replacing anything.

The release criterion is still the whole workflow, using the points module
above and a second module that imports score.

| Experiment | Required evidence |
| --- | --- |
| Edit, discard, reapply, save, restart, compile | Both callers return 6, then 15, then 6 on discard. Fresh and compiled runs return 15 after saving. The comment survives. |
| Retain both roots and remove the edit log | Each root still runs with its objects. Missing objects produce a precise diagnostic. |
| Change a mutually recursive pair | Both members resolve correctly. A separate deep tail-recursion test stays within bounded stack space. |
| Change a macro, a private helper, and a renamed import | Affected users update. Unrelated definitions retain their IDs. |
| Fail validation or edit the file externally | The last working version remains usable. No external edits are overwritten. |
| Compare initialization | Effects appear at the same point and once, whether a module is interpreted, required from a bundle, or started by its first export call. After a failing initializer, later ones never run. |
| Edit around a live map | An unchanged definition keeps its map through edit, discard, save and reload. A stale value is flagged. Aliases stay shared and separate maps stay separate. |
| Change a saved function and its helper | Fresh, saved and pinned copies give 15, 8 and 5. Active calls finish consistently across an edit. |
| Build one module in two fresh sessions | The root IDs are identical, even after different unrelated macro expansions. |

Edit a widely used helper and measure the time taken and the definitions
revisited. Measure edit latency, retained memory over repeated edits, compile time,
and artifact size against the current implementation. Ship the complete
workflow through both CLI and MCP once the checks pass. Network distribution
can be tested separately without making it a prerequisite for local work.

## Decisions and open questions

Settled in review on
[PR #275](https://github.com/colinrozzi/wisp/pull/275):

- **State.** Live bindings are kept per actor and follow the three rules above.
- **Live references.** A saved callback follows the workspace. Pinning is
  explicit and does not copy state.
- **Unfinished programs.** Unresolved references are allowed in a draft and
  refused in anything compiled or published as runnable.

Still open:

1. **Identity.** Would you accept different IDs for reordered recursive
   groups if that keeps the first encoding simple and deterministic?
2. **Resources.** How do we tell that an edit would discard an open resource?
3. **Architecture.** What would make a shared resolved IR too expensive
   for interactive use? Which workloads should we measure first?

## Implementation landmarks

The repository's [principles](../../PRINCIPLES.md) describe the intended
relationship between the REPL, files and compiled Wisp. Useful starting
points are [module switching and reload](../../wisp/interpreter/modules.wisp),
[closure evaluation](../../wisp/interpreter/evaluator.wisp),
[the shared reader](../../wisp/compiler/src/read.rs), and
[compiled initialization and code generation](../../wisp/compiler/src/emit.rs).
