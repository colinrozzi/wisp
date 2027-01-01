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

(in-module points)             ; proposed editing command
(define bonus 5)
(diff)                         ; one definition changed, 2 → 5
(in-module main)
(score 3)                      ; 15, through the existing import
(save points)                  ; write the revised source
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

There is a useful test case in today's implementation. The interpreter
evaluates top-level values at load time. The compiler documents evaluation
on first use. An unused initializer that fails can therefore change whether a
module loads. We propose specifying ordered initialization in the IR and
testing both paths against the same examples before migrating the full language.

## What happens during a live edit?

1. Resolve the edit in the selected module against the current root. Keep
   module selection local to the client or explicit in each tool request.
2. Build a candidate graph. Re-expand affected macro uses, update dependent
   references, and validate the result. Show what would need reinitializing.
3. Publish the new root at an evaluation boundary. A running call finishes
   with its original version. The next top-level evaluation or callback
   resolves imports against the new root.
4. Save by patching the affected source ranges. Check for external changes
   before replacing a file. If the file changed, keep the live edits and
   present a conflict. Discard restores the saved selection.

We propose that an explicitly copied function value keeps its original
code and lexical captures. A fresh lookup through an import follows the
workspace. This distinction needs a test with a long-lived callback.

A failed structural edit must leave the old root usable. Changing the root
cannot undo a sent message or an opened resource. Preserve compatible mutable
globals and require explicit action for edits that need effectful initialization.
If an edit requires restarting the actor, explain why before applying it.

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

Build one end-to-end experiment behind the existing development interfaces.
Use the points module above and a second module that imports score. Compare
the current evaluator with an evaluator over the new IR before choosing how
much of the interpreter to replace.

| Experiment | Required evidence |
| --- | --- |
| Edit, discard, reapply, save, restart, compile | Both callers return 6, then 15, then 6 on discard. Fresh and compiled runs return 15 after saving. The comment survives. |
| Retain both roots and remove the edit log | Each root still runs with its objects. Missing objects produce a precise diagnostic. |
| Change a mutually recursive pair | Both members resolve correctly. A separate deep tail-recursion test stays within bounded stack space. |
| Change a macro, a private helper, and a renamed import | Affected users update. Unrelated definitions retain their IDs. |
| Fail validation or edit the file externally | The last working version remains usable. No external edits are overwritten. |
| Compare initialization and callbacks | Both backends agree on initial effects. Active calls finish consistently across an edit. |

Measure edit latency, retained memory over repeated edits, compile time,
and artifact size against the current implementation. Ship the complete
workflow through both CLI and MCP once the checks pass. Network distribution
can be tested separately without making it a prerequisite for local work.

## Questions for reviewers

1. **Identity.** Would you accept different IDs for reordered recursive
   groups if that keeps the first encoding simple and deterministic?
2. **Live references.** If you register a callback and then redefine its
   function, should it keep the old closure or follow the new definition?
3. **State.** Which changes should require an explicit restart? Consider
   a cached value computed from bonus and a socket opened at module load.
4. **Architecture.** What would make a shared resolved IR too expensive
   for interactive use? Which workloads should we measure first?

## Implementation landmarks

The repository's [principles](../../PRINCIPLES.md) describe the intended
relationship between the REPL, files and compiled Wisp. Useful starting
points are [module switching and reload](../../wisp/interpreter/modules.wisp),
[closure evaluation](../../wisp/interpreter/evaluator.wisp),
[the shared reader](../../wisp/compiler/src/read.rs), and
[compiled initialization and code generation](../../wisp/compiler/src/emit.rs).
