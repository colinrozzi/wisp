# Review of "Live Wisp programs"

**Reviews:** [LIVE-PROGRAMS.md](LIVE-PROGRAMS.md), on whether it can be built
**Date:** 2027-01-01
**Written by:** Claude, at Colin's request

## Verdict

This is doable, but I wouldn't build it as one project. The live-edit experience is close to
what Wisp has now. Content IDs for definitions are well-trodden ground: Unison hashes
definitions and recursive groups in much the same way. The hard part is **mutable state**,
which the proposal barely covers.

The decision to make first: **what happens to a live `hash-map` when the code around it
changes?**

## How this was checked

- The code was read at `ca55210`. Line numbers below are from that commit.
- Small programs were run in the installed `theater-repl`, v0.1.129, which may be slightly
  behind that commit.
- Nothing was built from source, and compiled Wisp was read but not run. `nix develop` failed
  on the Mac used (`darwin.apple_sdk_11_0 has been removed`).

## Closer than the proposal suggests

**Live edits.** A closure stores its home module by name, and looks up top-level names when it
is called. With `points` loaded and `(score 3)` giving 6, retyping the whole module with
`bonus` as 5 made the existing import give 15. So `in-module` may be mostly a front door to
`switch-module` (`wisp/interpreter/modules.wisp:62`).

**Tail calls.** 100,000 steps of mutual recursion between `even?` and `odd?` ran without
trouble in the interpreter.

**Initialization.** The proposal says compiled Wisp evaluates top-level values on first use.
That looks out of date. A compiled module now has a start that runs its value defines in source
order and stops at the first failure, which every export then answers
(`wisp/compiler/src/emit.rs:1784`). The comment at the top of that file (line 7) still
describes the old behavior, and should be corrected too.

## Gaps to settle first

### 1. State has no identity

The proposal speaks of preserving "compatible mutable globals". But Wisp state is usually a
vector or map held by a `define`, not a `global` (`emit.rs:121` says so). That raises three
questions:

- Two separate `(define cache (hash-map))` definitions could have the same content ID, but must
  remain two caches.
- If an edit changes a cache's initializer, or something the initializer uses, does the live
  cache survive?
- If an old callback keeps P0 while the workspace runs P1, do they share the cache?

**Suggestion:** give each piece of state a stable identity outside the content hash, such as
its module and name. The graph then describes how to initialize it, and the running actor holds
its contents.

### 2. Old callbacks would change meaning

The proposal has a copied function value keep its original code. Today it mostly follows edits:
it keeps its own body, but the top-level names in that body resolve to the current definitions
(`modules.wisp:744`). In a test, a saved copy of an imported function went from 6 to 15 after
`bonus` was changed in the file and the module reloaded.

Pinning the helpers as well is a change to the language, and should be presented as one.

### 3. The REPL allows unfinished programs

At the REPL you can define `even?` before `odd?` exists, and a module can name a function that
is never defined. Both load, and fail only if the missing name is reached. A graph of resolved
references can't express that.

**Suggestion:** give the graph an explicit unresolved reference, allowed in a live workspace
and refused when a root is published or compiled.

### 4. Macros need canonical IDs

Each expansion gives the names it introduces a fresh key from a session counter (`$syntax-id`,
`syntax-rules.wisp:216`). Unless those keys are normalized before hashing, the same source gets
different IDs depending on what was expanded before it. Replacing bound names with binder
positions would do it.

## Underestimated work

**The shared frontend.** This is the largest piece. The compiler refuses macros
(`emit.rs:381`) and every other form outside its subset, and it does its own name resolution in
Rust.

**Saving with comments.** The reader keeps neither comments nor positions. `check.wisp` works
around this by reading the text again to find where forms start. Replacing whole top-level forms
in the file is a realistic first version. It would preserve the comments between definitions,
but not those inside an edited one.

## Answers to the proposal's questions

1. **Identity.** Yes, accept different IDs for reordered recursive groups.
2. **Live references.** Follow the new definition by default, as today, and make pinning
   explicit.
3. **State.** Keep existing state, mark values computed from changed definitions as stale, and
   never rerun effects silently. So a cached value computed from `bonus` is flagged, and
   reopening a socket is an explicit act.
4. **Architecture.** First measure re-resolving after an edit to a widely used helper or macro,
   because the ID of everything that depends on it changes. Then measure memory with many old
   roots retained.

## Suggested order

1. `in-module`, `diff`, `discard` and `save` on today's evaluator.
2. The interpreter's macro expander shared with the compiler. This is already planned as brick D
   of [WISP-MACRO-EXPORTS.md](WISP-MACRO-EXPORTS.md).
3. A resolver that only computes IDs, for diffs and build caching. Nothing runs from it yet.
4. Running a program from its root, with the state rules settled.
5. An evaluator over the new IR, only if the earlier steps show a need for it.

Steps 1 to 3 are useful even if the work stops there. The proposal's single end-to-end
experiment needs nearly all five before it gives an answer, so I would split it along these
lines.

## Next step

Add a "State and identity" section to the proposal that answers the three questions in gap 1.
Running from a root, pinned callbacks and retained old versions all depend on those answers.
