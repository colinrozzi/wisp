# Landing the shared Wisp IR

**Implementation proposal for review · January 2027**

Should one resolved program drive a live session, a compiled package and
development tools? We propose committing to both backend migrations now,
then retiring the old execution paths once the same programs pass on each.
This advances the conditional evaluator step in
[Live Wisp programs](LIVE-PROGRAMS.md#how-we-would-decide-whether-to-ship).
That proposal defines the user experience. This plan defines how we get there.

## What the experiments established

[Scoped editing](https://github.com/colinrozzi/wisp/pull/276) lets a session
change, inspect, discard and save definitions in a loaded module.
[Shared lexical resolution](https://github.com/colinrozzi/wisp/pull/277)
gave the interpreter and compiler a common expansion and lowering path for
private macros, function shorthand, local bindings and contract shapes.
The checker uses the lexical pass on unexpanded bodies to keep source positions.

A local slot already answers which parameter a closure captures. It cannot
tell us which imported helper a call uses, whether changing that helper
invalidates a compiled caller, or which version a running call sees.
Those are the next questions for the frontend.

## The proposed boundary

Granite code under [wisp/interpreter](../../wisp/interpreter/) owns the
frontend. The Rust compiler runs it as Wasm through the existing
[reader boundary](../../wisp/compiler/src/read.rs). Hosts supply source
through their existing capabilities. Resolution needs no authority to run
initializers or perform arbitrary host calls.

| Representation | What it carries | Consumers |
| --- | --- | --- |
| Source document | Original bytes, comments, spans, edits and expansion origins | Save, diff and diagnostics |
| Resolved module | Imports, exports, contracts, ordered initializers and expression nodes with explicit references | Checker, dependency analysis and both backends |
| Program root | Entry module, reachable definition groups, interfaces and initialization order | Interpreter, compiler and inspection tools |
| Actor state | Current root, active calls, live binding cells and explicitly retained roots | Interactive execution |

For example, in `(define (f x) (let (x (+ x 1)) (lambda () x)))` the
initializer reads slot 0 and the closure captures slot 1. An imported
`+` must resolve to its provider. A builtin `+` must identify the builtin.
The emitter should never have to infer which one the author meant.

Unfinished workspaces can keep unresolved references with source locations.
Executing an affected expression reports the missing name. Publishing a
runnable root or compiling its reachable graph requires complete resolution.
Keep source origins alongside nodes so two uses of identical code can still
point to different lines.

## Landing sequence

Each change below should be independently reviewable. Keep the current
execution paths as test oracles during migration. Compare results on fresh
instances with recorded host inputs so differential tests never repeat real
external effects.

### A. Establish the baseline

Run the repository's locked Wisp build, lint and test jobs on the stack.
The experiment used cached Wasmtime and Pack versions with temporary byte
adapters. Recheck the wire boundary against the pinned dependencies.
Record cold load time, warm edit latency, retained bytes, compile time and
Wasm size for the points example and the existing eventmodel corpus.

**Exit test.** Run the same module with the interpreter and compiled package.
Compare return values, the order of host calls, error sites and whether a
failed initializer prevents subsequent effects. Save the baseline for G.

### B. Resolve modules and macros once

Give the frontend a source provider and a module graph. Resolve import sets,
aliases, re-exports, definition-site macro references and nominal types.
Keep transformer dependencies separate from runtime calls. Reuse the
[macro export rules](WISP-MACRO-EXPORTS.md). Report expansion cycles with
their import path. Preserve existing restrictions on exporting defmacro.

**Exit test.** Import a syntax-rules transformer through a renamed import.
Give its private helper and a caller local the same spelling. Both backends
must use the defining module's helper. Check that conflicting imports and
invalid contracts identify the same source forms before initialization.

### C. Give executable forms explicit nodes

Lower literals, local reads, module references, builtin references, calls,
lambdas, conditionals, parallel lets, sequences and matches into tagged
nodes. Represent binding sites, tail positions, contract boundaries and
initialization order explicitly. Inventory the remaining forms, including
typed functions and actor operations, against each backend's supported set.
An unsupported compiled node must produce a diagnostic at its source.

**Exit test.** Compare normalized trees for shorthand and explicit lambdas,
shadowing, active unquotes and nested patterns. Run the recursion checker
on resolved calls and verify warning locations through expansion. Preserve
useful source diagnostics even when a dependency cannot load.

### D. Identify definitions and roots

Compute strongly connected components of resolved definition references.
Encode references within a component as member indices and outgoing
references as dependency IDs. Hash each group once. Identify a member by
the group ID and index. Propose source order for member numbering initially.
Reordering a recursive group can therefore change its ID.

Include literal types, resolved references, contracts, initialization order
and a language semantics version wherever they affect behavior. Exclude
comments, source paths, local display names and macro freshness counters.
Keep compiled artifact keys separate so target and toolchain changes can
invalidate a build without changing source identity.

**Exit test.** Two fresh sessions with different macro histories produce
the same root. Rename a local and move a comment without changing it.
Change one member of a mutually recursive pair and verify both members and
their callers change IDs while an unrelated definition keeps its ID.
Removing a required object must report its ID and referring definition.

### E. Execute the graph in a session

Evaluate nodes with the existing runtime, capabilities, step limits and
tail-call machinery. Choose a code root on entry and keep it through the
call. Saved callbacks follow the workspace on their next invocation unless
explicitly pinned. Pinning retains code. Live state remains actor-local.

Stage edits before switching roots. Follow the
[live binding rules](LIVE-PROGRAMS.md#what-happens-to-live-state) for
unchanged, directly edited and potentially stale values. Keep aliases
shared and separately initialized maps separate. Reject destructive resets
until explicitly requested. Document which external effects cannot be undone
if an initializer fails. Release old graphs when no call or pin needs them.

**Exit test.** Edit a helper during a call. The active call finishes on the
old code, the next call sees the edit and a pinned callback keeps the old
code. Test discard, reload, failed validation and repeated edits around a
live map. Check bounded stack use under deep tail recursion and bounded
retention after releasing pins.

### F. Compile a selected root

Lower the same nodes through Granite. Keep closure conversion, Pack ABI
conversion and code generation in Rust. Consume resolved targets and the
ordered initialization plan. A build must be able to finish from its
selected graph after the workspace moves on.

**Exit test.** Compile two roots of the same module after deleting the edit
log. Each must agree with its interpreted result. Compare initialization
through a bundle require and a direct export call, including repeated calls
after failure. Run the eventmodel differential corpus on both.

### G. Ship the workflow and remove duplicate paths

Expose editing and inspection through both CLI and MCP. Let a developer
inspect the selected root, a definition's ID, its dependencies and its
callers. Command spellings remain open. Retire the old evaluator and
compiler analysis paths after the comparison suite passes. Keep the cases
as permanent regression tests.

**Release test.** Use [points](LIVE-PROGRAMS.md#start-with-the-experience)
and a second module importing score. Both callers give 6 for three rounds.
Change bonus to 5 and observe 15, discard and observe 6, then reapply and
save. Restart and compile from disk. Both give 15 and the comment survives.
An external file change must block a conflicting save and preserve both
the external contents and the pending edit.

Repeat A's measurements with a leaf edit and a widely used helper edit.
Report definitions revisited, latency, retained memory, build time and
artifact size. Review regressions before removing the comparison paths.

## Decisions for review

1. Is source order acceptable for recursive member numbering, given the
   extra invalidation on reorder?
2. Should replacement of a value containing a possible open handle be
   blocked until reset, or can the actor reliably identify owned resources?
3. Which workloads and regression limits should gate the backend switch?
   Set these after the baseline and before migrating execution.

This project ends at local execution and compilation from in-memory roots.
Distribution, a permanent storage format and immutable revision history
remain outside scope. Saving still writes ordinary Wisp source.
