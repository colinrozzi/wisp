# Principles

The decisions that shape Granite and Wisp, with the reason for each, so they don't have to
be found again. Judge a change, and a ticket, by these. When a change makes a new decision
of this kind, add it here in the same PR.

Each one says what was decided, why, what it means in practice, and where it was decided.

## What each language is for

- **Wisp** is a nice, featureful language for writing actors. It compiles straight to wasm,
  and gives an interactive development environment for fast iteration.
- **Granite** is a high-performance, low-level language. Like Rust, it moves checks into the
  compiler to make programs fast and safe.

*Colin, 2026-12-25.*

## The REPL is how you develop

Developing at the REPL, against a live actor, is one of the most powerful things here, and
should be used more. Write in the REPL, then ship compiled.

**So:** a feature should work at the REPL, not only in compiled code.

*Colin, 2026-12-25.*

## Compiled Wisp is the main line

What ships is compiled Wisp: Wisp compiled through Granite to wasm. The interpreter is
for developing and for the REPL.

**So:** a Wisp feature isn't finished until the compiled path has it, or the gap is
written down.

*Decided 2026-12-25 (ticket t-d3a40d).*

## The self-hosted compiler is frozen

The Granite compiler written in Granite is a demonstration that bootstrapping works. It is
frozen, and new language work goes into the Rust compiler.

*Decided 2026-12-25 (ticket t-526b4e, #224).*

## Types are written with `<>`

Type arguments are written `list<s32>`, `result<ticket string>`, in source as well as in
docs.

**So:** it is reader sugar for the list forms, `(list s32)`, which stay valid. The type
checker, codegen and macros only see lists. `<` right after a name, with no space, opens
type arguments; any other `<` is part of a symbol.

*Decided 2026-12-25 ([docs/proposals/TYPE-SYNTAX.md](docs/proposals/TYPE-SYNTAX.md), #222; ticket
t-0d8c29).*

## Granite programs can be proved

Granite is built so that its programs can be formally verified: contracts checked at run
time first, then proved with an SMT solver, then actor invariants. The plan is
[docs/proposals/VERIFICATION.md](docs/proposals/VERIFICATION.md); these choices are made:

- **An unproved contract isn't an error.** Its check stays, `granite verify` reports it, and
  a project can choose to make it strict in CI.
- **Run-time checks:** `requires` on, `ensures` off, actor invariants on, by default.
- **Overflow wraps**, and proofs model it as wrapping. It isn't an error.
- **Prove small first:** the tickets rule on a list of events before the real event graph.

**Why:** Granite's values are immutable, so a function is already close to a formula; the
Rust verifiers spend most of their effort on `&mut`. Running on wasm and Theater adds
isolation and determinism.

**So:** compiled code checks its bounds. An index out of range in `list-get`, `string-ref`,
`substring` or `list-set!` traps, where `granite eval` reports an error (ticket t-c3c26e).

*Decided 2026-12-25 (tickets t-db319c, t-165dd3).*

## A trapped actor never runs again

This is Theater's rule ([Theater's PRINCIPLES.md](https://github.com/colinrozzi/theater/blob/main/PRINCIPLES.md)):
after a trap the instance is finished, and its supervisor starts a new one from `init`.
Errors are values: a Wisp error or a Granite `result` `err` is an answer, and the actor
carries on.

**So:** report a problem with a request as an error, never with a trap. A proof of an
actor's invariant may assume that a trap ends the actor.

*Decided 2026-12-25 (ticket t-16fae9).*

## The REPL follows Theater's main

`theater-repl` depends on Theater's `main` branch, not a tag or a fixed rev, like keeper and
ntwk. `Cargo.lock` pins the commit, so a build is still repeatable.

**So:** `cargo update theater` in `wisp/actor/legacy-host` moves it, and what breaks is
fixed in the same PR.

*Decided 2026-12-25 (ticket t-67784594fb8c).*

## Working here

PRs merge fast, and problems are fixed forward: CI runs the full tests on main, not on
every PR. See [CONTRIBUTING.md](CONTRIBUTING.md).

*Colin, 2026-12-25.*
