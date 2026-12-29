# Proposal: how Granite programs get verified

**Status:** proposed, for Colin to read (ticket t-165dd3, the first step of t-db319c).
Of the plan (§7), items 5 and 6 are implemented: `requires` and `ensures` are type-checked,
and checked at run time (§2.5). Nothing proves them yet.
**Related:** [ELABORATION.md](ELABORATION.md), [MEMORY.md](MEMORY.md),
[TYPE-SYNTAX.md](TYPE-SYNTAX.md) (the `<>` form used below),
[changes/GENERICS-AND-TRAITS.md](../changes/GENERICS-AND-TRAITS.md).

## Summary

Write contracts on functions and an invariant on an actor's state. Check them at run
time first. Then have `granite verify` prove them with Z3 and drop the checks it proved.

```lisp
(fn apply ((t ticket) (e event)) : result<ticket string>
  (ensures (r)
    (match r
      ((ok n)    (and (allowed t e) (== n (after t e))))
      ((err why) (not (allowed t e)))))
  ...)
```

What I found:

1. **Granite is a better base than Rust for this, mainly because values are immutable.**
   The Rust verifiers spend most of their machinery on `&mut`. Granite has none, so a
   function is close to a formula already. Linearity helps in a narrower place: handles,
   protocols and ghost tokens (§3.4).
2. **The tickets rule is within reach.** I wrote it in Granite, encoded its obligations
   by hand, and Z3 proves the step, the actor invariant and the one clever shortcut in
   the Rust code, each file in under a second (§5). That is an encoding I wrote, not one
   a tool generated.
3. **The English rule is not quite the real rule.** "Only the reporter or assignee may
   change status" is judged by what the writer *had seen*, not by who is assigned now.
   Writing the spec forces that choice into the open (§5.5).
4. **Two things in today's system would undermine a proof** and should be fixed first:
   - Compiled `list-get`, `string-ref` and `substring` didn't check bounds (ticket 1 in §7;
     fixed, t-c3c26e). `(list-get xs -1)` returned 16, a word of the allocator's own header,
     where `granite eval` reports an error.
   - A handler that traps leaves its actor's globals half-written, and `resume` could
     carry on from there (§4.3; decided, and fixed in Theater #300).

What a proof would *not* say: that Z3, our condition generator, Granite's code generator,
wasmtime or Theater are correct. §6 lists everything trusted.

**Decisions I'd like from you** are in §8. The staged plan is §7.

---

## 1. Survey

| | Verifies | Specs are written | The solver sees | Take for Granite |
|---|---|---|---|---|
| **Verus** | Rust, including low-level and concurrent code | in a Rust-like language, inside the source | small first-order queries to Z3 | the three modes; small queries; triggers shown to the user |
| **Dafny** | its own language, compiled to C#, Java, Go, JS, Python | clauses on methods | Boogie programs, then Z3 | the clause vocabulary; `expect`; the brittleness advice |
| **Creusot** | safe Rust | attributes, in Pearlite | Why3 (Coma), then Alt-Ergo, Z3, cvc5, Colibri2 | values as plain logic; termination rules; view functions |
| **Prusti** | safe Rust | attributes | Viper: permissions, then Z3 | useful checks with no spec at all |
| **F\*** | its own dependently typed language | in the types | Z3, plus tactics | fuel; the proven path to wasm; where *not* to go |
| **Liquid Haskell** | Haskell | refinement types in comments | decidable implications; Z3 or cvc5 | refinements on parameters, later; inference, later |
| **WasmCert** | wasm itself | theorems in Rocq and Isabelle | nothing: proofs are by hand | the formal target for stage 4 |

### 1.1 Verus

- **What:** functional correctness of Rust, up to
  [OS and distributed-system components](https://www.microsoft.com/en-us/research/publication/verus-a-practical-foundation-for-systems-verification/).
- **Specs:** `requires`, `ensures`, `invariant`, `decreases`. Code is in one of
  [three modes](https://verus-lang.github.io/verus/guide/modes.html): `spec` (pure maths,
  erased), `proof` (erased, but checked) and `exec`. Its key idea is that specs are
  [not checked for linearity, while proofs and code are](https://arxiv.org/abs/2303.05491).
  A proof can then hold a linear *ghost permission* that says who may touch a location.
- **Integers:** `int` and `nat` are unbounded and exist only in ghost code. Overflow in
  `exec` code is
  [an obligation](https://verus-lang.github.io/verus/guide/integers.html).
- **The solver:** Z3. Recursive spec functions unfold
  [once by default](https://verus-lang.github.io/verus/guide/recursion.html).
  Quantifiers fire on *triggers*, which the user can
  [choose](https://verus-lang.github.io/verus/guide/forall.html). Nonlinear arithmetic
  and bit operations are off by default and
  [asked for by name](https://verus-lang.github.io/verus/guide/nonlinear.html).
- **Run-time checks:** none by default. A macro can
  [turn a spec function into executable code](https://verus-lang.github.io/verus/guide/exec_spec.html).
- **Trust:** `assume` and `external_body` are explicit, and a `--no-cheating` flag
  [confines them to marked code](https://verus-lang.github.io/verus/guide/tcb.html).
- **Take:** nearly the whole shape. Also the `--no-cheating` idea, from day one.

### 1.2 Dafny

- **What:** a language designed for verification, with classes and a mutable heap.
- **Specs:** `requires`, `ensures`, `invariant`, `decreases`, `ghost`, `lemma`, and
  `reads`/`modifies` to say which heap objects a method touches. Those last two exist
  because its heap is mutable and shared, and Granite doesn't need them.
- **The solver:** Z3 through Boogie. Recursive functions unfold
  [once when assumed, twice when asserted](https://dafny.org/latest/DafnyRef/DafnyRef#sec-fuel).
- **`expect`:** the verifier assumes it and the program
  [checks it at run time](https://dafny.org/latest/DafnyRef/DafnyRef#sec-expect-statement).
  This is the right tool at a boundary with unverified code.
- **Brittleness:** proofs break under unrelated edits. Dafny's
  [advice](https://dafny.org/blog/2023/12/01/avoiding-verification-brittleness/) is
  opaque functions, small lemmas, and a limit on solver *resources* rather than time, so
  results repeat across machines.
- **Take:** the vocabulary, `expect`, and resource limits.

### 1.3 Creusot

- **What:** safe Rust: no panics, no overflow, plus whatever you state.
- **Specs:** `#[requires]`, `#[ensures]`, `#[invariant]` and `#[variant]`, in a pure
  logic called Pearlite. `x@` is a value's *view*, its mathematical model.
- **Its key idea:** a `&mut T` is a pair, the current value and a
  [*prophecy* of the final one](https://guide.creusot.rs/representation_of_types/mutable_borrows.html).
  Rust's borrow rules make that sound, so no heap appears in the logic at all.
- **Ghost code** must terminate and be
  [erasable](https://guide.creusot.rs/ghost.html). Logic functions must terminate, or
  [you can prove false](https://guide.creusot.rs/termination.html). Ordinary code gets
  partial correctness by default.
- **The solver:** Why3 sends each goal to several provers. Running out of memory is a
  [documented gap](https://guide.creusot.rs/limitations.html).
- **Take:** values as plain logic, which Granite gets without prophecies, and the same
  termination rules.

### 1.4 Prusti

- **What:** safe Rust.
  [With no annotations](https://github.com/prusti/prusti) it already proves the absence
  of panics and overflow.
- **Specs:** pre- and postconditions, loop invariants, `#[pure]` functions usable in
  specs, and *pledges* (what will hold when a borrow ends).
- **The solver:** it translates to Viper, a permission logic. Each Rust type becomes a
  predicate that owns its memory, and Rust's types
  [supply that part of the proof](https://doi.org/10.1145/3360573).
- **A warning from it:** the user must make sure `#[pure]` functions terminate. One that
  doesn't lets you
  [infer false](https://github.com/prusti/prusti/blob/main/docs/user-guide/src/verify/pure.md).
  Granite should check it.
- **Take:** value before any spec is written. "This can't trap" needs no annotation.

### 1.5 F\*

- **What:** a dependently typed language with effects. Used for real cryptography.
- **Specs:** in types: `x:int{x > 0}`, `Pure t (requires p) (ensures q)`, `Lemma`.
- **The solver:** Z3 for each obligation, with
  [fuel, patterns](https://fstar-lang.org/tutorial/book/under_the_hood/uth_smt.html) and
  tactics when it isn't enough. The default is to retry with more fuel, up to 8.
- **Wasm:** a subset, Low\*, has been
  [compiled to WebAssembly](https://www.microsoft.com/en-us/research/publication/formally-verified-cryptographic-web-applications-in-webassembly/)
  for a verified Signal implementation. The translation was formalised on paper; its
  implementation, a few thousand lines of OCaml, is trusted. That is where Granite would
  stand after stage 2.
- **Take:** the precedent. Not the dependent types: ELABORATION.md rightly counts "never
  runs code to check a type" as something Granite has going for it.

### 1.6 Liquid Haskell

- **What:** Haskell, with refinements such as
  [`{v: Int | v > 0}`](https://ucsd-progsys.github.io/liquidhaskell/specifications/) on
  ordinary types.
- **The solver:** predicates come from an SMT-decidable logic, so checking is predictable,
  and much is *inferred* rather than written. `measure` and `reflect` lift Haskell
  functions into the logic. *Proof by logical evaluation*
  [unfolds them](https://arxiv.org/abs/1711.03842) in place of quantified axioms.
- **Termination** is [checked by default](https://ucsd-progsys.github.io/liquidhaskell/options/).
- **Take:** `(i : s32 where (< i n))` would be a good shorthand for `requires`, once
  contracts work. Its inference needs a constraint solver, so not now.

### 1.7 WasmCert and wasm's mechanised semantics

- **What:** not a program verifier. It is wasm's own semantics, written in a proof
  assistant, with proofs about the language.
- **[WasmCert-Rocq](https://github.com/WasmCert/WasmCert-Coq)** (formerly -Coq) covers
  Wasm 2.0 plus tail calls. It has proofs of type safety and an interpreter proved sound
  against the semantics and run on the official tests. Its README says the tail-call part
  is not tested. Granite emits tail calls for every loop, so that matters to us.
- **[WasmCert-Isabelle](https://github.com/WasmCert/WasmCert-Isabelle)** is the sister
  project, with its own soundness proof.
- **Iris-Wasm** is a separation logic over the Rocq version, for proofs about modules by
  hand.
- **[SpecTec](https://webassembly.org/news/2025-03-27-spectec/)** is the language the
  official spec is now written in, since
  [Wasm 3.0](https://webassembly.org/news/2025-09-17-wasm-3.0/). It is meant to generate
  the prose, the formulas and prover definitions from one source. The Rocq output was
  work in progress when announced (March 2025). It may replace hand-written
  mechanisations, so check again before starting stage 4.
- **Compilers proved against it:**
  [CertiCoq-Wasm](https://www.cl.cam.ac.uk/~jp622/certicoq-wasm.pdf) is a verified
  backend, itself written in Coq. Namjoshi and Xue's
  [self-certifying framework](https://antonxue.github.io/files/papers/namjoshi2021self.pdf)
  has each optimisation emit a proof that an independent checker validates. The second
  fits Granite better, because it doesn't require rewriting the compiler in a proof
  assistant.
- **Take:** a precise meaning for "the emitted wasm is right", and a warning about size
  (§6).

### 1.8 What the survey says as a whole

- Everyone lands on the same clauses. There is no reason to invent new ones.
- The successful tools remove the heap from the logic. Granite's is already gone.
- Everyone's hard part is quantifiers and recursion, and the user ends up knowing about
  triggers and fuel. Granite won't escape that. It can keep the common cases away from it.
- Verus and Dafny both keep run-time checking separate from proof. Starting from
  run-time checks, as t-db319c plans, is less common and suits Granite, because
  contracts are useful before the prover exists.

---

## 2. Spec syntax

### 2.1 Clauses on a function

They go between the return type and the body, where `where` already goes, and in this
order:

```lisp
(fn list-find<T> ((xs : list<T>) (target : T) (i : s32)) : option<s32>
  (where Eq<T>)
  (requires (<= 0 i (list-len xs)))
  (ensures (r)
    (match r
      ((some k) (and (<= i k) (< k (list-len xs)) (== (list-get xs k) target)))
      ((none)   (forall (k i (list-len xs)) (not (== (list-get xs k) target))))))
  (decreases (- (list-len xs) i))
  body)
```

| Clause | Means |
|---|---|
| `(requires c ...)` | the caller must make every `c` true |
| `(ensures (r) c ...)` | with the result named `r`, every `c` holds on return |
| `(decreases e)` | `e` gets smaller at each recursive call and stays at or above 0 |

- **The result is named, not a magic word.** `result` is already a type in Granite.
- **There is no loop `invariant`,** because Granite has no loops. A tail-recursive
  helper's `requires` is the loop invariant. `list-find` above shows it.
- **There is no `modifies` or `reads`.** Values don't change, and the compiler can work
  out which globals a function touches. `rc.rs` already does such an analysis.
- **`(old $g)`** in `ensures` is a global's value on entry. Parameters don't need it.
- **Each clause appears at most once,** in the order above. An older compiler rejects
  contracts instead of ignoring them, and this one rejects `decreases` (item 14) and
  `(old $g)`, which no ticket has yet.

### 2.2 Invariants

On a type, true of every value of it:

```lisp
(record range (lo s32) (hi s32)
  (invariant (<= lo hi)))
```

It is checked where a `range` is built. Values are immutable, so that is the only place it
can break. That is a real simplification: in Rust or Dafny an invariant can be broken by
any later write.

On an actor's state, with the global it describes:

```lisp
(invariant $state (s)
  (== (state.ticket s) (replay (state.start s) (state.log s)))
  (legal (state.start s) (state.log s)))
```

§4 says when it is checked.

### 2.3 The language inside a contract

Granite's own expressions, plus:

| Form | Means |
|---|---|
| `(and a ...)`, `(or a ...)`, `(not a)`, `(==> a b)` | logic, short-circuiting |
| `(== a b)` | the same value, for any type, structurally |
| `(forall (i lo hi) c)`, `(exists (i lo hi) c)` | for `lo <= i < hi` |
| `(forall (x xs) c)`, `(exists (x xs) c)` | for each element of a list |
| `+ - *`, `< <= > >=` | on unbounded `int` (below). Comparisons chain: `(<= 0 i n)` |

- **Quantifiers are bounded by default,** so every contract can also run. An unbounded
  `(forall ((x : T)) c)` is allowed in ghost code only.
- **Arithmetic in a contract is on `int`,** which has no width. `(+ a b)` there never
  wraps. In code, `(i32.add a b)` wraps as wasm says, and the prover models that. The
  difference is the point: a contract about a midpoint fails if the code can overflow.
- **Any function that is pure, total and ghost-safe may be called in a contract.** The
  compiler checks this. It never trusts it (see Prusti's warning, §1.4).
- **A condition is a `bool` or an `s32` 0/1,** as in `if`: wasm comparisons and `string=?`
  return `s32`.

As implemented (item 5, `src/compiler/contracts.rs`):

- **These operators exist only in contracts,** and there they come before a function, macro
  or trait method of the same name. With `std/num.wisp` included, `+` in a body is the
  trait's and wraps; in a contract it doesn't.
- **An `int` mixes with every integer type** in `==`, comparisons and arithmetic, and can be
  an index. To pass one to a function, cast it: `(f (s32 (+ i 1)))`, which wraps.
- **A quantifier's variable has its bounds' type** when both have the same one, so in
  `(forall (k i (list-len xs)) ...)`, `k` is an `s32`. Otherwise it is an `int`.
- **Impure means:** sets a global, calls an import, changes a list in place, uses raw
  memory, or mints, releases or consumes a capability or other linear value. Calls are
  followed all the way down. Reading a global is allowed.
- **Termination isn't checked:** a contract may call a recursive function. A prover must
  not unfold one before `decreases` (item 14) shows that it ends.

### 2.4 Ghost code

Ghost code exists for the proof and is erased from the wasm.

| Form | Means |
|---|---|
| `(spec name (params) : T body)` | a function for contracts only |
| `(lemma name (params) (requires ...) (ensures ...) body)` | a proof. Calling it makes its `ensures` known |
| `(let (ghost x e) body)` | a value only ghost code may use |
| `(assert c)` | prove `c` here, then use it |
| `(expect c)` | **check `c` at run time, always,** then use it |
| `(assume c)` | use `c` with no proof. Refused unless the function is `(trusted "why")` |
| `(trigger e)` in a quantifier | when the solver should use it |

Rules:

- Ghost code can read real values. Real code can't read ghost ones.
- Ghost code can't set globals, call imports or consume linear values.
- `spec` functions and lemmas need `decreases` when they recurse. Without it, one that
  calls itself forever would prove anything.
- A lemma by induction is a recursive lemma, as in Dafny. No tactic language.
- `spec` and `lemma` are forms of their own, so the parser knows early what to erase.

### 2.5 Checking at run time

As implemented (item 6, `src/compiler/contract_checks.rs`). One pass writes the contracts
into the typed program as ordinary code, before either back-end, so both check the same
thing.

- **The switch** is `--contracts off|requires|all`, on `compile` and `eval`. The default is
  `requires`; `all` adds `ensures`. `GRANITE_CONTRACTS` overrides it, and is the only switch
  the REPL has. Actor invariants (item 9) aren't there yet; they are to be on by default.
- **A failure** says `contract failed: requires (> n 0) of 'half', at prog.wisp:2:13`. Eval
  gives that as its error. Compiled code traps in a function of that name, because a trap has
  no message but every host prints the names in its backtrace. A condition written by a macro
  is shown expanded, at the clause that uses the macro.
- **`requires` runs at the start of the function,** at every call, so its cost is paid on
  each step of a loop. Tail calls stay tail calls.
- **`ensures` is checked where a recursion is entered,** not on each call inside it. A
  function that calls itself, or functions that call each other, count as one recursion. So a
  loop keeps constant stack, but **a mutually recursive function's `ensures` isn't checked when
  the call comes from inside its own group.** Calls that contracts make count too, so a
  contract may use the function it is on: `(ensures (r) (== (f r) r))`. A `requires` that
  leads back to its own function is likewise checked only from outside.
- **`int` is exact.** It is held in 64 bits where the types show that it fits, and in a list
  of limbs where it may not: `(+ a b)` on two `s64`s, say, or a `u64` with anything but
  another `u64`. In a loop of five million steps, `(<= 0 i n)` cost nothing measurable, and
  an invariant that needs limbs 0.6 µs a step.
- **`==` on floats** is numeric, except that a NaN is the same as a NaN: any value is the same
  as itself.
- **An index that is an `int`** is out of range if it isn't an `s32`. It doesn't wrap.
- **`ensures` sees the arguments after the body.** That only matters for a list the body
  changes with `list-set!` and the like, or any `list-push` under `--no-rc`.

---

## 3. Stage 2: the fragment, and how it's proved

### 3.1 What's in

| In | Modelled as |
|---|---|
| `s32 s64 u8 u16 u32 u64` | integers with a range; `add`/`sub`/`mul` wrap |
| `bool` | true or false; an `s32` condition is `x != 0` |
| records, tuples, variants, `option`, `result` | solver datatypes |
| `list<T>` | an abstract sequence: `len`, `at`, `push`, with axioms and triggers |
| `string` | a sequence of bytes, with equality |
| `if`, `let`, `match`, `begin`, calls, recursion | §3.3 |
| `global.get`, `global.set` | a value threaded through the function |
| generics, traits, function parameters | nothing: they're gone by then |

Two choices there came from trying them:

- **Lists use our own axioms, not Z3's built-in sequences.** Asked whether pushing a good
  element onto a list of good elements keeps them all good, Z3 4.16 answers `unknown` with
  its own sequences. It proves it at once with three axioms and triggers
  ([lists.smt2](verification/lists.smt2)).
- **Wrapping is modelled, not forbidden.** Verus makes every overflow an error. But
  `i32.add` wraps by definition and hashes rely on it. So the prover uses the true
  meaning, and `(lo+hi)/2` fails its contract with the counterexample `lo = 2147483646`,
  `hi = 2147483647` ([wrap.smt2](verification/wrap.smt2)).

### 3.2 What's out

| Out | Why |
|---|---|
| `f32`, `f64` in contracts | solvers are slow on floats, and wasm leaves some NaN bits open |
| raw memory: `i32.load`, `heap-alloc`, `string-addr`, ... | needs a memory model |
| `list-set!`, `list-push!`, `list-truncate!` | change a list others can see (§3.4) |
| `any`, `raw-invoke` | no static type to reason with |
| multiplying two variables; bit operations | undecidable or slow. Only `and`/`or` of 0 and 1 are known. Later, by request, as in Verus |
| termination of ordinary functions | needs `decreases`. Without it the claim is "if it returns, then ..." |

A function that uses something out keeps its run-time checks and is reported as
`unsupported`, with the reason and place. Its callers may still rely on its contract,
since the check runs.

### 3.3 Generating the conditions

**Where:** on the typed `Program` that `analyze()` returns, before either back-end. By then
macros are expanded, generics are copied per type and function parameters are replaced by
names, so there is nothing higher-order left. `Expr::At` still has source places, which
errors need. A generic function is proved once per type it's used at. That costs repeats,
and an unused generic is never proved at all.

**How:** one pass through each function, carrying what is known on the current path. Each
expression gives a solver term, and may give *obligations*: things that must follow from
what is known.

| Expression | Obligation | Then known |
|---|---|---|
| start of `f` | | its `requires`; each parameter's range and type invariant |
| `(if c a b)` | | `c` in `a`, not `c` in `b` |
| `(match e ((k x) a) ...)` | | in each arm, `e` is `(k x)` |
| `(let (x e) b)` | | `x` equals `e` |
| `(list-get xs i)` | `0 <= i < len` | |
| `(i32.div_s a b)` | `b` isn't 0, and not `-2^31 / -1` | |
| build a type with an invariant | the invariant | |
| `(f a ...)` | `f`'s `requires` | `f`'s `ensures`, for a fresh result. Globals `f` may set are unknown again |
| an import | its `requires` | its `ensures`, which is checked at run time (§4.2) |
| end of `f` | its `ensures` | |

Notes on the table:

- **A call uses the contract, not the body.** That keeps each query small and stops an edit
  in one function from breaking proofs elsewhere. The exception is a small, pure,
  non-recursive function with no contract, such as `runs` in §5. Its body is its spec.
- **A recursive call may assume its own `ensures`.** That is induction. It gives "if it
  returns", and `decreases` makes it "it returns".
- **Recursive spec functions unfold once,** as in Verus.
- **No spec needed:** the obligations about indexes, division and traps apply with no
  annotations. `granite verify` is useful on code nobody has annotated.

**Talking to Z3:** as text (SMT-LIB) to a `z3` process, one per function. The version is
pinned in the flake, and there is a resource limit rather than a time limit. The compiler
doesn't link to Z3, and `granite compile` works without it.

**Answers:**

| Z3 says | We say |
|---|---|
| `unsat` | proved |
| `sat` | refuted, with the values that break it, printed as Granite values |
| `unknown` | not proved. The check stays |

With quantifiers or recursive functions, a *wrong* program usually gives `unknown`, not a
counterexample. I saw this with the actor invariant: remove one check from the code and
Z3 says `unknown` ([history-broken.smt2](verification/history-broken.smt2)). For the
quantifier-free step it gives exact values. So the messages must say which obligation
failed and on which path, and must never call `unknown` an error in the program.

### 3.4 What linearity and capabilities buy

t-db319c says linearity rules out the aliasing that makes verification hard. That needs
sharpening:

- **Immutability does most of it.** Two names for one list are harmless if nobody can
  change it. That holds for *every* ordinary Granite value, with no annotation.
- **In-place writes are the exception.** `list-set!` changes a list for everyone holding
  it. Those operations are out of stage 2. If they came to require a `lin<list<T>>`, a
  write would be the same as making a new list, and they could come in. That is Rust's
  argument, and here it does need linearity.
- **Linear values make protocols checkable.** A file that must be closed once, or a
  transaction that must commit or abort, is a fact the type checker proves already. The
  solver never sees it.
- **Linear ghost tokens** (Verus's idea) are the natural way to say "this message is sent
  at most once". Stage 4.

Three cautions:

- **A capability doesn't prove authority yet.** Any function in the module can write
  `(with-cap (c Store) ...)` and get one. It shows a call went through `with-cap`, not that
  anyone was entitled to it. For real authority, minting has to be limited, for instance
  to `init`.
- **The linear checker has a known hole:** a capability matched out of an `option` or
  `result` can be dropped silently (t-f91c96). Fix that before any proof leans on it.
- **Contracts must not consume.** A `requires` that mentions a linear value only looks at
  it.

---

## 4. Actor invariants

### 4.1 Why this fits Theater

An actor is a state and a set of exports. Theater runs one operation at a time: it holds
the instance's lock from the start of a call to the end, host calls included
(`crates/theater/src/actor/runtime.rs`, `operation_loop`). So there is no interleaving to
reason about, which is the hard part of most concurrent proofs. The proof is an induction:

1. `init` makes the invariant true.
2. Every other export, given the invariant and *any* argument, leaves it true.
3. So it's true after any sequence of messages.

This is how IronFleet proves
[distributed systems](https://www.microsoft.com/en-us/research/publication/ironfleet-proving-practical-distributed-systems-correct/), one
host step at a time. [Anvil](https://www.usenix.org/conference/osdi24/presentation/sun-xudong)
does it for Kubernetes controllers.

### 4.2 The rules

```lisp
(global $state : state mut ...)
(invariant $state (s) ...)

(export "theater:simple/actor.init"
  (fn init (...) ... (establishes $state) ...))
(export "theater:simple/message-server-client.handle-send"
  (fn handle-send (...) ... body))     ; nothing to write: it must preserve it
```

- **Every export must preserve the invariant,** not only those called handlers. Nothing
  outside can tell them apart.
- **`init` is marked `establishes`:** it may not assume the invariant. A string or record
  global holds 0 before `init`, so an export called earlier would break everything. That
  Theater calls `init` first is something we trust.
- **An export's `requires` is always checked at run time, even when all is proved.** Its
  caller is a stranger. The boundary already refuses a badly typed argument with an error
  before any code runs ([CGRF-BOUNDARY.md](../changes/CGRF-BOUNDARY.md)). A failed
  `requires` should be refused the same way, not trap.
- **An import's `ensures` is an assumption about the world,** so it is checked at run time
  as an `expect`, or marked `(trusted "why")`.
- **An import's `requires` is how to constrain what an actor *does*.** Put
  `(requires (allowed ...))` on `publish`, and no path in the actor can publish otherwise.
  The effect signature t-db319c mentions becomes something you can prove against.

### 4.3 A trap halfway

A handler that traps leaves its globals as they were at that moment: nothing rolls back
memory. If anything runs in the actor again, this handler can break a proved invariant:

```lisp
(begin
  (global.set $ticket t)              ; done
  (global.set $log (list-push ...)))  ; traps: out of memory
```

Proving "no traps" doesn't cover it: running out of memory or stack, a host error, and
being interrupted are all outside the proof. Two answers, and I'd take both:

- **Keep the state in one global, set once, last.** Granite computes the value first, then
  stores it with one instruction. The state is therefore always the old one or the new
  one. `granite verify` should require it: at most one `global.set` of a global with an
  invariant on each path, and no import call after it.
- **Never run a trapped actor again.** Decided 2026-12-25 (t-16fae9b3fdd8), as Erlang does
  it: the caller gets an error, the actor ends, and its supervisor starts it again from
  `init`, never from the last state. Before, Theater ended a trapped actor too, but until
  it had, `resume` was accepted and ran the half-written state (reproduced). Theater #300
  makes the instance refuse every call after a trap.

The second is enough to keep an invariant over one actor's state. The first still makes
the proof easier, and what a dead actor leaves easier to read.

The first rule leads to the shape t-db319c describes, and it's also the easiest to prove:
a pure `step : (state, event) -> (state, outputs)`, and a thin handler that calls it,
performs the outputs and stores the state.

If the outputs are performed before the store and it then traps, the world has seen
something the state doesn't record. An invariant over the state alone can't say that.
Theater's chain has both, so it can be found afterwards.

### 4.4 What it doesn't give

- **Facts about several actors.** "Every node agrees" is about a network. It needs a model
  of messages between hosts, as in IronFleet. Not planned here.
- **Progress.** An invariant says nothing bad happens, not that something good does.
- **Who sent a message.** Theater doesn't say, as `actor-main.wisp` notes. For tickets the
  author comes from a checked signature, so that check is one of the trusted parts.
- **State from outside.** A state restored from saved bytes is input. `init` has to check
  it.

---

## 5. Worked example: who may change a ticket

The rule, from `ntwk-tickets/rules/rules.pact`: a status or an assignment is written "by
its reporter or its assignee". The Rust is `judge` and `runs` in `rules/src/lib.rs`.

The solver files are in [verification/](verification/). Run one with
`nix shell nixpkgs#z3 -c z3 -t:5000 step.smt2`.

### 5.1 The code

Without its contracts, and with `s32` for `bool`, this compiles and runs today:
[rule.wisp](verification/rule.wisp).

```lisp
(variant status (open) (in-progress) (done) (closed))
(variant action (set-status status) (assign string) (comment string))
(record ticket (reporter string) (assignee option<string>) (status status))
(record event (author string) (action action))

(fn runs ((t ticket) (who string)) : bool
  (or (string=? who (ticket.reporter t))
      (match (ticket.assignee t)
        ((some k) (string=? who k))
        ((none) false))))
```

### 5.2 The spec

The rule itself, apart from the code that applies it:

```lisp
; who may write what
(spec allowed ((t ticket) (e event)) : bool
  (match (event.action e)
    ((comment text) true)
    (_ (runs t (event.author e)))))

; what it does
(spec after ((t ticket) (e event)) : ticket
  (match (event.action e)
    ((set-status s) (ticket (ticket.reporter t) (ticket.assignee t) s))
    ((assign k)     (ticket (ticket.reporter t) (some string k) (ticket.status t)))
    ((comment text) t)))

(fn apply ((t ticket) (e event)) : result<ticket string>
  (ensures (r)
    (match r
      ((ok n)    (and (allowed t e) (== n (after t e))))
      ((err why) (not (allowed t e)))))
  (match (event.action e)
    ((set-status s)
      (if (runs t (event.author e))
        (ok ticket string (ticket (ticket.reporter t) (ticket.assignee t) s))
        (err ticket string "only its reporter and its assignee may do that")))
    ((assign k)
      (if (runs t (event.author e))
        (ok ticket string (ticket (ticket.reporter t) (some string k) (ticket.status t)))
        (err ticket string "only its reporter and its assignee may do that")))
    ((comment text) (ok ticket string t))))

; and the sentence we started from
(lemma only-its-people ((t ticket) (e event) (n ticket))
  (requires (== (apply t e) (ok ticket string n))
            (or (not (== (ticket.status n) (ticket.status t)))
                (not (== (ticket.assignee n) (ticket.assignee t)))))
  (ensures (runs t (event.author e))))
```

`after` nearly repeats the code. That is normal at this size, and it's not where the value
is. The value is in `allowed`, which is four lines a person can read and agree with, and
in the invariant below, which is about every history.

### 5.3 The step, proved

`apply` has five paths, and each gives one obligation. For `assign` when the author may:

```
known:  e.action = assign k,  runs(t, e.author)
prove:  allowed(t, e)  and  ticket(t.reporter, some k, t.status) = after(t, e)
```

Unfold `allowed` and `after`, and both sides are the same. There are no quantifiers and
no induction, so Z3 decides it either way. [step.smt2](verification/step.smt2):

| Question | Answer |
|---|---|
| does `apply` meet its contract? | proved |
| does the contract imply the sentence? | proved |
| if `assign` forgets to check? | refuted: a ticket of `"A"` with no assignee, and `"no"` assigns it to `"A"` |

### 5.4 The actor, proved

The actor keeps the events it accepted. Its invariant is that the ticket is exactly what
those events make it, and that each was allowed *when it was applied*:

```lisp
(record state (start ticket) (ticket ticket) (log list<event>))

(spec replay ((start ticket) (log list<event>)) : ticket
  (decreases (list-len log))
  (if (== (list-len log) 0) start
      (after (replay start (list-init log)) (list-last log))))

(spec legal ((start ticket) (log list<event>)) : bool
  (decreases (list-len log))
  (or (== (list-len log) 0)
      (and (legal start (list-init log))
           (allowed (replay start (list-init log)) (list-last log)))))

(invariant $state (s)
  (== (state.ticket s) (replay (state.start s) (state.log s)))
  (legal (state.start s) (state.log s)))
```

- **init:** the log is empty, so `replay` is `start` and `legal` is true.
- **handle, refused:** the state doesn't change.
- **handle, accepted:** the new log is `(list-push log e)`. Unfold `replay` and `legal`
  once. What's left is `after` and `allowed` of the old ticket, which is `apply`'s
  contract.

Z3 proves all three in about 30 ms ([history.smt2](verification/history.smt2)). One
unfolding is enough because the spec takes events off the end, where `list-push` puts them.
Written from the front, the same fact needs a lemma by induction. That is the sort of
thing the person writing specs has to know, and no tool will hide it.

Four limits of this check:

- I wrote the encoding by hand, to test the design. No tool generated it.
- It inlines `apply` instead of using its contract.
- `start` is a constant there, not a field.
- Z3 can't confirm that the assumptions are consistent. It says `unknown`, as it does for
  most quantified sets. It did not find a contradiction.

### 5.5 The real rule is harder

ntwk-tickets doesn't keep a list. Events form a graph and arrive in any order, and each is
judged by its *past*, the events its author had seen. The real contract is:

> A status or assign event counts if and only if its author is the ticket's reporter, or
> is the assignee according to the counting events in its past, in order of depth, then id.

- **It allows more than the English.** Someone who was reassigned at the same moment, and
  hadn't seen it, still counts, and theirs may be the last status in the order.
  `rules.pact` says so on purpose. A spec has to say it too.
- **The shortcut in `past` is right.** When an event's parents include every head, the code
  skips the walk and says "everything is in its past". That depends on an unwritten
  invariant: every placed event is a head, or an ancestor of one. With each event's
  ancestors kept as ghost state, Z3 proves that placing an event keeps the invariant, and
  that the shortcut follows from it ([heads.smt2](verification/heads.smt2)). It doesn't
  cover the "waiting for a parent" code, or that the Rust matches my model.
- **Order doesn't matter:** two nodes with the same events agree. This is the property the
  whole design is for, and the hardest here. It needs induction over the graph, so it's
  stage 4 work.

Writing the spec raised two questions about the Rust. Neither is a bug I can trigger:

- `runs` uses `""` for "no assignee" and compares it with the author. An event with an
  empty author could therefore run any unassigned ticket. Authors come from checked
  signatures, so it shouldn't happen, but nothing in this file says so. A contract would:
  `(requires (is-id (event.author e)))`. With `option<string>` the question disappears.
- Assigning to someone outside the project is refused by the `assign` call, but not by
  `judge`. A hand-made event that does it counts on every node. Is that intended?

---

## 6. What's hard, and what's trusted

**Hard, roughly in order:**

1. **Specs are work, and can be wrong.** A proof shows the code matches the spec. For
   tickets the spec is short next to the code. That won't hold everywhere.
2. **`unknown`.** Anything with lists or recursion will sometimes stop proving after an
   unrelated edit. Small queries, one unfolding, a pinned Z3 and resource limits reduce
   this. Every tool in the survey still has it.
3. **Run-time checks aren't free, in ways particular to Granite:**
   - *Tail calls.* An `ensures` runs after the body, so the last call is no longer a tail
     call, and a loop of a million steps would use a million frames. So a self-recursive
     function needs its `ensures` checked on the outermost call only.
   - *In-place updates.* `list-push` writes in place when the list has one owner. An
     `ensures` that mentions the argument afterwards is a second owner, so each push copies
     the list. A checked loop can go from O(n) to O(n²).
   - *Quantifiers* cost a pass over the list each time.

   So checks need a switch (off, `requires` only, all). Proving a check restores the speed.
4. **Strings.** Equality is easy. Parsing (`kind status\nproject ...`) is not. The first
   real target should be proved from parsed events, with the parser left out and tested.
5. **Stage 4's translation validation is a research project.** For each program we would
   show that the wasm does what the typed program does. The arithmetic is direct. The
   allocator, reference counts, in-place reuse and CGRF glue are not, and they're most of
   the output. Validating a small subset with counting off (`--no-rc`) would be the honest
   first step.

**Trusted, even with everything proved:**

| Part | How to keep it honest |
|---|---|
| Granite's front end and the condition generator | run proved functions on random inputs with checks on. A failure is a soundness bug |
| the axioms for lists and strings | few, in one file. Test each against `granite eval` |
| Z3 | pin it. Optionally run cvc5 as well |
| code generation, reference counting | the existing heap verifier; stage 4 |
| list and string lengths fit in `s32` | enforce it in the allocator |
| wasmtime, Theater's one-at-a-time rule, `init` first | outside our reach |
| every `trusted` and `assume` | `granite verify` lists them each time |

The random testing in the first row is cheap, because both back-ends already exist, and I'd
make it part of stage 2 rather than an afterthought. The out-of-range read in §7 is the
kind of thing it finds: the prover would have modelled a trap that compiled code doesn't
have.

---

## 7. Plan, as tickets

Sizes are relative: S, M, L. None of these has been filed.

**First: fixes worth having anyway**

| # | Ticket | Size | Needs |
|---|---|---|---|
| 1 | **Trap on an out-of-range `list-get`, `string-ref` or `substring` in compiled code.** Done (t-c3c26e): both back-ends refuse all three (`tests/bounds.rs`). They read other memory: `(list-get xs -1)` gave 16, and `(substring "ab" 0 12)` a 12-byte string. The interpreter's wasm grew 1.2%, and its speed didn't measurably change | S | |
| 2 | Make `bool` usable (t-905562, in progress) | M | |
| 3 | Track linear values through `option` and `result` (t-f91c96) | M | |
| 4 | Read `<>` types (t-0d8c29). Contracts work without it, but the docs assume it | M | |

**Stage 1: contracts, checked at run time**

| # | Ticket | Size | Needs |
|---|---|---|---|
| 5 | **Parse and type-check `requires` and `ensures`,** with `and or not ==> ==` and bounded `forall`/`exists`. Refuse impure calls. *Done (t-dd394f)* | M | 2 |
| 6 | **Check them at run time in both back-ends,** with a switch. Failure names the clause and its place. *Done (t-56159e), §2.5* | M | 5 |
| 7 | Refuse a call whose export `requires` fails, as a badly typed one is refused | S | 6 |
| 8 | Type invariants on records and variants | S | 6 |
| 9 | **Actor invariants, checked after each export,** with `establishes` and the one-store-last rule | M | 6 |
| 10 | Decide what resuming a trapped actor should do (Theater): never; Theater #300 | S | |

**Stage 2: proof**

| # | Ticket | Size | Needs |
|---|---|---|---|
| 11 | **`granite verify`, first slice:** integers, bools, records, variants, `if`/`let`/`match`, calls by contract. Z3 as a process. Done when §5.3 is proved from source, and the broken version prints its counterexample | L | 1, 5 |
| 12 | Random testing of proved functions against run-time checks, in CI | S | 6, 11 |
| 13 | Lists and strings, recursion, quantifiers with triggers | L | 11 |
| 14 | `spec`, `lemma`, `assert`, `expect`, `ghost`, `decreases`, `trusted`, and erasing them | M | 11 |
| 15 | `granite compile --verify`: prove, then leave out the proved checks. Never from a saved result file, which could be stale | S | 11 |
| 16 | Contracts for `std/list.wisp` and `std/num.wisp`, proved | M | 13 |

**Stage 3: a real actor**

| # | Ticket | Size | Needs |
|---|---|---|---|
| 17 | Prove actor invariants: every export, given any argument | M | 9, 13, 14 |
| 18 | **The tickets rule as a Granite package, on a list of events.** §5.4 from source | M | 17 |
| 19 | The same on the event graph: `past`, heads, waiting. Tested against the Rust on the same events | L | 18 |

**Stage 4: later, each needing its own note**

| # | Ticket | Size | Needs |
|---|---|---|---|
| 20 | Prove that arrival order doesn't matter | L | 19 |
| 21 | Linear ghost tokens; in-place operations on `lin<list<T>>` | L | 3, 14 |
| 22 | Check one small program's wasm against WasmCert or SpecTec's Rocq output, with counting off | L | 11 |

**Where I'd stop and look:** after 9, contracts already pay for themselves with no solver.
After 11 we'll know if the messages are good enough for anyone to use. If they aren't, 13
onwards won't help. After 18 there is a real result to show.

Inference (t-4e85fc) and type-aware macros (t-13cf72) aren't needed for any of this. The
prover runs after types are settled.

---

## 8. Decisions for you

1. **Is an unproved contract an error?** I recommend no: the check stays, and `granite
   verify` reports it. A project can opt in to strict in CI.
2. **Are run-time checks on by default?** I recommend `requires` on and `ensures` off,
   given the costs in §6. An actor's invariant should be on, since it runs once per call.
3. **Does overflow count as an error?** I recommend no, wrapping is modelled as it is. The
   other choice is Verus's: every overflow is an error unless you say otherwise. It catches
   more, and it needs annotations in hashing and similar code.
4. **Which rule should ticket 18 prove?** The English one on a list first, as planned here,
   or straight to the graph rule the node really uses? I recommend the list first. It
   exercises the whole tool chain on something small.
5. **The two questions about tickets** in §5.5.

## How this was checked

- **The survey** is from the projects' own docs, papers and repos, linked above, read on
  2026-12-25. What Viper and F\* specs look like is partly from general knowledge of the
  tools: some of their pages wouldn't load.
- **The solver files** ran under Z3 4.16.0 from nixpkgs. Their results are the ones quoted.
- **`rule.wisp`** compiles and answers 110, as its comment explains. That and the
  out-of-range reads used a debug build of `granite` from a sibling worktree based on
  d727063, with unrelated macro changes. I didn't build the compiler here or run its test
  suite.
- **Compiler and Theater behaviour** (contract placement, `global.set`, the lock, pausing)
  is from reading the source. I didn't reproduce the pause and resume case.
