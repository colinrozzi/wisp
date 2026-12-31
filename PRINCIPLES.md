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

## Wisp uses Granite as any other project would

Granite and Wisp are separate projects: "it might be nice to share / use granite separate from
wisp. I could see us wanting to turn granite into a real full featured language and implement
some more performance oriented actors in it, given the low level controls it exposes". Each gets
a repo of its own.

**So:** nothing in Granite is there for Wisp alone, and Wisp uses only what is at the root of the
`granite` crate, never `granite::compiler`. `wisp/compiler/tests/boundary.rs` holds it to that.

*That they are separate, each with its repo: Colin, 2026-12-31 (ticket t-789c9d). The rule that
follows: decided in building it.*

These parts were decided in building it (ticket t-789c9d,
[docs/proposals/GRANITE-BOUNDARY.md](docs/proposals/GRANITE-BOUNDARY.md)):

- **Wisp's compiler is a crate of its own,** `wisp/compiler`, that gives Granite source text. So
  Granite's API is `compile` and its evaluator, and the AST can change freely.
- **The syntax they share is a table in Granite's crate,** `granite::shared_syntax`, that both
  sides test their reader against. A copy on each side would drift.

## The REPL is how you develop

Developing at the REPL, against a live actor, is one of the most powerful things here, and
should be used more. Write in the REPL, then ship compiled.

**So:** a feature should work at the REPL, not only in compiled code.

*Colin, 2026-12-25.*

## Sessions are open until there's a need to lock them down

Any actor in the daemon may call a session, and the actors it spawns, unless its manifest or
the daemon's config says who may. Closed by default, a plain `theater-repl new` session
couldn't host an app of two actors that call each other.

**So:** be permissive by default, with a way to narrow it: `[rpc] callers` for a whole daemon,
`callers` in a manifest for one actor. An actor that holds something worth guarding, such as
a key it signs with, says who may call it.

*Colin, 2026-12-27 (ticket t-175359).*

## The REPL is a workspace, not a host

"the repl is a workspace, not a host, anything that has to stay up has to be outside of the
workspace, keeper for now but maybe just a more long-standing runtime in the future". Of the
daemon an agent uses: "I think it should be owned by its claude process, and its lifetime
would be the claude processes lifetime".

**So:** every daemon has an owner and ends with it: the terminal that runs `theater-repl
serve`, or the MCP server that started it as its child. Nothing detaches one. A new daemon
starts with empty sessions: there is no start file, and nothing that rebuilds a session, for
now.

*Colin, 2026-12-28 (ticket t-8b5473).*

How it is done comes from the ticket, and the reasons from building it (ticket t-8b5473):

- **A pipe carries the owner's life.** The daemon ends when its stdin does, which the system
  sees to however the owner ends, on Linux and macOS alike. A signal needs an owner that
  lives to send it, and `prctl` is only Linux's.
- **Each MCP server has its own daemon,** also where one already runs in the folder. Sharing
  the first one's would end the second's sessions with the first. The first gets the
  project's port, and the next a free one.
- **A command without a daemon says so** and starts none: it ends at once, so it can't be an
  owner.
- **Going down is bounded,** at 3 seconds (decided in building). A session in a long evaluation doesn't keep a
  daemon whose owner is gone.

## The folder says which REPL

An agent's shell forgets everything between calls, so a port, a session id and a config
held in variables are set again on every call, and a typo talks to the wrong daemon. The
project folder carries them, the way it does for git and cargo.

**So:** in a folder whose daemon runs, a command needs no variables, flags or setup:
`theater-repl eval -` is enough.

*Colin, 2026-12-27 (ticket t-50cd6a).*

And any folder will do: "`.theater-repl.toml` should totally be optional". The file is
settings. With none, the current folder is the working directory: it has its own daemon and
default session, and sessions read and write it.

*Colin, 2026-12-29 (ticket t-967ce8).*

These parts were decided in building that (ticket t-967ce8):

- **One rule for the MCP server and the command.** `theater-repl serve` and `eval` in a folder
  mean the daemon that `theater-repl-mcp` would run there, so an agent and a person in one
  folder share its sessions. So 7777 is no longer the port of a command outside a project:
  `-p 7777` is.
- **Without a file, settings come from the user's config,** `~/.config/theater-repl/config.toml`:
  `[http] allowed_hosts`, `[keys] dir` and the rest that hold for all of a user's work. It
  was there already, so there is no new file to learn. Its `[filesystem]`, `[[service]]` and
  `[inspect]` describe one daemon, not each folder's: every agent would start the services
  again. A folder's daemon leaves them out and says so in its log.
- **Keys work with nothing configured,** in `~/.local/share/theater-repl/keys`: a session may
  already use every key its daemon holds, so asking for a directory first guarded nothing.
- **A project file still replaces the user's config,** and isn't added to it, so what a
  project's daemon may do can be read in one place.
- **A file is what makes folders below belong to a project.** Without one, a folder below is
  its own, as nothing says otherwise.

These parts were decided in building it (ticket t-50cd6a):

- **A command checks whose daemon it reached,** and does nothing if it is another
  project's: two folders can be given one port.
- **An unset port comes from the folder's path,** so that each checkout or worktree of a repo
  gets a daemon of its own.
- **`-p` and `$THEATER_REPL_PORT` skip the folder and its file altogether,** as `GIT_DIR` does for
  git, so scripts that name a daemon work the same in any folder.
- **Only the project's own session is made on demand.** Another name nobody made is an
  error, so a typo isn't a new, empty session.
- **A project's daemon ends with its project.** Once the folder is gone, or the
  `.theater-repl.toml` the daemon was started with, the daemon stops itself, whether or not
  its owner is still there. A daemon named by its port belongs to no folder, and stays.
  (Decided in building, ticket t-bf961c.)

## An agent uses the REPL through MCP, on top of the daemon

`theater-repl-mcp` is a separate program that speaks the daemon's protocol, as the CLI does,
and is no part of the daemon. It is set up once, so an agent has no shell, quoting
or ports to get wrong.

**So:** what an agent needs to know is given as data: a value with its type, an error with its
place, a function's argument types and the module that provides it.

*Colin, 2026-12-27 (ticket t-9f6d6928f362).*

These parts were decided in building it (ticket t-9f6d6928f362):

- **The interpreter says it, and the programs on top pass it on.** Types, places and
  signatures come from the session, so `(help "NAME")` answers the same at the REPL, and no
  client has to parse printed values.
- **The project's rules stay in `theater-repl`.** The server asks `theater-repl project` before
  each call which project and session it means, so there is one reader of the project file.

## The REPL and a file mean the same thing

Source means the same typed at the REPL, loaded from a file or written in a module. So
every form is expanded just before it is evaluated, wherever it is, and a macro applies
only in the module that declares or requires it: the session's own macros stop at a
module's edge, because a module that leaned on them would fail when loaded from a file.

**So:** a form that works on one line of the REPL works in a file, and the other way round.

*Decided 2026-12-25 (ticket t-03a523,
[docs/proposals/WISP-MACRO-EXPORTS.md](docs/proposals/WISP-MACRO-EXPORTS.md)).*

## Wisp has one reader

Compiled Wisp and a session read code the same way, so that what works in one doesn't fail, or
mean something else, in the other. Granite's tokenizer used to read compiled Wisp, and the two
had drifted: a quote, an unknown escape, an unclosed string.

*Colin, 2026-12-28 (ticket t-d6e518): fix it at the root, with one definition of what Wisp's
syntax is, that both use or are checked against, so they can't drift again.*

These parts were decided in building it (ticket t-d6e518):

- **They share the reader itself,** `wisp/interpreter/reader.wisp`, rather than a table of tests
  that two readers must pass. A table finds only the drift somebody thought of: comparing the
  two found more than the tickets had (malformed numbers, `'` before a `)`, `a"b"`, `"\xff"`).
  The compiler builds the reader to wasm, once per process, and runs it. That takes about a
  second in a debug build.
- **Granite keeps its own tokenizer,** for Granite source. What the two languages have in
  common (`<>`, strings and their escapes, raw strings) is held together by one table of tests
  (`src/shared_syntax.rs`).

**So:** a change to Wisp's syntax is a change to `reader.wisp`, and no other part of the compiler
or the tools should read Wisp in its own way.

## An untyped list takes the type it is given to

`(list "a")` says what is in the list and not its type. Where a type is declared, it becomes that
type: in a record's field, a typed function's parameter, and a parameter of another actor's
function, which `call` learns from `describe`.

**Why:** the refusal it replaces said only "failed to convert parameter", and `(list-new string)`
is hard to guess from that.

These parts were decided in building it (ticket t-16ed9b), for `call`:

- **Only the list is given a type, not its items.** An `s32` where the callee wants an `s64` is
  refused, as in a record's field; a `list<u8>` takes integers in range, as `list-push` does.
- **What doesn't fit isn't sent.** The answer is an `(err ...)`, as the callee's own refusal is,
  that names the parameter and its type.
- **What `describe` doesn't say is the callee's to judge:** the argument goes as it is.
- **`marshal` still encodes a value by its own type alone.** The type is given before it.

## A `defmacro` isn't exported

A module can provide a `define-syntax` macro but not a `defmacro`. A `defmacro`'s names are
looked up where it is used, so an exported one would break under a prefix or capture the
importer's names. Allowing it later is easy, and withdrawing it is not.

**So:** `provide` of a `defmacro` is an error that says to write it with `syntax-rules`.

*Decided 2026-12-25 (ticket t-03a523,
[docs/proposals/WISP-MACRO-EXPORTS.md](docs/proposals/WISP-MACRO-EXPORTS.md)).*

## Compiled Wisp is the main line

What ships is compiled Wisp: Wisp compiled through Granite to wasm. The interpreter is
for developing and for the REPL.

**So:** a Wisp feature isn't finished until the compiled path has it, or the gap is
written down.

*Decided 2026-12-25 (ticket t-d3a40d).*

## A module provides the same thing interpreted and compiled

The REPL interprets and what ships is compiled, so a difference in what a requirer sees shows
up only once the bundle runs. The ticket viewer, wisp #241, met two such differences.

**So:** providing a record provides its accessors in both. When a compiled module provides
something its package can't export, such as a value or a function with no contract,
`bundle --compile` refuses it; it is never left out silently.

*Ticket t-060483, which suggested it, and its PR.*

These parts were decided in building it (ticket t-75562378f186):

- **A name nothing defines is refused as it compiles,** with the session's error, even in a
  branch that would never run. A session has to wait, because the name may be defined later;
  a compiled module is complete, so a typo needn't wait for a user to reach it.
- **A name the session has and compiled Wisp doesn't isn't called unbound:** it "isn't in the
  compiled subset".
- **The interpreter's own code says which names are builtins** (`unknown-name` in
  `wisp/interpreter/read-module.wisp`), so the compiler has no list to fall behind.

## A bare tuple is always the arguments

A call between packages sends its arguments as a tuple. An only argument may come without that
tuple around it, except when it is itself a tuple: that one is always sent inside the argument
tuple, and an export refuses it bare.

**Why:** a function of one `tuple<string s32>` read the argument tuple as its pair. So it refused
the call its signature describes, `(call core "m.pair" (list "a" 1))`, and took one with two
arguments, `(call core "m.pair" "a" 1)`. Taking both forms where the shapes differ would have
kept the second call, and `tuple<s32>` would still have been a guess.

**So:** what a caller sends follows from the signature alone. The rule is one function,
`bare_param` (`src/compiler/cgrf_validate.rs`), that exports and imports both use.

*The wrapper made unambiguous, and the second call refused: the brief of ticket t-64f9d6. That
imports send the wrapper too, and the reasoning: decided in building it.*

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

## A pattern means the same in both languages

Granite's `match` takes a pattern inside a pattern because Wisp's does, and reads it the same
way: the first arm that matches is taken, a name takes anything, `_` does too and binds
nothing, and a record is a one-case variant named after it.

**Why:** Wisp is compiled through Granite and shaped to echo it, so a pattern that moves
between them shouldn't change its meaning.

**So:** they differ only in when a mistake is found. What Wisp reports as it runs (an unknown
case, a wrong number of parts, a value with no arm), Granite refuses as it compiles.

*That they mean the same: ticket t-b58e16. The reason, and records at the top of a pattern:
decided in building it.*

## Text in another language is written as it is

`#"..."#` is a raw string: everything up to the first `"#`, exactly, with no escapes. Text that
contains `"#` takes more `#`, as many at both ends: `##"..."##`.

**Why:** "we are always fighting it" (Colin, 2026-12-28, ticket t-898007): a session that embeds
a TOML manifest, an HTML page or JSON had to escape every quote. The other forms weighed were
already taken: TOML uses triple quotes, and a backtick is quasiquote.

These parts were decided in building it (ticket t-898007):

- **The number of `#` is the writer's choice,** so no text is impossible to hold, and none
  needs an escape.
- **Only reading changes.** It is an ordinary string from there on, and prints as one.
- **Granite has them too,** so that text moves between the two languages as it is. One table
  of tests holds both readers to it.
- **No interpolation.** It would need an escape of its own, and then the text isn't exact.

**So:** embed another language in a raw string, not by escaping it.

*The form: proposed by the coordinator and agreed by Colin, 2026-12-28 (ticket t-898007).*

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

## A contract is checked by code, not by a back-end

A contract becomes ordinary typed code before either back-end sees the program. Written
once, it can't come to mean one thing in `granite eval` and another in compiled code.

**So:** a new kind of check goes in `contract_checks.rs`. Checking must not change what a
program can do: a loop stays a loop, so an `ensures` is checked where a recursion is entered
and not at every step.

*Decided in building, ticket t-56159e
([docs/proposals/VERIFICATION.md](docs/proposals/VERIFICATION.md) §2.5).*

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

**So:** `cargo update theater` in `wisp/actor/theater-repl` moves it, and what breaks is
fixed in the same PR.

*Decided 2026-12-25 (ticket t-67784594fb8c).*

## A failed evaluation keeps nothing it opened

An evaluation or handler call that fails releases every handle it opened and still holds:
timers, listeners, connections, udp sockets, processes, channels, monitors, links and the
spawn subscription.

**Why:** a handler that fails on every tick left one more connection open each time, until a
server ran out of descriptors (0341), and the same goes for every other kind. The caller of a
failed evaluation often has no id to close it by. That any error counts, and not only the step
limit, is from PR #204; that it covers every kind is what ticket t-79b90a asks.

These parts were decided in building it (ticket t-79b90a):

- **What was held before stays,** also when the failed evaluation asked for it again.
- **An actor or a container it started stays.** It has a life of its own, as in Theater, where
  a child outlives its parent, and killing one could lose work.
- **Code that must run after a failure sets its timer in an earlier event.** `std/http` starts
  its timer when a connection opens, not in the event that runs the handler.

**So:** a verb that opens something is recorded in `track-verb` with the verb that releases it,
and compiled modules don't get such a verb until their calls are recorded too.

## The step limit is for loops that never end

An evaluation or handler call has 20,000,000 steps by default, which is also the most that
`(step-limit N)` gives. Steps count work: a builtin that copies charges for what it copies.

**Why:** the limit is there so that a runaway loop ends as an error, which the actor
survives, and soon enough that `theater-repl stop` can still reach it (15 s). A lower
default only stopped honest work: at 1,000,000, a page listing 1,000 tickets. And a limit
that didn't count copying didn't bound time: on a busy machine, a loop pushing onto a list ran
for two minutes within the old one.

**So:** code doesn't raise the limit to do its job; a session that wants a tighter one
lowers it. A builtin that copies its input charges for it (`charge-items`, `charge-bytes`),
and one that walks a value charges for each list it visits (`charge-walk`).
Work that needs more than the limit takes seconds of an actor's time: split it over events,
or compile it.

*Decided 2026-12-27 (ticket t-00265a).*

## Too much memory is an error, not a trap

An evaluation or handler call may add 256 MiB to what its session holds, and a session may
hold 1 GiB. Past either it ends as an ordinary error that names the limit, as it does past
the step limit, and the session and its definitions are still there.

**Why:** running out of wasm memory is a trap, and a trapped actor never runs again: one
doubled string lost a session and everything defined in it. That the evaluator counts the
memory it uses, and stops first, is Colin's choice (2026-12-25, ticket t-16fae9). The numbers,
and how it counts, were decided in building:

- **256 MiB** is what the docs already said a session could have. Nothing enforced it.
- **It counts what is in use**, not what was ever allocated, so a long loop that lets go of
  what it makes isn't stopped.
- **1 GiB for the session**, because definitions add up over many evaluations. Wasm has 4 GiB;
  the rest is room for what one builtin makes between two checks. A full session still gets
  16 MiB an evaluation, so it can let go of something.

**So:** a builtin whose result can be much bigger than its input asks first (`heap-short?` in
`wisp/interpreter/limits.wisp`). An evaluation past a limit keeps nothing it cut short.
Compiled Wisp has the same limit, for each package's own memory. No verb sets it: add one
when honest work needs more.

*Decided in building, ticket t-fae8e2986839.*

## Tools for developing are programs on the system

Reload on save is a small Wisp program that runs in a session of its own
(`wisp/examples/reload-on-save.wisp`), not a builtin or a `theater-repl` command: "an early
example of tools built from the system". It asks the session it watches through the same
`evaluate` that `theater-repl eval` uses, and its news is its own firings.

**So:** when such a tool needs something that Wisp can't say, add the small general verb, not
the tool. This one needed `(modules)`, what a session has loaded, and `(event-skip)`, for a
timer that found nothing.

*Not a builtin: Colin, 2026-12-27 (ticket t-bf6554). The session of its own, so that it
leaves the watched one's `on-tick` alone, and the two verbs: decided in building, ticket
t-bf6554.*

## CI compiles only this repo's code

Its dependencies come compiled, as a Nix derivation: `ciDeps` in flake.nix runs CI's own cargo commands over
empty crates. `tools/ci-cargo.sh` puts the result in `target/`, and cargo compiles the rest.

**Why:** a derivation is kept by what it's made of, so any branch finds it, in cache.colinrozzi.com.
Compiling the dependencies was most of the time a run took before its tests.

**So:** `tools/ci-cargo.sh` fails if cargo compiles a dependency again, as that would only show as a slow
run: when CI's commands change, the ones in flake.nix change with them. After a change to a Cargo.toml, a
Cargo.lock or flake.lock, build the shells on the nixos box, or every job compiles the dependencies itself:
`nix build --no-link .#devShells.x86_64-linux.{ci,ci-wisp,ci-daemon}`. A cache that's down makes a run slow, and doesn't fail it.

*That Nix should help with the cargo dependencies: Colin, 2026-12-31. How: decided in building, ticket
t-af228f702f0e, after pack-registry's (t-980a69b23f45).*

## Working here

PRs merge fast, and problems are fixed forward: CI runs the full tests on main, not on
every PR. See [CONTRIBUTING.md](CONTRIBUTING.md).

*Colin, 2026-12-25.*
