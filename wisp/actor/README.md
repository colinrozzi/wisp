# Wisp REPL — a live developer hook into Theater

A pure-Wisp Theater actor that is a **live, accumulating REPL**: you send it Wisp
source, it evaluates in a persistent session (bindings, closures, types, macros,
and heap survive across evaluations), and it can **drive and observe the Theater
actor system** through a broad set of host interfaces. It's the interactive way to
prototype and develop Theater actors — poke at the system live, then crystallize
the working code into an actor.

`actor-main.wisp` is the whole actor (`actor.wisp`, the entry the build compiles,
includes it with no embedded sources; a bundled package includes it with its
own): it `(include …)`s the shared evaluator
(`interpreter/evaluator.wisp`, which includes the codec `marshal.wisp` and the host
bridge `rpc.wisp`) and declares the Theater ABI in Wisp. The stock compiler emits
`actor.wasm`, which is generated and not in git: building `theater-repl` or running
`build.sh` writes it.

## Install and run (zero to a live REPL)

You do **not** need to know Theater first. Install the self-contained binary (Linux x86_64,
or macOS on Apple silicon or Intel) — it carries its own actor + Theater runtime:

```sh
curl -fsSL https://raw.githubusercontent.com/colinrozzi/wisp/main/install.sh | sh
```

Then run a daemon in a terminal, in the folder you work in:

```sh
cd my-project                        # any folder: sessions read and write it
theater-repl serve                   # runs here until Ctrl-C, or the terminal closes
```

and evaluate in it from another:

```sh
cd my-project
theater-repl eval - <<'LISP'
(define double (lambda (x) (* x 2)))
(double 21)
LISP
# => 42
theater-repl eval '(double 4)'       # => 8  (the same live session)
theater-repl eval '(help)'           # catalog of Theater host verbs
theater-repl down                    # stop the folder's daemon, and its sessions
```

There is nothing to remember between commands: no port, no session id, no variables. (An
agent needs no `serve` either: [its MCP server](#for-an-agent-the-mcp-server) runs the
daemon.) The form goes on **stdin**, which the shell leaves untouched, or in one
quoted argument.

### Projects

The folder a command runs in says which daemon and session it means, and what sessions read
and write. Nothing has to be set up: **any folder is a project.** A `.theater-repl.toml` in it
is settings, and also makes the folders below part of the same project: a command looks for
one in the current folder, then in each one above it, as git and cargo do, and the nearest
one's folder is the project. With none, it is the current folder. The file says:

```toml
# every line is optional
port = 7801                  # the project's daemon; left out, one is worked out from the
                             #   folder's path, so two checkouts of a repo don't share it
session = "main"             # the session a command uses when it names none

[filesystem]
root = "."                   # what sessions read and write; the project folder by default
```

- **A daemon belongs to whoever started it, and ends with it:** the terminal that runs
  `theater-repl serve`, or [an agent's MCP server](#for-an-agent-the-mcp-server). Its
  sessions end too, and the next daemon starts with none. The REPL is a workspace, not a
  host: what has to stay up runs outside it (under
  [keeper](https://github.com/colinrozzi/keeper), for now). `theater-repl down` stops a
  daemon sooner.
- **No other command starts one.** Where none is running, it says so and how to start one.
- **It also stops when its project is gone:** the folder was deleted or moved, or the file it
  was started with was taken out of it. The daemon looks every few seconds, stops as `down`
  would, ending its sessions, and says why in its log. So a deleted worktree leaves no daemon
  behind.
- **The project's session** is made when a command needs it and it isn't there, which the
  command says on stderr: whatever an earlier one had defined is gone. `eval`, `read`,
  `follow`, `wait`, `cursors` and `chain-tail` use it when no session is named.
- **Other sessions by name:** `theater-repl new scratch`, then
  `theater-repl eval scratch '(+ 1 2)'`. `new NAME` is safe to repeat: if the
  session is there, it only prints its id. A name nobody made is an error, so a typo
  doesn't start a session. With one argument, `eval` takes `-`, or text that starts with
  `(`, a quote or `#` or has a space in it, as the form, and anything else as a session's
  name.
- **The file is the daemon's config too,** with every section
  [the config file](#services-a-boot-list-restarted-when-they-die) has (`[http]`, `[rpc]`,
  `[keys]`, `[[service]]`, …), used instead of `~/.config/theater-repl/config.toml`.
  Relative paths in it start at the project folder (a service's `start`, at the filesystem
  root). It is read when the daemon starts, so after a change, `theater-repl down`
  (before changing `port`: the old daemon stays on the old one).
- **With no file, the user's config applies,** `~/.config/theater-repl/config.toml`, if there
  is one: the place for `[keys]`, `[http]`, `[rpc]`, `[tcp]` and `[podman]` settings that hold
  wherever you work. Relative paths in it start at its own folder. Its `[filesystem]`,
  `[[service]]` and `[inspect]` are only for a daemon
  [named by its port](#a-daemon-named-by-its-port); a folder's daemon leaves them out, and
  says so in its log. With no `[keys]` there, keys are kept in
  `~/.local/share/theater-repl/keys` (`$XDG_DATA_HOME`), where a session run in your home
  folder itself can read them as files. With no `[http]`,
  [the built-in hosts](#services-a-boot-list-restarted-when-they-die) apply. A project file
  replaces all of this, even an empty one: with it, the key verbs need a `[keys]` section.
- **Never another project's daemon.** The daemon knows its folder, and a command checks it
  first. If something else is on the project's port, the command says what, and does
  nothing.
- **`-p PORT` or `$THEATER_REPL_PORT` names a daemon outright,** and then the folder and
  its file aren't used at all: see [below](#a-daemon-named-by-its-port).

### For an agent: the MCP server

`theater-repl-mcp` gives an agent the REPL as tools, with no shell, quoting or ports. It is a
separate program on top of the daemon, as the CLI is, and works in the folder it is started
in, by the rules above: it starts the folder's daemon as its own child, and evaluates in its
default session. No `.theater-repl.toml` is needed. Install it beside `theater-repl`:

```sh
curl -fsSL https://raw.githubusercontent.com/colinrozzi/wisp/main/install.sh | sh -s -- --mcp
```

(run it again to upgrade: `theater-repl upgrade` replaces only `theater-repl`)

and add it to Claude Code:

```sh
claude mcp add --scope user theater-repl -- theater-repl-mcp      # for you, in every folder
claude mcp add theater-repl -- theater-repl-mcp                   # for you, in this project
claude mcp add --scope project theater-repl -- theater-repl-mcp   # in .mcp.json, for everyone
```

Any other MCP client runs the command `theater-repl-mcp`, with no arguments, in the
folder the agent works in.

| Tool | Arguments | Answer |
| --- | --- | --- |
| `eval` | `code`, `session?` | `value` (a string as its text, anything else as printed) and `type`, or an `error` |
| `help` | `name?`, `module?`, `session?` | one name: its `signature`, `arguments` with their types, what it `returns` and the `module` that provides it. No name: every host verb and builtin, or one module's |
| `sessions` | | the daemon's sessions, its `port` and its `log`, the project's folder and its `default` session |
| `inspect` | `session?` | the text of `theater-repl inspect`, also while the session is busy |
| `reload` | `module`, `session?` | `(reload module)`: the names it no longer provides |

An `error` has a `message` and, as far as they are known, `line` and `column` (in `file` if
it has one, else in `code`; for an error in running the code, they are where the top-level
form that failed starts), and the `function` and `module` it happened in:

```json
{ "error": { "message": "unbound symbol: totl", "line": 3, "column": 1, "module": "main" },
  "session": "main" }
```

- **The daemon lives as long as the MCP server,** which is as long as the client: Claude Code
  ends it with the session. It starts at the first call that needs it. However the server
  ends (its input closes, it is killed, the client crashes), the daemon goes down within a
  few seconds, busy or not, and with it the sessions and the processes they started. Keep in
  files what the next one should have. After a `theater-repl down`, the next call starts a
  new daemon.
- **Two clients in one folder each have a daemon** and sessions of their own. The first gets
  the project's port, so `theater-repl eval` in the folder reaches its sessions. The next
  finds that port taken, by the first or by a `theater-repl serve`, and takes a free one: its
  `sessions` tool gives the port, for `theater-repl -p PORT eval main '(+ 1 2)'`. Each logs
  to a file named after its port, `~/.local/state/theater-repl/PORT.log` (`$XDG_STATE_HOME`),
  and nothing else is kept outside the project but [keys](#projects). What they do share is the folder: they read
  and write the same files, and each starts the `[[service]]`s the project file lists. Only
  the first gets the `[inspect]` port.
- **`new_session: true`** in an answer means the project's session was made for that call, so
  nothing from before is defined. Another session has to exist already
  (`theater-repl new NAME`).
- **Calls to one session take turns,** in the order they came; the rest don't wait for them.
- **`$THEATER_REPL_PORT` names a daemon outright,** and then the server starts none, uses
  neither the folder nor its file, and each call names its session.

### A daemon named by its port

With `-p PORT` (or `$THEATER_REPL_PORT`), a command means the daemon on that port, from any
folder: for one that isn't a folder's, such as one that runs
[services](#services-a-boot-list-restarted-when-they-die). Its config is the user's as it
stands, and with no `[filesystem] root` there, sessions get an empty temporary folder.

`theater-repl serve` runs a **daemon**: a long-running Theater runtime that holds
**sessions**. Each session is a persistent live image — bindings, closures, types,
macros, and any actors you spawn survive between commands, because the daemon keeps
the session alive, for as long as it runs itself. You create sessions and talk to them by id:

```sh
export THEATER_REPL_PORT=7777        # or -p 7777 on every command
theater-repl serve                   # daemon on 127.0.0.1:7777 (holds sessions)
```

It runs in the foreground, and ends with its terminal. From another one:

```sh
export THEATER_REPL_PORT=7777
id=$(theater-repl new)               # create a session, capture its id
theater-repl eval $id '(define double (lambda (x) (i32.mul x (i32.const 2))))'
theater-repl eval $id '(double (i32.const 21))'        # => 42  (same live image)
theater-repl list                    # every session in the runtime
theater-repl eval $id '(help)'       # catalog of Theater host verbs
```

Each command is one clean line — no socket syntax, no JSON escaping. A form with
awkward characters (or many lines) goes on **stdin**, which the shell leaves
untouched:

```sh
theater-repl eval $id - <<'LISP'
(define greet (lambda (who) (string-append "hi " who)))
(greet "theater")
LISP
```

### The command surface

Unless a port is given, `<s>` may be left out of `eval`, `read`, `follow`, `wait`, `cursors` and
`chain-tail`.

| Command | Does |
| --- | --- |
| `serve` | run the daemon (default when no subcommand is given) |
| `new [name] [--manifest M]` | spawn an interpreter actor named `name`, print its id (a session that already has the name is left as it is; with a port given, that is an error); with `--manifest`, it runs the actor `M` names |
| `set-default <M>` / `set-default --reset` | change the actor later `new` sessions start from (checked first; running sessions keep theirs) |
| `list` | list every interpreter actor in the runtime, however it was spawned |
| `eval [-l] <s> [form]` | evaluate a form (omit `form` or pass `-` to read stdin); exits non-zero on an `error:` result. A string result prints raw (its text); `--literal`/`-l` prints it as a Wisp literal |
| `read [--full] <s>` | print the session's trigger firings (on-tick, on-message, …) since the `read` cursor, one `handler: result` per firing, then move the cursor; `--full` prints `(next lost (seq handler result) …)` (`(seq handler event result)` when unhandled) |
| `follow [--full] [--from-now] <s>` | stream firings until Ctrl-C (same format as `read`), resuming from the `follow` cursor |
| `wait [--timeout S] <s>` | block until there is a firing after the `wait` cursor, print all there are, move the cursor, exit (exit 2 on timeout). The wake-on-message monitor |
| `cursors <s>` | the session's event cursors: name, acknowledged seq, how far behind |
| `status [s]` | show a session (with one) or the daemon and its services (without) |
| `inspect [s]` | what a session runs and how it is doing (below); without one, a line per actor |
| `chain-tail [-n N] [--kind K] <s>` | the session's newest host calls with arguments and results in short; `K` is `fs`, `tcp`, `http`, `timer`, `msg` or `process` (below) |
| `stop <s>` | stop the session's actor and reclaim its heap; a service stopped this way is not restarted |
| `services` | each boot-list service: state, restarts, session id, last death |
| `start <name>` | start a boot-list service that is stopped, exited or given up, with a fresh restart limit |
| `repl` | interactive stdin/stdout prompt against a private session (for a human) |
| `check <path>...` | check Wisp files, or every `*.wisp` under a directory, without running them (below); needs no daemon |
| `version` | print the installed version (also `--version`) |
| `project` | print, as JSON, the folder, port and default session a command here uses (for programs that speak the daemon's protocol) |
| `upgrade` | download the latest release and replace this binary in place |

**When a session ends by itself.** An `error:` answer is only an answer, and the session
carries on. That includes an evaluation that would take too long (`evaluation step limit`) or
too much memory: over 256 MiB more than the session holds, or 1 GiB with it (`evaluation
memory limit (256 MiB)`, `session memory limit (1 GiB)`). A trap in the interpreter (say, freeing
lists nested a million deep) ends the session for good, with everything defined in it: Theater never runs
a trapped actor again. The command that hit it prints `error: session ended: …`, and later
ones `no such session`. `new` starts a fresh one, under the same name if you like. `repl`
prints why and exits 1.

**Output for reading vs. parsing.** By default `eval` prints a top-level string
result raw — real newlines, no quotes or escapes, ending in one newline — so a
string like `(tickets)`'s table reads as a table; other values print as Wisp. `read`
and `follow` print one `handler: result` line per firing, the event dropped and a
string result raw. These defaults are for reading: a raw string can span lines or
look like any other value. Scripts should parse `eval --literal` and `read --full`
/ `follow --full`, which print exactly what the session's printer writes.

**`check`** reads each file with the reader sessions use and prints one line per finding,
`PATH: error: …` or `PATH: warning: …`, and nothing for a file with none:

```text
$ theater-repl check lib
lib/a.wisp: error: line 12, column 1: unclosed parenthesis: the one that opens here is never closed
lib/b.wisp: warning: line 5, column 19: sum calls itself outside tail position; this fails past 4096 nested levels
```

An **error** is a file no session can load, and makes `check` exit 1. Run it after a
merge: git can join two branches that each added a `)` to one line into a file that is
one short, with no conflict. A **warning** is a recursive call that nests one or more
evaluator levels each time round, so it works on a short list and fails with `evaluation
nesting limit` on one of a few thousand items (inside a quasiquote, past 128 levels).
Make it a tail call with an accumulator (like `map-from` in `wisp/std/list.wisp`), or
leave it if its input stays small: warnings don't change the exit status. Every call of a
typed `fn` nests, tail or not, because its result is checked after it returns; write a
long loop with `define`. `check` looks at `define`s and `fn`s that call themselves, and
at two in one file that call each other. It can't see a call through another name or into
another file, and it passes over uses of macros the file defines. It is for Wisp, not for
Granite sources, which are also named `.wisp`.

A **session** is any interpreter actor in the runtime: an actor that exports
`theater:simple/wisp.evaluate`, whether `new` made it or another actor spawned it
with `(spawn-actor …)`. The daemon asks the runtime each time and keeps no session
table, so `<s>` can be a full actor id, an id prefix (what `list` and `new` print),
or the actor's name (the name `new` gave it, or for `spawn-actor` the manifest's
`name`). A name or prefix that matches several sessions is an error that lists them,
and `new` refuses a name another session already has (unless a port is given, it prints that
session's id). `spawn-actor` cannot be
told a name: the runtime names the actor after its manifest, so every spawn of the
stock `manifest.toml` is called `wisp-interpreter`. To reach a spawned interpreter
by name, give its manifest its own `name`; otherwise use its id. `list` shows AGE
and SOURCE only for the sessions this daemon made; the runtime does not record them.

**Reading never removes firings.** `read`, `follow` and `wait` each read after
their own cursor in the session (`read`, `follow`, `wait`; `--cursor NAME` picks
another, `--after N` reads after seq N with no cursor, `--peek` doesn't move
the cursor), so a monitor, a person and a leftover `follow` never take firings
from one another. The client moves a cursor only after it has printed, so a
reader that dies or whose output is closed (`| head`) sees the same firings
again next time: duplicates are possible, loss is not. `wait` and `follow` cost
no evaluation while idle: the session tells the daemon each new seq through the
`wisp-events` interface (`events.pact`). The firings are buffered by the actor
itself, so this works for any session, including ones the daemon did not spawn.
A session whose actor predates cursors falls back to the old draining read. See
`docs/proposals/SESSION-INBOX.md`.

**`inspect`** answers from the daemon, so a session that is busy or stuck in a
long evaluation still reports, and `busy` names the guest call and how long it
has run. The daemon keeps each actor's counts from a global chain subscription
(`theater-repl/src/health.rs`): guest calls, messages in and out (the last 60 s,
and totals), failed calls (an evaluation or trigger handler that answered
`error: …`, or a trap) with the last error's first line, open timers,
listeners and connections, and the sha256 of every `.wisp` file the session
read, taken from the bytes read (so it shows drift against the file on disk).
A boot-list service also shows its start file and the sha256 of the text that
was evaluated. Only `heap` and `steps` come from the session (its
`(memory-stats)`): it gets one second, and shows `busy` if it does not answer.
Counts, names and hashes only; no message payloads or file contents. The counts
start when the daemon does. A connection the session never activates is never
reported closed, so it stays counted.

Without an id, `inspect` lists every actor in the runtime, not only sessions.
Each session's line has a `PARENT` column: the short id of the actor that
spawned it (`-` for one the daemon spawned, `gone` once the parent has
stopped), from the runtime's spawn notifications (`theater-repl/src/lineage.rs`;
the runtime keeps no lineage itself). Actors that aren't wisp follow after a
blank line, under `N other actor(s), not wisp`, with the same counts but no
timers, sockets, files, heap or steps. `inspect ID` and `chain-tail ID` take
any actor's id; for one that isn't wisp, `inspect` says `kind: not wisp` and
asks it nothing.

`MEM` and `TIME` (and `inspect ID`'s `usage:` line) come from Theater's
`GetActorUsage`, read from the runtime without asking the actor: its wasm
linear memory as of its latest call, and the wall time of every call the
runtime made into it (init, messages, handler callbacks), host calls it
awaited included. Wall time, not CPU: a session waiting on a slow `process-run`
counts that wait.

```text
$ theater-repl inspect live
session 96e5c6f5
  name:     live
  ...
  busy:     1s in theater:simple/wisp.evaluate
  calls:    4120
  messages: in 2/min (310 total), out 0/min (0 total)
  errors:   3, last 5m02s ago: error: car/cdr expects a nonempty list
  timers:   2 (snap, tick)
  sockets:  1 listening, 4 connected
  heap:     busy (no answer in 1s)
  steps:    busy
  files:    1
    experiment/field/peer.wisp  sha256 90d8…  4123 bytes  read 2h10m ago
```

**`chain-tail`** reads the same subscription: the daemon keeps each actor's
newest 64 host calls (at most 1 MiB of their events, a call over 64 KiB keeps
only its size) and decodes them when asked. Strings are cut at 60 characters
and bytes only counted, so file contents and message payloads do not show.
A string's query string becomes `?…` and a path under `private/` stops at
`private/…` (a URL's `?token=`, a session id as a file name), so the output
is safe to paste or publish.
It needs no `(chain-watch …)` first, unlike the `(chain-tail id n)` verb, which
lists hashes and sizes of any actor's events.

```text
$ theater-repl chain-tail b --kind fs
    4s ago  theater:simple/filesystem/read-file("m.wisp") -> ok(<36 bytes>)
    4s ago  theater:simple/filesystem/read-file("nope.txt") -> err(not-found("nope.txt: No such file or directory (os error 2)"))
```

**A read-only port** for something that shows the daemon (a status page),
so it need not hold the control port, which also evaluates, stops and shuts
down. Off unless the config names it; it listens on 127.0.0.1 only, speaks the
same one-JSON-line protocol, and answers only `inspect`, `chain-tail`,
`status` and `list` (anything else: `error: this port only answers …`):

```toml
[inspect]
port = 7778
```

Every command takes **`-p PORT`** to pick a daemon (else `$THEATER_REPL_PORT`, else the
[project's](#projects)). Run `theater-repl serve -p 3333` for a second, isolated runtime and
pass `-p 3333` to the others.

### Running new Wisp without a restart

A session runs the actor it was created from, for its whole life. To try a
rebuilt interpreter in a running daemon, start a session from its manifest; to
move everyone over, make it the default:

```sh
bash wisp/actor/build.sh                                  # rebuild actor.wasm
theater-repl new trial --manifest wisp/actor/manifest.toml   # just this session
theater-repl set-default wisp/actor/manifest.toml            # all later sessions
```

`set-default` starts the actor once and checks that it evaluates `(+ 1 2)`; if it
does not, the default stays as it was. The daemon reads the files when you run the
command, so rebuilding afterwards does not change running sessions or the default.
Changes to the host itself (this crate) still need a daemon restart.

### Services: a boot list, restarted when they die

The config file (`--config PATH`, else the [project's](#projects) `.theater-repl.toml`,
else `~/.config/theater-repl/config.toml`, whose services only a daemon
[named by its port](#a-daemon-named-by-its-port) runs)
grants the sessions' filesystem root and the hosts they may reach over HTTP, names
the directory of private keys the daemon holds for them, and can list **services**: sessions that `serve` creates at start and keeps running.

```toml
[filesystem]
root = "~/srv/fs"            # sessions' filesystem; start files live under it

[http]
allowed_hosts = ["api.weather.gov", "gbfs.citibikenyc.com"]

# [rpc]                      # optional: which actors may call a session, and what it
# callers = []               #   spawns; without it, any actor may

[keys]
dir = "/var/lib/theater-repl/keys"

[[service]]
name = "web"                 # the session's name
start = "serve.wisp"         # evaluated in each fresh session; relative to root
# manifest = "/abs/super.toml"  # optional: start from this manifest (package beside it),
                               #   not the default actor; read again at every start
# roster = "/abs/roster"     # optional: its lines, as the vector service-roster,
                               #   defined before the start file runs
# Optional, with their defaults:
restart = "permanent"        # permanent | transient | temporary
max_restarts = 5             # more restarts than this within period_secs,
period_secs = 60             #   and the daemon gives up
```

A bundled package runs as a service with no start file on disk (0290): give only
`manifest`, naming the package with `initial_state = "start PATH\narg …"`. The
start file is the package's own; the daemon starts the session from the manifest,
waits for that file's outcome (`(start-outcome)`: `ready` or `failed …`), and
counts a failure as a failed start, as for a start file on disk:

```toml
[[service]]
name = "viewer"
manifest = "/abs/field-viewer.toml"   # package = the bundle, initial_state = "start …"
```

Giving `start` as well as a manifest whose `initial_state` names a start file is a
failed start (`leave out start`), so a start file never runs twice; a package
service takes no `roster`.

`[http] allowed_hosts` is the http-client allowlist: an exact match on the URL's
host (no port, no wildcards; `localhost` and `127.0.0.1` are different hosts), as
Theater's handler checks it. A request to any other host fails with
`host '...' not in allowed_hosts` before it is sent. Without an `[http]` section
the built-in list applies (example.com, api.github.com, httpbin.org,
raw.githubusercontent.com); a section replaces it, and `[http]` with no
`allowed_hosts` allows none. The daemon reads it at start.

**Who may `(call …)` a session** is any actor in the daemon, unless something narrows it,
so an app whose actors call each other works in a plain `theater-repl new` session. A
session's `evaluate` is one of the things a call can reach: an actor that may call a
session can run code in it, with all that session may do. There are three places to
narrow it, each a list of `"any"`, `"spawner"`, `"children"` (actors the callee spawned) or
actor ids:

- **Every session at once:** `[rpc] callers` in the config, read at start. `callers = []`
  lets in no actor. A name that is none of these stops `serve`.
- **One session or service:** `callers` in its manifest's `[[handler]] type = "rpc"` block,
  which replaces the config's, wider or narrower.
- **An actor you spawn:** `callers` in its own manifest's rpc block. It may only narrow its
  spawner's; left out, it is its spawner's. Do this for an actor that signs with a key
  ([the ticket viewer](../examples/tickets/core.wisp) does).

The daemon itself (`eval`, and the other commands) and an actor's own spawner may always
call it.

`[keys] dir` is where the daemon keeps private keys, one file per key. Theater's key
handler, `theater:simple/keys` (theater#277), holds them: a session names a key and
never sees it.

| File | Holds | Made by | Used by |
|------|-------|---------|---------|
| `<name>.key` | an ed25519 seed, 32 bytes as hex | `(key-new name)` | `key-public`, `sign` |
| `<name>.p256` | a P-256 key, PKCS#8 PEM (`-----BEGIN PRIVATE KEY-----`) | `(p256-key-new name)` | `p256-public`, `vapid-header` |
| `<name>.x25519` | an X25519 secret, 32 bytes as hex | `(x25519-key-new name)` | `x25519-public`, `open` |
| `<name>.totp` | a TOTP secret, base32 | an admin (no verb makes one: showing it to a phone would put it on a chain) | `totp-check` |

Names are 1-64 of `A-Za-z0-9._-`, so never a path; the same name may have one key of
each kind. A `-new` verb creates the directory mode 0700 if it is missing and the
file mode 0600, refuses a name that has a key of that kind, and returns the public
key; a directory that already exists keeps its mode. To bring in a key, put its file
there; the daemon reads the file on each use. A `.p256` file is the format
`openssl genpkey -algorithm EC -pkeyopt ec_paramgen_curve:P-256` and Python's
`cryptography` (`PrivateFormat.PKCS8`) write, so an existing VAPID key (chat-push's
`vapid.pem`) can be copied in as `<name>.p256` and current push subscriptions keep
working. `(key-list)` lists the `.key` names only. No verb returns a private key:
signing and opening happen in the daemon.

**Which keys an actor may use** is its manifest's keys block: `[[handler]] type = "keys"`
with `keys = [...]`, each a key name or a prefix ending in `*` (`"*"` alone is every key).
**No block, no keys**, and a spawned child never inherits its spawner's: its own block,
covered by its spawner's, is all it gets. REPL sessions (`manifest.toml`) have
`keys = ["*"]`, so every session may use every key, as before; narrowing that is its own
ticket. Before 0305 the daemon's `wisp-crypto` handler did this, with a `type =
"wisp-crypto"` block; a manifest's wisp-crypto block is now ignored, so give it a keys
block with the same list. Without a `[keys]` section (or, in a folder with no project file,
[the default directory](#projects)) the key verbs return an error;
`sha256`, `verify`, `webpush-encrypt`, `seal`, the scrypt verbs, `random-bytes` and the
HMAC verbs need no keys and still work.

**Web Push.** `(p256-public name)` is the key's uncompressed point (65 bytes,
`04 || x || y`) as unpadded base64url: the `applicationServerKey` a page subscribes
with. `(vapid-header name audience subject)` is the RFC 8292 `Authorization` value,
`vapid t=<JWT>, k=<public key>`: an ES256 JWT, header `{"typ":"JWT","alg":"ES256"}`,
claims `{"aud":audience,"exp":now + 12 h,"sub":subject}`. The audience is the push
service's origin (`https://fcm.googleapis.com`, from the endpoint), the subject a
contact `https:` or `mailto:` URL. `(webpush-encrypt p256dh auth payload)` encrypts
a payload (a string or bytes, at most 3993 bytes) for the subscription whose
`keys.p256dh` and `keys.auth` are given (base64url, padded or not), per RFC 8291:
one `aes128gcm` record, record size 4096, with a fresh ephemeral P-256 key and
16-byte salt each call. The result is the body to POST to the subscription's
endpoint:

```
(define body (match (webpush-encrypt p256dh auth "{\"title\":\"hi\"}") ((ok b) b)))
(http-req "POST" endpoint
  (list (list "Content-Encoding" "aes128gcm") (list "Content-Type" "application/octet-stream")
        (list "TTL" "86400") (list "Authorization" (match (vapid-header "vapid" origin "https://colinrozzi.com") ((ok h) h))))
  body)
; -> (ok (http-response 201 ...)); 404 or 410 means the subscription is gone
```

`http-req` sends a bytes body byte for byte and returns any status the service
answers (the push service's host must be in `[http] allowed_hosts`). A printed byte list
shows its first 64 bytes and then `... k more` (`interpreter/printer.wisp`); the
value itself is whole, and `(list-len body)` gives its length.

**Sealed boxes.** `(seal recipient-public-hex text)` encrypts text (a string or
bytes) so that only the holder of the X25519 key can read it; `(open name sealed)`
reads it with the key file `<name>.x25519`, or returns `(err "cannot open")` for a
box that is not for that key, is cut short, or was changed. The format, in bytes:

```
sealed = E || C            E: the ephemeral X25519 public key (32 bytes)
                           C: ChaCha20-Poly1305 ciphertext || 16-byte tag
shared = X25519(e, R)      e: E's private key, fresh per box; R: the recipient's public key
key    = HKDF-SHA256(salt = E || R, ikm = shared, info = "wisp sealed box v1", 32 bytes)
C      = ChaCha20-Poly1305(key, nonce = 12 zero bytes, aad = none, text)
```

So a box is 48 bytes longer than its text. The zero nonce is safe because each key
encrypts one box. A recipient key of low order (whose shared secret is zero) is
refused. The sender is not authenticated: sign the text, or the box, for that.

**Passwords.** `(scrypt-hash password)` returns a line
`scrypt$N$r$p$salt-hex$hash-hex` with N = 32768, r = 8, p = 1, a fresh 16-byte salt
and a 32-byte hash: the format and parameters of the site's auth-helper, so its
stored lines still check. `(scrypt-check password line)` is true when the password
matches. It is false for a wrong password and for a line that is malformed or would
cost too much: N not a power of two from 2 to 2^17, r or p below 1, p over 16, more
than 256 MiB of memory (128 * r * N * p bytes), a salt under 16 bytes, or a hash not
16-64 bytes. (So RFC 7914's vectors, with their 4- and 14-byte salts, are false as
lines.) One check at the default parameters takes about 0.15 s and 32 MiB, in the
session itself: the session is busy for that long.

**Where the computation runs.** `sha256`, `verify`, `hmac-sha1`, `hmac-sha256`,
`scrypt-hash` and `scrypt-check` are [granite-crypto](https://github.com/colinrozzi/granite-crypto):
the audited RustCrypto and dalek crates as a Pack component, which the build composes
into the actor (`theater-repl/src/granite_crypto.rs`, pinned by `granite-crypto.toml`).
So they are internal calls, not host calls, and the actor's chain records none of
their inputs (passwords, TOTP secrets). Only scrypt-hash's salt is a host call
(`random-bytes`). Building the daemon, or `theater-repl bundle`, needs `wasm-merge`
(binaryen) on PATH: `nix develop` has it. The key verbs are theater:simple/keys, and
`random-bytes` (scrypt-hash's salt too) theater:simple/random. `vapid-header` is both:
granite-crypto writes the token's claims (escaped JSON, base64url), and the key handler's
`p256-sign` signs them.

**Random bytes and HMAC.** `(random-bytes n)` returns `(ok bytes)`: n bytes from the
operating system's random source (`getrandom`, through theater:simple/random), for salts,
tokens and TOTP secrets.
n is 1 to 1024; any other count is `(err "random-bytes takes 1 to 1024 bytes, not n")`.
`(hmac-sha1 key data)` and `(hmac-sha256 key data)` are HMAC (RFC 2104) as lowercase
hex, the key and the data each a string or bytes, the key of any length. TOTP
(RFC 6238) is HMAC-SHA1 over the 8-byte big-endian count of 30-second steps since
1970, keyed with the shared secret; the code is the dynamic truncation of that MAC
(RFC 4226 section 5.3).

For each service the daemon creates a session under its name and evaluates the
start file in it, as `theater-repl new web && theater-repl eval web - < serve.wisp`
would. A start file that returns an `error:` counts as a death: the daemon logs
it, stops that session, and applies the policy. When a service's session dies
(a trap, `kill-actor`, `stop-actor` from another session…), the daemon restarts
it per policy, with a fresh session (a new actor id) under the same name, running
the start file again (read again, so edits take effect):

- `permanent` always restarts; `transient` restarts unless the session
  completed or was stopped; `temporary` never restarts (state `exited`).
- More than `max_restarts` restarts within `period_secs` and the daemon gives
  up (state `given up`), and says so in its log and in `services`/`status`.
- `theater-repl stop web` marks the service `stopped` before stopping it, so it
  is not restarted. `theater-repl start web` starts it again (also after
  `given up`), with the restart count and limit reset.

```
$ theater-repl services
NAME             STATE      RESTARTS  ID        LAST DEATH
web              running           1  ab42f587  killed (120s ago)
mail             given up          5  -         start file failed: mail.wisp: error: unbound symbol: smtp (30s ago)
```

State does not survive a restart: a restarted session starts from the start
file, not from what the old one held. A service that wants state across restarts
keeps it in a file or `store` and loads it from its start file. Peers holding
the old actor id must look the service up again (by name: `list`, the registry).

An interpreter spawned by another actor can run a start file too, without the
daemon (0156: what the root supervisor spawns its services with). Its manifest's
`initial_state` names the file and who to tell:

```toml
initial_state = "start svc/transit/9/start.wisp\nreport 1f0c…(the spawner's actor id)"
```

The file runs on a 1 ms timer after `init` returns, never inside it, because
`spawn-actor` waits for the child's `init`: a start file that hangs must not hang
its spawner. When it has run, the child sends the `report` actor one message,
`start ready <its id>`, or `start failed <its id> <why>` (the `error:` text, cut to
200 bytes); the spawner decides what a failure means (the supervisor counts it as
a death). The path is relative to the child's fs root, 1 to 256 bytes, with no
empty, `.` or `..` part; the report id is 1 to 64 of `[0-9a-f-]`. Anything else
makes `init` fail, so `spawn-actor`
returns the reason (`start: the path has a '..' part`), rather than starting an
empty session. With no `initial_state`, an interpreter starts empty, as before.

The report line may carry a token, `report <id> <token>` (16 to 64 lowercase hex
digits), and the messages then carry it after the child's id: `start ready <id>
<token>`, `start failed <id> <token> <why>`. A message doesn't say who sent it, so
a spawner that gives each child its own secret token (the supervisor does) can
tell that child's report from one a sibling forged. It stays secret only while no
child can read another's manifest or state, i.e. while children have no runtime
grant (`actor-manifest`, `actor-state`).

The report line is optional (0290): an actor started on its own, with no
spawner waiting, gives only `start PATH`. After it, up to 32 `arg KEY VALUE` lines
are the start file's configuration, read with `(start-arg "KEY")` (the value, or a
failure naming the missing key):

```toml
initial_state = "start field/node.wisp\narg store server3\narg listen 127.0.0.1:7800"
```

A key is 1 to 32 of `[a-z0-9-]` and given once, a value 1 to 256 bytes; checking
what a value may hold is the start file's job. Args are set only by `init`, from
the manifest: no verb changes them.

### Bundled packages

A bundled package is the actor with a source tree built into its wasm (0290), so
it needs nothing on disk to load its code: one wasm and one manifest. Build one
with any theater-repl release (no daemon, no wisp checkout):

```sh
theater-repl bundle out/field-node ~/work/field field/node.wisp field/server.wisp field/store.wisp …
```

Each file is embedded under the path given (relative to the root), and the
standard library (`std/list`, `std/result`, `std/str`, `std/http`) is added unless a file
replaces it. The interpreter in the package is the one built into that
theater-repl, so a package built by vX runs vX's Wisp. That writes
`out/field-node.wisp` (the generated source) and `out/field-node.wasm`.

With `--manifest M` (0305), the package imports exactly the host interfaces M's
`[[handler]]` types grant, one table in `bundle.rs` (`interfaces_of`):
- **Everything else is left out:** the Granite compiler (`compile_keeping`) drops the
  other imports. A Wisp verb for one of them is an ordinary error,
  `(err "theater:simple/filesystem is not granted to this package")`.
- **Plain Theater runs it:** a package whose handlers are all Theater's standard ones
  runs under `theater spawn`, with no theater-repl.
- **Refused handler types:** the REPL-only ones (`wisp-source`, `wisp-events`,
  `wisp-sessions`, `wisp-chain`), and any type the table doesn't know.
- **No evaluate:** such a package exports no `theater:simple/wisp.evaluate`, so it takes
  no code at runtime, unless built with `--evaluate`.

With `--compile F` (one of the bundle's files, repeatable), the module F is **compiled**
to a package and composed into the actor (compiled Wisp, docs/changes/WISP-COMPILER.md):
- **F provides with contracts:** `(provide (contract-out (f fn<string s32 -> list<string>>)))`.
  The contracts are its interface: s32, s64, u16, u32, u64, bool, string, `list<c>`,
  `option<c>`, `result<c e>` and records so far. F's records are provided by name, and bring
  their accessors. Anything else it provides (a value, a function with no contract) is refused
  when the bundle is built.
- **require binds it to the package:** interpreted code in the bundle requires F as
  usual and its calls go to the compiled code. A wrong-typed argument is refused before
  the call, blaming the caller; a result outside its contract is refused, blaming F.
- **No macros yet:** a compiled module that declares a macro, or requires one, is refused.
- **Steps still count:** the package charges every function call against the
  evaluation's step limit, so an infinite loop in it ends with `evaluation step limit`.
- **Nothing leaks:** the package's exports stay inside the actor.
- **Measured** on field's event parser: ~27x faster and ~17x fewer steps than
  interpreted. A REPL session has no compiled modules: it reads F's source and gets the
  same answers.

Without `--manifest`, a bundle keeps every import and `evaluate`, as before. Either way,
`theater:simple/wisp.start-outcome` reports how its start file went, which is how the
daemon runs a package as a service without evaluating anything in it. Name that
wasm as the manifest's `package`, with `initial_state = "start field/node.wisp\n…"`.

Such an actor reads only its own sources: its start file and every `require` come
from the package, never the disk, a URL or the daemon's bundle, so a file in its
fs root can't shadow one of its modules, and a source the package doesn't hold
is refused (`source is not in this package: …`). That holds for a session started from a
package too. To develop an app from files on disk under a manifest of your own, name the
interpreter instead of a package: `package = "built-in"` in the manifest given to
`new --manifest`. It has the manifest's handlers and requires files as a plain session
does; bundle the files when they are done. Paths are as `require` resolves
them, relative to the package root. A start file's `./` and `../` requires name
files next to it, as a module's do (`(require store "./store.wisp")` in
`field/node.wisp` is `field/store.wisp`); this holds for every start file named by
`initial_state`, bundled or on disk. `include` still goes through the
host's `wisp-source`.

How it works: this is the userland supervisor of theater#235's supervision
design; the runtime itself neither restarts nor owns actors. Before spawning
anything the daemon subscribes to every actor's chain
(`add_global_subscription`) and keeps only `terminated` events, so it hears
every death with its cause (`src/deaths.rs`); the policy is in `src/boot.rs`.
Two runtime behaviors the daemon works around (theater `cbb48982`, 2026-10-25):

- A force-killed (`kill-actor`) REPL session never finishes its teardown, so the
  runtime keeps listing it. The daemon leaves actors whose `terminated` event it
  has seen out of `list`, name lookups and `(sessions)`.
- The runtime exits once its last actor is gone, which used to leave a daemon
  with no runtime after `stop` of its last session (`error: channel closed`). The
  daemon now spawns a small keepalive actor (`theater-repl-keepalive`,
  `src/keepalive.wisp`) at start. It is not a session, but `(list-actors)`
  shows it.

### Build from source (for hacking on the REPL itself)

Needs a Rust toolchain and network access (crates.io for the compiler; GitHub for
the host's pinned Theater deps):

```sh
# Build + run the host. Its build.rs compiles the actor (to wisp/actor/actor.wasm
# and into the binary), again whenever actor.wisp, interpreter/*.wisp or the
# compiler change. First build pulls Theater from git (the commit in Cargo.lock) and is slow
# (~minutes); later builds are fast.
cd wisp/actor/theater-repl && cargo build
./target/debug/theater-repl serve
```

`--actor-dir ..` loads the actor from disk instead of the copy embedded at compile
time; `bash wisp/actor/build.sh` refreshes that file without rebuilding the host.

`.github/workflows/release.yml` publishes a release when all of main's CI passes
(see [CONTRIBUTING.md](../../CONTRIBUTING.md)); `install.sh` pulls the latest
release asset.

## It's a live image — build up behavior interactively

Definitions accumulate in the session (each line below is a `theater-repl eval
$id '…'`), so you grow an environment as you go:

```lisp
(define double (lambda (x) (i32.mul x (i32.const 2))))
(double (i32.const 21))        ; => 42
(define greet (lambda (who) (string-append "hi " who)))
(greet "theater")              ; => "hi theater"
```

### Edit a loaded module (experimental)

Put this in `points.wisp` under the project root.

```lisp
(module points
  (provide score)
  ; Points earned per completed round.
  (define bonus 2)
  (define (score rounds) (* bonus rounds)))
```

Send the following forms with `theater-repl eval` or MCP `eval` in the same
session. Each command selects its own target and returns to main.

```lisp
(require points "points.wisp")
(score 3)                             ; 6
(in-module points (source bonus))     ; "(define bonus 2)"
(in-module points (define bonus 5))
(score 3)                             ; 15
(in-module points (changes))          ; (bonus)
(in-module points (diff))             ; ((bonus "(define bonus 2)" "(define bonus 5)"))
(in-module points (discard bonus))    ; omit bonus to discard every edit in points
(score 3)                             ; 6
(in-module points (define bonus 5))
(in-module points (save))
```

A fresh session can now require the file and get 15. Save replaces the
edited forms, including any comments inside them, and keeps the surrounding
text. It checks the file against the last load or save and uses the filesystem
handler's durable write. The check and write are separate operations, so avoid
concurrent writers. On a conflict, copy out the diff before discarding and
reloading. Reload refuses to overwrite pending edits.

This experiment edits existing literal definitions in single-module files.
Submit commands at session top level, separately from includes. Modules
created in the session have no backing file. Their edits can be discarded
but cannot be saved. Only local filesystem sources support saving.

Editing updates direct imports. A session definition that shadows a value
import survives edits, reloads and repeated requires of the same import.
Literal strings, quoted data and lists or options of literal data can be
edited. Computed strings may be resource handles. Both edit and discard
refuse to replace potentially stateful values, including captured state.
Discard checks every selected definition before restoring any of them.
If it refuses to discard a pending edit to `bonus`, use
`(in-module points (reset bonus))` to explicitly drop that one replacement
and restore the original binding. This also works for an in-session module.
Reset needs a pending edit and always requires a name. It does not close
handles, undo effects, or clear other references to the replacement.

Other initializers do not run again, so computed values can be stale.
Discard restores the previous binding and
cannot undo effects. Direct map and vector replacement is blocked. Other
resources such as socket IDs may look like ordinary values. Use pure edits
and avoid a reload-on-save watcher if you need to retain the module's state.

### Reload on save

`wisp/examples/reload-on-save.wisp` is a small Wisp program that reloads modules as you save
them. It runs in a session of its own, watches the files of the modules another session has
loaded, and calls `(reload …)` there when one changes. In a [project](#projects):

```sh
theater-repl new reloader
theater-repl eval reloader - <<'LISP'
(require reload-on-save "https://raw.githubusercontent.com/colinrozzi/wisp/main/wisp/examples/reload-on-save.wisp")
(reload-on-save "main")
LISP

# …save greet.wisp, then:
theater-repl wait reloader       # on-tick: reloaded greet
                                 # or     on-tick: greet: error: … (the old version stays)
```

The URL needs `raw.githubusercontent.com` in `[http] allowed_hosts`, where it is by default;
or copy the file into the project and give its path. `wait` keeps its place, so a save made
before it is called isn't missed. It looks once a second, at what the files say, and an edit
made before it started isn't noticed. Files that changed together are reloaded with the ones
they require first; a module that only requires a changed one isn't reloaded, as with
`(reload …)`. It uses the `reloader` session's `on-tick` and leaves yours alone.

## The standard library

Built into every daemon, whatever its filesystem root (sources in `wisp/std/`):

```lisp
(require list "std/list.wisp")
(map (lambda (x) (+ x 1)) (list 1 2))      ; => (2 3)
(fold + 0 (list 1 2 3))                    ; => 6, f takes (acc x)
(member "a" (list "a" "b") string=?)       ; => 1, you pass the equality
(sort (lambda (a b) (< a b)) (list 2 1))   ; => (1 2), stable

(require str "std/str.wisp")
(split "a,b" ",")                          ; => ("a" "b")
(join (list "a" "b") "-")                  ; => "a-b"
(number->string -5)  (u64->string (now))   ; decimal text, s32 and u64
```

`std/list`: `map filter fold reverse append nth member sort`. `std/str`: `split join
number->string u64->string string->number mod index-of index-of-from index-of-sub
field-between starts-with drop after byte-space byte-cr byte-nl`. `std/result`:
`is-some is-none opt-or is-ok is-err res-or res-or-else err-or`. `std/http`: below.

The list walks are tail calls by index, so a list of 10000 is fine. `sort` of 10000
takes 8,000,000 steps, of the 20,000,000 one evaluation has.

Two libraries that provide the same name clash, and the second `require` is an error.
Require one with a prefix, or take only the names you need:

```lisp
(require (prefix-in s/ str) "std/str.wisp")          ; s/split, s/join, ...
(require (only-in list map fold) "std/list.wisp")    ; just map and fold
(require (prefix-in l/ (only-in list sort)))         ; l/sort
```

Providing a record provides its accessors: after `(provide point)`, a module that requires it
has `point.x` as well as `point`.

A module can provide a `define-syntax` macro as it provides a function, and it is required
the same way. The names it introduces are its own module's, whatever yours defines (see
[the interpreter README](../interpreter/README.md)).

### HTTP services: `std/http`

A handler takes a request and returns a reply. The module reads requests off the
connections and sends the replies:

```lisp
(require http "std/http.wisp")
(define server (http-server (lambda (r) (http-text 200 (string-append "hi " (http-path r))))))
(define on-connection (lambda (cid) (http-connection server cid)))
(define on-data (lambda (e) (http-data server e)))
(define on-close (lambda (e) (http-closed server e)))
(define on-tick (lambda (name) (http-tick server)))
(tcp-listen "127.0.0.1:8080")
```

| | |
| --- | --- |
| request | `(http-method r)` · `(http-path r)` (without the query) · `(http-query r)` · `(http-header r name)` (any case; the first one, `""` if none) · `(http-headers r)` (all, as `(name value)`) · `(http-body r)` |
| reply | `(http-text status body)` · `(http-reply status type body)` · `(http-redirect status location)` · `(http-with-header reply name value)` |
| server | `(http-server handler)` · `(http-server-with handler max-head max-body)` · the four handlers above |
| by hand | `(http-request method target headers body)` to try a handler · `(http-parse text)` → `(ok request)` or `(err reply)` · `(http-render reply method)` → the text sent |

- **Bodies** may arrive over any number of reads; the handler runs once the whole body is in.
  A body is a string, which holds any bytes.
- **Limits** are 8 KiB of head (else 431) and 1 MiB of body (else 413, answered from the
  head alone), or the ones given to `http-server-with`. Parsing counts against the step
  limit, so a much larger `max-head` can reach it.
- **A handler that fails**, or runs out of steps, is answered 500 from `on-tick`, so define
  it. The module runs the timer `"http"` for this itself, while a connection is open; a tick
  that finds nothing to answer isn't recorded (it calls `(event-skip)`).
- **One request per connection.** `Content-Length` and `Connection: close` are added to
  every reply. A chunked request body is refused (411).

`wisp/examples/notes.wisp` is a small service built on it, and `wisp/examples/tickets/` a larger one:
a viewer of ntwk-tickets, bundled and run as a service.

`require` reads the filesystem first and falls back to the bundle, so a file at
`std/list.wisp` under the filesystem root shadows the built-in one.

## Driving Theater — host verbs

Every verb hands results back as ordinary, inspectable Wisp values (records,
variants, lists, options…). A `result` prints as
`(ok <value>)` / `(err <value>)`, and an `option` as `(some <value>)` / `(none)`:
the types are left out, in `--literal` output too.
The runtime and filesystem verbs' errors are variants, `(err (not-found "…"))`, and the
others' are strings; `(error-text e)` makes either one text.
A library can return the same shapes by writing them; see
[the interpreter README](../interpreter/README.md) for the types they carry.

This table is the reference: it has every verb. `(help)` in a session prints a
shorter catalog of the same verbs. `wisp/compiler/tests/host_verb_docs.rs` fails when a verb is
missing here or is called differently in the two. Arguments in `[…]` are optional.

| Interface | Verbs |
| --- | --- |
| self / rpc | `(self)` · `(log msg)` · `(describe id)` · `(exports id)` · `(implements id iface)` · `(call id fn arg…)` · `(panic reason)` (stops this actor, as a trap would) |
| start file | `(start-arg key)` → the value of the manifest's `arg KEY VALUE` line in `initial_state`, an error if there is none · `(start-outcome)` → `""` before the start file has run (or with none), then `ready` or `failed …` |
| store (content-addressed) | `(store-new)` · `(store-put id text)` → ref · `(store-get id ref)` · `(store-label id lbl ref)` · `(store-get-by-label id lbl)` · `(store-list-labels id)` · `(store-exists id ref)` · `(store-size id)` · `(store-put-at id lbl text)` |
| runtime (manage actors) | `(spawn-actor manifest [wasm-bytes])` → actor id (the manifest is an absolute path, or its text after `inline:`; the bytes replace the manifest's `package`) · `(list-actors)` · `(actor-status id)` · `(actor-state id)`¹ · `(actor-manifest id)` · `(stop-actor id)` · `(kill-actor id)` · `(subscribe-spawns)` · `(unsubscribe-spawns)` · `(shutdown-runtime)` |
| sessions | `(sessions)` → a list of `session-info` records (id, name, actor, age-secs), one per session; `actor` is the address `msg-send` takes · `(handler-types)` → the daemon's handler types, sorted: a spawner writes a `[[handler]]` block for each |
| message-server | `(msg-register)` · `(msg-send id text)` · `(msg-request id text)` · `(msg-list-requests)` · `(msg-respond req text)` · `(msg-cancel req)` · `(msg-open id text)` · `(msg-send-channel cid text)` · `(msg-close-channel cid)` |
| filesystem² | `(fs-read p)` (bytes) · `(fs-read-text p)` (a string) · `(fs-write p text)` · `(fs-exists p)` · `(fs-list p)` · `(fs-meta p)` · `(fs-append p text)` · `(fs-delete p)` · `(fs-mkdir p)` · `(fs-rmdir p)` · `(fs-write-durable p text)` (all-or-nothing, on disk when it returns) · `(fs-sync p)` · `(fs-sync-dir p)` · `(fs-rename from to)` |
| http-client³ | `(http-get url)` · `(http-req method url [headers [body]])`, headers `((name value) …)`, body a string or bytes → `(ok (http-response status headers body))` |
| crypto | `(sha256 x)`, x a string or bytes → 64 hex chars · `(key-new name)` · `(key-public name)` → `(ok public-key-hex)` · `(key-list)` → `(ok names)` · `(sign name text)` → `(ok sig-hex)` · `(totp-check name code)` → `(ok step)` (RFC 6238, now or one step either side; keep the last step used to take each code once) or `(err "wrong code")` · `(verify public-key-hex sig-hex text)` → true/false, bad hex is false · Web Push: `(p256-key-new name)` · `(p256-public name)` → `(ok public-key-base64url)` · `(vapid-header name audience subject)` → `(ok "vapid t=..., k=...")` · `(webpush-encrypt p256dh auth payload)` → `(ok bytes)` · sealed boxes: `(x25519-key-new name)` · `(x25519-public name)` → `(ok public-key-hex)` · `(seal public-key-hex text)` → `(ok bytes)` · `(open name sealed)` → `(ok bytes)` or `(err "cannot open")` · passwords: `(scrypt-hash password)` → `(ok "scrypt$N$r$p$salt$hash")` · `(scrypt-check password line)` → true/false · `(random-bytes n)`, n 1-1024 → `(ok bytes)` · `(hmac-sha1 key data)` · `(hmac-sha256 key data)` → lowercase hex. Keys and formats: `[keys]` in the config (see Services, above) |
| assembler | `(wat-to-wasm wat-text)` → wasm bytes |
| codec | `(marshal value)` → the value as a CGRF blob (bytes, a 4-byte length first) · `(unmarshal bytes)` → the value, or `(err "unmarshal: …")` for bad bytes |
| timer | `(now)` → ms · `(set-interval name ms)` · `(clear-interval name)` |
| terminal | `(term-write s)` · `(term-write-err s)` · `(term-raw true\|false)` · `(term-size)` · `(term-input)` |
| tcp⁴ | `(tcp-connect addr)` · `(tcp-send conn data)` → bytes · `(tcp-receive conn max)`⁵ · `(tcp-close conn)` · `(tcp-peer conn)` · `(tcp-is-tls conn)` · `(tcp-peer-cert-sha256 conn)`⁹ · `(tcp-listen addr)`⁶ · `(tcp-activate conn)` · `(tcp-set-active conn mode)` · `(tcp-transfer conn actor)` · `(tcp-transfer-async conn actor)` · `(tcp-tls-client conn name)` · `(tcp-tls-server conn)` · `(tcp-close-listener lst)` · `(tcp-set-read-timeout ms)` · `(tcp-set-write-timeout ms)` (both for all of this actor's connections; 0, the default, is no timeout) |
| udp¹⁰ | `(udp-bind addr)` → socket id · `(udp-send-to sock peer data)` → bytes sent · `(udp-recv-from sock max)` → `(bytes peer)` · `(udp-connect sock peer)` · `(udp-send sock data)` → bytes sent · `(udp-disconnect sock)` · `(udp-connected-peer sock)` → `option<addr>` · `(udp-local-addr sock)` · `(udp-set-active sock mode)` · `(udp-set-recv-timeout sock ms)` · `(udp-close sock)` |
| process¹¹ | `(process-run prog [args [input [cwd [env]]]])` → run-output · `(process-spawn prog [args [cwd [env]]])` → process id · `(process-spawn-pty prog cols rows [args [cwd [env]]])` → process id · `(process-write-stdin id data)` → bytes written · `(process-close-stdin id)` · `(process-read id max [ms])` → `option<output-chunk>` · `(process-set-active id mode)` · `(process-resize id cols rows)` · `(process-status id)` · `(process-wait id [ms])` → process-status · `(process-signal id n)` · `(process-kill id)` · `(process-os-pid id)` · `(process-list)` → ids · `(process-transfer id actor)` · `(process-close id)` |
| podman | `(podman-run image name [env [cmd [mounts]]])` → container id; env `((KEY VAL) …)`, cmd `(arg …)`, mounts `((SRC TGT [read-only]) …)` · `(podman-stop name)` · `(podman-rm name force)` · `(podman-list)` |
| lifecycle⁷ | `(monitor id)` · `(unmonitor id)` · `(link id)` · `(unlink id)` |
| chain recorder⁸ | `(chain-watch id)` · `(chain-head id)` · `(chain-tail id n)` · `(chain-verify id)` · `(chain-unwatch id)` |
| meta | `(help)` · `(help "tcp")` · `(help "triggers")` · `(help "modules")` · `(help "fs-read")` → any name's argument and result types, and its module · `(help "signatures")` → all of them · `(events-after N)` · `(event-read c)` · `(event-ack c seq)` · `(event-cursors)` · `(event-cursor c)` · `(event-cursor-drop c)` · `(event-head)` · `(poll-events)` · `(event-buffer N)` · `(event-skip)` · `(handles)` · `(modules)` → `((name source) …)`, the modules loaded and what `reload` reads each from (`""` if defined in the session) · `(memory-stats)` · `(step-limit [N])` → the steps an evaluation or handler call may take; N (1000 to 20000000, the default) sets it from the next one and returns the old limit |

`call` gives a plain list, `(list "a")`, `(list)` or `'()`, the type its parameter declares, on its
own, in another list or in an option: a `list<string>` parameter takes it as it takes
`(list-new string)`. It asks `describe` for the callee's types, and only when an argument has such a
list. Items aren't converted (a `list<s64>` takes `(list 1s64)`, not `(list 1)`; a `list<u8>` does
take bytes written as `(list 1 2)`), and a list that doesn't fit isn't sent:
`(err "call: peers of ntwk:tickets/core.start takes list<string>, and got s32 where string goes")`.

¹ Self-targeted blocking calls — `(exports (self))`, `(implements (self) …)`,
`(call (self) …)`, `(actor-state (self))` — would deadlock (the actor can't
service its own request mid-eval), so they now return an immediate error instead
of hanging. Query *other* actors; for your own metadata use `(describe (self))`,
which Theater serves without calling back into the actor. ² filesystem paths are relative to the sandbox root (the dir
`serve` runs in). ³ http hosts are an exact-match allowlist, `[http] allowed_hosts`
in the config (see Services, above).

⁴ TCP works both directions (verified live). **Client:** `(tcp-connect addr)` →
connection id; `(tcp-send conn text)` → byte count; `(tcp-receive conn max)` →
`list<u8>`. Data moves as `list<u8>` built from a string, so non-UTF-8 bytes need
care. **TLS:** `(tcp-tls-client conn name)` upgrades an outbound connection,
checking the certificate against the web roots and `name`; `(tcp-tls-server conn)`
upgrades an accepted one with the `[tcp.server_tls]` certificate (on a public
listener, call it in active mode: the handshake then runs in the read loop with a
10 s deadline, while in passive mode it blocks the handler until the client
speaks). Connections are plain until upgraded. ⁵ `(tcp-receive …)` takes a `u32` `max` — the codec carries it as a proper
CGRF `u32` (via `as-u32`), so a plain integer like `1024` works. ⁶ The **server**
path is Erlang/OTP-style and *event-driven*: there is no verb that waits for a connection.
`(tcp-listen addr)` starts a background accept loop; Theater then calls the actor's
`tcp-client.{handle-connection,on-data,on-close}` exports, which dispatch to user
handlers you define like any other trigger:

```lisp
(define on-connection (lambda (cid) cid))     ; a new connection id (PENDING)
(define on-data       (lambda (e) e))          ; e = (sequence conn-id bytes)
(tcp-listen "127.0.0.1:9000")
;; when a client connects, on-connection fires with the id; to receive data:
(tcp-activate cid)                             ; PENDING -> active
(tcp-set-active cid "active")                  ; push mode -> on-data fires per read
;; …or leave it activated and (tcp-receive cid max) to pull passively.
```

⁷ `(monitor id)` watches another actor's whole event chain (self-service — you can
only monitor on your own behalf); every chain event of the subject is delivered to
your `on-actor-event` handler as a list of two strings, `(subject event-type)`: the
actor's id, then the type, `(car (cdr e))`. `(link id)`
fate-shares instead (no callback — if the subject dies, you are stopped);
`(unmonitor)`/`(unlink)` detach. **Each call on the monitored actor yields two
`"wasm"` events (call + result)** plus one per host-call it makes, so it is chatty —
route on `event-type` (e.g. `"terminated"`) in your handler. (A host-side
`monitor-filtered` + the raw `data` payload are follow-ups.)

⁸ The **chain recorder** is in the daemon (`theater-repl/src/chain.rs`, interface
`chain.pact`). Theater keeps only an actor's head hash and streams each event to
subscribers; `(chain-watch id)` subscribes the daemon to actor `id`'s chain and
keeps its newest 256 events, as hash, parent hash, event type and payload size.
It never keeps payloads (they hold messages, file contents, request text), so no
verb returns them. Recording stops at the actor's `terminated` event; the ring of
a stopped actor stays readable (the newest 16 stopped actors are kept). At most
64 actors are watched at once.

```lisp
(chain-watch (self))       ; (ok ...); a session may watch itself
(chain-head (self))        ; (ok (chain-head hash count recording)): hex hash ("" before any event)
(chain-tail (self) 3)      ; (ok #<list chain-event ((chain-event hash parent event-type data-bytes) ...)>), oldest first
(chain-verify (self))      ; (ok (chain-check ok count kept dropped breaks from-root))
```

⁹ `(tcp-peer-cert-sha256 conn)` is the sha256, 64 lowercase hex, of the leaf certificate the server
presented on a client TLS connection (one dialled with `client_tls`, or upgraded by
`(tcp-tls-client conn name)`), recorded at the handshake (theater #286), so it works in active mode
too. A plain connection, or another actor's, is an error. A client that verifies a server by CA and
name signs over this hash, so its answer is bound to the certificate it saw: a relay to another
server presents a different one (root's challenge, `root-auth-v1`).

`breaks` counts events whose parent is not the previous event's hash, over every
event seen, not only those still kept; `dropped` is how many the ring has let go;
`from-root` says whether the first event seen was the actor's first. Sessions are
**not** recorded by default: every subscriber gets its own copy of each event,
payload included, and the actor waits for each subscriber to take it (theater
`docs/messaging-and-lifecycle-behavior.md` §3.1), so recording costs the watched
actor something, and most sessions are never inspected. Watch what you want to
read. Event types seen (2026-10-25, `tests/chain.rs` and a local `/system` run):
`wasm` (an export call, and its result: two per evaluation or trigger),
`<interface>/<function>` for each host call (e.g. `theater:simple/tcp/activate`,
`wisp-chain/head`), and `terminated`. Hashes are 20 bytes (40 hex digits). Serving
one `/system` page is about 23 events, so the ring holds about the last 11 requests.

¹⁰ UDP is raw datagram sockets (`theater:simple/udp`). **Connectionless:**
`(udp-send-to sock peer data)` sends one datagram, and `(udp-recv-from sock max)`
waits for one and gives its bytes and the sender's address. A datagram longer than
`max` is cut. **Connected:** `(udp-connect sock peer)` pins one peer, so
`(udp-send sock data)` sends to it and only its datagrams are received;
`(udp-disconnect sock)` clears it and `(udp-connected-peer sock)` reports it.
`data` is a string or byte list. Port 0 in `(udp-bind "127.0.0.1:0")` picks a free
port, which `(udp-local-addr sock)` tells you. `(udp-set-recv-timeout sock ms)`
bounds the wait (then `(err "timeout: …")`); without it, or with 0, a silent socket
blocks the session. **Keep sockets in the default mode, `"passive"`:** in `"active"`
or `"once"` mode Theater pushes datagrams to an `on-datagram` export this actor does
not have, so they are lost, and `udp-recv-from` is an error. `(handles)` does not
list UDP sockets.

```lisp
(define a (match (udp-bind "127.0.0.1:0") ((ok id) id)))
(define b (match (udp-bind "127.0.0.1:0") ((ok id) id)))
(udp-send-to a (match (udp-local-addr b) ((ok addr) addr)) "hey")   ; (ok ... 3u64)
(udp-recv-from b 1024)                                             ; (ok ... (bytes "127.0.0.1:44673"))
```

¹¹ Processes are native OS processes (`theater:simple/process`), with the daemon
user's authority: this is not a sandbox, and `cwd` is only where the process starts.
`args` is a list of strings, `env` is `((KEY VAL) …)` added to the daemon's
environment, and `cwd` `""` is the daemon's own directory. `(process-run …)` does it
all in one call: feeds `input` (a string or bytes) to stdin, waits for the exit, and
gives `(run-output status stdout stderr truncated)`, the output as bytes, cut at
16 MiB. It has no timeout, and the session is busy until it returns. A
process-status is `(process-status running exit-code signal)`.

`(process-spawn …)` returns at once. By default you pull its output:
`(process-read id max [ms])` waits for the next `(output-chunk stream bytes)`,
`stream` being `"stdout"` or `"stderr"`, and gives `none` once all output is read.
After `(process-set-active id "active")` it is pushed to handlers you define instead
(`"once"` pushes one event, then goes back to `"passive"`):

```lisp
(define on-output (lambda (e) e))              ; e = (process-id stream bytes)
(define on-exit   (lambda (e) e))              ; e = (process-id process-status), after the last on-output
(define p (match (process-spawn "cat") ((ok id) id)))
(process-set-active p "active")
(process-write-stdin p "hi")
(process-close-stdin p)                        ; end of input, so cat exits
```

Output is never dropped: a process whose output nobody takes blocks, so don't
`(process-wait id)` before reading it. `(process-wait id ms)` and
`(process-read id max ms)` give `(err "timeout: …")` after `ms`.
`(process-spawn-pty …)` runs on a terminal of that size, its output all
`"stdout"`. `(process-signal id n)` and `(process-kill id)` (SIGKILL) reach the whole
process group. `(process-close id)` forgets the process, killing it if it still
runs; so does the end of the session, for each process it still owns.
`(process-transfer id actor)` hands it to another actor, whose `on-process-transfer`
gets the id.

## Observing Theater — inbound triggers as live handlers

Theater delivers async events by **calling exports on the actor**. Because the
session is one live image (evaluate and the callbacks share the environment), an
event just dispatches to a handler you define by name — so "add a handler" is
literally a `(define …)`:

```lisp
(define on-tick    (lambda (name) (string-append "tick: " name)))
(define on-spawn   (lambda (info) info))                ; info = (seq id name parent)
(define on-message (lambda (msg)  msg))                 ; msg  = (seq message-bytes)

(set-interval "beat" 1000)     ; Theater now calls handle-tick → your on-tick
;; …later…
(poll-events)                  ; => (("on-tick" "tick: beat") …) — what fired + each result
```

Each firing is buffered as `(handler-name result)`, or `(handler-name event result)`
when the event was not handled (no handler defined, or the handler failed): a
handled event was delivered already, so it is not kept. Each firing also has a
sequence number, 1, 2, 3, … for the life of the session, and reading removes
nothing:

```lisp
(events-after 41)              ; => (44 0 (42 "on-tick" "tick: beat") …): next, lost, firings
(events-after 41 10 "text")    ; at most 10, as "handler: result" lines
(event-read "mine")            ; the same, after cursor "mine" (a new cursor starts at 0)
(event-ack "mine" 44)          ; "mine" has handled up to 44 (never moves back)
(event-cursors) (event-cursor "mine") (event-cursor-drop "mine") (event-head)
```

`next` is the seq to acknowledge once the firings are handled; `lost` counts
firings after the seq that the limit already dropped. At most 16 cursors: a new
one past that replaces the least recently used. `(poll-events)` and
`(poll-events "text")` keep their old shapes (`(firing …)`, or `handler: result`
lines) but read through their own cursor, `poll`, so they no longer take firings
from the CLI's readers.

The buffer keeps the newest 256 firings. When it is full the oldest is dropped,
and every reader whose cursor is before it is told: `(poll-events)` puts the
count first, `(N firing …)`, and the text forms start with a `(N earlier firings
dropped)` line. `(event-buffer N)` sets the limit (0 = keep nothing; handlers
still run, and readers see each firing as dropped) and returns the old one.

A handler that calls `(event-skip)` and doesn't fail isn't recorded at all: no firing, no
seq. Use it in a timer that polls, so that finding nothing doesn't wake `theater-repl wait`
or push real news out of the buffer.

`(handles)` lists what the session holds open, as `(kind id)`: `timer`, `listener`,
`connection`, `socket` (udp), `process`, `channel`, `monitor`, `link` and
`subscription` (`(subscribe-spawns)`). The open and close verbs keep it current, and
so do the `on-close`/`on-exit`/`on-channel-close` events and a monitored actor's end.

An evaluation or handler call that fails (the step limit or any other error)
releases every one of these that it opened and still holds, so a handler that
keeps failing cannot pile them up. A `define` doesn't keep one: after
`(define c (tcp-connect …)) (car 1)` in one source, `c` is closed. What it closed or
transferred, and what was open before it, are untouched; so is a connection a peer
opened. A timer that must outlive a failure is one that an earlier evaluation or
event set. Compiled modules open none of these themselves, and one that fails fails
the evaluation that called it, so the rule is the same. A trap ends the actor, and
Theater then releases all it held. Actors and containers it started have lives of
their own, and stay (`(stop-actor id)`, `(podman-rm name force)`); so does a
`(chain-watch id)`, which is the daemon's, for every session.

`(memory-stats)`
returns `(("heap-bytes" n) ("heap-pages" n) ("bindings" n) ("modules" n)
("types" n) ("macros" n) ("events" n) ("events-dropped" n) ("handles" n)
("event-seq" n) ("cursors" n))`; `heap-bytes` is the allocator's live bytes
(allocated and not yet freed),
`heap-pages` is the memory's size in 64 KiB pages (memory never shrinks, so
this is the high-water mark), and
`events-dropped` counts every firing the limit has dropped.

From the shell, **`theater-repl read <id>`** reads the firings (`--full` for the
lists), **`follow <id>`** streams them, and **`wait <id>`** blocks for the next:

```sh
theater-repl eval $id '(define on-tick (lambda (n) (string-append "fired: " n)))'
theater-repl eval $id '(set-interval "beat" 1000)'
theater-repl follow $id        # on-tick: fired: beat … (Ctrl-C to stop)
```

Redefine a handler any time to change behavior mid-stream. Triggers wired today:
`on-tick` (timer), `on-spawn` (after `(subscribe-spawns)`), `on-message` (after
`(msg-register)`), `on-actor-event` (after `(monitor id)`), `on-output` / `on-exit` (after `(process-set-active id "active")`), `on-process-transfer`, and `on-connection` / `on-data` / `on-close` (after
`(tcp-listen)` — see the TCP footnote).

## Extending — add a host verb

The bridge (`interpreter/rpc.wisp`) is uniform, so adding a verb is small:

1. `(import <iface> <fn> (params) ret)` — declare the import with its **real** typed
   signature (so the interface hash matches Theater). Named result types
   (records/variants) are declared as Wisp `(record …)`/`(variant …)` matching the
   peer's pact; the compiler registers them so hashes resolve structurally.
2. An `apply-*` verb: `(unmarshal (raw-invoke "<iface>" "<fn>" (arg-tuple args)))`.
   `arg-tuple` marshals a positional tuple; a single string arg marshals bare; a
   `list<u8>` arg is built from a string via `str->bytes` / `str-bytes-tuple`; a
   record arg via `marshal-record`.
   Check the argument count before any `(list-get args i)`: `list-get` has no
   bounds check, and `i32.and`/`i32.or` evaluate both sides, so guard an optional
   argument with `(if (i32.ge_s n 3) (check (list-get args 2)) 0)`, not
   `(i32.and (i32.ge_s n 3) (check (list-get args 2)))` (ticket 0050).
3. One clause each in `host-builtin?` (`host-names.wisp`) and `apply-host-verb` (flat `cond`), the verb
   in `(help)` and in the table above (`wisp/compiler/tests/host_verb_docs.rs` checks the table).
4. Register the interface's handler once in `theater-repl/src/lib.rs` (real Theater
   deployments enable handlers via the manifest instead), and stub it in
   `wisp/compiler/tests/interpreter_engine.rs` (the packr preflight has no wildcard trap).

For an inbound trigger: add an `export` in `actor-main.wisp` for the callback
(`handle-*`) that calls `(dispatch-event "on-…" <event>)` — the arg is a bare value
for single-arg callbacks, or the raw `any` unmarshalled to a `(sequence …)` for
Tuple-wrapped ones.

`unmarshal` trusts nothing in the bytes, so it is also safe on a stranger's
`(unmarshal bytes)`. Every read is checked against the buffer, a child index
against the node count, and nesting against a depth limit of 256 (nodes and type
tags). A node may be used only once (Pack and `marshal` write trees). Bad bytes
give `(err "unmarshal: …")`. See `decode-cgrf` in `interpreter/marshal.wisp` and
`theater-repl/tests/bad_input.rs`.

## The actor ABI and `wisp-source`

`actor-main.wisp` exports:

- `theater:simple/actor.init(state) -> result<tuple<option<list<u8>>>, string>` —
  lifecycle entry; a fresh module is an empty session, so init is not a reset.
- `theater:simple/wisp.evaluate(source: string) -> string` — source in, printed
  value (or an `error:` diagnostic) out.
- `theater:simple/wisp.evaluate-data(source: string) -> evaluation` — the same, as a record:
  `text`, `failed`, the value's `type`, and an error's `file`, `line`, `column`, `function`
  and `module` (`""` or 0 for what isn't known).
- inbound callbacks: `theater:simple/timer.handle-tick`,
  `runtime-handlers.handle-actor-spawn`, `message-server-client.handle-send`.

The evaluator imports a custom `wisp-source` interface (see `source.pact`) for
relative `(include …)`:

```
resolve-path: func(base: string, path: string) -> result<string, string>
read-source:  func(path: string) -> result<string, string>
```

Stock `theater spawn` doesn't provide it; the embedding host (here `theater-repl/`)
registers it and builds the bundle from `sources.json`. Definitions persist in the
session's Wasm heap until they are redefined or the actor stops. The heap is reference
counted: a value is freed when nothing holds it any more, though wasm memory never
shrinks. The Theater revision and Packr version are pinned in `theater-repl/Cargo.toml`.

| File | Purpose |
| --- | --- |
| `actor.wisp` | The actor: includes the evaluator, declares ABI + inbound callbacks |
| `actor.wasm` | Compiled actor, generated and not in git (interface-qualified exports + CGRF metadata) |
| `manifest.toml` | Manifest; grants the `runtime` control capability |
| `granite-crypto.wasm`, `granite-crypto.toml` | granite-crypto, composed into the actor (hashing, HMAC, verification, scrypt, VAPID's token), and its pinned release |
| `source.pact` / `sources.json` | The `wisp-source` host interface + example bundle |
| `theater-repl/` | The local Theater runtime + socket server that hosts the REPL |
