# A ticket viewer

[ntwk-tickets](https://github.com/colinrozzi/ntwk-tickets)' projects and tickets as web pages: the
projects, a project's tickets by status and its members (the creator and the managers named as such), and a
ticket with its parts, links, comments and what else happened to it. It only reads.

It is an ntwk app, as ntwk-tickets itself is: an actor that spawns an ntwk node and a `tickets-core` of
its own, syncs them with a core that is already up (a keeper's, or `ntwk-tickets keep`), and asks that
core for the state machines. So the rules of who may write what stay ntwk-tickets' own.

| file | |
|---|---|
| `pages.wisp` | records in, HTML out; no host verbs, so it can be tried at the REPL by itself, and compiled |
| `core.wisp` | the node and the core: starting them, and asking the core what it has |
| `viewer.wisp` | requests to pages, over `std/http` |
| `start.wisp`, `manifest.toml` | what it starts with, and everything it may reach |

## Run it

It needs `tickets-core.wasm` and `ntwk-node.wasm` from ntwk-tickets, its #4 (a project is one ntwk) or
later: `nix build .#app` there, or, once a keeper of tickets runs that, the ones it has in
`~/.local/share/keeper/packages/tickets`. And it needs a daemon of its own, as the daemon has to be given
your ntwk keys:

```sh
mkdir -p ~/.local/share/tickets-viewer && cd ~/.local/share/tickets-viewer && mkdir -p home
W=<this repo>/wisp/examples
sed "s|HOME|$PWD/home|; s|PACKAGES|$(realpath ~/.local/share/keeper/packages/tickets)|" $W/tickets/manifest.toml > manifest.toml
theater-repl bundle tickets-viewer $W tickets/{start,viewer,core,pages}.wisp \
  --manifest manifest.toml --compile tickets/pages.wisp
cat > config.toml <<END
[filesystem]
root = "$PWD"
[keys]
dir = "$HOME/.local/share/ntwk/keys"
[[service]]
name = "tickets"
manifest = "$PWD/manifest.toml"
END
theater-repl -p 7811 --config config.toml serve
```

Then open http://127.0.0.1:7810/. In `manifest.toml`, `listen` is where it serves and `peer` the core it
syncs with (`127.0.0.1:7802`; `$NTWK_PEERS/tickets` lists the ones that are up). Its core signs in to
the peer as you, with the key `ntwk-me`; nothing here writes an event with it. **There is no login:**
whoever can reach the address can read every ticket, so keep it on 127.0.0.1. Its core signs
with your key, so it takes calls from the viewer only.

When its node or core ends, so does the viewer, and the daemon starts all three again. With no peer up it
still serves, from what its node has kept (nothing, the first time), and tries the peer again every 5 seconds.

If you ran it before ntwk-tickets #4, give it a new `home`: the new node refuses a store the old one wrote.
Nothing is lost with the old one, a copy that was synced. A ticket keeps its old id as another name, so
`/t/t-<old id>` still finds it; a project doesn't, so its address is new.

## Work on it

`theater-repl new` a session from a manifest with `package = "built-in"` and this one's handlers (a
plain session won't do: its core couldn't call its node), with these files and the daemon's root in
one place, and

```lisp
(require viewer "tickets/viewer.wisp")
(viewer-start "127.0.0.1:7810" "<packages>" "<the daemon's root, a full path>" (list "127.0.0.1:7802"))
```

A page alone needs none of that: see the top of `pages.wisp`.
`wisp/actor/legacy-host/tests/ticket_viewer.rs` runs the bundle over a stand-in for the core.

## Not here

- ntwk-agents' state machines.
- Pages that change by themselves, and writing.
- When things happened: the events have an order, not a time.
