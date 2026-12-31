#!/usr/bin/env bash
# Build the wisp-repl actor: actor.wasm beside the manifest, for `--actor-dir` and
# `set-default`. It is generated and not in git. theater-repl's build.rs makes it: it
# compiles actor.wisp and composes granite-crypto in (0305), which a plain
# `granite compile` doesn't, so this builds theater-repl (wasm-merge on PATH: nix develop).
# Rebuild after editing actor.wisp, actor-main.wisp or any included evaluator source (interpreter/*.wisp).
set -euo pipefail
here="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
root="$(cd "$here/../.." && pwd)"
cd "$root"
# The interpreter relies on reference counting's value-semantics list-push (its
# environments are shared, not copied), so the actor is always built with RC.
if [ "${GRANITE_RC:-1}" = "0" ]; then
  echo "build.sh: the Wisp interpreter needs reference counting; unset GRANITE_RC=0" >&2
  exit 1
fi
cargo build -q --manifest-path wisp/actor/theater-repl/Cargo.toml
echo "built wisp/actor/actor.wasm"
