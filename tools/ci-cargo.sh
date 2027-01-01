#!/usr/bin/env bash
# Run a cargo command in CI, with the dependencies already compiled:
#
#   nix develop .#ci -c tools/ci-cargo.sh test --workspace
#
# The first call puts what the shell has in target/, so cargo compiles only this repo's crates. It
# is for CI's fresh checkout; to work here, use cargo.
set -euo pipefail
cd "$(dirname "$0")/../${CI_DIR:-.}"
[ -n "${CI_DEPS:-}" ] || { echo "ci-cargo: run it in nix develop .#ci" >&2; exit 1; }

if [ ! -e target/ci.toml ]; then
    [ ! -e target ] || { echo "ci-cargo: there's a target/ already" >&2; exit 1; }
    mkdir target
    zstd -dc "$CI_DEPS/target.tar.zst" | tar -C target -x
    # Where cargo finds the dependencies' sources. An argument, not in CARGO_HOME, so that a cargo
    # run by a test (for a fixture with its own Cargo.lock) downloads its own as ever.
    cp "$CI_DEPS/config.toml" target/ci.toml
fi

export CARGO_TERM_COLOR=never
cargo "$1" --config target/ci.toml "${@:2}" 2>&1 | tee target/ci-log

# This repo's crates are printed with their path. Another one compiled here is missing in the shell
# (its commands in flake.nix have to match CI's), which would otherwise only show as a slow run.
again=$(sed '/^ *Finished/q' target/ci-log | grep -E '^ *(Compiling|Checking) ' | grep -v '(/' || true)
[ -z "$again" ] || { printf '::error::compiled here, though the shell should have them:\n%s\n' "$again" >&2; exit 1; }
