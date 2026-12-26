# Repository Guidelines

**Read [CLAUDE.md](CLAUDE.md) first.** It is the one guide to this repo for every
agent, not only Claude: what Granite and Wisp are, the layout, the commands, the
compiler's stages, testing and coding style. Where this file and CLAUDE.md differ,
CLAUDE.md is right. This file holds only what CLAUDE.md doesn't say.

- **[PRINCIPLES.md](PRINCIPLES.md)** holds the decisions that shape Granite and Wisp, with
  the reason for each. Judge a change by it, and add to it when a change makes a new one.
- Work inside `nix develop`: it supplies Rust and the native build dependencies.
- Pull requests, CI, releases and generated files: [CONTRIBUTING.md](CONTRIBUTING.md).
- Keep scratch build products under `target/` (an explicit out-stem such as
  `target/prog`).
- `tests/fixtures/` holds intentional WAT/WIT snapshots: keep them when cleaning up
  generated files.
- In a pull request, name the compiler surface affected, any new commands or
  fixtures, and how it was checked. When codegen changes, include a sample diff of
  the generated WAT. Link the ticket or issue.
- Don't disturb uncommitted work that isn't yours.
