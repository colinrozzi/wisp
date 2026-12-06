# Crypto spike (experiment 0305, ticket 0fd48c76eb82)

Is compiled Granite fast enough for the crypto library (doc/wisp-packages section 1)? Measured
12-06 on the desktop, wasmtime via `granite run-module` (includes module compile; per-op cost is
the difference between the two counts).

| What | Check | Cost |
|------|-------|------|
| Field multiplication mod 2^255-19 (`fe.wisp`: ref10 limbs, 10 x 26/25 bits, signed 64-bit products, two carry passes) | Limbs equal a Python run of the same algorithm, and the value is x*y mod p | 0.147 s / 100k, 1.443 s / 1M: **~1.4 us** |
| sha256 compression, one 64-byte block (`sha.wisp`) | FIPS 180-4 "abc": words 0 and 7 are ba7816bf and f20015ad | 0.154 s / 100k, 1.136 s / 1M: **~1.1 us** |

**Estimates:**
- **sha256 of a ~500-byte event** (8 blocks): ~9 us. Interpreted Wisp: ~0.1 s.
- **ed25519 verify:** ~4,000 field multiplications (two scalar multiplications of ~255 doublings plus additions, point decompression, one inversion), so **~6 ms**. Interpreted Wisp: 5 to 10 s.

Both are under the go thresholds (verify < 10 ms, an event's sha256 < 1 ms), and this is plain
code: lists with `list-get`/`list-set!` and tail-recursive loops. Unrolling the limb arithmetic
and keeping it in locals or raw memory would be several times faster still.

**Granite gaps found:** none blocking. It has every i32/i64 op the algorithms need (`i64.mul`,
`i64.shr_s`, `i32.rotr`, `i32.wrap_i64`, `i64.extend_i32_s`); loops are tail calls; lists of
s32/s64 work. Nothing secret is computed in wasm under the design (signing and secret randomness
stay in the key handler), so constant-time code isn't needed in the library; verify and hashing
are on public data.

Build and run:

    cargo run -- compile spike/fe.wisp spike/out/fe && target/debug/granite run-module spike/out/fe.wasm mul-1m
    cargo run -- compile spike/sha.wisp spike/out/sha && target/debug/granite run-module spike/out/sha.wasm abc-w0

## The Rust-crates route (colin, 12-06): audited crates linked through Pack composition

Same question, the other way: instead of writing crypto in Granite, link RustCrypto's
`sha2` and `ed25519-dalek` into a Granite module with Pack's `compose`, calls crossing by
the Graph ABI.

- `rust-crypto/`: a no_std packr-guest component exporting `wisp:crypto/core.sha256-hex`
  and `wisp:crypto/core.verify` (strings, hex): 270 KB of wasm (opt-level 3, LTO).
- `consumer.wisp`: a Granite module importing them, with vector checks and benchmarks.
- `composer/`: calls `pack::compose::compose` with the consumer as entry and two links.
  The composite is one multi-memory wasm (257 KB): each side keeps its own memory, and a
  generated shim copies the CGRF bytes across.

| Check (through the composite) | Result |
|---|---|
| sha256("abc"), FIPS 180-4 | correct |
| ed25519 RFC 8032 7.1 test 1, and the same signature with one bit changed | verifies; refused |

| Timing (`granite run-module`, difference of two counts) | Per call |
|---|---|
| sha256-hex of a ~500-byte event, across the boundary both ways | ~11 us |
| ed25519 verify | **~173 us** (vs ~6 ms estimated for Granite-written code) |

**What Pack lacks, found here:** `compose` runs `wasm-merge` with only
`--enable-multimemory`, so a Granite module (bulk-memory `memory.copy`, tail calls) fails
validation. Passing `--all-features` (here through a wrapper on PATH) fixes it: a one-line
packr change. Theater runs composites: packr-wasmtime enables multi-memory.

**So the library can be a thin wrapper over audited crates:** the crates do the math, Pack
links them in, and Granite (or Wisp built-ins) calls them through ordinary pact imports.

Build and run:

    (cd spike/rust-crypto && cargo build --release --target wasm32-unknown-unknown)
    cargo run -- compile spike/consumer.wisp spike/out/consumer
    (cd spike/composer && cargo build --release)
    PATH=<wasm-merge wrapper adding --all-features>:$PATH spike/composer/target/release/spike-composer \
      spike/out/consumer.wasm spike/rust-crypto/target/wasm32-unknown-unknown/release/crypto_provider.wasm spike/out/composed.wasm
    target/debug/granite run-module spike/out/composed.wasm check-verify
