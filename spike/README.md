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
