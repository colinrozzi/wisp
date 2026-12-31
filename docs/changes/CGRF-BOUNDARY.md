# CGRF at a package's boundary: validate, then decode

An exported Granite function receives its arguments as one CGRF v3 buffer, and
the glue codegen.rs generates decodes it by the declared parameter types. Until
2026-12-06 that glue trusted the input completely. Probing every export type
with wrongly typed and malformed input (tests/contract_boundary.rs; ticket
a3fce7c623e8) showed:

- a value of another type decoded as something else: a string passed to an s32
  parameter gave 1, a list gave 258;
- the magic, version and length were never read: an empty buffer decoded as 0;
- lengths were trusted: a truncated string came back with bytes from beyond
  the input, from the rest of guest memory;
- some inputs trapped;
- a single `bool`, `u8`, `u16` or `u32` parameter always decoded as 0.

## What happens now

`src/compiler/cgrf_validate.rs`. Every export with parameters runs a
generated validator before decoding, and answers -1 (the ABI's error status)
unless the input is:

- **well-formed:** magic `CGRF`, version 3, at least one node and at most
  2^22, and every node header and payload inside the input with nothing
  after the last node;
- **a tree:** every node reached from the root exactly once, none left over.
  This rules out cycles and shared nodes, and keeps validation linear. The
  node order is free, as it is for Pack's decoder. Pack's encoder writes
  children first. Granite's writes the root first, and Granite modules call
  each other's exports with it;
- **of the declared type all the way down:** node kinds, payload sizes,
  embedded type tags, a record's field count, a variant's tag and payload
  count, `(list u8)`/`(list s32)`/... as Pack's packed arrays, strings as
  UTF-8. Names (record, variant, field, case) must be UTF-8 but aren't
  compared: the decoders go by position and tag. Nesting stops at 512, which
  only recursive variants can reach;
- a single argument may come bare or as a one-element tuple, as before.

With the -1 it writes an error text to the out slots, as Pack's ABI asks of a
call that fails (`$__cgrf_refuse`). Without one the host read the last call's
result there, already freed, as the text, and freed it again (ticket
t-27596c3cdfd0; tests/refused_input.rs). The text is static data, so there is
nothing to free.

Then **every read the decoder makes is checked** against the input
(`checked_reads`): each load in an export's decode section calls a helper that
refuses an address outside the input. That way a validator bug can't turn back
into a read past it. `test_decode_sections_have_only_checked_reads` fails if
new decode code adds an unchecked load.

**Import results** (values the host returns into a Granite module) get the
checked reads, and a read outside the result buffer traps
(`$__granite_bad_host_value`). They aren't type-validated: the host is trusted,
its interfaces are hash-checked against the module's imports at load, and a
typed import has no error to return.

## Which types cross

Every type has a codec in both directions, or is refused when compiling
(`codec_levels` in cgrf_validate.rs):

- **Variants** encode and decode through one function each
  (`src/compiler/cgrf_variant.rs`), so a variant may contain itself. The rest of
  the codec is generated in line, unrolled over the type.
- **Lists of fixed-width elements** (`bool` and every numeric type) are Pack's
  packed arrays; Pack refuses them as List nodes.
- **Refused:** a type nested past 128 levels; a record that contains itself other
  than through a variant; a resource or capability; an `any` inside another type
  or among several parameters. An import with such a type is refused only if it
  is called by name: `raw-invoke` passes CGRF as it is, and the declaration still
  goes into the metadata.

## Tested

`cargo test --test export_types`: each type, bare and inside a list, option, result
and tuple, goes in and comes back through an export, on the debug heap.

`cargo test --test contract_boundary`:

- every export refuses every other type's value and every truncation, bad
  header, payload-length change, cycle, shared node and stray node;
- valid values round-trip, in either node order;
- a seeded fuzzer (`FUZZ_SEED`, `FUZZ_CASES`) checks random and mutated
  inputs against Pack's decoder as the oracle. An accepted input must be one
  Pack reads as a value of the declared type, and the answer must be that
  value. Anything else must be -1, and nothing may trap. Run locally with
  three seeds at 20,000 cases per export (2026-12-06).

Cost: a one-export package is 6.5 KB; the interpreter actor grew about 4 KB.

## Not covered here

- **The host checking a call against the callee's types.** Theater's rpc
  handler passes the caller's `Value` to the callee unchecked
  (theater-handler-rpc lib.rs; packr-core `call_with_value` encodes whatever
  it is given). A host-side check against the callee's pact would be a second
  layer, a theater change.
