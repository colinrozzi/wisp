# Angle brackets for types

**Status: accepted (Colin, 2026-12-25), and both readers have it** (ticket t-0d8c29): see
[Types](../../README.md#types) in the README. `std/`, the docs and the examples are written this
way (ticket t-a039cc). `wisp/` is still to be converted, and the self-hosted compiler in
`examples/` keeps the lists: it compiles itself, and its reader has no `<>`. The Wisp REPL
and error messages still print types as lists. The rest of this page is the proposal as it
was decided.

Write a type that takes arguments as `list<value>` instead of `(list value)`, so
parentheses in a signature stop looking like calls.

```lisp
; today
(fn map ((f : (-> T T)) (xs : (list T))) : (list T)
  (where T)
  (map-go f xs (i32.const 0) (list-new T)))

; proposed
(fn map<T> ((f : fn<T -> T>) (xs : list<T>)) : list<T>
  (map-go f xs (i32.const 0) (list-new T)))
```

## The files, side by side

[Open the split diff](https://github.com/colinrozzi/wisp/commit/c67da27406c352424a2dcb74493bbf47d41b080e?diff=split):
today on the left, proposed on the right.

| File | Why this one | Lines changed | `(` before | `(` after |
|---|---|---|---|---|
| [list.wisp](type-syntax/list.wisp) (from `std/`) | generics and function types | 25 of 87 | 163 | 123 |
| [host-filesystem.wisp](type-syntax/host-filesystem.wisp) (from `wisp/interpreter/`) | imports with nested types | 27 of 100 | 353 | 321 |
| [types.wisp](type-syntax/types.wisp) (from `wisp/interpreter/`) | ordinary code, mostly logic | 11 of 116 | 369 | 347 |

(Parentheses are counted outside comment lines.)

## Recommendation: yes, but expect a modest gain

- **Generic code gets clearly better.** `list.wisp` loses a quarter of its
  parentheses and all nine bare `(where T)` lines.
- **Ordinary code changes little.** In `std/`, `wisp/interpreter/` and
  `wisp/actor/`, 1,109 of 4,077 type annotations (27%) take arguments. The rest are
  plain names like `(pos s32)`, and `<>` leaves them as they are.
- **We already write it this way elsewhere.** `.pact` files and the signatures
  `granite run` prints say `list<u8>`, and so do many comments in `rpc.wisp`.

If the rewritten `types.wisp` is still hard to read, the parentheses around each
parameter are the likely reason. Dropping those would be a separate proposal:

```lisp
; today
(fn check-arguments ((types (list value)) (args (list value)) (index s32)) value

; this proposal
(fn check-arguments ((types list<value>) (args list<value>) (index s32)) value

; a possible next step, not proposed here
(fn check-arguments (types: list<value> args: list<value> index: s32) value
```

## The syntax

| Today | Proposed |
|---|---|
| `(list value)` | `list<value>` |
| `(result (list u8) string)` | `result<list<u8> string>` |
| `(lin file)`, `(borrow Console)` | `lin<file>`, `borrow<Console>` |
| `(-> T T s32)` | `fn<T T -> s32>` |
| `(variant (box T) ...)` | `(variant box<T> ...)` |
| `(trait (Add T) ...)`, `(instance (Add s32) ...)` | `(trait Add<T> ...)`, `(instance Add<s32> ...)` |
| `(fn length (...) : s32 (where T) body)` | `(fn length<T> (...) : s32 body)` |
| `(fn sum (...) : T (where (Add T) (Zero T)) body)` | `(fn sum<T> (...) : T (where Add<T> Zero<T>) body)` |

- **Spaces separate the arguments, not commas.** A comma already means unquote.
- **Constraints stay in `where`.** Rust's `T: Add` has no room for a trait over two
  types, such as `(Convert T U)`.
- **Plain types and expressions don't change:** `s32`, `value`, `(list-new T)`.

## How it would work

The reader turns `name<a b>` into the list `(name a b)`, and `fn<a -> b>` into
`(-> a b)`. Macros and the type checker keep seeing the lists they see now, and the
old spelling keeps working, so files can move one at a time.

- `<` opens a type only when it directly follows a name. `(< a b)`, `<=` and
  `list->vector` read as before.
- Inside `<...>`, `>` closes, except in a standalone `->`.
- `fn length<T>` reads as `(fn (length T) ...)`. That form is new, so the lowering
  stage has to learn it. The other forms in the table already exist as lists.
  (*As built,* the reader puts `T` in the `where` clause instead, so lowering didn't
  change.)

## What it costs

- **Names can't contain `<` after the first character.** That rules out Scheme-style
  names such as `string<?`. No symbol in the repo's 182 `.wisp` files has one.
- **Editors won't match `<>` as brackets** in Lisp modes without extra setup, so
  structural editing gets worse around types.
- **There are two spellings** until every file moves, and macro authors still have to
  know the list form underneath.
- **There is more than one reader to change:** Granite's (`src/compiler/tokenizer.rs`
  and `parser.rs`) and Wisp's (`wisp/interpreter/reader.wisp`), since the two share a
  type syntax. The self-hosted compiler in `examples/` has its own too.

## If yes

1. Teach both readers the new form, and lowering `fn name<T>`, with tests that both
   spellings compile to the same thing.
2. Print types this way in Granite's and Wisp's error messages.
3. Convert `std/` and `wisp/` with a script, and update the docs.

## How the rewrites were checked

A throwaway reader for the rules above read each rewritten file back into lists. The
result matched the original file's forms exactly, with `fn name<T>` put back into its
`where` form. No compiler has run the new syntax.
