# Interpreted Wisp

A small Lisp interpreter written in Wisp. The Rust compiler builds the evaluator
once; one Wasm instance then reads and evaluates every input, retaining its own
environment and closures. Rust supplies the local terminal/ABI adapter and file I/O.
It is not a Theater host: a verb that needs one (`log`, `now`, `fs-read`, ...) answers
`(err ...)` here and works in a `theater-repl` session.

From the repository root, inside `nix develop`:

```sh
cargo run --manifest-path wisp/compiler/Cargo.toml --example interpreter
# Or load an existing source file into the session first:
cargo run --manifest-path wisp/compiler/Cargo.toml --example interpreter -- examples/factorial-test.wisp
# wisp> (factorial 6)
# 720
```

```lisp
(define make-adder (lambda (x) (lambda (y) (+ x y))))
(define add-two (make-adder 2))
(add-two 40)                          ; 42
(let (x 1000) (add-two 40))            ; 42: lexical capture
(define fact (lambda (n) (if (= n 0) 1 (* n (fact (- n 1))))))
(fact 6)                             ; 720
(/ 1 0)                              ; error: division by zero
(add-two 40)                          ; 42: session still works
```

Enter one input per line; an input can contain several expressions. A `lambda`
or `let` body may hold several forms: they run in order and the last gives the
value (an implicit `begin`). `:quit`, `:q`, or EOF exits. Piped input
works too. The reader itself accepts multiline source through `evaluate`.

The initial language has s32/s64 integers, f32/f64 floats, strings, symbols, lists, closures,
u8 bytes, unit, named records and variants, typed lists, options, results, tuples,
and built-in functions.

A byte list (`list<u8>`) has two representations that behave the same: a typed
list of `u8` values (what `list-push` onto `(list-new u8)` builds), and **packed
bytes**, one `[len][data]` buffer in the layout of a string (values.wisp
`bytes`). Packed bytes are what a host byte array decodes to (`fs-read`, tcp
data, message payloads), what `string->bytes` and `marshal` return, and what
marshals back out as one CGRF Array node in a single copy. Every list primitive,
`equal?` (across the two forms), map keys, the printer and type checks treat
them alike; `list-push` and `list->vector` unpack. `(bytes-slice data start end)` and
`(bytes-concat parts)`, `parts` a list of `list<u8>`, cut and join bytes without unpacking
them: bounds out of range, or a part that isn't bytes, is an error. A boxed value per byte cost
about 47 times the data in wasm memory, kept for the session's life (ticket 0157,
tests/daemon.rs `packed_bytes_behave_like_a_typed_list_of_u8`). `fs-read-text`
reads a file straight into a string, with no byte list at all.
Forms include `define`, `lambda`,
`let`, `if`, `begin`, `quote` (also `'`), typed `fn`, `record`, `variant`, `match`,
`global`, `global.get`, `global.set`, `include`, `trait`, `instance`, `derive`, `defmacro`, `define-syntax`, `quasiquote`, and
`export`. Both `(x s32)` and
`(x : s32)` parameter/field declarations work.
`(define (f x y) body ...)` is short for `(define f (lambda (x y) body ...))`.
`let` supports `(let (name expression) body ...)` and `(let (name : type expression) body ...)`,
and several bindings of either kind at once: `(let ((x 1) (y : s64 2)) body ...)`. Their
expressions are evaluated outside the `let`, as in Scheme, so none sees another's name.
Arithmetic/comparisons `+`, `-`, `*`, `/`, `=`, `<`, `>`, `<=`, `>=` take two numbers of the same
type (s32, s64, f32, f64, or the unsigned u64, u32, u16 and u8,
which compare unsigned and wrap at their width). `+`, `-`, `*` and `/` also take more
than two, working from the left: `(- 10 1 2)` is 7. `#t` and `#f` read as `true` and `false`. `list`
takes any number of values, with `cons`, `car`, and `cdr` for list operations.
A name Lisp users expect but Wisp lacks (`print`, `set!`, `let*`, ...), or one from the
standard library that isn't required yet (`map`, `split`, ...), gets an "unbound symbol"
error that says what to write. A session gives the error when the name is evaluated; a module
compiled with `bundle --compile` is refused for it, even in code that would never run.
An error raised inside a function ends with that function and its module:
`error: car/cdr expects a list (in boom, module main)`. A `lambda` made inside a function
counts as part of it, and one no `define` named is `a lambda`. A wrong argument (a count, a type
or a contract) is the calling function's error. An error inside a compiled module names the
provided function that was called. One raised at top level names no function; when it
stops a `require`, the message says which module and form it came from.
`(error msg)` raises one. Host verbs give some errors as a string and some as a variant;
`(error-text e)` is either as text, `"spawn-failed: bad-manifest: ..."` for a variant, so
that one helper can say what was being done:

```lisp
(define need (lambda (doing r)
  (match r ((ok v) v) ((err e) (error (string-append doing ": " (error-text e)))))))
```

Zero and the empty Lisp list (`nil` or `'()`) are false; other values are true,
including typed lists and option/result values.
Integer arithmetic wraps at the operand width except division errors, which produce diagnostics.
The compiler's `i32` and `i64` constants, arithmetic, bitwise, shift/rotate, and comparison
operations are available. Comparisons return s32. String operations are `string-len`, `string-ref`,
`string-append` (any number of strings; none gives `""`), `string=?`, `substring`, and
`(string-index s byte-or-string [from])`, the position of the next match or -1, which costs
one evaluation step at any length; positions and lengths count bytes.
Five more are native byte scans, one evaluation step each, for text that would
otherwise be walked a byte at a time in Wisp (ticket 0131):

- `(utf8-length s)` counts code points, `(utf8-offset s k)` is the byte where code
  point `k` starts (`k` from 0 to the length; the length gives `(string-len s)`), and
  `(utf8-substring s from to)` takes code points `from` up to `to`. A code point
  starts at byte 0 and at every byte that is not a continuation byte (`10xxxxxx`);
  ill-formed bytes never fail, they join the code point before them.
- `(string->s32 s)` is `(some n)` when `s` is an optional `-` and one or more
  decimal digits that fit an s32, and `(none)` for anything else (`""`, `"+1"`,
  `" 1"`, `"1a"`, out of range). `string->number` in `std/str` is the lax one.
- `(hex? s)` is 1 when `s` is one or more lowercase hex digits (`0-9a-f`, as
  `sha256` prints them), else 0.

A string literal is written in double quotes and accepts these escapes:

| Escape | Byte |
|--------|------|
| `\n` | newline (10) |
| `\t` | tab (9) |
| `\r` | carriage return (13) |
| `\e` | escape, ESC (27) |
| `\0` | NUL (0) |
| `\xHH` | the byte `HH`: exactly two hex digits, either case (`\x1b`, `\xFF`) |
| `\"` | double quote |
| `\\` | backslash |

Each escape is one byte, so `(string-len "\e[1m")` is 4. Any other escape, or
`\x` without two hex digits, is a reader error. The printer writes control
bytes back as escapes (`"\e[0m"`, `"\x01"`), so printed strings read back
unchanged. `\xHH` can make bytes that are not valid UTF-8; `string->bytes`
shows them exactly.

Text full of quotes or backslashes (TOML, HTML, JSON, Wisp) goes in a raw string,
`#"..."#`. It is everything between `#"` and the first `"#`, exactly: quotes, backslashes and
newlines, with no escapes.

```lisp
(spawn-actor #"inline:
name = "greeter"
version = "0.1.0"
package = "built-in"
[[handler]]
type = "runtime"
"#)
```

For text that itself contains `"#`, open and close with more `#`, as many at both ends:
`##"<a href="#top">"##`. A raw string is an ordinary string once read, so it prints as one
(`#"a "b""#` prints `"a \"b\""`), and it is read the same in compiled Wisp.

Use an `s64` suffix for an explicit wide integer; the printer preserves that suffix.
Unsuffixed integers default to s32 and must fit its range. A literal can instead
adopt s64, f32, or f64 from a typed return, parameter, field, annotated let, cast, or instruction
operand. Expected types flow through `if` and `match` branches, `let` bodies, and
the final expression of `begin`. Stored and
quoted values keep their types; they do not implicitly widen. Use `(s64 expr)` or
`(expr : s64)` to convert an s32 value, and `(s32 expr)` to keep the low 32 bits of
an s64. `i64.extend_i32_s`, `i64.extend_i32_u`, and `i32.wrap_i64` are also available.

The unsigned types that host calls return and bytes are made of have casts too: `(u8 x)`,
`(u16 x)`, `(u32 x)` and `(u64 x)`, or `(x : u32)`, and literals: `5u8`, `5u16`, `5u32`,
`5u64`. An integer keeps its low bits; a literal must fit the type. A float truncates toward zero and must fit. `s32`, `s64`, `f32` and `f64`
cast them back.

```lisp
(/ (now) (u64 1000))                 ; the same as (/ (now) 1000u64)
(u32 -1s64)                          ; 4294967295u32
(u8 256)                             ; error: integer out of u8 range
(s64 (u32 -1s64))                    ; 4294967295s64
```

```lisp
(i64.add 4294967296 2)                ; 4294967298s64
(define wide 9223372036854775807s64)
(+ wide 1s64)                        ; -9223372036854775808s64
(i64.div_s -9223372036854775808 -1)    ; error: division overflow
(s32 4294967297s64)                   ; 1
```

Decimals default to f64; use `f32` or `f64` suffixes to select an explicit type.
Scientific notation works with a decimal point or a float suffix (`1.0e6`,
`1e6f32`). Float literals are read using exact integer arithmetic and rounded to
nearest, ties to even. As in the Rust compiler, f32 literals are parsed as f64
then demoted. A decimal f64 literal does not implicitly become f32 in a typed
context; use a suffix or cast. All scalar casts and the compiler's float arithmetic,
comparisons, promotion/demotion, and signed/unsigned conversion instructions work.

```lisp
(f32.add 1.5f32 2.25f32)             ; 3.75f32
(+ 0.1 0.2)                         ; 0.30000000000000004f64
(f64.div 1 0)                        ; inff64
(f64.div 0 0)                        ; nanf64
(s32 -2.75)                         ; -2
(s64 inff64)                        ; error: float-to-integer conversion out of range
```

Every unsigned type can be a declared one: a record's field, a parameter, a list's element.
A host's `u16` and `u32` arrive as `s32`, except in a record you have declared with that name
and those fields, where each has the type you declared:

```lisp
(record ticket (id string) (comments u32))
(ticket.comments (ticket "c0ffee" 2)) ; 2u32
```

`u8` values preserve their type in parameters, records, variants, lists, globals,
and generic functions. Unsuffixed literals adopt an expected `u8` type; byte lists
also accept stored s32 values in the range 0–255. Values outside that range are
diagnostics, with no list/global mutation. A byte prints as `#<u8 255>` (a display
form, not reader syntax; the literal is `255u8`). Wasm instructions expecting s32 accept byte operands,
matching the compiler; ordinary typed s32 parameters remain distinct.
`+`, `<`, `=` and the rest take two bytes, wrapping at 8 bits. A byte and another type is an
error, as for any two types: cast the byte with `(s32 b)`, or the number with `(u8 n)`.

```lisp
(define bytes (list-push (list-new u8) 255))
(list-get bytes 0)                   ; #<u8 255>
(i32.add (list-get bytes 0) 1)        ; 256
(define a (car (string->bytes "a")))  ; #<u8 97>
(+ (s32 a) 1)                        ; 98
(+ a (u8 1))                         ; #<u8 98>
(+ (u8 255) (u8 1))                  ; #<u8 0>
(fn finished () unit (tuple))
(finished)                          ; (tuple)
```

`unit` and `(tuple)` name the same type, including inside compound types. The
expression `(tuple)` constructs its sole value. It is distinct from Lisp `nil`
and can be stored in options, results, lists, records, and globals.

Floating-point operations preserve IEEE behavior, including subnormals, signed
zero, infinity, and NaN. Numeric zero is false; NaN is true. Conversion to an
integer truncates toward zero; NaN, infinity, and out-of-range conversions produce
recoverable diagnostics. The printer uses up to 9 significant digits for f32 and
17 for f64, with a type suffix: output reads back to the same numeric value and
preserves signed zero. This is not a shortest-decimal formatter (`0.1` may print
as `0.10000000000000001f64`). NaN sign and payload are not preserved by text I/O.
The evaluator, including decimal conversion, remains entirely in Wisp.

Typed functions check arguments and return values at runtime. Constructors check
field/payload types, field access checks record identity, and `match` checks cases
and binding counts against the declared variant, option, or result. Named types cannot currently be
redefined. Function bodies are checked as they execute; compile-time rejection of
invalid unexecuted branches and other static checks remain parity work.

```lisp
(record point (x s32) (y s32))
(fn sum-point ((p point)) s32 (i32.add (point.x p) (point.y p)))
(sum-point (point 20 22))              ; 42
(variant shape (circle s32) (rectangle s32 s32))
(match (rectangle 6 7) ((circle r) r) ((rectangle w h) (i32.mul w h))) ; 42
```

A part of a pattern can be a pattern itself, for a field that is a record, variant, option or
result. The arm is taken if it matches there too; if not, the next is tried. A pattern the
value's type has no case for is an error that names it, as is a wrong number of parts:

```lisp
(match (ok (point 20 22)) ((ok (point x y)) (i32.add x y)) ((err e) 0)) ; 42
(match (ok (none)) ((ok (some n)) n) ((ok (none)) 0))                   ; 0
(match (ok (point 20 22)) ((ok (point x)) x))
; error: wrong number of pattern bindings: (point x)
```

`_` takes any field and binds nothing, so a pattern can have several:

```lisp
(match (ok (point 20 22)) ((ok (point _ y)) y) ((err _) 0)) ; 22
(match (point 20 22) ((point _ _) 1))                       ; 1
```

Compiled Wisp has nested patterns and `_` too, and so has Granite's own `match`, meaning the same;
there these errors, and a value no arm is for, are found as it compiles.

A list made with `list` goes where a `list<T>` is declared, if every item is a `T`, and is a
`list<T>` from then on: `(team (list "x" "y"))` and `(team (list))` both make a
`(record team (members list<string>))`.
`call` does the same for a parameter that the other actor declares as a list: `(call core "f" (list "x"))`
and `(call core "f" (list))` both fit a `list<string>`.

A record a host call answers can be read by its fields, `(ticket.title t)`, at top level and in
every module, once the first one has arrived. It needs no declaration.

Compound type declarations can nest `list<T>`, `option<T>`, `result<T E>`,
and `tuple<T1 T2 ...>`, including named record/variant types. This is Granite's
[type syntax](../../README.md#types): the reader turns `list<T>` into the list
`(list T)`, which you can also write, and which is how a quoted type prints. Empty lists and
absent option/result branches retain their declared types. Tuple construction
infers each field's type; values can be passed, returned, and stored in other
containers. Like the compiler, `(tuple ...)` requires at least one element and
there is currently no tuple projection form.

```lisp
(define xs (list-new s64))
(list-push xs 4294967296)             ; #<list s64 (4294967296s64)>
(list-get xs 0)                      ; 4294967296s64
(list-len xs)                        ; 1
(some s32 42)                        ; (some 42)
(some 42)                            ; (some 42)
(none list<s32>)                     ; (none)
(err s32 string "oops")              ; (err "oops")
(ok 1)                               ; (ok 1)
(err "oops")                         ; (err "oops")
(match (ok 1) ((ok v) v) ((err e) e)) ; 1
(match (some s32 42) ((some n) n) ((none) 0)) ; 42
(tuple 42 "x" (none s32))             ; (tuple 42 "x" (none))
```

Results and options print as `(ok <value>)`, `(err <value>)`, `(some <value>)` and
`(none)`. Their types are labels on the value that are checked but not printed. The
printed forms are also constructors, so a printed result whose payload reads back
does too, with inferred labels: `(ok v)`, `(err e)` and `(some v)` take the payload's
label from its value, and a side with no payload is labelled `(tuple)`, as in a host
result that does not declare that side. An untyped list is labelled with a tuple of
its element labels, and a closure or a symbol with `(tuple)`. So `(ok 1)` builds
the same value as `(ok s32 (tuple) 1)`. A function declared to return
`result<s32 string>` compares both labels, so it still needs the typed form,
`(ok s32 string 1)`; likewise `(none)` is not an `option<s32>`, and `(none s32)` is.
`ok`, `err`, `some` and `none` are forms, not functions: `(map ok xs)` does
not work; wrap them in a lambda.

`list-push` returns a list with the value added and leaves its argument unchanged, as
in Granite: other names, closures and containers holding the old list don't see the
new value, so use the result. The value is checked against the list's element type
first. To change a container in place, use a vector or a hash map (below).
`list-get` checks its s32 index and reports out-of-bounds access as a diagnostic.
The Lisp `list`/`cons`/`car`/`cdr` operations remain separate from typed lists.
Typed lists display as `#<list TYPE (...)>`; this is a display format, not source
syntax. Recursive printing stops at depth 64 with `#<depth-limit>`, so a vector or
map that holds itself can be printed.

## Vectors and hash maps

Vectors and hash maps are mutable containers with reference semantics, as in
Scheme: `(define b a)` shares one vector, and a verb ending in `!` changes it
for every holder. They are the O(1) structures that lists are not: a list is
immutable, and the evaluator's environment always holds a second reference, so
an update would copy it.

```lisp
(define v (vector 1 2 3))          ; #<vector (1 2 3)>
(vector-set! v 0 9)                ; 9, O(1)
(vector-ref v 0)                   ; 9, O(1)
(define m (hash-map "a" 1))        ; #<map (("a" 1))>
(map-set! m "b" 2)                 ; 2, O(1) on average
(map-get m "b")                    ; (some 2)
(map-get m "z")                    ; (none)
```

| verb | gives |
|---|---|
| `(vector a ...)`, `(make-vector n fill)`, `(list->vector xs)` | a new vector (from a copy of `xs`) |
| `(vector-ref v i)`, `(vector-length v)` | item `i` (an s32; an error out of range), the length |
| `(vector-set! v i x)`, `(vector-push! v x)` | `x` |
| `(vector-pop! v)` | the last item, removed (an error when empty) |
| `(vector->list v)`, `(vector-copy v)` | a copy as a Lisp list, a new vector |
| `(hash-map k v ...)` | a new map |
| `(map-get m k)` | `(some v)` or `(none)` |
| `(map-has? m k)`, `(map-delete! m k)` | 1 or 0 (`map-delete!`: whether it removed one) |
| `(map-set! m k v)` | `v` (adds the key, or replaces its value in place) |
| `(map-count m)` | the number of keys |
| `(map-keys m)`, `(map-values m)`, `(map->list m)` | Lisp lists, `map->list` of `(k v)` pairs |
| `(map-copy m)` | a new map |
| `(equal? a b)` | 1 when `a` and `b` have the same structure, else 0 |

- **Keys** are integers of every width, strings, symbols, bytes, booleans, and
  lists, tuples, options, records and variants of these. Each kind is
  distinct: `1` and `1s64` are two keys. A float, function, vector or map as a
  key is an error.
- **Order:** a map lists its entries in insertion order; replacing a value
  keeps its place, and a key removed and added again goes to the end.
- **`equal?`** needs numbers of the same type, compares vectors item by item
  and maps as sets of entries (in any order), and finds no two functions
  equal. A container that holds itself makes it an error (4096 levels).
- **Lists out are copies.** `vector->list`, `map-keys`, `map-values`,
  `map->list` and the copies never share a container's storage, and the
  constructors copy what they are given, so a list never changes after the
  fact.
- **Printing:** `#<vector (...)>` and `#<map ((k v) ...)>`, display forms like
  `#<u8 255>` (there are no literals), cut at 64 items as lists are.
- **Host calls and `marshal`:** a vector goes as the Lisp list of its items,
  and a map as the list of its `(k v)` pairs. Host results are never vectors
  or maps.
- **Memory:** a container is a heap value like any other: `define` keeps it
  across evaluations, and reference counting frees it when the last holder
  goes. A container that holds itself, directly or through a closure, is never
  freed.

Inside, a vector is a `list<value>` the container owns, changed with
Granite's in-place `list-set!`, `list-push!` and `list-truncate!`. A map
(`containers.wisp`) keeps its entries in insertion order in parallel lists and
finds them through an open-addressing table of entry indices, sized to a power
of two and rebuilt at 3/4 full; a removed entry keeps its place until removed
entries outnumber live ones and the map compacts.

Local bindings are lexical. Closures see current top-level definitions, so
recursive functions and top-level redefinition work. Each call extends a copy
of its captured environment. `define` is currently top-level only and publishes
its binding after the expression succeeds. A whole input is read before any
evaluation; successful preceding definitions remain if a later expression fails.

Explicit globals have their own namespace, separate from lexical variables and
`define`. Declarations are top-level, with a type, `mut` or `const`, and an integer
constant initializer. An optional colon before the type is accepted. Assignments
check the declared type and return the assigned value; immutable globals reject
assignment before evaluating its expression. Duplicate declarations are errors.

```lisp
(global $counter s32 mut 0)
(fn next () s32
  (global.set $counter (i32.add (global.get $counter) 1)))
(next)                              ; 1
(next)                              ; 2
(global $items list<s32> mut 0)
(global.set $items (list-new s32))
(global.set $items (list-push (global.get $items) 42)) ; #<list s32 (42)>
```

Numeric initializers convert to the declared scalar type. Other types accept only
the compiler's zero placeholder; reading one before assigning a typed value is a
diagnostic. Globals persist across inputs and are isolated between sessions.

Top-level `(include "path.wisp")` expands source before evaluation. File paths are
relative to the including file's directory; interactive includes start at the
host's working directory. Canonical paths are included once per input graph,
including cycles and aliases. Loading again reads and evaluates the files again;
there is no session-wide include cache. Every file is read and parsed before any
form executes, so file/reader failures leave language state unchanged. Evaluation
errors retain earlier successful definitions and side effects. Includes inside
functions or `begin` are rejected; quoted forms and comments do not load files.
The Rust host's `Interpreter::load_file(path)` and command-line file arguments use
this file-relative loading behavior.

`defmacro` defines a persistent syntax template. Arguments are unevaluated forms;
commas substitute parameters and comma-at splices a list of forms. As in the
existing compiler surface, this is template substitution, not an arbitrary
compile-time Lisp function. Parameters must be distinct symbols and arity is
checked before expansion. A template can call other macros recursively.

```lisp
(defmacro when (condition body) `(if ,condition ,body 0))
(when 1 (+ 20 22))                   ; 42
(when 0 (/ 1 0))                     ; 0: body is not evaluated
(defmacro sumargs (xs) `(i32.add ,@xs))
(sumargs (15 27))                    ; 42
(define x 42)
`(answer ,x ,@(list 1 2))             ; (answer 42 1 2)
```

Includes expand first. Then all direct top-level macro declarations are collected, so
a function can use a macro declared later in the same load graph, and each remaining form
is expanded just before it is evaluated, so a `require` brings its macros to the forms
after it, on the same line too. An input, a file and a `(module ...)` body all work this
way. Definitions persist between inputs; the latest definition wins. Existing functions and closures retain their
already expanded bodies. Quote protects data from expansion; quasiquote expands
only the expressions in active unquotes. Backquote, comma, and comma-at also work
for ordinary runtime list construction, with nested quasiquotes tracking their
own commas. Splicing requires a Lisp list, and standalone comma forms are errors.

An invalid macro declaration publishes neither new macros nor ordinary definitions.
Otherwise the macros are published before anything is evaluated, and a form that fails, to
expand or to evaluate, leaves them and the effects of the forms before it.
Macros cannot generate new include directives or macro declarations for another
collection pass. Quotation prefixes, `quote`, `include`, `defmacro`, and
`define-syntax` are reserved macro names.

`defmacro` uses classic, name-based macros, matching the self-hosted compiler's capture
behavior. Template-introduced local names can capture names in substituted code;
the Rust compiler instead tracks hygiene scopes. The Rust compiler also
currently fails to substitute a bare parameter in comma-at; the shared fixture
uses a spliced literal list containing unquotes to compare all three paths.

For hygienic templates, use `define-syntax` with `syntax-rules`. Rules are tried
in order. `_` matches anything without binding; listed literal keywords match by
name, and numeric/string patterns match literal values and their printed type.
Other pattern identifiers bind syntax. Each pattern list supports one repeated
group, with fixed elements before and after it. Repeated groups can contain
compound patterns and nest; zero repetitions preserve empty captures. Templates
can repeat several groups, but variables used together in one repeated template
must have matching lengths. Pattern variables must be unique and used under
enough template ellipses; malformed rules are rejected before publication.

```lisp
(define-syntax with-temp
  (syntax-rules () ((_ body) (let (tmp 0) body))))
(let (tmp 42) (with-temp tmp))        ; 42: caller's tmp stays distinct
(define-syntax rows
  (syntax-rules () ((_ ((x ...) ...)) (list (list x ...) ...))))
(rows ((1 2) () (3)))                ; ((1 2) () (3))
```

Introduced identifiers have a fresh binding identity for each expansion. This
applies to `let`, lambda and typed function parameters, and match bindings.
Substituted syntax preserves its caller identity. Introduced free identifiers
resolve at the top level of the module that declared the macro, so neither a caller's
local binding nor its module can capture a macro's helper reference. Top-level redefinition still affects those
helpers, like ordinary functions. Quotation prints/materializes ordinary symbols;
private identities do not become user-visible names. Record/variant type names,
field names, explicit globals, and literal keyword matching remain name-based.

All macro forms share one persistent namespace in a module (the session is the module
`main`): the latest declaration wins, including across forms. The existing
expansion/publication and recovery rules apply to each. Local macro declarations are not
supported.

A macro applies only in the module that declares it, and in those that require it from
there. `provide` and `require` take it by name, as they take a function, with the same
import sets and clashes:

```lisp
(module check
  (provide check)
  (define fail (lambda (what) (list "failed" what)))   ; private
  (define-syntax check
    (syntax-rules () ((_ e) (if e 1 (fail 'e))))))
(require (prefix-in c/ check))
(c/check (> 1 2))                    ; ("failed" (> 1 2)): fail is check's own
```

- The session's own macros don't apply inside a `(module ...)`.
- In a module a name is a macro or a define: one that is both is an error at its end. In
  the session, a later `define` shadows a macro it required.
- A `defmacro` can't be provided, because its names would be looked up where it is used.
  A provided `define-syntax` macro may use one, though, and then they mean what they do in
  its own module. `(contract-out ...)` of a macro is refused.
- `(reload NAME)` gives importers the new macro for what they expand from then on; code
  already expanded keeps the old expansion until its own module is reloaded.
- A module compiled with `bundle --compile` can't declare or require macros yet.

The self-hosted compiler does not implement `syntax-rules`; the Rust
compiler follows the same ellipsis rules, but does not match numeric or string literal
patterns, so those cases have interpreter-specific tests.

Procedural transformers use the compiler's `syntax-case-lambda` form. Each clause
has a pattern, an optional guard, and an expression that must produce syntax.
Use `#'` for syntax quotation, or quasisyntax with unsyntax to insert computed
syntax. Pattern variables substitute automatically inside either kind of syntax
template. The transformer's single parameter holds its entire input form.

```lisp
(define-syntax fold-add
  (syntax-case-lambda (stx)
    ((_ a b)
     (and (integer? #'a) (integer? #'b))
     (let (sum (+ (syntax->datum #'a) (syntax->datum #'b)))
       #`(i32.const #,sum)))
    ((_ a b) #'(i32.add a b))))
(fold-add 20 22)                     ; 42
(define-syntax gather
  (syntax-case-lambda (stx) ((_ x ...) #`(list #,@x))))
(gather 1 2 3)                       ; (1 2 3)
```

An optional `(syntax-case stx (literals...) clauses...)` wrapper selects literal
keywords, using the same pattern matcher as `syntax-rules`. The wrapper's input
must be the transformer parameter. `syntax-case` is not a general runtime form.
Syntax prefixes read as `syntax`, `quasisyntax`, `unsyntax`, and `unsyntax-splice`
forms; they are reserved for transformer expressions. Repeated captures can be
spliced with `#,@`, including empty and compound-pattern captures. A repeated
capture cannot be substituted as a single syntax value. Nested quasisyntax tracks
which unsyntax expressions are active. Introduced syntax retains the same hygiene
and top-level helper resolution as `syntax-rules`.

The transformer language provides `if`, lexical `let`, `identifier?`, `number?`,
`integer?`, `syntax->datum`, `not`, `and`, `or`, integer `+`/`-`, and `syntax-error`.
Integer computation uses wrapping signed 64-bit arithmetic; inserted results are
unsuffixed syntax literals whose type is determined when evaluated. Predicates
produce transformer booleans. As in the compiler, only a boolean false rejects a
guard; `if` also treats a computed integer zero as false. Syntax objects, including
quoted zero, are truthy. `and`/`or` evaluate all operands. `syntax->datum` extracts an
integer or removes an identifier's context; other values pass through unchanged.
An unbound transformer name denotes introduced syntax, and an unrecognized call
constructs a syntax application. Neither executes ordinary session code. A clause
returning a computed number/boolean rather than syntax is an error.

Transformer failures use the normal expansion diagnostics and publish no session
changes. This implementation additionally binds the whole-input parameter,
evaluates compound unsyntax expressions, and splices list-shaped syntax objects;
those paths are incomplete in the Rust compiler. It rejects invalid builtin
arguments instead of silently treating them as zero. Procedure bodies and helper
functions from the ordinary session are not callable during expansion.

Generic functions use the compiler's syntax: `(fn name<T> ...)`, with constraints in
a `where` clause. Type parameters are inferred
from argument values and a known scalar return type. Compound signatures such as
`list<T>`, `option<T>`, `result<T U>`, tuples, and `fn<T -> U>` are matched
structurally. The interpreter substitutes concrete types into type annotations
and constructors, then evaluates the function body with ordinary local bindings.
It does not generate additional Wasm.

```lisp
(trait Add<T> (fn add ((a T) (b T)) T))
(instance Add<s32> (fn add ((a s32) (b s32)) s32 (i32.add a b)))
(fn twice<T> ((x T)) T (where Add<T>) (add x x))
(twice 21)                          ; 42
(fn singleton<T> ((x T)) list<T> (list-push (list-new T) x))
(list-get (singleton 42s64) 0)       ; 42s64
```

Traits can have several type parameters. Instance signatures must match all of
the trait's methods; a malformed declaration publishes nothing. Trait and instance
definitions are immutable within a session, while generic functions can be
redefined like ordinary functions. Declare a trait before its instances and
constrained functions. A constrained call checks for the required instances and
binds their methods locally. These bindings survive in captured closures.
Direct method calls select an instance from arguments and the expected scalar
return type; an ambiguous call is a diagnostic.

`(derive Eq Record)` creates a normal equality instance for an existing record.
Declare `Eq` first. Each field must have type s32, s64, f32, f64, or u8; strings,
nested records, containers, unit fields, and variants are not derived. Empty
records compare equal. Float fields use Wasm equality: NaN differs from itself,
and positive and negative zero compare equal. The generated method captures its
primitive operations and field accessors, so redefining those names later cannot
change the comparison. Signature checks and duplicate-instance checks run before
publication. Both the Rust compiler's `=` method and the self-hosted compiler's
`eq` spelling are recognized, with `=` preferred when present.

Function parameters use `fn<argument-types... -> result-type>`. Typed functions,
generic functions, trait methods, and lexical closures can be passed as values.
Function contracts check argument and return types when called. An untyped lambda
does not itself supply type-inference information: infer its type from other
arguments or give it a concrete annotated binding. Returned functions and typed
container/record fields retain their function contracts.

The existing standard library can be loaded unchanged in a fresh session:

```sh
cargo run --manifest-path wisp/compiler/Cargo.toml --example interpreter -- std/list.wisp
```

```lisp
(define xs (list-push (list-push (list-new s32) 20) 21))
(sum (map (lambda (n) (i32.add n 1)) xs)) ; 43
(fold + (zero) xs)                       ; 41
(contains xs 21)                         ; 1
```

Loading `std/num.wisp` publishes its trait operators, including `+` and `=`.
Signature lookahead can use a later typed argument to resolve an earlier literal
or method call, as in `(fold + (zero) xs)`. It only reads type metadata; argument
expressions still execute once, from left to right. All type parameters must be
resolved before entering the body. Expected compound return types and arbitrary
expression analysis are not implemented; provide typed arguments when inference
has insufficient information. Quoted data keeps its symbols unchanged.

`evaluator.wisp` exports `evaluate(source: string) -> string`: a printed value or
an `error:` diagnostic. Interpreter values stay in the session. This is a local
REPL text boundary, not a structured value transport. The module can also be
compiled directly for a host that keeps its Wasm instance alive. It also exports
`evaluate-from(source: string, base: string) -> string`, where `base` is the
canonical source filename or empty for interactive input. Both use the Pack/Graph
ABI. Hosts must supply two imports in the `wisp-source` module:

- `resolve-path(base: string, path: string) -> result<string string>` returns a canonical filename.
- `read-source(path: string) -> result<string string>` returns UTF-8 source.

Ordinary I/O failures use the result's error string. Reading Lisp syntax, expanding
includes, and evaluating forms remain in Wisp. The local host implements these
imports and bounds file reads.

```sh
cargo run -- compile wisp/interpreter/evaluator.wisp target/interpreter/evaluator
```

This is a feasibility implementation, not full compiled-Wisp parity: resource
handles, general imports and raw memory access are not implemented. Type checks
run during evaluation; unexecuted branches and function bodies are not checked.
`export` accepts compiled source declarations; interpreted functions remain inside
the session rather than becoming new Wasm exports.
Memory is reference counted: a value is freed when its last reference goes, so a
session keeps only what its definitions, globals and closures still hold. The one leak
is a cycle, which only a vector or map that holds itself, directly or through a
closure, can make (see [Memory](../../README.md#memory)). Interactive inputs are limited
to 4096 bytes; files to 64 KiB each, with at most 256 files and 1 MiB of source per
load graph. Include nesting and reader nesting are limited to 64, evaluator
nesting to 4096 (non-tail levels; tail calls run flat), and each evaluation or handler call to 20,000,000 steps. `(step-limit)` returns
that limit and `(step-limit N)` sets it for the session, from the next evaluation or handler
call, between 1,000 and 20,000,000. A restarted session starts at the default again. A form
evaluated is a step, and so is copying 64 items of a list, or 4096 bytes of a string or of
packed bytes, in one
builtin call: `list-push`, `cdr` and `cons` copy the list, so a loop that grows a long one
pays for its length each time. An evaluation or handler call may add 256 MiB to what the
session holds, and a session may hold 1 GiB: past that it ends with `evaluation memory limit
(256 MiB)` or `session memory limit (1 GiB)`, and the session carries on. Macro expansion allows at most
100 nesting levels and 10,000 visits to syntax that macros produce per top-level form. The local host also applies
Wasmtime fuel to reader/printer and expansion work, which can be exhausted before
the file limits are reached. The others
are fixed implementation limits, not an expanded request protocol.

Run the behavioral checks with `cargo test --test interpreter --test interpreter_parity` in
`wisp/compiler`.
The parity suite compares existing factorial and record examples, single-payload
variants, and arithmetic/string fixtures in the interpreter and compiled by Granite.
The existing multi-payload variant example is compared against the Rust compiler;
the self-hosted compiler (compared in Granite's `tests/self_hosted_parity.rs`) currently emits
an undefined local for its second payload.
The self-hosted compiler also misprints the minimum s32 literal; the shared fixture
constructs that value by arithmetic to test operations independently of that bug.
Full-width s64 literals, typed payloads, and all integer operations at boundary
values are compared against the Rust compiler. The self-hosted reader currently
truncates integer literals to 32 bits, so its i64 fixture builds values with Wasm
instructions. The Rust compiler currently needs explicit suffixes/casts for ordinary
function and constructor arguments and typed list elements where the interpreter can
adopt their expected type. The interpreter also accepts compound let annotations;
the Rust compiler currently accepts only scalar let annotations.
Float arithmetic and every conversion instruction are compared with compiled
Wasm. Reader/printer tests cover rounding boundaries, subnormals, signed zero,
non-finite values, and samples across binary exponents. A shared float fixture
also runs through both compilers.
Compound-operation fixtures compare nested containers, option/result matching,
tuple arguments, aliases, and nested list pushes across all three paths.
Structured outputs are also compared with the Rust compiler's CGRF values.
Globals are compared across all three paths using declarations without a colon;
the self-hosted compiler does not currently parse the optional colon there.
Relative includes, canonical path deduplication, and cycles are compared against
the Rust compiler. Loading tests cover preflight failures and session recovery.
Macro fixtures compare the existing macro example, recursive expansion, lazy
branches, spliced templates, and repeated side effects across both compilers and
the interpreter. Interpreter tests also cover persistence, redefinition, quoted
data, nested quasiquotes, invalid declarations, and expansion recovery.
Syntax-rules tests compare the existing example and introduced-binding hygiene
with the Rust compiler, and cover nested/empty repetitions, free identifier
resolution, typed bindings, redefinition, and invalid-rule recovery.
Procedural macro fixtures compare the existing example, guards, integer folding,
literal clauses, hygiene, and splicing against the Rust compiler. Additional tests
cover phase separation, nested quasisyntax, includes, overflow, invalid results,
and bounded expansion with recovery.
Generic functions, trait dispatch, nested specialization, and generic list
construction are compared across both compilers and the interpreter. The standard
list algorithms, including higher-order calls, are compared with the Rust compiler.
Interpreter tests cover multi-parameter traits, expected return dispatch, closures,
hygienic macros, declaration rollback, type errors, and argument effect ordering.
Byte values and numeric-field derived equality are compared with the Rust
compiler, including CGRF byte outputs, wide integer differences, NaN, and signed
zero. Interpreter-only tests cover unit construction and empty-record equality:
the Rust compiler recognizes unit in types but its constructor/code generation
support is incomplete, and it rejects empty record declarations. It also stores
out-of-range s32 values in byte lists without validating their range; the
interpreter rejects those values. Shared deriving fixtures use typed maker
functions because the compiler cannot infer trait types from constructor calls.

## How control forms reach execution

After expansion, `lexical.wisp` assigns lexical slots and builds the
`executable` variants in `values.wisp`. For example, the three children of
a branch are its test, consequent and alternative. The evaluator and the
compiler can select those children without looking up the word `if`.
Quotation keeps the reader's data. A comma at the active quasiquote depth
resumes lowering.

Both spellings of a parallel `let` produce the same list of bindings.
Initializers use the outer scope. The body sees all the new slots together.
Each binding has a slot, an optional type annotation and an initializer.
A lambda has parameter slots and a match arm has a pattern and a body.
The wire format groups these fields into lists at the reader boundary.
The compiler decodes those lists once, before capture analysis or emission.
Typed lets still require the interpreter.

The `code` wrapper carries a source origin for spelling, such as the
single-pair form of a let. An invalid node owns the malformed form and its
diagnostic. The checker warns where the invalid form starts and skips
recursion analysis inside it. It walks unexpanded source and skips
invocations of macros declared in the file. Imported macros can still
accept syntax that looks malformed before expansion.

An interpreted closure keeps the parameter list built during lowering.
The evaluator reads the slots when binding arguments. A compiled entry
holds its dispatch index and captured values together.

A local `cond` is a call. For a late-bound `cond`, a clause like `(if 1)`
can read the variable named `if`, while a user-defined function would take
the whole expression as an argument. The `cond-choice` node holds lowered
clauses and the expanded syntax and lexical scope needed for a call.
The interpreter lowers the call arguments only when a user binding wins.
This lets an existing caller see a later definition without building two
trees at each nesting level. The linked reader sends both alternatives
for a binding, keeping nested uses of that binding consistent within each
alternative. Capture analysis and emission select the same linked target.

Lowering represents malformed control headers, duplicate parameters and
duplicate let bindings with an error node. For example,
`(if true 42 (lambda (x x) x))` returns `42`. Selecting the other branch
reports a duplicate parameter. The compiler rejects error nodes on unconditional
paths, including inside function bodies. It warns about nodes on conditional
paths and emits a failure for when that path runs. Pattern validation and
checks that depend on the matched value still happen separately.

Calls and declarations still carry expression children through the `code`
case of `value`. List operations cannot unwrap that case. Use an exhaustive
match on `executable` to consume it. Only display and source analysis need
`source-parts`. The compiler receives the operands through `read-module.wisp`
and decodes them into named fields in `compiler/src/read.rs`.
