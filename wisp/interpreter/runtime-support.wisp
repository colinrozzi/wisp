; Helpers the runtime's builtins call that lived beside the evaluator: list queries and
; apply-builtin, truthiness, the type unification typed values need, trait method
; resolution. Moved here so runtime.wisp has no evaluator (compiler plan M1).

; (from generics.wisp)
; No Wasm specialization or global type-variable environment is needed.
(record type-solution (error string) (bindings (list binding)))

; (from traits.wisp)
(record trait-implementation (name string) (types (list value)) (methods (list binding)))

; (from traits.wisp)
(global $instances (list trait-implementation) mut 0)

; What the builtins have copied since it was last asked, in evaluation steps. Values are
; immutable, so (list-push xs v) or (cdr xs) copies the list, and a loop that grows one
; takes time by its square. Each step takes these too, so that the step limit bounds the
; time a loop takes whatever it does: copying 64 items, or 4096 bytes of a string, takes
; about as long as a step or less. A smaller copy costs only its own step.
(global $copy-steps s32 mut 0)
(fn charge-items ((n s32)) s32
  (begin (global.set $copy-steps (i32.add (global.get $copy-steps) (i32.div_s n 64))) 0))
(fn charge-bytes ((n s32)) s32
  (begin (global.set $copy-steps (i32.add (global.get $copy-steps) (i32.div_s n 4096))) 0))
(fn take-copy-steps () s32
  (let (n (global.get $copy-steps))
    (begin (global.set $copy-steps 0) n)))

; (from evaluator.wisp)
(fn apply-builtin ((name string) (args (list value))) value
  (if (string=? name "list") (rt-list args)
    (if (list-query? name) (apply-list-query name args)
    (if (string=? name "error") (apply-error args)
    (if (string=? name "error-text") (apply-error-text args)
    (if (string=? name "not") (rt-not args)
    (if (string=? name "car") (rt-car args)
    (if (string=? name "cdr") (rt-cdr args)
    (if (string=? name "cons") (rt-cons args)
      (rt-binary name args))))))))))

; Each builtin apply-builtin dispatches to, as its own function: compiled Wisp calls them
; directly (wisp_emit), so a package keeps only the builtins it names.
(fn rt-list ((args (list value))) value (sequence args))
(fn rt-not ((args (list value))) value
  (if (i32.ne (list-len args) 1) (failure "not expects one argument")
    (boolean (i32.eq (truthy? (list-get args 0)) 0))))
(fn rt-car ((args (list value))) value (car-cdr 1 args))
(fn rt-cdr ((args (list value))) value (car-cdr 0 args))
(fn car-cdr ((car? s32) (args (list value))) value
  (if (i32.ne (list-len args) 1) (failure "car/cdr expects one argument")
    (value-case (list-get args 0)
      ((sequence items)
        (if (i32.eq (list-len items) 0) (failure "car/cdr expects a nonempty list")
          (if car? (list-get items 0)
            (begin (charge-items (list-len items)) (sequence (copy-list items 1 (list-new value)))))))
      ; A typed list's cdr keeps its element type, so a walk over (list u8)
      ; bytes stays a byte list all the way down.
      ((typed-list element items)
        (if (i32.eq (list-len items) 0) (failure "car/cdr expects a nonempty list")
          (if car? (list-get items 0)
            (begin (charge-items (list-len items)) (typed-list element (copy-list items 1 (list-new value)))))))
      ((bytes b)
        (if (i32.eq (bytes-len b) 0) (failure "car/cdr expects a nonempty list")
          (if car? (bytes-ref b 0) (begin (charge-bytes (bytes-len b)) (bytes (bytes-from b 1))))))
      (else (failure "car/cdr expects a list")))))
(fn rt-cons ((args (list value))) value
  (if (i32.ne (list-len args) 2) (failure "expected two arguments")
    (value-case (list-get args 1)
      ((sequence items)
        (begin (charge-items (list-len items))
          (sequence (copy-list items 0 (list-push (list-new value) (list-get args 0))))))
      (else (failure "cons expects a list as its second argument")))))
; + - * / = and the comparisons. + - * / take two or more numbers and work from the
; left, (- a b c) being (- (- a b) c); the others take two.
(fn rt-binary ((name string) (args (list value))) value
  (if (i32.eq (list-len args) 2)
    (apply-numeric-builtin name (list-get args 0) (list-get args 1))
    (if (i32.or (string=? name "=") (comparison? name)) (failure "expected two arguments")
      (if (i32.lt_s (list-len args) 2) (failure (string-append name " expects two or more numbers"))
        (fold-numbers name args 1 (list-get args 0))))))
(fn fold-numbers ((name string) (args (list value)) (index s32) (acc value)) value
  (if (i32.or (failed? acc) (i32.ge_s index (list-len args))) acc
    (fold-numbers name args (i32.add index 1) (apply-numeric-builtin name acc (list-get args index)))))

; (from evaluator.wisp)
(fn apply-list-query ((name string) (args (list value))) value
  (if (i32.ne (list-len args) 1) (failure (string-append name " expects one argument"))
    (let (count (list-count (list-get args 0)))
      (if (i32.lt_s count 0) (failure (string-append name " expects a list"))
        (if (string=? name "length") (integer count) (boolean (i32.eq count 0)))))))

; (from evaluator.wisp)
(fn list-count ((v value)) s32
  (value-case v
    ((sequence items) (list-len items))
    ((typed-list element items) (list-len items))
    ((bytes b) (bytes-len b))
    (else -1)))

; (from evaluator.wisp)
; (error message) produces a failure, which aborts evaluation like any other error.
(fn apply-error ((args (list value))) value
  (if (i32.ne (list-len args) 1) (failure "error expects one argument")
    (value-case (list-get args 0)
      ((text message) (failure message))
      (else (failure (show (list-get args 0)))))))

; (error-text e): an error as text. Host verbs give some errors as a string (call) and
; some as a variant (spawn-actor, fs-read), which is there to match on; to say what went
; wrong, this makes either one text: a string is itself, and a variant is its case and what
; the case holds, "spawn-failed: bad-manifest: no package".
(fn apply-error-text ((args (list value))) value
  (if (i32.ne (list-len args) 1) (failure "error-text expects one argument")
    (text (error-words (list-get args 0) ""))))
(fn error-words ((v value) (out string)) string
  (value-case v
    ((text s) (string-append out s))
    ((aggregate name id case-name fields) (case-words v case-name fields out))
    ((open-variant type-name case-name tag fields) (case-words v case-name fields out))
    ((compound ty case-name fields) (case-words v case-name fields out))
    (else (string-append out (show v)))))
(fn case-words ((v value) (case-name string) (fields (list value)) (out string)) string
  (if (i32.eq (list-len fields) 0) (string-append out case-name)
    (if (i32.eq (list-len fields) 1)
      (error-words (list-get fields 0) (string-append out (string-append case-name ": ")))
      (string-append out (show v)))))

; (from evaluator.wisp)
(fn copy-list ((items (list value)) (index s32) (out (list value))) (list value)
  (if (i32.ge_s index (list-len items)) out
    (copy-list items (i32.add index 1) (list-push out (list-get items index)))))

; (from evaluator.wisp)
; length/null? accept both quoted lists and typed lists, so dynamic code can
; walk either without first checking which kind of list it has.
(fn list-query? ((name string)) s32
  (i32.or (string=? name "length") (string=? name "null?")))

; (from evaluator.wisp)
(fn numeric-op ((name string) (a s32) (b s32)) value
  (if (string=? name "+") (integer (i32.add a b))
    (if (string=? name "-") (integer (i32.sub a b))
      (if (string=? name "*") (integer (i32.mul a b))
        (if (string=? name "=") (integer (i32.eq a b))
          (if (comparison? name) (apply-i32-pair (integer-comparison-name name "i32") a b)
            (if (i32.eq b 0) (failure "division by zero")
              (if (i32.and (i32.eq a -2147483648) (i32.eq b -1))
                (failure "division overflow")
                (integer (i32.div_s a b))))))))))

; (from evaluator.wisp)
(fn nil () value (sequence (list-new value)))

; (from generics.wisp)
(fn function-type ((params (list value)) (result value)) value
  (sequence (list-push (copy-list params 0 (list-push (list-new value) (symbol "->"))) result)))

; (from evaluator.wisp)
(fn truthy? ((v value)) s32
  (value-case v
    ((integer n) (i32.ne n 0))
    ((byte-value n) (i32.ne n 0))
    ((wide-integer n) (i64.ne n 0))
    ((single n) (f32.ne n 0f32))
    ((double n) (f64.ne n 0.0))
    ((boolean b) b)
    ((u64-value n) (i64.ne n 0))
    ((u32-value n) (i32.ne n 0))
    ((u16-value n) (i32.ne n 0))
    ((sequence items) (i32.ne (list-len items) 0))
    (else 1)))

; (from generics.wisp)
(fn function-result ((ty value)) value
  (list-get (items-of ty) (i32.sub (list-len (items-of ty)) 1)))

; (from generics.wisp)
(fn function-params ((ty value)) (list value)
  (type-slice (items-of ty) 1 (i32.sub (list-len (items-of ty)) 1) (list-new value)))

; (from generics.wisp)
(fn type-slice ((items (list value)) (index s32) (end s32) (out (list value))) (list value)
  (if (i32.ge_s index end) out
    (type-slice items (i32.add index 1) end (list-push out (list-get items index)))))

; (from generics.wisp)
(fn function-type? ((ty value)) s32 (string=? (form-head ty) "->"))

; (from macros.wisp)
(fn form-head ((v value)) string
  (let (parts (items-of v))
    (if (list-len parts) (symbol-name (list-get parts 0)) "")))

; (from generics.wisp)
(fn empty-solution () type-solution (type-solution "" (list-new binding)))

; (from generics.wisp)
(fn unify-type ((pattern value) (actual value) (vars (list value)) (state type-solution)) type-solution
  (if (i32.or (string-len (type-solution.error state)) (unknown-type? actual)) state
    (if (type-variable? pattern vars)
      (let (bindings (type-solution.bindings state))
        (let (old (lookup-local (symbol-name pattern) bindings (i32.sub (list-len bindings) 1)))
          (if (failed? old) (type-solution "" (extend-env bindings (binding (symbol-name pattern) actual)))
            (if (same-type? old actual) state (type-solution "inconsistent type arguments" bindings)))))
      (if (i32.and (sequence? pattern) (sequence? actual))
        (unify-types (items-of pattern) (items-of actual) 0 vars state)
        (if (same-type? pattern actual) state (type-solution "argument type does not match signature" (type-solution.bindings state)))))))

; (from evaluator.wisp)
(fn lookup-local ((name string) (env (list binding)) (index s32)) value
  (if (i32.lt_s index 0) (failure (string-append "unbound symbol: " name))
    (let (entry (list-get env index))
      (if (string=? name (binding.name entry)) (binding.item entry)
        (lookup-local name env (i32.sub index 1))))))

; (from evaluator.wisp)
(fn extend-env ((env (list binding)) (entry binding)) (list binding)
  (list-push env entry))

; (from generics.wisp)
(fn unify-types ((patterns (list value)) (actuals (list value)) (index s32) (vars (list value)) (state type-solution)) type-solution
  (if (i32.ne (list-len patterns) (list-len actuals)) (type-solution "wrong number of type arguments" (type-solution.bindings state))
    (if (i32.ge_s index (list-len patterns)) state
      (unify-types patterns actuals (i32.add index 1) vars
        (unify-type (list-get patterns index) (list-get actuals index) vars state)))))

; (from generics.wisp)
(fn unknown-type? ((ty value)) s32
  (if (sequence? ty) (i32.eq (list-len (items-of ty)) 0) 0))

; (from generics.wisp)
(fn type-variable? ((ty value) (vars (list value))) s32
  (if (symbol? ty) (sr-symbol-in? (symbol-name ty) vars 0) 0))

; (from syntax-rules.wisp)
(fn sr-symbol-in? ((name string) (items (list value)) (index s32)) s32
  (if (i32.ge_s index (list-len items)) 0
    (if (string=? name (symbol-name (list-get items index))) 1
      (sr-symbol-in? name items (i32.add index 1)))))

; (from traits.wisp)
(fn resolve-method ((trait string) (method string) (actuals (list value)) (expected string)) value
  (let (candidates (trait-candidates trait method actuals expected 0 (list-new value)))
    (if (i32.eq (list-len candidates) 1) (list-get candidates 0)
      (failure (if (list-len candidates) "ambiguous trait method" "no matching trait instance")))))

; (from traits.wisp)
; Resolve direct method calls from known arguments and the expected scalar return.
(fn trait-candidates ((trait string) (method string) (actuals (list value)) (expected string) (index s32) (out (list value))) (list value)
  (if (i32.ge_s index (list-len (global.get $instances))) out
    (let (entry (list-get (global.get $instances) index))
      (let (implementation (if (string=? trait (trait-implementation.name entry))
                             (lookup-local method (trait-implementation.methods entry) (i32.sub (list-len (trait-implementation.methods entry)) 1))
                             (failure "different trait")))
        (trait-candidates trait method actuals expected (i32.add index 1)
          (if (failed? implementation) out
            (value-case implementation
              ((typed-function params result body at)
                (let (state (infer-generic params result (list-new value) actuals expected))
                  (if (string-len (type-solution.error state)) out (list-push out implementation))))
              (else out))))))))

; (from generics.wisp)
(fn infer-generic ((params (list value)) (result value) (vars (list value)) (actuals (list value)) (expected string)) type-solution
  (unify-types (schema-types params 0 (list-new value)) actuals 0 vars
    (if (string-len expected) (unify-type result (symbol expected) vars (empty-solution)) (empty-solution))))

; (from modules.wisp)
(fn string-prefix? ((s string) (prefix string)) s32
  (if (i32.lt_s (string-len s) (string-len prefix)) 0
    (string=? (substring s 0 (string-len prefix)) prefix)))

; (from rpc.wisp)
; Convert a REPL string value into a list<u8> value (typed-list of byte-value),
; so string payloads can cross as list<u8> (store content, message bodies). The
; element template is (symbol "u8") — the same descriptor unmarshal-array uses —
; so marshal routes it to the packed Array node (tag-of-type reads symbol-name,
; which is "" for a bare byte-value, so the template must be the symbol). The
; string is byte-indexed; length is the u32 at the head of its [len][bytes] buffer.
(fn str-to-bytes ((v value)) value
  (value-case v
    ; packed: a string already has the [len][data] layout (0157)
    ((text s) (bytes s))
    ; An existing byte list passes through, so the very bytes an on-data event
    ; delivered can be relayed without a lossy round-trip through a string.
    ((typed-list element items) (typed-list (symbol "u8") items))
    ((bytes b) v)
    (else (typed-list (symbol "u8") (list-new value)))))

; (from reader.wisp)
(fn digit? ((c s32)) s32
  (i32.and (i32.ge_s c 48) (i32.le_s c 57)))

; (from reader.wisp)
(fn read-integer-token ((s string)) value
  (let (narrow (narrow-suffix s))
    (if (i32.eq (string-len narrow) 0) (read-wide-token s)
      (let (base (substring s 0 (i32.sub (string-len s) (string-len narrow))))
        (let (v (read-signed-integer base))
          (value-case v ((integer-literal n) (resolve-integer n narrow)) (else v)))))))
; The u32, u16 or u8 that S, a number, ends with, or "".
(fn narrow-suffix ((s string)) string
  (let (size (string-len s))
    (let (three (if (i32.gt_s size 3) (substring s (i32.sub size 3) size) ""))
      (if (i32.or (string=? three "u32") (string=? three "u16")) three
        (if (i32.gt_s size 2) (if (string=? (substring s (i32.sub size 2) size) "u8") "u8" "") "")))))
(fn read-signed-integer ((s string)) value
  (let (negative (i32.eq (string-ref s 0) 45))
    (let (start (if (i32.or negative (i32.eq (string-ref s 0) 43)) 1 0))
      (if (i32.eq start (string-len s)) (failure "unsupported number literal")
        (read-integer s start 0s64 negative)))))
(fn read-wide-token ((s string)) value
  (let (size (string-len s))
    (let (suffix (if (i32.gt_s size 3) (substring s (i32.sub size 3) size) ""))
      (let (wide (string=? suffix "s64"))
        (let (uwide (string=? suffix "u64"))
          (let (base (if (i32.or wide uwide) (substring s 0 (i32.sub size 3)) s))
            (let (negative (i32.eq (string-ref base 0) 45))
              (let (v (read-integer base (if (i32.or negative (i32.eq (string-ref base 0) 43)) 1 0) 0s64 negative))
                (value-case v
                  ; Note: u64 literals above s64 range are not yet readable (the
                  ; accumulator is s64-range-checked); covers the common cases.
                  ((integer-literal n) (if wide (wide-integer n) (if uwide (u64-value n) v)))
                  (else v))))))))))

; (from reader.wisp)
; Retain unsuffixed literals until evaluation knows their expected type.
; Accumulate negatively so the minimum signed 64-bit value never overflows.
(fn read-integer ((s string) (pos s32) (acc s64) (negative s32)) value
  (if (i32.ge_s pos (string-len s))
    (integer-literal (if negative acc (i64.sub 0 acc)))
    (let (c (string-ref s pos))
      (if (digit? c)
        (let (d (i32.sub c 48))
          (if (i32.or (i64.lt_s acc -922337203685477580)
                (i32.and (i64.eq acc -922337203685477580)
                  (i32.gt_s d (if negative 8 7))))
            (failure "integer out of s64 range")
            (read-integer s (i32.add pos 1) (i64.sub (i64.mul acc 10) (i64.extend_i32_s d)) negative)))
        (failure "unsupported number literal")))))

; A builtin called by name, routed as apply-value routes the builtin variant, without the
; host verbs (a package is pure computation; compiler plan M2). Compiled Wisp calls this
; for every builtin; number-based dispatch replaces the name routing later.
(fn call-builtin ((name string) (args (list value))) value
  (if (collection-builtin? name) (apply-collection name args)
    (if (container-builtin? name) (apply-container name args)
      (if (numeric-primitive? name) (apply-numeric-primitive name args)
        (if (string-primitive? name) (apply-string name args)
          (if (builtin? name) (apply-builtin name args)
            (failure (string-append "unbound symbol: " name))))))))

; (from evaluator.wisp)
(fn builtin? ((name string)) s32
  (i32.or
    (i32.or (i32.or (string=? name "+") (string=? name "-"))
      (i32.or (string=? name "*") (string=? name "/")))
    (i32.or (i32.or (string=? name "=") (comparison? name))
      (i32.or (string=? name "list")
        (i32.or (i32.or (string=? name "car") (i32.or (string=? name "cdr") (string=? name "cons")))
          (i32.or (list-query? name) (i32.or (i32.or (string=? name "error") (string=? name "error-text")) (string=? name "not"))))))))

; (from integers.wisp)
; The ordering builtins < > <= >= work on every numeric type; integers compare signed.
(fn comparison? ((name string)) s32
  (i32.or (i32.or (string=? name "<") (string=? name ">"))
    (i32.or (string=? name "<=") (string=? name ">="))))
