; A persistent Lisp interpreter written in Wisp. Compile this module once and
; call evaluate for each input. No code generation happens during evaluation.
(include "reader.wisp")
(include "printer.wisp")
(include "types.wisp")
(include "matching.wisp")
(include "primitives.wisp")
(include "integers.wisp")
(include "decimal.wisp")
(include "floats.wisp")
(include "collections.wisp")
(include "containers.wisp")
(include "globals.wisp")
(include "modules.wisp")
(include "contracts.wisp")
(include "loading.wisp")
(include "macros.wisp")
(include "syntax-rules.wisp")
(include "syntax-case.wisp")
(include "generics.wisp")
(include "traits.wisp")
(include "deriving.wisp")
(include "call-types.wisp")
(include "marshal.wisp")
(include "rpc.wisp")

(global $started s32 mut 0)
(global $bindings (list binding) mut 0)
(global $steps s32 mut 0)
; The limit the running evaluation or handler call obeys, and the one (step-limit N)
; sets. start-steps copies one to the other, so a runaway loop cannot raise its own.
(global $step-limit s32 mut 1000000)
(global $next-step-limit s32 mut 1000000)
; The most steps any finished evaluation or handler call took, for (memory-stats).
(global $steps-most s32 mut 0)

(fn start-steps () s32
  (begin
    (if (i32.gt_s (global.get $steps) (global.get $steps-most)) (global.set $steps-most (global.get $steps)) 0)
    (global.set $steps 0)
    (global.set $step-limit (global.get $next-step-limit))
    0))

(fn nil () value (sequence (list-new value)))

(fn lookup-local ((name string) (env (list binding)) (index s32)) value
  (if (i32.lt_s index 0) (failure (string-append "unbound symbol: " name))
    (let (entry (list-get env index))
      (if (string=? name (binding.name entry)) (binding.item entry)
        (lookup-local name env (i32.sub index 1))))))

(fn builtin? ((name string)) s32
  (i32.or
    (i32.or (i32.or (string=? name "+") (string=? name "-"))
      (i32.or (string=? name "*") (string=? name "/")))
    (i32.or (i32.or (string=? name "=") (comparison? name))
      (i32.or (string=? name "list")
        (i32.or (i32.or (string=? name "car") (i32.or (string=? name "cdr") (string=? name "cons")))
          (i32.or (list-query? name) (i32.or (string=? name "error") (string=? name "not"))))))))

(fn lookup ((name string) (env (list binding))) value
  (let (local (lookup-local name env (i32.sub (list-len env) 1)))
    (if (failed? local)
      (let (root (global.get $bindings))
        (let (found (lookup-local name root (i32.sub (list-len root) 1)))
          (if (failed? found)
            (if (if (builtin? name) 1 (if (collection-builtin? name) 1 (if (string-primitive? name) 1 (if (numeric-primitive? name) 1 (if (container-builtin? name) 1 (host-builtin? name)))))) (builtin name)
              (if (string=? name "nil") (nil) found))
            found)))
      local)))

; Concatenate environments (syntax-rules merges match bindings with it). Lexical
; environments need no defensive copy: list-push leaves its argument unchanged
; (reference counting, MEMORY.md §3.4), so extending one cannot change another.
(fn copy-env ((env (list binding)) (index s32) (out (list binding))) (list binding)
  (if (i32.ge_s index (list-len env)) out
    (copy-env env (i32.add index 1) (list-push out (list-get env index)))))

; The index of the newest binding of NAME at or below INDEX, or -1.
(fn binding-index ((env (list binding)) (index s32) (name string)) s32
  (if (i32.lt_s index 0) -1
    (if (string=? name (binding.name (list-get env index))) index
      (binding-index env (i32.sub index 1) name))))

(fn replace-binding ((env (list binding)) (index s32) (at s32) (entry binding) (out (list binding))) (list binding)
  (if (i32.ge_s index (list-len env)) out
    (replace-binding env (i32.add index 1) at entry
      (list-push out (if (i32.eq index at) entry (list-get env index))))))

; Bind NAME to V: replace its newest binding, or append when NAME is new. Callers
; store the returned list; replacing copies, so no other holder's list changes.
(fn upsert-binding ((env (list binding)) (name string) (v value)) (list binding)
  (let (at (binding-index env (i32.sub (list-len env) 1) name))
    (if (i32.lt_s at 0) (list-push env (binding name v))
      (replace-binding env 0 at (binding name v) (list-new binding)))))

(fn extend-env ((env (list binding)) (entry binding)) (list binding)
  (list-push env entry))

; Locals are captured by value in immutable environment lists. Top-level names
; are looked up in the current session globals, supporting recursion/redefinition.
(fn eval ((expr value) (env (list binding)) (depth s32) (top s32)) value
  (eval-expected expr env depth top ""))

; Only syntax literals adopt an expected type. Values retrieved from bindings
; keep their actual type, even when a caller expects a wider integer.
; `depth` counts only NON-TAIL eval nesting — the places where the host stack
; actually grows (arguments, conditions, let values, non-last body forms). Granite
; compiles tail positions to return_call, so a tail-recursive loop runs at flat
; depth and is bounded only by the step budget, not this nesting guard. Callers pass
; depth+1 at non-tail sites; the tail chain (eval-form, if-branch, let/lambda body,
; apply) carries depth unchanged. Each level costs real wasm stack, so the guard
; sits well inside the host's stack: hosts give the evaluator 8 MiB, where about
; 25,000 levels fit, and 4096 leaves a wide margin for heavier frames.
(fn eval-expected ((expr value) (env (list binding)) (depth s32) (top s32) (expected string)) value
  (if (i32.ge_s depth 4096) (failure "evaluation nesting limit")
    (if (i32.ge_s (global.get $steps) (global.get $step-limit)) (failure "evaluation step limit")
      (begin
        (global.set $steps (i32.add (global.get $steps) 1))
        (value-case expr
          ((integer-literal n) (resolve-integer n expected))
          ((symbol name) (lookup name env))
          ((identifier name key) (lookup-identifier name key env))
          ((sequence items)
            (if (i32.eq (list-len items) 0) expr
              (eval-form items env depth top expected)))
          (else expr))))))

(fn eval-form ((items (list value)) (env (list binding)) (depth s32) (top s32) (expected string)) value
  (if (if (i32.eq (list-len items) 3) (string=? (symbol-name (list-get items 1)) ":") 0)
    (eval-numeric-ascription items env depth)
    (if (quotation-prefix? (symbol-name (list-get items 0)))
      (if (string=? (symbol-name (list-get items 0)) "quasiquote")
        (if (i32.eq (list-len items) 2)
          (qq-walk (list-get items 1) env depth 1 0)
          (failure "quasiquote expects one expression"))
        (failure "unquote is only supported inside quasiquote"))
      (eval-named-form items env depth top expected))))

(fn eval-named-form ((items (list value)) (env (list binding)) (depth s32) (top s32) (expected string)) value
  (if (symbol? (list-get items 0))
    (let (name (symbol-name (list-get items 0)))
      (if (string=? name "quote")
        (if (i32.eq (list-len items) 2) (quote-value (list-get items 1)) (failure "quote expects one argument"))
        (if (string=? name "if") (eval-if items env depth expected)
          (if (string=? name "define") (eval-define items env depth top)
            (if (string=? name "lambda") (eval-lambda items env)
              (if (string=? name "let") (eval-let items env depth expected)
                (if (string=? name "begin") (eval-body-expected items 1 env depth top (nil) expected)
                  (if (logic-form? name env) (eval-logic-form name items env depth expected)
                    (eval-declaration-or-call name items env depth top expected)))))))))
    (eval-call items env depth expected)))

(fn truthy? ((v value)) s32
  (value-case v
    ((integer n) (i32.ne n 0))
    ((byte-value n) (i32.ne n 0))
    ((wide-integer n) (i64.ne n 0))
    ((single n) (f32.ne n 0f32))
    ((double n) (f64.ne n 0.0))
    ((boolean b) b)
    ((u64-value n) (i64.ne n 0))
    ((sequence items) (i32.ne (list-len items) 0))
    (else 1)))

(fn eval-declaration-or-call ((name string) (items (list value)) (env (list binding)) (depth s32) (top s32) (expected string)) value
  (if (global-form? name)
    (if (string=? name "global") (declare-global items top) (eval-global-access name items env depth))
    (if (collection-form? name) (eval-collection-form name items env depth)
      (eval-declaration name items env depth top expected))))

(fn eval-declaration ((name string) (items (list value)) (env (list binding)) (depth s32) (top s32) (expected string)) value
  (if (string=? name "include") (failure "include is only supported as a top-level source directive")
    (eval-named-declaration name items env depth top expected)))

(fn eval-named-declaration ((name string) (items (list value)) (env (list binding)) (depth s32) (top s32) (expected string)) value
  (if (string=? name "module") (eval-module items depth top)
   (if (string=? name "provide") (eval-provide items top)
   (if (string=? name "require") (eval-require items top)
   (if (string=? name "reload") (eval-reload items top)
    (if (string=? name "trait") (declare-trait items top)
    (if (string=? name "derive") (eval-derive items top)
      (if (string=? name "instance") (declare-instance items top)
        (if (string=? name "fn") (eval-fn items top)
          (if (string=? name "record") (eval-record items top)
            (if (string=? name "variant") (eval-variant items top)
              (if (string=? name "match") (eval-match items env depth expected)
                (if (string=? name "export") (eval-export items env depth top)
                  (eval-call items env depth expected))))))))))))))

(fn eval-if ((items (list value)) (env (list binding)) (depth s32) (expected string)) value
  (if (i32.ne (list-len items) 4) (failure "if expects condition, then, else")
    (let (condition (eval (list-get items 1) env (i32.add depth 1) 0))
      (if (failed? condition) condition
        (eval-expected (list-get items (if (truthy? condition) 2 3)) env depth 0 expected)))))

; and / or / cond are core special forms, like if: they must not evaluate every
; operand, and their last operand (or the chosen cond body) is a tail position,
; so it carries depth unchanged. and/or return the deciding value itself.
; As in Scheme they are keywords a binding can shadow: code that defines its own
; and (say an (fn and ...) over i64.and) keeps calling it.
(fn logic-form? ((name string) (env (list binding))) s32
  (if (i32.or (string=? name "and") (i32.or (string=? name "or") (string=? name "cond")))
    (i32.and (failed? (lookup-local name env (i32.sub (list-len env) 1)))
      (failed? (lookup-local name (global.get $bindings) (i32.sub (list-len (global.get $bindings)) 1))))
    0))

(fn eval-logic-form ((name string) (items (list value)) (env (list binding)) (depth s32) (expected string)) value
  (if (string=? name "cond") (eval-cond items 1 env depth expected)
    (if (i32.eq (list-len items) 1) (boolean (string=? name "and"))
      (eval-and-or (string=? name "and") items 1 env depth expected))))

; (and a b c) stops at the first false value; (or a b c) at the first true one.
(fn eval-and-or ((conjunction s32) (items (list value)) (index s32) (env (list binding)) (depth s32) (expected string)) value
  (if (i32.eq index (i32.sub (list-len items) 1))
    (eval-expected (list-get items index) env depth 0 expected)
    (let (v (eval (list-get items index) env (i32.add depth 1) 0))
      (if (failed? v) v
        (if (i32.eq (truthy? v) conjunction)
          (eval-and-or conjunction items (i32.add index 1) env depth expected)
          v)))))

; (cond (test body ...) ... (else body ...)). A clause with no body gives the
; test's value; when no clause matches the result is nil.
(fn eval-cond ((items (list value)) (index s32) (env (list binding)) (depth s32) (expected string)) value
  (if (i32.ge_s index (list-len items)) (nil)
    (let (clause (list-get items index))
      (let (parts (items-of clause))
        (if (i32.or (i32.eq (sequence? clause) 0) (i32.eq (list-len parts) 0))
          (failure "cond expects clauses like (test body ...)")
          (if (string=? (symbol-name (list-get parts 0)) "else")
            (if (i32.ne index (i32.sub (list-len items) 1)) (failure "cond else must be the last clause")
              (eval-body-expected parts 1 env depth 0 (nil) expected))
            (let (test (eval (list-get parts 0) env (i32.add depth 1) 0))
              (if (failed? test) test
                (if (truthy? test)
                  (if (i32.eq (list-len parts) 1) test (eval-body-expected parts 1 env depth 0 (nil) expected))
                  (eval-cond items (i32.add index 1) env depth expected))))))))))

(fn eval-define ((items (list value)) (env (list binding)) (depth s32) (top s32)) value
  (if (i32.eq top 0) (failure "define is only supported at top level")
    (if (i32.ne (list-len items) 3) (failure "define expects name and expression")
      (if (symbol? (list-get items 1))
        (let (v (eval (list-get items 2) env (i32.add depth 1) 0))
          (if (failed? v) v
            (publish (binding-key (list-get items 1)) v)))
        (failure "define expects a symbol")))))

(fn has-name? ((params (list value)) (end s32) (name string)) s32
  (if (i32.lt_s end 0) 0
    (if (string=? name (binding-key (list-get params end))) 1
      (has-name? params (i32.sub end 1) name))))
(fn check-params ((params (list value)) (index s32)) value
  (if (i32.ge_s index (list-len params)) (nil)
    (if (symbol? (list-get params index))
      (if (has-name? params (i32.sub index 1) (binding-key (list-get params index))) (failure "duplicate parameter")
        (check-params params (i32.add index 1)))
      (failure "lambda parameters must be symbols"))))

; A body of several forms runs them in order, as if wrapped in begin. Only a
; multi-form body builds that begin, once, when the closure is made.
(fn body-form ((items (list value)) (start s32)) value
  (if (i32.eq (list-len items) (i32.add start 1)) (list-get items start)
    (sequence (copy-list items start (list-push (list-new value) (symbol "begin"))))))

(fn eval-lambda ((items (list value)) (env (list binding))) value
  (if (i32.lt_s (list-len items) 3) (failure "lambda expects parameters and a body")
    (value-case (list-get items 1)
      ((sequence params)
        (let (checked (check-params params 0))
          (if (failed? checked) checked (closure params (body-form items 2) env (global.get $current-module)))))
      (else (failure "lambda expects a parameter list")))))

; Support both (let (name value) body ...) and (let (name : type value) body ...).
; The body forms run in order (an implicit begin); the last one is in tail position.
(fn eval-let ((items (list value)) (env (list binding)) (depth s32) (expected string)) value
  (if (i32.lt_s (list-len items) 3) (failure "let expects a binding and a body")
    (value-case (list-get items 1)
      ((sequence pair) (eval-let-binding pair items env depth expected))
      (else (failure "let expects (name value)")))))

(fn eval-let-binding ((pair (list value)) (items (list value)) (env (list binding)) (depth s32) (expected string)) value
  (if (i32.or (i32.eq (list-len pair) 2)
        (if (i32.eq (list-len pair) 4)
          (i32.and (string=? (symbol-name (list-get pair 1)) ":") (known-type? (list-get pair 2) "")) 0))
    (if (symbol? (list-get pair 0))
      (let (name (binding-key (list-get pair 0)))
        (let (raw (eval-expected (list-get pair (i32.sub (list-len pair) 1)) env (i32.add depth 1) 0
                    (if (i32.eq (list-len pair) 4) (symbol-name (list-get pair 2)) "")))
          (let (v (if (i32.eq (list-len pair) 4) (require-type raw (list-get pair 2)) raw))
            (if (failed? v) v (eval-body-expected items 2 (extend-env env (binding name v)) depth 0 (nil) expected)))))
      (failure "let expects a symbol"))
    (failure "invalid let binding or unsupported type")))

(fn eval-body ((items (list value)) (index s32) (env (list binding)) (depth s32) (top s32) (last value)) value
  (eval-body-expected items index env depth top last ""))

(fn eval-body-expected ((items (list value)) (index s32) (env (list binding)) (depth s32) (top s32) (last value) (expected string)) value
  (if (i32.ge_s index (list-len items)) last
    ; The last form is in tail position (its value is the body's value), so it is
    ; returned directly; earlier forms are non-tail (sequenced for effect), so
    ; only those grow the stack.
    (if (i32.eq index (i32.sub (list-len items) 1))
      (eval-expected (list-get items index) env depth top expected)
      (let (v (eval-expected (list-get items index) env (i32.add depth 1) top ""))
        (if (failed? v) v
          (eval-body-expected items (i32.add index 1) env depth top v expected))))))

(fn eval-args ((items (list value)) (index s32) (env (list binding)) (depth s32) (args (list value)) (callee value)) value
  (if (i32.ge_s index (list-len items)) (sequence args)
    (let (v (eval-expected (list-get items index) env (i32.add depth 1) 0
              (operand-hint callee (list-get items index) env (call-argument-type callee args (i32.sub index 1)))))
      (if (failed? v) v
        (eval-args items (i32.add index 1) env depth (list-push args v) callee)))))

(fn bind-args ((params (list value)) (args (list value)) (index s32) (env (list binding))) (list binding)
  (if (i32.ge_s index (list-len params)) env
    (bind-args params args (i32.add index 1)
      (list-push env (binding (binding-key (list-get params index)) (list-get args index))))))

; Introduced free identifiers resolve at top level or through the selected trait
; dictionary. Ordinary caller locals cannot capture these references.
(fn lookup-identifier ((name string) (key string) (env (list binding))) value
  (let (local (lookup-local key env (i32.sub (list-len env) 1)))
    (if (failed? local)
      (let (root (lookup-local key (global.get $bindings) (i32.sub (list-len (global.get $bindings)) 1)))
        (if (failed? root)
          (let (method (lookup-local (string-append " trait:" name) env (i32.sub (list-len env) 1)))
            (if (failed? method) (lookup name (list-new binding)) method)) root))
      local)))

(fn eval-call ((items (list value)) (env (list binding)) (depth s32) (expected string)) value
  (let (callee (eval (list-get items 0) env (i32.add depth 1) 0))
    (if (failed? callee) callee
      (let (arguments (if (needs-inference? callee)
              (eval-inferred-args items 1 env depth (list-new value) callee (peek-types items 1 env 0 (list-new value)) expected)
              (eval-args items 1 env depth (list-new value) callee)))
        (value-case arguments
          ((sequence args) (apply-value callee args depth expected))
          (else arguments))))))
(fn apply-value ((callee value) (args (list value)) (depth s32) (expected string)) value
  (value-case callee
    ; A closure carries its home module. Top-level names in the body (sibling defs,
    ; private helpers) resolve against $bindings, so during the call we switch to the
    ; home module and restore after — otherwise a function called from another module
    ; would see the caller's env. Same-module calls skip the switch (no churn).
    ((closure params body captured home)
      (if (i32.ne (list-len params) (list-len args)) (failure "wrong number of arguments")
        (let (call-env (bind-args params args 0 captured))
          (if (i32.or (string=? home (global.get $current-module)) (i32.eq (module-loaded? home) 0))
            (eval-expected body call-env depth 0 expected)
            (let (previous (global.get $current-module))
              (begin
                (switch-module home)
                (let (result (eval-expected body call-env depth 0 expected))
                  (begin (switch-module previous) result))))))))
    ((builtin name)
      (if (host-builtin? name) (apply-host-builtin name args)
        (if (collection-builtin? name) (apply-collection name args)
        (if (container-builtin? name) (apply-container name args)
          (if (numeric-primitive? name) (apply-numeric-primitive name args)
            (if (string-primitive? name) (apply-string name args) (apply-builtin name args)))))))
    ((typed-function params result body) (apply-typed params result body args depth))
    ((generic-function params result body vars constraints) (apply-generic params result body vars constraints args depth expected))
    ((trait-method trait method)
      (let (selected (resolve-method trait method (argument-value-types args 0 (list-new value)) expected))
        (if (failed? selected) selected (apply-value selected args depth expected))))
    ((checked-function target types result)
      (let (checked (check-arguments types args 0))
        (if (failed? checked) checked
          (require-type (apply-value target (wrap-arguments types args 0 (list-new value)) depth (symbol-name result)) result))))
    ((contracted target c name provider) (apply-contracted target c name provider args depth expected))
    ((constructor name id case-name types) (apply-constructor name id case-name types args))
    ((field-reader name id index) (apply-field name id index args))
    (else (failure "value is not callable"))))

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

(fn copy-list ((items (list value)) (index s32) (out (list value))) (list value)
  (if (i32.ge_s index (list-len items)) out
    (copy-list items (i32.add index 1) (list-push out (list-get items index)))))

; length/null? accept both quoted lists and typed lists, so dynamic code can
; walk either without first checking which kind of list it has.
(fn list-query? ((name string)) s32
  (i32.or (string=? name "length") (string=? name "null?")))

(fn list-count ((v value)) s32
  (value-case v
    ((sequence items) (list-len items))
    ((typed-list element items) (list-len items))
    ((bytes b) (bytes-len b))
    (else -1)))

(fn apply-list-query ((name string) (args (list value))) value
  (if (i32.ne (list-len args) 1) (failure (string-append name " expects one argument"))
    (let (count (list-count (list-get args 0)))
      (if (i32.lt_s count 0) (failure (string-append name " expects a list"))
        (if (string=? name "length") (integer count) (boolean (i32.eq count 0)))))))

; (error message) produces a failure, which aborts evaluation like any other error.
(fn apply-error ((args (list value))) value
  (if (i32.ne (list-len args) 1) (failure "error expects one argument")
    (value-case (list-get args 0)
      ((text message) (failure message))
      (else (failure (show (list-get args 0)))))))

(fn apply-builtin ((name string) (args (list value))) value
  (if (string=? name "list") (sequence args)
    (if (list-query? name) (apply-list-query name args)
    (if (string=? name "error") (apply-error args)
    (if (string=? name "not")
      (if (i32.ne (list-len args) 1) (failure "not expects one argument")
        (boolean (i32.eq (truthy? (list-get args 0)) 0)))
    (if (i32.or (string=? name "car") (string=? name "cdr"))
      (if (i32.ne (list-len args) 1) (failure "car/cdr expects one argument")
        (value-case (list-get args 0)
          ((sequence items)
            (if (i32.eq (list-len items) 0) (failure "car/cdr expects a nonempty list")
              (if (string=? name "car") (list-get items 0)
                (sequence (copy-list items 1 (list-new value))))))
          ; A typed list's cdr keeps its element type, so a walk over (list u8)
          ; bytes stays a byte list all the way down.
          ((typed-list element items)
            (if (i32.eq (list-len items) 0) (failure "car/cdr expects a nonempty list")
              (if (string=? name "car") (list-get items 0)
                (typed-list element (copy-list items 1 (list-new value))))))
          ((bytes b)
            (if (i32.eq (bytes-len b) 0) (failure "car/cdr expects a nonempty list")
              (if (string=? name "car") (bytes-ref b 0) (bytes (bytes-from b 1)))))
          (else (failure "car/cdr expects a list"))))
      (if (i32.ne (list-len args) 2) (failure "expected two arguments")
        (if (string=? name "cons")
          (value-case (list-get args 1)
            ((sequence items) (sequence (copy-list items 0 (list-push (list-new value) (list-get args 0)))))
            (else (failure "cons expects a list as its second argument")))
          (apply-numeric-builtin name (list-get args 0) (list-get args 1))))))))))

; A minimal local REPL boundary: source in, printed value (or diagnostic) out.
; Actual values and closures stay in the session heap. A Theater adapter can
; route the same text through actor I/O later, without changing the evaluator.
(export (fn evaluate ((source string)) string
  (evaluate-from source "")))

; Set up the session tables on first use: the first evaluation, or an inbound
; event that arrives before any evaluation.
(fn ensure-started () s32
  (if (global.get $started) 0
    (begin
      (global.set $bindings (list-new binding))
      (global.set $modules (list-new module))
      (global.set $current-module "main")
      (global.set $current-exports (list-new string))
      (global.set $current-imports (list-new binding))
      (global.set $current-source "")
      (global.set $types (list-new named-type))
      (register-mount-spec)
      (global.set $session-globals (list-new global-binding))
      (global.set $session-macros (list-new binding))
      (global.set $traits (list-new trait-definition))
      (global.set $instances (list-new trait-implementation))
      (global.set $declared-by (list-new binding))
      (global.set $contracts (list-new contract-entry))
      (global.set $reloading "")
      (global.set $redeclarable (list-new string))
      (global.set $events (list-new value))
      (global.set $event-limit 256)
      (global.set $handles (list-new host-handle))
      (global.set $cursors (list-new event-cursor))
      (global.set $started 1) 0)))

; base is the canonical source file, or empty for interactive input. Each input
; gets its own include-once set, matching one compiler expansion graph. A relative
; require at its top level names a file from the root (the daemon's boot list
; evaluates start files this way).
(export (fn evaluate-from ((source string) (base string)) string
  (evaluate-with source base (list-new string))))

; A start file named by a manifest's initial_state (0290): base is on the source
; stack, so its "./" and "../" requires name files next to it, as a module's do
; (#157), in a bundled package as on disk.
(fn evaluate-start ((source string) (base string)) string
  (evaluate-with source base (list-push (list-new string) base)))

(fn evaluate-with ((source string) (base string) (stack (list string))) string
  (begin
    (ensure-started)
    (start-steps)
    (global.set $include-seen (list-new string))
    (global.set $loading (list-new string))
    (global.set $source-stack stack)
    (if (string-len base) (begin (global.set $include-seen (list-push (global.get $include-seen) base)) 0) 0)
    (if (i32.gt_s (string-len source) (if (string-len base) 65536 4096)) "error: source exceeds input limit"
      (let (forms (expand-source source base 0))
        (utf8-safe
          (value-case forms
            ((sequence items)
              (let (expanded (prepare-macros items))
                (value-case expanded
                  ((sequence ready) (show (eval-body ready 0 (list-new binding) 0 1 (nil))))
                  (else (show expanded)))))
            (else (show forms))))))))
