; A persistent Lisp interpreter written in Wisp. Compile this module once and
; call evaluate for each input. No code generation happens during evaluation.
(include "reader.wisp")
(include "runtime.wisp")
(include "matching.wisp")
(include "forms.wisp")
(include "hints.wisp")
(include "places.wisp")
(include "compiled.wisp")
(include "declarations.wisp")
(include "inference.wisp")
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
(include "marshal.wisp")
(include "rpc.wisp")
(include "signatures.wisp")

(global $started s32 mut 0)
(global $bindings (list binding) mut 0)
(global $steps s32 mut 0)
; The limit the running evaluation or handler call obeys, and the one (step-limit N)
; sets. start-steps copies one to the other, so a runaway loop cannot raise its own.
; It is for a loop that never ends, not for one with a lot to do, so the default is the
; most (step-limit N) takes: see apply-step-limit for what sets that.
(global $step-limit s32 mut 20000000)
(global $next-step-limit s32 mut 20000000)
; The most steps any finished evaluation or handler call took, for (memory-stats).
(global $steps-most s32 mut 0)

(fn start-steps () s32
  (begin
    (if (i32.gt_s (global.get $steps) (global.get $steps-most)) (global.set $steps-most (global.get $steps)) 0)
    (global.set $steps 0)
    (take-copy-steps)
    (start-heap)
    (clear-failure-place)
    (global.set $step-limit (global.get $next-step-limit))
    (global.set $opened (list-new host-handle))
    0))

(fn lookup ((name string) (env (list binding))) value
  (let (local (lookup-local name env (i32.sub (list-len env) 1)))
    (if (failed? local) (lookup-root name (global.get $bindings)) local)))
; NAME in a module's bindings ROOT, or the builtin or the host record's accessor of that name.
(fn lookup-root ((name string) (root (list binding))) value
  (let (found (lookup-local name root (i32.sub (list-len root) 1)))
    (if (failed? found)
      (if (if (runtime-builtin? name) 1 (host-builtin? name)) (builtin name)
        (if (string=? name "nil") (nil)
          (host-accessor name (i32.sub (list-len (global.get $host-records)) 1))))
      found)))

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

; Whether the steps so far, with what the builtins since the last one copied, reach the limit.
(fn out-of-steps () s32
  (begin
    (global.set $steps (i32.add (global.get $steps) (take-copy-steps)))
    (i32.ge_s (global.get $steps) (global.get $step-limit))))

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
  (if (i32.ge_s depth 4096) (placed (failure "evaluation nesting limit") env)
    (if (if (out-of-steps) 1 (heap-short? 0s64)) (placed (limit-failure) env)
      (begin
        (global.set $steps (i32.add (global.get $steps) 1))
        (value-case expr
          ((integer-literal n) (placed (resolve-integer n expected) env))
          ((symbol name) (placed (lookup name env) env))
          ((identifier name key home) (placed (lookup-identifier name key home env) env))
          ((sequence items)
            (if (i32.eq (list-len items) 0) expr
              (eval-form items env depth top expected)))
          (else expr))))))

(fn eval-form ((items (list value)) (env (list binding)) (depth s32) (top s32) (expected string)) value
  (if (if (i32.eq (list-len items) 3) (string=? (symbol-name (list-get items 1)) ":") 0)
    (placed (eval-numeric-ascription items env depth) env)
    (if (quotation-prefix? (symbol-name (list-get items 0)))
      (placed (if (string=? (symbol-name (list-get items 0)) "quasiquote")
        (if (i32.eq (list-len items) 2)
          (qq-walk (list-get items 1) env depth 1 0)
          (failure "quasiquote expects one expression"))
        (failure "unquote is only supported inside quasiquote")) env)
      (eval-named-form items env depth top expected))))

(fn eval-named-form ((items (list value)) (env (list binding)) (depth s32) (top s32) (expected string)) value
  (if (symbol? (list-get items 0))
    (let (name (symbol-name (list-get items 0)))
      (if (string=? name "quote")
        (placed (if (i32.eq (list-len items) 2) (quote-value (list-get items 1)) (failure "quote expects one argument")) env)
        (if (string=? name "if") (eval-if items env depth expected)
          (if (string=? name "define") (placed (eval-define items env depth top) env)
            (if (string=? name "lambda") (placed (eval-lambda items env) env)
              (if (string=? name "let") (eval-let items env depth expected)
                (if (string=? name "begin") (eval-body-expected items 1 env depth top (nil) expected)
                  (if (logic-form? (list-get items 0) env) (eval-logic-form name items env depth expected)
                    (eval-declaration-or-call name items env depth top expected)))))))))
    (eval-call items env depth expected)))

(fn eval-declaration-or-call ((name string) (items (list value)) (env (list binding)) (depth s32) (top s32) (expected string)) value
  (if (global-form? name)
    (placed (if (string=? name "global") (declare-global items top) (eval-global-access name items env depth)) env)
    (if (collection-form? name) (placed (eval-collection-form name items env depth) env)
      (eval-declaration name items env depth top expected))))

(fn eval-declaration ((name string) (items (list value)) (env (list binding)) (depth s32) (top s32) (expected string)) value
  (if (string=? name "include") (placed (failure "include is only supported as a top-level source directive") env)
    (eval-named-declaration name items env depth top expected)))

(fn eval-named-declaration ((name string) (items (list value)) (env (list binding)) (depth s32) (top s32) (expected string)) value
  (if (string=? name "in-module") (placed (failure "in-module expects a direct session form") env)
  (if (string=? name "module") (placed (eval-module items depth top) env)
   (if (string=? name "provide") (placed (eval-provide items top) env)
   (if (string=? name "require") (placed (eval-require items top) env)
   (if (string=? name "reload") (placed (eval-reload items top) env)
    (if (string=? name "trait") (placed (declare-trait items top) env)
    (if (string=? name "derive") (placed (eval-derive items top) env)
      (if (string=? name "instance") (placed (declare-instance items top) env)
        (if (string=? name "fn") (placed (eval-fn items top) env)
          (if (string=? name "record") (placed (eval-record items top) env)
            (if (string=? name "variant") (placed (eval-variant items top) env)
              (if (string=? name "match") (eval-match items env depth expected)
                (if (string=? name "export") (placed (eval-export items env depth top) env)
                  (eval-call items env depth expected)))))))))))))))

(fn eval-if ((items (list value)) (env (list binding)) (depth s32) (expected string)) value
  (if (i32.ne (list-len items) 4) (placed (failure "if expects condition, then, else") env)
    (let (condition (eval (list-get items 1) env (i32.add depth 1) 0))
      (if (failed? condition) condition
        (eval-expected (list-get items (if (truthy? condition) 2 3)) env depth 0 expected)))))

; and / or / cond are core special forms, like if: they must not evaluate every
; operand, and their last operand (or the chosen cond body) is a tail position,
; so it carries depth unchanged. and/or return the deciding value itself.
; As in Scheme they are keywords a binding can shadow: code that defines its own
; and (say an (fn and ...) over i64.and) keeps calling it. For a name a macro introduced,
; that is a binding the macro made or its own module's, not one of the macro's user.
(fn logic-form? ((head value) (env (list binding))) s32
  (let (name (symbol-name head))
    (if (i32.or (string=? name "and") (i32.or (string=? name "or") (string=? name "cond")))
      (value-case head
        ((identifier id-name key home)
          (i32.and (i32.and (unbound-in? key env) (unbound-in? key (global.get $bindings)))
            (unbound-in? name (module-bindings home))))
        (else (i32.and (unbound-in? name env) (unbound-in? name (global.get $bindings)))))
      0)))
(fn unbound-in? ((name string) (env (list binding))) s32
  (failed? (lookup-local name env (i32.sub (list-len env) 1))))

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
          (placed (failure "cond expects clauses like (test body ...)") env)
          (if (string=? (symbol-name (list-get parts 0)) "else")
            (if (i32.ne index (i32.sub (list-len items) 1)) (placed (failure "cond else must be the last clause") env)
              (eval-body-expected parts 1 env depth 0 (nil) expected))
            (let (test (eval (list-get parts 0) env (i32.add depth 1) 0))
              (if (failed? test) test
                (if (truthy? test)
                  (if (i32.eq (list-len parts) 1) test (eval-body-expected parts 1 env depth 0 (nil) expected))
                  (eval-cond items (i32.add index 1) env depth expected))))))))))

; (define name value), or (define (name param ...) body ...) for
; (define name (lambda (param ...) body ...)).
(fn eval-define ((items (list value)) (env (list binding)) (depth s32) (top s32)) value
  (if (i32.eq top 0) (failure "define is only supported at top level")
    (let (header (if (i32.lt_s (list-len items) 2) (nil) (list-get items 1)))
      (if (if (sequence? header) (i32.gt_s (list-len (items-of header)) 0) 0)
        (if (i32.eq (symbol? (list-get (items-of header) 0)) 0) (failure "define expects (define (name param ...) body ...)")
          (if (i32.lt_s (list-len items) 3) (failure "define expects a body after (name param ...)")
            (publish-define (list-get (items-of header) 0)
              (eval-lambda (define-lambda (items-of header) items) env))))
        (if (i32.ne (list-len items) 3) (failure "define expects name and expression")
          (if (symbol? header)
            (publish-define header (eval (list-get items 2) env (i32.add depth 1) 0))
            (failure "define expects a symbol")))))))
(fn publish-define ((name value) (v value)) value
  (if (failed? v) v (publish (binding-key name) (name-closure (symbol-name name) v))))
; (lambda (param ...) body ...) from a define's (name param ...) and its items
(fn define-lambda ((header (list value)) (items (list value))) (list value)
  (copy-list items 2
    (list-push (list-push (list-new value) (symbol "lambda"))
      (sequence (copy-list header 1 (list-new value))))))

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
          (if (failed? checked) checked (closure params (body-form items 2) (lambda-env env) (global.get $current-module)))))
      (else (failure "lambda expects a parameter list")))))

; (let (name value) body ...) or (let (name : type value) body ...), and with several
; bindings (let ((name value) (name : type value) ...) body ...): what comes first in
; the parentheses, a name or a list, tells them apart. As in Scheme, several bindings'
; values are all evaluated outside the let, so none sees another.
; The body forms run in order (an implicit begin); the last one is in tail position.
(fn eval-let ((items (list value)) (env (list binding)) (depth s32) (expected string)) value
  (if (i32.lt_s (list-len items) 3) (placed (failure "let expects a binding and a body") env)
    (value-case (list-get items 1)
      ((sequence pair)
        (if (let-list? pair) (eval-let-list pair 0 items env env depth expected)
          (eval-let-binding pair items env depth expected)))
      (else (placed (failure "let expects (name value) or ((name value) ...); there is no named let, so define a function that calls itself") env)))))

; Are a let's parentheses a list of bindings, rather than one binding?
(fn let-list? ((pair (list value))) s32
  (if (i32.eq (list-len pair) 0) 1 (sequence? (list-get pair 0))))

(fn eval-let-binding ((pair (list value)) (items (list value)) (env (list binding)) (depth s32) (expected string)) value
  (let (v (placed (let-value pair env depth) env))
    (if (failed? v) v
      (eval-body-expected items 2 (extend-env env (binding (binding-key (list-get pair 0)) v)) depth 0 (nil) expected))))

; INNER is the body's environment so far; the values are evaluated in ENV.
(fn eval-let-list ((pairs (list value)) (index s32) (items (list value)) (env (list binding)) (inner (list binding)) (depth s32) (expected string)) value
  (if (i32.ge_s index (list-len pairs)) (eval-body-expected items 2 inner depth 0 (nil) expected)
    (let (pair (items-of (list-get pairs index)))
      (if (let-duplicate? pairs (i32.sub index 1) pair) (placed (failure "duplicate let binding") env)
        (let (v (placed (let-value pair env depth) env))
          (if (failed? v) v
            (eval-let-list pairs (i32.add index 1) items env
              (extend-env inner (binding (binding-key (list-get pair 0)) v)) depth expected)))))))
(fn let-duplicate? ((pairs (list value)) (index s32) (pair (list value))) s32
  (if (i32.or (i32.lt_s index 0) (i32.eq (list-len pair) 0)) 0
    (if (string=? (binding-key (list-get (items-of (list-get pairs index)) 0)) (binding-key (list-get pair 0))) 1
      (let-duplicate? pairs (i32.sub index 1) pair))))

; The value of one binding, (name value) or (name : type value), or why it is not one.
(fn let-value ((pair (list value)) (env (list binding)) (depth s32)) value
  (if (i32.or (i32.eq (list-len pair) 2)
        (if (i32.eq (list-len pair) 4)
          (i32.and (string=? (symbol-name (list-get pair 1)) ":") (known-type? (list-get pair 2) "")) 0))
    (if (symbol? (list-get pair 0))
      (let (raw (eval-expected (list-get pair (i32.sub (list-len pair) 1)) env (i32.add depth 1) 0
                  (if (i32.eq (list-len pair) 4) (symbol-name (list-get pair 2)) "")))
        (if (i32.eq (list-len pair) 4) (require-type raw (list-get pair 2)) raw))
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

; Introduced free identifiers resolve at the top level of the macro's own module, HOME,
; or through the selected trait dictionary. Neither the caller's locals nor its module's
; names can capture these references. A top-level name the expansion itself defined is
; under its key in the module that used the macro.
(fn lookup-identifier ((name string) (key string) (home string) (env (list binding))) value
  (let (local (lookup-local key env (i32.sub (list-len env) 1)))
    (if (failed? local)
      (let (root (lookup-local key (global.get $bindings) (i32.sub (list-len (global.get $bindings)) 1)))
        (if (failed? root)
          (let (method (lookup-local (string-append " trait:" name) env (i32.sub (list-len env) 1)))
            (if (failed? method) (lookup-root name (module-bindings home)) method)) root))
      local)))

(fn eval-call ((items (list value)) (env (list binding)) (depth s32) (expected string)) value
  (let (callee (eval (list-get items 0) env (i32.add depth 1) 0))
    (if (failed? callee) callee
      (let (arguments (if (needs-inference? callee)
              (eval-inferred-args items 1 env depth (list-new value) callee (peek-types items 1 env 0 (list-new value)) expected)
              (eval-args items 1 env depth (list-new value) callee)))
        (value-case arguments
          ((sequence args)
            (if (closure-takes? callee args) (apply-value callee args depth expected)
              (placed (apply-value callee args depth expected) env)))
          (else arguments))))))
; Is this a closure called with as many arguments as it takes? Its body is then in tail
; position and its errors are its own. Every other call either answers at once or runs a
; body that isn't in tail position, and an error it doesn't place is the caller's.
(fn closure-takes? ((callee value) (args (list value))) s32
  (value-case callee
    ((closure params body captured home) (i32.eq (list-len params) (list-len args)))
    (else 0)))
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
      (if (string-prefix? name "pkg:") (placed (package-call (substring name 4 (string-len name)) args) (package-env name 4))
      (if (host-builtin? name) (if (args-fit? args) (apply-host-builtin name args) (limit-failure))
        (if (collection-builtin? name) (apply-collection name args)
        (if (container-builtin? name) (apply-container name args)
          (if (numeric-primitive? name) (apply-numeric-primitive name args)
            (if (string-primitive? name) (apply-string name args) (apply-builtin name args))))))))
    ((typed-function params result body at) (apply-typed params result body at args depth))
    ((generic-function params result body vars constraints at) (apply-generic params result body vars constraints at args depth expected))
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
      (global.set $document (clean-document ""))
      (global.set $current-exports (list-new string))
      (global.set $current-imports (list-new imported))
      (global.set $current-source "")
      (global.set $types (list-new named-type))
      (global.set $host-records (list-new s32))
      (register-mount-spec)
      (global.set $session-globals (list-new global-binding))
      (global.set $session-macros (list-new binding))
      (global.set $macro-home "")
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

; An evaluation's end: its value and text, or the memory limit's failure and its text if
; printing met that. So this is where what a failed one opened is released.
(record answer (item value) (text string))
(fn printed ((v value)) answer
  (let (out (utf8-safe (show v)))
    (let (kept (finish-evaluation v))
      (answer kept (if (if (failed? kept) (i32.eq (failed? v) 0) 0) (show kept) out)))))

; An evaluation as data, for a program (the daemon, asked for "data"): TEXT is what
; evaluate answers. When it worked, TYPE is the value's type. When it failed, FAILED is
; true and the rest is where, "" or 0 for what isn't known: LINE and COLUMN (from 1) in
; FILE, or in the source given when FILE is "", and the FUNCTION and MODULE it was in.
(record evaluation (text string) (failed bool) (type string)
  (file string) (line s32) (column s32) (function string) (module string))
(fn evaluate-data ((source string)) evaluation
  (let (a (printed (evaluate-value source "" (list-new string))))
   (let (v (answer.item a))
    (if (failed? v)
      (begin
        (place-failed-form source)
        (evaluation (answer.text a) (bool 1) "" (utf8-safe (global.get $failure-file))
          (global.get $failure-line) (global.get $failure-column)
          (utf8-safe (global.get $failure-function)) (utf8-safe (global.get $failure-module))))
      (evaluation (answer.text a) (bool 0) (utf8-safe (value-type-name v)) "" 0 0 "" "")))))
; An error the reader didn't place is in the top-level form that was being evaluated.
(fn place-failed-form ((source string)) s32
  (if (i32.or (i32.or (global.get $failure-line) (string-len (global.get $failure-file))) (i32.lt_s (global.get $failure-form) 0)) 0
    (let (at (form-start source 0 (global.get $failure-form)))
      (if (i32.lt_s at 0) 0 (place-in-text source at)))))
; Where the form after COUNT others starts, or -1 when an include before it means the forms
; evaluated weren't the ones in SOURCE.
(fn form-start ((source string) (pos s32) (count s32)) s32
  (let (start (skip-space source pos))
    (if (i32.ge_s start (string-len source)) -1
      (let (one (read-one source start 0))
        (if (i32.or (failed? (read-result.item one)) (string=? (form-head (read-result.item one)) "include")) -1
          (if (i32.eq count 0) start (form-start source (read-result.next one) (i32.sub count 1))))))))

; A start file named by a manifest's initial_state (0290): base is on the source
; stack, so its "./" and "../" requires name files next to it, as a module's do
; (#157), in a bundled package as on disk.
(fn evaluate-start ((source string) (base string)) string
  (evaluate-with source base (list-push (list-new string) base)))

(fn evaluate-with ((source string) (base string) (stack (list string))) string
  (answer.text (printed (evaluate-value source base stack))))
(fn evaluate-value ((source string) (base string) (stack (list string))) value
  (begin
    (ensure-started)
    (start-steps)
    (global.set $include-seen (list-new string))
    (global.set $loading (list-new string))
    (global.set $source-stack stack)
    (if (string-len base) (begin (global.set $include-seen (list-push (global.get $include-seen) base)) 0) 0)
    (if (i32.gt_s (string-len source) (if (string-len base) 65536 4096)) (failure "source exceeds input limit")
      (let (forms (expand-source source base 0))
        (value-case forms
          ((sequence items) (eval-program items 0 0 (if (list-len (global.get $include-seen)) "" source)))
          (else forms))))))
