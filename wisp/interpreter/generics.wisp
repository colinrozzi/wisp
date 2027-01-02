; Runtime type inference: solve signatures from arguments, then evaluate one body.
(fn generic-type? ((ty value) (vars (list value))) s32
  (if (symbol? ty) (i32.or (type-variable? ty vars) (known-type? ty ""))
    (let (parts (items-of ty))
      (let (name (form-head ty))
        (if (if (i32.or (string=? name "list") (string=? name "option")) (i32.eq (list-len parts) 2)
              (if (string=? name "result") (i32.eq (list-len parts) 3)
                (if (string=? name "tuple") (i32.ge_s (list-len parts) 1)
                  (if (string=? name "->") (i32.ge_s (list-len parts) 2) 0))))
          (generic-types? parts 1 vars) 0)))))
(fn generic-types? ((types (list value)) (index s32) (vars (list value))) s32
  (if (i32.ge_s index (list-len types)) 1
    (if (generic-type? (list-get types index) vars) (generic-types? types (i32.add index 1) vars) 0)))
(fn substitute-type ((ty value) (bindings (list binding))) value
  (if (symbol? ty)
    (let (found (lookup-local (symbol-name ty) bindings (i32.sub (list-len bindings) 1)))
      (if (failed? found) ty found))
    (if (sequence? ty) (sequence (substitute-types (items-of ty) 0 bindings (list-new value))) ty)))
(fn substitute-types ((types (list value)) (index s32) (bindings (list binding)) (out (list value))) (list value)
  (if (i32.ge_s index (list-len types)) out
    (substitute-types types (i32.add index 1) bindings (list-push out (substitute-type (list-get types index) bindings)))))
(fn solved-vars? ((vars (list value)) (index s32) (bindings (list binding))) s32
  (if (i32.ge_s index (list-len vars)) 1
    (let (v (lookup-local (symbol-name (list-get vars index)) bindings (i32.sub (list-len bindings) 1)))
      (if (failed? v) 0 (solved-vars? vars (i32.add index 1) bindings)))))

; Normalize fn syntax for ordinary functions, generic functions, and instances.
(fn fn-shape ((items (list value)) (signature s32)) value
  (if (i32.lt_s (list-len items) (if signature 4 5)) (failure "incomplete function declaration")
    (let (ri (if (string=? (symbol-name (list-get items 3)) ":") 4 3))
      (if (i32.ge_s ri (list-len items)) (failure "missing function return type")
        (let (wi (i32.add ri 1))
          (let (has-where (if (i32.lt_s wi (list-len items)) (string=? (form-head (list-get items wi)) "where") 0))
            (if (i32.ne (list-len items) (i32.add ri (if signature 1 (i32.add 2 has-where))))
              (failure "invalid function declaration")
              (if (i32.eq (i32.and (symbol? (list-get items 1)) (sequence? (list-get items 2))) 0)
                (failure "invalid function name or parameters")
                (sequence (list-push (list-push (list-push (list-push (list-push (list-new value)
                  (list-get items 1)) (list-get items 2)) (list-get items ri))
                  (if has-where (list-get items wi) (nil)))
                  (if signature (nil) (ir-expr (list-get items (i32.sub (list-len items) 1)) (list-new binding)))))))))))))
(fn normalize-generic-fields ((fields (list value)) (index s32) (vars (list value)) (out (list value))) value
  (if (i32.ge_s index (list-len fields)) (sequence out)
    (let (parts (items-of (list-get fields index)))
      (if (i32.eq (i32.or (i32.eq (list-len parts) 2)
            (if (i32.eq (list-len parts) 3) (string=? (symbol-name (list-get parts 1)) ":") 0)) 0)
        (failure "expected typed function parameter")
        (let (name (list-get parts 0))
          (let (ty (resolve-type (list-get parts (i32.sub (list-len parts) 1)) ""))
            (if (i32.eq (i32.and (symbol? name) (generic-type? ty vars)) 0) (failure (type-diagnostic ty "invalid parameter name or type"))
              (if (field-present? out (binding-key name) 0 1) (failure "duplicate parameter")
                (normalize-generic-fields fields (i32.add index 1) vars (list-push out (sr-pair name ty)))))))))))
(fn where-vars ((entries (list value)) (index s32) (out (list value))) value
  (if (i32.ge_s index (list-len entries)) (sequence out)
    (let (entry (list-get entries index))
      (if (symbol? entry)
        (if (known-type? entry "") (failure "type parameter must not name a concrete type")
          (where-vars entries (i32.add index 1)
            (if (sr-symbol-in? (symbol-name entry) out 0) out (list-push out entry))))
        (let (parts (items-of entry))
          (let (trait (trait-index (form-head entry)))
            (if (i32.lt_s trait 0) (failure "unknown trait in where clause")
              (if (i32.ne (list-len parts) (i32.add 1 (list-len (trait-definition.vars (list-get (global.get $traits) trait)))))
                (failure "wrong number of trait type parameters")
                (let (vars (where-bare-vars parts 1 out))
                  (if (failed? vars) vars (where-vars entries (i32.add index 1) (items-of vars))))))))))))
(fn where-bare-vars ((parts (list value)) (index s32) (out (list value))) value
  (if (i32.ge_s index (list-len parts)) (sequence out)
    (let (v (list-get parts index))
      (if (i32.eq (symbol? v) 0) (failure "where constraints expect type parameters")
        (if (known-type? v "") (failure "where constraint expects a type parameter")
          (where-bare-vars parts (i32.add index 1)
            (if (sr-symbol-in? (symbol-name v) out 0) out (list-push out v))))))))
; The place of the function fn-shape gave PARTS of, declared in this module.
(fn function-place ((parts (list value))) value
  (place (symbol-name (list-get parts 0)) (global.get $current-module)))
(fn declare-function ((items (list value)) (top s32)) value
  (if (i32.eq top 0) (failure "fn is only supported at top level")
    (let (shape (fn-shape items 0))
      (if (failed? shape) shape
        (let (parts (items-of shape))
          (let (where (list-get parts 3))
            (let (vars (where-vars (items-of where) 1 (list-new value)))
              (if (failed? vars) vars
                (if (if (list-len (items-of where)) (i32.eq (list-len (items-of vars)) 0) 0)
                  (failure "generic function needs type parameters")
                  (let (params (normalize-generic-fields (items-of (list-get parts 1)) 0 (items-of vars) (list-new value)))
                    (if (failed? params) params
                      (let (result (resolve-type (list-get parts 2) ""))
                       (if (i32.eq (generic-type? result (items-of vars)) 0) (failure (type-diagnostic result "unsupported return type"))
                        (publish (binding-key (list-get parts 0))
                          (if (list-len (items-of where))
                            (generic-function (items-of params) result (as-body (list-get parts 4)) (items-of vars)
                              (copy-list (items-of where) 1 (list-new value)) (function-place parts))
                            (typed-function (items-of params) result (as-body (list-get parts 4)) (function-place parts)))))))))))))))))
(fn specialize-fields ((fields (list value)) (index s32) (bindings (list binding)) (out (list value))) (list value)
  (if (i32.ge_s index (list-len fields)) out
    (specialize-fields fields (i32.add index 1) bindings
      (list-push out (sr-pair (list-get (items-of (list-get fields index)) 0) (substitute-type (field-type (list-get fields index)) bindings))))))

; Replace type positions only; lexical variables and quoted data keep their names.
(fn specialize-body ((expr value) (bindings (list binding))) value
  (value-case expr
    ((code node origin)
      (code (match node
        ((branch test yes no)
          (branch (specialize-body test bindings) (specialize-body yes bindings) (specialize-body no bindings)))
        ((block body) (block (specialize-forms body 0 bindings (list-new value))))
        ((abstraction params body) (abstraction params (specialize-forms body 0 bindings (list-new value))))
        ((parallel-let group body)
          (parallel-let (specialize-lets group 0 bindings (list-new let-entry))
            (specialize-forms body 0 bindings (list-new value))))
        ((selection subject arms)
          (selection (specialize-body subject bindings) (specialize-arms arms 0 bindings (list-new match-arm))))
        ((cond-choice clauses call)
          (cond-choice (specialize-clauses clauses 1 bindings (list-push (list-new value) (list-get clauses 0)))
            (deferred-call (deferred-call.syntax call) (deferred-call.scope call) bindings)))
        ((invalid-code reason source) node)) origin))
    ((sequence items)
      (let (name (form-head expr))
        (if (i32.or (string=? name "quote") (string=? name "quasiquote")) expr
          (sequence (specialize-body-items items 0 name bindings (list-new value))))))
    (else expr)))
(fn specialized-call ((call deferred-call)) (list value)
  (let (items (call-reading call))
    (if (list-len (deferred-call.types call))
      (specialize-forms items 0 (deferred-call.types call) (list-new value)) items)))

(fn specialize-clauses ((xs (list value)) (i s32) (types (list binding)) (out (list value))) (list value)
  (if (i32.ge_s i (list-len xs)) out
    (let (clause (list-get xs i))
      (specialize-clauses xs (i32.add i 1) types
        (list-push out (if (sequence? clause)
          (sequence (specialize-forms (items-of clause) 0 types (list-new value))) clause))))))

(fn specialize-forms ((items (list value)) (i s32) (bindings (list binding)) (out (list value))) (list value)
  (if (i32.ge_s i (list-len items)) out
    (specialize-forms items (i32.add i 1) bindings (list-push out (specialize-body (list-get items i) bindings)))))
(fn specialize-arms ((arms (list match-arm)) (i s32) (bindings (list binding)) (out (list match-arm))) (list match-arm)
  (if (i32.ge_s i (list-len arms)) out
    (let (arm (list-get arms i))
      (specialize-arms arms (i32.add i 1) bindings
        (list-push out (match-arm (match-arm.pattern arm) (specialize-body (match-arm.body arm) bindings)))))))
(fn specialize-body-items ((items (list value)) (index s32) (name string) (bindings (list binding)) (out (list value))) (list value)
  (if (i32.ge_s index (list-len items)) out
    (let (item (list-get items index))
      (let (type-position
        (if (i32.or (string=? name "list-new") (string=? name "none")) (i32.eq index 1)
          (if (string=? name "some") (i32.and (i32.eq (list-len items) 3) (i32.eq index 1))
          (if (i32.or (string=? name "ok") (string=? name "err")) (i32.and (i32.eq (list-len items) 4) (i32.or (i32.eq index 1) (i32.eq index 2)))
            (if (if (i32.eq (list-len items) 3) (string=? (symbol-name (list-get items 1)) ":") 0) (i32.eq index 2) 0)))))
        (let (next (if type-position (substitute-type item bindings)
          (specialize-body item bindings)))
          (specialize-body-items items (i32.add index 1) name bindings (list-push out next)))))))
(fn specialize-lets ((pairs (list let-entry)) (index s32) (bindings (list binding)) (out (list let-entry))) (list let-entry)
  (if (i32.ge_s index (list-len pairs)) out
    (let (entry (list-get pairs index))
      (let (ty (match (let-entry.type entry)
                  ((inferred) (inferred))
                  ((declared t) (declared (substitute-type t bindings)))))
        (specialize-lets pairs (i32.add index 1) bindings
          (list-push out (let-entry (let-entry.slot entry) ty
            (specialize-body (let-entry.initializer entry) bindings))))))))

(fn apply-generic ((params (list value)) (result value) (body function-body) (vars (list value)) (constraints (list value)) (at value) (args (list value)) (depth s32) (expected string)) value
  (let (state (infer-generic params result vars (argument-value-types args 0 (list-new value)) expected))
    (if (string-len (type-solution.error state)) (failure (type-solution.error state))
      (let (bindings (type-solution.bindings state))
        (if (i32.eq (solved-vars? vars 0 bindings) 0) (failure "cannot infer all type parameters")
          (let (dictionary (constraint-methods constraints 0 bindings (list-new binding)))
            (if (string-len (type-solution.error dictionary)) (failure (type-solution.error dictionary))
              (let (concrete (specialize-fields params 0 bindings (list-new value)))
                (let (checked (check-arguments (schema-types concrete 0 (list-new value)) args 0))
                  (if (failed? checked) checked
                    (let (ret (substitute-type result bindings))
                      (let (env (typed-bindings concrete args 0 (list-push (type-solution.bindings dictionary) (place-binding at))))
                        (placed (require-type (eval-expected (specialize-body (body-expression body) bindings)
                          env (i32.add depth 1) 0 (symbol-name ret)) ret) env)))))))))))))
