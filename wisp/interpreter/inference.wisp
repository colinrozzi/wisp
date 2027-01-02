; Inferring a call's argument types from its forms before evaluating them: it reads the
; session's bindings, so it is the evaluator's (runtime.wisp; compiler plan M1). Moved
; from call-types.wisp.

; (from call-types.wisp)
(fn peek-value ((expr value) (env (list binding))) value
  (value-case expr
    ((symbol name) (lookup name env)) ((identifier name key home) (lookup-identifier name key home env))
    (else (failure "not a binding"))))

; (from call-types.wisp)
(fn peek-type ((expr value) (env (list binding)) (depth s32)) value
  (if (i32.ge_s depth 32) (nil)
    (if (symbol? expr) (argument-value-type (peek-value expr env))
      (value-case expr
        ((integer-literal n) (nil))
        ((code node origin)
          (match node
            ((block body) (if (list-len body)
              (peek-type (list-get body (i32.sub (list-len body) 1)) env (i32.add depth 1)) (nil)))
            ((branch test yes no) (nil))
            ((abstraction params body) (nil))
            ((parallel-let names body) (nil))
            ((selection subject arms) (nil))
            ((cond-choice clauses call)
              (if (logic-form? (list-get clauses 0) env) (nil)
                (peek-call-type (specialized-call call) env (i32.add depth 1))))
            ((invalid-code reason source) (nil))))
        ((sequence items) (peek-form-type items env (i32.add depth 1)))
        (else (argument-value-type expr))))))

; (from call-types.wisp)
(fn peek-form-type ((items (list value)) (env (list binding)) (depth s32)) value
  (let (special (peek-special-type items env depth))
    (if (unknown-type? special) (peek-call-type items env depth) special)))

; (from call-types.wisp)
(fn peek-special-type ((items (list value)) (env (list binding)) (depth s32)) value
  (if (i32.lt_s (list-len items) 2) (nil)
    (let (name (symbol-name (list-get items 0)))
      (if (string=? name "begin") (peek-type (list-get items (i32.sub (list-len items) 1)) env depth)
        (if (string=? name "global.get")
          (let (index (global-index (symbol-name (list-get items 1))))
            (if (i32.ge_s index 0) (global-binding.type (list-get (global.get $session-globals) index)) (nil)))
          (if (i32.or (string=? name "list-push") (string=? name "list-get"))
            (let (ty (peek-type (list-get items 1) env depth))
              (if (string=? (form-head ty) "list")
                (if (string=? name "list-push") ty (list-get (items-of ty) 1)) (nil)))
            (nil)))))))

; (from call-types.wisp)
(fn peek-call-type ((items (list value)) (env (list binding)) (depth s32)) value
  (if (i32.eq (list-len items) 0) (nil)
    (let (name (symbol-name (list-get items 0)))
      (if (i32.and (i32.eq (list-len items) 2) (string=? name "list-new")) (unary-type "list" (list-get items 1))
        (if (cast-type? name) (symbol name)
          (if (numeric-primitive? name) (primitive-result-type name)
            (if (if (i32.eq (list-len items) 3) (string=? (symbol-name (list-get items 1)) ":") 0) (list-get items 2)
              (let (callee (peek-value (list-get items 0) env))
                (let (actual (callable-type callee))
                  (if (function-type? actual) (function-result actual)
                    (value-case callee
                      ((generic-function params result body vars constraints at)
                        (let (state (infer-generic params result vars (peek-types items 1 env depth (list-new value)) ""))
                          (let (ret (substitute-type result (type-solution.bindings state)))
                            (if (known-type? ret "") ret (nil)))))
                      ((trait-method trait method)
                        (let (selected (resolve-method trait method (peek-types items 1 env depth (list-new value)) ""))
                          (let (ty (callable-type selected)) (if (function-type? ty) (function-result ty) (nil)))))
                      (else (nil)))))))))))))

; (from call-types.wisp)
(fn peek-types ((items (list value)) (index s32) (env (list binding)) (depth s32) (out (list value))) (list value)
  (if (i32.ge_s index (list-len items)) out
    (peek-types items (i32.add index 1) env depth (list-push out (peek-type (list-get items index) env depth)))))

; (from call-types.wisp)
(fn inferred-argument-type ((callee value) (actuals (list value)) (index s32) (expected string)) string
  (value-case callee
    ((generic-function params result body vars constraints at)
      (if (i32.ge_s index (list-len params)) ""
        (let (state (infer-generic params result vars actuals expected))
          (let (ty (substitute-type (field-type (list-get params index)) (type-solution.bindings state)))
            (if (known-type? ty "") (symbol-name ty) "")))))
    ((trait-method trait method)
      (let (candidates (trait-candidates trait method actuals expected 0 (list-new value)))
        (if (i32.eq (list-len candidates) 0) ""
          (common-argument-type candidates 1 index (argument-type (list-get candidates 0) index)))))
    (else "")))

; (from call-types.wisp)
(fn eval-inferred-args ((items (list value)) (index s32) (env (list binding)) (depth s32) (args (list value)) (callee value) (hints (list value)) (expected string)) value
  (if (i32.ge_s index (list-len items)) (sequence args)
    (let (hint (inferred-argument-type callee (merged-argument-types hints args 0 (list-new value)) (i32.sub index 1) expected))
      (let (v (eval-expected (list-get items index) env (i32.add depth 1) 0
                (if (string-len hint) hint (call-argument-type callee args (i32.sub index 1)))))
        (if (failed? v) v
          (eval-inferred-args items (i32.add index 1) env depth (list-push args v) callee hints expected))))))

; (from call-types.wisp)
; Wasm s32 operands also accept u8. Preserve a known byte-producing signature
; during generic inference; the primitive converts the value at its boundary.
(fn operand-hint ((callee value) (expr value) (env (list binding)) (hint string)) string
  (value-case callee
    ((builtin name)
      (if (i32.and (string=? hint "s32") (i32.and (numeric-primitive? name) (i32.eq (cast-type? name) 0)))
        (if (string=? (symbol-name (peek-type expr env 0)) "u8") "u8" hint) hint))
    (else hint)))
