; Read signature metadata without evaluating expressions. This lets later
; arguments guide earlier constants/methods while effects still run left to right.
(fn callable-type ((v value)) value
  (value-case v
    ((typed-function params result body at) (function-type (schema-types params 0 (list-new value)) result))
    ((checked-function target params result) (function-type params result))
    ((constructor name id case-name types) (function-type types (nominal-at id)))
    ((field-reader name id index)
      (function-type (list-push (list-new value) (nominal-at id))
        (field-type (list-get (named-type.schema (list-get (global.get $types) id)) index))))
    (else (nil))))
(fn callable? ((v value)) s32
  (value-case v
    ((closure params body env home) 1) ((typed-function params result body at) 1)
    ((generic-function params result body vars constraints at) 1)
    ((checked-function target params result) 1) ((trait-method trait method) 1)
    ((contracted target c name provider) 1)
    ((builtin name) 1) ((constructor name id case-name types) 1) ((field-reader name id index) 1)
    (else 0)))
(fn callable-compatible? ((v value) (ty value)) s32
  (if (i32.eq (callable? v) 0) 0
    (let (actual (callable-type v))
      (if (unknown-type? actual)
        (value-case v
          ((closure params body env home) (i32.eq (list-len params) (list-len (function-params ty))))
          ((generic-function params result body vars constraints at)
            (let (solution (unify-type (function-type (schema-types params 0 (list-new value)) result) ty vars (empty-solution)))
              (i32.eq (string-len (type-solution.error solution)) 0)))
          ((trait-method trait method)
            (i32.eq (failed? (resolve-method trait method (function-params ty) (symbol-name (function-result ty)))) 0))
          (else 1))
        (same-type? actual ty)))))
; V, which has type TY, as a value of that type: a function keeps its contract, and an
; untyped list becomes a typed one.
(fn checked-argument ((v value) (ty value)) value
  (if (function-type? ty)
    (value-case v ((checked-function target params result) v)
      (else (checked-function v (function-params ty) (function-result ty))))
    (value-case v
      ((sequence items)
        (if (string=? (form-head ty) "list")
          (let (element (list-get (items-of ty) 1)) (typed-list element (typed-items items element 0 (list-new value)))) v))
      (else v))))
(fn argument-value-type ((v value)) value
  (let (ty (value-type v)) (if (failed? ty) (callable-type v) ty)))
(fn argument-value-types ((args (list value)) (index s32) (out (list value))) (list value)
  (if (i32.ge_s index (list-len args)) out
    (argument-value-types args (i32.add index 1) (list-push out (argument-value-type (list-get args index))))))
(fn float-comparison? ((name string)) s32
  (if (i32.eq (string-len name) 6)
    (let (op (substring name 4 6))
      (i32.and (float-type? (substring name 0 3))
        (i32.or (i32.or (string=? op "eq") (string=? op "ne"))
          (i32.or (i32.or (string=? op "lt") (string=? op "gt"))
            (i32.or (string=? op "le") (string=? op "ge")))))) 0))
(fn primitive-result-type ((name string)) value
  (if (i32.or (i32-comparison? name) (i32.or (i64-comparison? name) (float-comparison? name))) (symbol "s32")
    (if (i32.ge_s (string-len name) 3)
      (let (prefix (substring name 0 3))
        (if (string=? prefix "i32") (symbol "s32")
          (if (string=? prefix "i64") (symbol "s64")
            (if (string=? prefix "f32") (symbol "f32") (if (string=? prefix "f64") (symbol "f64") (nil)))))) (nil))))
(fn merged-argument-types ((hints (list value)) (args (list value)) (index s32) (out (list value))) (list value)
  (if (i32.ge_s index (list-len hints)) out
    (merged-argument-types hints args (i32.add index 1)
      (list-push out (if (i32.lt_s index (list-len args)) (argument-value-type (list-get args index)) (list-get hints index))))))
(fn common-argument-type ((candidates (list value)) (index s32) (param s32) (expected string)) string
  (if (i32.ge_s index (list-len candidates)) expected
    (if (string=? expected (argument-type (list-get candidates index) param))
      (common-argument-type candidates (i32.add index 1) param expected) "")))
(fn needs-inference? ((callee value)) s32
  (value-case callee ((generic-function params result body vars constraints at) 1) ((trait-method trait method) 1) (else 0)))

