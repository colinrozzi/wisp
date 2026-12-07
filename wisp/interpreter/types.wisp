; Declarations and runtime type checks for the initial compiled-source subset.
(global $types (list named-type) mut 0)

(fn find-type-index ((name string) (index s32)) s32
  (if (i32.lt_s index 0) -1
    (if (string=? name (named-type.name (list-get (global.get $types) index))) index
      (find-type-index name (i32.sub index 1)))))

(fn type-index ((name string)) s32
  (find-type-index name (i32.sub (list-len (global.get $types)) 1)))

(fn known-type? ((ty value) (self string)) s32
  (if (symbol? ty)
    (let (name (symbol-name ty))
      (i32.or (i32.or (numeric-type? name) (i32.or (string=? name "string") (i32.or (string=? name "u8") (i32.or (string=? name "bool") (i32.or (string=? name "u64") (string=? name "unit"))))))
        (i32.or (string=? name self) (i32.ge_s (type-index name) 0))))
    (value-case ty ((sequence parts) (known-compound-type? parts self)) (else 0))))

(fn value-has-type? ((v value) (ty value)) s32
  (if (function-type? ty) (callable-compatible? v ty)
    (let (name (symbol-name ty))
      (value-case v
        ((integer n) (string=? name "s32"))
        ((byte-value n) (string=? name "u8"))
        ((boolean b) (string=? name "bool"))
        ((u64-value n) (string=? name "u64"))
        ((u32-value n) (string=? name "u32"))
        ((wide-integer n) (string=? name "s64"))
        ((single n) (string=? name "f32"))
        ((double n) (string=? name "f64"))
        ((typed-list element items) (same-type? (unary-type "list" element) ty))
        ((bytes b) (same-type? (unary-type "list" (symbol "u8")) ty))
        ((compound actual case-name fields) (same-type? actual ty))
        ((text s) (string=? name "string"))
        ((aggregate type-name id case-name fields)
          (let (index (type-index name))
            (if (i32.lt_s index 0) 0
              (i32.eq id (named-type.id (list-get (global.get $types) index))))))
        (else 0)))))

(fn require-type ((v value) (ty value)) value
  (if (failed? v) v
    (if (value-has-type? v ty) (checked-argument v ty)
      (failure (string-append "expected " (show ty))))))

; Both (name type) and (name : type) declarations normalize to (name type).
(fn normalize-field ((field value) (self string)) value
  (let (parts (items-of field))
    (if (i32.or (i32.eq (list-len parts) 2)
          (if (i32.eq (list-len parts) 3) (string=? (symbol-name (list-get parts 1)) ":") 0))
      (let (name (list-get parts 0))
        (let (ty (list-get parts (i32.sub (list-len parts) 1)))
          (if (i32.and (symbol? name) (known-type? ty self))
            (sequence (list-push (list-push (list-new value) name) ty))
            (failure "invalid name or unsupported type in declaration"))))
      (failure "expected (name type) or (name : type)"))))

(fn field-name ((field value)) string (symbol-name (list-get (items-of field) 0)))
(fn field-type ((field value)) value (list-get (items-of field) 1))

(fn check-arguments ((types (list value)) (args (list value)) (index s32)) value
  (if (i32.ne (list-len types) (list-len args)) (failure "wrong number of arguments")
    (if (i32.ge_s index (list-len args)) (nil)
      (let (checked (require-type (list-get args index) (list-get types index)))
        (if (failed? checked) checked (check-arguments types args (i32.add index 1)))))))

; Preserve function contracts when values enter a record or another function.
(fn wrap-arguments ((types (list value)) (args (list value)) (index s32) (out (list value))) (list value)
  (if (i32.ge_s index (list-len args)) out
    (wrap-arguments types args (i32.add index 1)
      (list-push out (checked-argument (list-get args index) (list-get types index))))))

(fn schema-types ((fields (list value)) (index s32) (out (list value))) (list value)
  (if (i32.ge_s index (list-len fields)) out
    (schema-types fields (i32.add index 1) (list-push out (field-type (list-get fields index))))))

(fn typed-bindings ((params (list value)) (args (list value)) (index s32) (env (list binding))) (list binding)
  (if (i32.ge_s index (list-len params)) env
    (typed-bindings params args (i32.add index 1)
      (list-push env (binding (binding-key (list-get (items-of (list-get params index)) 0)) (checked-argument (list-get args index) (field-type (list-get params index))))))))

(fn declaration-tail ((items (list value))) (list value)
  (copy-list items 2 (list-new value)))

(fn validate-case-types ((items (list value)) (index s32) (self string)) s32
  (if (i32.ge_s index (list-len items)) 1
    (if (known-type? (list-get items index) self)
      (validate-case-types items (i32.add index 1) self) 0)))

(fn case-present? ((cases (list value)) (name string) (end s32)) s32
  (if (i32.lt_s end 0) 0
    (if (string=? (symbol-name (list-get (items-of (list-get cases end)) 0)) name) 1
      (case-present? cases name (i32.sub end 1)))))

(fn validate-cases ((cases (list value)) (index s32) (self string)) value
  (if (i32.ge_s index (list-len cases)) (nil)
    (let (parts (items-of (list-get cases index)))
      (if (i32.eq (list-len parts) 0) (failure "variant expects nonempty case declarations")
        (let (name (symbol-name (list-get parts 0)))
          (if (i32.or (string=? name "") (case-present? cases name (i32.sub index 1)))
            (failure "invalid or duplicate variant case")
            (if (validate-case-types parts 1 self) (validate-cases cases (i32.add index 1) self)
              (failure "unsupported variant payload type"))))))))

(fn apply-constructor ((name string) (id s32) (case-name string) (types (list value)) (args (list value))) value
  (let (checked (check-arguments types args 0))
    (if (failed? checked) checked (aggregate name id case-name (wrap-arguments types args 0 (list-new value))))))

(fn apply-field ((name string) (id s32) (index s32) (args (list value))) value
  (if (i32.ne (list-len args) 1) (failure "field access expects one argument")
    (value-case (list-get args 0)
      ((aggregate actual-name actual-id case-name fields)
        (if (i32.eq id actual-id) (list-get fields index)
          (failure (string-append "expected record " name))))
      (else (failure (string-append "expected record " name))))))

