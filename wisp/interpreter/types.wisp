; Declarations and runtime type checks for the initial compiled-source subset.
(global $types (list named-type) mut 0)

(global $bindings (list binding) mut 0)
(global $current-module string mut 0)

; The registry tracks identity, independently of what is in scope.
(fn owned-type-index ((name string) (owner string) (index s32)) s32
  (if (i32.lt_s index 0) -1
    (let (t (list-get (global.get $types) index))
      (if (if (string=? name (named-type.name t)) (string=? owner (named-type.owner t)) 0)
        index (owned-type-index name owner (i32.sub index 1))))))

; Only visible constructors can supply a bare spelling. Multiple aliases
; of one constructor still identify a single declaration. -2 means ambiguous.
(fn visible-type-index ((name string) (env (list binding)) (i s32) (found s32)) s32
  (if (i32.lt_s i 0) found
    (let (next (value-case (binding.item (list-get env i))
                  ((constructor label id tag fields)
                    (if (string=? name (named-type.name (list-get (global.get $types) id)))
                      (if (i32.or (i32.lt_s found 0) (i32.eq found id)) id -2) found))
                  (else found)))
      (if (i32.eq next -2) -2 (visible-type-index name env (i32.sub i 1) next)))))

(fn type-aliases ((name string) (env (list binding)) (i s32) (out string)) string
  (if (i32.ge_s i (list-len env)) out
    (let (entry (list-get env i))
      (type-aliases name env (i32.add i 1)
        (value-case (binding.item entry)
          ((constructor label id tag fields)
            (if (string=? name (named-type.name (list-get (global.get $types) id)))
              (string-append (if (string-len out) (string-append out " or ") "") (binding.name entry)) out))
          (else out))))))

(fn type-problem ((name string) (fallback string)) string
  (if (i32.eq (type-index name) -2)
    (string-append name (string-append " is ambiguous: use " (type-aliases name (global.get $bindings) 0 "")))
    fallback))

; Errors on composite types should point at the ambiguous leaf.
(fn type-diagnostic ((ty value) (fallback string)) string
  (let (why (ambiguous-type ty))
    (if (string-len why) why fallback)))
(fn ambiguous-type ((ty value)) string
  (if (sequence? ty) (ambiguous-component (items-of ty) 1)
    (type-problem (symbol-name ty) "")))
(fn ambiguous-component ((xs (list value)) (i s32)) string
  (if (i32.ge_s i (list-len xs)) ""
    (let (why (ambiguous-type (list-get xs i)))
      (if (string-len why) why (ambiguous-component xs (i32.add i 1))))))

(fn type-index ((name string)) s32
  (let (last (i32.sub (list-len (global.get $types)) 1))
    (let (own (owned-type-index name (global.get $current-module) last))
      (if (i32.ge_s own 0) own
        (let (host (owned-type-index name "" last))
          (if (i32.or (i32.ge_s host 0) (i32.eq (string-len (global.get $current-module)) 0)) host
            (let (env (global.get $bindings))
              (let (i (i32.sub (list-len env) 1))
                (value-case (lookup-local name env i)
                  ((constructor label id tag fields) (if (string=? label tag) id (visible-type-index name env i -1)))
                  (else (visible-type-index name env i -1)))))))))))

(fn primitive-type-name? ((name string)) s32
  (i32.or (cast-type? name) (i32.or (string=? name "string") (i32.or (string=? name "bool") (string=? name "unit")))))

(include "resolved-types.wisp")

(fn known-type? ((ty value) (self string)) s32
  (if (symbol? ty)
    (let (name (symbol-name ty))
      (i32.or (primitive-type-name? name)
        (i32.or (string=? name self) (i32.ge_s (reference-index ty) 0))))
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
        ((u16-value n) (string=? name "u16"))
        ((sequence items) (if (string=? (form-head ty) "list") (items-fit? items (list-get (items-of ty) 1) 0) 0))
        ((wide-integer n) (string=? name "s64"))
        ((single n) (string=? name "f32"))
        ((double n) (string=? name "f64"))
        ((typed-list element items) (same-type? (unary-type "list" element) ty))
        ((bytes b) (same-type? (unary-type "list" (symbol "u8")) ty))
        ((compound actual case-name fields) (same-type? actual ty))
        ((text s) (string=? name "string"))
        ((aggregate type-name id case-name fields)
          (let (index (reference-index ty))
            (if (i32.lt_s index 0) 0
              (i32.eq id (named-type.id (list-get (global.get $types) index))))))
        (else 0)))))

; An untyped list, from (list ...) or a quote, has the type list<T> if each item has type T.
; checked-argument then makes it one. A byte list takes an s32 in range, as list-push does.
(fn items-fit? ((items (list value)) (element value) (index s32)) s32
  (if (i32.ge_s index (list-len items)) 1
    (if (item-fits? (list-get items index) element) (items-fit? items element (i32.add index 1)) 0)))
(fn item-fits? ((v value) (element value)) s32
  (if (value-has-type? v element) 1
    (if (string=? (symbol-name element) "u8")
      (value-case v ((integer n) (i32.and (i32.ge_s n 0) (i32.le_s n 255))) (else 0)) 0)))
(fn typed-items ((items (list value)) (element value) (index s32) (out (list value))) (list value)
  (if (i32.ge_s index (list-len items)) out
    (typed-items items element (i32.add index 1) (list-push out (typed-item (list-get items index) element)))))
(fn typed-item ((v value) (element value)) value
  (if (string=? (symbol-name element) "u8") (value-case v ((integer n) (byte-value n)) (else v))
    (checked-argument v element)))

(fn require-type ((v value) (ty value)) value
  (if (failed? v) v
    (if (value-has-type? v ty) (checked-argument v ty)
      (failure (string-append "expected " (show-type ty))))))

; A type as it is written: list<string>, fn<s32 -> s32>.
(fn show-type ((ty value)) string
  (let (parts (items-of ty))
    (if (i32.eq (list-len parts) 0) (show ty)
      (if (function-type? ty) (string-append "fn<" (show-function-type parts 1 ""))
        (string-append (show (list-get parts 0)) (string-append "<" (show-types parts 1 "")))))))
(fn show-types ((parts (list value)) (index s32) (out string)) string
  (if (i32.ge_s index (list-len parts)) (string-append out ">")
    (show-types parts (i32.add index 1)
      (string-append out (string-append (if (i32.eq index 1) "" " ") (show-type (list-get parts index)))))))
(fn show-function-type ((parts (list value)) (index s32) (out string)) string
  (if (i32.eq index (i32.sub (list-len parts) 1))
    (string-append out (string-append "-> " (string-append (show-type (list-get parts index)) ">")))
    (show-function-type parts (i32.add index 1) (string-append out (string-append (show-type (list-get parts index)) " ")))))

; Both (name type) and (name : type) declarations normalize to (name type).
(fn normalize-field ((field value) (self string)) value
  (let (parts (items-of field))
    (if (i32.or (i32.eq (list-len parts) 2)
          (if (i32.eq (list-len parts) 3) (string=? (symbol-name (list-get parts 1)) ":") 0))
      (let (name (list-get parts 0))
        (let (ty (resolve-type (list-get parts (i32.sub (list-len parts) 1)) self))
          (if (i32.eq (symbol? name) 0) (failure (string-append "expected a name in " (show (quote-value field))))
            (if (known-type? ty self) (sequence (list-push (list-push (list-new value) name) ty))
              (failure (string-append (symbol-name name) (string-append ": " (type-diagnostic ty (string-append "unsupported type " (show-type (quote-value ty)))))))))))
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
              (failure (type-diagnostic (sequence parts) "unsupported variant payload type")))))))))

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

