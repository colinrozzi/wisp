; Declaring things in the session: fn, record, variant, export, and calling a typed fn.
; They bind names and evaluate bodies, so they are the evaluator's, not the runtime's
; (runtime.wisp; compiler plan M1). Moved from types.wisp.

; (from types.wisp)
(fn field-present? ((fields (list value)) (name string) (index s32) (keyed s32)) s32
  (if (i32.ge_s index (list-len fields)) 0
    (if (string=? (declaration-key (list-get fields index) keyed) name) 1
      (field-present? fields name (i32.add index 1) keyed))))

; (from types.wisp)
(fn normalize-fields ((fields (list value)) (index s32) (out (list value)) (self string) (keyed s32)) value
  (if (i32.ge_s index (list-len fields)) (sequence out)
    (let (field (normalize-field (list-get fields index) self))
      (if (failed? field) field
        (if (field-present? out (declaration-key field keyed) 0 keyed) (failure "duplicate field or parameter")
          (normalize-fields fields (i32.add index 1) (list-push out field) self keyed))))))

; (from types.wisp)
; Redefinition replaces the old binding, so $bindings is bounded by distinct names.
(fn publish ((name string) (v value)) value
  (begin
    (shadow-import name)
    (global.set $bindings (upsert-binding (global.get $bindings) name v)) v))
; Publish NAME, which a declaration that AT names makes: its own name, or one like POINT.x.
; When a macro from another module introduced AT, the template's own uses of NAME look in
; that module, not here, so give them this one under the key they carry.
(fn publish-declared ((at value) (name string) (v value)) value
  (begin
    (value-case at
      ((identifier declared key home)
        (if (string=? home (global.get $current-module)) (nil)
          (publish (string-append (key-scope declared key) name) v)))
      (else (nil)))
    (publish name v)))

; Introduced declarations and their accessors share one expansion scope.
; Publish only the scoped key, leaving any caller namesake untouched.
(fn publish-record-member ((at value) (name string) (v value)) value
  (value-case at
    ((identifier declared key home) (publish (string-append (key-scope declared key) name) v))
    (else (publish name v))))

; (from types.wisp)
(fn eval-fn ((items (list value)) (top s32)) value
  (declare-function items top))

; (from types.wisp)
(fn apply-typed ((params (list value)) (result value) (body function-body) (at value) (args (list value)) (depth s32)) value
  (let (previous (global.get $current-module))
    (value-case at
      ((identifier n key home)
        (if (if (string=? previous home) 1 (i32.eq (module-loaded? home) 0))
          (apply-typed-here params result body at args depth)
          (begin
            (switch-module home)
            (let (answer (apply-typed-here params result body at args depth))
              (begin (switch-module previous) answer)))))
      (else (apply-typed-here params result body at args depth)))))

(fn apply-typed-here ((params (list value)) (result value) (body function-body) (at value) (args (list value)) (depth s32)) value
  (let (checked (check-arguments (schema-types params 0 (list-new value)) args 0))
    (if (failed? checked) checked
      (let (env (typed-bindings params args 0 (list-push (list-new binding) (place-binding at))))
        (placed (require-type (eval-expected (body-expression body) env (i32.add depth 1) 0 (symbol-name result)) result) env)))))

; (from types.wisp)
(fn add-accessors ((at value) (name string) (id s32) (fields (list value)) (index s32)) value
  (if (i32.ge_s index (list-len fields)) (nil)
    (begin
      (publish-record-member at (string-append name (string-append "." (field-name (list-get fields index))))
        (field-reader name id index))
      (add-accessors at name id fields (i32.add index 1)))))

; The records hosts have answered, by type id. A type is the session's, not a module's, so
; the accessors of these are names everywhere (host-accessor), unless something there
; defines the name: whichever module the first one arrived in, all can read it.
(global $host-records (list s32) mut 0)
; marshal.wisp gave a host's record the type ID. (A compiled package defines this as
; nothing: its code reads fields its own way.)
(fn record-arrived ((id s32)) value
  (begin
    (if (host-record-at id 0) 0
      (begin (global.set $host-records (list-push (global.get $host-records) id)) 0))
    (nil)))
(fn host-record-at ((id s32) (index s32)) s32
  (if (i32.ge_s index (list-len (global.get $host-records))) 0
    (if (i32.eq id (list-get (global.get $host-records) index)) 1 (host-record-at id (i32.add index 1)))))
; The accessor NAME (ticket.title) of a host's record, the newest that has it, or unbound.
(fn host-accessor ((name string) (index s32)) value
  (if (i32.lt_s index 0) (unbound-symbol name)
    (let (t (list-get (global.get $types) (list-get (global.get $host-records) index)))
      (let (prefix (string-append (named-type.name t) "."))
        (let (field (if (string-prefix? name prefix)
                      (field-index (named-type.schema t) (substring name (string-len prefix) (string-len name)) 0) -1))
          (if (i32.lt_s field 0) (host-accessor name (i32.sub index 1))
            (field-reader (named-type.name t) (named-type.id t) field)))))))
(fn field-index ((fields (list value)) (name string) (index s32)) s32
  (if (i32.ge_s index (list-len fields)) -1
    (if (string=? name (field-name (list-get fields index))) index (field-index fields name (i32.add index 1)))))

; (from types.wisp)
(fn eval-record ((items (list value)) (top s32)) value
  (if (i32.eq top 0) (failure "record is only supported at top level")
    (if (i32.lt_s (list-len items) 2) (failure "record expects a name")
      (let (name (record-site items (binding-key (list-get items 1))))
        (let (prior (if (string-len (declarer (type-key name))) -1
                      (owned-type-index name (global.get $current-module) (i32.sub (list-len (global.get $types)) 1))))
          (if (i32.or (string=? name "") (if (i32.lt_s prior 0) (type-name-taken? name) 0))
            (failure "invalid or already defined type name")
            (let (checked (normalize-fields (declaration-tail items) 0 (list-new value) name 0))
              (if (failed? checked) checked
                (install-record (list-get items 1) name (items-of checked) prior)))))))))

(fn install-record ((at value) (name string) (fields (list value)) (prior s32)) value
  (let (problem (if (i32.lt_s prior 0) (nil) (check-package-schema prior name fields)))
    (if (failed? problem) problem
      (let (id (if (i32.lt_s prior 0) (declare-type name (symbol-name at) 0 fields)
                  (begin (declared! (type-key name)) prior)))
        (let (label (symbol-name at))
          (begin
            (publish-record-member at label (constructor label id label (schema-types fields 0 (list-new value))))
            (add-accessors at label id fields 0)))))))

; (from types.wisp)
(fn add-constructors ((name string) (id s32) (cases (list value)) (index s32)) value
  (if (i32.ge_s index (list-len cases)) (nil)
    (let (parts (items-of (list-get cases index)))
      (let (case-name (symbol-name (list-get parts 0)))
        (begin
          (publish-declared (list-get parts 0) case-name (constructor name id case-name (resolve-components parts name 1 (list-new value))))
          (add-constructors name id cases (i32.add index 1)))))))

; (from types.wisp)
(fn eval-variant ((items (list value)) (top s32)) value
  (if (i32.eq top 0) (failure "variant is only supported at top level")
    (if (i32.lt_s (list-len items) 3) (failure "variant expects a name and cases")
      (let (name (symbol-name (list-get items 1)))
        (if (i32.or (string=? name "") (type-name-taken? name))
          (failure "invalid or already defined type name")
          (let (cases (declaration-tail items))
            (let (checked (validate-cases cases 0 name))
              (if (failed? checked) checked
                (let (id (declare-type name name 1 cases))
                  (begin
                    (add-constructors name id cases 0)))))))))))

; (from types.wisp)
(fn eval-export ((items (list value)) (env (list binding)) (depth s32) (top s32)) value
  (if (i32.eq top 0) (failure "export is only supported at top level")
    (if (i32.eq (list-len items) 2)
      (let (item (list-get items 1))
        (if (symbol? item) (nil)
          (let (parts (items-of item))
            (if (i32.eq (list-len parts) 0) (failure "export expects a function")
              (if (string=? (symbol-name (list-get parts 0)) "fn")
                (eval-fn parts top) (failure "export expects a function"))))))
      (if (i32.eq (list-len items) 3)
        (value-case (list-get items 1)
          ((text alias)
            (let (parts (items-of (list-get items 2)))
              (if (i32.eq (list-len parts) 0) (failure "export expects a function")
                (if (string=? (symbol-name (list-get parts 0)) "fn")
                  (eval-fn parts top) (failure "export expects a function")))))
          (else (failure "export alias must be a string")))
        (failure "invalid export")))))

; (from types.wisp)
(fn declaration-key ((field value) (keyed s32)) string
  (if keyed (binding-key (list-get (items-of field) 0)) (field-name field)))
