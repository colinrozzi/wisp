; The plain lists among a call's arguments, as the types the callee declares (t-16ed9b).
;
; (list "a") holds values, not a type, and marshals as a tuple, which a callee that declares
; list<string> refuses. Its description (rpc.describe) says what each parameter is, so such a
; list becomes one of that type, as it does in a record's field. The callee is asked only
; when an argument has a plain list in it, and what it doesn't describe is sent as it is.
; Theater's describe.rs has the description's shape.

; The field NAME of a record unmarshal-plain read, or nil.
(fn plain-field ((v value) (name string)) value
  (value-case v ((open-variant tn cn tag fields) (plain-field-from fields name 0)) (else (nil))))
(fn plain-field-from ((fields (list value)) (name string) (i s32)) value
  (if (i32.ge_s i (list-len fields)) (nil)
    (let (pair (items-of (list-get fields i)))
      (if (string=? (symbol-name (list-get pair 0)) name) (list-get pair 1)
        (plain-field-from fields name (i32.add i 1))))))
(fn plain-items ((v value) (name string)) (list value) (list-items-any (plain-field v name)))
(fn plain-text ((v value) (name string)) string (as-string (plain-field v name)))

; What ACTOR's exports are, or nil if it can't say.
(fn callee-description ((actor string)) value
  (let (answer (unmarshal-plain (describe actor)))
    (value-case answer
      ((compound ty case-name fields) (if (string=? case-name "ok") (list-get fields 0) (nil)))
      (else (nil)))))
(fn described-function ((functions (list value)) (name string) (i s32)) value
  (if (i32.ge_s i (list-len functions)) (nil)
    (if (string=? (plain-text (list-get functions i) "name") name) (list-get functions i)
      (described-function functions name (i32.add i 1)))))

; The definition of the type NAME as FUNCTION sees it: its own or its interface's before
; another's (FOUND, so far).
(fn described-type ((types (list value)) (name string) (function value) (i s32) (found value)) value
  (if (i32.ge_s i (list-len types)) found
    (let (def (list-get types i))
      (if (string=? (plain-text def "name") name)
        (let (scope (plain-text def "scope"))
          (if (i32.or (string=? scope (plain-text function "name")) (string=? scope (plain-text function "interface"))) def
            (described-type types name function (i32.add i 1) def)))
        (described-type types name function (i32.add i 1) found)))))

; A described type as the interpreter writes one: string, (list string). An alias is what it
; stands for; DEPTH stops one that stands for itself.
(fn declared-type ((ref value) (types (list value)) (function value) (depth s32)) value
  (value-case ref
    ((open-variant tn case-name tag parts)
      (cond
        ((i32.ge_s depth 32) (symbol "value"))
        ((string=? case-name "scalar") (symbol (as-string (list-get parts 0))))
        ((string=? case-name "unit") (sequence (list-push (list-new value) (symbol "tuple"))))
        ((string=? case-name "value") (symbol "value"))
        ((i32.or (string=? case-name "ref") (string=? case-name "app"))
          (let (segments (plain-items (list-get parts 0) "segments"))
            (let (name (if (list-len segments) (as-string (list-get segments (i32.sub (list-len segments) 1))) "value"))
              (value-case (plain-field (described-type types name function 0 (nil)) "def")
                ((open-variant body-type body tag target)
                  (if (string=? body "alias") (declared-type (list-get target 0) types function (i32.add depth 1))
                    (symbol name)))
                (else (symbol name))))))
        (else
          (sequence (declared-types (if (string=? case-name "tuple") (list-items-any (list-get parts 0)) parts)
            types function (i32.add depth 1) 0 (list-push (list-new value) (symbol case-name)))))))
    (else (symbol "value"))))
(fn declared-types ((refs (list value)) (types (list value)) (function value) (depth s32) (i s32) (out (list value))) (list value)
  (if (i32.ge_s i (list-len refs)) out
    (declared-types refs types function depth (i32.add i 1)
      (list-push out (declared-type (list-get refs i) types function depth)))))

; Is V a plain list, or an option or a result with one in it? A vector and a map are sent as
; plain lists.
(fn plain-list? ((v value)) s32
  (value-case v
    ((sequence items) 1) ((vector-value items) 1) ((map-value t) 1)
    ((compound ty case-name fields) (if (string=? case-name "tuple") 0 (plain-list-in? fields 0)))
    (else 0)))
(fn plain-list-in? ((items (list value)) (i s32)) s32
  (if (i32.ge_s i (list-len items)) 0
    (if (plain-list? (list-get items i)) 1 (plain-list-in? items (i32.add i 1)))))

(fn not-declared ((v value) (ty value)) value
  (failure (string-append (describe-value v 0) (str3 " where " (show-type ty) " goes"))))

; V as a TY, a failure if it can't be one. Only what a list needs is judged: what is typed
; already, and a type with a name, are the callee's to check.
(fn fit-declared ((v value) (ty value)) value
  (value-case v
    ((sequence items) (fit-items v items ty))
    ((vector-value items) (fit-items v items ty))
    ((map-value t) (fit-items v (items-of (map-pairs t)) ty))
    ((typed-list element items) (if (scalar-type? ty) (not-declared v ty) v))
    ((bytes b) (if (scalar-type? ty) (not-declared v ty) v))
    ((compound actual case-name fields)
      (if (scalar-type? ty) (not-declared v ty)
        (if (plain-list? v) (fit-payload v case-name fields ty) v)))
    ((aggregate name id case-name fields) (if (scalar-type? ty) (not-declared v ty) v))
    ((open-variant name case-name tag fields) (if (scalar-type? ty) (not-declared v ty) v))
    (else
      (if (scalar-type? ty) (if (item-fits? v ty) (typed-item v ty) (not-declared v ty))
        (if (string-len (form-head ty)) (not-declared v ty) v)))))
(fn scalar-type? ((ty value)) s32
  (if (symbol? ty) (i32.ne (tag-of-type ty) 0) 0))
(fn fit-items ((v value) (items (list value)) (ty value)) value
  (let (head (form-head ty))
    (cond
      ((string=? head "list")
        (let (element (list-get (items-of ty) 1))
          (let (typed (fit-each items (list-push (list-new value) element) 0 0 (list-new value)))
            (if (failed? typed) typed (typed-list element (items-of typed))))))
      ((string=? head "tuple")
        (if (i32.eq (list-len items) (i32.sub (list-len (items-of ty)) 1))
          (fit-each items (items-of ty) 1 0 (list-new value))
          (not-declared v ty)))
      ((scalar-type? ty) (not-declared v ty))
      (else v))))
; Each item as its type: the one in TYPES at AT for the first, and the next for the next if
; there is one for each (AT is 1, past a tuple's head).
(fn fit-each ((items (list value)) (types (list value)) (at s32) (i s32) (out (list value))) value
  (if (i32.ge_s i (list-len items)) (sequence out)
    (let (item (fit-declared (list-get items i) (list-get types (if at (i32.add at i) 0))))
      (if (failed? item) item (fit-each items types at (i32.add i 1) (list-push out item))))))
; some, ok or err with a plain list in it.
(fn fit-payload ((v value) (case-name string) (fields (list value)) (ty value)) value
  (let (head (form-head ty))
    (let (at (cond
               ((string=? case-name "some") (string=? head "option"))
               ((string=? case-name "ok") (string=? head "result"))
               ((string=? case-name "err") (if (string=? head "result") 2 0))
               (else 0)))
      (if (i32.eq at 0) v
        (let (payload (fit-declared (list-get fields 0) (list-get (items-of ty) at)))
          (if (failed? payload) payload (compound ty case-name (list-push (list-new value) payload))))))))

; ARGS for a call of FUNCTION, as a sequence, or a failure that names the parameter.
(fn call-arguments ((actor string) (name string) (args (list value))) value
  (if (i32.eq (plain-list-in? args 0) 0) (sequence args)
    (let (description (callee-description actor))
      (let (function (described-function (plain-items description "exports") name 0))
        (let (params (plain-items function "params"))
          (if (i32.ne (list-len params) (list-len args)) (sequence args)
            (fit-arguments args params (plain-items description "types") function 0 (list-new value))))))))
(fn fit-arguments ((args (list value)) (params (list value)) (types (list value)) (function value) (i s32) (out (list value))) value
  (if (i32.ge_s i (list-len args)) (sequence out)
    (let (arg (list-get args i))
      (if (i32.eq (plain-list? arg) 0) (fit-arguments args params types function (i32.add i 1) (list-push out arg))
        (let (ty (declared-type (plain-field (list-get params i) "type") types function 0))
          (let (typed (fit-declared arg ty))
            (value-case typed
              ((failure why)
                (failure (string-append "call: " (string-append (plain-text (list-get params i) "name")
                  (string-append " of " (string-append (plain-text function "name")
                    (string-append " takes " (string-append (show-type ty) (string-append ", and got " why)))))))))
              (else (fit-arguments args params types function (i32.add i 1) (list-push out typed))))))))))
