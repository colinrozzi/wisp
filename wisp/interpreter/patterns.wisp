; What `match` does with a pattern, for the evaluator (matching.wisp) and for compiled
; Wisp (wisp/compiler/src/emit.rs) alike. A pattern is (case part ...), each part a name,
; which binds that field, _, which takes any field and binds nothing, or a pattern the field
; has to match.

; The cases V's type has, each (case-name field-type ...). A record has one, named after it,
; so (match r ((point x y) ...)) takes it apart as it would a one-case variant.
(fn match-cases ((v value)) value
  (value-case v
    ((compound ty case-name fields)
      (let (cases (compound-cases ty))
        (if (i32.eq (list-len cases) 0) (failure "match expects an option, result, or variant") (sequence cases))))
    ((aggregate name id case-name fields)
      (let (ty (list-get (global.get $types) id))
        (sequence (if (named-type.variant? ty) (named-type.schema ty)
          (list-push (list-new value)
            (sequence (record-field-types (named-type.schema ty) 0 (list-push (list-new value) (symbol name)))))))))
    (else (failure "match expects an option, result, variant, or record"))))
(fn record-field-types ((schema (list value)) (index s32) (acc (list value))) (list value)
  (if (i32.ge_s index (list-len schema)) acc
    (record-field-types schema (i32.add index 1) (list-push acc (field-type (list-get schema index))))))
(fn find-case ((cases (list value)) (name string) (index s32)) (list value)
  (if (i32.ge_s index (list-len cases)) (list-new value)
    (let (parts (items-of (list-get cases index)))
      (if (string=? name (symbol-name (list-get parts 0))) parts
        (find-case cases name (i32.add index 1))))))
(fn matched-case ((v value)) string
  (value-case v ((compound ty case-name fields) case-name) ((aggregate name id case-name fields) case-name) (else "")))
(fn matched-fields ((v value)) (list value)
  (value-case v ((compound ty case-name fields) fields) ((aggregate name id case-name fields) fields) (else (list-new value))))

(fn pattern-failure ((message string) (pattern value)) value
  (failure (string-append message (string-append ": " (show (quote-value pattern))))))

; Why PATTERN can't match a value like V, which has CASES, or nil. A part is checked against
; the field it is for, so only when V is of the pattern's case.
(fn pattern-problem ((pattern value) (v value) (cases (list value))) value
  (let (parts (items-of pattern))
    (let (name (symbol-name (list-get parts 0)))
      (let (case (find-case cases name 0))
        (if (i32.eq (list-len case) 0) (pattern-failure "unknown variant case in match" pattern)
          (if (i32.ne (list-len case) (list-len parts)) (pattern-failure "wrong number of pattern bindings" pattern)
            (if (string=? name (matched-case v)) (parts-problem parts (matched-fields v) 1) (nil))))))))
(fn parts-problem ((parts (list value)) (fields (list value)) (index s32)) value
  (if (i32.ge_s index (list-len parts)) (nil)
    (let (problem (part-problem (list-get parts index) (list-get fields (i32.sub index 1))))
      (if (failed? problem) problem (parts-problem parts fields (i32.add index 1))))))
(fn part-problem ((part value) (field value)) value
  (if (sequence? part)
    (let (cases (match-cases field))
      (value-case cases
        ((failure message) (pattern-failure message part))
        (else (pattern-problem part field (items-of cases)))))
    (nil)))
(fn patterns-problem ((patterns (list value)) (index s32) (v value) (cases (list value))) value
  (if (i32.ge_s index (list-len patterns)) (nil)
    (let (problem (pattern-problem (list-get patterns index) v cases))
      (if (failed? problem) problem (patterns-problem patterns (i32.add index 1) v cases)))))

(fn pattern-matches? ((pattern value) (v value)) s32
  (let (parts (items-of pattern))
    (if (string=? (symbol-name (list-get parts 0)) (matched-case v))
      (parts-match? parts (matched-fields v) 1) 0)))
(fn parts-match? ((parts (list value)) (fields (list value)) (index s32)) s32
  (if (i32.ge_s index (list-len parts)) 1
    (let (part (list-get parts index))
      (if (if (sequence? part) (pattern-matches? part (list-get fields (i32.sub index 1))) 1)
        (parts-match? parts fields (i32.add index 1)) 0))))

(fn wildcard? ((part value)) s32 (string=? (symbol-name part) "_"))

; The names PATTERN binds, and what it binds them to in V, which it matches: in the order
; they are written, whatever their depth.
(fn pattern-names ((pattern value)) (list value) (names-from (items-of pattern) 1 (list-new value)))
(fn names-from ((parts (list value)) (index s32) (out (list value))) (list value)
  (if (i32.ge_s index (list-len parts)) out
    (let (part (list-get parts index))
      (names-from parts (i32.add index 1)
        (if (sequence? part) (names-from (items-of part) 1 out) (if (wildcard? part) out (list-push out part)))))))
(fn pattern-values ((pattern value) (v value)) (list value)
  (values-from (items-of pattern) (matched-fields v) 1 (list-new value)))
(fn values-from ((parts (list value)) (fields (list value)) (index s32) (out (list value))) (list value)
  (if (i32.ge_s index (list-len parts)) out
    (let (part (list-get parts index))
      (let (field (list-get fields (i32.sub index 1)))
        (values-from parts fields (i32.add index 1)
          (if (sequence? part) (values-from (items-of part) (matched-fields field) 1 out)
            (if (wildcard? part) out (list-push out field))))))))
