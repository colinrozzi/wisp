; Contracts on a module's provides (docs/changes/WISP-COMPILER.md, "Contracts: a
; module's interface"; M0):
;
;   (provide (contract-out (event-parse (-> string string string (list string)))))
;
; A contracted provide is bound into a requiring module wrapped (`contracted`), so
; a call from another module checks its arguments and its result against the
; contract; calls inside the providing module use the plain function and cost
; nothing. A violation is an error naming who broke the contract: the caller for
; an argument, the providing module for the result.
;
; The contract language is the Wisp <-> Pack mapping: s32 s64 u16 u32 u64 f32 f64 bool
; string bytes, (list c), (option c), (result c e), (tuple c ...), and the declared
; records and variants by name; refinements (and c (max-len n) (one-of v ...));
; and, interpreted only, (or c ...) (beck: the compiler refuses an or outside a
; variant). No function contracts inside an argument.
;
; The contracts live in $contracts, one entry per (module, name), as the quoted
; (-> ...) form: the data the compiler (M2) reads for a package's interface.

(record contract-entry (module string) (name string) (contract value))
(global $contracts (list contract-entry) mut 0)

(fn contract-base? ((n string)) s32
  (i32.or (i32.or (i32.or (string=? n "s32") (string=? n "s64"))
            (i32.or (string=? n "u16") (i32.or (string=? n "u32") (string=? n "u64"))))
    (i32.or (i32.or (string=? n "f32") (string=? n "f64"))
      (i32.or (string=? n "bool") (i32.or (string=? n "string") (string=? n "bytes"))))))

(fn contract-head ((items (list value))) string
  (if (list-len items) (symbol-name (list-get items 0)) ""))

; Why C isn't a contract, or "". With STRICT, a type name must be declared (at the
; end of a module's load, when its records and variants exist); without, any name
; passes (provide usually comes first in a module).
(fn contract-problem ((c value) (strict s32)) string
  (value-case c
    ((symbol n) (contract-name-problem n strict))
    ((identifier n key home) (contract-name-problem n strict))
    ((sequence items) (contract-form-problem items strict))
    (else (string-append "not a contract: " (show c)))))
(fn contract-name-problem ((n string) (strict s32)) string
  (if (contract-base? n) ""
    (if (i32.eq strict 0) ""
      (if (i32.ge_s (type-index n) 0) "" (string-append "unknown type " n)))))
(fn contracts-problem ((items (list value)) (index s32) (strict s32)) string
  (if (i32.ge_s index (list-len items)) ""
    (let (p (contract-problem (list-get items index) strict))
      (if (string-len p) p (contracts-problem items (i32.add index 1) strict)))))
(fn contract-form-problem ((items (list value)) (strict s32)) string
  (let (head (contract-head items))
    (let (n (list-len items))
      (if (i32.or (string=? head "list") (string=? head "option"))
        (if (i32.eq n 2) (contract-problem (list-get items 1) strict) (string-append head " takes one contract"))
      (if (string=? head "result")
        (if (i32.eq n 3) (contracts-problem items 1 strict) "result takes two contracts")
      (if (string=? head "tuple") (contracts-problem items 1 strict)
      (if (string=? head "or")
        (if (i32.ge_s n 2) (contracts-problem items 1 strict) "or takes at least one contract")
      (if (string=? head "and")
        (if (i32.ge_s n 2)
          (let (p (contract-problem (list-get items 1) strict))
            (if (string-len p) p (refinements-problem items 2)))
          "and takes a contract and refinements")
      (if (string=? head "->") "a function contract can't be an argument's or a result's"
        (string-append "not a contract: " (show (sequence items))))))))))))
(fn refinements-problem ((items (list value)) (index s32)) string
  (if (i32.ge_s index (list-len items)) ""
    (let (p (refinement-problem (list-get items index)))
      (if (string-len p) p (refinements-problem items (i32.add index 1))))))
(fn refinement-problem ((r value)) string
  (let (items (items-of r))
    (let (head (contract-head items))
      (if (string=? head "max-len")
        (if (i32.eq (list-len items) 2)
          (value-case (list-get items 1) ((integer m) (if (i32.lt_s m 0) "max-len takes a count" "")) (else "max-len takes a count"))
          "max-len takes a count")
        (if (string=? head "one-of")
          (if (i32.ge_s (list-len items) 2) "" "one-of takes at least one value")
          (string-append "not a refinement: " (show r)))))))

; ---- the table ---------------------------------------------------------------

(fn contract-index ((module-name string) (name string) (index s32)) s32
  (if (i32.lt_s index 0) -1
    (let (e (list-get (global.get $contracts) index))
      (if (i32.and (string=? (contract-entry.module e) module-name) (string=? (contract-entry.name e) name)) index
        (contract-index module-name name (i32.sub index 1))))))
(fn find-contract ((module-name string) (name string)) s32
  (contract-index module-name name (i32.sub (list-len (global.get $contracts)) 1)))
(fn keep-contracts ((entries (list contract-entry)) (index s32) (module-name string) (name string) (out (list contract-entry))) (list contract-entry)
  (if (i32.ge_s index (list-len entries)) out
    (let (e (list-get entries index))
      (keep-contracts entries (i32.add index 1) module-name name
        (if (i32.and (string=? (contract-entry.module e) module-name)
                     (i32.or (i32.eq (string-len name) 0) (string=? (contract-entry.name e) name)))
          out (list-push out e))))))
(fn set-contract ((module-name string) (name string) (c value)) s32
  (begin
    (global.set $contracts
      (list-push (keep-contracts (global.get $contracts) 0 module-name name (list-new contract-entry))
        (contract-entry module-name name c)))
    0))
; A module's contracts go when its body is evaluated afresh (a load or a reload),
; so a contract its new version dropped doesn't stay on the name.
(fn forget-contracts ((module-name string)) s32
  (begin
    (global.set $contracts (keep-contracts (global.get $contracts) 0 module-name "" (list-new contract-entry)))
    0))

; The first of MODULE's contracts naming an undeclared type, as a failure, or nil.
(fn module-contracts-problem ((module-name string)) value
  (module-contracts-problem-at module-name 0))
(fn module-contracts-problem-at ((module-name string) (index s32)) value
  (if (i32.ge_s index (list-len (global.get $contracts))) (nil)
    (let (e (list-get (global.get $contracts) index))
      (let (p (if (string=? (contract-entry.module e) module-name) (contract-problem-in-function (contract-entry.contract e)) ""))
        (if (string-len p)
          (failure (string-append "contract-out: " (string-append (contract-entry.name e) (string-append ": " p))))
          (module-contracts-problem-at module-name (i32.add index 1)))))))
(fn contract-problem-in-function ((c value)) string
  (let (items (items-of c)) (contracts-problem items 1 1)))

; ---- (provide (contract-out (name contract) ...)) -----------------------------

(fn contract-out? ((v value)) s32
  (value-case v ((sequence items) (string=? (contract-head items) "contract-out")) (else 0)))

(fn add-contracts ((entries (list value)) (index s32)) value
  (if (i32.ge_s index (list-len entries)) (nil)
    (let (entry (items-of (list-get entries index)))
      (if (if (i32.ne (list-len entry) 2) 1 (i32.eq (symbol? (list-get entry 0)) 0))
        (failure "contract-out expects (name contract) entries")
        (let (name (symbol-name (list-get entry 0)))
         (if (i32.eq (unbound-in? name (global.get $session-macros)) 0) (macro-contract-problem name)
          (let (c (quote-value (list-get entry 1)))
            (if (failed? c) (failure (string-append "contract-out: " (string-append name (string-append ": " (failure-message c)))))
              (let (items (items-of c))
                (if (i32.or (i32.lt_s (list-len items) 2) (i32.eq (string=? (contract-head items) "->") 0))
                  (failure (string-append "contract-out: " (string-append name ": a contract here is (-> argument ... result)")))
                  (let (p (contracts-problem items 1 0))
                    (if (string-len p) (failure (string-append "contract-out: " (string-append name (string-append ": " p))))
                      (begin
                        (set-contract (global.get $current-module) name c)
                        (global.set $current-exports
                          (if (name-member? (global.get $current-exports) 0 name) (global.get $current-exports)
                            (list-push (global.get $current-exports) name)))
                        (add-contracts entries (i32.add index 1)))))))))))))))

; NAME from SOURCE as a requiring module sees it: wrapped if contracted.
(fn contract-wrap ((source string) (name string) (v value)) value
  (if (failed? v) v
    (let (index (find-contract source name))
      (if (i32.lt_s index 0) v
        (value-case v
          ((contracted target c n provider) v)
          (else (contracted v (contract-entry.contract (list-get (global.get $contracts) index)) name source)))))))

; ---- checking ------------------------------------------------------------------

(fn contract-admits? ((c value) (v value) (depth s32)) s32
  (if (i32.ge_s depth 4096) 0
    (value-case c
      ((symbol n) (contract-name-admits? n v))
      ((identifier n key home) (contract-name-admits? n v))
      ((sequence items) (contract-form-admits? items v (i32.add depth 1)))
      (else 0))))
(fn contract-name-admits? ((n string) (v value)) s32
  (if (string=? n "s32") (value-case v ((integer i) 1) (else 0))
  (if (string=? n "s64") (value-case v ((wide-integer i) 1) ((integer i) 1) (else 0))
  (if (string=? n "u32") (value-case v ((u32-value i) 1) (else 0))
  (if (string=? n "u16") (value-case v ((u16-value i) 1) (else 0))
  (if (string=? n "u64") (value-case v ((u64-value i) 1) (else 0))
  (if (string=? n "f64") (value-case v ((double d) 1) (else 0))
  (if (string=? n "f32") (value-case v ((single d) 1) (else 0))
  (if (string=? n "bool") (value-case v ((boolean b) 1) (else 0))
  (if (string=? n "string") (value-case v ((text s) 1) (else 0))
  (if (string=? n "bytes")
    (value-case v ((bytes b) 1) ((typed-list element items) (string=? (symbol-name element) "u8")) (else 0))
    (let (index (type-index n))
      (if (i32.lt_s index 0) 0
        (value-case v
          ((aggregate type-name id case-name fields) (i32.eq id (named-type.id (list-get (global.get $types) index))))
          (else 0)))))))))))))))
(fn list-value? ((v value)) s32
  (value-case v ((sequence items) 1) ((typed-list element items) 1) ((bytes b) 1) (else 0)))
(fn all-admit? ((c value) (items (list value)) (index s32) (depth s32)) s32
  (if (i32.ge_s index (list-len items)) 1
    (if (contract-admits? c (list-get items index) depth) (all-admit? c items (i32.add index 1) depth) 0)))
(fn each-admits? ((cs (list value)) (ci s32) (items (list value)) (index s32) (depth s32)) s32
  (if (i32.ge_s index (list-len items)) 1
    (if (contract-admits? (list-get cs ci) (list-get items index) depth)
      (each-admits? cs (i32.add ci 1) items (i32.add index 1) depth) 0)))
(fn any-admits? ((cs (list value)) (index s32) (v value) (depth s32)) s32
  (if (i32.ge_s index (list-len cs)) 0
    (if (contract-admits? (list-get cs index) v depth) 1 (any-admits? cs (i32.add index 1) v depth))))
(fn contract-form-admits? ((items (list value)) (v value) (depth s32)) s32
  (let (head (contract-head items))
    (if (string=? head "list")
      (if (list-value? v) (all-admit? (list-get items 1) (list-items-any v) 0 depth) 0)
    (if (string=? head "option")
      (value-case v
        ((compound ty case-name fields)
          (if (string=? case-name "none") 1
            (if (string=? case-name "some") (contract-admits? (list-get items 1) (list-get fields 0) depth) 0)))
        (else 0))
    (if (string=? head "result")
      (value-case v
        ((compound ty case-name fields)
          (if (string=? case-name "ok") (contract-admits? (list-get items 1) (list-get fields 0) depth)
            (if (string=? case-name "err") (contract-admits? (list-get items 2) (list-get fields 0) depth) 0)))
        (else 0))
    (if (string=? head "tuple")
      (value-case v
        ((compound ty case-name fields)
          (if (i32.and (string=? case-name "tuple") (i32.eq (list-len fields) (i32.sub (list-len items) 1)))
            (each-admits? items 1 fields 0 depth) 0))
        (else 0))
    (if (string=? head "or") (any-admits? items 1 v depth)
    (if (string=? head "and")
      (if (contract-admits? (list-get items 1) v depth) (refinements-hold? items 2 v depth) 0)
      0))))))))
(fn refinements-hold? ((items (list value)) (index s32) (v value) (depth s32)) s32
  (if (i32.ge_s index (list-len items)) 1
    (if (refinement-holds? (list-get items index) v depth) (refinements-hold? items (i32.add index 1) v depth) 0)))
(fn value-length ((v value)) s32
  (value-case v
    ((text s) (string-len s))
    ((sequence items) (list-len items))
    ((typed-list element items) (list-len items))
    ((bytes b) (bytes-len b))
    (else -1)))
(fn one-of-holds? ((items (list value)) (index s32) (v value) (depth s32)) s32
  (if (i32.ge_s index (list-len items)) 0
    (if (i32.eq (values-equal v (list-get items index) depth) 1) 1 (one-of-holds? items (i32.add index 1) v depth))))
(fn refinement-holds? ((r value) (v value) (depth s32)) s32
  (let (items (items-of r))
    (let (head (contract-head items))
      (if (string=? head "max-len")
        (value-case (list-get items 1)
          ((integer m) (let (len (value-length v)) (i32.and (i32.ge_s len 0) (i32.le_s len m))))
          (else 0))
        (if (string=? head "one-of") (one-of-holds? items 1 v depth) 0)))))

; What a value is, for "passed s32 where string was promised".
(fn describe-value ((v value) (depth s32)) string
  (if (i32.ge_s depth 8) "..."
    (value-case v
      ((integer n) "s32")
      ((wide-integer n) "s64")
      ((double n) "f64")
      ((single n) "f32")
      ((boolean b) "bool")
      ((text s) "string")
      ((bytes b) "bytes")
      ((byte-value n) "u8")
      ((u16-value n) "u16")
      ((u32-value n) "u32")
      ((u64-value n) "u64")
      ((sequence items)
        (if (list-len items)
          (string-append "(list " (string-append (describe-value (list-get items 0) (i32.add depth 1)) " ...)"))
          "(list)"))
      ((typed-list element items) (string-append "(list " (string-append (show element) ")")))
      ((compound ty case-name fields)
        (if (list-len fields)
          (string-append "(" (string-append case-name (string-append (describe-values fields 0 (i32.add depth 1) "") ")")))
          case-name))
      ((aggregate type-name id case-name fields) type-name)
      ((closure params body env home) "a function")
      ((contracted target c n provider) "a function")
      ((builtin name) "a function")
      (else "a value"))))
(fn describe-values ((items (list value)) (index s32) (depth s32) (out string)) string
  (if (i32.ge_s index (list-len items)) out
    (describe-values items (i32.add index 1) depth (string-append out (string-append " " (describe-value (list-get items index) depth))))))

(fn first-refused ((cs (list value)) (args (list value)) (index s32)) s32
  (if (i32.ge_s index (list-len args)) -1
    (if (contract-admits? (list-get cs (i32.add index 1)) (list-get args index) 0)
      (first-refused cs args (i32.add index 1)) index)))

(fn str3 ((a string) (b string) (c string)) string (string-append a (string-append b c)))

; "NAME: CALLER passed ARG-TYPE where CONTRACT was promised (argument N)": the caller's fault.
(fn argument-blame ((name string) (caller string) (arg value) (c value) (index s32)) value
  (failure (str3 (str3 name ": " caller)
                 (str3 " passed " (describe-value arg 0) " where ")
                 (str3 (show c) " was promised (argument " (str3 (show-integer (i32.add index 1)) ")" "")))))
; "NAME: PROVIDER returned TYPE where CONTRACT was promised": the providing module's fault.
(fn result-blame ((name string) (provider string) (result value) (c value)) value
  (failure (str3 (str3 name ": " provider)
                 (str3 " returned " (describe-value result 0) " where ")
                 (str3 (show c) " was promised" ""))))
(fn arity-blame ((name string) (caller string) (given s32) (promised s32)) value
  (failure (str3 (str3 name ": " caller)
                 (str3 " passed " (show-integer given) " arguments where ")
                 (str3 (show-integer promised) " were promised" ""))))

; A call through a contracted provide: the caller is the module calling now.
(fn apply-contracted ((target value) (c value) (name string) (provider string) (args (list value)) (depth s32) (expected string)) value
  (let (cs (items-of c))
    (let (promised (i32.sub (list-len cs) 2))
      (let (caller (global.get $current-module))
        (if (i32.ne promised (list-len args)) (arity-blame name caller (list-len args) promised)
          (let (bad (first-refused cs args 0))
            (if (i32.ge_s bad 0) (argument-blame name caller (list-get args bad) (list-get cs (i32.add bad 1)) bad)
              (let (result (apply-value target args depth expected))
                (if (failed? result) result
                  (let (rc (list-get cs (i32.add promised 1)))
                    (if (contract-admits? rc result 0) result (result-blame name provider result rc))))))))))))
