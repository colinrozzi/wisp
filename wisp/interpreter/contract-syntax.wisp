; Shared by the session and compiler. Check shape before publication.
; Names can refer to records declared later in the module.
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
      (if (i32.ge_s (type-index n) 0) "" (type-problem n (string-append "unknown type " n))))))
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

(fn contract-out? ((v value)) s32
  (value-case v ((sequence items) (string=? (contract-head items) "contract-out")) (else 0)))

(fn macro-contract-problem ((name string)) value
  (failure (string-append "contract-out: " (string-append name " is a macro, which can't have a contract; provide it by name"))))
(fn failure-message ((v value)) string
  (value-case v ((failure message) message) (else (show v))))

(fn check-contract-entries ((entries (list value)) (index s32)) value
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
                    (failure (string-append "contract-out: " (string-append name ": a contract here is (-> argument ... result), a value would cross the contract as a copy")))
                    (let (p (contracts-problem items 1 0))
                      (if (string-len p) (failure (string-append "contract-out: " (string-append name (string-append ": " p))))
                        (check-contract-entries entries (i32.add index 1))))))))))))))

(fn check-provide ((v value) (xs (list value)) (i s32)) value
  (if (i32.ge_s i (list-len xs)) v
    (let (item (list-get xs i))
      (let (result (if (contract-out? item) (check-contract-entries (items-of item) 1) (nil)))
        (if (failed? result) result (check-provide v xs (i32.add i 1)))))))
