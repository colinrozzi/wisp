; A nominal reference carries its declaration's spelling and owner. Both
; front ends construct these values. Never fall back to a caller's binding
; when an owner has been selected, even if that owner retired the type.
(fn nominal-reference ((name string) (owner string)) value
  (identifier name " resolved-type" owner))

(fn nominal-at ((index s32)) value
  (let (t (list-get (global.get $types) index))
    (nominal-reference (named-type.name t) (named-type.owner t))))

(fn reference-index ((ty value)) s32
  (value-case ty
    ((identifier n key home)
      (if (string=? key " resolved-type")
        (owned-type-index n home (i32.sub (list-len (global.get $types)) 1))
        (type-index n)))
    (else (type-index (symbol-name ty)))))

(fn resolve-type ((ty value) (self string)) value
  (value-case ty
    ((sequence parts)
      (if (i32.or (string=? (form-head ty) "one-of") (string=? (form-head ty) "max-len")) ty
        (sequence (resolve-components parts self 0 (list-new value)))))
    ((identifier n key home)
      (if (string=? key " resolved-type") ty
        (let (last (i32.sub (list-len (global.get $types)) 1))
          (let (local (value-case (lookup-local key (global.get $bindings) (i32.sub (list-len (global.get $bindings)) 1))
                         ((constructor label id tag fields) id)
                         (else (owned-type-index key (global.get $current-module) last))))
            (if (i32.ge_s local 0) (nominal-at local)
              (if (string=? key self) (nominal-reference key (global.get $current-module))
                (let (at (owned-type-index n home last))
                  (if (i32.ge_s at 0) (nominal-at at) (resolve-leaf ty self)))))))))
    ((symbol n) (resolve-leaf ty self))
    (else ty)))

(fn resolve-leaf ((ty value) (self string)) value
  (let (n (symbol-name ty))
    (if (primitive-type-name? n) ty
      (if (string=? n self) (nominal-reference n (global.get $current-module))
        (let (at (type-index n))
          (if (i32.ge_s at 0) (nominal-at at) ty))))))

(fn resolve-components ((xs (list value)) (self string) (i s32) (out (list value))) (list value)
  (if (i32.ge_s i (list-len xs)) out
    (let (x (list-get xs i))
      (resolve-components xs self (i32.add i 1)
        (list-push out (if (i32.eq i 0) x (resolve-type x self)))))))
