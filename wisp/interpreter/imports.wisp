; Pure import selection for sessions and compiled modules. The caller supplies
; the provider interface and installs the result only after validation.
(record imported (name string) (source string) (export string) (macro? s32) (shadowed s32))
(fn import-index ((imports (list imported)) (index s32) (name string)) s32
  (if (i32.lt_s index 0) -1
    (if (string=? name (imported.name (list-get imports index))) index
      (import-index imports (i32.sub index 1) name))))

; ---- What a require brings in ----------------------------------------------
; A require names an import set, and import sets nest:
;
;   NAME                       every name module NAME provides
;   (only-in SET name ...)     only those names of SET
;   (prefix-in PREFIX SET)     SET, each name with PREFIX in front
;
; so (prefix-in s/ (only-in str split)) brings in s/split alone. PREFIX is any symbol;
; it is used as written, separator included. An import set only chooses which provides
; are bound and as what; the module is loaded the same way, once, whatever the set.

; The module an import set takes from, as a symbol, or why it isn't an import set.
; Checks the whole set, so a malformed one is refused before anything loads.
(fn import-set-module ((spec value)) value
  (if (symbol? spec) spec
    (let (items (items-of spec))
      (let (head (form-head spec))
        (if (string=? head "only-in")
          (if (i32.lt_s (list-len items) 2) (failure "only-in expects (only-in MODULE name ...)")
            (if (all-symbols? items 2) (import-set-module (list-get items 1))
              (failure "only-in expects symbols after the module")))
          (if (string=? head "prefix-in")
            (if (i32.ne (list-len items) 3) (failure "prefix-in expects (prefix-in PREFIX MODULE)")
              (if (symbol? (list-get items 1)) (import-set-module (list-get items 2))
                (failure "prefix-in expects a symbol prefix")))
            (failure "require expects a module name, (only-in MODULE name ...) or (prefix-in PREFIX MODULE)")))))))
(fn all-symbols? ((items (list value)) (index s32)) s32
  (if (i32.ge_s index (list-len items)) 1
    (if (symbol? (list-get items index)) (all-symbols? items (i32.add index 1)) 0)))

; What a checked import set brings in from module SOURCE, which provides EXPORTS.
; MISSING is the first name an only-in asks for that isn't there, or "".
(record import-set (names (list imported)) (missing string))
; The ones among MACROS come in as macros.
(fn import-set-of ((spec value) (source string) (exports (list string)) (macros (list binding))) import-set
  (if (symbol? spec) (import-set (plain-imports exports 0 source macros (list-new imported)) "")
    (let (items (items-of spec))
      (if (string=? (form-head spec) "only-in")
        (let (inner (import-set-of (list-get items 1) source exports macros))
          (if (string-len (import-set.missing inner)) inner
            (only-imports (import-set.names inner) items 2 (list-new imported))))
        (let (inner (import-set-of (list-get items 2) source exports macros))
          (import-set
            (prefix-imports (symbol-name (list-get items 1)) (import-set.names inner) 0 (list-new imported))
            (import-set.missing inner)))))))
(fn plain-imports ((exports (list string)) (index s32) (source string) (macros (list binding)) (out (list imported))) (list imported)
  (if (i32.ge_s index (list-len exports)) out
    (plain-imports exports (i32.add index 1) source macros
      (list-push out (imported (list-get exports index) source (list-get exports index)
        (i32.eq (unbound-in? (list-get exports index) macros) 0) 0)))))
(fn only-imports ((names (list imported)) (items (list value)) (index s32) (out (list imported))) import-set
  (if (i32.ge_s index (list-len items)) (import-set out "")
    (let (n (symbol-name (list-get items index)))
      (let (at (import-index names (i32.sub (list-len names) 1) n))
        (if (i32.lt_s at 0) (import-set out n)
          (only-imports names items (i32.add index 1) (list-push out (list-get names at))))))))
(fn prefix-imports ((prefix string) (names (list imported)) (index s32) (out (list imported))) (list imported)
  (if (i32.ge_s index (list-len names)) out
    (let (i (list-get names index))
      (prefix-imports prefix names (i32.add index 1)
        (list-push out (imported (string-append prefix (imported.name i)) (imported.source i) (imported.export i) (imported.macro? i) 0))))))

(fn same-import? ((a imported) (b imported)) s32
  (i32.and (string=? (imported.source a) (imported.source b)) (string=? (imported.export a) (imported.export b))))
(fn missing-import ((source string) (missing string)) value
  (failure (string-append "only-in: module " (string-append source (string-append " does not provide " missing)))))

(fn drop-at ((items (list T)) (target s32) (index s32) (out (list T))) (list T)
  (where T)
  (if (i32.ge_s index (list-len items)) out
    (drop-at items target (i32.add index 1)
      (if (i32.eq index target) out (list-push out (list-get items index))))))

(fn import-conflict ((prior imported) (new imported)) value
  (let (source (imported.source new))
    (failure (string-append "conflicting import: " (string-append (imported.name new)
      (string-append " from " (string-append (imported.source prior)
        (string-append " and " (string-append source
          (string-append "; rename one side, like (require (prefix-in " (string-append source
            (string-append "/ " (string-append source ")), or take only some names with only-in")))))))))))))

(fn import-problem ((imports (list imported)) (entry imported)) value
  (let (at (import-index imports (i32.sub (list-len imports) 1) (imported.name entry)))
    (if (i32.lt_s at 0) (nil)
      (let (prior (list-get imports at))
        (if (same-import? prior entry) (nil)
          (if (imported.shadowed prior)
            (failure (string-append "conflicting import: session defines " (imported.name prior)))
            (import-conflict prior entry)))))))
