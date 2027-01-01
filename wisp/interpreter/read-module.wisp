; The session's reader as a package of its own, which the compiler reads compiled Wisp with
; (wisp/compiler/src/read.rs): `read-source` gives a source text's forms, or why it can't be
; read. So what Wisp's syntax is, is written once, in reader.wisp. `unknown-name` does the same
; for the names it has.
(include "reader.wisp")
(include "runtime.wisp")
(include "host-names.wisp")
(include "hints.wisp")
(include "program-ir.wisp")
(include "imports.wisp")
(include "macros.wisp")
(include "syntax-rules.wisp")
(include "syntax-case.wisp")

; The package runs one source at a time, with no actor or host effects.
(global $current-module string mut 0)
(fn module-macros ((name string)) (list binding) (global.get $session-macros))
(fn macro-import ((name string)) s32 -1)
(fn forget-macro-import ((name string)) s32 0)
(fn failure-in ((form value) (v value)) value v)

; A form as the compiler takes it. A number has its type's name, "" for an integer literal
; with no suffix; a string is its bytes, which needn't be UTF-8.
(variant form
  (form-name string)
  (form-local string string)
  (form-private string string)
  (form-text (list u8))
  (form-integer s64 string)
  (form-float f64 string)
  (form-list (list form)))
(record unreadable (line s32) (column s32) (message string))

; Only syntax keys actually bound at module scope denote private definitions.
; Free template names still resolve in their home module. Number the private
; binders in definition order so the expander's freshness counter stays local.
(global $private-definitions (list binding) mut 0)
(fn remember-private ((v value)) s32
  (let (xs (items-of v))
    (if (if (string=? (form-head v) "define") (i32.ge_s (list-len xs) 2) 0)
      (value-case (list-get xs 1)
        ((identifier name key home)
          (begin
            (global.set $private-definitions (upsert-binding (global.get $private-definitions) key (nil)))
            1))
        (else 0))
      0)))

(fn compiler-identifier ((name string) (key string) (home string)) form
  (if (string=? home " lexical") (form-local name key)
    (let (defs (global.get $private-definitions))
      (let (i (binding-index defs (i32.sub (list-len defs) 1) key))
        (if (i32.lt_s i 0) (form-name name)
          (form-private name (string-append " private:" (show (integer i)))))))))

(fn to-form ((v value)) form
  (value-case v
    ((identifier name key home)
      (compiler-identifier name key home))
    ((symbol name) (form-name name))
    ((text s) (form-text (text-bytes s 0 (list-new u8))))
    ((boolean b) (form-name (if b "true" "false")))
    ((integer n) (form-integer (i64.extend_i32_s n) ""))
    ((integer-literal n) (form-integer n ""))
    ((wide-integer n) (form-integer n "s64"))
    ((u64-value n) (form-integer n "u64"))
    ((u32-value n) (form-integer (i64.extend_i32_u n) "u32"))
    ((u16-value n) (form-integer (i64.extend_i32_u n) "u16"))
    ((byte-value n) (form-integer (i64.extend_i32_u n) "u8"))
    ((single n) (form-float (f64.promote_f32 n) "f32"))
    ((double n) (form-float n "f64"))
    ((sequence items) (form-list (to-forms items 0 (list-new form))))
    ; Reject any runtime-only value at the wire boundary.
    (else (form-name ""))))
(fn to-forms ((items (list value)) (index s32) (out (list form))) (list form)
  (if (i32.ge_s index (list-len items)) out
    (to-forms items (i32.add index 1) (list-push out (to-form (list-get items index))))))
(fn text-bytes ((s string) (index s32) (out (list u8))) (list u8)
  (if (i32.ge_s index (string-len s)) out
    (text-bytes s (i32.add index 1) (list-push out (u8 (string-ref s index))))))

; Check before the host follows a path. Only lists and symbols survive
; validation, so their readable spelling is a lossless import expression.
(fn compile-require ((v value)) value
  (let (xs (items-of v))
    (if (i32.lt_s (list-len xs) 2) v
      (let (spec (list-get xs 1))
        (let (source (import-set-module spec))
          (if (failed? source) source
            (sequence (copy-list xs 2 (ir-prefix (list-get xs 0) (text (show spec)))))))))))

(fn compile-item ((item value)) value
  (if (macro-declaration? (form-head item)) item
    (let (expanded (lower-form item))
      (if (string=? (form-head expanded) "require") (compile-require expanded) expanded))))

(fn compile-body ((body (list value)) (i s32) (out (list value))) value
  (if (i32.ge_s i (list-len body)) (sequence out)
    (let (expanded (compile-item (list-get body i)))
      (if (failed? expanded) expanded
        (begin
          (remember-private expanded)
          (compile-body body (i32.add i 1) (list-push out expanded)))))))

; Granite runtime declarations are also read through this package. Only a
; Wisp module enters expansion and lexical resolution.
(fn compile-source ((forms value)) value
  (begin
    (global.set $private-definitions (list-new binding))
    (compile-module forms)))

(fn compile-module ((forms value)) value
  (if (i32.ne (list-len (items-of forms)) 1) forms
    (let (v (list-get (items-of forms) 0))
      (let (xs (items-of v))
        (if (i32.or (i32.lt_s (list-len xs) 2) (i32.eq (string=? (form-head v) "module") 0)) forms
          (begin
            (global.set $current-module (symbol-name (list-get xs 1)))
            (global.set $session-macros (list-new binding))
            (let (declared (declare-macros xs 0))
              (if (failed? declared) declared
                (let (result (compile-body xs 2 (ir-prefix (list-get xs 0) (list-get xs 1))))
                  (if (failed? result) result (sequence (list-push (list-new value) result))))))))))))

; A reader failure carries a real source location. Expansion and link
; errors identify their module until the frontend has expansion spans.
(export (fn read-source ((source string)) (result (list form) unreadable)
  (let (parsed (read-forms source 0 (list-new value)))
    (value-case parsed
      ((failure message) (err (list form) unreadable (unreadable (global.get $failure-line) (global.get $failure-column) message)))
      (else
        (let (forms (compile-source parsed))
          (value-case forms
            ((failure problem) (err (list form) unreadable
              (unreadable 0 0 (string-append (global.get $current-module) (string-append ": " problem)))))
            (else (ok (list form) unreadable (to-forms (items-of forms) 0 (list-new form)))))))))))

; Why compiled code can't use NAME, which no module defines: "" if it is one of the
; runtime's own functions, and otherwise the session's error for a name it doesn't have.
(export (fn unknown-name ((name string)) string
  (if (runtime-builtin? name) ""
    (if (host-builtin? name) (string-append name " isn't in the compiled subset")
      (value-case (unbound-symbol name)
        ((failure why) why)
        (else ""))))))

; The macro expander uses substitution mode for defmacro. Runtime quasiquote
; has no evaluator here and must never execute a module's initialization.
(fn eval ((expr value) (env (list binding)) (depth s32) (top s32)) value
  (failure "runtime evaluation is unavailable during compilation"))

; Link a require against the complete provider interface, including any
; re-exports and record accessors. The host resolves the file path.
(export (fn resolve-imports ((source string) (provider string) (names (list string))) (result (list imported) string)
  (let (parsed (read-forms source 0 (list-new value)))
    (if (i32.ne (list-len (items-of parsed)) 1)
      (err (list imported) string "require expects one import set")
      (let (spec (list-get (items-of parsed) 0))
        (let (checked (import-set-module spec))
          (if (failed? checked) (err (list imported) string (failure-message checked))
            (let (set (import-set-of spec provider names (list-new binding)))
              (if (string-len (import-set.missing set))
                (err (list imported) string (failure-message (missing-import provider (import-set.missing set))))
                (ok (list imported) string (import-set.names set)))))))))))
