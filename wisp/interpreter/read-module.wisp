; The session's reader as a package of its own, which the compiler reads compiled Wisp with
; (src/compiler/wisp_read.rs): `read-source` gives a source text's forms, or why it can't be
; read. So what Wisp's syntax is, is written once, in reader.wisp. `unknown-name` does the same
; for the names it has.
(include "reader.wisp")
(include "runtime.wisp")
(include "host-names.wisp")
(include "hints.wisp")

; A form as the compiler takes it. A number has its type's name, "" for an integer literal
; with no suffix; a string is its bytes, which needn't be UTF-8.
(variant form
  (form-name string)
  (form-text (list u8))
  (form-integer s64 string)
  (form-float f64 string)
  (form-list (list form)))
(record unreadable (line s32) (column s32) (message string))

(fn to-form ((v value)) form
  (value-case v
    ((symbol name) (form-name name))
    ((text s) (form-text (text-bytes s 0 (list-new u8))))
    ((boolean b) (form-name (if b "true" "false")))
    ((integer-literal n) (form-integer n ""))
    ((wide-integer n) (form-integer n "s64"))
    ((u64-value n) (form-integer n "u64"))
    ((u32-value n) (form-integer (i64.extend_i32_u n) "u32"))
    ((u16-value n) (form-integer (i64.extend_i32_u n) "u16"))
    ((byte-value n) (form-integer (i64.extend_i32_u n) "u8"))
    ((single n) (form-float (f64.promote_f32 n) "f32"))
    ((double n) (form-float n "f64"))
    ((sequence items) (form-list (to-forms items 0 (list-new form))))
    ; The reader gives nothing else; the compiler refuses this name.
    (else (form-name ""))))
(fn to-forms ((items (list value)) (index s32) (out (list form))) (list form)
  (if (i32.ge_s index (list-len items)) out
    (to-forms items (i32.add index 1) (list-push out (to-form (list-get items index))))))
(fn text-bytes ((s string) (index s32) (out (list u8))) (list u8)
  (if (i32.ge_s index (string-len s)) out
    (text-bytes s (i32.add index 1) (list-push out (u8 (string-ref s index))))))

(export (fn read-source ((source string)) (result (list form) unreadable)
  (let (forms (read-forms source 0 (list-new value)))
    (value-case forms
      ((failure message) (err (list form) unreadable (unreadable (global.get $failure-line) (global.get $failure-column) message)))
      (else (ok (list form) unreadable (to-forms (items-of forms) 0 (list-new form))))))))

; Why compiled code can't use NAME, which no module defines: "" if it is one of the
; runtime's own functions, and otherwise the session's error for a name it doesn't have.
(export (fn unknown-name ((name string)) string
  (if (runtime-builtin? name) ""
    (if (host-builtin? name) (string-append name " isn't in the compiled subset")
      (value-case (unbound-symbol name)
        ((failure why) why)
        (else ""))))))
