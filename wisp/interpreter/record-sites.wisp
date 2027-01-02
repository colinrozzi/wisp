; Expansion keys distinguish lexical bindings for a single expansion. A
; private record also needs a declaration site that survives re-expansion.
; Use the macro's defining module and name, its caller-named declarations,
; and the template's record name. The enclosing module supplies ownership.
; Length prefixes make each part unambiguous even for punctuation in names.
(fn site-part ((name string)) string
  (string-append (show-integer (string-len name)) (string-append ":" name)))

(fn site-outputs ((v value) (out string)) string
  (let (head (form-head v))
    (let (xs (items-of v))
      (if (string=? head "begin") (site-output-items xs 1 out)
        (if (if (i32.ge_s (list-len xs) 2) (i32.or (string=? head "define") (string=? head "fn")) 0)
          (let (lhs (list-get xs 1))
            (let (parts (items-of lhs))
              (value-case (if (list-len parts) (list-get parts 0) lhs)
                ((symbol name) (string-append out (site-part name)))
                (else out))))
          out)))))

(fn site-output-items ((xs (list value)) (i s32) (out string)) string
  (if (i32.ge_s i (list-len xs)) out
    (site-output-items xs (i32.add i 1) (site-outputs (list-get xs i) out))))

; Keep the binder's lexical key and home intact. The declaration keyword
; carries the site key through lowering. Only descend into top-level begins.
(fn mark-record-site ((v value) (site string)) value
  (let (xs (items-of v))
    (if (string=? (form-head v) "begin")
      (sequence (mark-site-items xs 1 site (list-push (list-new value) (list-get xs 0))))
      (if (if (string=? (form-head v) "record") (i32.ge_s (list-len xs) 2) 0)
        (value-case (list-get xs 1)
          ((identifier label key home)
            (sequence (copy-list xs 1 (list-push (list-new value)
              (identifier "record" (string-append site (site-part label)) home)))))
          (else v))
        v))))

(fn mark-site-items ((xs (list value)) (i s32) (site string) (out (list value))) (list value)
  (if (i32.ge_s i (list-len xs)) out
    (mark-site-items xs (i32.add i 1) site (list-push out (mark-record-site (list-get xs i) site)))))

; When no binding escapes by name, use caller identifiers (e.g. a
; registry passed to a macro). Count only otherwise indistinguishable uses
; within the current module. No literal payload enters a declaration key.
(global $site-counts (list binding) mut 0)
(fn site-inputs ((xs (list value)) (i s32) (out string)) string
  (if (i32.ge_s i (list-len xs)) out
    (let (arg (list-get xs i))
      (site-inputs xs (i32.add i 1)
        (if (symbol? arg) (string-append out (site-part (symbol-name arg)))
          (if (sequence? arg) (site-inputs (items-of arg) 0 out) out))))))

(fn numbered-site ((base string)) string
  (let (counts (global.get $site-counts))
    (let (n (value-case (lookup-local base counts (i32.sub (list-len counts) 1))
               ((integer i) (i32.add i 1)) (else 0)))
      (begin
        (global.set $site-counts (upsert-binding counts base (integer n)))
        (string-append base (string-append "#" (site-part (show-integer n))))))))

(fn expansion-sites ((definition value) (input value) (v value)) value
  (if (if (string=? (form-head v) "begin") (i32.eq (defmacro? definition) 0) 0)
    (let (outputs (site-outputs v ""))
      (let (parts (items-of definition))
        (let (i (i32.sub (list-len parts) 2))
          (let (base (string-append " record:"
                      (string-append (site-part (symbol-name (list-get parts i)))
                        (site-part (symbol-name (list-get parts (i32.add i 1)))))))
            (if (string-len outputs) (mark-record-site v (string-append base outputs))
              (if (string=? (global.get $current-module) "main") v
                (mark-record-site v (numbered-site (string-append base
                  (string-append "args:" (site-inputs (items-of input) 1 "")))))))))))
    v))

(fn record-site ((xs (list value)) (fallback string)) string
  (let (site (binding-key (list-get xs 0)))
    (if (string-prefix? site " record:") site fallback)))
