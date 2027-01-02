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

; Each build has an isolated module graph and no actor or host effects.
(include "compiler-macros.wisp")
(fn failure-in ((form value) (v value)) value v)

; A form as the compiler takes it. A number has its type's name, "" for an integer literal
; with no suffix; a string is its bytes, which needn't be UTF-8.
(variant form
  (form-name string)
  (form-local string string)
  (form-private string string)
  (form-home string string)
  (form-text (list u8))
  (form-integer s64 string)
  (form-float f64 string)
  (form-cond (list form) (list form))
  (form-invalid string)
  (form-if (list form))
  (form-begin (list form))
  (form-lambda (list form))
  (form-let (list form))
  (form-match (list form))
  (form-list (list form)))
(record unreadable (line s32) (column s32) (message string))

; Only syntax keys actually bound at module scope denote private definitions.
; Free template names still resolve in their home module. Number the private
; binders in definition order so the expander's freshness counter stays local.
(global $private-definitions (list binding) mut 0)
(fn remember-accessors ((xs (list value)) (i s32) (key string) (private string)) s32
  (if (i32.ge_s i (list-len xs)) 0
    (let (field (items-of (list-get xs i)))
      (if (i32.eq (list-len field) 0) 0
        (let (suffix (string-append "." (symbol-name (list-get field 0))))
          (begin
            (global.set $private-definitions (upsert-binding (global.get $private-definitions)
              (string-append key suffix) (symbol (string-append private suffix))))
            (remember-accessors xs (i32.add i 1) key private)))))))

(fn remember-private ((v value)) s32
  (let (xs (items-of v))
    (let (record? (string=? (form-head v) "record"))
      (if (if (i32.or record? (string=? (form-head v) "define")) (i32.ge_s (list-len xs) 2) 0)
        (value-case (list-get xs 1)
          ((identifier name key home)
            (let (private (record-site xs
                            (string-append " private:" (show (integer (list-len (global.get $private-definitions)))))))
              (begin
                (global.set $private-definitions (upsert-binding (global.get $private-definitions) key (symbol private)))
                (if record? (remember-accessors xs 2 key private) 1))))
          (else 0))
        0))))

(fn compiler-identifier ((name string) (key string) (home string)) form
  (if (string=? home " lexical") (form-local name key)
    (let (defs (global.get $private-definitions))
      (let (i (binding-index defs (i32.sub (list-len defs) 1) key))
        (if (i32.lt_s i 0)
          (if (i32.or (string=? home "") (string=? home (global.get $current-module)))
            (form-name name) (form-home name home))
          (form-private name (symbol-name (binding.item (list-get defs i)))))))))

; Linking chooses one reading per binding. While sending each alternative
; to Rust, nested uses of that binding must make the same choice. Local
; shadows are ordinary calls already. Restore the context between siblings.
(global $cond-views (list binding) mut 0)
; Free macro references share their home name across fresh expansions.
(fn cond-binding ((head value)) string
  (value-case head
    ((identifier name key home)
      (let (defs (global.get $private-definitions))
        (if (i32.ge_s (binding-index defs (i32.sub (list-len defs) 1) key) 0)
          (string-append "private " key)
          (if (i32.eq (string-len home) 0) (global.get $current-module) home))))
    (else (global.get $current-module))))
(fn wire-cond ((clauses (list value)) (call deferred-call)) form
  (let (key (cond-binding (list-get clauses 0)))
    (let (views (global.get $cond-views))
      (let (at (binding-index views (i32.sub (list-len views) 1) key))
        (if (i32.ge_s at 0)
          (value-case (binding.item (list-get views at))
            ((boolean builtin) (form-list (to-forms (if builtin clauses (call-reading call)) 0 (list-new form))))
            (else (form-invalid "invalid cond projection")))
          (begin
            (global.set $cond-views (list-push views (binding key (boolean 1))))
            (let (builtin (to-forms clauses 0 (list-new form)))
              (begin
                (global.set $cond-views (list-push views (binding key (boolean 0))))
                (let (ordinary (to-forms (call-reading call) 0 (list-new form)))
                  (begin (global.set $cond-views views) (form-cond builtin ordinary)))))))))))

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
    ((code node origin)
      (match node
        ((branch test yes no) (form-if (list-push (list-push (list-push (list-new form)
          (to-form test)) (to-form yes)) (to-form no))))
        ((block body) (form-begin (to-forms body 0 (list-new form))))
        ((abstraction params body)
          (form-lambda (to-forms body 0 (list-push (list-new form) (form-list (to-forms (parameter-slots params 0 (list-new value)) 0 (list-new form)))))))
        ((parallel-let group body)
          (form-let (to-forms body 0 (list-push (list-new form) (form-list (to-forms (binding-forms group 0 (list-new value)) 0 (list-new form)))))))
        ((selection subject arms) (form-match (to-forms (arm-forms arms 0 (list-new value)) 0 (list-push (list-new form) (to-form subject)))))
        ((cond-choice clauses call) (wire-cond clauses call))
        ((invalid-code reason source) (form-invalid reason))))
    ((sequence items) (form-list (to-forms items 0 (list-new form))))
    ; Reject any runtime-only value at the wire boundary.
    (else (form-name ""))))
(fn to-forms ((items (list value)) (index s32) (out (list form))) (list form)
  (if (i32.ge_s index (list-len items)) out
    (to-forms items (i32.add index 1) (list-push out (to-form (list-get items index))))))
(fn text-bytes ((s string) (index s32) (out (list u8))) (list u8)
  (if (i32.ge_s index (string-len s)) out
    (text-bytes s (i32.add index 1) (list-push out (u8 (string-ref s index))))))

; Discover literal dependencies before expansion. The host resolves paths
; and supplies interfaces in this order without executing any initializer.
(fn dependencies ((xs (list value)) (i s32) (out (list value))) value
  (if (i32.ge_s i (list-len xs)) (sequence out)
    (let (v (list-get xs i))
      (if (string=? (form-head v) "require")
        (let (parts (items-of v))
          (if (i32.ne (list-len parts) 3) (failure "require needs (require alias \"path\")")
            (let (source (import-set-module (list-get parts 1)))
              (if (failed? source) source
                (dependencies xs (i32.add i 1) (list-push out (list-get parts 2)))))))
        (dependencies xs (i32.add i 1) out)))))

(fn compile-item ((item value)) value
  (if (macro-declaration? (form-head item))
    (let (result (redeclare-macro item)) (if (failed? result) result item))
    (if (string=? (form-head item) "require")
      (link-require (list-get (items-of item) 1))
      (let (expanded (lower-form item))
        (if (string=? (form-head expanded) "require")
          (failure "require must be a source directive") expanded)))))

; Lowering already expanded these children in order. Never expand them twice.
(fn collect-expanded ((v value) (out (list value))) (list value)
  (value-case v
    ((code node origin)
      (match node
        ((block body) (collect-children body 0 out))
        ((branch test yes no) (list-push out v))
        ((abstraction params body) (list-push out v))
        ((selection subject arms) (list-push out v))
        ((parallel-let group body) (list-push out v))
        ((cond-choice clauses call) (list-push out v))
        ((invalid-code reason source) (list-push out v))))
    (else (begin (remember-private v) (list-push out v)))))

(fn collect-children ((xs (list value)) (i s32) (out (list value))) (list value)
  (if (i32.ge_s i (list-len xs)) out
    (collect-children xs (i32.add i 1) (collect-expanded (list-get xs i) out))))

(fn compile-body ((body (list value)) (i s32) (out (list value))) value
  (if (i32.ge_s i (list-len body)) (sequence out)
    (let (expanded (compile-item (list-get body i)))
      (if (failed? expanded) expanded
        (compile-body body (i32.add i 1) (collect-expanded expanded out))))))

(fn compile-module ((forms value) (scan s32)) value
  (if (i32.ne (list-len (items-of forms)) 1) (if scan (nil) forms)
    (let (v (list-get (items-of forms) 0))
      (let (xs (items-of v))
        (if (i32.or (i32.lt_s (list-len xs) 2) (i32.eq (string=? (form-head v) "module") 0)) (if scan (nil) forms)
          (begin
            (global.set $current-module (symbol-name (list-get xs 1)))
            (if scan (dependencies xs 2 (list-new value))
              (begin
                (global.set $session-macros (list-new binding))
                (global.set $compiler-imports (list-new imported))
                (global.set $site-counts (list-new binding))
                (global.set $provider-index 0)
                (let (declared (declare-macros xs 0))
                  (if (failed? declared) declared
                    (let (result (finish-linked-module
                            (compile-body xs 2 (ir-prefix (list-get xs 0) (list-get xs 1)))))
                      (if (failed? result) result (sequence (list-push (list-new value) result))))))))))))))

; mode 0 reads Granite runtime declarations, 1 discovers paths, 2 expands.
(fn read-mode ((source string) (mode s32)) (result (list form) unreadable)
  (begin
    (global.set $cond-views (list-new binding))
    (global.set $private-definitions (list-new binding))
    (let (parsed (read-forms source 0 (list-new value)))
      (value-case parsed
        ((failure message) (err (list form) unreadable (unreadable (global.get $failure-line) (global.get $failure-column) message)))
        (else
          (let (forms (if mode (compile-module parsed (i32.eq mode 1)) parsed))
            (value-case forms
              ((failure problem) (err (list form) unreadable
                (unreadable 0 0 (string-append (global.get $current-module) (string-append ": " problem)))))
              (else (ok (list form) unreadable (to-forms (items-of forms) 0 (list-new form)))))))))))

(export (fn read-source ((source string)) (result (list form) unreadable) (read-mode source 0)))
(export (fn read-requires ((source string)) (result (list form) unreadable) (read-mode source 1)))
(global $tables-ready s32 mut 0)
(export (fn read-linked ((source string) (providers (list (list string)))) (result (list form) unreadable)
  (begin
    (if (global.get $tables-ready) 0
      (begin (global.set $tables (list-new transformer-table)) (global.set $tables-ready 1) 0))
    (global.set $providers providers)
    (read-mode source 2))))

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
