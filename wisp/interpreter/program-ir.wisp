(include "lexical.wisp")
; The evaluator and compiler consume a uniform list of let bindings.
(fn ir-let-group ((original value) (pairs (list value))) value (sequence pairs))

(include "contract-syntax.wisp")

; Shared binding and syntax operations for the evaluator and compiled frontend.
(fn replace-binding ((env (list binding)) (index s32) (at s32) (entry binding) (out (list binding))) (list binding)
  (if (i32.ge_s index (list-len env)) out
    (replace-binding env (i32.add index 1) at entry
      (list-push out (if (i32.eq index at) entry (list-get env index))))))

; Bind NAME to V: replace its newest binding, or append when NAME is new. Callers
; store the returned list; replacing copies, so no other holder's list changes.
(fn upsert-binding ((env (list binding)) (name string) (v value)) (list binding)
  (let (at (binding-index env (i32.sub (list-len env) 1) name))
    (if (i32.lt_s at 0) (list-push env (binding name v))
      (replace-binding env 0 at (binding name v) (list-new binding)))))

(fn unbound-in? ((name string) (env (list binding))) s32
  (failed? (lookup-local name env (i32.sub (list-len env) 1))))

; (lambda (param ...) body ...) from a define's (name param ...) and its items
(fn define-lambda ((header (list value)) (items (list value))) (list value)
  (copy-list items 2
    (list-push (list-push (list-new value) (symbol "lambda"))
      (sequence (copy-list header 1 (list-new value))))))

(fn has-name? ((params (list value)) (end s32) (name string)) s32
  (if (i32.lt_s end 0) 0
    (if (string=? name (binding-key (list-get params end))) 1
      (has-name? params (i32.sub end 1) name))))
(fn check-params ((params (list value)) (index s32)) value
  (if (i32.ge_s index (list-len params)) (nil)
    (if (symbol? (list-get params index))
      (if (has-name? params (i32.sub index 1) (binding-key (list-get params index))) (failure "duplicate parameter")
        (check-params params (i32.add index 1)))
      (failure "lambda parameters must be symbols"))))

; Concatenate environments (syntax-rules merges match bindings with it). Lexical
; environments need no defensive copy: list-push leaves its argument unchanged
; (reference counting, MEMORY.md §3.4), so extending one cannot change another.
(fn copy-env ((env (list binding)) (index s32) (out (list binding))) (list binding)
  (if (i32.ge_s index (list-len env)) out
    (copy-env env (i32.add index 1) (list-push out (list-get env index)))))

; Shorthand definitions have one meaning on both paths. Leave malformed
; headers alone for the existing source diagnostics.
(fn ir-definition ((v value)) value
  (let (xs (items-of v))
    (if (i32.lt_s (list-len xs) 3) v
      (let (lhs (list-get xs 1))
        (if (list-len (items-of lhs))
          (if (symbol? (list-get (items-of lhs) 0))
            (ir-define (list-get (items-of lhs) 0) (sequence (define-lambda (items-of lhs) xs))) v)
          (if (i32.eq (list-len xs) 3) (ir-define lhs (list-get xs 2)) v))))))

(fn ir-define ((name value) (expr value)) value
  (sequence (list-push (ir-prefix (symbol "define") name) (ir-expr expr (list-new binding)))))

; All three entry points (session, module edit and compiler) expand first.
; A module owns its expansion environment. Its body comes back here form by form.
(fn lower-form ((form value)) value
  (ir-top (expand-top-form form)))

; Declaration headers contain field, parameter and type syntax. fn-shape
; isolates executable bodies for typed functions and instance methods.
(fn declaration-syntax? ((head string)) s32
  (i32.or (i32.or (string=? head "record") (string=? head "variant"))
    (i32.or (i32.or (string=? head "trait") (string=? head "instance"))
      (i32.or (string=? head "fn") (i32.or (string=? head "export") (string=? head "derive"))))))

(fn ir-top ((v value)) value
  (let (head (form-head v))
    (if (unexpanded? head) (if (string=? head "provide") (check-provide v (items-of v) 1) v)
      (if (string=? head "define") (ir-definition v)
        (if (string=? head "begin") (ir-top-items (items-of v) 0 (list-new value))
          (if (declaration-syntax? head) v (ir-expr v (list-new binding))))))))

(fn ir-top-items ((xs (list value)) (i s32) (out (list value))) value
  (if (i32.ge_s i (list-len xs)) (control (op-begin) out)
    (let (item (ir-top (list-get xs i)))
      (if (failed? item) item (ir-top-items xs (i32.add i 1) (list-push out item))))))
