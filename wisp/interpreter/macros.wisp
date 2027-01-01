; Classic template macros. Expansion consumes syntax, never evaluated arguments.
; $session-macros is the current module's table (the session's own, in `main`), swapped by
; switch-module as $bindings is. A declaration that can't be right leaves it unchanged.
; Each entry is a definition:
;
;   (params template)                              defmacro
;   (syntax-rules literals rules home name)        define-syntax with syntax-rules
;   (syntax-case param literals clauses home name) with syntax-case-lambda
;
; `home` is the module that declared it, where the names it introduces are looked up, and
; `name` what it is called there; an importer may know it by another.
(global $session-macros (list binding) mut 0)
(global $pending-macros (list binding) mut 0)
(global $macro-steps s32 mut 0)
; The home of the macro being expanded.
(global $macro-home string mut 0)

(fn prefixed ((name string) (v value)) value
  (if (failed? v) v
    (sequence (list-push (list-push (list-new value) (symbol name)) v))))
(fn quotation-prefix? ((name string)) s32
  (i32.or (string=? name "quasiquote")
    (i32.or (string=? name "unquote") (string=? name "unquote-splice"))))
(fn macro-reserved-core? ((name string)) s32
  (i32.or (quotation-prefix? name)
    (i32.or (string=? name "quote")
      (i32.or (string=? name "defmacro")
        (i32.or (string=? name "define-syntax") (string=? name "include"))))))

(fn collect-session-macros ((forms (list value)) (index s32) (named s32)) value
  (if (i32.ge_s index (list-len forms)) (nil)
    (let (form (list-get forms index))
      (let (checked (if (macro-declaration? (form-head form)) (collect-declaration form) (nil)))
        (if (failed? checked) (if named (failure-in form checked) checked)
          (collect-session-macros forms (i32.add index 1) named))))))
(fn collect-declaration ((form value)) value
  (if (string=? (form-head form) "defmacro") (collect-session-macro (items-of form))
    (collect-procedural-or-rules (items-of form))))
; Declare all the macros among FORMS in the current module, or none and why not.
(fn declare-macros ((forms (list value)) (named s32)) value
  (begin
    (global.set $pending-macros (global.get $session-macros))
    (let (checked (collect-session-macros forms 0 named))
      (if (failed? checked) checked
        (begin
          (global.set $session-macros (global.get $pending-macros))
          (own-macros forms 0)
          (nil))))))
; A name declared here is no longer the import it may have been.
(fn own-macros ((forms (list value)) (index s32)) s32
  (if (i32.ge_s index (list-len forms)) 0
    (begin
      (if (macro-declaration? (form-head (list-get forms index)))
        (forget-macro-import (symbol-name (list-get (items-of (list-get forms index)) 1))) 0)
      (own-macros forms (i32.add index 1)))))
; Evaluation has reached a declaration collected before it began. If a require since then
; took the name, the declaration takes it back, as a define after a require does.
(fn redeclare-macro ((form value)) value
  (let (name (symbol-name (list-get (items-of form) 1)))
    (if (i32.or (i32.ge_s (macro-import name) 0) (unbound-in? name (global.get $session-macros)))
      (declare-macros (list-push (list-new value) form) 0)
      (nil))))
(fn collect-session-macro ((parts (list value))) value
  (if (i32.ne (list-len parts) 4) (failure "defmacro expects name, parameters, and template")
    (let (name (symbol-name (list-get parts 1)))
      (if (i32.eq (string-len name) 0) (failure "defmacro expects a symbol name")
        (if (macro-reserved? name) (failure "reserved macro name")
          (value-case (list-get parts 2)
            ((sequence params)
              (let (checked (check-params params 0))
                (if (failed? checked) checked
                  (begin
                    (global.set $pending-macros (upsert-binding (global.get $pending-macros) name
                      (sequence (list-push (list-push (list-new value)
                        (sequence params)) (list-get parts 3)))))
                    (nil)))))
            (else (failure "defmacro expects a parameter list"))))))))

; mode=1 substitutes macro parameters; mode=0 evaluates ordinary Lisp unquotes.
; Nesting tracks which commas belong to the current quasiquote.
(fn qq-unquote ((expr value) (env (list binding)) (depth s32) (mode s32)) value
  (if mode
    (value-case expr
      ((symbol name)
        (let (v (lookup-local name env (i32.sub (list-len env) 1)))
          (if (failed? v) expr v)))
      ((identifier name key home)
        (let (v (lookup-local name env (i32.sub (list-len env) 1)))
          (if (failed? v) expr v)))
      (else (qq-walk expr env depth 1 mode)))
    (eval expr env (i32.add depth 1) 0)))
(fn qq-walk ((expr value) (env (list binding)) (depth s32) (level s32) (mode s32)) value
  (if (if mode (i32.ge_s (global.get $macro-steps) 10000) 0) (failure "macro expansion step limit")
    (begin
      (if mode (global.set $macro-steps (i32.add (global.get $macro-steps) 1)) 0)
      (qq-walk-body expr env depth level mode))))
(fn qq-walk-body ((expr value) (env (list binding)) (depth s32) (level s32) (mode s32)) value
  (if (i32.ge_s depth 128) (failure "quasiquote nesting limit")
    (let (name (form-head expr))
      (if (quotation-prefix? name)
        (let (parts (items-of expr))
          (if (i32.ne (list-len parts) 2) (failure "quotation prefix expects one expression")
            (let (inner (list-get parts 1))
              (if (string=? name "quasiquote")
                (prefixed name (qq-walk inner env (i32.add depth 1) (i32.add level 1) mode))
                (if (i32.eq level 1)
                  (if (string=? name "unquote-splice") (failure "unquote-splice requires a list position")
                    (qq-unquote inner env (i32.add depth 1) mode))
                  (prefixed name (qq-walk inner env (i32.add depth 1) (i32.sub level 1) mode)))))))
        (value-case expr
          ((sequence items) (qq-items items 0 env (i32.add depth 1) level mode (list-new value)))
          (else (if mode expr (quote-value expr))))))))
(fn qq-items ((items (list value)) (index s32) (env (list binding)) (depth s32) (level s32) (mode s32) (out (list value))) value
  (if (i32.ge_s index (list-len items)) (sequence out)
    (let (item (list-get items index))
      (let (splice (i32.and (i32.eq level 1) (string=? (form-head item) "unquote-splice")))
        (let (v (if splice
                  (if (i32.ne (list-len (items-of item)) 2) (failure "quotation prefix expects one expression")
                    (qq-unquote (list-get (items-of item) 1) env depth mode))
                  (qq-walk item env depth level mode)))
          (if (failed? v) v
            (if splice
              (value-case v
                ((sequence entries) (qq-items items (i32.add index 1) env depth level mode (copy-list entries 0 out)))
                (else (failure "unquote-splice expects a Lisp list")))
              (qq-items items (i32.add index 1) env depth level mode (list-push out v)))))))))

(fn macro-template ((definition value) (args (list value))) value
  (let (parts (items-of definition))
    (let (params (items-of (list-get parts 0)))
      (if (i32.ne (list-len args) (i32.add (list-len params) 1)) (failure "wrong number of macro arguments")
        (let (template (list-get parts 1))
          (let (inner (if (string=? (form-head template) "quasiquote")
                         (if (i32.eq (list-len (items-of template)) 2) (list-get (items-of template) 1)
                           (failure "quasiquote expects one expression")) template))
            (if (failed? inner) inner
              (qq-walk inner (macro-bind params args 0 (list-new binding)) 0 1 1))))))))
(fn macro-bind ((params (list value)) (args (list value)) (index s32) (out (list binding))) (list binding)
  (if (i32.ge_s index (list-len params)) out
    (macro-bind params args (i32.add index 1)
      (list-push out (binding (symbol-name (list-get params index)) (list-get args (i32.add index 1)))))))

; The macro FORM is a use of, or a failure. A name the user wrote is looked up in the current
; module, and one a macro introduced in that macro's module, whose private macros it may be.
(fn macro-used ((form value)) value
  (let (items (items-of form))
    (if (i32.eq (list-len items) 0) (failure "not a macro")
      (value-case (list-get items 0)
        ((symbol name) (macro-named name (global.get $session-macros)))
        ((identifier name key home) (macro-named name (module-macros home)))
        (else (failure "not a macro"))))))
(fn macro-named ((name string) (macros (list binding))) value
  (lookup-local name macros (i32.sub (list-len macros) 1)))

; TOP is 1 for a top-level form and the forms of a begin there, and MADE is 1 for syntax a
; macro produced. Only that counts against the step limit: the rest is as long as its source.
(fn expand-macro-form ((form value) (depth s32) (top s32) (made s32)) value
  (if (i32.ge_s depth 100) (failure "macro expansion nesting limit")
    (if (if made (i32.ge_s (global.get $macro-steps) 10000) 0) (failure "macro expansion step limit")
      (begin
        (global.set $macro-steps (i32.add (global.get $macro-steps) made))
        (let (name (form-head form))
          (if (string=? name "quote") form
            (if (string=? name "quasiquote") (expand-quoted form depth 0 made)
              (if (sc-prefix? name) (failure "syntax prefixes are only supported in transformers")
                (if (macro-declaration? name) (failure "macro declarations are only supported as top-level source directives")
                  (let (definition (macro-used form))
                    (if (failed? definition)
                      (if (if top (unexpanded? name) 0) form
                        (value-case form
                          ((sequence items)
                            (expand-macro-items items 0 (i32.add depth 1) (if top (string=? name "begin") 0) made (list-new value)))
                          (else form)))
                      (let (expanded (expand-transformer definition form))
                        (if (failed? expanded) expanded (expand-macro-form expanded (i32.add depth 1) top 1))))))))))))))
; Top-level forms that aren't expanded as a whole: a module expands its own body, with its
; own macros, and provide and require name things, macros among them, rather than use them.
(fn unexpanded? ((name string)) s32
  (i32.or (i32.or (string=? name "module") (string=? name "in-module"))
    (i32.or (string=? name "provide") (string=? name "require"))))
(fn expand-macro-items ((items (list value)) (index s32) (depth s32) (top s32) (made s32) (out (list value))) value
  (if (i32.ge_s index (list-len items)) (sequence out)
    (let (v (expand-macro-form (list-get items index) depth top made))
      (if (failed? v) v
        (expand-macro-items items (i32.add index 1) depth top made (list-push out v))))))

; Quoted data is opaque to macros; only active commas contain executable code.
(fn expand-quoted ((form value) (depth s32) (level s32) (made s32)) value
  (if (i32.ge_s depth 100) (failure "macro expansion nesting limit")
    (let (name (form-head form))
      (if (quotation-prefix? name)
        (let (parts (items-of form))
          (if (i32.ne (list-len parts) 2) (failure "quotation prefix expects one expression")
            (let (inner (list-get parts 1))
              (if (string=? name "quasiquote")
                (prefixed name (expand-quoted inner (i32.add depth 1) (i32.add level 1) made))
                (if (i32.eq level 1) (prefixed name (expand-macro-form inner (i32.add depth 1) 0 made))
                  (prefixed name (expand-quoted inner (i32.add depth 1) (i32.sub level 1) made)))))))
        (value-case form
          ((sequence items) (expand-quoted-items items 0 depth level made (list-new value)))
          (else form))))))
(fn expand-quoted-items ((items (list value)) (index s32) (depth s32) (level s32) (made s32) (out (list value))) value
  (if (i32.ge_s index (list-len items)) (sequence out)
    (let (v (expand-quoted (list-get items index) (i32.add depth 1) level made))
      (if (failed? v) v
        (expand-quoted-items items (i32.add index 1) depth level made (list-push out v))))))
; Expand one top-level form, with a step limit of its own.
(fn expand-top-form ((form value)) value
  (begin
    (global.set $macro-steps 0)
    (expand-macro-form form 0 1 0)))

(fn macro-declaration? ((name string)) s32
  (i32.or (string=? name "defmacro") (string=? name "define-syntax")))

(fn macro-reserved? ((name string)) s32
  (i32.or (macro-reserved-core? name) (sc-prefix? name)))
(fn collect-procedural-or-rules ((parts (list value))) value
  (if (i32.ne (list-len parts) 3) (failure "define-syntax expects name and transformer")
    (if (string=? (form-head (list-get parts 2)) "syntax-case-lambda")
      (collect-syntax-case parts) (collect-syntax-rules parts))))
(fn defmacro? ((definition value)) s32
  (if (failed? definition) 0 (string=? (form-head definition) "")))
(fn expand-transformer ((definition value) (input value)) value
  (let (parts (items-of definition))
    (if (string=? (form-head definition) "syntax-case")
      (begin (global.set $macro-home (symbol-name (list-get parts 4))) (expand-syntax-case definition input))
      (if (string=? (form-head definition) "syntax-rules")
        (begin (global.set $macro-home (symbol-name (list-get parts 3))) (expand-syntax-rules definition input))
        (macro-template (defmacro-at-home definition (list-get (items-of input) 0)) (items-of input))))))
; A defmacro's names are plain: they mean what they mean where it is used, which is always
; its own module. When a macro another module required uses it, that is still so: its
; template is read as if it were written in that macro's, whose use of it is HEAD.
(fn defmacro-at-home ((definition value) (head value)) value
  (value-case head
    ((identifier name key home)
      (if (string=? home (global.get $current-module)) definition
        (let (parts (items-of definition))
          (sr-pair (list-get parts 0) (introduce-syntax (list-get parts 1) (key-scope name key) home)))))
    (else definition)))
(fn introduce-syntax ((form value) (scope string) (home string)) value
  (value-case form
    ((symbol name) (identifier name (string-append scope name) home))
    ((sequence items) (introduce-items items 0 scope home (list-new value)))
    (else form)))
(fn introduce-items ((items (list value)) (index s32) (scope string) (home string) (out (list value))) value
  (if (i32.ge_s index (list-len items)) (sequence out)
    (introduce-items items (i32.add index 1) scope home
      (list-push out (introduce-syntax (list-get items index) scope home)))))
; An introduced name's key is its expansion's scope and the name (sr-introduce): the scope.
(fn key-scope ((name string) (key string)) string
  (substring key 0 (i32.sub (string-len key) (string-len name))))
; The use INPUT under the name the macro was declared with, which its patterns know it by.
(fn as-declared ((input value) (name string)) value
  (if (string=? (form-head input) name) input
    (sequence (copy-list (items-of input) 1 (list-push (list-new value) (symbol name))))))
; What a definition ends with: its home and its name there.
(fn declared-here ((name string) (definition (list value))) value
  (sequence (list-push (list-push definition (symbol (global.get $current-module))) (symbol name))))
