; Where a runtime error happened: "error: car/cdr expects a list (in boom, module main)".
; The environment a function's body runs in holds the function's place under a key no
; program can write, so the forms in the body know which function they are in. A tail
; call leaves nothing behind to look at, so a failure is placed where it is made, by
; the innermost form that has the environment (placed), and only once: what it passes
; through on the way out leaves it alone.

; Whether the failure now on its way out has been placed. start-steps clears it.
(global $failure-placed s32 mut 0)
; The same place as data, for evaluate-data (evaluator.wisp): the function and module it
; was made in, and the position the reader gave, which is in $failure-file ("": the input).
; $failure-form is the index of the input's form that failed, or -1.
(global $failure-function string mut 0)
(global $failure-module string mut 0)
(global $failure-file string mut 0)
(global $failure-form s32 mut -1)
(fn clear-failure-place () s32
  (begin
    (global.set $failure-placed 0)
    (global.set $failure-function "")
    (global.set $failure-module "")
    (global.set $failure-file "")
    (global.set $failure-form -1)
    (global.set $failure-line 0)
    (global.set $failure-column 0)
    0))
(fn note-place ((at value)) s32
  (begin
    (value-case at
      ((identifier name key home) (begin (global.set $failure-function name) (global.set $failure-module home) 0))
      (else (begin (global.set $failure-module (global.get $current-module)) 0)))
    0))

(fn place-key () string " in")
; A function's place: its name, "" for a lambda not (yet) defined as one, and its module.
(fn place ((name string) (home string)) value (identifier name "" home))
(fn place-binding ((at value)) binding (binding (place-key) at))
(fn find-place ((env (list binding))) value
  (lookup-local (place-key) env (i32.sub (list-len env) 1)))

; A compiled function's errors come out of its package with no place of their own, so they
; get the place of the provide that was called: QUALIFIED is "pkg:MODULE/NAME", and AT
; starts at MODULE and looks for the "/".
(fn package-env ((qualified string) (at s32)) (list binding)
  (if (i32.ge_s at (string-len qualified)) (list-new binding)
    (if (i32.eq (string-ref qualified at) 47)
      (list-push (list-new binding)
        (place-binding (place (substring qualified (i32.add at 1) (string-len qualified)) (substring qualified 4 at))))
      (package-env qualified (i32.add at 1)))))

; A lambda made inside a function counts as part of it; one made at top level is
; nameless until a define names it.
(fn lambda-env ((env (list binding))) (list binding)
  (if (failed? (find-place env)) (list-push env (place-binding (place "" (global.get $current-module)))) env))

; (define NAME v): V, called NAME in errors if it is this module's nameless lambda. A
; closure that has a name keeps it, so (define g f) still says f.
(fn name-closure ((name string) (v value)) value
  (value-case v
    ((closure params body captured home)
      (if (if (string=? home (global.get $current-module)) (nameless? (find-place captured)) 0)
        (closure params body (list-push captured (place-binding (place name home))) home)
        v))
    (else v)))
(fn nameless? ((at value)) s32
  (value-case at ((identifier name key home) (i32.eq (string-len name) 0)) (else 0)))

; V, saying where it happened if it is a failure nobody placed. At top level (ENV has no
; place) the message stays as it is, but it is placed: a function it passes through on
; its way out did not make it. If a limit was met making V, that is the failure, whatever V is.
(fn placed ((v value) (env (list binding))) value
  (value-case (within-limits v)
    ((failure message)
      (if (global.get $failure-placed) v
        (begin
          (global.set $failure-placed 1)
          (note-place (find-place env))
          (failure (string-append message (place-suffix (find-place env)))))))
    (else v)))
(fn within-limits ((v value)) value
  (if (if (failed? v) (global.get $failure-placed) 0) v (limited v)))
(fn place-suffix ((at value)) string
  (value-case at
    ((identifier name key home)
      (string-append " (in " (string-append (if (string-len name) name "a lambda")
        (string-append ", module " (string-append home ")")))))
    (else "")))
