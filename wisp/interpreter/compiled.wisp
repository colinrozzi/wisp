; The modules compiled into this build (compiled Wisp, docs/changes/WISP-COMPILER.md M2).
; This file is the default: none. A bundle built with --compile replaces it with one that
; names its compiled modules and calls their packages (bundle.rs). require binds a compiled
; module's provides to (builtin "pkg:MODULE/NAME"), which apply-value routes here.

; The names a compiled module provides, or none: then require reads its source.
(fn compiled-module-exports ((name string)) (list string) (list-new string))

; The records a compiled module provides, as their (record NAME (field type) ...) forms:
; require declares them, so the records its package answers have a type here.
(fn compiled-module-records ((name string)) (list value) (list-new value))

; The records a compiled module's contracts name that a module it requires declares (eventmodel's
; event, for a compiled store): require declares them too, so their values have a type here,
; but doesn't provide them.
(fn compiled-module-types ((name string)) (list value) (list-new value))

; The compiled package that holds module NAME's state, or "": a module that may keep state,
; embedded in a package that doesn't share it. require refuses to load it interpreted (a source
; read at run time, which the bundle couldn't see): that would be a second copy of its state.
(fn compiled-module-embedded ((name string)) string "")

; Run compiled module NAME's top level (its package's start for it), as require does when it
; binds the module: nil, or the start's failure.
(fn compiled-module-start ((name string)) value (nil))

; Call MODULE/NAME in its package with ARGS.
(fn package-call ((qualified string) (args (list value))) value
  (failure (string-append "no compiled module provides " qualified)))
