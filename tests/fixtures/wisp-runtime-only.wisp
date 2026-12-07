; The Wisp runtime alone: the value type and the builtins, with no reader and no evaluator
; (compiler plan M1, docs/changes/WISP-COMPILER.md). Compiled Wisp calls these functions
; directly; this fixture pins that runtime.wisp compiles without the rest of the interpreter.
(include "../../wisp/interpreter/runtime.wisp")

(fn args1 ((a value)) (list value) (list-push (list-new value) a))
(fn args2 ((a value) (b value)) (list value) (list-push (args1 a) b))
(fn args3 ((a value) (b value) (c value)) (list value) (list-push (args2 a b) c))
(fn int-of ((v value)) s32 (value-case v ((integer n) n) (else -1)))

; strings (primitives.wisp): (string-len (string-append "abc" "de")) = 5
(export (fn runtime-strings () s32
  (int-of (apply-string "string-len"
    (args1 (apply-string "string-append" (args2 (text "abc") (text "de"))))))))

; containers (containers.wisp): a vector of three, its length = 3
(export (fn runtime-containers () s32
  (int-of (apply-container "vector-length"
    (args1 (apply-container "vector" (args3 (integer 1) (integer 2) (integer 3))))))))

; numbers (floats.wisp, integers.wisp): (+ 40 2) = 42
(export (fn runtime-numbers () s32
  (int-of (apply-builtin "+" (args2 (integer 40) (integer 2))))))
