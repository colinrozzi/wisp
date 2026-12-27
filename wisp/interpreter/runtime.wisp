; The Wisp runtime: the value type and the builtins, without the reader or the evaluator
; (compiler plan M1, wisp docs/changes/WISP-COMPILER.md). The evaluator includes it; compiled
; Wisp will call these same functions directly.
(include "values.wisp")
(include "printer.wisp")
(include "primitives.wisp")
(include "integers.wisp")
(include "decimal.wisp")
(include "floats.wisp")
(include "collections.wisp")
(include "containers.wisp")
(include "types.wisp")
(include "call-types.wisp")
(include "runtime-support.wisp")
(include "patterns.wisp")
