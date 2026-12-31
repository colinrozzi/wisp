; The Wisp actor as the daemon ships it: the interpreter (actor-main.wisp) with
; no embedded sources. A bundled package (0290) is actor-main.wisp plus a
; generated embedded-install that loads its sources; see bundle.rs in theater-repl.
(include "actor-main.wisp")
(fn embedded-install () s32 0)

; The public evaluation operation, reachable through rpc.call and discoverable
; through rpc.describe. Source in, printed value (or "error:" diagnostic) out. A
; session has it; a bundled package only when built with it (0305: a package
; normally takes no code at runtime).
(export "theater:simple/wisp.evaluate"
  (fn actor-evaluate ((source string)) string
    (evaluate source)))

; The same, with its answer as data: see evaluate-data in evaluator.wisp.
(export "theater:simple/wisp.evaluate-data"
  (fn actor-evaluate-data ((source string)) evaluation
    (evaluate-data source)))
