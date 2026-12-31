; theater:simple/timer: its imports with their typed signatures (so the interface hash is
; Theater's) and the now verb. set-interval and clear-interval stay in rpc.wisp: they open
; and close timer handles the interpreter tracks (track-verb).
; Included by rpc.wisp, and by a compiled package that calls now (wisp-compiler).

(import theater:simple/timer now () u64)
(import theater:simple/timer set-interval ((name string) (interval-ms u64)) (result string string))
(import theater:simple/timer clear-interval ((name string)) (result unit string))

(fn apply-timer-now ((args (list value))) value
  (if (i32.ne (list-len args) 0) (failure "now expects no arguments")
    (unmarshal (raw-invoke "theater:simple/timer" "now" (arg-tuple (list-new value))))))
