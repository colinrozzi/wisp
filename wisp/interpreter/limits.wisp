; What an evaluation may use. Past a limit it ends as an ordinary failure, so the session
; and its definitions survive; running out of wasm memory, or meeting Theater's deadline, is
; a trap, and a trapped actor never runs again (PRINCIPLES.md, t-fae8e2).
;
; Steps count work, and the evaluator (or compiled code) holds their limit; here is what the
; builtins add to them. Memory is the heap's live bytes: values are freed with their last
; reference, so that is what the session holds and what the evaluation is using.

; What the builtins have copied since it was last asked, in evaluation steps. Values are
; immutable, so (list-push xs v) or (cdr xs) copies the list, and a loop that grows one
; takes time by its square. Each step takes these too, so that the step limit bounds the
; time a loop takes whatever it does: copying 64 items, or 4096 bytes of a string, takes
; about as long as a step or less. A smaller copy costs only its own step.
(global $copy-steps s32 mut 0)
(fn charge-items ((n s32)) s32
  (begin (global.set $copy-steps (i32.add (global.get $copy-steps) (i32.div_s n 64))) 0))
(fn charge-bytes ((n s32)) s32
  (begin (global.set $copy-steps (i32.add (global.get $copy-steps) (i32.div_s n 4096))) 0))
(fn take-copy-steps () s32
  (let (n (global.get $copy-steps))
    (begin (global.set $copy-steps 0) n)))
; A walk over a value visits a list once for each way to reach it, and n lists that each hold
; the one before twice have 2^n ways. So a builtin that walks charges a step a list, and stops
; when this is true: it has charged as many as any evaluation has.
(fn charge-walk () s32
  (begin (global.set $copy-steps (i32.add (global.get $copy-steps) 1)) (walked-out?)))
(fn walked-out? () s32 (i32.ge_s (global.get $copy-steps) 20000000))

; An evaluation or handler call may add 256 MiB to what the session holds, and a session may
; hold 1 GiB. Wasm has 4 GiB: the rest is for what a builtin makes of its input before the
; next check, and for freed blocks of sizes nothing asks for again. A session at its limit
; still gets 16 MiB, enough to let go of something.
(global $heap-most s64 mut 1073741824s64)   ; the live bytes the running evaluation may reach
(global $heap-session s32 mut 0)            ; 1: that is the session's limit, not its own
(global $heap-short s32 mut 0)              ; 1: it needed more
(fn heap-live () s64 (i64.extend_i32_u (i32.load (heap-stats))))
(fn start-heap () s32
  (let (live (heap-live))
    (let (session (i32.wrap_i64 (i64.extend_i32_s (i64.gt_s live 805306368s64))))
      (begin
        (global.set $heap-short 0)
        (global.set $heap-session session)
        (global.set $heap-most
          (if (i32.eq session 0) (i64.add live 268435456s64)
            (if (i64.gt_s live 1056964608s64) (i64.add live 16777216s64) 1073741824s64)))
        0))))
; Would EXTRA more bytes take the evaluation past its limit? Once one does, it stays so: the
; evaluation is over, and whatever is still on its way out is dropped (limited). So a helper
; with no failure to give may answer anything, and stop.
(fn heap-short? ((extra s64)) s32
  (if (global.get $heap-short) 1
    (if (i64.gt_s (i64.add (heap-live) extra) (global.get $heap-most))
      (begin (global.set $heap-short 1) 1) 0)))

(fn limit-failure () value
  (failure (if (global.get $heap-short)
    (if (global.get $heap-session) "session memory limit (1 GiB)" "evaluation memory limit (256 MiB)")
    "evaluation step limit")))
; V, or why it can't be: a builtin that made it met a limit and stopped partway.
(fn limited ((v value)) value
  (if (if (global.get $heap-short) 1 (walked-out?)) (limit-failure) v))
