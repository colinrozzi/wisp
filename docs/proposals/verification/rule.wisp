; The worked example of ../VERIFICATION.md, in the Granite of today: no contracts, s32 for bool.
; main answers 110: bob may not assign, ann may, bob (now the assignee) may close, eve may not.
(variant status (open) (in-progress) (done) (closed))
(record ticket (reporter string) (assignee (option string)) (status status))
(variant action (set-status status) (assign string) (comment string))
(record event (author string) (action action))

(fn assigned-to ((t ticket) (who string)) s32
  (match (ticket.assignee t)
    ((some k) (string=? who k))
    ((none) 0)))

(fn runs ((t ticket) (who string)) s32
  (if (string=? who (ticket.reporter t)) 1 (assigned-to t who)))

(fn apply ((t ticket) (e event)) (result ticket string)
  (match (event.action e)
    ((set-status s)
      (if (runs t (event.author e))
        (ok ticket string (ticket (ticket.reporter t) (ticket.assignee t) s))
        (err ticket string "only its reporter and its assignee may do that")))
    ((assign k)
      (if (runs t (event.author e))
        (ok ticket string (ticket (ticket.reporter t) (some string k) (ticket.status t)))
        (err ticket string "only its reporter and its assignee may do that")))
    ((comment text) (ok ticket string t))))

(global $ticket ticket mut 0)
(global $log (list event) mut 0)
(fn handle ((e event)) s32
  (match (apply (global.get $ticket) e)
    ((ok t) (begin (global.set $ticket t) (global.set $log (list-push (global.get $log) e)) 1))
    ((err why) 0)))
(export (fn main () s32
  (begin
    (global.set $ticket (ticket "ann" (none string) (open)))
    (global.set $log (list-new event))
    (let (a (handle (event "bob" (assign "bob"))))
    (let (b (handle (event "ann" (assign "bob"))))
    (let (c (handle (event "bob" (set-status (done)))))
    (let (d (handle (event "eve" (set-status (closed)))))
      (i32.add (i32.mul a 1000) (i32.add (i32.mul b 100) (i32.add (i32.mul c 10) d))))))))))
