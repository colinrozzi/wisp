; The contract of apply in ../VERIFICATION.md: want unsat, unsat, then sat for the broken version.
(declare-datatypes ((option 1)) ((par (T) ((none) (some (val T))))))
(declare-datatypes ((status 0)) (((open) (in-progress) (done) (closed))))
(declare-datatypes ((ticket 0)) (((mk (reporter String) (assignee (option String)) (st status)))))
(declare-datatypes ((action 0)) (((set-status (s status)) (assign (key String)) (comment (text String)))))
(declare-datatypes ((event 0)) (((ev (author String) (act action)))))
(declare-datatypes ((res 0)) (((ok (okt ticket)) (err (why String)))))
(define-fun runs ((t ticket) (w String)) Bool (or (= w (reporter t)) (match (assignee t) (((some k) (= w k)) (none false)))))
; the spec of one event, stated apart from the code
(define-fun allowed ((t ticket) (e event)) Bool (or ((_ is comment) (act e)) (runs t (author e))))
(define-fun after ((t ticket) (e event)) ticket (match (act e) (((set-status x) (mk (reporter t) (assignee t) x)) ((assign k) (mk (reporter t) (some k) (st t))) ((comment c) t))))
; the code
(define-fun apply ((t ticket) (e event)) res (match (act e) (
 ((set-status x) (ite (runs t (author e)) (ok (mk (reporter t) (assignee t) x)) (err "no")))
 ((assign k) (ite (runs t (author e)) (ok (mk (reporter t) (some k) (st t))) (err "no")))
 ((comment c) (ok t)))))
(define-fun apply-broken ((t ticket) (e event)) res (match (act e) (
 ((set-status x) (ite (runs t (author e)) (ok (mk (reporter t) (assignee t) x)) (err "no")))
 ((assign k) (ite true (ok (mk (reporter t) (some k) (st t))) (err "no")))
 ((comment c) (ok t)))))
(define-fun meets ((t ticket) (e event) (r res)) Bool (match r (
  ((ok n) (and (allowed t e) (= n (after t e))))
  ((err m) (not (allowed t e))))))
(declare-const T ticket)(declare-const evt event)(declare-const N ticket)
(echo "apply meets its contract")
(push)(assert (not (meets T evt (apply T evt))))(check-sat)(pop)
(echo "so a changed status or assignee means the author ran it")
(push)(assert (meets T evt (ok N)))
(assert (or (distinct (st N) (st T)) (distinct (assignee N) (assignee T))))(assert (not (runs T (author evt))))(check-sat)(pop)
(echo "without the check on assign")
(push)(assert (not (meets T evt (apply-broken T evt))))(check-sat)(get-value (T evt))(pop)
