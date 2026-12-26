; The heads shortcut of rules/src/lib.rs past(): if the parents cover every head, the past is everything.
; anc is ghost: each placed event's set of ancestors.
(declare-sort Id 0)
(declare-fun placed (Id) Bool)(declare-fun head (Id) Bool)(declare-fun anc (Id Id) Bool) ; (anc e a): a is an ancestor of e
(declare-const n Id)(declare-fun par (Id) Bool)(declare-fun ancn (Id) Bool)
(define-fun head2 ((e Id)) Bool (or (= e n) (and (head e) (not (par e)))))
(define-fun placed2 ((e Id)) Bool (or (= e n) (placed e)))
(define-fun anc2 ((e Id) (a Id)) Bool (ite (= e n) (ancn a) (anc e a)))
; invariant: heads are placed; ancestors are placed; every placed event is a head or an ancestor of one
(assert (forall ((h Id)) (=> (head h) (placed h))))
(assert (forall ((e Id) (a Id)) (! (=> (and (placed e) (anc e a)) (placed a)) :pattern ((anc e a)))))
(assert (forall ((e Id)) (! (=> (placed e) (or (head e) (exists ((h Id)) (and (head h) (anc h e))))) :pattern ((placed e)))))
; place n: new, its parents placed
(assert (not (placed n)))(assert (forall ((p Id)) (=> (par p) (placed p))))
(assert (forall ((a Id)) (= (ancn a) (or (par a) (exists ((p Id)) (and (par p) (anc p a)))))))
(echo "shortcut: parents cover the heads => past(n) = all placed")
(push)(assert (forall ((h Id)) (=> (head h) (par h))))(assert (not (forall ((e Id)) (= (ancn e) (placed e)))))(check-sat)(pop)
(echo "placed ancestors kept")
(push)(assert (not (forall ((e Id) (a Id)) (=> (and (placed2 e) (anc2 e a)) (placed2 a)))))(check-sat)(pop)
(echo "every placed event reaches a head: kept")
(push)(assert (not (forall ((e Id)) (=> (placed2 e) (or (head2 e) (exists ((h Id)) (and (head2 h) (anc2 h e))))))))(check-sat)(pop)
(echo "premises consistent (want sat or unknown, not unsat)")
(check-sat)
