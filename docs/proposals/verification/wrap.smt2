; Why wrapping has to be modelled: the first is sat (a counterexample), the second unsat.
(define-fun wrap ((x Int)) Int (ite (> x 2147483647) (- x 4294967296) (ite (< x (- 2147483648)) (+ x 4294967296) x)))
(declare-const lo Int)(declare-const hi Int)
(assert (and (<= 0 lo) (< lo hi) (<= hi 2147483647)))
(echo "mid = (lo+hi)/2, in range?")(push)(define-fun s1 () Int (wrap (+ lo hi)))
(define-fun m1 () Int (ite (>= s1 0) (div s1 2) (- (div (- s1) 2))))(assert (not (and (<= lo m1) (< m1 hi))))(check-sat)(get-value (lo hi m1))(pop)
(echo "mid = lo+(hi-lo)/2")(push)(define-fun m2 () Int (wrap (+ lo (div (wrap (- hi lo)) 2))))(assert (not (and (<= lo m2) (< m2 hi))))(check-sat)(pop)
