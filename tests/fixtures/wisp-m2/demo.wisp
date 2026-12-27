; Compiled Wisp M2's first fixture: the forms eventmodel uses, compiled by wisp_emit and
; checked by tests/wisp_compiler.rs against the answers the interpreter gives.
(module demo
  (provide total join-all classify spin)
  (define add (lambda (a b) (+ a b)))
  (define fold (lambda (f acc xs) (if (null? xs) acc (fold f (f acc (car xs)) (cdr xs)))))
  ; a top-level function passed as a value
  (define total (lambda (xs) (fold add 0 xs)))
  ; a lambda capturing sep
  (define join-all (lambda (sep xs)
    (fold (lambda (acc x) (if (string=? acc "") x (string-append acc (string-append sep x)))) "" xs)))
  (define classify (lambda (n)
    (cond ((< n 0) "neg")
          ((= n 0) "zero")
          (else (let (big (> n 100)) (if (and big (< n 1000)) "big" "small"))))))
  ; never ends: the step budget must stop it
  (define spin (lambda (n) (spin n)))
  ; each push copies the list, and costs steps by its length
  (define fill (lambda (xs n) (if (= n 0) xs (fill (list-push xs n) (- n 1)))))
  ; mutual recursion that never ends: every function entry charges a step (lux)
  (define ping (lambda (n) (pong (+ n 1))))
  (define pong (lambda (n) (ping (+ n 1))))
  ; a name neither defined, imported nor a builtin: the interpreter's error, when evaluated
  (define broken (lambda () (no-such-fn 1)))

  ; the function shorthand, and a let of several bindings: each value is evaluated
  ; outside the let, so this swaps, and the lambda captures both
  (define (swapped a b) (let ((a b) (b a)) ((lambda (c) (+ (* 10 a) (+ b c))) 100))))
