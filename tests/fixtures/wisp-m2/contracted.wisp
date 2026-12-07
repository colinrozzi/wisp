; Compiled Wisp M2: contracted provides become typed exports (wisp_contract.rs). Each export
; takes a step budget and the contract's arguments, and answers (result (tuple R s32) string).
(module contracted
  (provide (contract-out
    (total (-> (list s32) s32))
    (join-all (-> string (list string) string))
    (classify (-> s32 string))
    (spin (-> s32 s32))
    (liar (-> s32 string))))
  (define fold (lambda (f acc xs) (if (null? xs) acc (fold f (f acc (car xs)) (cdr xs)))))
  (define total (lambda (xs) (fold (lambda (a b) (+ a b)) 0 xs)))
  (define join-all (lambda (sep xs)
    (fold (lambda (acc x) (if (string=? acc "") x (string-append acc (string-append sep x)))) "" xs)))
  (define classify (lambda (n) (cond ((< n 0) "neg") ((= n 0) "zero") (else "pos"))))
  (define spin (lambda (n) (spin n)))
  ; breaks its contract: answers an s32 where a string was promised
  (define liar (lambda (n) n)))
