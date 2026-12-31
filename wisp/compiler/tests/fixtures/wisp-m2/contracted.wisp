; Compiled Wisp M2: contracted provides become typed exports (wisp_contract.rs). Each export
; takes a step budget and the contract's arguments, and answers (result R string).
(module contracted
  (provide (contract-out
    (total (-> (list s32) s32))
    (join-all (-> string (list string) string))
    (classify (-> s32 string))
    (spin (-> s32 s32))
    (grow (-> string string))
    (unpack (-> string bool))
    (rejoin (-> string s32 string))
    (cut-past (-> string string))
    (liar (-> s32 string))))
  (define fold (lambda (f acc xs) (if (null? xs) acc (fold f (f acc (car xs)) (cdr xs)))))
  (define total (lambda (xs) (fold (lambda (a b) (+ a b)) 0 xs)))
  (define join-all (lambda (sep xs)
    (fold (lambda (acc x) (if (string=? acc "") x (string-append acc (string-append sep x)))) "" xs)))
  (define classify (lambda (n) (cond ((< n 0) "neg") ((= n 0) "zero") (else "pos"))))
  (define spin (lambda (n) (spin n)))
  (define grow (lambda (s) (grow (string-append s s))))
  ; its last call needs too much, so no later step finds out
  (define unpack (lambda (s) (< 0 (vector-length (list->vector (string->bytes s))))))
  ; its bytes cut into pieces of n, and joined back
  (define cut (lambda (data from n out)
    (let (to (+ from n))
      (if (< to (length data)) (cut data to n (list-push out (bytes-slice data from to)))
        (list-push out (bytes-slice data from (length data)))))))
  (define rejoin (lambda (s n) (bytes->string (bytes-concat (cut (string->bytes s) 0 n (list))))))
  (define cut-past (lambda (s) (bytes->string (bytes-slice (string->bytes s) 0 (+ (string-len s) 1)))))
  ; breaks its contract: answers an s32 where a string was promised
  (define liar (lambda (n) n)))
