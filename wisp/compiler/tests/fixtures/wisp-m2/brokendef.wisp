; A module whose define fails as it loads. Interpreted, the require fails and nothing of the
; module runs; compiled, the package fails closed: every export answers the load's failure,
; even one that doesn't touch the define (lux).
(module brokendef
  (provide (contract-out (fine (-> s32 s32))))
  (define bad (car (list)))
  (define fine (lambda (n) n)))
