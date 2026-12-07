; test-eventmodel's summary (field tests/test-eventmodel), as a module to compile with
; eventmodel.wisp: one line per event text, "error: why" or "ok" and the fields read.
(module summary
  (provide summary covers)
  (require eventmodel "./eventmodel.wisp")
  (require list "std/list.wisp")
  (require str "std/str.wisp")
  (define joined (lambda (xs) (fold (lambda (acc x) (if (string=? acc "") x (string-append acc "," x))) "" xs)))
  (define summary (lambda (t)
    (let (e (event-parse "id" "sig" t))
      (if (null? (cdr e)) (car e)
        (string-append "ok author=" (list-get e 2) " scope=" (list-get e 3) " kind=" (list-get e 4)
                       " time=" (list-get e 5) " parents=" (joined (list-get e 6)) " links=" (joined (list-get e 7))
                       " body=" (number->string (string-len (list-get e 8))))))))
  (define covers (lambda (prefix scope) (scope-covers? prefix scope))))
