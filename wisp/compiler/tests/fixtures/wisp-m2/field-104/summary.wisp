; test-eventmodel's summary (field tests/test-eventmodel), as a module to compile with
; eventmodel.wisp: one line per event text, "error: why" or "ok" and the fields read.
(module summary
  (provide summary covers)
  (require eventmodel "./eventmodel.wisp")
  (require list "std/list.wisp")
  (require str "std/str.wisp")
  (define joined (lambda (xs) (fold (lambda (acc x) (if (string=? acc "") x (string-append acc "," x))) "" xs)))
  (define summary (lambda (t)
    (match (event-parse "id" "sig" t)
      ((err why) why)
      ((ok e)
        (string-append "ok author=" (event.author e) " scope=" (event.scope e) " kind=" (event.kind e)
                       " time=" (event.time e) " parents=" (joined (event.parents e)) " links=" (joined (event.links e))
                       " body=" (number->string (string-len (event.body e))))))))
  (define covers (lambda (prefix scope) (scope-covers? prefix scope))))
