; notes — a small HTTP service on std/http: it keeps notes in Theater's content store.
;
;   POST /notes        the body is a note -> 201 and its ref
;   GET  /notes/<ref>  -> 200 and the note, or 404
;
; In a theater-repl session whose filesystem root holds this file:
;
;   (require notes "notes.wisp")
;   (notes-start "127.0.0.1:8080")
;
;   $ curl --data-binary 'hello wisp' http://127.0.0.1:8080/notes
;   $ curl http://127.0.0.1:8080/notes/<ref>
;
; The handler is a plain function, so it can be tried with no connection at all:
;   (notes-handle (http-request "GET" "/notes/none" (list) ""))   ; after (require http)
(module notes
  (require http "std/http.wisp")
  (provide notes-handle notes-start on-connection on-data on-close on-tick)

  (define store (match (store-new) ((ok id) id) ((err e) (error e))))

  (define create (lambda (r)
    (match (store-put store (http-body r))
      ((ok ref) (http-text 201 (string-append ref "\n")))
      ((err e) (http-text 500 "could not store the note\n")))))
  (define show (lambda (ref)
    (match (store-get store ref)
      ((ok note) (http-text 200 (bytes->string note)))
      ((err e) (http-text 404 "no such note\n")))))

  (define notes-handle (lambda (r)
    (let ((get (string=? (http-method r) "GET")) (path (http-path r)))
      (if (string=? path "/notes")
        (if (string=? (http-method r) "POST") (create r)
          (http-with-header (http-text 405 "POST a note here\n") "Allow" "POST"))
        (if (and get (= (string-index path "/notes/") 0))
          (show (substring path 7 (string-len path)))
          (http-text 404 "not found\n"))))))

  ; at most 4 KiB of head and 64 KiB of note
  (define server (http-server-with notes-handle 4096 65536))
  (define on-connection (lambda (cid) (http-connection server cid)))
  (define on-data (lambda (e) (http-data server e)))
  (define on-close (lambda (e) (http-closed server e)))
  (define on-tick (lambda (name) (http-tick server)))

  (define notes-start (lambda (addr)
    (begin
      (tcp-set-write-timeout 10000)   ; a client that won't read can't hold the session
      (tcp-listen addr)))))
