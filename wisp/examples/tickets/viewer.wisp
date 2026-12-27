; viewer — the pages over HTTP: a request to the page that answers it, and the connections.
;
;   GET /                       the projects
;   GET /p/<project id>         its tickets; ?status=open for only those
;   GET /t/<ticket id>          a ticket, its parts, comments and links; t-<its start> will do, and so will
;                               the id it had before ntwk-tickets moved it to its new format
(module viewer
  (require pages "./pages.wisp")
  (require core "./core.wisp")
  (require list "std/list.wisp")
  (require str "std/str.wisp")
  (require http "std/http.wisp")
  (provide viewer-reply viewer-start on-connection on-data on-close on-tick)

  (define html (lambda (status body) (http-reply status "text/html; charset=utf-8" body)))
  (define missing (lambda (what) (html 404 (message-page "Not found" what))))
  (define begins (lambda (s start) (= (string-index s start) 0)))

  ; The one x of xs that has an id starting with `id`, as ntwk-tickets finds one: a list of it, or
  ; of none or several. ids-of gives the ids x goes by.
  (define named (lambda (ids-of id xs)
    (filter (lambda (x) (not (null? (filter (lambda (i) (begins i id)) (ids-of x))))) xs)))
  ; At least the 6 characters a ticket goes by, so /t/ and /p/ alone are nothing's name
  (define id? (lambda (s) (and (>= (string-len s) 6) (hex? s))))

  (define show-project (lambda (id query ps ts)
    (let (found (if (id? id) (named (lambda (p) (list (proj.id p))) id ps) (list)))
      (if (= (length found) 1)
        (html 200 (project-page (car found) ts (after query "status=")))
        (missing "There is no such project here.")))))

  ; A ticket whose project hasn't arrived isn't shown yet
  (define show-ticket (lambda (id ps ts notes-of)
    (let (found (if (id? id) (named (lambda (t) (list (tick.id t) (tick.was t))) id ts) (list)))
      (if (= (length found) 1)
        (let (t (car found))
          (let (of (filter (lambda (p) (string=? (proj.id p) (tick.project t))) ps))
            (if (null? of) (missing "This ticket's project hasn't arrived here yet.")
              (match (notes-of (tick.id t))
                ((ok notes) (html 200 (ticket-page t (car of) notes ts)))
                ((err why) (unwell why))))))
        (missing (if (null? found) "There is no such ticket here." "More than one ticket's id starts like that."))))))
  (define unwell (lambda (why) (html 502 (message-page "The tickets core didn't answer" why))))

  (define route (lambda (path query ps ts notes-of)
    (cond
      ((string=? path "/") (html 200 (projects-page ps ts)))
      ((begins path "/p/") (show-project (drop path 3) query ps ts))
      ((begins path "/t/") (show-ticket (bare (drop path 3)) ps ts notes-of))
      (else (missing "There is no such page.")))))
  (define bare (lambda (name) (if (begins name "t-") (drop name 2) name)))

  ; (viewer-reply r projects tickets notes-of): the reply to a request. projects and tickets
  ; are functions of nothing, notes-of one of a ticket's id, each giving (ok list) or
  ; (err why), so a page can be tried with no node: (lambda () (ok (list ...))).
  (define viewer-reply (lambda (r projects tickets notes-of)
    (if (not (or (string=? (http-method r) "GET") (string=? (http-method r) "HEAD")))
      (http-with-header (http-text 405 "This only shows tickets: GET\n") "Allow" "GET, HEAD")
      (match (projects)
        ((err why) (unwell why))
        ((ok ps) (match (tickets)
          ((err why) (unwell why))
          ((ok ts) (route (http-path r) (http-query r) ps ts notes-of))))))))

  ; ── the actor ─────────────────────────────────────────────────────────
  ; The core, once started: a module can't change a binding, but it can a vector
  (define running (vector))
  (define the-core (lambda () (vector-ref running 0)))

  ; at most 8 KiB of head and no body to speak of
  (define server (http-server-with
    (lambda (r) (viewer-reply r (lambda () (core-projects (the-core))) (lambda () (core-tickets (the-core)))
                  (lambda (id) (core-notes (the-core) id))))
    8192 1024))
  (define on-connection (lambda (cid) (http-connection server cid)))
  (define on-data (lambda (e) (http-data server e)))
  (define on-close (lambda (e) (http-closed server e)))
  ; std/http has a timer of its own here
  (define on-tick (lambda (name)
    (if (string=? name "sync") (begin (http-tick server) (core-sync (the-core)) "synced") (http-tick server))))

  ; (viewer-start addr packages home peers): serve on addr; the rest is core-start's.
  (define viewer-start (lambda (addr packages home peers)
    (begin
      (step-limit 20000000)   ; a list costs about 1,500 steps a ticket: 13,000 tickets
      (vector-push! running (core-start packages home peers))
      (set-interval "sync" 5000)
      (tcp-set-write-timeout 10000)   ; a client that won't read can't hold the actor
      (tcp-listen addr)))))
