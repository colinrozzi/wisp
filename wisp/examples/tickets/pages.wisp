; pages — the ticket viewer's pages: its records in, HTML out. It calls no host verb, so a
; page can be tried at the REPL with records made by hand:
;
;   (require pages "tickets/pages.wisp")
;   (projects-page (list (proj "25c5" "demo" "1c07" (list-push (list-new string) "1c07") (list-new string) 0)) (list))
;
; Everything that came from a ticket passes through `escape` before it is in a page.
(module pages
  (require list "std/list.wisp")
  (require str "std/str.wisp")
  ; With contracts, so that `theater-repl bundle --compile` can compile it (README.md)
  (provide proj tick note proj.id tick.id tick.was tick.project
    (contract-out
      (escape fn<string -> string>)
      (projects-page fn<list<proj> list<tick> -> string>)
      (project-page fn<proj list<tick> string -> string>)
      (ticket-page fn<tick proj list<note> list<tick> -> string>)
      (message-page fn<string string -> string>)))

  ; Of ntwk:tickets/core's project, ticket and change, what the pages show (core.wisp fills
  ; them in). Their counts are u32, which a record here can't hold, so these are s32.
  ; managers: the members its author, the creator, named so
  (record proj (id string) (name string) (author string) (members list<string>) (managers list<string>)
               (tickets s32))
  ; was: the id it had before ntwk-tickets moved it to its new format, or "". owner: whose runner
  ; opened it, or "" if a runner didn't
  (record tick (id string) (was string) (project string) (parent string) (title string) (body string)
               (reporter string) (owner string) (assignee string) (status string) (comments s32) (links s32))
  ; kind: status, assign, comment or link
  (record note (author string) (kind string) (text string))

  ; In the order a list has them: what is being done, then what could be
  (define statuses (list "in-progress" "open" "done" "closed"))

  ; ── text ──────────────────────────────────────────────────────────────
  (define swap (lambda (s old new) (if (< (string-index s old) 0) s (join (split s old) new))))
  ; Text as HTML, safe between tags and in a double-quoted attribute.
  (define escape (lambda (s)
    (swap (swap (swap (swap s "&" "&amp;") "<" "&lt;") ">" "&gt;") "\"" "&quot;")))

  (define short (lambda (s n) (if (> (string-len s) n) (substring s 0 n) s)))
  ; "t-" and the start of its id, as ntwk-tickets names it
  (define ticket-name (lambda (id) (string-append "t-" (short id 6))))
  ; A key by its start; the whole of it on hover
  (define who (lambda (key)
    (if (string=? key "") "<span class=\"dim\">no one</span>"
      (string-append "<span class=\"key\" title=\"" (escape key) "\">" (escape (short key 8)) "</span>"))))
  (define plural (lambda (n one)
    (string-append (number->string n) " " one (if (= n 1) "" "s"))))

  ; f's HTML for each x, joined
  (define each (lambda (f xs) (join (map f xs) "\n")))

  ; ── the frame ─────────────────────────────────────────────────────────
  (define css "
:root { color-scheme: light dark; --dim: #6b7280; --line: #8884; --link: light-dark(#1d4ed8, #93b4ff); }
body { font: 16px/1.5 system-ui, sans-serif; max-width: 60rem; margin: 0 auto; padding: 1rem; }
a { color: var(--link); }
h1 { font-size: 1.4rem; line-height: 1.3; margin: .5rem 0; overflow-wrap: anywhere; }
h2 { font-size: 1rem; margin: 1.5rem 0 .25rem; }
ul, ol { list-style: none; padding: 0; margin: 0; }
li { border-top: 1px solid var(--line); padding: .5rem 0; overflow-wrap: anywhere; }
nav a { margin-right: .75rem; }
nav a[aria-current] { color: inherit; font-weight: 600; text-decoration: none; }
.dim, .meta { color: var(--dim); font-size: .875rem; }
.key { font-family: ui-monospace, monospace; }
.status { font-size: .8rem; border: 1px solid; border-radius: 1rem; padding: .05rem .5rem; white-space: nowrap; }
.open { color: light-dark(#1d4ed8, #93b4ff); } .in-progress { color: light-dark(#92400e, #fbbf24); }
.done { color: light-dark(#166534, #6ee7a0); } .closed { color: var(--dim); }
.text { white-space: pre-wrap; overflow-wrap: anywhere; margin: .25rem 0; }
")
  ; title is text; body is HTML
  (define page (lambda (title body)
    (string-append
      "<!doctype html>\n<html lang=\"en\">\n<head>\n<meta charset=\"utf-8\">\n"
      "<meta name=\"viewport\" content=\"width=device-width, initial-scale=1\">\n"
      "<title>" (escape title) "</title>\n<style>" css "</style>\n</head>\n<body>\n"
      body "\n</body>\n</html>\n")))
  (define message-page (lambda (title said)
    (page title (string-append "<p><a href=\"/\">Projects</a></p>\n<h1>" (escape title) "</h1>\n<p class=\"text\">"
      (escape said) "</p>"))))

  (define link-to (lambda (href said) (string-append "<a href=\"" (escape href) "\">" (escape said) "</a>")))
  (define project-link (lambda (p) (link-to (string-append "/p/" (proj.id p)) (proj.name p))))
  (define status-of (lambda (s) (string-append "<span class=\"status " (escape s) "\">" (escape s) "</span>")))

  ; ── projects ──────────────────────────────────────────────────────────
  (define with-status (lambda (s ts) (filter (lambda (t) (string=? (tick.status t) s)) ts)))
  (define by-status (lambda (ts) (fold (lambda (out s) (append out (with-status s ts))) (list) statuses)))
  (define of-project (lambda (p ts) (filter (lambda (t) (string=? (tick.project t) (proj.id p))) ts)))
  ; "2 open, 1 done": the statuses that some ticket has
  (define tally (lambda (ts)
    (let (counts (filter (lambda (c) (> (list-get c 1) 0))
                   (map (lambda (s) (list s (length (with-status s ts)))) statuses)))
      (if (null? counts) "no tickets"
        (join (map (lambda (c) (string-append (number->string (list-get c 1)) " " (car c))) counts) ", ")))))

  (define project-item (lambda (p ts)
    (string-append "<li>" (project-link p) " <div class=\"meta\">" (tally ts) " · "
      (plural (length (proj.members p)) "member") "</div></li>")))
  ; Every project, and every ticket for their tallies.
  (define projects-page (lambda (ps ts)
    (page "Projects"
      (string-append "<h1>Projects</h1>\n"
        (if (null? ps) "<p class=\"dim\">None yet.</p>"
          (string-append "<ul>\n" (each (lambda (p) (project-item p (of-project p ts))) ps) "\n</ul>"))))))

  ; ── a project's tickets ───────────────────────────────────────────────
  (define ticket-item (lambda (t)
    (string-append "<li>" (status-of (tick.status t)) " "
      (link-to (string-append "/t/" (tick.id t)) (tick.title t))
      " <div class=\"meta\"><span class=\"key\">" (escape (ticket-name (tick.id t))) "</span> · for "
      (who (tick.assignee t)) " · " (plural (tick.comments t) "comment") " · " (plural (tick.links t) "link")
      "</div></li>")))
  (define ticket-list (lambda (ts) (string-append "<ul>\n" (each ticket-item ts) "\n</ul>")))

  (define tab (lambda (href said here)
    (string-append "<a href=\"" (escape href) "\"" (if here " aria-current=\"page\"" "") ">" (escape said) "</a>")))
  (define tabs (lambda (p ts status)
    (let (here (string-append "/p/" (proj.id p)))
      (string-append "<nav>" (tab here (string-append "all " (number->string (length ts))) (string=? status ""))
        (each (lambda (s)
                (tab (string-append here "?status=" s)
                     (string-append s " " (number->string (length (with-status s ts))))
                     (string=? status s)))
              statuses)
        "</nav>"))))
  (define member-item (lambda (p k)
    (string-append "<li>" (who k)
      (cond ((string=? k (proj.author p)) ", its creator")
            ((member k (proj.managers p) string=?) ", a manager")
            (else ""))
      "</li>")))
  ; A project and its tickets (those of others are left out): the ones with `status`, or all of
  ; them if it isn't a status.
  (define project-page (lambda (p all asked)
    (let ((ts (of-project p all)) (status (if (member asked statuses string=?) asked "")))
      (let (shown (if (string=? status "") (by-status ts) (with-status status ts)))
        (page (proj.name p)
          (string-append "<p><a href=\"/\">Projects</a></p>\n<h1>" (escape (proj.name p)) "</h1>\n"
            (tabs p ts status)
            (if (null? shown) "<p class=\"dim\">No tickets.</p>" (ticket-list shown))
            "\n<h2>Members</h2>\n<ul>\n"
            (each (lambda (k) (member-item p k)) (proj.members p))
            "\n</ul>"))))))

  ; ── a ticket ──────────────────────────────────────────────────────────
  (define begins (lambda (s start) (= (string-index s start) 0)))
  ; Only a web address becomes a link: a member can link anything, javascript: too.
  (define ref-link (lambda (ref)
    (if (or (begins ref "https://") (begins ref "http://"))
      (string-append "<a rel=\"noreferrer\" href=\"" (escape ref) "\">" (escape ref) "</a>")
      (string-append "<span class=\"key\">" (escape ref) "</span>"))))
  (define note-item (lambda (n)
    (let ((kind (note.kind n)) (said (note.text n)) (by (who (note.author n))))
      (string-append "<li>"
        (cond
          ((string=? kind "comment")
            (string-append "<div class=\"meta\">" by " said</div><div class=\"text\">" (escape said) "</div>"))
          ((string=? kind "link") (string-append "<span class=\"meta\">" by " linked</span> " (ref-link said)))
          ((string=? kind "status") (string-append "<span class=\"meta\">" by " made it</span> " (status-of said)))
          ((string=? kind "assign") (string-append "<span class=\"meta\">" by " gave it to " (who said) "</span>"))
          ; a kind this doesn't know: a newer core's
          (else (string-append "<span class=\"meta\">" by " " (escape kind) "</span> " (escape said))))
        "</li>"))))
  (define section (lambda (title html) (string-append "\n<h2>" title "</h2>\n" html)))

  ; A ticket: its project, what happened to it, and every ticket, to find its parent and parts
  ; among. A parent that isn't here goes by its id.
  (define ticket-page (lambda (t p notes all)
    (let ((up (tick.parent t))
          (parts (filter (lambda (x) (and (string=? (tick.parent x) (tick.id t))
                                          (string=? (tick.project x) (tick.project t)))) all))
          (linked (filter (lambda (n) (string=? (note.kind n) "link")) notes)))
      (page (tick.title t)
        (string-append "<p><a href=\"/\">Projects</a> / " (project-link p) "</p>\n<h1>" (escape (tick.title t)) "</h1>\n"
          "<p>" (status-of (tick.status t)) " <span class=\"meta\"><span class=\"key\">" (escape (ticket-name (tick.id t)))
          "</span> · by " (who (tick.reporter t))
          (if (string=? (tick.owner t) "") "" (string-append ", a runner of " (who (tick.owner t))))
          " · for " (who (tick.assignee t)) "</span></p>"
          (if (string=? (tick.was t) "") "" (string-append "\n<p class=\"meta\"><span class=\"key\">"
            (escape (ticket-name (tick.was t))) "</span> before it was moved</p>"))
          (if (string=? up "") ""
            (let (found (filter (lambda (x) (string=? (tick.id x) up)) all))
              (string-append "\n<p class=\"meta\">Part of "
                (link-to (string-append "/t/" up) (if (null? found) (ticket-name up) (tick.title (car found)))) "</p>")))
          (if (string=? (tick.body t) "") "" (string-append "\n<div class=\"text\">" (escape (tick.body t)) "</div>"))
          (if (null? parts) "" (section "Parts" (ticket-list parts)))
          (if (null? linked) "" (section "Links"
            (string-append "<ul>\n" (each (lambda (n) (string-append "<li>" (ref-link (note.text n)) "</li>")) linked) "\n</ul>")))
          (if (null? notes) "" (section "What happened" (string-append "<ol>\n" (each note-item notes) "\n</ol>")))))))))
