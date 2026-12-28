; reload-on-save — watches the files of another session's modules, and reloads each one
; there when its file changes.
;
; It runs in a session of its own, beside the one you develop in ("main" here):
;
;   $ theater-repl new reloader
;   $ theater-repl eval reloader '(require reload-on-save "reload-on-save.wisp")'
;   $ theater-repl eval reloader '(reload-on-save "main")'
;
; Then save a file, and see how its reload went:
;
;   $ theater-repl wait reloader
;   on-tick: reloaded greet
;
; or `greet: error: ...`, with the old version still in place. A tick that finds nothing
; new records nothing, so `wait` sleeps until there is news. `theater-repl stop reloader`
; ends it.
;
; - Once a second it asks the session for its (modules), so a module required later is
;   watched too. It compares what files say, not their times: fs-meta has no time.
; - A module's file is compared with what it said when first seen here, so an edit made
;   before that isn't noticed.
; - Files that changed together are reloaded with the ones they require first.
; - After a reload that failed, the files the module requires are watched as well, since
;   the mistake may be in one the session hasn't loaded.
; - Both sessions must have the same filesystem root, as a daemon's sessions do.
(module reload-on-save
  (require (only-in list map filter fold append) "std/list.wisp")
  (require (only-in str split join) "std/str.wisp")
  (provide reload-on-save on-tick)

  ; A module can't change a binding, but it can a vector or a map
  (define target (vector ""))    ; the session's name
  (define trouble (vector ""))   ; why it couldn't be asked, last time
  (define seen (hash-map))       ; module name -> what (look) gave when it was last reloaded
  (define broken (hash-map))     ; the names of the modules whose last reload failed

  ; ── files ─────────────────────────────────────────────────────────────
  ; "" when there is no such file: a module from a URL or the daemon's own std/
  (define file-text (lambda (path) (match (fs-read-text path) ((ok text) text) ((err e) ""))))

  ; "lib/a.wisp/../../b.wisp" -> "b.wisp"
  (define clean (lambda (path)
    (let (parts (vector))
      (fold (lambda (_ part)
          (cond
            ((or (string=? part "") (string=? part ".")) 0)
            ((string=? part "..") (if (= (vector-length parts) 0) 0 (vector-pop! parts)))
            (else (vector-push! parts part))))
        0 (split path "/"))
      (join (vector->list parts) "/"))))
  (define relative (lambda (path) (or (= (string-index path "./") 0) (= (string-index path "../") 0))))
  (define wisp-path? (lambda (s)
    (let (n (string-len s))
      (and (> n 5) (string=? (substring s (- n 5) n) ".wisp") (= (string-index s "\n") -1)))))
  ; The files that the one at `path` names in quotes, as its requires do. One it only
  ; mentions does no harm: it is read, and that's all.
  (define required (lambda (path text)
    (map (lambda (p) (if (relative p) (clean (string-append path "/../" p)) p))
      (filter wisp-path? (split text "\"")))))
  ; `out`, then a (path text) for each file reachable from `path` and not in the map
  ; `visited`, each after the ones it requires
  (define reach (lambda (path visited out)
    (if (map-has? visited path) out
      (begin
        (map-set! visited path 1)
        (let (text (file-text path))
          (list-push (fold (lambda (out p) (reach p visited out)) out (required path text))
            (list path text)))))))
  (define path-of (lambda (file) (car file)))
  (define text-of (lambda (file) (car (cdr file))))
  (define all-text (lambda (path) (join (map text-of (reach path (hash-map) (list))) "\n")))

  ; ── the session ───────────────────────────────────────────────────────
  ; What it answers to a form: (ok text), or (err why) if it can't be asked
  (define ask (lambda (form)
    (let ((name (vector-ref target 0)))
      (let (found (filter (lambda (s) (string=? (session-info.name s) name)) (sessions)))
        (if (= (length found) 1)
          (match (call (session-info.actor (car found)) "theater:simple/wisp.evaluate" form)
            ((ok text) (ok text))
            ((err e) (err (string-append "can't ask " name ": " (error-text e)))))
          (err (string-append (if (null? found) "there is no session called " "more than one session is called ") name)))))))

  ; A module is (name source). They come as text, (("greet" "lib/greet.wisp") ...), so the
  ; names and sources are every other piece between quotes.
  (define pairs (lambda (pieces i out)
    (if (>= (+ i 2) (length pieces)) out
      (pairs pieces (+ i 4) (list-push out (list (list-get pieces i) (list-get pieces (+ i 2))))))))
  (define loaded (lambda ()
    (match (ask "(modules)")
      ((err why) (err why))
      ((ok text) (if (= (string-index text "error:") 0) (err text) (ok (pairs (split text "\"") 1 (list))))))))
  (define name-of (lambda (m) (car m)))
  (define source-of (lambda (m) (car (cdr m))))

  ; ── a tick ────────────────────────────────────────────────────────────
  (define look (lambda (m) (if (map-has? broken (name-of m)) (all-text (source-of m)) (file-text (source-of m)))))
  ; A file that is gone or empty is taken to be in the middle of a save
  (define changed? (lambda (m)
    (let (now (look m))
      (match (map-get seen (name-of m))
        ((none) (begin (map-set! seen (name-of m) now) false))
        ((some before) (not (or (string=? now "") (string=? now before))))))))

  (define in-order (lambda (due)
    (let (visited (hash-map))
      (fold (lambda (out file) (append out (filter (lambda (m) (string=? (source-of m) (path-of file))) due)))
        (list)
        (fold (lambda (files m) (reach (source-of m) visited files)) (list) due)))))

  ; The files are read before the reload, so a save during it counts as a change after it
  (define reload-one (lambda (m)
    (let ((name (name-of m)) (own (file-text (source-of m))) (whole (all-text (source-of m))))
      (match (ask (string-append "(reload " name ")"))
        ((err why) why)
        ((ok answer)
          (if (= (string-index answer "error:") 0)
            (begin (map-set! broken name 1) (map-set! seen name whole)
              (string-append name ": " answer))
            (begin (map-delete! broken name) (map-set! seen name own)
              (string-append "reloaded " name
                (if (string=? answer "()") "" (string-append ", which no longer provides " answer))))))))))

  ; What there is to tell, or "". The same trouble is told once.
  (define check (lambda ()
    (match (loaded)
      ((err why)
        (if (string=? why (vector-ref trouble 0)) ""
          (begin (vector-set! trouble 0 why) why)))
      ((ok mods)
        (begin
          (vector-set! trouble 0 "")
          (join (map reload-one (in-order (filter changed? mods))) "\n"))))))

  (define on-tick (lambda (name)
    (let (news (check))
      (if (string=? news "") (event-skip) news))))

  ; (reload-on-save session): watch the session of that name, from now on
  (define reload-on-save (lambda (session)
    (begin
      (vector-set! target 0 session)
      (let (news (check))
        (match (set-interval "reload-on-save" 1000)
          ((ok _) (if (string=? news "") (string-append "watching " session) news))
          ((err e) (error (error-text e)))))))))
