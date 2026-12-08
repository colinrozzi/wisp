; Compiled Wisp M3: host calls from a compiled module, through the interpreter's own wrappers.
; It writes a file, reads it back and hashes it, so its package imports the filesystem
; interface and granite-crypto (composed, never a host call), and nothing else.
(module hostcalls
  (provide (contract-out
    (round-trip (-> string string (result string string)))
    (present? (-> string bool))
    (poll-forever (-> string s32))
    (names (-> string (list string)))
    (names-by-accessor (-> string (list string)))))
  (require list "std/list.wisp")
  ; a define with an effect, used by nothing: it runs when the package starts, in source order,
  ; as the interpreter runs it at load (lux, ivo)
  (define loaded (fs-write "loaded.txt" "loaded"))
  (define round-trip (lambda (path text)
    (match (fs-write path text)
      ((err e) (err "write failed"))
      ((ok u)
        (match (fs-read-text path)
          ((ok back) (ok (sha256 back)))
          ((err e) (err "read failed")))))))
  (define present? (lambda (path)
    (match (fs-exists path) ((ok b) b) ((err e) false))))
  ; a loop of host calls never ends on its own: the caller's step budget ends it (lux)
  (define poll-forever (lambda (path) (begin (fs-exists path) (poll-forever path))))
  ; the names in a directory, as store.wisp's dir-names reads them (a match on the host's
  ; dir-entry record), and through the record's accessor (ivo)
  (define strings (lambda (xs) (fold (lambda (acc x) (list-push acc x)) (list-new string) xs)))
  (define names (lambda (path)
    (match (fs-list path)
      ((ok es) (strings (map (lambda (e) (match e ((dir-entry name dir) name))) es)))
      ((err e) (list-new string)))))
  (define names-by-accessor (lambda (path)
    (match (fs-list path)
      ((ok es) (strings (map (lambda (e) (dir-entry.name e)) es)))
      ((err e) (list-new string))))))
