; Compiled Wisp M3: host calls from a compiled module, through the interpreter's own wrappers.
; It writes a file, reads it back and hashes it, so its package imports the filesystem
; interface and granite-crypto (composed, never a host call), and nothing else.
(module hostcalls
  (provide (contract-out
    (round-trip (-> string string (result string string)))
    (present? (-> string bool))
    (poll-forever (-> string s32))))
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
  (define poll-forever (lambda (path) (begin (fs-exists path) (poll-forever path)))))
