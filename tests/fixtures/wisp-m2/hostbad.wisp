; Compiled Wisp M3 (lux, tova): every host verb store.wisp uses, each called with a bad
; argument, compiled and interpreted, must be refused the same way, showing the wrappers
; are the only path. Each answers "ok" or "err" for a result; a wrapper's failure (a
; wrong argument) passes through as the evaluation's error, with its message.
(module hostbad
  (provide (contract-out
    (read-outside (-> string)) (write-outside (-> string)) (durable-outside (-> string))
    (append-outside (-> string)) (mkdir-outside (-> string)) (list-outside (-> string))
    (exists-outside (-> string)) (delete-outside (-> string))
    (write-not-string (-> string)) (read-no-path (-> string)) (append-one-arg (-> string))
    (key-new-escape (-> string)) (key-new-empty (-> string)) (key-public-missing (-> string))
    (sign-missing (-> string)) (sign-not-string (-> string))
    (sha256-number (-> string)) (verify-bad-hex (-> string))))
  (define outcome (lambda (r) (match r ((ok v) "ok") ((err e) "err"))))
  (define read-outside (lambda () (outcome (fs-read-text "../outside.txt"))))
  (define write-outside (lambda () (outcome (fs-write "../outside.txt" "x"))))
  (define durable-outside (lambda () (outcome (fs-write-durable "../outside.txt" "x"))))
  (define append-outside (lambda () (outcome (fs-append "../outside.txt" "x"))))
  (define mkdir-outside (lambda () (outcome (fs-mkdir "../outside"))))
  (define list-outside (lambda () (outcome (fs-list ".."))))
  (define exists-outside (lambda () (outcome (fs-exists "../outside.txt"))))
  (define delete-outside (lambda () (outcome (fs-delete "../outside.txt"))))
  (define write-not-string (lambda () (outcome (fs-write 1 "x"))))
  (define read-no-path (lambda () (outcome (fs-read-text))))
  (define append-one-arg (lambda () (outcome (fs-append "a.txt"))))
  (define key-new-escape (lambda () (outcome (key-new "../escape"))))
  (define key-new-empty (lambda () (outcome (key-new ""))))
  (define key-public-missing (lambda () (outcome (key-public "no-such-key"))))
  (define sign-missing (lambda () (outcome (sign "no-such-key" "data"))))
  (define sign-not-string (lambda () (outcome (sign 5 "data"))))
  (define sha256-number (lambda () (sha256 5)))
  (define verify-bad-hex (lambda () (if (verify "zz" "zz" "text") "true" "false"))))
