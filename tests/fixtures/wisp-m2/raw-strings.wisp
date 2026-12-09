; A compiled module whose contract carries strings, called with bytes that aren't UTF-8 (0334:
; field's compiled store died on a binary put-blob). The interpreter keeps such a string as its
; bytes; compiled must never trap on it (tests/wisp_compiler.rs, compiled_non_utf8_strings_never_trap).
(module raw-strings
  (provide (contract-out
    (blen (-> string s32))
    (echo (-> string string))))
  (define blen (lambda (s) (string-len s)))
  (define echo (lambda (s) s)))
