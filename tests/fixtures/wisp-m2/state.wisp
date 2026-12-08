; Module state, as field's paths.wisp keeps its store directory: a define holding a vector,
; changed by one function and read by another. The interpreter evaluates the define once, at
; load; compiled, it must be one value too, not a fresh vector each use.
(module state
  (provide (contract-out (set-dir (-> string string)) (dir (-> string))))
  (define DIR (vector "field"))
  (define set-dir (lambda (d) (begin (vector-set! DIR 0 d) d)))
  (define dir (lambda () (vector-ref DIR 0))))
