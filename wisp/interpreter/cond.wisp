; Flat multi-way dispatch, so adding a host verb is a single clause (no nested-if
; paren juggling). Standard recursive cond over the base compiler's syntax-rules.
(define-syntax cond
  (syntax-rules (else)
    ((_ (else result)) result)
    ((_ (test result) clause ...) (if test result (cond clause ...)))))
