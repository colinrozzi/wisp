; Clashes with one.wisp on size (tests/wisp_compiler.rs, import sets).
(module two
  (provide size extra)
  (define extra 100)
  (define size (lambda () 2)))
