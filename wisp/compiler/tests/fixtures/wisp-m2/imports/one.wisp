; Clashes with two.wisp on size (tests/wisp_compiler.rs, import sets).
(module one
  (provide size box box.w)
  (record box (w s32))
  (define size (lambda () 1)))
