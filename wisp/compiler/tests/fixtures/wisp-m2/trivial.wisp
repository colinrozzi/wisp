; The smallest contracted module: one s32 in, one out, no builtin. What a package costs before
; any of its code does (the runtime it carries), for the direct-builtins size work.
(module trivial
  (provide (contract-out (same (-> s32 s32))))
  (define same (lambda (n) n)))
