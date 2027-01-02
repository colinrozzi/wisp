; The index of the newest binding of NAME at or below INDEX, or -1.
(fn binding-index ((env (list binding)) (index s32) (name string)) s32
  (if (i32.lt_s index 0) -1
    (if (string=? name (binding.name (list-get env index))) index
      (binding-index env (i32.sub index 1) name))))

(fn prefixed ((name string) (v value)) value
  (if (failed? v) v
    (sequence (list-push (list-push (list-new value) (symbol name)) v))))
(fn quotation-prefix? ((name string)) s32
  (i32.or (string=? name "quasiquote")
    (i32.or (string=? name "unquote") (string=? name "unquote-splice"))))

; Are a let's parentheses a list of bindings, rather than one binding?
(fn let-list? ((pair (list value))) s32
  (if (i32.eq (list-len pair) 0) 1 (sequence? (list-get pair 0))))

; Executable Wisp IR. The tree shares the reader's literal, sequence and
; identifier nodes. After expansion, lexical occurrences carry a scope slot,
; independent of spelling and of the macro expander's fresh-name counter.
; Each definition starts at slot zero. Two siblings can reuse slots: no
; reference crosses that boundary. A name outside this scope stays late-bound
; (recursive and forward module references must survive live edits).
;
; A space cannot start a source name. Keep the display name for diagnostics.
(fn ir-bind ((v value) (env (list binding)) (base s32)) (list binding)
  (let (name (binding-key v))
    (if (i32.or (i32.eq (string-len name) 0)
          (i32.ge_s (binding-index env (i32.sub (list-len env) 1) name) base))
      env
      (let (key (string-append " local:" (show (integer (list-len env)))))
        (list-push env (binding name (identifier (symbol-name v) key " lexical")))))))

(fn ir-scope ((names (list value)) (i s32) (env (list binding)) (base s32)) (list binding)
  (if (i32.ge_s i (list-len names)) env
    (ir-scope names (i32.add i 1) (ir-bind (list-get names i) env base) base)))

(fn ir-ref ((v value) (env (list binding))) value
  (let (slot (binding-index env (i32.sub (list-len env) 1) (binding-key v)))
    (if (i32.lt_s slot 0) v (binding.item (list-get env slot)))))

(fn ir-exprs ((xs (list value)) (i s32) (env (list binding)) (out (list value))) value
  (if (i32.ge_s i (list-len xs)) (sequence out)
    (ir-exprs xs (i32.add i 1) env (list-push out (ir-expr (list-get xs i) env)))))

(fn ir-prefix ((head value) (arg value)) (list value)
  (list-push (list-push (list-new value) head) arg))

(fn has-name? ((params (list value)) (end s32) (name string)) s32
  (if (i32.lt_s end 0) 0
    (if (string=? name (binding-key (list-get params end))) 1
      (has-name? params (i32.sub end 1) name))))
(fn check-params ((params (list value)) (index s32)) value
  (if (i32.ge_s index (list-len params)) (nil)
    (if (symbol? (list-get params index))
      (if (has-name? params (i32.sub index 1) (binding-key (list-get params index))) (failure "duplicate parameter")
        (check-params params (i32.add index 1)))
      (failure "lambda parameters must be symbols"))))

(fn ir-body ((xs (list value)) (start s32) (env (list binding))) (list value)
  (items-of (ir-exprs xs start env (list-new value))))

; Only the initializer is executable. In particular, a type annotation
; cannot refer to another binding in this group.
(fn ir-let ((xs (list value)) (pairs (list value)) (i s32) (outer (list binding))
            (inner (list binding)) (out (list let-entry))) executable
  (if (i32.ge_s i (list-len pairs))
    (parallel-let out (ir-body xs 2 inner))
    (let (pair (items-of (list-get pairs i)))
      (let (typed (if (i32.eq (list-len pair) 4) (string=? (symbol-name (list-get pair 1)) ":") 0))
        (if (i32.eq (i32.or typed (i32.eq (list-len pair) 2)) 0)
          (invalid-code "invalid let binding or unsupported type" (sequence xs))
          (let (name (list-get pair 0))
            (if (i32.eq (symbol? name) 0) (invalid-code "let expects a symbol" (sequence xs))
              (let (scope (ir-bind name inner (list-len outer)))
                (if (i32.eq (list-len scope) (list-len inner)) (invalid-code "duplicate let binding" (sequence xs))
                  (let (ty (if typed (declared (list-get pair 2)) (inferred)))
                    (let (p (let-entry (ir-ref name scope) ty (ir-expr (list-get pair (if typed 3 1)) outer)))
                      (ir-let xs pairs (i32.add i 1) outer scope (list-push out p)))))))))))))

; Constructors and wildcards are data. Only field binders introduce slots.
(fn ir-pattern ((v value) (env (list binding))) value
  (if (sequence? v)
    (ir-pattern-items (items-of v) 0 env (list-new value))
    (if (wildcard? v) v (ir-ref v env))))
(fn ir-pattern-items ((xs (list value)) (i s32) (env (list binding)) (out (list value))) value
  (if (i32.ge_s i (list-len xs)) (sequence out)
    (let (v (list-get xs i))
      (ir-pattern-items xs (i32.add i 1) env
        (list-push out (if (i32.eq i 0) v (ir-pattern v env)))))))

(fn ir-arms ((xs (list value)) (i s32) (env (list binding)) (subject value) (out (list match-arm))) executable
  (if (i32.ge_s i (list-len xs)) (selection subject out)
    (let (arm (items-of (list-get xs i)))
      (if (i32.ne (list-len arm) 2) (invalid-code "match expects ((case bindings...) body) arms" (sequence xs))
        (let (p (list-get arm 0))
          (let (scope (ir-scope (pattern-names p) 0 env (list-len env)))
            (ir-arms xs (i32.add i 1) env subject
              (list-push out (match-arm (ir-pattern p scope) (ir-expr (list-get arm 1) scope))))))))))

(fn ir-expr ((v value) (env (list binding))) value
  (if (symbol? v) (ir-ref v env)
    (value-case v
      ((sequence xs) (ir-list v xs (form-head v) env))
      (else v))))

(fn ir-params ((params (list value)) (index s32) (scope (list binding)) (out (list parameter))) (list parameter)
  (if (i32.ge_s index (list-len params)) out
    (ir-params params (i32.add index 1) scope
      (list-push out (parameter (ir-ref (list-get params index) scope))))))

(fn ir-lambda ((xs (list value)) (env (list binding))) executable
  (if (i32.lt_s (list-len xs) 3) (invalid-code "lambda expects parameters and a body" (sequence xs))
    (value-case (list-get xs 1)
      ((sequence params)
        (value-case (check-params params 0)
          ((failure reason) (invalid-code reason (sequence xs)))
          (else (let (scope (ir-scope params 0 env (list-len env)))
            (abstraction (ir-params params 0 scope (list-new parameter)) (ir-body xs 2 scope))))))
      (else (invalid-code "lambda expects a parameter list" (sequence xs))))))

(fn ir-bindings ((xs (list value)) (env (list binding))) executable
  (if (i32.lt_s (list-len xs) 3) (invalid-code "let expects a binding and a body" (sequence xs))
    (value-case (list-get xs 1)
      ((sequence group)
        (ir-let xs (if (let-list? group) group (list-push (list-new value) (list-get xs 1)))
          0 env env (list-new let-entry)))
      (else (invalid-code "let expects (name value) or ((name value) ...); there is no named let, so define a function that calls itself" (sequence xs))))))

; Lower clause members as expressions. Keep the already-expanded input
; and lexical slots for the alternative call. Recursively lowering both
; readings here would double the work at each nested cond.
(fn ir-cond ((xs (list value)) (i s32) (env (list binding)) (out (list value))) value
  (if (i32.ge_s i (list-len xs))
    (code (cond-choice out (deferred-call xs env (list-new binding))) (canonical))
    (let (clause (list-get xs i))
      (ir-cond xs (i32.add i 1) env
        (list-push out (if (sequence? clause)
          (ir-exprs (items-of clause) 0 env (list-new value)) clause))))))

(fn call-reading ((call deferred-call)) (list value)
  (ir-body (deferred-call.syntax call) 0 (deferred-call.scope call)))

(fn with-origin ((source value) (node executable)) value
  (code node
    (match node
      ((cond-choice clauses call) (canonical))
      ((invalid-code reason original) (canonical))
      ((parallel-let entries body)
        (if (let-list? (items-of (list-get (items-of source) 1))) (canonical) (single-pair)))
      ((selection subject arms) (canonical))
      ((abstraction params body) (canonical))
      ((branch test yes no) (canonical))
      ((block body) (canonical)))))

; An invalid node reports its diagnostic only if evaluation reaches it.
(fn ir-list ((v value) (xs (list value)) (head string) (env (list binding))) value
  (let (n (list-len xs))
    (if (string=? head "quasiquote") (ir-template v env 0)
    (if (string=? head "quote") v
    (if (if (i32.eq n 3) (string=? (symbol-name (list-get xs 1)) ":") 0)
      (ir-exprs xs 0 env (list-new value))
    (if (if (string=? head "cond")
          (i32.lt_s (binding-index env (i32.sub (list-len env) 1) (binding-key (list-get xs 0))) 0) 0)
      (ir-cond xs 1 env (list-push (list-new value) (list-get xs 0)))
    (if (string=? head "if")
      (with-origin v (if (i32.eq n 4)
        (branch (ir-expr (list-get xs 1) env) (ir-expr (list-get xs 2) env) (ir-expr (list-get xs 3) env))
        (invalid-code "if expects condition, then, else" (sequence xs))))
    (if (string=? head "begin") (code (block (ir-body xs 1 env)) (canonical))
    (if (string=? head "lambda") (with-origin v (ir-lambda xs env))
    (if (string=? head "let") (with-origin v (ir-bindings xs env))
    (if (string=? head "match")
      (with-origin v (if (i32.lt_s n 3) (invalid-code "match expects a value and arms" (sequence xs))
        (ir-arms xs 2 env (ir-expr (list-get xs 1) env) (list-new match-arm))))
      (ir-exprs xs 0 env (list-new value)))))))))))))

; Preserve templates verbatim except for executable expressions at active commas.
(fn ir-template ((v value) (env (list binding)) (level s32)) value
  (let (head (form-head v))
    (let (xs (items-of v))
      (if (i32.and (quotation-prefix? head) (i32.eq (list-len xs) 2))
        (let (inner (list-get xs 1))
          (prefixed head
            (if (string=? head "quasiquote") (ir-template inner env (i32.add level 1))
              (if (i32.eq level 1) (ir-expr inner env) (ir-template inner env (i32.sub level 1))))))
        (if (sequence? v) (ir-template-items xs 0 env level (list-new value)) v)))))

(fn ir-template-items ((xs (list value)) (i s32) (env (list binding)) (level s32) (out (list value))) value
  (if (i32.ge_s i (list-len xs)) (sequence out)
    (ir-template-items xs (i32.add i 1) env level
      (list-push out (ir-template (list-get xs i) env level)))))
