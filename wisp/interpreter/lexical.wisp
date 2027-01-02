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

; Resolve defaults in the outer scope, then all the body's names together.
(fn ir-let ((xs (list value)) (pairs (list value)) (i s32) (outer (list binding))
            (inner (list binding)) (out (list value))) value
  (if (i32.ge_s i (list-len pairs))
    (ir-exprs xs 2 inner (ir-prefix (list-get xs 0) (ir-let-group (list-get xs 1) out)))
    (let (pair (items-of (list-get pairs i)))
      (if (i32.lt_s (list-len pair) 2) (sequence xs)
        (let (name (list-get pair 0))
          (let (scope (ir-bind name inner (list-len outer)))
            (let (p (ir-exprs pair 1 outer (list-push (list-new value) (ir-ref name scope))))
              (ir-let xs pairs (i32.add i 1) outer scope (list-push out p)))))))))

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

(fn ir-arms ((xs (list value)) (i s32) (env (list binding)) (out (list value))) value
  (if (i32.ge_s i (list-len xs)) (sequence out)
    (let (arm (items-of (list-get xs i)))
      (if (i32.ne (list-len arm) 2) (sequence xs)
        (let (p (list-get arm 0))
          (let (scope (ir-scope (pattern-names p) 0 env (list-len env)))
            (ir-arms xs (i32.add i 1) env
              (list-push out (sequence (ir-prefix (ir-pattern p scope) (ir-expr (list-get arm 1) scope)))))))))))

(fn ir-expr ((v value) (env (list binding))) value
  (if (symbol? v) (ir-ref v env)
    (value-case v
      ((sequence xs)
        (let (head (form-head v))
          (ir-control head (ir-list v xs head env))))
      (else v))))

; Ascriptions have priority over control syntax.
(fn ir-control ((head string) (v value)) value
  (let (xs (items-of v))
    (if (if (i32.eq (list-len xs) 3) (string=? (symbol-name (list-get xs 1)) ":") 0) v
      (if (string=? head "if") (control (op-if) xs)
      (if (string=? head "begin") (control (op-begin) xs)
      (if (string=? head "lambda") (control (op-lambda) xs)
      (if (string=? head "let") (control (op-let) xs)
      (if (string=? head "match") (control (op-match) xs) v))))))))

(fn ir-list ((v value) (xs (list value)) (head string) (env (list binding))) value
  (if (string=? head "quasiquote") (ir-template v env 0)
   (if (string=? head "quote") v
    (if (i32.lt_s (list-len xs) 2) (ir-exprs xs 0 env (list-new value))
      (let (arg (list-get xs 1))
        (if (if (string=? head "lambda") (sequence? arg) 0)
          (let (scope (ir-scope (items-of arg) 0 env (list-len env)))
            (ir-exprs xs 2 scope (ir-prefix (list-get xs 0) (ir-exprs (items-of arg) 0 scope (list-new value)))))
          (if (if (string=? head "let") (sequence? arg) 0)
            (ir-let xs (if (let-list? (items-of arg)) (items-of arg) (list-push (list-new value) arg))
              0 env env (list-new value))
            (if (string=? head "match")
              (ir-arms xs 2 env (ir-prefix (list-get xs 0) (ir-expr arg env)))
              (if (i32.or (string=? head "if") (string=? head "begin"))
                (ir-exprs xs 1 env (list-push (list-new value) (list-get xs 0)))
                (ir-exprs xs 0 env (list-new value)))))))))))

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
