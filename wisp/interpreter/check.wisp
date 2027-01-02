; `theater-repl check`: what is wrong with a Wisp source file before it runs.
; `check` reads the text with the session's own reader (reader.wisp), so it refuses
; exactly what a session would, and then lists the recursive calls that nest: they work
; on a short list and fail past 4096 levels (eval-expected's guard, evaluator.wisp).
;
; The answer is one line per finding, "error: line L, column C: ..." or
; "warning: line L, column C: ...", and "" for a file with none.
;
; Which positions are tail follows the evaluator: eval-if, eval-and-or, eval-cond,
; eval-let, eval-body-expected and match-arms pass `depth` on unchanged for a tail form
; and depth+1 for any other; apply-typed adds a level for every call of an `fn`. A change
; to those rules belongs here too. It is a heuristic about names: it can't see how long a
; list gets, a call through another name, or into another file, and it passes over a use
; of a macro the file defines, whose expansion decides what is tail. A macro the file
; requires looks like a function to it.
(include "reader.wisp")
(include "runtime.wisp")
(include "lexical.wisp")

; Resolve each body once, before comparing it with potential recursive partners.
(fn resolved-body ((items (list value)) (first s32) (params (list value)) (skip s32)) (list value)
  (items-of (ir-exprs items first (ir-scope params skip (list-new binding) 0)
    (body-prefix items 0 first (list-new value)))))
(fn body-prefix ((items (list value)) (i s32) (end s32) (out (list value))) (list value)
  (if (i32.ge_s i end) out
    (body-prefix items (i32.add i 1) end (list-push out (list-get items i)))))


; What one walk looks for: calls of `name` that nest. `typed?`: name is an `fn`, so a
; tail call nests too. `caller` is the function whose body is walked.
(record hunt (src string) (macros (list string)) (caller string) (name string) (typed? s32))
; A function the file defines: `items` from index `body` on are its body forms, at `starts`.
(record definition (name string) (typed? s32) (items (list value)) (starts (list s32)) (body s32))

; ---- positions ----
; The reader's values carry no positions, so find a form's parts by reading it again:
; the start of each of its items, in the order items-of gives them.
; A type written list<T> has no calls to place, so all its items are at its start.
(fn part-starts ((src string) (pos s32) (items (list value))) (list s32)
  (if (i32.eq (string-ref src pos) 40)
    (match-starts items (starts-from src (i32.add pos 1) (list-new s32)) pos)
    (if (atom-at? src pos) (same-starts pos (list-len items) (list-new s32))
      ; 'x reads as (quote x): the prefix stands for the symbol
      (list-push (list-push (list-new s32) pos)
        (skip-space src (i32.add pos (prefix-length src pos)))))))
; The reader gives a (fn name<T> ...) a where clause its text doesn't have. Place that at
; the name. A (where ...) it added to has only type parameters: all are at its start.
(fn match-starts ((items (list value)) (starts (list s32)) (pos s32)) (list s32)
  (let (size (list-len starts))
    (if (i32.eq size (list-len items)) starts
      (if (if (i32.eq (i32.add size 1) (list-len items)) (string=? (symbol-name (list-get items 0)) "fn") 0)
        (insert-start starts 0 (where-place items) (list-new s32))
        (same-starts pos (list-len items) (list-new s32))))))
(fn insert-start ((starts (list s32)) (index s32) (at s32) (out (list s32))) (list s32)
  (if (i32.ge_s index (list-len starts)) out
    (insert-start starts (i32.add index 1) at
      (list-push (if (i32.eq index at) (list-push out (list-get starts 1)) out) (list-get starts index)))))
(fn same-starts ((pos s32) (count s32) (out (list s32))) (list s32)
  (if (i32.ge_s (list-len out) count) out (same-starts pos count (list-push out pos))))
(fn starts-from ((src string) (pos s32) (out (list s32))) (list s32)
  (let (start (skip-space src pos))
    (if (i32.ge_s start (string-len src)) out
      (if (i32.eq (string-ref src start) 41) out
        (starts-from src (read-result.next (read-one src start 0)) (list-push out start))))))
; ' and ` and , are one byte; ,@ and #' and #` and #, two; #,@ three.
(fn prefix-length ((src string) (pos s32)) s32
  (let (hash (i32.eq (string-ref src pos) 35))
    (let (at (i32.add pos hash))
      (i32.add (i32.add hash 1)
        (if (i32.eq (string-ref src at) 44) (i32.eq (string-ref src (i32.add at 1)) 64) 0)))))

; ---- names ----
(fn named-in? ((names (list string)) (index s32) (name string)) s32
  (if (i32.ge_s index (list-len names)) 0
    (if (string=? name (list-get names index)) 1 (named-in? names (i32.add index 1) name))))
(fn typed-names ((params (list value)) (i s32) (out (list value))) (list value)
  (if (i32.ge_s i (list-len params)) out
    (let (param (list-get params i))
      (typed-names params (i32.add i 1)
        (list-push out (if (list-len (items-of param)) (list-get (items-of param) 0) param))))))
(fn head-of ((v value)) string
  (let (items (items-of v)) (if (list-len items) (symbol-name (list-get items 0)) "")))
; Does `name` appear anywhere in v? Cheap, so it decides which pairs are worth a walk.
(fn mentions? ((v value) (name string)) s32
  (value-case v
    ((cond-operand clause arg) (mentions? clause name))
    ((code node origin) (any-mentions? (source-parts node origin) 0 name))
    ((sequence xs) (any-mentions? xs 0 name))
    (else (string=? (symbol-name v) name))))
(fn any-mentions? ((items (list value)) (index s32) (name string)) s32
  (if (i32.ge_s index (list-len items)) 0
    (if (mentions? (list-get items index) name) 1 (any-mentions? items (i32.add index 1) name))))

; ---- the walk ----
; Add to `out` a warning for each call in v, at pos, that nests. `tail`: v is in tail position.
(fn walk ((h hunt) (v value) (pos s32) (tail s32) (out (list string))) (list string)
  (value-case v
    ((code node origin) (walk-code h node origin pos tail out))
    ((sequence items)
      (if (if (i32.eq (list-len items) 0) 1
            (named-in? (hunt.macros h) 0 (binding-key (list-get items 0)))) out
        (walk-form h (binding-key (list-get items 0)) items (part-starts (hunt.src h) pos items) pos tail out)))
    (else out)))

; Only the source walker needs the original keyword and argument positions.
(fn walk-code ((h hunt) (node executable) (origin source-origin) (pos s32) (tail s32) (out (list string))) (list string)
  (let (xs (source-parts node origin))
    (if (if (list-len xs) (named-in? (hunt.macros h) 0 (binding-key (list-get xs 0))) 1) out
      (let (starts (part-starts (hunt.src h) pos xs))
        (match node
          ((branch test yes no)
            (walk h no (list-get starts 3) tail
              (walk h yes (list-get starts 2) tail (walk h test (list-get starts 1) 0 out))))
          ((block body) (walk-body h xs starts 1 tail out))
          ((selection subject arms) (walk-arms h arms starts 0 tail (walk h subject (list-get starts 1) 0 out)))
          ((parallel-let group body) (walk-body h xs starts 2 tail
            (walk-initializers h group origin (list-get starts 1) out)))
          ((abstraction params body) (walk-body h xs starts 2 1 out))
          ((invalid-code reason)
            ; Retain traversal of a malformed let's body without treating
            ; its binding names as calls. Macro invocations were skipped above.
            (if (string=? (symbol-name (list-get xs 0)) "let")
              (walk-body h xs starts 2 tail out) out)))))))

(fn walk-form ((h hunt) (head string) (items (list value)) (starts (list s32)) (pos s32) (tail s32) (out (list string))) (list string)
  (if (if (i32.eq (list-len items) 3) (string=? (symbol-name (list-get items 1)) ":") 0)
    (walk h (list-get items 0) (list-get starts 0) 0 out)
  (if (string=? head "quote") out
  (if (string=? head "quasiquote") (walk-quoted-items h items starts 1 1 out)
  (if (i32.or (string=? head "and") (string=? head "or"))
    (walk-body h items starts 1 tail out)
  (if (string=? head "cond") (walk-clauses h items starts 1 tail out)
    (walk-each h items starts 0 0
      (if (if (string=? head (hunt.name h)) (i32.or (i32.eq tail 0) (hunt.typed? h)) 0)
        (list-push out (nesting-call h pos tail)) out))))))))

; Item `index`, if there is one, outside tail position.
(fn walk-at ((h hunt) (items (list value)) (starts (list s32)) (index s32) (out (list string))) (list string)
  (if (i32.ge_s index (list-len items)) out
    (walk h (list-get items index) (list-get starts index) 0 out)))
; Items from index on, all in the same position.
(fn walk-each ((h hunt) (items (list value)) (starts (list s32)) (index s32) (tail s32) (out (list string))) (list string)
  (if (i32.ge_s index (list-len items)) out
    (walk-each h items starts (i32.add index 1) tail
      (walk h (list-get items index) (list-get starts index) tail out))))
; Items from index on as a body: only the last keeps the position of the whole.
(fn walk-body ((h hunt) (items (list value)) (starts (list s32)) (index s32) (tail s32) (out (list string))) (list string)
  (if (i32.ge_s index (list-len items)) out
    (walk-body h items starts (i32.add index 1) tail
      (walk h (list-get items index) (list-get starts index)
        (if (i32.eq index (i32.sub (list-len items) 1)) tail 0) out))))
(fn walk-clauses ((h hunt) (items (list value)) (starts (list s32)) (index s32) (tail s32) (out (list string))) (list string)
  (if (i32.ge_s index (list-len items)) out
    (walk-clauses h items starts (i32.add index 1) tail
      (let (clause (items-of (clause-view (list-get items index))))
        (if (i32.eq (list-len clause) 0) out
          (let (parts (part-starts (hunt.src h) (list-get starts index) clause))
            (walk-body h clause parts 1 tail (walk-at h clause parts 0 out))))))))
; Source syntax determines offsets only. The expressions to visit come
; directly from the lowered arms and bindings.
(fn child-starts ((src string) (pos s32) (count s32)) (list s32)
  (let (starts (if (i32.eq (string-ref src pos) 40)
                 (starts-from src (i32.add pos 1) (list-new s32)) (list-new s32)))
    (if (i32.eq (list-len starts) count) starts (same-starts pos count (list-new s32)))))

(fn walk-arms ((h hunt) (arms (list match-arm)) (starts (list s32)) (index s32) (tail s32) (out (list string))) (list string)
  (if (i32.ge_s index (list-len arms)) out
    (let (pos (list-get starts (i32.add index 2)))
      (let (body-pos (list-get (child-starts (hunt.src h) pos 2) 1))
        (walk-arms h arms starts (i32.add index 1) tail
          (walk h (match-arm.body (list-get arms index)) body-pos tail out))))))

(fn walk-initializers ((h hunt) (entries (list let-entry)) (origin source-origin) (pos s32) (out (list string))) (list string)
  (let (starts (match origin
          ((single-pair) (list-push (list-new s32) pos))
          ((canonical) (child-starts (hunt.src h) pos (list-len entries)))
          ((malformed v) (same-starts pos (list-len entries) (list-new s32)))))
    (walk-bindings h entries starts 0 out)))

(fn walk-bindings ((h hunt) (entries (list let-entry)) (starts (list s32)) (index s32) (out (list string))) (list string)
  (if (i32.ge_s index (list-len entries)) out
    (let (entry (list-get entries index))
      (let (size (match (let-entry.type entry) ((inferred) 2) ((declared ty) 4)))
        (let (parts (child-starts (hunt.src h) (list-get starts index) size))
          (walk-bindings h entries starts (i32.add index 1)
            (walk h (let-entry.initializer entry) (list-get parts (i32.sub size 1)) 0 out)))))))

; Inside a quasiquote only the unquotes that belong to it (level 1) are evaluated.
(fn walk-quoted ((h hunt) (v value) (pos s32) (level s32) (out (list string))) (list string)
  (let (items (items-of v))
    (if (i32.eq (list-len items) 0) out
      (let (head (symbol-name (list-get items 0)))
        (let (starts (part-starts (hunt.src h) pos items))
          (if (string=? head "quasiquote") (walk-quoted-items h items starts 1 (i32.add level 1) out)
            (if (i32.or (string=? head "unquote") (string=? head "unquote-splice"))
              (if (i32.eq level 1) (walk-each h items starts 1 0 out)
                (walk-quoted-items h items starts 1 (i32.sub level 1) out))
              (walk-quoted-items h items starts 0 level out))))))))
(fn walk-quoted-items ((h hunt) (items (list value)) (starts (list s32)) (index s32) (level s32) (out (list string))) (list string)
  (if (i32.ge_s index (list-len items)) out
    (walk-quoted-items h items starts (i32.add index 1) level
      (walk-quoted h (list-get items index) (list-get starts index) level out))))

(fn nesting-call ((h hunt) (pos s32) (tail s32)) string
  (let (self (string=? (hunt.caller h) (hunt.name h)))
    (string-append "warning: " (string-append (source-location (hunt.src h) pos) (string-append ": "
      (string-append (hunt.caller h) (string-append (if self " calls itself" (string-append " calls " (hunt.name h)))
        (string-append
          (if tail
            (string-append ", and " (string-append (hunt.name h) " is an fn, whose result is checked after it returns, so even a tail call nests"))
            " outside tail position")
          (string-append
            (if self "" (string-append ", and " (string-append (hunt.name h) (string-append " calls " (hunt.caller h)))))
            "; this fails past 4096 nested levels")))))))))

; ---- the file's functions ----
(fn definitions-in ((src string) (v value) (pos s32) (out (list definition))) (list definition)
  (let (items (items-of v))
    (let (head (head-of v))
      (if (if (string=? head "module") 1 (if (string=? head "begin") 1 (string=? head "export")))
        (definitions-from src items (part-starts src pos items) 1 out)
        (if (i32.lt_s (list-len items) 3) out
          (if (string=? head "define") (add-define src items (part-starts src pos items) out)
            (if (string=? head "fn")
              (let (name (symbol-name (list-get items 1)))
                (list-push out (definition name 1
                  (resolved-body items 3 (typed-names (items-of (list-get items 2)) 0 (list-new value)) 0)
                  (part-starts src pos items) 3)))
              out)))))))
(fn definitions-from ((src string) (items (list value)) (starts (list s32)) (index s32) (out (list definition))) (list definition)
  (if (i32.ge_s index (list-len items)) out
    (definitions-from src items starts (i32.add index 1)
      (definitions-in src (list-get items index) (list-get starts index) out))))
; (define name (lambda (param ...) body ...)) or (define (name param ...) body ...)
(fn add-define ((src string) (items (list value)) (starts (list s32)) (out (list definition))) (list definition)
  (let (header (list-get items 1))
    (if (sequence? header)
      (list-push out (definition (head-of header) 0 (resolved-body items 2 (items-of header) 1) starts 2))
      (let (lambda-items (items-of (list-get items 2)))
        (if (i32.or (i32.eq (string=? (head-of (list-get items 2)) "lambda") 0) (i32.lt_s (list-len lambda-items) 3)) out
          (let (name (symbol-name header))
            (list-push out (definition name 0
              (resolved-body lambda-items 2 (items-of (list-get lambda-items 1)) 0) (part-starts src (list-get starts 2) lambda-items) 2))))))))

; The macros the file defines, at its top level or in its modules, whose forms are put at
; the end of the list to walk.
(fn macros-in ((forms (list value)) (index s32) (out (list string))) (list string)
  (if (i32.ge_s index (list-len forms)) out
    (let (form (list-get forms index))
      (macros-in (if (string=? (head-of form) "module") (copy-list (items-of form) 1 forms) forms) (i32.add index 1)
        (if (if (i32.or (string=? (head-of form) "defmacro") (string=? (head-of form) "define-syntax")) (i32.gt_s (list-len (items-of form)) 1) 0)
          (list-push out (symbol-name (list-get (items-of form) 1))) out)))))

; ---- the checks ----
; The calls of `name` in d's body: those that nest, or with `every`, all of them.
(fn calls-of ((src string) (macros (list string)) (d definition) (name string) (every s32) (out (list string))) (list string)
  (if (i32.eq (string-len name) 0) out
    (walk-body (hunt src macros (definition.name d) name every)
      (definition.items d) (definition.starts d) (definition.body d) 1 out)))

; d's nesting calls of itself, then of each function in the file that calls it back.
(fn check-definitions ((src string) (macros (list string)) (all (list definition)) (index s32) (out (list string))) (list string)
  (if (i32.ge_s index (list-len all)) out
    (let (d (list-get all index))
      (check-definitions src macros all (i32.add index 1)
        (check-partners src macros all d 0
          (calls-of src macros d (definition.name d) (definition.typed? d) out))))))
(fn check-partners ((src string) (macros (list string)) (all (list definition)) (d definition) (index s32) (out (list string))) (list string)
  (if (i32.ge_s index (list-len all)) out
    (let (other (list-get all index))
      (check-partners src macros all d (i32.add index 1)
        (if (calls-back? src macros d other)
          (calls-of src macros d (definition.name other) (definition.typed? other) out) out)))))
(fn calls-back? ((src string) (macros (list string)) (d definition) (other definition)) s32
  (if (string=? (definition.name d) (definition.name other)) 0
    (if (i32.eq (any-mentions? (definition.items d) (definition.body d) (definition.name other)) 0) 0
      (if (i32.eq (any-mentions? (definition.items other) (definition.body other) (definition.name d)) 0) 0
        (i32.gt_s (list-len (calls-of src macros other (definition.name d) 1 (list-new string))) 0)))))

(fn join-lines ((lines (list string)) (index s32) (out string)) string
  (if (i32.ge_s index (list-len lines)) out
    (join-lines lines (i32.add index 1)
      (string-append out (string-append (if index "\n" "") (list-get lines index))))))

(export (fn check ((source string)) string
  (let (forms (read-forms source 0 (list-new value)))
    (value-case forms
      ((failure message) (string-append "error: " message))
      ((sequence items)
        (join-lines
          (check-definitions source (macros-in items 0 (list-new string))
            (definitions-from source items (starts-from source 0 (list-new s32)) 0 (list-new definition))
            0 (list-new string))
          0 ""))
      (else "")))))
