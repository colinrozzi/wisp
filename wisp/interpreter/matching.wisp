; (match e (pattern body) ...): the first arm whose pattern matches (patterns.wisp), its
; names bound in a fresh lexical environment.

; Why PATTERN isn't one, whatever it is matched with, or nil.
(fn pattern-shape ((pattern value)) value
  (let (parts (items-of pattern))
    (if (if (list-len parts) (i32.eq (symbol? (list-get parts 0)) 0) 1) (pattern-failure "match expects a case pattern" pattern)
      (parts-shape pattern parts 1))))
(fn parts-shape ((pattern value) (parts (list value)) (index s32)) value
  (if (i32.ge_s index (list-len parts)) (nil)
    (let (part (list-get parts index))
      (let (checked (if (sequence? part) (pattern-shape part)
          (if (symbol? part) (nil)
            (pattern-failure (string-append "match expects a name or a pattern, not " (show (quote-value part))) pattern))))
        (if (failed? checked) checked (parts-shape pattern parts (i32.add index 1)))))))
(fn repeated-name? ((names (list value)) (index s32)) s32
  (if (i32.ge_s index (list-len names)) 0
    (if (has-name? names (i32.sub index 1) (binding-key (list-get names index))) 1
      (repeated-name? names (i32.add index 1)))))

(fn validate-arms ((arms (list value)) (index s32) (v value) (cases (list value))) value
  (if (i32.ge_s index (list-len arms)) (nil)
    (let (parts (items-of (list-get arms index)))
      (if (i32.ne (list-len parts) 2) (failure "match expects ((case bindings...) body) arms")
        (let (pattern (list-get parts 0))
          (let (shape (pattern-shape pattern))
            (if (failed? shape) shape
              (if (repeated-name? (pattern-names pattern) 0) (pattern-failure "duplicate binding in match" pattern)
                (let (problem (pattern-problem pattern v cases))
                  (if (failed? problem) problem
                    (validate-arms arms (i32.add index 1) v cases)))))))))))

(fn match-arms ((arms (list value)) (index s32) (v value) (env (list binding)) (depth s32) (expected string)) value
  (if (i32.ge_s index (list-len arms)) (placed (failure "no matching variant case") env)
    (let (parts (items-of (list-get arms index)))
      (let (pattern (list-get parts 0))
        (if (pattern-matches? pattern v)
          (eval-expected (list-get parts 1)
            (bind-args (pattern-names pattern) (pattern-values pattern v) 0 env) depth 0 expected)
          (match-arms arms (i32.add index 1) v env depth expected))))))

(fn eval-match ((items (list value)) (env (list binding)) (depth s32) (expected string)) value
  (if (i32.lt_s (list-len items) 3) (placed (failure "match expects a value and arms") env)
    (let (v (eval (list-get items 1) env (i32.add depth 1) 0))
      (if (failed? v) v
        (let (cases (match-cases v))
          (if (failed? cases) (placed cases env)
            (let (arms (declaration-tail items))
              (let (checked (placed (validate-arms arms 0 v (items-of cases)) env))
                (if (failed? checked) checked (match-arms arms 0 v env depth expected))))))))))
