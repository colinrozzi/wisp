; Reader for the interpreted REPL. Adapted from examples/wisp-compiler.wisp.
; Syntax and runtime data share the same values; malformed input is a failure.

(include "values.wisp")

(fn whitespace? ((c s32)) s32
  (i32.or (i32.or (i32.eq c 32) (i32.eq c 9))
          (i32.or (i32.eq c 10) (i32.eq c 13))))

(fn delimiter? ((c s32)) s32
  (i32.or (whitespace? c)
    (i32.or (i32.or (i32.eq c 40) (i32.eq c 41))
      (i32.or (i32.eq c 59) (i32.or (i32.eq c 34)
        (i32.or (i32.eq c 39) (i32.or (i32.eq c 96) (i32.eq c 44))))))))

(fn skip-comment ((src string) (pos s32)) s32
  (if (i32.ge_s pos (string-len src)) pos
    (if (i32.eq (string-ref src pos) 10) pos
      (skip-comment src (i32.add pos 1)))))

(fn skip-space ((src string) (pos s32)) s32
  (if (i32.ge_s pos (string-len src)) pos
    (let (c (string-ref src pos))
      (if (whitespace? c) (skip-space src (i32.add pos 1))
        (if (i32.eq c 59) (skip-space src (skip-comment src pos)) pos)))))

; Where the atom that began at `start` ends. A `<` right after a name ends it (type
; arguments follow), and so, directly inside <...>, does a `>`, except the one in `->`.
(fn atom-end ((src string) (start s32) (pos s32) (in-type s32)) s32
  (if (i32.ge_s pos (string-len src)) pos
    (let (c (string-ref src pos))
      (if (i32.or (delimiter? c) (syntax-reader-prefix? src pos)) pos
        (if (if (i32.eq c 60) (names-type? src start pos) 0) pos
          (if (if in-type (i32.eq c 62) 0)
            (if (if (i32.gt_s pos start) (i32.eq (string-ref src (i32.sub pos 1)) 45) 0) (i32.add pos 1) pos)
            (atom-end src start (i32.add pos 1) in-type)))))))

; Whether a `<` at pos, in the atom that began at `start`, opens type arguments: only
; after a name. So `<`, `<=` and `<<` are symbols, and so is anything after a number.
(fn names-type? ((src string) (start s32) (pos s32)) s32
  (if (i32.eq start pos) 0
    (let (c (string-ref src start))
      (if (i32.or (i32.eq c 60) (i32.eq c 35)) 0
        (let (first (if (i32.or (i32.eq c 43) (i32.eq c 45)) (string-ref src (i32.add start 1)) c))
          (i32.eq (i32.or (digit? first) (i32.eq first 46)) 0))))))

(fn read-atom ((s string)) value
  (if (string=? s "...") (symbol s)
    ; #t and #f are Scheme's names for them; they print as true and false.
    (if (i32.or (string=? s "true") (string=? s "#t")) (boolean 1)
      (if (i32.or (string=? s "false") (string=? s "#f")) (boolean 0)
        (if (numeric-token? s) (read-number s) (symbol s))))))

; A one-byte string holding `code` (0-255). A string is a [len:u32][bytes]
; buffer, so build that buffer in a raw block, copy it into a string with
; string-from-addr, and free the raw block.
(fn byte->string ((code s32)) string
  (let (buf (heap-alloc 5))
    (begin
      (i32.store buf 1)
      (i32.store8 (i32.add buf 4) code)
      (let (s (string-from-addr buf))
        (begin (heap-free buf) s)))))


; The byte that the one-letter escape `\e` stands for, or -1 if it is unknown.
; \x is not here: it reads two more characters (see read-hex-escape).
(fn simple-escape ((e s32)) s32
  (if (i32.eq e 110) 10                 ; \n newline
    (if (i32.eq e 116) 9                ; \t tab
      (if (i32.eq e 114) 13             ; \r carriage return
        (if (i32.eq e 101) 27           ; \e escape (ESC)
          (if (i32.eq e 48) 0           ; \0 NUL
            (if (i32.or (i32.eq e 34) (i32.eq e 92)) e -1)))))))  ; \" and \\

; `\xHH` at `pos` (the backslash): exactly two hex digits, any byte value.
(fn read-hex-escape ((src string) (pos s32) (acc string)) read-result
  (if (i32.ge_s (i32.add pos 3) (string-len src))
    (read-result (failure "\\x escape needs two hex digits") pos)
    (let (hi (hex-digit (string-ref src (i32.add pos 2))))
      (let (lo (hex-digit (string-ref src (i32.add pos 3))))
        (if (i32.or (i32.lt_s hi 0) (i32.lt_s lo 0))
          (read-result (failure "\\x escape needs two hex digits") pos)
          (read-string src (i32.add pos 4)
            (string-append acc (byte->string (i32.add (i32.mul hi 16) lo)))))))))

(fn read-string ((src string) (pos s32) (acc string)) read-result
  (if (i32.ge_s pos (string-len src))
    (read-result (failure "unterminated string") pos)
    (let (c (string-ref src pos))
      (if (i32.eq c 34) (read-result (text acc) (i32.add pos 1))
        (if (i32.eq c 92)
          (if (i32.ge_s (i32.add pos 1) (string-len src))
            (read-result (failure "unterminated string escape") pos)
            (let (e (string-ref src (i32.add pos 1)))
              (if (i32.eq e 120) (read-hex-escape src pos acc)
                (let (code (simple-escape e))
                  (if (i32.lt_s code 0)
                    (read-result (failure "unknown string escape") pos)
                    (read-string src (i32.add pos 2)
                      (string-append acc (byte->string code))))))))
          (read-string src (i32.add pos 1)
            (string-append acc (substring src pos (i32.add pos 1)))))))))

; ---- raw strings: #"..."# ----
; Everything up to the first `"#`, with no escapes. More `#`, as many at both ends, are for
; text that contains that. Granite's tokenizer (src/compiler/tokenizer.rs), which reads
; compiled Wisp, has the same rule.

(fn skip-hashes ((src string) (pos s32)) s32
  (if (i32.ge_s pos (string-len src)) pos
    (if (i32.eq (string-ref src pos) 35) (skip-hashes src (i32.add pos 1)) pos)))

; How many `#` open the raw string at pos, or 0 if none starts there.
(fn raw-hashes ((src string) (pos s32)) s32
  (let (quote (skip-hashes src pos))
    (if (if (i32.lt_s quote (string-len src)) (i32.eq (string-ref src quote) 34) 0) (i32.sub quote pos) 0)))

; The `"` that closes a raw string opened with that many `#`, looking from pos, or -1.
(fn raw-close ((src string) (pos s32) (hashes s32)) s32
  (if (i32.ge_s pos (string-len src)) -1
    (if (i32.eq (string-ref src pos) 34)
      (let (after (skip-hashes src (i32.add pos 1)))
        (if (i32.gt_s (i32.sub after pos) hashes) pos (raw-close src after hashes)))
      (raw-close src (i32.add pos 1) hashes))))

(fn read-raw-string ((src string) (pos s32) (hashes s32)) read-result
  (let (start (i32.add pos (i32.add hashes 1)))
    (let (close (raw-close src start hashes))
      (if (i32.lt_s close 0)
        (read-result (failure (string-append "unterminated raw string: no '\""
          (string-append (substring src pos (i32.add pos hashes)) "' closes the one that opens here"))) pos)
        (read-result (text (substring src start close)) (i32.add close (i32.add hashes 1)))))))

; The items of a list, up to its `)`. `typed` is where the name of a (fn name<T> ...)
; starts, or -1.
(fn read-list ((src string) (pos s32) (items (list value)) (depth s32) (typed s32)) read-result
  (let (start (skip-space src pos))
    (if (i32.ge_s start (string-len src))
      (read-result (failure "unclosed parenthesis") start)
      (if (i32.eq (string-ref src start) 41)
        (if (i32.lt_s typed 0) (read-result (sequence items) (i32.add start 1))
          (type-params-to-where items typed (i32.add start 1)))
        (let (one (read-one src start depth))
          (if (failed? (read-result.item one)) one
            (read-list src (read-result.next one)
              (list-push items (read-result.item one)) depth
              (if (if (i32.eq (list-len items) 1) (string=? (symbol-name (list-get items 0)) "fn") 0)
                (if (if (atom-at? src start) (sequence? (read-result.item one)) 0) start -1)
                typed))))))))

(fn read-prefix ((src string) (pos s32) (depth s32) (in-type s32) (name string)) read-result
  (let (one (read-item src pos (i32.add depth 1) in-type))
    (if (failed? (read-result.item one)) one
      (read-result
        (sequence (list-push (list-push (list-new value) (symbol name)) (read-result.item one)))
        (read-result.next one)))))

(fn read-one ((src string) (pos s32) (depth s32)) read-result
  (read-item src pos depth 0))
; One form. `in-type`: it is directly inside <...>, where a `>` ends an atom.
(fn read-item ((src string) (pos s32) (depth s32) (in-type s32)) read-result
  (let (start (skip-space src pos))
    (if (i32.gt_s depth 64) (read-result (failure "reader nesting limit") start)
      (if (i32.ge_s start (string-len src))
        (read-result (failure "expected expression") start)
        (if (syntax-reader-prefix? src start) (read-syntax-prefix src start depth in-type)
          (let (c (string-ref src start))
            (if (i32.eq c 40) (at-opener src start "unclosed parenthesis" (read-list src (i32.add start 1) (list-new value) (i32.add depth 1) -1))
              (if (i32.eq c 41) (read-result (failure "unexpected closing parenthesis") start)
                (if (i32.eq c 34) (at-opener src start "unterminated string" (read-string src (i32.add start 1) ""))
                  (if (i32.eq c 39) (read-prefix src (i32.add start 1) depth in-type "quote")
                    (if (i32.eq c 96) (read-prefix src (i32.add start 1) depth in-type "quasiquote")
                      (if (i32.eq c 44)
                        (if (if (i32.lt_s (i32.add start 1) (string-len src)) (i32.eq (string-ref src (i32.add start 1)) 64) 0)
                          (read-prefix src (i32.add start 2) depth in-type "unquote-splice")
                          (read-prefix src (i32.add start 1) depth in-type "unquote"))
                        (let (hashes (raw-hashes src start))
                          (if hashes (read-raw-string src start hashes)
                            (read-name src start (atom-end src start start in-type) depth in-type)))))))))))))))

; ---- types: <> ----
; list<T> reads as (list T), fn<T -> U> as (-> T U), and (fn name<T> ...) puts T in the
; function's (where ...). Granite's reader (src/compiler/type_syntax.rs) has the same rules.

; Whether an atom starts at pos, rather than a list, a string or a quote.
(fn atom-at? ((src string) (pos s32)) s32
  (i32.eq (i32.or (delimiter? (string-ref src pos)) (syntax-reader-prefix? src pos)) 0))

; The atom from start to end, with its type arguments if a `<` ended it.
(fn read-name ((src string) (start s32) (end s32) (depth s32) (in-type s32)) read-result
  (if (i32.eq start end) (read-result (failure "expected a type before '>'") start)
    (let (atom (substring src start end))
      (let (after (if (i32.lt_s end (string-len src)) (string-ref src end) 32))
        ; Only an arrow keeps its `>` inside <...>.
        (if (if in-type (i32.eq (string-ref src (i32.sub end 1)) 62) 0)
          (if (i32.and (string=? atom "->") (delimiter? after)) (read-result (symbol atom) end)
            (read-result (failure "'->' needs a space on each side, as in fn<s32 -> s32>") (i32.sub end 2)))
          (if (i32.eq after 60)
            (let (args (read-type-args src start (i32.add end 1) atom (list-new value) (i32.add depth 1)))
              (if (failed? (read-result.item args)) args
                (after-type src (read-result.next args) in-type
                  (type-form atom (items-of (read-result.item args)) start (read-result.next args)))))
            (read-result (read-atom atom) end)))))))

(fn read-type-args ((src string) (open s32) (pos s32) (name string) (args (list value)) (depth s32)) read-result
  (let (start (skip-space src pos))
    (let (c (if (i32.lt_s start (string-len src)) (string-ref src start) 41))
      (if (i32.eq c 41)
        (read-result (failure (string-append "missing '>': the type arguments of '"
          (string-append name "<' are never closed"))) open)
        (if (i32.eq c 62) (read-result (sequence args) (i32.add start 1))
          (if (if (i32.eq c 44) (separator-comma? src pos start (list-len args)) 0)
            (read-result (failure "type arguments are separated by spaces, not commas") start)
            (let (one (read-item src start depth 1))
              (if (failed? (read-result.item one)) one
                (read-type-args src open (read-result.next one) name
                  (list-push args (read-result.item one)) depth)))))))))

; An unquote's comma has a space before it and none after; a separator's doesn't.
(fn separator-comma? ((src string) (pos s32) (comma s32) (args s32)) s32
  (if (i32.and (i32.eq pos comma) (i32.gt_s args 0)) 1
    (if (i32.lt_s (i32.add comma 1) (string-len src)) (whitespace? (string-ref src (i32.add comma 1))) 0)))

; `form`, read up to pos, unless what follows its `>` can't.
(fn after-type ((src string) (pos s32) (in-type s32) (form read-result)) read-result
  (if (i32.ge_s pos (string-len src)) form
    (if (i32.eq (atom-at? src pos) 0) form
      (if (i32.eq (string-ref src pos) 62)
        (if in-type form (read-result (failure "unexpected '>': no type is open here") pos))
        (read-result (failure "expected a space after the '>' that ends a type") pos)))))

(fn type-form ((name string) (args (list value)) (start s32) (next s32)) read-result
  (let (arrow (arrow-index args 0))
    (let (size (list-len args))
      (if (string=? name "fn")
        ; The one arrow is second to last. It moves to the front.
        (if (if (i32.ge_s arrow 0) (i32.and (i32.eq arrow (i32.sub size 2)) (i32.lt_s (arrow-index args (i32.add arrow 1)) 0)) 0)
          (read-result (sequence (list-push
            (copy-items args 0 arrow (list-push (list-new value) (symbol "->")))
            (list-get args (i32.sub size 1)))) next)
          (read-result (failure "a function type is written fn<argument ... -> result>") start))
        (if (i32.eq size 0)
          (read-result (failure (string-append "'" (string-append name "<>' has no type arguments"))) start)
          (if (i32.ge_s arrow 0)
            (read-result (failure "'->' belongs in a function type: fn<argument ... -> result>") start)
            (read-result (sequence (copy-items args 0 size (list-push (list-new value) (symbol name)))) next)))))))

; The first `->` in args from index on, or -1.
(fn arrow-index ((args (list value)) (index s32)) s32
  (if (i32.ge_s index (list-len args)) -1
    (if (string=? (symbol-name (list-get args index)) "->") index (arrow-index args (i32.add index 1)))))

(fn copy-items ((items (list value)) (index s32) (end s32) (out (list value))) (list value)
  (if (i32.ge_s index end) out
    (copy-items items (i32.add index 1) end (list-push out (list-get items index)))))

; The items of (fn name<T U> (params) [:] ret [(where ...)] body), whose name was read as
; (name T U), as the form without <>: T and U go in the where clause, except those a
; constraint there already names.
(fn type-params-to-where ((items (list value)) (at s32) (next s32)) read-result
  (let (typed (items-of (list-get items 1)))
    (let (size (list-len items))
      (let (index (where-place items))
        (if (i32.ge_s index size)
          (read-result (failure "a function with type parameters is written (fn name<T> (params) result body)") at)
          (if (i32.eq (plain-names? typed 1) 0)
            (read-result (failure "a type parameter is a plain name; constraints go in (where ...)") at)
            (let (clause (if (i32.lt_s (i32.add index 1) size) (where-entries (list-get items index)) (list-new value)))
              (let (params (unnamed-params typed 1 clause (list-push (list-new value) (symbol "where"))))
                (let (head (list-push (list-push (list-new value) (list-get items 0)) (list-get typed 0)))
                  (read-result (sequence
                    (copy-items items (if (list-len clause) (i32.add index 1) index) size
                      (list-push (copy-items items 2 index head)
                        (sequence (copy-items clause 1 (list-len clause) params))))) next))))))))))

; Where a function's where clause goes: after the return type.
(fn where-place ((items (list value))) s32
  (if (i32.lt_s (list-len items) 4) 4
    (if (string=? (symbol-name (list-get items 3)) ":") 5 4)))

; v's items if it is a (where ...) clause, else none.
(fn where-entries ((v value)) (list value)
  (let (items (items-of v))
    (if (if (list-len items) (string=? (symbol-name (list-get items 0)) "where") 0) items (list-new value))))

; Whether params from index on are all names, or unquotes that will be.
(fn plain-names? ((params (list value)) (index s32)) s32
  (if (i32.ge_s index (list-len params)) 1
    (let (param (list-get params index))
      (let (parts (items-of param))
        (if (if (symbol? param) 1 (if (list-len parts) (string=? (symbol-name (list-get parts 0)) "unquote") 0))
          (plain-names? params (i32.add index 1)) 0)))))

; Add to `out` the params, from index on, that no entry of the where clause names.
(fn unnamed-params ((params (list value)) (index s32) (clause (list value)) (out (list value))) (list value)
  (if (i32.ge_s index (list-len params)) out
    (let (param (list-get params index))
      (unnamed-params params (i32.add index 1) clause
        (if (if (symbol? param) (names-param? clause 1 (symbol-name param)) 0) out (list-push out param))))))
(fn names-param? ((clause (list value)) (index s32) (name string)) s32
  (if (i32.ge_s index (list-len clause)) 0
    (let (entry (list-get clause index))
      (if (if (sequence? entry) (symbol-in? (items-of entry) 1 name) (string=? (symbol-name entry) name)) 1
        (names-param? clause (i32.add index 1) name)))))
(fn symbol-in? ((items (list value)) (index s32) (name string)) s32
  (if (i32.ge_s index (list-len items)) 0
    (if (string=? (symbol-name (list-get items index)) name) 1 (symbol-in? items (i32.add index 1) name))))

; ---- whole files ----
(fn read-forms ((src string) (pos s32) (items (list value))) value
  (let (start (skip-space src pos))
    (if (i32.ge_s start (string-len src)) (sequence items)
      (let (one (read-one src start 0))
        (if (failed? (read-result.item one)) (located-failure src start one)
          (read-forms src (read-result.next one) (list-push items (read-result.item one))))))))

; A failure's position is where reading stopped. For a list or string that runs
; to the end of input, point instead at the ( or " that opened it: the innermost
; one, since each enclosing reader sees the position already moved.
(fn at-opener ((src string) (open s32) (message string) (r read-result)) read-result
  (value-case (read-result.item r)
    ((failure m)
      (if (i32.and (string=? m message) (i32.ge_s (read-result.next r) (string-len src)))
        (read-result (failure (string-append m (string-append ": the one that opens here is never closed"
          (if (string=? m "unclosed parenthesis") (swallowed-words src open) "")))) open)
        r))
    (else r)))

; ---- which define isn't closed ----
; A `)` missing from one form in a module leaves the module open, and only the module: the
; last `)` closes that form instead. A define belongs directly in a module or a begin, so
; the first one inside any other form shows which form that is: FORM is where it starts,
; and AT is where the define does (both -1 if there is none).
(record swallowed (form s32) (at s32))

; Look from pos on. `depth` counts the open parentheses; `form` is the open form that a
; module or a begin holds, at depth `outer`, or -1 between them; `data` is the depth of the
; outermost list that only stands for code (quoted, or a macro's definition), or -1.
(fn find-swallowed ((src string) (pos s32) (depth s32) (form s32) (outer s32) (data s32)) swallowed
  (let (at (skip-space src pos))
    (if (i32.ge_s at (string-len src)) (swallowed -1 -1)
      (let (c (string-ref src at))
        (if (i32.eq c 34) (find-swallowed src (string-end src (i32.add at 1)) depth form outer data)
          (if (i32.eq c 41)
            (let (now (i32.sub depth 1))
              (find-swallowed src (i32.add at 1) now (if (i32.le_s now outer) -1 form) outer
                (if (i32.le_s now data) -1 data)))
            (if (i32.or (i32.eq c 39) (i32.eq c 96))
              (let (next (skip-space src (i32.add at 1)))
                (if (if (i32.lt_s next (string-len src)) (i32.eq (string-ref src next) 40) 0)
                  (enter-form src next depth form outer (if (i32.lt_s data 0) depth data))
                  (find-swallowed src next depth form outer data)))
              (if (i32.eq c 40) (enter-form src at depth form outer data)
                (let (end (if (raw-hashes src at) (read-result.next (read-raw-string src at (raw-hashes src at))) (atom-end src at at 0)))
                  (find-swallowed src (if (i32.eq end at) (i32.add at 1) end) depth form outer data))))))))))

; The form whose `(` is at `at`.
(fn enter-form ((src string) (at s32) (depth s32) (form s32) (outer s32) (data s32)) swallowed
  (let (start (skip-space src (i32.add at 1)))
    (let (head (word-at src start))
      (let (macro (i32.or (string=? head "define-syntax") (string=? head "defmacro")))
        (if (i32.and (i32.and (i32.ge_s form 0) (i32.lt_s data 0)) (i32.or macro (string=? head "define")))
          (swallowed form at)
          (let (holds (i32.and (i32.lt_s form 0) (i32.or (string=? head "module") (string=? head "begin"))))
            (find-swallowed src start (i32.add depth 1)
              (if (i32.or holds (i32.ge_s form 0)) form at)
              (if (i32.or holds (i32.ge_s form 0)) outer depth)
              (if (i32.and (i32.lt_s data 0) (i32.or macro (string=? head "quote"))) depth data))))))))

; The atom at pos, or "".
(fn word-at ((src string) (pos s32)) string
  (if (i32.ge_s pos (string-len src)) "" (substring src pos (atom-end src pos pos 0))))

; Past the `"` that ends the string whose text pos is in.
(fn string-end ((src string) (pos s32)) s32
  (if (i32.ge_s pos (string-len src)) (string-len src)
    (let (c (string-ref src pos))
      (if (i32.eq c 34) (i32.add pos 1)
        (string-end src (i32.add pos (if (i32.eq c 92) 2 1)))))))

; "define f (line 3, column 3)": the head and the name of the form at `at`.
(fn form-words ((src string) (at s32)) string
  (let (start (skip-space src (i32.add at 1)))
    (let (head (word-at src start))
      (let (next (skip-space src (i32.add start (string-len head))))
        (let (name (word-at src (if (if (i32.lt_s next (string-len src)) (i32.eq (string-ref src next) 40) 0) (skip-space src (i32.add next 1)) next)))
          (string-append head (string-append (if (string-len name) " " "") (string-append name
            (string-append " (" (string-append (source-location src at) ")"))))))))))

; What to add to the error about the parenthesis at `open`, which is never closed.
(fn swallowed-words ((src string) (open s32)) string
  (let (found (find-swallowed src open 0 -1 -1 -1))
    (if (i32.or (i32.lt_s (swallowed.form found) 0) (i32.eq (swallowed.form found) open)) ""
      (string-append "; " (string-append (form-words src (swallowed.at found))
        (string-append " is inside " (string-append (form-words src (swallowed.form found))
          ", so a ')' is missing between them")))))))

; "line L, column C: message", plus the enclosing top-level form when the error
; is inside one. Lines and columns count from 1; columns count bytes.
; The position of the last failure located, as data (see $failure-placed, places.wisp).
(global $failure-line s32 mut 0)
(global $failure-column s32 mut 0)
(fn place-in-text ((src string) (pos s32)) s32 (place-from src pos 0 1 0))
(fn place-from ((src string) (pos s32) (index s32) (line s32) (line-start s32)) s32
  (if (i32.ge_s index pos)
    (begin
      (global.set $failure-line line)
      (global.set $failure-column (i32.add (i32.sub pos line-start) 1))
      0)
    (if (i32.eq (string-ref src index) 10)
      (place-from src pos (i32.add index 1) (i32.add line 1) (i32.add index 1))
      (place-from src pos (i32.add index 1) line line-start))))
(fn located-failure ((src string) (form-start s32) (r read-result)) value
  (let (at (read-result.next r))
    (value-case (read-result.item r)
      ((failure m)
        (begin
          (place-in-text src at)
          (failure (string-append (source-location src at) (string-append ": " (string-append m
            (if (i32.eq at form-start) ""
              (string-append " (in the form at " (string-append (source-location src form-start) ")")))))))))
      (else (read-result.item r)))))

(fn source-location ((src string) (pos s32)) string
  (location-from src pos 0 1 0))
(fn location-from ((src string) (pos s32) (index s32) (line s32) (line-start s32)) string
  (if (i32.ge_s index pos)
    (string-append "line " (string-append (show-integer line)
      (string-append ", column " (show-integer (i32.add (i32.sub pos line-start) 1)))))
    (if (i32.eq (string-ref src index) 10)
      (location-from src pos (i32.add index 1) (i32.add line 1) (i32.add index 1))
      (location-from src pos (i32.add index 1) line line-start))))

(fn syntax-reader-prefix? ((src string) (pos s32)) s32
  (if (i32.ge_s (i32.add pos 1) (string-len src)) 0
    (if (i32.eq (string-ref src pos) 35)
      (let (c (string-ref src (i32.add pos 1)))
        (i32.or (i32.eq c 39) (i32.or (i32.eq c 96) (i32.eq c 44)))) 0)))
(fn read-syntax-prefix ((src string) (pos s32) (depth s32) (in-type s32)) read-result
  (let (c (string-ref src (i32.add pos 1)))
    (if (i32.eq c 39) (read-prefix src (i32.add pos 2) depth in-type "syntax")
      (if (i32.eq c 96) (read-prefix src (i32.add pos 2) depth in-type "quasisyntax")
        (if (if (i32.lt_s (i32.add pos 2) (string-len src)) (i32.eq (string-ref src (i32.add pos 2)) 64) 0)
          (read-prefix src (i32.add pos 3) depth in-type "unsyntax-splice")
          (read-prefix src (i32.add pos 2) depth in-type "unsyntax"))))))
