; What to write instead of a name Wisp doesn't have: the ones a Lisp user tries first,
; and the standard library's before it is required. (print "hi") is an ordinary call to an
; unbound name, so its error is where the help belongs. Only a name found nowhere gets
; here, so defining or requiring one of these names is unaffected.

(include "cond.wisp")

(fn unbound-symbol ((name string)) value
  (let (hint (name-hint name))
    (failure (string-append "unbound symbol: "
      (if (string-len hint) (string-append name (string-append "; " hint)) name)))))

; Is NAME one of the words in WORDS, which are separated and surrounded by single spaces?
(fn word-of? ((name string) (words string)) s32
  (word-at? (string-append " " (string-append name " ")) words 0))
(fn word-at? ((word string) (words string) (at s32)) s32
  (if (i32.gt_s (i32.add at (string-len word)) (string-len words)) 0
    (if (string=? word (substring words at (i32.add at (string-len word)))) 1
      (word-at? word words (i32.add at 1)))))

; The advice for NAME, or "".
(fn name-hint ((name string)) string
  (cond
    ; what wisp/std provides (tests/interpreter.rs checks these lists against the files)
    ((word-of? name " map filter fold reverse append nth member sort ")
      "it is in the standard library: (require list \"std/list.wisp\")")
    ((word-of? name " index-of index-of-from byte-space byte-cr byte-nl field-between index-of-sub starts-with drop after split join number->string u64->string string->number mod ")
      "it is in the standard library: (require str \"std/str.wisp\")")
    ((word-of? name " is-some is-none opt-or is-ok is-err res-or res-or-else err-or ")
      "it is in the standard library: (require result \"std/result.wisp\")")
    ((word-of? name " http-server http-server-with http-connection http-data http-closed http-tick http-request http-parse http-method http-path http-query http-headers http-header http-body http-reply http-text http-redirect http-with-header http-render ")
      "it is in the standard library: (require http \"std/http.wisp\")")
    ((word-of? name " print println display displayln newline write printf format ")
      "the REPL shows each input's value, and (log \"text\") writes to the actor's log")
    ((word-of? name " set! setq setf ")
      "a binding can't be changed: keep state in a (global ...), a vector or a hash map")
    ((word-of? name " let* letrec letrec* ")
      "nest lets for names that use earlier ones, (let (x 1) (let (y x) ...)), and define a recursive function at top level")
    ((word-of? name " defun defn def ")
      "define a function with (define f (lambda (x) ...))")
    ((word-of? name " when unless ")
      "write (if test then else), with (begin ...) for several forms")
    ((word-of? name " eq? eqv? equal eq ")
      "compare numbers with =, strings with string=?, anything with equal?")
    ((word-of? name " modulo remainder % rem ")
      "use (i32.rem_s a b), or i64.rem_s for s64")
    ((word-of? name " first head ") "use car")
    ((word-of? name " rest tail ") "use cdr")
    ((word-of? name " string-length ") "use string-len")
    ((word-of? name " list-ref ") "use (list-get xs i)")
    ((word-of? name " apply ") "there is no apply: call the function with its arguments")
    (else "")))
