; Print values as readable Lisp data. Closures remain session-local.
(fn digits ((n s32) (acc string)) string
  (if (i32.eq n 0) acc
    (let (d (i32.rem_u n 10))
      (digits (i32.div_u n 10)
        (string-append (substring "0123456789" d (i32.add d 1)) acc)))))

(fn show-integer ((n s32)) string
  (if (i32.eq n 0) "0"
    (if (i32.lt_s n 0) (string-append "-" (digits (i32.sub 0 n) ""))
      (digits n ""))))

(fn wide-digits ((n s64) (acc string)) string
  (if (i64.eq n 0) acc
    (let (d (i32.wrap_i64 (i64.rem_u n 10)))
      (wide-digits (i64.div_u n 10)
        (string-append (substring "0123456789" d (i32.add d 1)) acc)))))

(fn show-wide ((n s64)) string
  (string-append
    (if (i64.eq n 0) "0"
      (if (i64.lt_s n 0) (string-append "-" (wide-digits (i64.sub 0 n) ""))
        (wide-digits n ""))) "s64"))

(fn escape-text ((s string) (pos s32) (out string)) string
  (if (i32.ge_s pos (string-len s)) out
    (let (c (string-ref s pos))
      (let (part
        (if (i32.eq c 34) "\\\""
          (if (i32.eq c 92) "\\\\"
            (if (i32.eq c 10) "\\n"
              (if (i32.eq c 9) "\\t"
                (if (i32.eq c 13) "\\r"
                  (if (i32.eq c 27) "\\e"
                    (if (i32.eq c 0) "\\0"
                      ; other control bytes print as \xHH, so the reader reads them back
                      (if (i32.or (i32.lt_s c 32) (i32.eq c 127))
                        (string-append "\\x"
                          (string-append (hex-nibble (i32.shr_u c 4)) (hex-nibble (i32.and c 15))))
                        (substring s pos (i32.add pos 1)))))))))))
        (escape-text s (i32.add pos 1) (string-append out part))))))

(fn hex-nibble ((n s32)) string
  (substring "0123456789abcdef" n (i32.add n 1)))

; The bytes a string may hold are not limited to UTF-8 (bytes->string makes any
; string, and sessions read bytes from strangers), but the host rejects a returned
; string that isn't UTF-8, and that failure kills the session. So everything leaving
; through evaluate passes utf8-safe: each byte outside a well-formed sequence becomes
; the text \xHH. Inside a printed "..." that is what the reader reads back as the same
; byte, so nothing is lost, and in raw text a reader can still see what the bytes were.
(fn utf8-byte-in? ((s string) (pos s32) (low s32) (high s32)) s32
  (if (i32.ge_s pos (string-len s)) 0
    (let (c (string-ref s pos))
      (i32.and (i32.ge_s c low) (i32.le_s c high)))))

; The length of the well-formed sequence at POS, or 0. The limits on the second byte
; rule out overlong forms, surrogates and anything past U+10FFFF.
(fn utf8-sequence ((s string) (pos s32)) s32
  (let (c (string-ref s pos))
    (if (i32.lt_s c 128) 1
      (if (i32.lt_s c 194) 0
        (if (i32.lt_s c 224)
          (if (utf8-byte-in? s (i32.add pos 1) 128 191) 2 0)
          (if (i32.lt_s c 240)
            (if (i32.and
                  (utf8-byte-in? s (i32.add pos 1) (if (i32.eq c 224) 160 128) (if (i32.eq c 237) 159 191))
                  (utf8-byte-in? s (i32.add pos 2) 128 191))
              3 0)
            (if (i32.lt_s c 245)
              (if (i32.and
                    (utf8-byte-in? s (i32.add pos 1) (if (i32.eq c 240) 144 128) (if (i32.eq c 244) 143 191))
                    (i32.and (utf8-byte-in? s (i32.add pos 2) 128 191)
                             (utf8-byte-in? s (i32.add pos 3) 128 191)))
                4 0)
              0)))))))

(fn invalid-utf8-bytes ((s string) (pos s32) (n s32) (bad s32)) s32
  (if (i32.ge_s pos n) bad
    (let (len (utf8-sequence s pos))
      (if len (invalid-utf8-bytes s (i32.add pos len) n bad)
        (invalid-utf8-bytes s (i32.add pos 1) n (i32.add bad 1))))))

(fn copy-bytes ((s string) (pos s32) (end s32) (dest s32)) s32
  (if (i32.ge_s pos end) dest
    (begin
      (i32.store8 dest (u8 (string-ref s pos)))
      (copy-bytes s (i32.add pos 1) end (i32.add dest 1)))))

(fn copy-escaping ((s string) (pos s32) (n s32) (dest s32)) s32
  (if (i32.ge_s pos n) dest
    (let (len (utf8-sequence s pos))
      (if len
        (copy-escaping s (i32.add pos len) n (copy-bytes s pos (i32.add pos len) dest))
        (let (c (string-ref s pos))
          (begin
            (i32.store8 dest (u8 92))
            (i32.store8 (i32.add dest 1) (u8 120))
            (i32.store8 (i32.add dest 2) (u8 (string-ref "0123456789abcdef" (i32.shr_u c 4))))
            (i32.store8 (i32.add dest 3) (u8 (string-ref "0123456789abcdef" (i32.and c 15))))
            (copy-escaping s (i32.add pos 1) n (i32.add dest 4))))))))

(fn utf8-valid? ((s string)) s32
  (i32.eq (invalid-utf8-bytes s 0 (string-len s) 0) (i32.const 0)))

; Linear in the length of S, and S itself when it is valid: a read of a full event
; buffer can hold megabytes, so this writes one buffer rather than appending.
(fn utf8-safe ((s string)) string
  (let (n (string-len s))
    (let (bad (invalid-utf8-bytes s 0 n 0))
      (if (i32.eq bad 0) s
        (let (size (i32.add n (i32.mul bad 3)))
         (if (heap-short? (i64.mul (i64.extend_i32_u size) 2s64)) ""
          (let (buf (heap-alloc (i32.add size 4)))
            (begin
              (i32.store buf size)
              (copy-escaping s 0 n (i32.add buf 4))
              (let (out (string-from-addr buf))
                (begin (heap-free buf) out))))))))))

; Granite has no tail-call optimization, so this recurses once per list element
; and would overflow the wasm stack on a long list (e.g. a (list u8) of hundreds
; of bytes drained from on-data events). Cap rendering at 64 elements and append
; a "... <k> more)" marker for the remainder. Lists of <= 64 elements render
; exactly as before (the length check fires before the cap). A small value can still print as
; a huge one, a list being printed wherever it is held, so this stops at the memory limit;
; what asked for the text then has a failure to give (limited).
(fn show-list-at ((items (list value)) (index s32) (out string) (depth s32)) string
  (let (n (list-len items))
    (if (i32.ge_s index n) (string-append out ")")
      (if (if (heap-short? 0s64) 1 (i32.ge_s index 64))
        (string-append out (string-append " ... "
          (string-append (show-integer (i32.sub n index)) " more)")))
        (show-list-at items (i32.add index 1)
          (string-append (if (i32.eq index 0) out (string-append out " "))
            (show-at (list-get items index) (i32.add depth 1))) depth)))))

; The same for packed bytes, unpacking only those it prints.
(fn show-bytes ((b string) (index s32) (out string)) string
  (let (n (bytes-len b))
    (if (i32.ge_s index n) (string-append out ")")
      (if (i32.ge_s index 64)
        (string-append out (string-append " ... "
          (string-append (show-integer (i32.sub n index)) " more)")))
        (show-bytes b (i32.add index 1)
          (string-append (if (i32.eq index 0) out (string-append out " "))
            (show-at (bytes-ref b index) 0)))))))

(fn show ((v value)) string
  (show-at v 0))

; Typed lists can be cyclic through records. Bound recursive rendering even
; though the reader can only create finite syntax trees.
(fn show-at ((v value) (depth s32)) string
  (if (i32.ge_s depth 64) "#<depth-limit>"
  (match v
    ((integer n) (show-integer n))
    ((byte-value n) (string-append "#<u8 " (string-append (show-integer n) ">")))
    ((wide-integer n) (show-wide n))
    ((u32-value n) (string-append (if (i32.eq n 0) "0" (wide-digits (i64.extend_i32_u n) "")) "u32"))
    ((u16-value n) (string-append (show-integer n) "u16"))
    ((integer-literal n) "#<integer-literal>")
    ((single n) (show-float (f64.promote_f32 n) 9 "f32"))
    ((double n) (show-float n 17 "f64"))
    ((typed-list element items)
      (string-append "#<list " (string-append (show element)
        (string-append " " (string-append (show-list-at items 0 "(" depth) ">")))))
    ; packed bytes print as the (list u8) they are
    ((bytes b)
      (string-append "#<list u8 " (string-append (show-bytes b 0 "(") ">")))
    ((compound ty case-name fields) (show-compound case-name fields depth))
    ((text s) (string-append "\"" (string-append (escape-text s 0 "") "\"")))
    ((symbol s) s)
    ((identifier name key home)
      (if (string=? key " resolved-type")
        (let (at (reference-index v))
          (if (i32.lt_s at 0) name (named-type.label (list-get (global.get $types) at))))
        name))
    ((cond-operand clause arg) (show-at clause depth))
    ((code node origin) (show-list-at (source-parts node origin) 0 "(" depth))
    ((sequence items) (show-list-at items 0 "(" depth))
    ((closure params body env home) "#<closure>")
    ((typed-function params result body at) "#<function>")
    ((generic-function params result body vars constraints at) "#<generic-function>")
    ((trait-method trait method) (string-append "#<method " (string-append method ">")))
    ((checked-function target params result) "#<function>")
    ((contracted target c name provider) (show-at target depth))
    ((aggregate name id case-name fields)
      (show-list-at fields 0 (string-append "(" (string-append case-name (if (list-len fields) " " ""))) depth))
    ((constructor name id case-name types) (string-append "#<constructor " (string-append case-name ">")))
    ((field-reader name id index) (string-append "#<field " (string-append name ">")))
    ((builtin name) (string-append "#<builtin " (string-append name ">")))
    ((open-variant tn cn tag fields)
      (show-list-at fields 0 (string-append "(" (string-append cn (if (list-len fields) " " ""))) depth))
    ((vector-value items) (string-append (show-list-at items 0 "#<vector (" depth) ">"))
    ((map-value t) (string-append (show-list-at (items-of (map-pairs t)) 0 "#<map (" depth) ">"))
    ((boolean b) (if b "true" "false"))
    ; wide-digits divides unsigned, so this prints the full u64 range correctly.
    ((u64-value n) (string-append (if (i64.eq n 0) "0" (wide-digits n "")) "u64"))
    ((failure message) (string-append "error: " message)))))

; Canonical forms at the syntax and wire boundaries.
(fn binding-forms ((entries (list let-entry)) (i s32) (out (list value))) (list value)
  (if (i32.ge_s i (list-len entries)) out
    (let (entry (list-get entries i))
      (let (prefix (list-push (list-new value) (let-entry.slot entry)))
        (let (header (match (let-entry.type entry)
              ((inferred) prefix)
              ((declared ty) (list-push (list-push prefix (symbol ":")) ty))))
          (binding-forms entries (i32.add i 1)
            (list-push out (sequence (list-push header (let-entry.initializer entry))))))))))

(fn arm-forms ((arms (list match-arm)) (i s32) (out (list value))) (list value)
  (if (i32.ge_s i (list-len arms)) out
    (let (arm (list-get arms i))
      (arm-forms arms (i32.add i 1)
        (list-push out (sequence (list-push (list-push (list-new value)
          (match-arm.pattern arm)) (match-arm.body arm))))))))

; A source view for display and the unexpanded checker only.
(fn source-parts ((node executable) (origin source-origin)) (list value)
  (let (empty (list-new value))
    (match node
      ((branch test yes no) (list-push (list-push (list-push (list-push empty (symbol "if")) test) yes) no))
      ((block body) (copy-list body 0 (list-push empty (symbol "begin"))))
      ((abstraction params body) (copy-list body 0 (list-push (list-push empty (symbol "lambda")) (sequence (parameter-slots params 0 empty)))))
      ((parallel-let group body)
        (let (pairs (binding-forms group 0 empty))
          (let (header (match origin
                ((single-pair) (list-get pairs 0))
                ((canonical) (sequence pairs))
                ((malformed v) v)))
            (copy-list body 0 (list-push (list-push empty (symbol "let")) header)))))
      ((selection subject arms) (arm-forms arms 0 (list-push (list-push empty (symbol "match")) subject)))
      ((invalid-code reason) (match origin
        ((malformed v) (items-of v)) ((single-pair) empty) ((canonical) empty))))))
