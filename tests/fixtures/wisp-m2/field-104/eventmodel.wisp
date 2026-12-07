; eventmodel.wisp — a field event's text: its canonical encoding, and the parser a node admits with
; (experiment 0305; doc/wisp-packages, lux condition 1). Pure: no filesystem, no crypto, no state;
; std/list and std/str only. store.wisp admits with it, and the signer package embeds this same file
; at the field commit it pins, so the node and the signer read an event's text one way.
;   (event-parse id sig text) -> (ok event), event the record below (id sig author scope kind
;                                time parents links body), or (err "error: why") for text that
;                                isn't one canonical event
;   (event-read id sig text)  -> the same, for text this store already admitted: the canonical form
;                                only, not the header checks below (they ran at admit). Reading back
;                                runs on every event a pull or a follow walks, and the checks cost
;                                about as much again: a 64-event pull page ran out of the node's step
;                                limit (server3, 12-06, from v0.1.15)
;   (event-encode author scope kind time parents links body) -> the canonical text (parents and
;                                links already sorted sets)
;   (scope-covers? prefix scope) -> true if scope is prefix or below it on a segment boundary
;                                ("seen/abc" covers "seen/abc" and "seen/abc/x", never "seen/abcd")
; Besides the canonical form, each header's contents (SPEC-node 2.1, lux 12-06): author 64 lowercase
; hex; time 1-16 digits; scope '/'-separated segments of a-z 0-9 . _ -, none empty, "." or "..", no
; leading or trailing '/', at most 200; kind a-z 0-9 . _ -, 1-64; each parent 64 lowercase hex; each
; link free text with no control character, at most 512. So no CR reaches a header, and a scope reads
; the same to the node, a signer and anything mapping it to a path or a prefix.
(module eventmodel
  (provide (contract-out
             (event-parse (-> string string string (result event string)))
             (event-read (-> string string string (result event string)))
             (event-encode (-> string string string string (list string) (list string) string string))
             (scope-covers? (-> string string bool)))
           event event.id event.sig event.author event.scope event.kind event.time
           event.parents event.links event.body)
  (require list "std/list.wisp")
  (require str "std/str.wisp")

  ; A parsed event (compiled Wisp M2: a Pack-shaped interface, so eventmodel can be compiled
  ; to a package; named fields, so neither a field nor an error can be misread by position).
  (record event (id string) (sig string) (author string) (scope string) (kind string)
    (time string) (parents (list string)) (links (list string)) (body string))

  (define MAX-BODY 16384)
  (define b-nl (string-ref "\n" 0))
  (define find-byte (lambda (s b i) (string-index s b i)))
  (define cat (lambda (xs)
    (fold (lambda (acc x) (string-append acc x)) "" xs)))

  (define digits-from (lambda (s i acc)
    (if (= i (string-len s)) acc
      (digits-from s (+ i 1) (+ (* acc 10) (- (s32 (string-ref s i)) 48))))))
  (define str->num (lambda (s) (digits-from s 0 0)))

  (define all-digits-from (lambda (s i)
    (if (= i (string-len s)) 1
      (let (d (- (s32 (string-ref s i)) 48))
        (if (< d 0) 0 (if (< 9 d) 0 (all-digits-from s (+ i 1))))))))
  (define all-digits (lambda (s)
    (if (= (string-len s) 0) 0 (all-digits-from s 0))))

  ; byte order: is a before b?
  (define str-lt-from (lambda (a b i)
    (if (= i (string-len b)) 0
      (if (= i (string-len a)) 1
        (let (x (s32 (string-ref a i)))
          (let (y (s32 (string-ref b i)))
            (if (< x y) 1 (if (< y x) 0 (str-lt-from a b (+ i 1))))))))))
  (define str-lt (lambda (a b) (str-lt-from a b 0)))

  ; A set of strings in byte order (str-lt), duplicates dropped. Merge sort
  ; nests only log2(n) deep and the dedupe is a tail loop; insertion by
  ; recursion nested once per element and passed the evaluator's limit of 128
  ; (0088). Now the step budget is the bound: one field-append fits about 200
  ; parents (measured 2026-11-08).
  (define dedupe-from (lambda (xs i n out)
    (if (= i n) out
      (dedupe-from xs (+ i 1) n
        (if (and (> i 0) (string=? (list-get xs i) (list-get xs (- i 1)))) out
          (list-push out (list-get xs i)))))))
  (define ascending-from (lambda (xs i n)
    (if (>= (+ i 1) n) 1
      (if (= (str-lt (list-get xs i) (list-get xs (+ i 1))) 1) (ascending-from xs (+ i 1) n) 0))))
  ; An event read back lists its parents and links this way already, so
  ; checking one costs a linear pass, not a sort.
  (define sort-set (lambda (xs)
    (if (= (ascending-from xs 0 (length xs)) 1) xs
      (let (sorted (sort str-lt xs))
        (dedupe-from sorted 0 (length sorted) (list))))))

  ; ── the canonical encoding ────────────────────────────────────────────
  (define prefix-lines (lambda (word xs)
    (cat (map (lambda (x) (cat (list word " " x "\n"))) xs))))

  ; parents and links must already be sorted sets
  (define encode (lambda (author scope kind time parents links body)
    (cat (list "field 1\n"
               "author " author "\n"
               "scope " scope "\n"
               "kind " kind "\n"
               "time " time "\n"
               (prefix-lines "parent" parents)
               (prefix-lines "link" links)
               "body " (number->string (string-len body)) "\n"
               body))))

  ; a list of strings as the typed (list string) a record field holds
  (define strings (lambda (xs) (fold (lambda (acc x) (list-push acc x)) (list-new string) xs)))
  ; (ok event)
  (define mk-event (lambda (id sig author scope kind time parents links body)
    (ok (event id sig author scope kind time (strings parents) (strings links) body))))
  ; the text after "word " on the line at i, and where the next line starts;
  ; (list "" -1) if the line isn't that word
  (define field-line (lambda (text word i)
    (let (p (string-append word " "))
      (if (= (find-byte text b-nl i) -1) (list "" -1)
        (let (j (find-byte text b-nl i))
          (if (starts-with (substring text i j) p)
            (list (substring text (+ i (string-len p)) j) (+ j 1))
            (list "" -1)))))))

  ; every consecutive line starting with word -> (list values next-i)
  (define repeated (lambda (text word i acc)
    (let (r (field-line text word i))
      (if (= (car (cdr r)) -1) (list (reverse acc) i)
        (repeated text word (car (cdr r)) (cons (car r) acc))))))

  ; A failure is (err "error: why"); an event is (ok event).
  (define bad (lambda (why) (err (string-append "error: " why))))

  ; canonical text -> an event, or a failure. Encoding what we parsed must
  ; give back the same text, so one event has exactly one form.
  (define parse (lambda (id sig text)
    (let (a (field-line text "field" 0))
      (if (not (string=? (car a) "1")) (bad "not a field 1 event")
      (let (b (field-line text "author" (car (cdr a))))
      (let (c (if (< (car (cdr b)) 0) b (field-line text "scope" (car (cdr b)))))
      (let (d (if (< (car (cdr c)) 0) c (field-line text "kind" (car (cdr c)))))
      (let (e (if (< (car (cdr d)) 0) d (field-line text "time" (car (cdr d)))))
      (if (< (car (cdr e)) 0) (bad "missing header line")
      (if (= (all-digits (car e)) 0) (bad "bad time")
      (let (ps (repeated text "parent" (car (cdr e)) (list)))
      (let (ls (repeated text "link" (car (cdr ps)) (list)))
      (let (f (field-line text "body" (car (cdr ls))))
      (if (< (car (cdr f)) 0) (bad "missing body line")
      (if (= (all-digits (car f)) 0) (bad "bad body length")
      (if (< MAX-BODY (str->num (car f))) (bad "body too long")
      (if (not (= (+ (car (cdr f)) (str->num (car f))) (string-len text))) (bad "wrong body length")
      (let (body (substring text (car (cdr f)) (string-len text)))
      (if (not (string=? text (encode (car b) (car c) (car d) (car e) (sort-set (car ps)) (sort-set (car ls)) body)))
        (bad "not canonical")
        (mk-event id sig (car b) (car c) (car d) (car e) (car ps) (car ls) body))))))))))))))))))))

  ; ── what each header may hold ─────────────────────────────────────────
  (define code (lambda (s i) (s32 (string-ref s i))))
  (define every-char (lambda (s pred i)
    (if (= i (string-len s)) 1 (if (= (pred (code s i)) 1) (every-char s pred (+ i 1)) 0))))
  (define hex-char (lambda (c) (if (or (and (>= c 48) (<= c 57)) (and (>= c 97) (<= c 102))) 1 0)))
  (define name-char (lambda (c)
    (if (or (and (>= c 97) (<= c 122)) (and (>= c 48) (<= c 57)) (= c 46) (= c 95) (= c 45)) 1 0)))
  (define text-char (lambda (c) (if (>= c 32) (if (= c 127) 0 1) 0)))
  (define hex64 (lambda (s) (if (= (string-len s) 64) (every-char s hex-char 0) 0)))
  (define segment-ok (lambda (g)
    (if (= (string-len g) 0) 0
      (if (or (string=? g ".") (string=? g "..")) 0 (every-char g name-char 0)))))
  ; every '/'-separated segment of s from i is good
  (define segments-ok (lambda (s i)
    (let (j (find-byte s (string-ref "/" 0) i))
      (if (< j 0) (segment-ok (substring s i (string-len s)))
        (if (= (segment-ok (substring s i j)) 0) 0 (segments-ok s (+ j 1)))))))
  (define scope-ok (lambda (s) (if (or (= (string-len s) 0) (< 200 (string-len s))) 0 (segments-ok s 0))))
  (define kind-ok (lambda (k) (if (or (= (string-len k) 0) (< 64 (string-len k))) 0 (every-char k name-char 0))))
  (define link-ok (lambda (l) (if (< 512 (string-len l)) 0 (every-char l text-char 0))))
  (define all-ok (lambda (pred xs) (if (null? xs) 1 (if (= (pred (car xs)) 0) 0 (all-ok pred (cdr xs))))))
  ; the headers of a canonical event -> "" or why not
  (define headers-why (lambda (author scope kind time parents links)
    (if (= (hex64 author) 0) "bad author"
    (if (< 16 (string-len time)) "time too long"
    (if (= (scope-ok scope) 0) "bad scope"
    (if (= (kind-ok kind) 0) "bad kind"
    (if (= (all-ok hex64 parents) 0) "bad parent"
    (if (= (all-ok link-ok links) 0) "bad link" ""))))))))

  (define scope-covers? (lambda (prefix scope)
    (if (= (string-len prefix) 0) false
      (if (string=? prefix scope) true
        (if (= (starts-with scope (string-append prefix "/")) 1) true false)))))

  (define event-parse (lambda (id sig text)
    (let (r (parse id sig text))
      (match r
        ((err why) r)
        ((ok e)
          (let (why (headers-why (event.author e) (event.scope e) (event.kind e) (event.time e)
                                 (event.parents e) (event.links e)))
            (if (string=? why "") r (bad why))))))))
  (define event-read (lambda (id sig text) (parse id sig text)))
  (define event-encode (lambda (author scope kind time parents links body) (encode author scope kind time parents links body)))
)
