; paths.wisp — where this session's field store lives (experiment 0268: config, not literals).
; Every file the store, server, peer and gate keep is under one directory of the daemon's
; root, "field" unless the start file says otherwise, before anything reads or writes it:
;   (require paths "./paths.wisp")  (field-dir-set! "sup-field")
; It is set once per session and only by the start file: nothing read from the store or
; from an event can change it (lux). A bad value (empty, absolute, with "." or ".."
; parts, or characters outside a-z 0-9 _ - /) refuses, and so does a second set; neither
; falls back to some other directory: a failed set breaks the module, and every fpath after
; it raises an error instead of using "field" (lux), so a start file that ignores the result
; still can't serve into the wrong store.
(module paths
  (provide field-dir field-dir-set! fpath)
  ; (dir state why): the directory; 0 default and unused, 1 set by the start file, 2 in use,
  ; 3 broken by a failed set (why says how)
  (define DIR (vector "field" 0 ""))
  (define field-dir (lambda () (vector-ref DIR 0)))
  ; "rel" under the store's directory: (fpath "events/ab") -> "field/events/ab"
  (define fpath (lambda (rel)
    (begin (if (= (vector-ref DIR 1) 3) (error (string-append "field-dir-set! failed: " (vector-ref DIR 2))) 0)
           (if (= (vector-ref DIR 1) 0) (vector-set! DIR 1 2) 0)   ; first use: from now on it can't change
           (string-append (field-dir) (string-append "/" rel)))))
  (define dir-char? (lambda (c)
    (if (and (>= c 97) (<= c 122)) 1
      (if (and (>= c 48) (<= c 57)) 1
        (if (or (= c 95) (= c 45) (= c 47)) 1 0)))))
  (define all-dir-chars? (lambda (s i)
    (if (>= i (string-len s)) 1 (if (= (dir-char? (string-ref s i)) 0) 0 (all-dir-chars? s (+ i 1))))))
  (define dir-parts-ok? (lambda (ps)
    (if (null? ps) 1
      (let (p (car ps))
        (if (or (string=? p "") (string=? p ".") (string=? p "..")) 0 (dir-parts-ok? (cdr ps)))))))
  (define split-slash (lambda (s i start acc)
    (if (>= i (string-len s)) (cons (substring s start i) acc)
      (if (= (string-ref s i) 47) (split-slash s (+ i 1) (+ i 1) (cons (substring s start i) acc))
        (split-slash s (+ i 1) start acc)))))
  (define broken (lambda (why) (begin (vector-set! DIR 1 3) (vector-set! DIR 2 why) (err why))))
  (define field-dir-set! (lambda (d)
    (if (= (vector-ref DIR 1) 3) (err (string-append "field-dir-set! failed before: " (vector-ref DIR 2)))
    (if (= (vector-ref DIR 1) 1) (broken "field-dir is already set for this session")
      (if (= (vector-ref DIR 1) 2) (broken "field-dir is already in use in this session (set it before serving)")
      (if (or (string=? d "") (= (all-dir-chars? d 0) 0) (= (dir-parts-ok? (split-slash d 0 0 (list))) 0))
        (broken (string-append "not a field directory: " d))
        (begin (vector-set! DIR 0 d) (vector-set! DIR 1 1) (ok d)))))))))
