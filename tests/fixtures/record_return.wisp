; Records returned from exports, on their own and inside an option, a result,
; a list and a tuple (tests/record_return.rs).
(record point (x s32) (y s32))
(record person (name string) (tags (list string)) (age s32) (home point) (score f64) (big s64))
(fn alice () person
  (person "alice" (list-push (list-push (list-new string) "a") "λ") 41 (point 3 4) 1.5 9000000000s64))
(export (fn make-point () point (point 3 4)))
(export (fn make-person () person (alice)))
(export (fn some-person () (option person) (some person (alice))))
(export (fn no-person () (option person) (none person)))
(export (fn ok-person () (result person string) (ok person string (alice))))
(export (fn err-person () (result person string) (err person string "nobody")))
(export (fn people () (list person) (list-push (list-push (list-new person) (alice)) (alice))))
(export (fn pair () (tuple point string) (tuple (point 5 6) "p")))
(export (fn echo-point ((p point)) point p))
; A person from its fields, for the seeded round trip in tests/record_return.rs.
; Its tags are the name twice, built here: a list among several parameters
; decoded wrong until wisp #187, and Granite has no tuple accessors.
(export (fn build-person ((name string) (age s32) (x s32) (y s32) (score f64) (big s64)) person
  (person name (list-push (list-push (list-new string) name) name) age (point x y) score big)))
