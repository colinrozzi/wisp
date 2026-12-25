; Number literals beyond a plain s32, compiled: the Wisp reader reads 10u64, 5000000000s64,
; 2.5 and 1.5f32 as numbers, so compiled code must give the same values (not the names
; `10u64`, nor an s32). std/str's u64->string divides by 10u64.
(module literals
  (provide wide float single unsigned digits quoted several casts misfit)
  (require str "std/str.wisp")
  (define wide (lambda () (+ 5000000000s64 1s64)))
  (define float (lambda () (* 2.5 2.0)))
  (define single (lambda () (+ 1.5f32 1.0f32)))
  (define unsigned (lambda () 10u64))
  (define digits (lambda () (u64->string 1234567890123u64)))
  (define quoted (lambda () (quote (1 10u64 2.5))))
  (define several (lambda () (list #t #f (quote (#t)) (+ 1 2 3) (- 10 1 2))))
  (define casts (lambda ()
    (list (u64 5000000000) (u32 5) (u16 (s32 65537s64)) (u8 -1s64) (+ (u8 200) (u8 100))
      (s32 (car (string->bytes "a"))))))
  (define misfit (lambda () (u8 300))))
