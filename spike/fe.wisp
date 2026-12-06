; spike (0305 step 1): field multiplication mod 2^255-19 in compiled Granite, ref10 limbs
; (10 limbs, 26/25 bits alternating, signed 64-bit products), to measure what an ed25519
; verify would cost. Not a library: a timing and correctness check.

(fn limbs () (list s64)
  (let (l (list-new s64))
    (begin (list-push! l 0s64) (list-push! l 0s64) (list-push! l 0s64) (list-push! l 0s64) (list-push! l 0s64)
           (list-push! l 0s64) (list-push! l 0s64) (list-push! l 0s64) (list-push! l 0s64) (list-push! l 0s64) l)))

(fn fe-term ((a (list s64)) (b (list s64)) (i s32) (j s32)) s64
  (let (p (i64.mul (list-get a i) (list-get b j)))
    (let (p2 (if (i32.and (i32.and i 1) (i32.and j 1)) (i64.mul p 2s64) p))
      (if (i32.ge_s (i32.add i j) 10) (i64.mul p2 19s64) p2))))

(fn fe-acc-j ((a (list s64)) (b (list s64)) (acc (list s64)) (i s32) (j s32)) s32
  (if (i32.ge_s j 10) 0
    (let (k (i32.rem_s (i32.add i j) 10))
      (begin (list-set! acc k (i64.add (list-get acc k) (fe-term a b i j)))
             (fe-acc-j a b acc i (i32.add j 1))))))

(fn fe-acc-i ((a (list s64)) (b (list s64)) (acc (list s64)) (i s32)) s32
  (if (i32.ge_s i 10) 0
    (begin (fe-acc-j a b acc i 0) (fe-acc-i a b acc (i32.add i 1)))))

(fn width ((i s32)) s64 (if (i32.and i 1) 25s64 26s64))

; one carry pass: each limb keeps its width, the excess moves up; limb 9's goes to limb 0 times 19
(fn fe-carry ((h (list s64)) (i s32)) s32
  (if (i32.ge_s i 10) 0
    (let (c (i64.shr_s (list-get h i) (width i)))
      (begin
        (list-set! h i (i64.sub (list-get h i) (i64.shl c (width i))))
        (if (i32.eq i 9)
          (list-set! h 0 (i64.add (list-get h 0) (i64.mul c 19s64)))
          (list-set! h (i32.add i 1) (i64.add (list-get h (i32.add i 1)) c)))
        (fe-carry h (i32.add i 1))))))

(fn fe-zero ((h (list s64)) (i s32)) s32
  (if (i32.ge_s i 10) 0 (begin (list-set! h i 0s64) (fe-zero h (i32.add i 1)))))

; out = a * b (out may not be a or b)
(fn fe-mul ((out (list s64)) (a (list s64)) (b (list s64))) s32
  (begin (fe-zero out 0) (fe-acc-i a b out 0) (fe-carry out 0) (fe-carry out 0)))

(fn fe-copy ((dst (list s64)) (src (list s64)) (i s32)) s32
  (if (i32.ge_s i 10) 0 (begin (list-set! dst i (list-get src i)) (fe-copy dst src (i32.add i 1)))))

(fn fe-set ((h (list s64)) (seed s64) (i s32)) s32
  (if (i32.ge_s i 10) 0
    (begin (list-set! h i (i64.and (i64.add (i64.mul seed (i64.extend_i32_s (i32.add i 7))) 12345s64) 33554431s64))
           (fe-set h seed (i32.add i 1)))))

(fn bench ((x (list s64)) (y (list s64)) (t (list s64)) (n s32)) s32
  (if (i32.le_s n 0) 0
    (begin (fe-mul t x y) (fe-copy x t 0) (bench x y t (i32.sub n 1)))))

(fn run-bench ((n s32) (k s32)) s32
  (let (x (limbs))
    (let (y (limbs))
      (let (t (limbs))
        (begin (fe-set x 3s64 0) (fe-set y 5s64 0) (bench x y t n)
               (i32.wrap_i64 (list-get x k)))))))
; one multiplication, each limb of the result (checked against Python)
(export (fn mul1-l0 () s32 (run-bench 1 0)))
(export (fn mul1-l1 () s32 (run-bench 1 1)))
(export (fn mul1-l9 () s32 (run-bench 1 9)))
; timing: 100k and 1M multiplications
(export (fn mul-100k () s32 (run-bench 100000 0)))
(export (fn mul-1m () s32 (run-bench 1000000 0)))
