; spike (0305 step 1): the sha256 compression function in compiled Granite, checked
; against FIPS 180-4's "abc" vector and timed per 64-byte block.

(fn k-table () (list s32)
  (let (k (list-new s32))
    (begin
      (list-push! k 1116352408) (list-push! k 1899447441) (list-push! k -1245643825) (list-push! k -373957723)
      (list-push! k 961987163) (list-push! k 1508970993) (list-push! k -1841331548) (list-push! k -1424204075)
      (list-push! k -670586216) (list-push! k 310598401) (list-push! k 607225278) (list-push! k 1426881987)
      (list-push! k 1925078388) (list-push! k -2132889090) (list-push! k -1680079193) (list-push! k -1046744716)
      (list-push! k -459576895) (list-push! k -272742522) (list-push! k 264347078) (list-push! k 604807628)
      (list-push! k 770255983) (list-push! k 1249150122) (list-push! k 1555081692) (list-push! k 1996064986)
      (list-push! k -1740746414) (list-push! k -1473132947) (list-push! k -1341970488) (list-push! k -1084653625)
      (list-push! k -958395405) (list-push! k -710438585) (list-push! k 113926993) (list-push! k 338241895)
      (list-push! k 666307205) (list-push! k 773529912) (list-push! k 1294757372) (list-push! k 1396182291)
      (list-push! k 1695183700) (list-push! k 1986661051) (list-push! k -2117940946) (list-push! k -1838011259)
      (list-push! k -1564481375) (list-push! k -1474664885) (list-push! k -1035236496) (list-push! k -949202525)
      (list-push! k -778901479) (list-push! k -694614492) (list-push! k -200395387) (list-push! k 275423344)
      (list-push! k 430227734) (list-push! k 506948616) (list-push! k 659060556) (list-push! k 883997877)
      (list-push! k 958139571) (list-push! k 1322822218) (list-push! k 1537002063) (list-push! k 1747873779)
      (list-push! k 1955562222) (list-push! k 2024104815) (list-push! k -2067236844) (list-push! k -1933114872)
      (list-push! k -1866530822) (list-push! k -1538233109) (list-push! k -1090935817) (list-push! k -965641998)
      k)))

(fn zeros ((n s32)) (list s32)
  (let (l (list-new s32)) (begin (fill l n) l)))
(fn fill ((l (list s32)) (n s32)) s32
  (if (i32.le_s n 0) 0 (begin (list-push! l 0) (fill l (i32.sub n 1)))))

(fn s0 ((x s32)) s32 (i32.xor (i32.xor (i32.rotr x 7) (i32.rotr x 18)) (i32.shr_u x 3)))
(fn s1 ((x s32)) s32 (i32.xor (i32.xor (i32.rotr x 17) (i32.rotr x 19)) (i32.shr_u x 10)))
(fn bs0 ((x s32)) s32 (i32.xor (i32.xor (i32.rotr x 2) (i32.rotr x 13)) (i32.rotr x 22)))
(fn bs1 ((x s32)) s32 (i32.xor (i32.xor (i32.rotr x 6) (i32.rotr x 11)) (i32.rotr x 25)))
(fn ch ((x s32) (y s32) (z s32)) s32 (i32.xor (i32.and x y) (i32.and (i32.xor x -1) z)))
(fn maj ((x s32) (y s32) (z s32)) s32 (i32.xor (i32.xor (i32.and x y) (i32.and x z)) (i32.and y z)))

; W[0..16) from the block, then W[16..64)
(fn sched ((w (list s32)) (blk (list s32)) (t s32)) s32
  (if (i32.ge_s t 64) 0
    (begin
      (list-set! w t
        (if (i32.lt_s t 16) (list-get blk t)
          (i32.add (i32.add (s1 (list-get w (i32.sub t 2))) (list-get w (i32.sub t 7)))
                   (i32.add (s0 (list-get w (i32.sub t 15))) (list-get w (i32.sub t 16))))))
      (sched w blk (i32.add t 1)))))

; the 64 rounds over v = a..h (a list of 8), in place
(fn rounds ((v (list s32)) (w (list s32)) (k (list s32)) (t s32)) s32
  (if (i32.ge_s t 64) 0
    (let (t1 (i32.add (i32.add (list-get v 7) (bs1 (list-get v 4)))
                      (i32.add (ch (list-get v 4) (list-get v 5) (list-get v 6))
                               (i32.add (list-get k t) (list-get w t)))))
      (let (t2 (i32.add (bs0 (list-get v 0)) (maj (list-get v 0) (list-get v 1) (list-get v 2))))
        (begin
          (list-set! v 7 (list-get v 6)) (list-set! v 6 (list-get v 5)) (list-set! v 5 (list-get v 4))
          (list-set! v 4 (i32.add (list-get v 3) t1))
          (list-set! v 3 (list-get v 2)) (list-set! v 2 (list-get v 1)) (list-set! v 1 (list-get v 0))
          (list-set! v 0 (i32.add t1 t2))
          (rounds v w k (i32.add t 1)))))))

(fn add-into ((h (list s32)) (v (list s32)) (i s32)) s32
  (if (i32.ge_s i 8) 0
    (begin (list-set! h i (i32.add (list-get h i) (list-get v i))) (add-into h v (i32.add i 1)))))
(fn copy8 ((dst (list s32)) (src (list s32)) (i s32)) s32
  (if (i32.ge_s i 8) 0 (begin (list-set! dst i (list-get src i)) (copy8 dst src (i32.add i 1)))))

(fn compress ((h (list s32)) (blk (list s32)) (w (list s32)) (v (list s32)) (k (list s32))) s32
  (begin (sched w blk 0) (copy8 v h 0) (rounds v w k 0) (add-into h v 0)))

(fn init-h ((h (list s32))) s32
  (begin (list-set! h 0 1779033703) (list-set! h 1 -1150833019) (list-set! h 2 1013904242) (list-set! h 3 -1521486534)
         (list-set! h 4 1359893119) (list-set! h 5 -1694144372) (list-set! h 6 528734635) (list-set! h 7 1541459225)))

; "abc" padded to one block: 0x61626380, zeros, length 24 bits
(fn abc-block () (list s32)
  (let (b (zeros 16)) (begin (list-set! b 0 1633837952) (list-set! b 15 24) b)))

(fn many ((h (list s32)) (blk (list s32)) (w (list s32)) (v (list s32)) (k (list s32)) (n s32)) s32
  (if (i32.le_s n 0) 0 (begin (compress h blk w v k) (many h blk w v k (i32.sub n 1)))))

(fn run ((n s32) (i s32)) s32
  (let (h (zeros 8))
    (let (blk (abc-block))
      (let (w (zeros 64))
        (let (v (zeros 8))
          (let (k (k-table))
            (begin (init-h h) (many h blk w v k n) (list-get h i))))))))

; sha256("abc") word 0 and 7: ba7816bf and f20015ad
(export (fn abc-w0 () s32 (run 1 0)))
(export (fn abc-w7 () s32 (run 1 7)))
(export (fn blocks-100k () s32 (run 100000 0)))
(export (fn blocks-1m () s32 (run 1000000 0)))
