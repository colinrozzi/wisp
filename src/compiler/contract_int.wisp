; A contract's unbounded integers, where they may not fit an s64 (contract_checks.rs, which
; appends these functions to a program that needs them). One is a list of 32-bit limbs in
; s64s, the lowest first, in two's complement: the last limb's top bit is the sign.

(fn contract-int--limb ((a list<s64>) (i s32)) s64
  (if (i32.lt_s i (list-len a)) (list-get a i)
    (if (i64.ge_u (list-get a (i32.sub (list-len a) 1)) 2147483648s64) 4294967295s64 0s64)))

(fn contract-int--of-s64 ((n s64)) list<s64>
  (list-push (list-push (list-new s64) (i64.and n 4294967295s64)) (i64.shr_u n 32s64)))

(fn contract-int--of-u64 ((n s64)) list<s64>
  (list-push (contract-int--of-s64 n) 0s64))

; The low 64 bits: a cast wraps.
(fn contract-int--to-s64 ((a list<s64>)) s64
  (i64.or (contract-int--limb a 0) (i64.shl (contract-int--limb a 1) 32s64)))

; Whether limb `x` after `out` only repeats its sign. Leaving it out keeps a sum as short
; as its value, however many steps made it.
(fn contract-int--redundant ((out list<s64>) (x s64)) s32
  (i64.eq x (contract-int--limb out (list-len out))))

; a + (b xor flip) + carry, from limb i of n.
(fn contract-int--sum ((a list<s64>) (b list<s64>) (flip s64) (n s32) (i s32) (carry s64) (out list<s64>)) list<s64>
  (if (i32.ge_s i n) out
    (let (x (i64.add carry (i64.add (contract-int--limb a i)
                                    (i64.xor (contract-int--limb b i) flip))))
      (let (low (i64.and x 4294967295s64))
        (if (if (i32.eq i (i32.sub n 1)) (contract-int--redundant out low) 0) out
          (contract-int--sum a b flip n (i32.add i 1) (i64.shr_u x 32s64) (list-push out low)))))))

(fn contract-int--limbs ((a list<s64>) (b list<s64>)) s32
  (i32.add 1 (if (i32.gt_s (list-len a) (list-len b)) (list-len a) (list-len b))))

(fn contract-int--add ((a list<s64>) (b list<s64>)) list<s64>
  (contract-int--sum a b 0s64 (contract-int--limbs a b) 0 0s64 (list-new s64)))

(fn contract-int--sub ((a list<s64>) (b list<s64>)) list<s64>
  (contract-int--sum a b 4294967295s64 (contract-int--limbs a b) 0 1s64 (list-new s64)))

; Limb k of a * b before carrying: the products' low halves (shift 0) or high (shift 32).
(fn contract-int--column ((a list<s64>) (b list<s64>) (k s32) (i s32) (shift s64) (sum s64)) s64
  (if (i32.gt_s i k) sum
    (contract-int--column a b k (i32.add i 1) shift
      (i64.add sum (i64.and 4294967295s64
        (i64.shr_u (i64.mul (contract-int--limb a i) (contract-int--limb b (i32.sub k i))) shift))))))

(fn contract-int--product ((a list<s64>) (b list<s64>) (n s32) (k s32) (carry s64) (out list<s64>)) list<s64>
  (if (i32.ge_s k n) out
    (let (x (i64.add carry (contract-int--column a b k 0 0s64 0s64)))
      (contract-int--product a b n (i32.add k 1)
        (i64.add (i64.shr_u x 32s64) (contract-int--column a b k 0 32s64 0s64))
        (list-push out (i64.and x 4294967295s64))))))

(fn contract-int--mul ((a list<s64>) (b list<s64>)) list<s64>
  (contract-int--product a b (i32.add (list-len a) (list-len b)) 0 0s64 (list-new s64)))

(fn contract-int--zero ((a list<s64>) (i s32)) s32
  (if (i32.ge_s i (list-len a)) 1
    (if (i64.eq (list-get a i) 0s64) (contract-int--zero a (i32.add i 1)) 0)))

; -1, 0 or 1, as a is less than, equal to or more than b.
(fn contract-int--compare ((a list<s64>) (b list<s64>)) s32
  (let (d (contract-int--sub a b))
    (if (i64.ne (contract-int--limb d (list-len d)) 0s64) -1
      (if (contract-int--zero d 0) 0 1))))

; As an index: -1, which is out of range, for what isn't an s32.
(fn contract-int--index ((n s64)) s32
  (if (i64.eq n (i64.extend_i32_s (i32.wrap_i64 n))) (i32.wrap_i64 n) -1))

(fn contract-int--wide-index ((a list<s64>)) s32
  (let (n (contract-int--to-s64 a))
    (if (i32.eq (contract-int--compare a (contract-int--of-s64 n)) 0) (contract-int--index n) -1)))
