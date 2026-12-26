; Exact integer values and safe Wasm arithmetic. Memory instructions are excluded.
(fn integer-type? ((name string)) s32
  (i32.or (string=? name "s32") (string=? name "s64")))
; The unsigned casts. Not in numeric-type?, which also says what declarations accept.
(fn unsigned-type? ((name string)) s32
  (i32.or (i32.or (string=? name "u8") (string=? name "u16"))
    (i32.or (string=? name "u32") (string=? name "u64"))))

(fn resolve-integer ((n s64) (expected string)) value
  (if (string=? expected "u8") (checked-byte n)
    (if (string=? expected "f64") (double (f64.convert_i64_s n))
      (if (string=? expected "f32") (single (f32.demote_f64 (f64.convert_i64_s n)))
        (resolve-integer-width n expected)))))

(fn checked-byte ((n s64)) value
  (if (i32.or (i64.lt_s n 0) (i64.gt_s n 255)) (failure "integer out of u8 range")
    (byte-value (i32.wrap_i64 n))))

(fn resolve-integer-width ((n s64) (expected string)) value
  (if (string=? expected "s64") (wide-integer n)
   (if (string=? expected "u64")
    (if (i64.lt_s n 0) (failure "integer out of u64 range") (u64-value n))
   (if (string=? expected "u32")
    (if (i32.or (i64.lt_s n 0) (i64.gt_s n 4294967295)) (failure "integer out of u32 range") (u32-value (i32.wrap_i64 n)))
   (if (string=? expected "u16")
    (if (i32.or (i64.lt_s n 0) (i64.gt_s n 65535)) (failure "integer out of u16 range") (u16-value (i32.wrap_i64 n)))
    (if (i32.or (i64.lt_s n -2147483648) (i64.gt_s n 2147483647))
      (failure "integer out of s32 range") (integer (i32.wrap_i64 n))))))))

; Quoted data is materialized with default types, never adopted at a later call.
(fn quote-value ((v value)) value
  (value-case v
    ((identifier name key home) (symbol name))
    ((integer-literal n) (resolve-integer n ""))
    ((sequence items) (quote-items items 0 (list-new value)))
    (else v)))

(fn quote-items ((items (list value)) (index s32) (out (list value))) value
  (if (i32.ge_s index (list-len items)) (sequence out)
    (let (v (quote-value (list-get items index)))
      (if (failed? v) v
        (quote-items items (i32.add index 1) (list-push out v))))))

(fn integer-conversion? ((name string)) s32
  (i32.or (integer-type? name)
    (i32.or (string=? name "i32.wrap_i64")
      (i32.or (string=? name "i64.extend_i32_s") (string=? name "i64.extend_i32_u")))))

(fn integer-primitive? ((name string)) s32
  (if (integer-conversion? name) 1
    (if (i32.ge_s (string-len name) 4)
      (let (prefix (substring name 0 4))
        (if (string=? prefix "i32.") (i32-primitive? name)
          (if (string=? prefix "i64.") (i64-primitive? name) 0))) 0)))

(fn integer-operand-type ((name string)) string
  (if (i32.or (string=? name "s64") (string=? name "i32.wrap_i64")) "s64"
    (if (integer-conversion? name) "s32"
      (if (i32.ge_s (string-len name) 4)
        (let (prefix (substring name 0 4))
          (if (string=? prefix "i64.") "s64"
            (if (string=? prefix "i32.") "s32" ""))) ""))))

(fn argument-type ((callee value) (index s32)) string
  (value-case callee
    ((typed-function params result body at)
      (if (i32.lt_s index (list-len params)) (symbol-name (field-type (list-get params index))) ""))
    ((checked-function target types result)
      (if (i32.lt_s index (list-len types)) (symbol-name (list-get types index)) ""))
    ((constructor name id case-name types)
      (if (i32.lt_s index (list-len types)) (symbol-name (list-get types index)) ""))
    ((builtin name) (numeric-operand-type name))
    (else "")))

(fn apply-integer-conversion ((name string) (v value)) value
  (value-case v
    ((integer n)
      (if (string=? name "i32.wrap_i64") (failure "expected s64 argument")
        (if (string=? name "s32") v
          (wide-integer (if (string=? name "i64.extend_i32_u") (i64.extend_i32_u n) (i64.extend_i32_s n))))))
    ((wide-integer n)
      (if (string=? name "s64") v
        (if (i32.or (string=? name "s32") (string=? name "i32.wrap_i64"))
          (integer (i32.wrap_i64 n)) (failure "expected s32 argument"))))
    (else (failure "expected integer argument"))))

(fn apply-integer-primitive ((name string) (args (list value))) value
  (if (integer-conversion? name)
    (if (i32.eq (list-len args) 1) (apply-integer-conversion name (list-get args 0))
      (failure "wrong number of arguments"))
    (if (i64-primitive? name) (apply-i64 name args) (apply-i32 name args))))

(fn wide-builtin-name ((name string)) string
  (if (string=? name "+") "i64.add"
    (if (string=? name "-") "i64.sub"
      (if (string=? name "*") "i64.mul"
        (if (string=? name "=") "i64.eq"
          (if (comparison? name) (integer-comparison-name name "i64") "i64.div_s"))))))

(fn comparison-suffix ((name string)) string
  (if (string=? name "<") ".lt"
    (if (string=? name ">") ".gt"
      (if (string=? name "<=") ".le" ".ge"))))
(fn integer-comparison-name ((name string) (prefix string)) string
  (string-append prefix (string-append (comparison-suffix name) "_s")))

(fn apply-integer-builtin ((name string) (left value) (right value)) value
  (value-case left
    ((integer a)
      (value-case right
        ((integer b) (numeric-op name a b))
        (else (mismatched-integers left right))))
    ((wide-integer a)
      (value-case right
        ((wide-integer b) (apply-i64-pair (wide-builtin-name name) a b))
        (else (mismatched-integers left right))))
    ((u64-value a)
      (value-case right
        ((u64-value b) (unsigned-op name a b 0 (i64.const -1)))
        (else (mismatched-integers left right))))
    ((u32-value a)
      (value-case right
        ((u32-value b) (unsigned-op name (i64.extend_i32_u a) (i64.extend_i32_u b) 1 (i64.const 4294967295)))
        (else (mismatched-integers left right))))
    ((u16-value a)
      (value-case right
        ((u16-value b) (unsigned-op name (i64.extend_i32_u a) (i64.extend_i32_u b) 2 (i64.const 65535)))
        (else (mismatched-integers left right))))
    ((byte-value a)
      (value-case right
        ((byte-value b) (unsigned-op name (i64.extend_i32_u a) (i64.extend_i32_u b) 3 (i64.const 255)))
        (else (mismatched-integers left right))))
    (else (failure "expected integer arguments"))))

(fn mismatched-integers ((left value) (right value)) value
  (failure (string-append "expected matching integer types, got "
    (string-append (operand-type-name left) (string-append " and " (string-append (operand-type-name right)
      (mismatch-advice (operand-type-name left) (operand-type-name right))))))))
; A byte has no literal suffix, and is usually meant as a number of the other type.
(fn mismatch-advice ((left string) (right string)) string
  (if (string=? left "u8") (byte-advice right)
    (if (string=? right "u8") (byte-advice left)
      "; give a literal the type, like 1000u64, or cast with (s64 x)")))
(fn byte-advice ((other string)) string
  (string-append "; cast the byte with ("
    (string-append (if (cast-type? other) other "s32") " x)")))
(fn operand-type-name ((v value)) string
  (value-case v
    ((u16-value n) "u16")
    (else (let (ty (value-type v)) (if (failed? ty) "a non-number" (show ty))))))

; Unsigned arithmetic, done in 64 bits on zero-extended operands. A result wraps
; to its width (MASK); KIND 0 is u64, 1 u32, 2 u16, 3 u8. Comparisons give s32 0/1.
(fn unsigned-op ((name string) (a s64) (b s64) (kind s32) (mask s64)) value
  (if (string=? name "=") (integer (i64.eq a b))
    (if (string=? name "<") (integer (i64.lt_u a b))
      (if (string=? name ">") (integer (i64.gt_u a b))
        (if (string=? name "<=") (integer (i64.le_u a b))
          (if (string=? name ">=") (integer (i64.ge_u a b))
            (if (i32.and (string=? name "/") (i64.eq b 0)) (failure "division by zero")
              (unsigned-value kind (i64.and mask
                (if (string=? name "+") (i64.add a b)
                  (if (string=? name "-") (i64.sub a b)
                    (if (string=? name "*") (i64.mul a b) (i64.div_u a b)))))))))))))

(fn unsigned-value ((kind s32) (n s64)) value
  (if (i32.eq kind 0) (u64-value n)
    (if (i32.eq kind 1) (u32-value (i32.wrap_i64 n))
      (if (i32.eq kind 2) (u16-value (i32.wrap_i64 n)) (byte-value (i32.wrap_i64 n))))))

; (u8 x), (u16 x), (u32 x), (u64 x): an integer keeps its low bits, as (s32 x) does;
; a float truncates toward zero and must fit.
(fn wrap-unsigned ((name string) (n s64)) value
  (if (string=? name "u64") (unsigned-value 0 n)
    (if (string=? name "u32") (unsigned-value 1 (i64.and n 4294967295))
      (if (string=? name "u16") (unsigned-value 2 (i64.and n 65535)) (unsigned-value 3 (i64.and n 255))))))
(fn float-to-unsigned ((name string) (n f64)) value
  (let (limit (if (string=? name "u64") 18446744073709551616.0
                (if (string=? name "u32") 4294967296.0 (if (string=? name "u16") 65536.0 256.0))))
    (if (i32.and (f64.gt n -1.0) (f64.lt n limit)) (wrap-unsigned name (i64.trunc_f64_u n))
      (failure "float-to-integer conversion out of range"))))
(fn unsigned-cast ((name string) (v value)) value
  (value-case v
    ((integer n) (wrap-unsigned name (i64.extend_i32_s n)))
    ((wide-integer n) (wrap-unsigned name n))
    ((byte-value n) (wrap-unsigned name (i64.extend_i32_u n)))
    ((u16-value n) (wrap-unsigned name (i64.extend_i32_u n)))
    ((u32-value n) (wrap-unsigned name (i64.extend_i32_u n)))
    ((u64-value n) (wrap-unsigned name n))
    ((single n) (float-to-unsigned name (f64.promote_f32 n)))
    ((double n) (float-to-unsigned name n))
    (else (failure "expected numeric argument"))))

(fn i64-primitive? ((name string)) s32
  (i32.or (string=? name "i64.const")
    (i32.or (i64-arithmetic? name) (i32.or (i64-bitwise? name) (i64-comparison? name)))))

(fn i64-arithmetic? ((name string)) s32
  (if (string=? name "i64.add") 1
    (if (string=? name "i64.sub") 1
      (if (string=? name "i64.mul") 1
        (if (string=? name "i64.div_s") 1
          (if (string=? name "i64.div_u") 1
            (if (string=? name "i64.rem_s") 1
              (if (string=? name "i64.rem_u") 1
                0))))))))

(fn i64-bitwise? ((name string)) s32
  (if (string=? name "i64.and") 1
    (if (string=? name "i64.or") 1
      (if (string=? name "i64.xor") 1
        (if (string=? name "i64.shl") 1
          (if (string=? name "i64.shr_s") 1
            (if (string=? name "i64.shr_u") 1
              (if (string=? name "i64.rotl") 1
                (if (string=? name "i64.rotr") 1
                  0)))))))))

(fn i64-comparison? ((name string)) s32
  (if (string=? name "i64.eq") 1
    (if (string=? name "i64.ne") 1
      (if (string=? name "i64.lt_s") 1
        (if (string=? name "i64.lt_u") 1
          (if (string=? name "i64.gt_s") 1
            (if (string=? name "i64.gt_u") 1
              (if (string=? name "i64.le_s") 1
                (if (string=? name "i64.le_u") 1
                  (if (string=? name "i64.ge_s") 1
                    (if (string=? name "i64.ge_u") 1
                      0)))))))))))

(fn apply-i64-pair ((name string) (a s64) (b s64)) value
  (if (string=? name "i64.add")
    (wide-integer (i64.add a b))
    (if (string=? name "i64.sub")
    (wide-integer (i64.sub a b))
    (if (string=? name "i64.mul")
    (wide-integer (i64.mul a b))
    (if (string=? name "i64.div_s")
    (if (i64.eq b 0) (failure "division by zero") (if (i32.and (i64.eq a -9223372036854775808) (i64.eq b -1)) (failure "division overflow") (wide-integer (i64.div_s a b))))
    (if (string=? name "i64.div_u")
    (if (i64.eq b 0) (failure "division by zero") (wide-integer (i64.div_u a b)))
    (if (string=? name "i64.rem_s")
    (if (i64.eq b 0) (failure "division by zero") (wide-integer (i64.rem_s a b)))
    (if (string=? name "i64.rem_u")
    (if (i64.eq b 0) (failure "division by zero") (wide-integer (i64.rem_u a b)))
    (apply-i64-group-1 name a b)))))))))

(fn apply-i64-group-1 ((name string) (a s64) (b s64)) value
  (if (string=? name "i64.and")
    (wide-integer (i64.and a b))
    (if (string=? name "i64.or")
    (wide-integer (i64.or a b))
    (if (string=? name "i64.xor")
    (wide-integer (i64.xor a b))
    (if (string=? name "i64.shl")
    (wide-integer (i64.shl a b))
    (if (string=? name "i64.shr_s")
    (wide-integer (i64.shr_s a b))
    (if (string=? name "i64.shr_u")
    (wide-integer (i64.shr_u a b))
    (if (string=? name "i64.rotl")
    (wide-integer (i64.rotl a b))
    (if (string=? name "i64.rotr")
    (wide-integer (i64.rotr a b))
    (apply-i64-group-2 name a b))))))))))

(fn apply-i64-group-2 ((name string) (a s64) (b s64)) value
  (if (string=? name "i64.eq")
    (integer (i64.eq a b))
    (if (string=? name "i64.ne")
    (integer (i64.ne a b))
    (if (string=? name "i64.lt_s")
    (integer (i64.lt_s a b))
    (if (string=? name "i64.lt_u")
    (integer (i64.lt_u a b))
    (if (string=? name "i64.gt_s")
    (integer (i64.gt_s a b))
    (if (string=? name "i64.gt_u")
    (integer (i64.gt_u a b))
    (if (string=? name "i64.le_s")
    (integer (i64.le_s a b))
    (if (string=? name "i64.le_u")
    (integer (i64.le_u a b))
    (if (string=? name "i64.ge_s")
    (integer (i64.ge_s a b))
    (if (string=? name "i64.ge_u")
    (integer (i64.ge_u a b))
    (failure "unknown i64 primitive"))))))))))))

(fn apply-i64 ((name string) (args (list value))) value
  (if (i32.ne (list-len args) (if (string=? name "i64.const") 1 2))
    (failure "wrong number of arguments")
    (value-case (list-get args 0)
      ((wide-integer a)
        (if (string=? name "i64.const") (wide-integer a)
          (value-case (list-get args 1)
            ((wide-integer b) (apply-i64-pair name a b))
            (else (failure "expected s64 arguments")))))
      (else (failure "expected s64 arguments")))))
