; std/unsigned.wisp — std/num.wisp for u8, u16, u32, u64, and `=` for bool.
;
; Includes num.wisp, so this one is enough:
;
;   (include "std/unsigned.wisp")
;
; Arithmetic wraps at the type's own width. Apart from num.wisp because the Wisp
; interpreter loads that one too, and has no instances for these types.

(include "num.wisp")

(instance (Add u8) (fn + ((a : u8) (b : u8)) : u8 (u8 (i32.add a b))))
(instance (Add u16) (fn + ((a : u16) (b : u16)) : u16 (u16 (i32.add a b))))
(instance (Add u32) (fn + ((a : u32) (b : u32)) : u32 (i32.add a b)))
(instance (Add u64) (fn + ((a : u64) (b : u64)) : u64 (i64.add a b)))

(instance (Sub u8) (fn - ((a : u8) (b : u8)) : u8 (u8 (i32.sub a b))))
(instance (Sub u16) (fn - ((a : u16) (b : u16)) : u16 (u16 (i32.sub a b))))
(instance (Sub u32) (fn - ((a : u32) (b : u32)) : u32 (i32.sub a b)))
(instance (Sub u64) (fn - ((a : u64) (b : u64)) : u64 (i64.sub a b)))

(instance (Mul u8) (fn * ((a : u8) (b : u8)) : u8 (u8 (i32.mul a b))))
(instance (Mul u16) (fn * ((a : u16) (b : u16)) : u16 (u16 (i32.mul a b))))
(instance (Mul u32) (fn * ((a : u32) (b : u32)) : u32 (i32.mul a b)))
(instance (Mul u64) (fn * ((a : u64) (b : u64)) : u64 (i64.mul a b)))

(instance (Div u8) (fn / ((a : u8) (b : u8)) : u8 (u8 (i32.div_u a b))))
(instance (Div u16) (fn / ((a : u16) (b : u16)) : u16 (u16 (i32.div_u a b))))
(instance (Div u32) (fn / ((a : u32) (b : u32)) : u32 (i32.div_u a b)))
(instance (Div u64) (fn / ((a : u64) (b : u64)) : u64 (i64.div_u a b)))

(instance (Ord u8)
  (fn < ((a : u8) (b : u8)) : s32 (i32.lt_u a b))
  (fn > ((a : u8) (b : u8)) : s32 (i32.gt_u a b)))
(instance (Ord u16)
  (fn < ((a : u16) (b : u16)) : s32 (i32.lt_u a b))
  (fn > ((a : u16) (b : u16)) : s32 (i32.gt_u a b)))
(instance (Ord u32)
  (fn < ((a : u32) (b : u32)) : s32 (i32.lt_u a b))
  (fn > ((a : u32) (b : u32)) : s32 (i32.gt_u a b)))
(instance (Ord u64)
  (fn < ((a : u64) (b : u64)) : s32 (i64.lt_u a b))
  (fn > ((a : u64) (b : u64)) : s32 (i64.gt_u a b)))

(instance (Eq u8) (fn = ((a : u8) (b : u8)) : s32 (i32.eq a b)))
(instance (Eq u16) (fn = ((a : u16) (b : u16)) : s32 (i32.eq a b)))
(instance (Eq u32) (fn = ((a : u32) (b : u32)) : s32 (i32.eq a b)))
(instance (Eq u64) (fn = ((a : u64) (b : u64)) : s32 (i64.eq a b)))
(instance (Eq bool) (fn = ((a : bool) (b : bool)) : s32 (i32.eq a b)))

(instance (Zero u8) (fn zero () : u8 (u8 0)))
(instance (Zero u16) (fn zero () : u16 (u16 0)))
(instance (Zero u32) (fn zero () : u32 (u32 0)))
(instance (Zero u64) (fn zero () : u64 (u64 0)))

(instance (One u8) (fn one () : u8 (u8 1)))
(instance (One u16) (fn one () : u16 (u16 1)))
(instance (One u32) (fn one () : u32 (u32 1)))
(instance (One u64) (fn one () : u64 (u64 1)))
