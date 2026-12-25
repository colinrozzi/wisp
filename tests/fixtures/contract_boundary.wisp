; One export per contract type, as a compiled contract-out boundary takes it
; (docs/changes/WISP-COMPILER.md, "What it carries" and lux's point 4): Granite's
; generated glue decodes the CGRF argument by the declared type before any Wisp
; code runs. tests/contract_boundary.rs feeds each one wrong-typed and malformed
; CGRF.
(record point (x s32) (y s32))
(export (fn s32-id ((v s32)) s32 v))
(export (fn s64-id ((v s64)) s64 v))
(export (fn f64-id ((v f64)) f64 v))
(export (fn bool-id ((v bool)) bool v))
(export (fn string-id ((v string)) string v))
(export (fn bytes-id ((v (list u8))) (list u8) v))
(export (fn strings-id ((v (list string))) (list string) v))
(export (fn option-id ((v (option string))) (option string) v))
(export (fn result-id ((v (result s32 string))) (result s32 string) v))
(export (fn tuple-id ((v (tuple s32 string))) (tuple s32 string) v))
(export (fn point-y ((v point)) s32 (point.y v)))
(export (fn lls-id ((v (list (list string)))) (list (list string)) v))
(export (fn u64-id ((v u64)) u64 v))
(export (fn u16s-id ((v (list u16))) (list u16) v))
(export (fn bools-id ((v (list bool))) (list bool) v))
; A recursive variant, with a payload of each width, several to a case, and names
; that differ only in punctuation.
(variant tree (leaf) (wide u64) (pair string f32) (node (list tree)) (maybe (option tree)) (other odd?))
(variant odd? (yes s32))
(variant odd! (no string))
(export (fn tree-id ((v tree)) tree v))
(export (fn odd-id ((v odd!)) odd! v))
; Several parameters: the root is a tuple of the arguments.
(export (fn two-list ((b s32) (xs (list s32))) s32 (i32.add (i32.mul b 100) (list-len xs))))
(export (fn mix-id ((n s32) (name string) (tags (list string)) (o (option string)) (big s64) (x f64))
  (tuple s32 string (list string) (option string) s64 f64)
  (tuple n name tags o big x)))
