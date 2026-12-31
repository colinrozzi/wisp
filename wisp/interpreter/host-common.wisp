; Helpers the host wrappers share: argument shapes, and the CGRF tuples they send.
; Included by rpc.wisp, and by a compiled package that calls these (wisp-compiler).

(fn string-arg? ((v value)) s32 (value-case v ((text s) 1) (else 0)))
; Shared shapes: (string, message) -> Tuple(String, list<u8>); a single string
; arg marshals bare (accepted by every host's parser, required by some).
(fn str-bytes-tuple ((a value) (b value)) any
  (marshal (sequence (list-push (list-push (list-new value) a) (str-to-bytes b)))))
; Argument shapes the wrappers check, and the CGRF tuple of string arguments.
(fn all-strings? ((args (list value)) (i s32)) s32
  (if (i32.ge_s i (list-len args)) 1
    (if (string-arg? (list-get args i)) (all-strings? args (i32.add i (i32.const 1))) 0)))
(fn arg-tuple ((args (list value))) any (marshal (sequence args)))
(fn one-str? ((args (list value))) s32 (if (i32.eq (list-len args) 1) (string-arg? (list-get args 0)) 0))
