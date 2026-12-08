; Helpers the host wrappers share (string arguments, a (path, bytes) tuple).
; Included by rpc.wisp, and by a compiled package that calls these (wisp_emit).

(fn string-arg? ((v value)) s32 (value-case v ((text s) 1) (else 0)))
; Shared shapes: (string, message) -> Tuple(String, list<u8>); a single string
; arg marshals bare (accepted by every host's parser, required by some).
(fn str-bytes-tuple ((a value) (b value)) any
  (marshal (sequence (list-push (list-push (list-new value) a) (str-to-bytes b)))))
