; marshal.wisp — convert an interpreter `value` to a Pack dynamic `any` (CGRF).
;
; One recursive, tag-directed, TOTAL map: each interpreter type has exactly one
; Pack type. No coercion and no target type here: the value's own type decides its
; encoding. `call` gives a plain list its callee's type first (call-lists.wisp).
;
; Built entirely in Wisp over the `any` byte-view primitives (heap-alloc,
; any-from-addr, string-addr) + raw stores — no per-type compiler support.
;
; CGRF is a flat node graph: a 16-byte header then N self-describing nodes, each
; [kind:1][flags:1][reserved:2][payload_len:4][payload]. Compound nodes reference
; children by node index. We emit children first (depth-first), then the
; container, tracking the write cursor and next index in two globals.
;
; `any` blob layout: [len:u32][cgrf]. cgrf header @ blob+4, first node @ blob+20.

(global $enc-cur s32 mut 0)   ; next node write address (absolute)
(global $enc-idx s32 mut 0)   ; next node index
(global $tag-end s32 mut 0)   ; address just past the value-type tag read-type-tag parsed

; Recursive byte copy (CGRF has no aligned guarantees; memory.copy isn't exposed).
(fn blit ((dst s32) (src s32) (n s32)) s32
  (if (i32.eq n (i32.const 0)) (i32.const 0)
    (begin
      (i32.store8 dst (i32.load8_u src))
      (blit (i32.add dst (i32.const 1)) (i32.add src (i32.const 1)) (i32.sub n (i32.const 1))))))

; Write a run of s32 child indices from a list, starting at addr.
(fn write-indices ((addr s32) (idxs (list s32)) (i s32)) s32
  (if (i32.ge_s i (list-len idxs)) (i32.const 0)
    (begin
      (i32.store (i32.add addr (i32.mul i (i32.const 4))) (list-get idxs i))
      (write-indices addr idxs (i32.add i (i32.const 1))))))

; Reserve the next node index and advance the cursor past a node whose header +
; payload occupy `total` bytes. Returns the node's index.
(fn take-node ((total s32)) s32
  (let (idx (global.get $enc-idx))
    (begin
      (global.set $enc-cur (i32.add (global.get $enc-cur) total))
      (global.set $enc-idx (i32.add idx (i32.const 1)))
      idx)))

; Emit a scalar node (kind, payload-len) whose payload the caller has NOT written
; yet; returns (cursor-before). The caller writes the payload at cur+8.
(fn emit-scalar-header ((kind s32) (payload-len s32)) s32
  (let (cur (global.get $enc-cur))
    (begin
      (i32.store cur kind)                                   ; kind, flags=0, reserved=0
      (i32.store (i32.add cur (i32.const 4)) payload-len)    ; payload_len
      cur)))

; CGRF type-tag byte for a SCALAR type descriptor (a symbol); 0 = not a scalar
; (compound types are handled by write-type-tag). Mirrors type-of-tag.
(fn tag-of-type ((ty value)) s32
  (let (name (symbol-name ty))
    (if (string=? name "bool") (i32.const 1)
      (if (string=? name "s32") (i32.const 2)
        (if (string=? name "s64") (i32.const 3)
          (if (string=? name "f32") (i32.const 4)
            (if (string=? name "f64") (i32.const 5)
              (if (string=? name "string") (i32.const 6)
                (if (string=? name "u8") (i32.const 12)
                  (if (string=? name "u16") (i32.const 13)
                    (if (string=? name "u32") (i32.const 14)
                      (if (string=? name "u64") (i32.const 15)
                        (if (string=? name "s8") (i32.const 16)
                          (if (string=? name "s16") (i32.const 17)
                            (if (string=? name "char") (i32.const 18)
                              (if (string=? name "flags") (i32.const 19) (i32.const 0)))))))))))))))))

; Inverse: a SCALAR value-type tag byte -> its type descriptor symbol (every
; pack-abi scalar TYPE_*; compound tags are handled by read-type-tag).
(fn type-of-tag ((tag s32)) value
  (if (i32.eq tag (i32.const 1)) (symbol "bool")
    (if (i32.eq tag (i32.const 2)) (symbol "s32")
      (if (i32.eq tag (i32.const 3)) (symbol "s64")
        (if (i32.eq tag (i32.const 4)) (symbol "f32")
          (if (i32.eq tag (i32.const 5)) (symbol "f64")
            (if (i32.eq tag (i32.const 6)) (symbol "string")
              (if (i32.eq tag (i32.const 12)) (symbol "u8")
                (if (i32.eq tag (i32.const 13)) (symbol "u16")
                  (if (i32.eq tag (i32.const 14)) (symbol "u32")
                    (if (i32.eq tag (i32.const 15)) (symbol "u64")
                      (if (i32.eq tag (i32.const 16)) (symbol "s8")
                        (if (i32.eq tag (i32.const 17)) (symbol "s16")
                          (if (i32.eq tag (i32.const 18)) (symbol "char")
                            (if (i32.eq tag (i32.const 19)) (symbol "flags")
                              (symbol "unknown"))))))))))))))))

; Type descriptors matching the interpreter's own (collections.wisp).
(fn mk-option-type ((inner value)) value
  (sequence (list-push (list-push (list-new value) (symbol "option")) inner)))
(fn mk-result-type ((ok value) (err value)) value
  (sequence (list-push (list-push (list-push (list-new value) (symbol "result")) ok) err)))

; Write a CGRF value-type tag for descriptor `ty` at addr (mirrors pack-abi
; encode_value_type); return the address just past it. Inverse of read-type-tag.
; Variable-length — a nested ok/err/element type recurses.
(fn write-tuple-elems ((addr s32) (parts (list value)) (i s32)) s32
  (if (i32.ge_s i (list-len parts)) addr
    (write-tuple-elems (write-type-tag addr (list-get parts i)) parts (i32.add i (i32.const 1)))))
(fn write-tag1 ((addr s32) (byte s32)) s32   ; write one tag byte, return addr+1
  (begin (i32.store8 addr byte) (i32.add addr (i32.const 1))))
(fn write-type-tag ((addr s32) (ty value)) s32
  (if (symbol? ty)
    (let (scalar (tag-of-type ty))
      (if (i32.ne scalar (i32.const 0))
        (write-tag1 addr scalar)                         ; scalar: one byte
        ; a named record/variant type -> RECORD(9) + namelen:u32 + name bytes
        (let (sp (string-addr (symbol-name ty)))
          (let (nlen (i32.load sp))
            (begin
              (i32.store8 addr (i32.const 9))
              (i32.store (i32.add addr (i32.const 1)) nlen)
              (blit (i32.add addr (i32.const 5)) (i32.add sp (i32.const 4)) nlen)
              (i32.add addr (i32.add (i32.const 5) nlen)))))))
    (let (parts (items-of ty))
      (let (head (symbol-name (list-get parts 0)))
        (if (string=? head "list")   (write-type-tag (write-tag1 addr (i32.const 7)) (list-get parts 1))
          (if (string=? head "option") (write-type-tag (write-tag1 addr (i32.const 10)) (list-get parts 1))
            (if (string=? head "set")  (write-type-tag (write-tag1 addr (i32.const 23)) (list-get parts 1))
              (if (string=? head "result")
                (write-type-tag (write-type-tag (write-tag1 addr (i32.const 20)) (list-get parts 1)) (list-get parts 2))
                (if (string=? head "map")
                  (write-type-tag (write-type-tag (write-tag1 addr (i32.const 22)) (list-get parts 1)) (list-get parts 2))
                  (if (string=? head "tuple")
                    (begin
                      (i32.store8 addr (i32.const 11))
                      (i32.store (i32.add addr (i32.const 1)) (i32.sub (list-len parts) (i32.const 1)))
                      (write-tuple-elems (i32.add addr (i32.const 5)) parts 1))
                    (write-tag1 addr (i32.const 0))))))))))))   ; unknown -> placeholder scalar

; Emit a Tuple node (0x0B) given already-emitted child indices; return its index.
(fn enc-tuple-node ((child-idxs (list s32))) s32
  (let (count (list-len child-idxs))
    (let (cur (global.get $enc-cur))
      (begin
        (i32.store cur (i32.const 11))
        (i32.store (i32.add cur (i32.const 4)) (i32.add (i32.const 4) (i32.mul count (i32.const 4))))
        (i32.store (i32.add cur (i32.const 8)) count)
        (write-indices (i32.add cur (i32.const 12)) child-idxs 0)
        (take-node (i32.add (i32.const 12) (i32.mul count (i32.const 4))))))))

; Emit an Option node (0x0A). payload: [inner-tag:u8][presence:u8][child:u32?].
; Emit an Option node (0x0A). payload: [inner-type-tag][presence:u8][child:u32?].
; The inner type tag is variable-length (write-type-tag), so sizes are computed.
(fn enc-option ((inner value) (fields (list value))) s32
  (if (i32.eq (list-len fields) 0)
    (let (cur (global.get $enc-cur))
      (let (e (write-type-tag (i32.add cur (i32.const 8)) inner))   ; e = past the type tag
        (begin
          (i32.store8 e (i32.const 0))                              ; presence=0
          (i32.store cur (i32.const 10))
          (i32.store (i32.add cur (i32.const 4)) (i32.sub (i32.add e (i32.const 1)) (i32.add cur (i32.const 8))))
          (take-node (i32.sub (i32.add e (i32.const 1)) cur)))))
    (let (child (enc-value (list-get fields 0)))
      (let (cur (global.get $enc-cur))
        (let (e (write-type-tag (i32.add cur (i32.const 8)) inner))
          (begin
            (i32.store8 e (i32.const 1))                            ; presence=1
            (i32.store (i32.add e (i32.const 1)) child)             ; child index
            (i32.store cur (i32.const 10))
            (i32.store (i32.add cur (i32.const 4)) (i32.sub (i32.add e (i32.const 5)) (i32.add cur (i32.const 8))))
            (take-node (i32.sub (i32.add e (i32.const 5)) cur))))))))

; Emit a Result node (0x14). payload: [ok-tag][err-tag][tag:u32][has:u8][child:u32].
(fn enc-result ((ok value) (err value) (is-err s32) (fields (list value))) s32
  (let (child (enc-value (list-get fields 0)))
    (let (cur (global.get $enc-cur))
      (let (e (write-type-tag (write-type-tag (i32.add cur (i32.const 8)) ok) err))  ; e = past both tags
        (begin
          (i32.store e is-err)                                      ; tag:u32
          (i32.store8 (i32.add e (i32.const 4)) (i32.const 1))      ; has_payload
          (i32.store (i32.add e (i32.const 5)) child)               ; child:u32
          (i32.store cur (i32.const 20))
          (i32.store (i32.add cur (i32.const 4)) (i32.sub (i32.add e (i32.const 9)) (i32.add cur (i32.const 8))))
          (take-node (i32.sub (i32.add e (i32.const 9)) cur)))))))

; list<u8> and the other fixed-width elements (numbers, bools) -> Array node (0x15):
; [elem-tag:u8][count:u32][contiguous elements]. Pack refuses a List node of these.
;
; The bytes an element with type tag TAG takes there; 0 if it isn't fixed-width.
(fn array-width ((tag s32)) s32
  (if (i32.or (i32.eq tag 1) (i32.or (i32.eq tag 12) (i32.eq tag 16))) 1        ; bool u8 s8
    (if (i32.or (i32.eq tag 13) (i32.eq tag 17)) 2                              ; u16 s16
      (if (i32.or (i32.or (i32.eq tag 2) (i32.eq tag 4)) (i32.or (i32.eq tag 14) (i32.eq tag 18))) 4   ; s32 f32 u32 char
        (if (i32.or (i32.or (i32.eq tag 3) (i32.eq tag 5)) (i32.or (i32.eq tag 15) (i32.eq tag 19))) 8 ; s64 f64 u64 flags
          0)))))
(fn store-bits ((addr s32) (width s32) (n s32)) s32
  (begin
    (if (i32.eq width 1) (begin (i32.store8 addr n) 0)
      (if (i32.eq width 2) (begin (i32.store16 addr n) 0)
        (if (i32.eq width 4) (begin (i32.store addr n) 0) (begin (i64.store addr (i64.extend_i32_s n)) 0))))
    0))
(fn store-wide ((addr s32) (width s32) (n s64)) s32
  (if (i32.eq width 8) (begin (i64.store addr n) 0) (store-bits addr width (i32.wrap_i64 n))))
(fn store-element ((addr s32) (width s32) (v value)) s32
  (value-case v
    ((integer n) (store-bits addr width n))
    ((byte-value n) (store-bits addr width n))
    ((boolean b) (store-bits addr width b))
    ((u16-value n) (store-bits addr width n))
    ((u32-value n) (store-bits addr width n))
    ((wide-integer n) (store-wide addr width n))
    ((u64-value n) (store-wide addr width n))
    ((single f) (if (i32.eq width 4) (begin (f32.store addr f) 0) (store-bits addr width 0)))
    ((double d) (if (i32.eq width 8) (begin (f64.store addr d) 0) (store-bits addr width 0)))
    (else (store-bits addr width 0))))
(fn write-elements ((addr s32) (width s32) (items (list value)) (i s32)) s32
  (if (i32.ge_s i (list-len items)) (i32.const 0)
    (begin
      (store-element (i32.add addr (i32.mul i width)) width (list-get items i))
      (write-elements addr width items (i32.add i (i32.const 1))))))
(fn enc-array ((tag s32) (items (list value))) s32
  (let (count (list-len items))
    (let (size (i32.mul count (array-width tag)))
      (let (cur (global.get $enc-cur))
        (begin
          (i32.store cur (i32.const 21))                                 ; kind=Array 0x15
          (i32.store (i32.add cur (i32.const 4)) (i32.add (i32.const 5) size)) ; payload_len
          (i32.store8 (i32.add cur (i32.const 8)) tag)
          (i32.store (i32.add cur (i32.const 9)) count)
          (write-elements (i32.add cur (i32.const 13)) (array-width tag) items 0)
          (take-node (i32.add (i32.const 13) size)))))))

; Packed bytes -> the same Array node, its data copied in one block.
(fn enc-array-u8-bytes ((b string)) s32
  (let (count (bytes-len b))
    (let (cur (global.get $enc-cur))
      (begin
        (i32.store cur (i32.const 21))                                 ; kind=Array 0x15
        (i32.store (i32.add cur (i32.const 4)) (i32.add (i32.const 5) count)) ; payload_len
        (i32.store8 (i32.add cur (i32.const 8)) (i32.const 12))        ; elem tag = u8
        (i32.store (i32.add cur (i32.const 9)) count)
        (blit (i32.add cur (i32.const 13)) (i32.add (string-addr b) (i32.const 4)) count)
        (take-node (i32.add (i32.const 13) count))))))
; N bytes at ADDR as a new packed buffer.
(fn bytes-of-region ((addr s32) (n s32)) string
  (let (buf (heap-alloc (i32.add n (i32.const 4))))
    (begin
      (i32.store buf n)
      (blit (i32.add buf (i32.const 4)) addr n)
      (let (s (string-from-addr buf)) (begin (heap-free buf) s)))))

; Non-fixed-element list (string/compound) -> List node (0x07):
; [elem-type-tag (variable)][count:u32][child-indices]. Children emitted first.
(fn enc-list-node ((elem value) (items (list value))) s32
  (let (child-idxs (enc-children items 0 (list-new s32)))
    (let (cur (global.get $enc-cur))
      (let (e (write-type-tag (i32.add cur (i32.const 8)) elem))
        (let (count (list-len child-idxs))
          (begin
            (i32.store e count)                                     ; count:u32
            (write-indices (i32.add e (i32.const 4)) child-idxs 0)  ; child indices
            (i32.store cur (i32.const 7))                           ; kind LIST
            (i32.store (i32.add cur (i32.const 4)) (i32.sub (i32.add e (i32.add (i32.const 4) (i32.mul count (i32.const 4)))) (i32.add cur (i32.const 8))))
            (take-node (i32.sub (i32.add e (i32.add (i32.const 4) (i32.mul count (i32.const 4)))) cur))))))))

; Encode `v` into the buffer at the global cursor; return its node index.
(fn enc-value ((v value)) s32
  (value-case v
    ((boolean b)
      (let (cur (emit-scalar-header (i32.const 1) (i32.const 1)))   ; CGRF Bool, 1-byte payload
        (begin (i32.store8 (i32.add cur (i32.const 8)) b) (take-node (i32.const 9)))))
    ((byte-value b)
      (let (cur (emit-scalar-header (i32.const 12) (i32.const 1)))   ; CGRF U8 = 0x0C
        (begin (i32.store8 (i32.add cur (i32.const 8)) b) (take-node (i32.const 9)))))
    ((integer n)
      (let (cur (emit-scalar-header (i32.const 2) (i32.const 4)))
        (begin (i32.store (i32.add cur (i32.const 8)) n) (take-node (i32.const 12)))))
    ((wide-integer n)
      (let (cur (emit-scalar-header (i32.const 3) (i32.const 8)))
        (begin (i64.store (i32.add cur (i32.const 8)) n) (take-node (i32.const 16)))))
    ((u64-value n)
      (let (cur (emit-scalar-header (i32.const 15) (i32.const 8)))   ; CGRF U64 = 0x0F
        (begin (i64.store (i32.add cur (i32.const 8)) n) (take-node (i32.const 16)))))
    ((u32-value n)
      (let (cur (emit-scalar-header (i32.const 14) (i32.const 4)))   ; CGRF U32 = 0x0E
        (begin (i32.store (i32.add cur (i32.const 8)) n) (take-node (i32.const 12)))))
    ((u16-value n)
      (let (cur (emit-scalar-header (i32.const 13) (i32.const 2)))   ; CGRF U16 = 0x0D
        (begin (i32.store16 (i32.add cur (i32.const 8)) n) (take-node (i32.const 10)))))
    ((single f)
      (let (cur (emit-scalar-header (i32.const 4) (i32.const 4)))
        (begin (f32.store (i32.add cur (i32.const 8)) f) (take-node (i32.const 12)))))
    ((double d)
      (let (cur (emit-scalar-header (i32.const 5) (i32.const 8)))
        (begin (f64.store (i32.add cur (i32.const 8)) d) (take-node (i32.const 16)))))
    ((text s)
      (let (sp (string-addr s))
        (let (slen (i32.load sp))
          (let (cur (emit-scalar-header (i32.const 6) (i32.add (i32.const 4) slen)))
            (begin
              (i32.store (i32.add cur (i32.const 8)) slen)                 ; string length
              (blit (i32.add cur (i32.const 12)) (i32.add sp (i32.const 4)) slen)
              (take-node (i32.add (i32.const 12) slen)))))))
    ; A heterogeneous s-expression marshals to a positional Tuple.
    ((sequence items)
      (enc-tuple-node (enc-children items 0 (list-new s32))))
    ; Homogeneous list: fixed-width elements -> the packed Array node; every other type
    ; (string, nested) -> a List node, whose element type-tag write-type-tag encodes.
    ((typed-list element items)
      (let (tag (tag-of-type element))
        (if (array-width tag) (enc-array tag items) (enc-list-node element items))))
    ((bytes b) (enc-array-u8-bytes b))
    ; Typed compound values: tuple -> Tuple, some/none -> Option, ok/err -> Result.
    ; `ty` is the type descriptor; its inner/ok/err types (possibly compound) are
    ; written by write-type-tag.
    ((compound ty case fields)
      (if (string=? case "tuple") (enc-tuple-node (enc-children fields 0 (list-new s32)))
        (if (string=? case "some") (enc-option (list-get (items-of ty) 1) fields)
          (if (string=? case "none") (enc-option (list-get (items-of ty) 1) fields)
            (if (string=? case "ok")
              (enc-result (list-get (items-of ty) 1) (list-get (items-of ty) 2) (i32.const 0) fields)
              (if (string=? case "err")
                (enc-result (list-get (items-of ty) 1) (list-get (items-of ty) 2) (i32.const 1) fields)
                (enc-tuple-node (list-new s32))))))))      ; records/variants: later
    ; A nominal record/variant aggregate. Records emit a Record node, reading
    ; field names from the $types schema. (Variants are the next increment.)
    ((aggregate name id case-name fields)
      (let (nt (list-get (global.get $types) id))
        (if (named-type.variant? nt)
          (enc-open-variant name case-name (variant-tag (named-type.schema nt) case-name 0) fields)
          (enc-record name (schema-field-names (named-type.schema nt) 0 (list-new value)) fields))))
    ; A foreign variant carries its own identity (name, case, tag) inline.
    ((open-variant tn cn tag fields) (enc-open-variant tn cn tag fields))
    ; A vector marshals as a list from (list ...) does; a map as its (k v) pairs.
    ((vector-value items) (enc-tuple-node (enc-children items 0 (list-new s32))))
    ((map-value t) (enc-value (map-pairs t)))
    (else
      ; Unmarshalable (closures, etc.): emit an empty tuple as a placeholder.
      (let (cur (global.get $enc-cur))
        (begin
          (i32.store cur (i32.const 11))
          (i32.store (i32.add cur (i32.const 4)) (i32.const 4))
          (i32.store (i32.add cur (i32.const 8)) (i32.const 0))
          (take-node (i32.const 12)))))))

; Encode each item in order (children must precede their container), collecting
; node indices.
(fn enc-children ((items (list value)) (i s32) (acc (list s32))) (list s32)
  (if (i32.ge_s i (list-len items)) acc
    (enc-children items (i32.add i (i32.const 1)) (list-push acc (enc-value (list-get items i))))))

; One encode buffer, reused by every marshal; finish-blob copies the encoded blob
; out of it (any-from-addr copies), so each marshal returns its own `any`.
(global $marshal-buf s32 mut 0)
(global $marshal-cap s32 mut 0)

; The shared buffer, grown first if NEED bytes (len prefix + header + nodes) do not
; fit. Growing replaces it and frees the old one (the first time the old buffer
; is 0, which heap-free ignores).
(fn marshal-buffer ((need s32)) s32
  (begin
    (if (i32.gt_s need (global.get $marshal-cap))
      (let (cap (if (i32.gt_s need 16388) need 16388))
        (begin
          (heap-free (global.get $marshal-buf))
          (global.set $marshal-buf (heap-alloc cap))
          (global.set $marshal-cap cap)
          0))
      0)
    (global.get $marshal-buf)))

; Write the header and len prefix once the nodes are in buf; return the blob.
(fn finish-blob ((buf s32) (root s32)) any
  (let (cgrf-len (i32.sub (global.get $enc-cur) (i32.add buf (i32.const 4))))
    (begin
      (i32.store (i32.add buf (i32.const 4)) (i32.const 1179797315)) ; magic "CGRF"
      (i32.store (i32.add buf (i32.const 8)) (i32.const 3))          ; version=3, flags=0
      (i32.store (i32.add buf (i32.const 12)) (global.get $enc-idx)) ; node_count
      (i32.store (i32.add buf (i32.const 16)) root)                  ; root_index
      (i32.store buf cgrf-len)                                       ; len prefix
      (any-from-addr buf))))

(fn start-blob ((need s32)) s32
  (let (buf (marshal-buffer (i32.add (i32.const 20) need)))
    (begin
      (global.set $enc-cur (i32.add buf (i32.const 20)))   ; past len prefix(4) + header(16)
      (global.set $enc-idx (i32.const 0))
      buf)))

(fn marshal ((v value)) any
  (let (buf (start-blob (enc-bound v)))
    (finish-blob buf (enc-value v))))

; Marshal a record directly from (type-name, field-name symbols, field values)
; without needing the type registered in $types — the way to send a foreign
; record as a host-call argument (e.g. http-request). Field values are ordinary
; interp values (strings, lists, options, ...); nested records would recurse via
; their own aggregate/marshal-record, but typical args (empty lists, none) don't.
(fn marshal-record ((name string) (fnames (list value)) (fields (list value))) any
  (let (buf (start-blob (record-bound name (names-bound fnames 0 0) fields)))
    (finish-blob buf (enc-record name fnames fields))))

; --- size bound -------------------------------------------------------------
; An upper bound on the bytes enc-value writes for a value, mirroring it node by
; node, so the shared buffer is grown before encoding instead of overrun.
(fn pstring-len ((s string)) s32 (i32.load (string-addr s)))
(fn sum-bounds ((items (list value)) (i s32) (acc s32)) s32
  (if (if (heap-short? (i64.extend_i32_u acc)) 1 (i32.ge_s i (list-len items))) acc
    (sum-bounds items (i32.add i (i32.const 1)) (i32.add acc (enc-bound (list-get items i))))))
; Can a host call's ARGS be written out within the memory limit? Asked before the call, which
; would otherwise get what was written of them.
(fn args-fit? ((args (list value))) s32
  (i32.eq (heap-short? (i64.extend_i32_u (sum-bounds args 0 0))) 0))
; Children plus a container of HEAD bytes and one index for each child.
(fn children-bound ((head s32) (items (list value))) s32
  (i32.add head (i32.add (i32.mul (i32.const 4) (list-len items)) (sum-bounds items 0 0))))
(fn tags-bound ((parts (list value)) (i s32) (acc s32)) s32
  (if (i32.ge_s i (list-len parts)) acc
    (tags-bound parts (i32.add i (i32.const 1)) (i32.add acc (tag-bound (list-get parts i))))))
(fn tag-bound ((ty value)) s32
  (if (symbol? ty) (i32.add (i32.const 5) (pstring-len (symbol-name ty)))
    (i32.add (i32.const 5) (tags-bound (items-of ty) 1 0))))
(fn names-bound ((names (list value)) (i s32) (acc s32)) s32
  (if (i32.ge_s i (list-len names)) acc
    (names-bound names (i32.add i (i32.const 1))
      (i32.add acc (i32.add (i32.const 4) (pstring-len (symbol-name (list-get names i))))))))
(fn schema-names-bound ((schema (list value)) (i s32) (acc s32)) s32
  (if (i32.ge_s i (list-len schema)) acc
    (schema-names-bound schema (i32.add i (i32.const 1))
      (i32.add acc (i32.add (i32.const 4) (pstring-len (symbol-name (list-get (items-of (list-get schema i)) 0))))))))
(fn record-bound ((name string) (names s32) (fields (list value))) s32
  (children-bound (i32.add (i32.const 16) (i32.add (pstring-len name) names)) fields))
(fn variant-bound ((tn string) (cn string) (fields (list value))) s32
  (children-bound (i32.add (i32.const 24) (i32.add (pstring-len tn) (pstring-len cn))) fields))
(fn enc-bound ((v value)) s32
  (value-case v
    ((text s) (i32.add (i32.const 12) (pstring-len s)))
    ((sequence items) (children-bound (i32.const 12) items))
    ((typed-list element items)
      (if (array-width (tag-of-type element)) (i32.add (i32.const 13) (i32.mul (list-len items) (array-width (tag-of-type element))))
        (children-bound (i32.add (i32.const 12) (tag-bound element)) items)))
    ((bytes b) (i32.add (i32.const 13) (bytes-len b)))
    ((compound ty case fields)
      (children-bound (i32.add (i32.const 24) (tag-bound ty)) fields))
    ((aggregate name id case-name fields)
      (let (nt (list-get (global.get $types) id))
        (if (named-type.variant? nt) (variant-bound name case-name fields)
          (record-bound name (schema-names-bound (named-type.schema nt) 0 0) fields))))
    ((open-variant tn cn tag fields) (variant-bound tn cn fields))
    ((vector-value items) (children-bound (i32.const 12) items))
    ((map-value t) (enc-bound (map-pairs t)))
    (else (i32.const 16))))                 ; a scalar or the empty-tuple placeholder

; ---------------------------------------------------------------------------
; unmarshal — Pack dynamic `any` (CGRF) back into an interpreter `value`.
; The mirror of marshal: walk the node graph from the root, dispatch on the
; node-kind byte, build the interp value.
;
; The bytes may come from a stranger (`(unmarshal bytes)` on a tcp frame), so
; nothing in them is trusted: every read is checked against the buffer first
; (dec-has), and the first bad one records why ($dec-why) and stops the walk,
; which then returns (err why) instead of trapping. One scan up front checks
; each node header + payload fits and records its offset ($dec-offs), so a
; child index is an O(1) lookup. A walk deeper than $dec-max-depth (nodes or
; nested type tags) is refused, which also stops a cycle, and so is visiting
; more nodes than the buffer holds (a node used twice): the encoders here and
; in Pack write trees, children first.

(global $dec-start s32 mut 0)          ; the cgrf being decoded
(global $dec-end s32 mut 0)            ; address just past it
(global $dec-count s32 mut 0)          ; its node count (header)
(global $dec-offs (list s32) mut 0)    ; node index -> offset from $dec-start
(global $dec-left s32 mut 0)           ; nodes the walk may still visit
(global $dec-depth s32 mut 0)          ; current nesting (nodes + type tags)
(global $dec-bad s32 mut 0)            ; 1 once a check has failed
(global $dec-why string mut 0)         ; the first failure's reason
(global $dec-max-depth s32 const 256)
(global $dec-u8-text s32 mut 0)        ; 1: a u8 array decodes to one string (unmarshal-text)
(global $dec-plain s32 mut 0)          ; 1: a record decodes to its fields, by name (unmarshal-plain)

(fn dec-fail ((why string)) s32
  (begin
    (if (global.get $dec-bad) 0 (begin (global.set $dec-why why) 0))
    (global.set $dec-bad 1)
    0))
; 1 if the N bytes at ADDR lie inside the buffer (unsigned, so a wrapped address
; or a huge N fails too); 0, recording why, if not or if the walk already failed.
(fn dec-has ((addr s32) (n s32)) s32
  (if (global.get $dec-bad) 0
    (if (if (i32.ge_u addr (global.get $dec-start)) (i32.le_u addr (global.get $dec-end)) 0)
      (if (i32.le_u n (i32.sub (global.get $dec-end) addr)) 1 (dec-fail "unmarshal: data runs past the end"))
      (dec-fail "unmarshal: data runs past the end"))))
(fn rd8 ((addr s32)) s32 (if (dec-has addr 1) (i32.load8_u addr) 0))
(fn rd32 ((addr s32)) s32 (if (dec-has addr 4) (i32.load addr) 0))
; A Pack string [len:u32][bytes] at addr, checked; "" after a failure.
(fn rdstr ((addr s32)) string
  (if (dec-has (i32.add addr (i32.const 4)) (rd32 addr)) (string-from-addr addr) ""))
; Address just past the Pack string at addr.
(fn str-end ((addr s32)) s32 (i32.add addr (i32.add (i32.const 4) (rd32 addr))))
(fn dec-enter () s32
  (begin
    (global.set $dec-depth (i32.add (global.get $dec-depth) (i32.const 1)))
    (if (i32.gt_s (global.get $dec-depth) (global.get $dec-max-depth))
      (dec-fail "unmarshal: nested too deep") 1)))
(fn dec-leave ((v value)) value
  (begin (global.set $dec-depth (i32.sub (global.get $dec-depth) (i32.const 1))) v))

; Record each node's offset, checking its header and payload fit the buffer.
(fn dec-scan ((off s32) (i s32) (acc (list s32))) (list s32)
  (if (i32.ge_u i (global.get $dec-count)) acc
    (let (base (i32.add (global.get $dec-start) off))
      (if (dec-has base (i32.const 8))
        (let (plen (i32.load (i32.add base (i32.const 4))))
          (if (dec-has (i32.add base (i32.const 8)) plen)
            (dec-scan (i32.add off (i32.add (i32.const 8) plen)) (i32.add i (i32.const 1)) (list-push acc off))
            acc))
        acc))))

; Decode node `index`: in range, within the visit budget and the depth limit.
(fn dec-node ((index s32)) value
  (if (global.get $dec-bad) (nil)
    (if (i32.ge_u index (global.get $dec-count)) (begin (dec-fail "unmarshal: node index out of range") (nil))
      (if (i32.le_s (global.get $dec-left) 0) (begin (dec-fail "unmarshal: a node is used more than once") (nil))
        (begin
          (global.set $dec-left (i32.sub (global.get $dec-left) (i32.const 1)))
          (if (dec-enter)
            (dec-leave (unmarshal-node (global.get $dec-start) (list-get (global.get $dec-offs) index)))
            (dec-leave (nil))))))))

(fn unmarshal-node ((cgrf s32) (off s32)) value
  (let (base (i32.add cgrf off))
    (let (kind (i32.load8_u base))
      (let (payload (i32.add base (i32.const 8)))
        (if (i32.eq kind (i32.const 1)) (if (dec-has payload 1) (boolean (i32.load8_u payload)) (nil))
          (if (i32.eq kind (i32.const 2)) (if (dec-has payload 4) (integer (i32.load payload)) (nil))
            (if (i32.eq kind (i32.const 3)) (if (dec-has payload 8) (wide-integer (i64.load payload)) (nil))
              (if (i32.eq kind (i32.const 4)) (if (dec-has payload 4) (single (f32.load payload)) (nil))
                (if (i32.eq kind (i32.const 5)) (if (dec-has payload 8) (double (f64.load payload)) (nil))
                  (if (i32.eq kind (i32.const 12)) (if (dec-has payload 1) (byte-value (i32.load8_u payload)) (nil))
                    (if (i32.eq kind (i32.const 13)) (if (dec-has payload 2) (integer (i32.load16_u payload)) (nil))
                    (if (i32.eq kind (i32.const 14)) (if (dec-has payload 4) (integer (i32.load payload)) (nil))
                    (if (i32.eq kind (i32.const 15)) (if (dec-has payload 8) (u64-value (i64.load payload)) (nil))
                      ; A CGRF string payload is [len:u32][bytes] — a Wisp string.
                      (if (i32.eq kind (i32.const 6)) (text (rdstr payload))
                        ; Tuple payload: [count:u32][child-indices:u32*].
                        (if (i32.eq kind (i32.const 11))
                          (sequence (unmarshal-children (i32.add payload (i32.const 4))
                                      (rd32 payload) 0 (list-new value)))
                          ; Option payload: [inner-tag:u8][presence:u8][child:u32?].
                          (if (i32.eq kind (i32.const 10)) (unmarshal-option payload)
                            ; Result payload: [ok-tag:u8][err-tag:u8][tag:u32][has:u8][child:u32].
                            (if (i32.eq kind (i32.const 20)) (unmarshal-result payload)
                              (if (i32.eq kind (i32.const 7)) (unmarshal-list payload)
                                (if (i32.eq kind (i32.const 21)) (unmarshal-array payload)
                                  ; Record payload: [name][field_count][field-names][child-indices].
                                  (if (i32.eq kind (i32.const 9)) (unmarshal-record payload)
                                    ; Variant payload: [name][case][tag:u32][count:u32][child-indices].
                                    (if (i32.eq kind (i32.const 8)) (unmarshal-variant payload)
                                      (begin (dec-fail "unmarshal: unsupported CGRF node kind") (nil)))))))))))))))))))))))

; Decode a CGRF value-type tag at addr (mirrors pack-abi decode_value_type).
; Returns the type descriptor and sets $tag-end to the address just past the tag.
; Variable-length — this is what lets a nested ok/err/element type skip correctly.
(fn read-tuple-tag ((addr s32) (count s32) (i s32) (acc (list value))) value
  (if (i32.or (i32.ge_u i count) (global.get $dec-bad)) (sequence acc)
    (let (elem (read-type-tag addr))
      (read-tuple-tag (global.get $tag-end) count (i32.add i (i32.const 1)) (list-push acc elem)))))
(fn read-type-tag ((addr s32)) value
  (if (dec-enter) (dec-leave (read-type-tag-in addr))
    (begin (global.set $tag-end addr) (dec-leave (symbol "unknown")))))
(fn read-type-tag-in ((addr s32)) value
  (let (tag (rd8 addr))
    (if (i32.eq tag (i32.const 7))                       ; LIST (0x07): tag + elem
      (unary-type "list" (read-type-tag (i32.add addr (i32.const 1))))
      (if (i32.eq tag (i32.const 10))                    ; OPTION (0x0A): tag + inner
        (unary-type "option" (read-type-tag (i32.add addr (i32.const 1))))
        (if (i32.eq tag (i32.const 23))                  ; SET (0x17): tag + elem
          (unary-type "set" (read-type-tag (i32.add addr (i32.const 1))))
          (if (i32.eq tag (i32.const 20))                ; RESULT (0x14): tag + ok + err
            (let (ok (read-type-tag (i32.add addr (i32.const 1))))
              (mk-result-type ok (read-type-tag (global.get $tag-end))))
            (if (i32.eq tag (i32.const 22))              ; MAP (0x16): tag + key + value
              (let (k (read-type-tag (i32.add addr (i32.const 1))))
                (sequence (list-push (list-push (list-push (list-new value) (symbol "map")) k)
                  (read-type-tag (global.get $tag-end)))))
              (if (i32.or (i32.eq tag (i32.const 9)) (i32.eq tag (i32.const 8))) ; RECORD/VARIANT: tag + namelen + name
                (let (name (rdstr (i32.add addr (i32.const 1))))
                  (begin
                    (global.set $tag-end (str-end (i32.add addr (i32.const 1))))
                    (symbol name)))
                (if (i32.eq tag (i32.const 11))          ; TUPLE (0x0B): tag + count + elems
                  (begin
                    (global.set $tag-end (i32.add addr (i32.const 5)))
                    (read-tuple-tag (i32.add addr (i32.const 5)) (rd32 (i32.add addr (i32.const 1)))
                      0 (list-push (list-new value) (symbol "tuple"))))
                  (begin                                 ; scalar: a single tag byte
                    (global.set $tag-end (i32.add addr (i32.const 1)))
                    (type-of-tag tag)))))))))))

(fn unmarshal-option ((payload s32)) value
  (let (inner (read-type-tag payload))
    (let (p (global.get $tag-end))
      (if (rd8 p)
        (compound (mk-option-type inner) "some"
          (list-push (list-new value) (dec-node (rd32 (i32.add p (i32.const 1))))))
        (compound (mk-option-type inner) "none" (list-new value))))))

; List node (0x07): [elem-type-tag][count:u32][child-indices:u32*] -> typed-list.
(fn unmarshal-list ((payload s32)) value
  (let (elem (read-type-tag payload))
    (let (p (global.get $tag-end))
      (typed-list elem
        (unmarshal-children (i32.add p (i32.const 4)) (rd32 p) 0 (list-new value))))))

; Array node (0x15): [elem-type-tag][count:u32][contiguous data], as enc-array writes it.
(fn read-element ((addr s32) (tag s32)) value
  (if (i32.eq tag 1) (boolean (i32.ne (i32.load8_u addr) 0))
    (if (i32.eq tag 2) (integer (i32.load addr))
      (if (i32.eq tag 3) (wide-integer (i64.load addr))
        (if (i32.eq tag 4) (single (f32.load addr))
          (if (i32.eq tag 5) (double (f64.load addr))
            (if (i32.eq tag 12) (byte-value (i32.load8_u addr))
              (if (i32.eq tag 13) (u16-value (i32.load16_u addr))
                (if (i32.eq tag 14) (u32-value (i32.load addr))
                  (if (i32.eq tag 16) (integer (i32.load8_s addr))
                    (if (i32.eq tag 17) (integer (i32.load16_s addr))
                      (if (i32.eq tag 18) (integer (i32.load addr))       ; char: its code point
                        (u64-value (i64.load addr))))))))))))))            ; u64, flags
(fn read-elements ((addr s32) (tag s32) (width s32) (count s32) (i s32) (acc (list value))) (list value)
  (if (i32.ge_s i count) acc
    (read-elements addr tag width count (i32.add i (i32.const 1))
      (list-push acc (read-element (i32.add addr (i32.mul i width)) tag)))))
(fn unmarshal-array ((payload s32)) value
  (let (elem (read-type-tag payload))
    (let (p (global.get $tag-end))
      (let (count (rd32 p))
        (let (data (i32.add p (i32.const 4)))
          (if (dec-has data count)
            ; [count:u32][bytes] is a Pack string's layout, so u8 data is read in
            ; one piece, as text if that is wanted, else as packed bytes: no boxed
            ; byte per byte (0157)
            (if (i32.eq (rd8 payload) (i32.const 12))
              (if (global.get $dec-u8-text) (text (rdstr p)) (bytes (rdstr p)))
              (let (width (array-width (rd8 payload)))
                (if (i32.eq width 0) (begin (dec-fail "unmarshal: an array of elements that aren't fixed-width") (nil))
                  ; by division: COUNT * WIDTH can wrap
                  (if (i32.gt_u count (i32.div_u (i32.sub (global.get $dec-end) data) width))
                    (begin (dec-fail "unmarshal: data runs past the end") (nil))
                    (typed-list elem (read-elements data (rd8 payload) width count 0 (list-new value)))))))
            (nil)))))))

; Result node (0x14): [ok-type-tag][err-type-tag][tag:u32][has:u8][child:u32].
; The type tags are variable-length (recursive), so read them to find the fields.
(fn unmarshal-result ((payload s32)) value
  (let (ok-ty (read-type-tag payload))
    (let (err-ty (read-type-tag (global.get $tag-end)))
      (let (p (global.get $tag-end))
        (let (is-err (rd32 p))
          (if (rd8 (i32.add p (i32.const 4)))
            (compound (mk-result-type ok-ty err-ty) (if is-err "err" "ok")
              (list-push (list-new value) (dec-node (rd32 (i32.add p (i32.const 5))))))
            ; as pack refuses it: whatever takes the value apart reads a payload
            (begin (dec-fail "unmarshal: a result has no payload") (nil))))))))

; COUNT child indices (u32 each) from `indices`; stops at the first bad one.
(fn unmarshal-children ((indices s32) (count s32) (i s32) (acc (list value))) (list value)
  (if (i32.or (i32.ge_u i count) (global.get $dec-bad)) acc
    (unmarshal-children indices count (i32.add i (i32.const 1))
      (list-push acc (dec-node (rd32 (i32.add indices (i32.mul i (i32.const 4)))))))))

; A host call that fails before it reaches its function (the usual cause: a string
; argument that isn't UTF-8, which the host cannot decode) writes no result, so its
; `any` is empty. There is no node to read: past the length is whatever the heap
; held, and walking it traps and kills the session. Give the caller an (err ...).
(fn host-call-failed () value
  (compound (mk-result-type (symbol "unknown") (symbol "string")) "err"
    (list-push (list-new value)
      (text "host call failed (a string argument that is not valid UTF-8?)"))))
(fn unmarshal-failed ((why string)) value
  (compound (mk-result-type (symbol "unknown") (symbol "string")) "err"
    (list-push (list-new value) (text why))))

; Decode the LEN-byte cgrf at CGRF: header [magic][version:u16][flags:u16]
; [node_count:u32][root:u32], then the nodes.
(fn decode-cgrf ((cgrf s32) (len s32)) value
  (begin
    (global.set $dec-start cgrf)
    (global.set $dec-end (i32.add cgrf len))
    (global.set $dec-bad 0)
    (global.set $dec-depth 0)
    (let (v (if (dec-has cgrf (i32.const 16))
              (if (if (i32.eq (i32.load cgrf) (i32.const 1179797315))
                      (i32.eq (i32.load16_u (i32.add cgrf (i32.const 4))) (i32.const 3)) 0)
                (begin
                  (global.set $dec-count (i32.load (i32.add cgrf (i32.const 8))))
                  (global.set $dec-offs (dec-scan (i32.const 16) 0 (list-new s32)))
                  (global.set $dec-left (global.get $dec-count))
                  (dec-node (i32.load (i32.add cgrf (i32.const 12)))))
                (begin (dec-fail "unmarshal: not a CGRF v3 blob") (nil)))
              (nil)))
      (begin
        (global.set $dec-offs (list-new s32))
        (if (global.get $dec-bad) (unmarshal-failed (global.get $dec-why)) v)))))

(fn unmarshal ((x any)) value
  (let (cgrf (i32.add (any-addr x) (i32.const 4)))
    (let (len (i32.load (i32.sub cgrf (i32.const 4))))
      (if (i32.eq len (i32.const 0))
        (host-call-failed)
        (decode-cgrf cgrf len)))))
; unmarshal, with every u8 array as one string instead of a list of bytes:
; for a caller that wants the text anyway (fs-read-text). A 10 MB read as a
; list held a boxed value per byte, about 47 times its size (0157).
(fn unmarshal-text ((x any)) value
  (begin
    (global.set $dec-u8-text 1)
    (let (v (unmarshal x))
      (begin (global.set $dec-u8-text 0) v))))
; unmarshal for the interpreter's own use: a record is an open-variant of (name value) pairs,
; and its type isn't registered, so the session gets no names from it.
(fn unmarshal-plain ((x any)) value
  (begin
    (global.set $dec-plain 1)
    (let (v (unmarshal x))
      (begin (global.set $dec-plain 0) v))))

; ---------------------------------------------------------------------------
; record register-on-arrival (nominal). The codec now lives in the interpreter,
; so it can reach the $types registry. A foreign record arrives self-describing
; (type name + field names inline); we register a named-type (keyed by name +
; field-name shape, reusing a match) and build an aggregate against it.

; Write a Pack string [len:u32][utf8] at addr; return the address just past it.
(fn write-pstring ((addr s32) (s string)) s32
  (let (sp (string-addr s))
    (let (slen (i32.load sp))
      (begin
        (i32.store addr slen)
        (blit (i32.add addr (i32.const 4)) (i32.add sp (i32.const 4)) slen)
        (i32.add addr (i32.add (i32.const 4) slen))))))
(fn write-pstrings ((addr s32) (names (list value)) (i s32)) s32
  (if (i32.ge_s i (list-len names)) addr
    (write-pstrings (write-pstring addr (symbol-name (list-get names i))) names (i32.add i (i32.const 1)))))
(fn write-idx-run ((addr s32) (idxs (list s32)) (i s32)) s32
  (if (i32.ge_s i (list-len idxs)) addr
    (begin
      (i32.store addr (list-get idxs i))
      (write-idx-run (i32.add addr (i32.const 4)) idxs (i32.add i (i32.const 1))))))

; Emit a Record node (0x09): [name][field_count][field-names][child-indices].
(fn enc-record ((name string) (fnames (list value)) (fields (list value))) s32
  (let (child-idxs (enc-children fields 0 (list-new s32)))
    (let (idx (global.get $enc-idx))
      (let (cur (global.get $enc-cur))
        (let (p (i32.add cur (i32.const 8)))
          (let (p1 (write-pstring p name))
            (begin
              (i32.store cur (i32.const 9))                      ; kind=Record 0x09
              (i32.store p1 (list-len fnames))                   ; field_count
              (let (p4 (write-idx-run (write-pstrings (i32.add p1 (i32.const 4)) fnames 0) child-idxs 0))
                (begin
                  (i32.store (i32.add cur (i32.const 4)) (i32.sub p4 p))  ; payload_len
                  (global.set $enc-cur p4)
                  (global.set $enc-idx (i32.add idx (i32.const 1)))
                  idx)))))))))

; The field-name symbols of a named-type's schema (each field is (name type)).
(fn schema-field-names ((schema (list value)) (i s32) (acc (list value))) (list value)
  (if (i32.ge_s i (list-len schema)) acc
    (schema-field-names schema (i32.add i (i32.const 1))
      (list-push acc (list-get (items-of (list-get schema i)) 0)))))

; --- unmarshal side ---
; Collect field-name symbols by walking the variable-length name run.
; Both stop at the first bad read (see dec-has).
(fn read-field-names ((addr s32) (count s32) (i s32) (acc (list value))) (list value)
  (if (i32.or (i32.ge_u i count) (global.get $dec-bad)) acc
    (let (name (rdstr addr))
      (read-field-names (str-end addr) count (i32.add i (i32.const 1)) (list-push acc (symbol name))))))
; Address just past `count` names (where the child-index array begins).
(fn skip-field-names ((addr s32) (count s32) (i s32)) s32
  (if (i32.or (i32.ge_u i count) (global.get $dec-bad)) addr
    (skip-field-names (str-end addr) count (i32.add i (i32.const 1)))))

; Build schema field descriptors (name type) from names + field values.
(fn build-schema ((names (list value)) (values (list value)) (i s32) (acc (list value))) (list value)
  (if (i32.ge_s i (list-len names)) acc
    (build-schema names values (i32.add i (i32.const 1))
      (list-push acc (sequence (list-push (list-push (list-new value) (list-get names i))
                                          (value-type (list-get values i))))))))

; Do a named-type's schema field names equal `names`?
(fn names-match ((schema (list value)) (names (list value)) (i s32)) s32
  (if (i32.ne (list-len schema) (list-len names)) 0
    (if (i32.ge_s i (list-len names)) 1
      (if (string=? (symbol-name (list-get (items-of (list-get schema i)) 0)) (symbol-name (list-get names i)))
        (names-match schema names (i32.add i (i32.const 1))) 0))))
; Find an existing record type with this name + field-name shape; id or -1.
(fn find-record ((name string) (names (list value)) (index s32)) s32
  (if (i32.lt_s index 0) (i32.const -1)
    (let (nt (list-get (global.get $types) index))
      (if (i32.and (i32.eq (named-type.variant? nt) 0)
            (i32.and (string=? (named-type.name nt) name) (names-match (named-type.schema nt) names 0)))
        (named-type.id nt)
        (find-record name names (i32.sub index 1))))))
; Reuse or register (name+shape identity); return the type id.
(fn register-record ((name string) (names (list value)) (values (list value))) s32
  (let (existing (find-record name names (i32.sub (list-len (global.get $types)) (i32.const 1))))
    (if (i32.ge_s existing 0) existing
      (let (id (list-len (global.get $types)))
        (let (schema (build-schema names values 0 (list-new value)))
          (begin
            (global.set $types (list-push (global.get $types) (named-type name name "" id 0 schema)))
            id))))))
; An unsigned number arrives as an s32 (unmarshal-node). In a record whose declaration says
; the field is a u32 or a u16, it is one.
(fn declared-values ((schema (list value)) (values (list value)) (i s32) (out (list value))) (list value)
  (if (i32.ge_s i (list-len values)) out
    (declared-values schema values (i32.add i (i32.const 1))
      (list-push out
        (value-case (list-get values i)
          ((integer n)
            (let (ty (symbol-name (field-type (list-get schema i))))
              (if (string=? ty "u32") (u32-value n)
                (if (string=? ty "u16") (u16-value n) (list-get values i)))))
          (else (list-get values i)))))))

; The (name value) pairs of a record unmarshal-plain reads.
(fn plain-fields ((names (list value)) (values (list value)) (i s32) (out (list value))) (list value)
  (if (i32.ge_s i (list-len names)) out
    (plain-fields names values (i32.add i (i32.const 1))
      (list-push out (sequence (list-push (list-push (list-new value) (list-get names i)) (list-get values i)))))))

; Record node (0x09): [name][field_count][field-names][child-indices].
; Nothing is registered from bytes that failed a check.
(fn unmarshal-record ((payload s32)) value
  (let (name (rdstr payload))
    (let (p1 (str-end payload))
      (let (fcount (rd32 p1))
        (let (names-start (i32.add p1 (i32.const 4)))
          (let (names (read-field-names names-start fcount 0 (list-new value)))
            (let (values (unmarshal-children (skip-field-names names-start fcount 0) fcount 0 (list-new value)))
              (if (global.get $dec-bad) (nil)
                (if (global.get $dec-plain) (open-variant name name 0 (plain-fields names values 0 (list-new value)))
                (let (id (register-record name names values))
                  (begin
                    (record-arrived id)
                    (aggregate name id name
                      (declared-values (named-type.schema (list-get (global.get $types) id)) values 0 (list-new value))))))))))))))

; ---------------------------------------------------------------------------
; Variants. A *sum* value reveals only its active case, so a single value can
; never reconstruct the whole nominal type; the faithful representation carries
; what the wire gives — (type-name, case-name, tag, payload) — inline, as the
; `open-variant` value. One encoder serves both: a foreign open-variant (tag
; inline) and a defined `aggregate` variant (tag = case index in its schema).

; Variant node (0x08): [name][case][tag:u32][count:u32][child-indices].
(fn enc-open-variant ((tn string) (cn string) (tag s32) (fields (list value))) s32
  (let (child-idxs (enc-children fields 0 (list-new s32)))
    (let (idx (global.get $enc-idx))
      (let (cur (global.get $enc-cur))
        (let (p (i32.add cur (i32.const 8)))
          (let (p2 (write-pstring (write-pstring p tn) cn))
            (begin
              (i32.store cur (i32.const 8))                                  ; kind=Variant 0x08
              (i32.store p2 tag)
              (i32.store (i32.add p2 (i32.const 4)) (list-len child-idxs))   ; count
              (let (p3 (write-idx-run (i32.add p2 (i32.const 8)) child-idxs 0))
                (begin
                  (i32.store (i32.add cur (i32.const 4)) (i32.sub p3 p))     ; payload_len
                  (global.set $enc-cur p3)
                  (global.set $enc-idx (i32.add idx (i32.const 1)))
                  idx)))))))))

; Tag of a case within a defined variant's schema (its declared case index).
(fn variant-tag ((cases (list value)) (cn string) (i s32)) s32
  (if (i32.ge_s i (list-len cases)) (i32.const 0)
    (if (string=? (symbol-name (list-get (items-of (list-get cases i)) 0)) cn) i
      (variant-tag cases cn (i32.add i (i32.const 1))))))

(fn unmarshal-variant ((payload s32)) value
  (let (tn (rdstr payload))
    (let (p1 (str-end payload))
      (let (cn (rdstr p1))
        (let (p2 (str-end p1))
          (open-variant tn cn (rd32 p2)
            (unmarshal-children (i32.add p2 (i32.const 8)) (rd32 (i32.add p2 (i32.const 4))) 0 (list-new value))))))))
