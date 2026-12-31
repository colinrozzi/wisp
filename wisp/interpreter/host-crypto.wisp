; granite:crypto/core, composed into the module at build time (never a host call): the
; computation verbs, and the hex and bytes helpers they share.
; Included by rpc.wisp, and by a compiled package that calls these (wisp-compiler).

; granite-crypto (github.com/colinrozzi/granite-crypto, pinned in
; wisp/actor/granite-crypto.toml): composed into this module at build time
; (theater-repl/src/granite_crypto.rs), so these are internal calls, never host calls,
; and the built actor has no such import.
(import granite:crypto/core sha256 ((data (list u8))) (list u8))
(import granite:crypto/core hmac-sha1 ((key (list u8)) (data (list u8))) (list u8))
(import granite:crypto/core hmac-sha256 ((key (list u8)) (data (list u8))) (list u8))
(import granite:crypto/core ed25519-verify ((public (list u8)) (signature (list u8)) (message (list u8))) bool)
(import granite:crypto/core scrypt-line ((password (list u8)) (salt (list u8))) (option string))
(import granite:crypto/core scrypt-check-line ((password (list u8)) (line string)) bool)
(import granite:crypto/core vapid-signing-input ((audience string) (subject string) (exp u64)) string)
(import granite:crypto/core vapid-header ((signing-input string) (signature (list u8)) (public string)) string)
; (sha256 x) -> 64 hex chars, x a string or bytes. (key-new name) / (key-public name)
; -> (ok public-key-hex). (key-list) -> (ok names); like the others it fails with no
; [keys] section, so it wraps. (sign name text) -> (ok sig-hex), text a string or
; bytes. (verify public-key-hex sig-hex text) -> true/false; bad hex is false.
(fn all-bytes? ((items (list value)) (i s32)) s32
  (if (i32.ge_s i (list-len items)) 1
    (value-case (list-get items i)
      ((byte-value b) (all-bytes? items (i32.add i 1)))
      (else 0))))
(fn crypto-data? ((v value)) s32
  (value-case v
    ((text s) 1)
    ((typed-list element items) (all-bytes? items 0))
    ((bytes b) 1)
    (else 0)))
; The computation verbs (sha256, verify, scrypt-hash, scrypt-check, hmac-sha1,
; hmac-sha256) call granite-crypto: the audited RustCrypto and dalek crates as a
; Pack component, composed into this module at build time, so the calls are
; internal and nothing records their inputs (passwords, TOTP secrets). It never
; runs behind a host call (granite-crypto's README; doc/wisp-packages). It takes
; and gives bytes; these verbs keep their hex.
(fn hex-out ((s string) (i s32) (buf s32)) s32
  (if (i32.ge_s i (string-len s)) buf
    (let (c (string-ref s i))
      (let (at (i32.add (i32.add buf 4) (i32.mul i 2)))
        (begin
          (i32.store8 at (string-ref "0123456789abcdef" (i32.shr_u c 4)))
          (i32.store8 (i32.add at 1) (string-ref "0123456789abcdef" (i32.and c 15)))
          (hex-out s (i32.add i 1) buf))))))
; Lowercase hex of a string's bytes.
(fn bytes->hex ((s string)) string
  (let (n (i32.mul (string-len s) 2))
    (let (buf (heap-alloc (i32.add n 4)))
      (begin
        (i32.store buf n)
        (hex-out s 0 buf)
        (let (h (string-from-addr buf))
          (begin (heap-free buf) h))))))
; 1 when H is an even number of hex digits of either case (as the host's
; hex_bytes read them), else 0.
(fn hex-digits? ((h string) (i s32)) s32
  (if (i32.ge_s i (string-len h)) 1
    (if (i32.lt_s (hex-digit (string-ref h i)) 0) 0 (hex-digits? h (i32.add i 1)))))
(fn hex-in ((h string) (i s32) (n s32) (buf s32)) s32
  (if (i32.ge_s i n) buf
    (begin
      (i32.store8 (i32.add (i32.add buf 4) i)
        (i32.or (i32.shl (hex-digit (string-ref h (i32.mul i 2))) 4)
                (hex-digit (string-ref h (i32.add (i32.mul i 2) 1)))))
      (hex-in h (i32.add i 1) n buf))))
; The bytes hex H spells, as (bytes ...), or (failure) for odd length or a non-hex
; digit.
(fn hex->bytes ((h string)) value
  (if (i32.eq (i32.and (i32.eq (i32.rem_u (string-len h) 2) 0) (hex-digits? h 0)) 0)
    (failure "not hex")
    (let (n (i32.div_u (string-len h) 2))
      (let (buf (heap-alloc (i32.add n 4)))
        (begin
          (i32.store buf n)
          (hex-in h 0 n buf)
          (let (b (string-from-addr buf))
            (begin (heap-free buf) (bytes b))))))))
(fn text-of ((v value)) string (value-case v ((text s) s) (else "")))
; A granite-crypto answer of list<u8>, as hex text.
(fn crypto-hex ((r value)) value
  (value-case r ((bytes b) (text (bytes->hex b))) (else r)))
(fn string-result ((case string) (v value)) value
  (compound (mk-result-type (symbol "string") (symbol "string")) case (list-push (list-new value) v)))
(fn apply-sha256 ((args (list value))) value
  (if (if (i32.eq (list-len args) 1) (crypto-data? (list-get args 0)) 0)
    (crypto-hex (unmarshal (raw-invoke "granite:crypto/core" "sha256" (marshal (str-to-bytes (list-get args 0))))))
    (failure "sha256 expects (sha256 string-or-bytes)")))
(fn apply-verify ((args (list value))) value
  (if (if (i32.eq (list-len args) 3)
        (i32.and (i32.and (string-arg? (list-get args 0)) (string-arg? (list-get args 1))) (crypto-data? (list-get args 2))) 0)
    (let (public (hex->bytes (text-of (list-get args 0))))
      (let (signature (hex->bytes (text-of (list-get args 1))))
        (if (i32.or (failed? public) (failed? signature)) (boolean 0)
          (unmarshal (raw-invoke "granite:crypto/core" "ed25519-verify"
            (marshal (sequence (list-push (list-push (list-push (list-new value) public) signature) (str-to-bytes (list-get args 2))))))))))
    (failure "verify expects (verify public-key-hex sig-hex text)")))
(fn apply-scrypt-check ((args (list value))) value
  (if (if (i32.eq (list-len args) 2)
        (i32.and (crypto-data? (list-get args 0)) (string-arg? (list-get args 1))) 0)
    (unmarshal (raw-invoke "granite:crypto/core" "scrypt-check-line"
      (marshal (sequence (list-push (list-push (list-new value) (str-to-bytes (list-get args 0))) (list-get args 1))))))
    (failure "scrypt-check expects (scrypt-check password line)")))
(fn hmac-args? ((args (list value))) s32
  (if (i32.eq (list-len args) 2)
    (i32.and (crypto-data? (list-get args 0)) (crypto-data? (list-get args 1))) 0))
(fn hmac-arg-tuple ((args (list value))) any
  (marshal (sequence (list-push (list-push (list-new value) (str-to-bytes (list-get args 0))) (str-to-bytes (list-get args 1))))))
(fn apply-hmac-sha1 ((args (list value))) value
  (if (hmac-args? args)
    (crypto-hex (unmarshal (raw-invoke "granite:crypto/core" "hmac-sha1" (hmac-arg-tuple args))))
    (failure "hmac-sha1 expects (hmac-sha1 key data)")))
(fn apply-hmac-sha256 ((args (list value))) value
  (if (hmac-args? args)
    (crypto-hex (unmarshal (raw-invoke "granite:crypto/core" "hmac-sha256" (hmac-arg-tuple args))))
    (failure "hmac-sha256 expects (hmac-sha256 key data)")))
