; theater:simple/keys: the key verbs. Keys stay in the daemon (config.toml [keys] dir);
; these check only their arguments.
; Included by rpc.wisp, and by a compiled package that calls these (wisp-compiler).

; theater:simple/keys (theater#277): keys the daemon holds, in the [keys] directory; a
; session names them and never sees one. Which it may use is its manifest's keys block.
(import theater:simple/keys key-new ((name string)) (result string string))
(import theater:simple/keys public ((name string)) (result string string))
(import theater:simple/keys sign ((name string) (data (list u8))) (result string string))
(import theater:simple/keys list () (result (list string) string))
(import theater:simple/keys p256-key-new ((name string)) (result string string))
(import theater:simple/keys p256-public ((name string)) (result string string))
(import theater:simple/keys p256-sign ((name string) (data (list u8))) (result (list u8) string))
(import theater:simple/keys webpush-encrypt ((p256dh string) (auth string) (payload (list u8))) (result (list u8) string))
(import theater:simple/keys x25519-key-new ((name string)) (result string string))
(import theater:simple/keys x25519-public ((name string)) (result string string))
(import theater:simple/keys seal ((recipient string) (plaintext (list u8))) (result (list u8) string))
(import theater:simple/keys open ((name string) (sealed (list u8))) (result (list u8) string))
(import theater:simple/keys totp-check ((name string) (code string)) (result u64 string))
;; theater:simple/keys answers a result whose other side is typed (tuple); the
;; verbs answered result<T, string> before (wisp-crypto), and print the same now.
(fn keyed ((ok-type value) (r value)) value
  (value-case r
    ((compound ty case items)
      (if (i32.or (string=? case "ok") (string=? case "err"))
        (compound (mk-result-type ok-type (symbol "string")) case items)
        r))
    (else r)))
(fn apply-key-new ((args (list value))) value
  (if (if (i32.eq (list-len args) 1) (string-arg? (list-get args 0)) 0)
    (keyed (symbol "string") (unmarshal (raw-invoke "theater:simple/keys" "key-new" (marshal (list-get args 0)))))
    (failure "key-new expects (key-new name)")))
(fn apply-key-public ((args (list value))) value
  (if (if (i32.eq (list-len args) 1) (string-arg? (list-get args 0)) 0)
    (keyed (symbol "string") (unmarshal (raw-invoke "theater:simple/keys" "public" (marshal (list-get args 0)))))
    (failure "key-public expects (key-public name)")))
(fn apply-key-list ((args (list value))) value
  (if (i32.ne (list-len args) 0) (failure "key-list expects no arguments")
    (keyed (sequence (list-push (list-push (list-new value) (symbol "list")) (symbol "string"))) (unmarshal (raw-invoke "theater:simple/keys" "list" (arg-tuple (list-new value)))))))
; (totp-check name code) -> (ok step) when code is the TOTP code (RFC 6238: HMAC-SHA1,
; 6 digits, 30 s) for the secret <name>.totp, now or one step either side; the step it
; matched, so a caller that keeps the last step used takes each code once. (err "wrong
; code") otherwise. The secret stays in the host (theater#282).
(fn apply-totp-check ((args (list value))) value
  (if (i32.and (i32.eq (list-len args) 2) (all-strings? args 0))
    (keyed (symbol "u64") (unmarshal (raw-invoke "theater:simple/keys" "totp-check" (arg-tuple args))))
    (failure "totp-check expects (totp-check name code)")))
(fn apply-sign ((args (list value))) value
  (if (if (i32.eq (list-len args) 2)
        (i32.and (string-arg? (list-get args 0)) (crypto-data? (list-get args 1))) 0)
    (keyed (symbol "string") (unmarshal (raw-invoke "theater:simple/keys" "sign"
      (marshal (sequence (list-push (list-push (list-new value) (list-get args 0)) (str-to-bytes (list-get args 1))))))))
    (failure "sign expects (sign key-name text)")))
; Web Push: (p256-key-new name) / (p256-public name) -> (ok public-key-base64url);
; (vapid-header name audience subject) -> (ok "vapid t=..., k=...");
; (webpush-encrypt p256dh auth payload) -> (ok bytes), payload a string or bytes.
(fn apply-p256-key-new ((args (list value))) value
  (if (one-str? args)
    (keyed (symbol "string") (unmarshal (raw-invoke "theater:simple/keys" "p256-key-new" (marshal (list-get args 0)))))
    (failure "p256-key-new expects (p256-key-new name)")))
(fn apply-p256-public ((args (list value))) value
  (if (one-str? args)
    (keyed (symbol "string") (unmarshal (raw-invoke "theater:simple/keys" "p256-public" (marshal (list-get args 0)))))
    (failure "p256-public expects (p256-public name)")))
(fn apply-webpush-encrypt ((args (list value))) value
  (if (if (i32.eq (list-len args) 3)
        (i32.and (i32.and (string-arg? (list-get args 0)) (string-arg? (list-get args 1))) (crypto-data? (list-get args 2))) 0)
    (keyed (sequence (list-push (list-push (list-new value) (symbol "list")) (symbol "u8"))) (unmarshal (raw-invoke "theater:simple/keys" "webpush-encrypt"
      (marshal (sequence (list-push (list-push (list-push (list-new value) (list-get args 0)) (list-get args 1)) (str-to-bytes (list-get args 2))))))))
    (failure "webpush-encrypt expects (webpush-encrypt p256dh auth payload)")))
; Sealed boxes: (x25519-key-new name) / (x25519-public name) -> (ok public-key-hex);
; (seal public-key-hex text) -> (ok bytes); (open name sealed) -> (ok bytes) or
; (err "cannot open").
(fn apply-x25519-key-new ((args (list value))) value
  (if (one-str? args)
    (keyed (symbol "string") (unmarshal (raw-invoke "theater:simple/keys" "x25519-key-new" (marshal (list-get args 0)))))
    (failure "x25519-key-new expects (x25519-key-new name)")))
(fn apply-x25519-public ((args (list value))) value
  (if (one-str? args)
    (keyed (symbol "string") (unmarshal (raw-invoke "theater:simple/keys" "x25519-public" (marshal (list-get args 0)))))
    (failure "x25519-public expects (x25519-public name)")))
(fn apply-seal ((args (list value))) value
  (if (if (i32.eq (list-len args) 2)
        (i32.and (string-arg? (list-get args 0)) (crypto-data? (list-get args 1))) 0)
    (keyed (sequence (list-push (list-push (list-new value) (symbol "list")) (symbol "u8"))) (unmarshal (raw-invoke "theater:simple/keys" "seal"
      (marshal (sequence (list-push (list-push (list-new value) (list-get args 0)) (str-to-bytes (list-get args 1))))))))
    (failure "seal expects (seal public-key-hex text)")))
(fn apply-open ((args (list value))) value
  (if (if (i32.eq (list-len args) 2)
        (i32.and (string-arg? (list-get args 0)) (crypto-data? (list-get args 1))) 0)
    (keyed (sequence (list-push (list-push (list-new value) (symbol "list")) (symbol "u8"))) (unmarshal (raw-invoke "theater:simple/keys" "open"
      (marshal (sequence (list-push (list-push (list-new value) (list-get args 0)) (str-to-bytes (list-get args 1))))))))
    (failure "open expects (open key-name sealed-bytes)")))
