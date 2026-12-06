; spike (0305): a Granite module importing the Rust crypto provider's exports, composed
; into one wasm by Pack's compose (multi-memory, a shim copies across). Checks against
; standard vectors, and timings.
(import wisp:crypto/core sha256-hex ((data string)) string)
(import wisp:crypto/core verify ((public-hex string) (sig-hex string) (msg string)) bool)

; FIPS 180-4: sha256("abc")
(export (fn check-sha () s32
  (if (string=? (sha256-hex "abc") "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad") 1 0)))

; RFC 8032 7.1 test 1: empty message
(fn pub1 () string "d75a980182b10ab7d54bfed3c964073a0ee172f3daa62325af021a68f707511a")
(fn sig1 () string "e5564300c360ac729086e2cc806e828a84877f1eb8e5d974d873e065224901555fb8821590a33bacc61e39701cf9b46bd25bf5f0595bbe24655141438e7a100b")
(fn sig1-bad () string "e5564300c360ac729086e2cc806e828a84877f1eb8e5d974d873e065224901555fb8821590a33bacc61e39701cf9b46bd25bf5f0595bbe24655141438e7a100c")
(export (fn check-verify () s32
  (if (s32 (verify (pub1) (sig1) "")) (if (s32 (verify (pub1) (sig1-bad) "")) 0 1) 0)))

; a ~500-byte event-sized text
(fn event-text () string "field 1\nauthor d75a980182b10ab7d54bfed3c964073a0ee172f3daa62325af021a68f707511a\nscope chat/main\nkind msg\ntime 1765000000000\nparent 0000000000000000000000000000000000000000000000000000000000000000\nbody 280\nThe quick brown fox jumps over the lazy dog. The quick brown fox jumps over the lazy dog. The quick brown fox jumps over the lazy dog. The quick brown fox jumps over the lazy dog. The quick brown fox jumps over the lazy dog. The quick brown fox jumps over the lazy dog. The quick brown fox!")

(fn sha-n ((n s32) (acc s32)) s32
  (if (i32.le_s n 0) acc (sha-n (i32.sub n 1) (i32.add acc (string-len (sha256-hex (event-text)))))))
(fn verify-n ((n s32) (acc s32)) s32
  (if (i32.le_s n 0) acc (verify-n (i32.sub n 1) (i32.add acc (s32 (verify (pub1) (sig1) ""))))))

(export (fn sha-1k () s32 (sha-n 1000 0)))
(export (fn sha-10k () s32 (sha-n 10000 0)))
(export (fn verify-100 () s32 (verify-n 100 0)))
(export (fn verify-1k () s32 (verify-n 1000 0)))
