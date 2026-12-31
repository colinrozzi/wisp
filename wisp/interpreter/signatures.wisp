; What (help "NAME") says of a name: one line, its signature and the module that provides
; it, in a form a program can read (the MCP server, theater-repl-mcp, does):
;
;   MODULE (NAME (ARG TYPE) [(ARG TYPE)] (ARG TYPE)...) -> RESULT
;   MODULE NAME : TYPE                                    for a name that isn't a function
;
; [..] is an argument that may be left out, with those after it, and ... one given any
; number of times. MODULE is a host interface, `wisp` for the language's own functions,
; `wasm` for wasm instructions and casts, or the session's module (`main` at top level).
; A function here answers a wrong argument with an error, which isn't in its type.
;
; Types are Wisp's. `bytes` is a string or a list<u8>, `integer` any integer, `number` any
; number, `any` any value.

; The host verbs (rpc.wisp), by interface. wisp/compiler/tests/signatures.rs holds this to the verbs, to
; the interface each one calls, and to how the README calls them.
(fn host-signatures () string "theater:simple/self (self) -> string
theater:simple/self (log (message string)) -> unit
theater:simple/self (panic (reason string)) -> result<unit string>
wisp (start-arg (key string)) -> string
wisp (start-outcome) -> string
theater:simple/rpc (describe (actor string)) -> result<any string>
theater:simple/rpc (exports (actor string)) -> result<any string>
theater:simple/rpc (implements (actor string) (interface string)) -> result<bool string>
theater:simple/rpc (call (actor string) (function string) (argument any)...) -> any
theater:simple/store (store-new) -> result<string string>
theater:simple/store (store-put (store string) (content string)) -> result<string string>
theater:simple/store (store-get (store string) (ref string)) -> result<list<u8> string>
theater:simple/store (store-label (store string) (label string) (ref string)) -> result<unit string>
theater:simple/store (store-get-by-label (store string) (label string)) -> result<option<string> string>
theater:simple/store (store-list-labels (store string)) -> result<list<string> string>
theater:simple/store (store-exists (store string) (ref string)) -> result<bool string>
theater:simple/store (store-size (store string)) -> result<u64 string>
theater:simple/store (store-put-at (store string) (label string) (content string)) -> result<string string>
theater:simple/runtime (spawn-actor (manifest string) [(wasm bytes)]) -> result<string runtime-error>
theater:simple/runtime (list-actors) -> result<list<actor-info> runtime-error>
theater:simple/runtime (actor-status (actor string)) -> result<string runtime-error>
theater:simple/runtime (actor-state (actor string)) -> result<option<list<u8>> runtime-error>
theater:simple/runtime (actor-manifest (actor string)) -> result<string runtime-error>
theater:simple/runtime (stop-actor (actor string)) -> result<unit runtime-error>
theater:simple/runtime (kill-actor (actor string)) -> result<unit runtime-error>
theater:simple/runtime (subscribe-spawns) -> result<unit runtime-error>
theater:simple/runtime (unsubscribe-spawns) -> result<unit runtime-error>
theater:simple/runtime (shutdown-runtime) -> result<unit runtime-error>
wisp-sessions (sessions) -> list<session-info>
wisp-sessions (handler-types) -> list<string>
theater:simple/message-server-host (msg-register) -> result<unit string>
theater:simple/message-server-host (msg-send (actor string) (message string)) -> result<unit string>
theater:simple/message-server-host (msg-request (actor string) (message string)) -> result<list<u8> string>
theater:simple/message-server-host (msg-list-requests) -> list<string>
theater:simple/message-server-host (msg-respond (request string) (response string)) -> result<unit string>
theater:simple/message-server-host (msg-cancel (request string)) -> result<unit string>
theater:simple/message-server-host (msg-open (actor string) (message string)) -> result<string string>
theater:simple/message-server-host (msg-send-channel (channel string) (message string)) -> result<unit string>
theater:simple/message-server-host (msg-close-channel (channel string)) -> result<unit string>
theater:simple/filesystem (fs-read (path string)) -> result<list<u8> filesystem-error>
theater:simple/filesystem (fs-read-text (path string)) -> result<string filesystem-error>
theater:simple/filesystem (fs-write (path string) (content string)) -> result<unit filesystem-error>
theater:simple/filesystem (fs-exists (path string)) -> result<bool filesystem-error>
theater:simple/filesystem (fs-list (path string)) -> result<list<dir-entry> filesystem-error>
theater:simple/filesystem (fs-meta (path string)) -> result<file-metadata filesystem-error>
theater:simple/filesystem (fs-append (path string) (content string)) -> result<unit filesystem-error>
theater:simple/filesystem (fs-delete (path string)) -> result<unit filesystem-error>
theater:simple/filesystem (fs-mkdir (path string)) -> result<unit filesystem-error>
theater:simple/filesystem (fs-rmdir (path string)) -> result<unit filesystem-error>
theater:simple/filesystem (fs-write-durable (path string) (content string)) -> result<unit filesystem-error>
theater:simple/filesystem (fs-sync (path string)) -> result<unit filesystem-error>
theater:simple/filesystem (fs-sync-dir (path string)) -> result<unit filesystem-error>
theater:simple/filesystem (fs-rename (from string) (to string)) -> result<unit filesystem-error>
theater:simple/http-client (http-get (url string)) -> result<http-response string>
theater:simple/http-client (http-req (method string) (url string) [(headers list<list<string>>)] [(body bytes)]) -> result<http-response string>
granite:crypto/core (sha256 (data bytes)) -> string
theater:simple/keys (key-new (name string)) -> result<string string>
theater:simple/keys (key-public (name string)) -> result<string string>
theater:simple/keys (key-list) -> result<list<string> string>
theater:simple/keys (sign (name string) (data bytes)) -> result<string string>
theater:simple/keys (totp-check (name string) (code string)) -> result<u64 string>
granite:crypto/core (verify (public-key-hex string) (signature-hex string) (data bytes)) -> bool
theater:simple/keys (p256-key-new (name string)) -> result<string string>
theater:simple/keys (p256-public (name string)) -> result<string string>
theater:simple/keys (vapid-header (name string) (audience string) (subject string)) -> result<string string>
theater:simple/keys (webpush-encrypt (p256dh string) (auth string) (payload bytes)) -> result<list<u8> string>
theater:simple/keys (x25519-key-new (name string)) -> result<string string>
theater:simple/keys (x25519-public (name string)) -> result<string string>
theater:simple/keys (seal (public-key-hex string) (data bytes)) -> result<list<u8> string>
theater:simple/keys (open (name string) (sealed bytes)) -> result<list<u8> string>
granite:crypto/core (scrypt-hash (password bytes)) -> result<string string>
granite:crypto/core (scrypt-check (password bytes) (line string)) -> bool
theater:simple/random (random-bytes (count s32)) -> result<list<u8> string>
granite:crypto/core (hmac-sha1 (key bytes) (data bytes)) -> string
granite:crypto/core (hmac-sha256 (key bytes) (data bytes)) -> string
wisp:assembler/runtime (wat-to-wasm (wat string)) -> result<list<u8> string>
wisp (marshal (value any)) -> list<u8>
wisp (unmarshal (data list<u8>)) -> any
theater:simple/timer (now) -> u64
theater:simple/timer (set-interval (name string) (ms integer)) -> result<string string>
theater:simple/timer (clear-interval (name string)) -> result<unit string>
theater:simple/terminal (term-write (text string)) -> result<u64 string>
theater:simple/terminal (term-write-err (text string)) -> result<u64 string>
theater:simple/terminal (term-raw (on bool)) -> result<unit string>
theater:simple/terminal (term-size) -> result<tuple<u16 u16> string>
theater:simple/terminal (term-input) -> result<unit string>
theater:simple/tcp (tcp-connect (address string)) -> result<string string>
theater:simple/tcp (tcp-send (connection string) (data bytes)) -> result<u64 string>
theater:simple/tcp (tcp-receive (connection string) (max-bytes integer)) -> result<list<u8> string>
theater:simple/tcp (tcp-close (connection string)) -> result<unit string>
theater:simple/tcp (tcp-peer (connection string)) -> result<string string>
theater:simple/tcp (tcp-is-tls (connection string)) -> result<bool string>
theater:simple/tcp (tcp-peer-cert-sha256 (connection string)) -> result<string string>
theater:simple/tcp (tcp-listen (address string)) -> result<string string>
theater:simple/tcp (tcp-accept (listener string)) -> result<string string>
theater:simple/tcp (tcp-activate (connection string)) -> result<unit string>
theater:simple/tcp (tcp-set-active (connection string) (mode string)) -> result<unit string>
theater:simple/tcp (tcp-transfer (connection string) (actor string)) -> result<unit string>
theater:simple/tcp (tcp-transfer-async (connection string) (actor string)) -> result<unit string>
theater:simple/tcp (tcp-tls-client (connection string) (server-name string)) -> result<unit string>
theater:simple/tcp (tcp-tls-server (connection string)) -> result<unit string>
theater:simple/tcp (tcp-close-listener (listener string)) -> result<unit string>
theater:simple/tcp (tcp-set-read-timeout (ms integer)) -> result<unit string>
theater:simple/tcp (tcp-set-write-timeout (ms integer)) -> result<unit string>
theater:simple/udp (udp-bind (address string)) -> result<string string>
theater:simple/udp (udp-send-to (socket string) (peer string) (data bytes)) -> result<u64 string>
theater:simple/udp (udp-recv-from (socket string) (max-bytes integer)) -> result<tuple<list<u8> string> string>
theater:simple/udp (udp-connect (socket string) (peer string)) -> result<unit string>
theater:simple/udp (udp-send (socket string) (data bytes)) -> result<u64 string>
theater:simple/udp (udp-disconnect (socket string)) -> result<unit string>
theater:simple/udp (udp-connected-peer (socket string)) -> result<option<string> string>
theater:simple/udp (udp-local-addr (socket string)) -> result<string string>
theater:simple/udp (udp-set-active (socket string) (mode string)) -> result<unit string>
theater:simple/udp (udp-set-recv-timeout (socket string) (ms integer)) -> result<unit string>
theater:simple/udp (udp-close (socket string)) -> result<unit string>
theater:simple/process (process-run (program string) [(args list<string>)] [(input bytes)] [(cwd string)] [(env list<list<string>>)]) -> result<run-output string>
theater:simple/process (process-spawn (program string) [(args list<string>)] [(cwd string)] [(env list<list<string>>)]) -> result<string string>
theater:simple/process (process-spawn-pty (program string) (cols integer) (rows integer) [(args list<string>)] [(cwd string)] [(env list<list<string>>)]) -> result<string string>
theater:simple/process (process-write-stdin (process string) (data bytes)) -> result<u64 string>
theater:simple/process (process-close-stdin (process string)) -> result<unit string>
theater:simple/process (process-read (process string) (max-bytes integer) [(ms integer)]) -> result<option<output-chunk> string>
theater:simple/process (process-set-active (process string) (mode string)) -> result<unit string>
theater:simple/process (process-resize (process string) (cols integer) (rows integer)) -> result<unit string>
theater:simple/process (process-status (process string)) -> result<process-status string>
theater:simple/process (process-wait (process string) [(ms integer)]) -> result<process-status string>
theater:simple/process (process-signal (process string) (signal s32)) -> result<unit string>
theater:simple/process (process-kill (process string)) -> result<unit string>
theater:simple/process (process-os-pid (process string)) -> result<u32 string>
theater:simple/process (process-list) -> result<list<string> string>
theater:simple/process (process-transfer (process string) (actor string)) -> result<unit string>
theater:simple/process (process-close (process string)) -> result<unit string>
theater:simple/podman (podman-run (image string) (name string) [(env list<list<string>>)] [(cmd list<string>)] [(mounts list)]) -> result<string string>
theater:simple/podman (podman-stop (name string)) -> result<unit string>
theater:simple/podman (podman-rm (name string) (force bool)) -> result<unit string>
theater:simple/podman (podman-list) -> result<list<container-info> string>
theater:simple/lifecycle (monitor (actor string)) -> result<unit string>
theater:simple/lifecycle (unmonitor (actor string)) -> result<unit string>
theater:simple/lifecycle (link (actor string)) -> result<unit string>
theater:simple/lifecycle (unlink (actor string)) -> result<unit string>
wisp-chain (chain-watch (actor string)) -> result<unit string>
wisp-chain (chain-head (actor string)) -> result<chain-head string>
wisp-chain (chain-tail (actor string) (count integer)) -> result<list<chain-event> string>
wisp-chain (chain-verify (actor string)) -> result<chain-check string>
wisp-chain (chain-unwatch (actor string)) -> result<unit string>
wisp (help [(name string)]) -> string
wisp (events-after (seq integer) [(max s32)] [(mode string)]) -> list
wisp (event-read (cursor string) [(max s32)] [(mode string)]) -> list
wisp (event-ack (cursor string) (seq integer)) -> integer
wisp (event-cursors) -> list
wisp (event-cursor (cursor string)) -> integer
wisp (event-cursor-drop (cursor string)) -> unit
wisp (event-skip) -> unit
wisp (event-head) -> integer
wisp (poll-events [(mode string)]) -> list
wisp (event-buffer (count s32)) -> s32
wisp (handles) -> list
wisp (modules) -> list
wisp (memory-stats) -> list
wisp (step-limit [(steps s32)]) -> s32
")

; The language's own functions. The numeric instructions and casts are worked out below.
(fn core-signatures () string "wisp (+ (a number) (b number)) -> number
wisp (- (a number) (b number)) -> number
wisp (* (a number) (b number)) -> number
wisp (/ (a number) (b number)) -> number
wisp (= (a number) (b number)) -> s32
wisp (< (a number) (b number)) -> s32
wisp (> (a number) (b number)) -> s32
wisp (<= (a number) (b number)) -> s32
wisp (>= (a number) (b number)) -> s32
wisp (not (value any)) -> bool
wisp (equal? (a any) (b any)) -> s32
wisp (error (message string)) -> any
wisp (error-text (error any)) -> string
wisp (list (item any)...) -> list
wisp (car (items list)) -> any
wisp (cdr (items list)) -> list
wisp (cons (item any) (items list)) -> list
wisp (length (items list)) -> s32
wisp (null? (items any)) -> bool
wisp (list-len (items list)) -> s32
wisp (list-get (items list) (index s32)) -> any
wisp (list-push (items list) (item any)) -> list
wisp (tuple (item any)...) -> tuple
wisp (string-append (text string)...) -> string
wisp (string-len (text string)) -> s32
wisp (string-ref (text string) (index s32)) -> s32
wisp (string-index (text string) (find any) [(from s32)]) -> s32
wisp (string=? (a string) (b string)) -> s32
wisp (substring (text string) (from s32) (to s32)) -> string
wisp (bytes->string (data list<u8>)) -> string
wisp (string->bytes (text string)) -> list<u8>
wisp (bytes-slice (data list<u8>) (start s32) (end s32)) -> list<u8>
wisp (bytes-concat (parts list<list<u8>>)) -> list<u8>
wisp (string->s32 (text string)) -> option<s32>
wisp (utf8-length (text string)) -> s32
wisp (utf8-offset (text string) (index s32)) -> s32
wisp (utf8-substring (text string) (from s32) (to s32)) -> string
wisp (hex? (text string)) -> s32
wisp (vector (item any)...) -> vector
wisp (make-vector (size s32) (fill any)) -> vector
wisp (list->vector (items list)) -> vector
wisp (vector->list (vector vector)) -> list
wisp (vector-ref (vector vector) (index s32)) -> any
wisp (vector-set! (vector vector) (index s32) (item any)) -> any
wisp (vector-push! (vector vector) (item any)) -> s32
wisp (vector-pop! (vector vector)) -> any
wisp (vector-length (vector vector)) -> s32
wisp (vector-copy (vector vector)) -> vector
wisp (hash-map (key-then-value any)...) -> map
wisp (map-get (map map) (key any)) -> option<any>
wisp (map-has? (map map) (key any)) -> s32
wisp (map-set! (map map) (key any) (value any)) -> any
wisp (map-delete! (map map) (key any)) -> s32
wisp (map-count (map map)) -> s32
wisp (map-keys (map map)) -> list
wisp (map-values (map map)) -> list
wisp (map->list (map map)) -> list
wisp (map-copy (map map)) -> map
")

(fn text-until ((s string) (at s32) (byte s32)) s32
  (if (i32.ge_s at (string-len s)) at
    (if (i32.eq (string-ref s at) byte) at (text-until s (i32.add at 1) byte))))

; The line of TABLE, from the one that starts at AT on, whose signature is NAME's, or "".
(fn table-signature ((table string) (name string) (at s32)) string
  (if (i32.ge_s at (string-len table)) ""
    (let (end (text-until table at 10))
      (let (from (i32.add (text-until table at 32) 2))
        (let (to (i32.add from (string-len name)))
          (if (if (i32.lt_s to end)
                (if (i32.or (i32.eq (string-ref table to) 32) (i32.eq (string-ref table to) 41))
                  (string=? (substring table from to) name) 0) 0)
            (substring table at end)
            (table-signature table name (i32.add end 1))))))))

(fn one-argument-instruction? ((name string)) s32
  (if (i32.or (cast-type? name) (integer-conversion? name)) 1
    (if (string-len (float-conversion-source name)) 1
      (let (op (substring name 4 (string-len name)))
        (word-of? op " const eqz clz ctz popcnt ")))))
(fn numeric-signature ((name string)) string
  (let (operand (if (cast-type? name) "number" (numeric-operand-type name)))
    (let (result (if (cast-type? name) name (show-type (primitive-result-type name))))
      (string-append (str3 "wasm (" name " (a ") (str3 operand
        (if (one-argument-instruction? name) ")" (str3 ") (b " operand ")")) (string-append ") -> " result))))))

(fn builtin-signature ((name string)) string
  (if (string-prefix? name "pkg:") ""
    (if (host-builtin? name) (table-signature (host-signatures) name 0)
      (if (numeric-primitive? name) (numeric-signature name)
        (table-signature (core-signatures) name 0)))))

; ---- a session's own names ----

; A type or contract as it is written, `any` where there is none.
(fn signature-type ((ty value)) string (if (unknown-type? ty) "any" (show-type ty)))
; (NAME TYPE) for each parameter: PARAMS holds names, or (name type) fields when TYPED. TYPES
; are the types when they come from elsewhere (a contract, a constructor), from FIRST on.
(fn typed-parameters ((params (list value)) (typed s32) (index s32) (out string)) string
  (if (i32.ge_s index (list-len params)) out
    (let (param (list-get params index))
      (typed-parameters params typed (i32.add index 1)
        (string-append out (str3 (string-append " (" (if typed (field-name param) (symbol-name param)))
          " " (string-append (if typed (signature-type (field-type param)) "any") ")")))))))
(fn contract-parameters ((types (list value)) (names (list value)) (index s32) (count s32) (out string)) string
  (if (i32.ge_s index count) out
    (contract-parameters types names (i32.add index 1) count
      (string-append out (str3
        (string-append " (" (if (i32.eq (list-len names) count) (parameter-name (list-get names index))
          (string-append "arg" (show-integer (i32.add index 1)))))
        " " (string-append (signature-type (list-get types index)) ")"))))))
; A closure's parameter is a symbol, and an fn's or a record's field (name type).
(fn parameter-name ((param value)) string
  (if (symbol? param) (symbol-name param) (field-name param)))
(fn parameter-list ((v value)) (list value)
  (value-case v
    ((closure params body env home) params)
    ((typed-function params result body at) params)
    ((generic-function params result body vars constraints at) params)
    (else (list-new value))))

; (NAME (ARG TYPE) ...) -> RESULT for a function V, or NAME : TYPE.
(fn value-signature ((name string) (v value)) string
  (value-case v
    ((closure params body env home) (call-signature name (typed-parameters params 0 0 "") "any"))
    ((typed-function params result body at) (call-signature name (typed-parameters params 1 0 "") (signature-type result)))
    ((generic-function params result body vars constraints at)
      (call-signature name (typed-parameters params 1 0 "") (signature-type result)))
    ((checked-function target types result)
      (call-signature name (contract-parameters types (parameter-list target) 0 (list-len types) "") (signature-type result)))
    ((contracted target c exported provider)
      (let (types (copy-list (items-of c) 1 (list-new value)))
        (let (count (i32.sub (list-len types) 1))
          (call-signature name (contract-parameters types (parameter-list target) 0 count "") (signature-type (list-get types count))))))
    ((constructor type-name id case-name types)
      (call-signature name (contract-parameters types (constructor-names id (list-len types)) 0 (list-len types) "") type-name))
    ((field-reader type-name id index)
      (call-signature name (str3 " (record " type-name ")")
        (signature-type (field-type (list-get (named-type.schema (list-get (global.get $types) id)) index)))))
    ((trait-method trait method) (call-signature name " (argument any)..." "any"))
    ((builtin other)
      (let (line (builtin-signature other))
        (if (string-len line)
          (string-append (string-append "(" name)
            (let (from (i32.add (text-until line 0 32) 2)) (substring line (i32.add from (string-len other)) (string-len line))))
          (call-signature name " (argument any)..." "any"))))
    (else (str3 name " : " (value-type-name v)))))
(fn call-signature ((name string) (parameters string) (result string)) string
  (str3 (str3 "(" name parameters) ") -> " result))
; A record's constructor takes its fields, which have names. A variant case's payload has none.
(fn constructor-names ((id s32) (count s32)) (list value)
  (let (t (list-get (global.get $types) id))
    (if (named-type.variant? t) (list-new value) (named-type.schema t))))

; The type of any value, in words where it has none that can be written.
(fn value-type-name ((v value)) string
  (value-case v
    ((sequence items) (if (list-len items) "list" "unit"))
    ((symbol name) "symbol")
    ((identifier name key home) "symbol")
    ((vector-value items) "vector")
    ((map-value t) "map")
    ((failure message) "error")
    (else
      (let (ty (argument-value-type v))
        (if (i32.or (failed? ty) (unknown-type? ty)) (if (callable? v) "function" "any") (show-type ty))))))

(fn macro-named? ((name string)) s32
  (i32.eq (failed? (lookup-local name (global.get $session-macros) (i32.sub (list-len (global.get $session-macros)) 1))) 0))

; What the session knows of NAME, or "" if nothing here has that name. A session's own
; definition comes before a builtin it hides, as it does when the name is evaluated.
(fn signature-of ((name string)) string
  (let (own (lookup-local name (global.get $bindings) (i32.sub (list-len (global.get $bindings)) 1)))
    (if (failed? own)
      (if (macro-named? name) (str3 (global.get $current-module) " " (string-append name " : macro"))
      (let (found (lookup-root name (list-new binding)))
        (if (failed? found) ""
          (value-case found
            ((builtin builtin-name) (builtin-signature builtin-name))
            (else (str3 "wisp" " " (value-signature name found)))))))
      (let (import (current-import name))
        (str3 (if (i32.lt_s import 0) (global.get $current-module)
                (imported.source (list-get (global.get $current-imports) import)))
          " " (value-signature name own))))))
