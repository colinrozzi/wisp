; rpc.wisp — the REPL's hook into Theater. REPL verbs that call Theater's rpc
; host interface and hand results back as ordinary, inspectable interpreter
; values via `unmarshal`. Requires marshal.wisp (for unmarshal) first.
;
; Each verb is the same uniform shape: evaluate string argument(s), call the
; matching static import, unmarshal the dynamic `value` result. Adding a verb is
; an import declaration + one `apply-*` + one dispatch line + one host-builtin?
; entry. (Wasm imports are static, so each needs its own named call site — but
; the glue is identical.) `call`, whose params are themselves dynamic values,
; needs import-side `any`-argument encoding and is a separate step.

; Flat multi-way dispatch, so adding a host verb is a single clause (no nested-if
; paren juggling). Standard recursive cond over the base compiler's syntax-rules.
(define-syntax cond
  (syntax-rules (else)
    ((_ (else result)) result)
    ((_ (test result) clause ...) (if test result (cond clause ...)))))

; Inbound triggers (timer ticks, spawns, messages) are delivered by Theater
; CALLING an export on this actor (handle-tick, handle-actor-spawn, ...). Because
; the whole session is one live image — evaluate and the callbacks share $bindings
; — a trigger just dispatches to a user-defined handler (on-tick, on-spawn, ...)
; looked up in that env. So "add a handler" is literally "(define (on-tick d) ...)".
; Each firing is buffered in $events so the REPL can see what fired via
; (poll-events): (handler-name result) when the handler ran and succeeded, or
; (handler-name event result) when the event was not handled (no handler, or the
; handler failed). A handled event was delivered already, so it is not kept.
; The buffer keeps the newest $event-limit firings (256; (event-buffer N) changes
; it, 0 turns buffering off) and counts the older ones it drops.
;
; Every firing also gets a sequence number, 1, 2, 3, ... for the life of the
; session ($event-seq is the newest). The buffer holds a run of consecutive
; seqs ending at $event-seq, so a firing's seq is its position plus
; (event-first-seq): no seq is stored. Reading never removes firings: readers
; ask for the firings after a seq, usually through a named cursor ($cursors),
; and acknowledge what they handled. Only the limit drops firings, and a
; reader is told how many it lost. See docs/proposals/SESSION-INBOX.md.
(global $events (list value) mut 0)
(global $event-limit s32 mut 0)
(global $events-dropped s32 mut 0)
(global $event-seq s64 mut 0s64)

; The daemon's wake-up hook: told the new seq after each firing, so a blocked
; `theater-repl wait` can read without polling. Returns at once; it must never
; call back into this actor.
(import wisp-events event-recorded ((seq u64)) unit)

; The seq of the oldest firing in the buffer ($event-seq + 1 when it is empty).
(fn event-first-seq () s64
  (i64.add (i64.sub (global.get $event-seq) (i64.extend_i32_s (list-len (global.get $events)))) 1s64))

(fn firing ((handler string) (event value) (result value) (handled s32)) value
  (sequence
    (if handled (list-push (list-push (list-new value) (text handler)) result)
      (list-push (list-push (list-push (list-new value) (text handler)) event) result))))

; Drop all but the newest $event-limit firings, counting the dropped ones.
(fn trim-events () s32
  (let (excess (i32.sub (list-len (global.get $events)) (global.get $event-limit)))
    (if (i32.gt_s excess 0)
      (begin
        (global.set $events (copy-list (global.get $events) excess (list-new value)))
        (global.set $events-dropped (i32.add (global.get $events-dropped) excess))
        0)
      0)))

; Trimming copies the list, so it runs once the buffer holds twice the limit, not
; on every firing; poll-events and memory-stats trim before they report.
; With buffering off (limit 0) the firing still takes a seq, so readers see it as
; lost rather than never knowing it happened.
(fn record-event ((handler string) (event value) (result value) (handled s32)) s32
  (begin
    (global.set $event-seq (i64.add (global.get $event-seq) 1s64))
    (if (i32.le_s (global.get $event-limit) 0)
      (begin (global.set $events-dropped (i32.add (global.get $events-dropped) 1)) 0)
      (begin
        (global.set $events (list-push (global.get $events) (firing handler event result handled)))
        (if (i32.gt_s (i32.sub (list-len (global.get $events)) (global.get $event-limit)) (global.get $event-limit))
          (trim-events) 0)))
    (event-recorded (u64 (global.get $event-seq)))
    0))

; Dispatch an inbound event to a user handler named `handler` (a 1-arg function
; defined in the session). Resets the step budget (the handler runs fresh), applies
; the handler to the event, records the firing. If no such handler is defined,
; records the event with a "no handler" note so it is still visible. Open and
; close events also update the (handles) table.
(fn dispatch-event ((handler string) (event value)) value
  (begin
    (start-steps)
    (ensure-started)
    (track-event handler event)
    (let (h (lookup handler (list-new binding)))
      (if (failed? h)
        (begin (record-event handler event (text "no handler defined") 0) (nil))
        (let (result (apply-value h (list-push (list-new value) event) (i32.const 0) ""))
          (begin (record-event handler event result (i32.eq (failed? result) 0)) result))))))

; What a trigger export answers for a dispatch: "ok", or "error: MESSAGE" when the
; handler ran and failed (an event with no handler is not a failure). The runtime
; ignores the answer, but it is recorded on the actor's chain, where the daemon
; counts failed calls for theater-repl inspect.
(fn handler-answer ((result value)) string
  (if (failed? result) (string-append "error: " (failure-message result)) "ok"))

; --- handles ---------------------------------------------------------------
; Host resources this session holds open, by kind ("timer", "listener",
; "connection", "process", "channel") and id. The open verbs add an entry on
; success; the close verbs and the close/exit events remove it. Bounded by the
; number of open handles. (handles) lists them.
(record host-handle (kind string) (id string))
(global $handles (list host-handle) mut 0)

(fn handle-index ((hs (list host-handle)) (index s32) (kind string) (id string)) s32
  (if (i32.ge_s index (list-len hs)) -1
    (if (i32.and (string=? kind (host-handle.kind (list-get hs index))) (string=? id (host-handle.id (list-get hs index)))) index
      (handle-index hs (i32.add index 1) kind id))))

(fn drop-handle ((hs (list host-handle)) (index s32) (kind string) (id string) (out (list host-handle))) (list host-handle)
  (if (i32.ge_s index (list-len hs)) out
    (drop-handle hs (i32.add index 1) kind id
      (if (i32.and (string=? kind (host-handle.kind (list-get hs index))) (string=? id (host-handle.id (list-get hs index)))) out
        (list-push out (list-get hs index))))))

(fn open-handle ((kind string) (id string)) s32
  (if (i32.or (i32.eq (string-len id) 0) (i32.ge_s (handle-index (global.get $handles) 0 kind id) 0)) 0
    (begin (global.set $handles (list-push (global.get $handles) (host-handle kind id))) 0)))

(fn close-handle ((kind string) (id string)) s32
  (if (i32.lt_s (handle-index (global.get $handles) 0 kind id) 0) 0
    (begin (global.set $handles (drop-handle (global.get $handles) 0 kind id (list-new host-handle))) 0)))

; The string payload of an (ok id) host result, or "".
(fn ok-id ((result value)) string
  (value-case result
    ((compound ty case-name fields)
      (if (i32.and (string=? case-name "ok") (i32.ge_s (list-len fields) 1)) (as-string (list-get fields 0)) ""))
    (else "")))

; The id an event is about: the event itself, or its first element.
(fn event-id ((event value)) string
  (value-case event
    ((text s) s)
    ((sequence items) (if (list-len items) (as-string (list-get items 0)) ""))
    (else "")))

(fn first-arg ((args (list value))) string
  (if (list-len args) (as-string (list-get args 0)) ""))

; After a host verb ran: record the handle it opened, or forget the one it closed.
; A close forgets the handle whatever the host answered: the caller is done with it.
(fn track-verb ((verb string) (args (list value)) (result value)) s32
  (cond
    ((string=? verb "set-interval") (open-handle "timer" (ok-id result)))
    ((string=? verb "clear-interval") (close-handle "timer" (first-arg args)))
    ((string=? verb "tcp-listen") (open-handle "listener" (ok-id result)))
    ((string=? verb "tcp-close-listener") (close-handle "listener" (first-arg args)))
    ((string=? verb "tcp-connect") (open-handle "connection" (ok-id result)))
    ((string=? verb "tcp-close") (close-handle "connection" (first-arg args)))
    ((string=? verb "tcp-transfer") (close-handle "connection" (first-arg args)))
    ((string=? verb "tcp-transfer-async") (close-handle "connection" (first-arg args)))
    ((string=? verb "process-spawn") (open-handle "process" (ok-id result)))
    ((string=? verb "process-spawn-pty") (open-handle "process" (ok-id result)))
    ((string=? verb "process-close") (close-handle "process" (first-arg args)))
    ((string=? verb "process-transfer") (close-handle "process" (first-arg args)))
    ((string=? verb "msg-open") (open-handle "channel" (ok-id result)))
    ((string=? verb "msg-close-channel") (close-handle "channel" (first-arg args)))
    (else 0)))

; Before an inbound event is dispatched: the same, for handles the peer opened or closed.
(fn track-event ((handler string) (event value)) s32
  (cond
    ((string=? handler "on-connection") (open-handle "connection" (event-id event)))
    ((string=? handler "on-close") (close-handle "connection" (event-id event)))
    ((string=? handler "on-exit") (close-handle "process" (event-id event)))
    ((string=? handler "on-process-transfer") (open-handle "process" (event-id event)))
    ((string=? handler "on-channel-open") (open-handle "channel" (event-id event)))
    ((string=? handler "on-channel-close") (close-handle "channel" (event-id event)))
    (else 0)))

(fn show-handles ((hs (list host-handle)) (index s32) (out (list value))) value
  (if (i32.ge_s index (list-len hs)) (sequence out)
    (show-handles hs (i32.add index 1)
      (list-push out (sequence (list-push (list-push (list-new value)
        (text (host-handle.kind (list-get hs index)))) (text (host-handle.id (list-get hs index)))))))))

(fn apply-handles ((args (list value))) value
  (if (i32.ne (list-len args) 0) (failure "handles expects no arguments")
    (show-handles (global.get $handles) 0 (list-new value))))

(import theater:simple/rpc describe ((actor-id string)) any)
(import theater:simple/rpc exports ((actor-id string)) any)
(import theater:simple/rpc implements ((actor-id string) (interface string)) any)
(import theater:simple/rpc call ((actor-id string) (function string) (params any) (options any)) any)
; self: the actor's own identity + logging. These use only string/unit, so the
; typed import wrapper's result is directly an interp value (no codec needed) —
; the boilerplate shape for a simple-typed host binding.
(import theater:simple/self self () string)
(import theater:simple/self log ((msg string)) unit)
; panic: stop this actor, recording reason in its terminal event (0279)
(import theater:simple/self panic ((reason string)) (result unit string))

; store: content-addressed persistence. These results are compound
; (result<string>, result<list<u8>>, result<option<string>>, result<list<string>>),
; so each uses the raw-CGRF convention: the import is declared with its real typed
; signature (so the interface hash matches Theater) but the args cross as a
; marshalled CGRF blob via `raw-invoke` and the result is bridged by `unmarshal`.
; The typed wrapper the compiler emits for each is unused dead code; we call the
; raw entry point. Adding one is: import line + apply-* (same shape) + dispatch +
; host-builtin? entry — true boilerplate now the convention exists.
(import theater:simple/store new () (result string string))
(import theater:simple/store get ((store-id string) (content-ref string)) (result (list u8) string))
(import theater:simple/store get-by-label ((store-id string) (label string)) (result (option string) string))
(import theater:simple/store list-labels ((store-id string)) (result (list string) string))
; bool/u64 results — now first-class compiler types, so these hashes match Theater.
(import theater:simple/store exists ((store-id string) (content-ref string)) (result bool string))
(import theater:simple/store calculate-total-size ((store-id string)) (result u64 string))
; writers: content crosses as list<u8>, built from a REPL string via str->bytes.
(import theater:simple/store store ((store-id string) (content (list u8))) (result string string))
(import theater:simple/store label ((store-id string) (label-name string) (content-ref string)) (result unit string))
(import theater:simple/store store-at-label ((store-id string) (label-name string) (content (list u8))) (result string string))

; runtime: the actor-management control surface. Its results carry NAMED types
; (record actor-info, variant runtime-error/spawn-failure). We declare those types
; here, exactly matching theater:simple/runtime's pact — the compiler registers them
; as pack typedefs so the Ref-by-name in each signature resolves STRUCTURALLY, making
; our per-function interface hash identical to Theater's. (Pack hashes a record/
; variant by its sorted field/case names + child hashes; declaration order is free.)
; spawn-failure is declared before runtime-error because runtime-error references it.
(variant spawn-failure
  (bad-manifest string) (wasm-fetch string) (handler-registry string)
  (wasm-invalid string) (interface-mismatch string) (missing-interface string)
  (missing-metadata string) (init-failed string) (child-panicked string)
  (child-stopped string) (timeout string) (internal string))
(variant runtime-error
  (permission-denied string) (runtime-unavailable) (actor-not-found string)
  (invalid-argument string) (spawn-failed spawn-failure) (internal string))
(record actor-info (id string) (name string) (parent-id (option string)))

(import theater:simple/runtime list-actors () (result (list actor-info) runtime-error))
(import theater:simple/runtime get-actor-status ((id string)) (result string runtime-error))
(import theater:simple/runtime get-actor-state ((id string)) (result (option (list u8)) runtime-error))
(import theater:simple/runtime get-actor-manifest ((id string)) (result string runtime-error))
(import theater:simple/runtime stop-actor ((id string)) (result unit runtime-error))
(import theater:simple/runtime kill-actor ((id string)) (result unit runtime-error))
(import theater:simple/runtime subscribe-to-spawns () (result unit runtime-error))
(import theater:simple/runtime unsubscribe-from-spawns () (result unit runtime-error))
(import theater:simple/runtime shutdown-runtime () (result unit runtime-error))
; spawn a NEW actor into this (the daemon's) runtime — load a foreign .wasm by
; manifest, optionally with inline wasm-bytes; it lands in the same runtime so it can
; message REPL sessions by actor-id. Signature MUST match the pact exactly (incl.
; init-state: option<value> = (option any)): the runtime handler gates actor
; instantiation on the full runtime-interface hash, so a divergent type here fails to
; load the whole session. The REPL only ever sends init-state as none (encoded as an
; empty option, which a structural decode reads as None regardless of inner tag).
; (spawn-and-wait is a follow-up.)
(import theater:simple/runtime spawn ((manifest string) (init-state (option any)) (wasm-bytes (option (list u8)))) (result string runtime-error))

; wisp-sessions: the theater-repl daemon's session directory (a custom interface the
; daemon provides, like wisp-source). One record per interpreter actor in the
; runtime, however it was spawned: short id, name, actor id (the address msg-send
; takes), and age in seconds (0 if the daemon did not spawn it).
(record session-info (id string) (name string) (actor string) (age-secs u64))
(import wisp-sessions list-sessions () (list session-info))
(import wisp-sessions handler-types () (list string))

; wisp-chain: the theater-repl daemon's chain recorder (chain.pact). It keeps the
; newest 256 events of each actor it watches, as hashes, types and payload sizes
; (never payloads), from the watch until the actor stops.
(record chain-event (hash string) (parent string) (event-type string) (data-bytes s32))
(record chain-head (hash string) (count s32) (recording bool))
(record chain-check (ok bool) (count s32) (kept s32) (dropped s32) (breaks s32) (from-root bool))
(import wisp-chain watch ((actor string)) (result unit string))
(import wisp-chain unwatch ((actor string)) (result unit string))
(import wisp-chain head ((actor string)) (result chain-head string))
(import wisp-chain tail ((actor string) (n s32)) (result (list chain-event) string))
(import wisp-chain verify ((actor string)) (result chain-check string))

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
; theater:simple/random: the OS's randomness (getrandom)
(import theater:simple/random random-bytes ((len u32)) (result (list u8) string))
; granite-crypto (github.com/colinrozzi/granite-crypto, pinned in
; wisp/actor/granite-crypto.toml): composed into this module at build time
; (legacy-host/src/granite_crypto.rs), so these are internal calls, never host calls,
; and the built actor has no such import.
(import granite:crypto/core sha256 ((data (list u8))) (list u8))
(import granite:crypto/core hmac-sha1 ((key (list u8)) (data (list u8))) (list u8))
(import granite:crypto/core hmac-sha256 ((key (list u8)) (data (list u8))) (list u8))
(import granite:crypto/core ed25519-verify ((public (list u8)) (signature (list u8)) (message (list u8))) bool)
(import granite:crypto/core scrypt-line ((password (list u8)) (salt (list u8))) (option string))
(import granite:crypto/core scrypt-check-line ((password (list u8)) (line string)) bool)
(import granite:crypto/core vapid-signing-input ((audience string) (subject string) (exp u64)) string)
(import granite:crypto/core vapid-header ((signing-input string) (signature (list u8)) (public string)) string)

; message-server: inter-actor messaging. Clean string/list<u8>/result shapes; the
; message bodies cross as list<u8> via str->bytes. (send/request target ANOTHER
; actor, so they need a peer to exercise; register/list-requests are self-contained.)
(import theater:simple/message-server-host register () (result unit string))
(import theater:simple/message-server-host send ((actor-id string) (msg (list u8))) (result unit string))
(import theater:simple/message-server-host request ((actor-id string) (msg (list u8))) (result (list u8) string))
(import theater:simple/message-server-host list-outstanding-requests () (list string))
(import theater:simple/message-server-host respond-to-request ((request-id string) (response (list u8))) (result unit string))
(import theater:simple/message-server-host cancel-request ((request-id string)) (result unit string))
(import theater:simple/message-server-host open-channel ((actor-id string) (initial-msg (list u8))) (result string string))
(import theater:simple/message-server-host send-on-channel ((channel-id string) (msg (list u8))) (result unit string))
(import theater:simple/message-server-host close-channel ((channel-id string)) (result unit string))

; assembler (wisp:assembler/runtime): compile WAT text to a wasm byte vector —
; directly useful inside a Wisp REPL.
(import wisp:assembler/runtime wat-to-wasm ((wat string)) (result (list u8) string))

; timer: now() reads the clock (bare u64); set-interval/clear-interval drive the
; actor's tick callback.
(import theater:simple/timer now () u64)
(import theater:simple/timer set-interval ((name string) (interval-ms u64)) (result string string))
(import theater:simple/timer clear-interval ((name string)) (result unit string))

; filesystem: read/write files and dirs. Named types like runtime; filesystem.exists
; collides with store.exists by bare name — the raw symbol is now interface-qualified
; so both coexist (this interface is the proof of that compiler change).
(variant filesystem-error
  (not-found string) (permission-denied string) (already-exists string)
  (not-a-directory string) (is-a-directory string) (invalid-path string) (io-error string))
(record dir-entry (name string) (is-dir bool))
(record file-metadata (size u64) (is-dir bool) (read-only bool))
(import theater:simple/filesystem read-file ((path string)) (result (list u8) filesystem-error))
(import theater:simple/filesystem exists ((path string)) (result bool filesystem-error))
(import theater:simple/filesystem list-dir ((path string)) (result (list dir-entry) filesystem-error))
(import theater:simple/filesystem metadata ((path string)) (result file-metadata filesystem-error))
(import theater:simple/filesystem write-file ((path string) (content (list u8))) (result unit filesystem-error))
(import theater:simple/filesystem append-file ((path string) (content (list u8))) (result unit filesystem-error))
(import theater:simple/filesystem delete-file ((path string)) (result unit filesystem-error))
(import theater:simple/filesystem create-dir ((path string)) (result unit filesystem-error))
(import theater:simple/filesystem remove-dir ((path string)) (result unit filesystem-error))
(import theater:simple/filesystem sync-file ((path string)) (result unit filesystem-error))
(import theater:simple/filesystem sync-dir ((path string)) (result unit filesystem-error))
(import theater:simple/filesystem rename ((from string) (to string)) (result unit filesystem-error))
(import theater:simple/filesystem write-file-durable ((path string) (content (list u8))) (result unit filesystem-error))

; terminal: stdio + tty control. Exercises u16 (get-size tuple) and bool (set-raw).
(import theater:simple/terminal write-stdout ((data (list u8))) (result u64 string))
(import theater:simple/terminal write-stderr ((data (list u8))) (result u64 string))
(import theater:simple/terminal set-raw-mode ((enabled bool)) (result unit string))
(import theater:simple/terminal get-size () (result (tuple u16 u16) string))
(import theater:simple/terminal enable-input () (result unit string))

; http-client: outbound HTTP. The request is a RECORD argument (the first record
; ARG we marshal), built via marshal-record; the response record (u16 status)
; comes back through unmarshal/register-on-arrival.
(record http-header (name string) (value string))
(record http-request (method string) (url string) (headers (list http-header)) (body (option (list u8))))
(record http-response (status u16) (headers (list http-header)) (body (option (list u8))))
(import theater:simple/http-client request ((req http-request)) (result http-response string))

; tcp: raw sockets. Mechanical string/list<u8>/u64/bool shapes (receive's max-bytes
; is a u32 arg). tcp.send collides with message-server.send by bare name — the
; qualified raw symbols keep them distinct.
(import theater:simple/tcp connect ((address string)) (result string string))
(import theater:simple/tcp listen ((address string)) (result string string))
(import theater:simple/tcp accept ((listener-id string)) (result string string))
(import theater:simple/tcp activate ((connection-id string)) (result unit string))
(import theater:simple/tcp set-active ((connection-id string) (mode string)) (result unit string))
(import theater:simple/tcp transfer ((connection-id string) (target-actor string)) (result unit string))
(import theater:simple/tcp transfer-async ((connection-id string) (target-actor string)) (result unit string))
(import theater:simple/tcp peer-address ((connection-id string)) (result string string))
(import theater:simple/tcp is-tls ((connection-id string)) (result bool string))
(import theater:simple/tcp send ((connection-id string) (data (list u8))) (result u64 string))
(import theater:simple/tcp receive ((connection-id string) (max-bytes u32)) (result (list u8) string))
(import theater:simple/tcp set-read-timeout ((timeout-ms u64)) (result unit string))
(import theater:simple/tcp set-write-timeout ((timeout-ms u64)) (result unit string))
(import theater:simple/tcp close ((connection-id string)) (result unit string))
(import theater:simple/tcp close-listener ((listener-id string)) (result unit string))
(import theater:simple/tcp upgrade-to-tls-server ((connection-id string)) (result unit string))
(import theater:simple/tcp upgrade-to-tls-client ((connection-id string) (server-name string)) (result unit string))
; udp: raw datagram sockets (theater:simple/udp). bind -> socket-id; send-to/recv-from
; for connectionless, or connect()+send()/recv-from() to filter a single peer.
(import theater:simple/udp bind ((address string)) (result string string))
(import theater:simple/udp close ((socket-id string)) (result unit string))
(import theater:simple/udp connect ((socket-id string) (peer string)) (result unit string))
(import theater:simple/udp disconnect ((socket-id string)) (result unit string))
(import theater:simple/udp local-addr ((socket-id string)) (result string string))
(import theater:simple/udp connected-peer ((socket-id string)) (result (option string) string))
(import theater:simple/udp send-to ((socket-id string) (peer string) (data (list u8))) (result u64 string))
(import theater:simple/udp send ((socket-id string) (data (list u8))) (result u64 string))
(import theater:simple/udp recv-from ((socket-id string) (max-bytes u32)) (result (tuple (list u8) string) string))
(import theater:simple/udp set-active ((socket-id string) (mode string)) (result unit string))
(import theater:simple/udp set-recv-timeout ((socket-id string) (timeout-ms u64)) (result unit string))

; process: native OS processes (theater:simple/process). spawn takes a spawn-spec
; record (built via marshal-record, like podman's container-spec); run takes
; (spawn-spec, stdin bytes, option<u64> timeout), so there the spec rides as a
; registered aggregate (element 0 of the arg tuple) — the (record spawn-spec ...)
; decl registers it, and packr decodes a Record node structurally whether it is the
; sole arg or nested. The rest are string/bytes/int shapes on an opaque process-id.
; PTY: process-spawn-pty sets spawn-spec.pty = some(cols,rows) and process-resize
; sends (u16,u16) — u16 crosses via the u16-value marshal path (see as-u16). Active
; output/exit arrive via the process-client exports (on-output/on-exit, see
; actor.wisp) drained by poll-events. Records declared so import hashes match the pact.
(record spawn-spec (program string) (args (list string)) (cwd (option string))
  (env (list (tuple string string))) (clear-env bool) (pty (option (tuple u16 u16)))
  (stdin string) (stdout string) (stderr string))
(record process-status (running bool) (exit-code (option s32)) (signal (option s32)))
(record output-chunk (stream string) (data (list u8)))
(record run-output (status process-status) (stdout (list u8)) (stderr (list u8)) (truncated bool))
(import theater:simple/process spawn ((spec spawn-spec)) (result string string))
(import theater:simple/process run ((spec spawn-spec) (input (list u8)) (timeout-ms (option u64))) (result run-output string))
(import theater:simple/process write-stdin ((process-id string) (data (list u8))) (result u64 string))
(import theater:simple/process close-stdin ((process-id string)) (result unit string))
(import theater:simple/process read ((process-id string) (max-bytes u32) (timeout-ms (option u64))) (result (option output-chunk) string))
(import theater:simple/process set-active ((process-id string) (mode string)) (result unit string))
(import theater:simple/process resize ((process-id string) (cols u16) (rows u16)) (result unit string))
(import theater:simple/process signal ((process-id string) (sig s32)) (result unit string))
(import theater:simple/process kill ((process-id string)) (result unit string))
(import theater:simple/process status ((process-id string)) (result process-status string))
(import theater:simple/process wait ((process-id string) (timeout-ms (option u64))) (result process-status string))
(import theater:simple/process os-pid ((process-id string)) (result u32 string))
(import theater:simple/process list () (result (list string) string))
(import theater:simple/process close ((process-id string)) (result unit string))
(import theater:simple/process transfer ((process-id string) (target-actor string)) (result unit string))

; podman: container management. run takes a container-spec record (built via
; marshal-record); list returns container-info records.
(record mount-spec (source string) (target string) (read-only bool))
(record container-spec (image string) (name string) (env (list (tuple string string)))
  (mounts (list mount-spec)) (cmd (list string)) (tty bool) (interactive bool))
(record container-info (id string) (name string) (image string) (status string) (exit-code s32))
(import theater:simple/podman run ((spec container-spec)) (result string string))
(import theater:simple/podman stop ((name string)) (result unit string))
(import theater:simple/podman rm ((name string) (force bool)) (result unit string))
(import theater:simple/podman list () (result (list container-info) string))

; lifecycle: attach a relationship to another actor (the "subject"), self-service.
; link/unlink = fate-sharing (no callback); monitor/unmonitor = watch the subject's
; chain, delivered to our exported handle-actor-event (-> on-actor-event handler).
; monitor-filtered (subject + a packr Pattern) is a follow-up: it needs the Pattern
; value built in Wisp, so it is omitted here.
(import theater:simple/lifecycle monitor ((subject string)) (result unit string))
(import theater:simple/lifecycle unmonitor ((subject string)) (result unit string))
(import theater:simple/lifecycle link ((subject string)) (result unit string))
(import theater:simple/lifecycle unlink ((subject string)) (result unit string))

; Names the evaluator routes to the Theater bridge rather than ordinary builtins.
(fn host-builtin? ((name string)) s32
  (cond
    ((string=? name "self") 1)
    ((string=? name "log") 1)
    ((string=? name "panic") 1)
    ((string=? name "start-arg") 1)
    ((string=? name "start-outcome") 1)
    ((string=? name "call") 1)
    ((string=? name "describe") 1)
    ((string=? name "exports") 1)
    ((string=? name "implements") 1)
    ((string=? name "store-new") 1)
    ((string=? name "store-get") 1)
    ((string=? name "store-get-by-label") 1)
    ((string=? name "store-list-labels") 1)
    ((string=? name "store-exists") 1)
    ((string=? name "store-size") 1)
    ((string=? name "store-put") 1)
    ((string=? name "store-label") 1)
    ((string=? name "store-put-at") 1)
    ((string=? name "list-actors") 1)
    ((string=? name "actor-status") 1)
    ((string=? name "actor-state") 1)
    ((string=? name "actor-manifest") 1)
    ((string=? name "stop-actor") 1)
    ((string=? name "kill-actor") 1)
    ((string=? name "subscribe-spawns") 1)
    ((string=? name "unsubscribe-spawns") 1)
    ((string=? name "shutdown-runtime") 1)
    ((string=? name "spawn-actor") 1)
    ((string=? name "sessions") 1)
    ((string=? name "handler-types") 1)
    ((string=? name "chain-watch") 1)
    ((string=? name "chain-unwatch") 1)
    ((string=? name "chain-head") 1)
    ((string=? name "chain-tail") 1)
    ((string=? name "chain-verify") 1)
    ((string=? name "sha256") 1)
    ((string=? name "key-new") 1)
    ((string=? name "key-public") 1)
    ((string=? name "key-list") 1)
    ((string=? name "sign") 1)
    ((string=? name "totp-check") 1)
    ((string=? name "verify") 1)
    ((string=? name "p256-key-new") 1)
    ((string=? name "p256-public") 1)
    ((string=? name "vapid-header") 1)
    ((string=? name "webpush-encrypt") 1)
    ((string=? name "x25519-key-new") 1)
    ((string=? name "x25519-public") 1)
    ((string=? name "seal") 1)
    ((string=? name "open") 1)
    ((string=? name "scrypt-hash") 1)
    ((string=? name "scrypt-check") 1)
    ((string=? name "random-bytes") 1)
    ((string=? name "hmac-sha1") 1)
    ((string=? name "hmac-sha256") 1)
    ((string=? name "msg-register") 1)
    ((string=? name "msg-send") 1)
    ((string=? name "msg-request") 1)
    ((string=? name "msg-list-requests") 1)
    ((string=? name "msg-respond") 1)
    ((string=? name "msg-cancel") 1)
    ((string=? name "msg-open") 1)
    ((string=? name "msg-send-channel") 1)
    ((string=? name "msg-close-channel") 1)
    ((string=? name "wat-to-wasm") 1)
    ((string=? name "now") 1)
    ((string=? name "set-interval") 1)
    ((string=? name "clear-interval") 1)
    ((string=? name "fs-read") 1)
    ((string=? name "fs-read-text") 1)
    ((string=? name "fs-exists") 1)
    ((string=? name "fs-list") 1)
    ((string=? name "fs-meta") 1)
    ((string=? name "fs-write") 1)
    ((string=? name "fs-append") 1)
    ((string=? name "fs-delete") 1)
    ((string=? name "fs-mkdir") 1)
    ((string=? name "fs-rmdir") 1)
    ((string=? name "fs-sync") 1)
    ((string=? name "fs-sync-dir") 1)
    ((string=? name "fs-rename") 1)
    ((string=? name "fs-write-durable") 1)
    ((string=? name "term-write") 1)
    ((string=? name "term-write-err") 1)
    ((string=? name "term-raw") 1)
    ((string=? name "term-size") 1)
    ((string=? name "term-input") 1)
    ((string=? name "http-get") 1)
    ((string=? name "http-req") 1)
    ((string=? name "poll-events") 1)
    ((string=? name "events-after") 1)
    ((string=? name "event-head") 1)
    ((string=? name "event-cursor") 1)
    ((string=? name "event-ack") 1)
    ((string=? name "event-read") 1)
    ((string=? name "event-cursors") 1)
    ((string=? name "event-cursor-drop") 1)
    ((string=? name "event-buffer") 1)
    ((string=? name "step-limit") 1)
    ((string=? name "handles") 1)
    ((string=? name "memory-stats") 1)
    ((string=? name "help") 1)
    ((string=? name "marshal") 1)
    ((string=? name "unmarshal") 1)
    ((string=? name "tcp-connect") 1)
    ((string=? name "udp-bind") 1)
    ((string=? name "udp-close") 1)
    ((string=? name "udp-connect") 1)
    ((string=? name "udp-disconnect") 1)
    ((string=? name "udp-local-addr") 1)
    ((string=? name "udp-connected-peer") 1)
    ((string=? name "udp-send-to") 1)
    ((string=? name "udp-send") 1)
    ((string=? name "udp-recv-from") 1)
    ((string=? name "udp-set-active") 1)
    ((string=? name "udp-set-recv-timeout") 1)
    ((string=? name "process-spawn") 1)
    ((string=? name "process-run") 1)
    ((string=? name "process-write-stdin") 1)
    ((string=? name "process-close-stdin") 1)
    ((string=? name "process-read") 1)
    ((string=? name "process-set-active") 1)
    ((string=? name "process-spawn-pty") 1)
    ((string=? name "process-resize") 1)
    ((string=? name "process-signal") 1)
    ((string=? name "process-kill") 1)
    ((string=? name "process-status") 1)
    ((string=? name "process-wait") 1)
    ((string=? name "process-os-pid") 1)
    ((string=? name "process-list") 1)
    ((string=? name "process-close") 1)
    ((string=? name "process-transfer") 1)
    ((string=? name "tcp-listen") 1)
    ((string=? name "tcp-accept") 1)
    ((string=? name "tcp-activate") 1)
    ((string=? name "tcp-set-active") 1)
    ((string=? name "tcp-transfer") 1)
    ((string=? name "tcp-transfer-async") 1)
    ((string=? name "tcp-peer") 1)
    ((string=? name "tcp-is-tls") 1)
    ((string=? name "tcp-send") 1)
    ((string=? name "tcp-receive") 1)
    ((string=? name "tcp-set-read-timeout") 1)
    ((string=? name "tcp-set-write-timeout") 1)
    ((string=? name "tcp-close") 1)
    ((string=? name "tcp-close-listener") 1)
    ((string=? name "tcp-tls-server") 1)
    ((string=? name "tcp-tls-client") 1)
    ((string=? name "podman-run") 1)
    ((string=? name "podman-stop") 1)
    ((string=? name "podman-rm") 1)
    ((string=? name "podman-list") 1)
    ((string=? name "monitor") 1)
    ((string=? name "unmonitor") 1)
    ((string=? name "link") 1)
    ((string=? name "unlink") 1)
    (else 0)))

(fn string-arg? ((v value)) s32 (value-case v ((text s) 1) (else 0)))
(fn as-string ((v value)) string (value-case v ((text s) s) (else "")))

; Self-targeted blocking RPC wedges the session: exports/implements/call and
; get-actor-state round-trip a request into the target actor and wait for its
; reply, but this actor is busy in the current eval and can never service its
; own inbound request — it hangs forever, and every later eval queues behind it.
; Guard those verbs on self with a clear error. describe and actor-status are
; served from runtime metadata (no call into the actor), so they are safe.
(fn self? ((aid string)) s32 (string=? aid (self)))

(fn apply-describe ((args (list value))) value
  (if (i32.ne (list-len args) 1) (failure "describe expects (describe actor-id)")
    (if (string-arg? (list-get args 0)) (unmarshal (describe (as-string (list-get args 0))))
      (failure "describe expects a string actor id"))))

(fn apply-exports ((args (list value))) value
  (if (i32.ne (list-len args) 1) (failure "exports expects (exports actor-id)")
    (if (string-arg? (list-get args 0))
      (if (self? (as-string (list-get args 0)))
        (failure "exports on self deadlocks (self-RPC); use (describe (self)) for your own exports")
        (unmarshal (exports (as-string (list-get args 0)))))
      (failure "exports expects a string actor id"))))

(fn apply-implements ((args (list value))) value
  (if (i32.ne (list-len args) 2) (failure "implements expects (implements actor-id interface)")
    (if (i32.and (string-arg? (list-get args 0)) (string-arg? (list-get args 1)))
      (if (self? (as-string (list-get args 0)))
        (failure "implements on self deadlocks (self-RPC); use (describe (self))")
        (unmarshal (implements (as-string (list-get args 0)) (as-string (list-get args 1)))))
      (failure "implements expects two strings: actor id and interface"))))

; (call actor-id function arg...) -> calls function on actor-id with the args as
; Pack params (a Tuple), returns the result as an inspectable value. params are
; built in Wisp via marshal (which nests the tuple correctly), so no per-arg
; splicing is needed; call-raw hands the whole encoded args tuple to the import.
(fn args-from ((args (list value)) (i s32) (acc (list value))) (list value)
  (if (i32.ge_s i (list-len args)) acc
    (args-from args (i32.add i (i32.const 1)) (list-push acc (list-get args i)))))

(fn apply-call ((args (list value))) value
  (if (i32.lt_s (list-len args) (i32.const 2)) (failure "call expects (call actor-id function arg ...)")
    (if (i32.and (string-arg? (list-get args 0)) (string-arg? (list-get args 1)))
      (if (self? (as-string (list-get args 0)))
        (failure "call on self deadlocks (an actor cannot call itself mid-eval); target another actor")
        (let (params (sequence (args-from args (i32.const 2) (list-new value))))
          (let (full (sequence (list-push (list-push (list-push (list-push (list-new value)
                       (list-get args 0)) (list-get args 1)) params) (sequence (list-new value)))))
            (unmarshal (call-raw (marshal full))))))
      (failure "call expects actor-id and function as strings"))))

; Simple-typed host bindings: the typed wrapper's result is already an interp
; value (string -> text, unit -> nil), so no marshal/unmarshal needed.
(fn apply-self ((args (list value))) value
  (if (i32.ne (list-len args) 0) (failure "self expects no arguments")
    (text (self))))
(fn apply-log ((args (list value))) value
  (if (i32.ne (list-len args) 1) (failure "log expects (log message)")
    (if (string-arg? (list-get args 0))
      (begin (log (utf8-safe (as-string (list-get args 0)))) (nil))
      (failure "log expects a string message"))))

; (panic reason): this actor panics, as for a trap: Theater stops it, and its
; terminal event is panicked: reason (0279). The call returns first.
(fn apply-panic ((args (list value))) value
  (if (one-str? args) (unmarshal (raw-invoke "theater:simple/self" "panic" (marshal (list-get args 0)))) (failure "panic expects a reason string")))

; A start file's configuration (0290): the "arg KEY VALUE" lines of the manifest's
; initial_state, set once at init and never by a verb, so they come only from the
; manifest (lux). (start-arg KEY) is the value, or a failure naming the missing key.
; As with embedded sources, the lists exist only after the first arg: test the count.
(global $start-arg-count s32 mut 0)
(global $start-arg-keys (list string) mut 0)
(global $start-arg-values (list string) mut 0)
(fn start-arg-add ((key string) (v string)) s32
  (begin
    (if (i32.eq (global.get $start-arg-count) 0)
      (begin
        (global.set $start-arg-keys (list-new string))
        (global.set $start-arg-values (list-new string))
        0)
      0)
    (global.set $start-arg-keys (list-push (global.get $start-arg-keys) key))
    (global.set $start-arg-values (list-push (global.get $start-arg-values) v))
    (global.set $start-arg-count (i32.add (global.get $start-arg-count) 1))
    0))
(fn start-arg-at ((key string) (i s32)) value
  (if (i32.ge_s i (global.get $start-arg-count))
    (failure (string-append "no start arg: " key))
    (if (string=? key (list-get (global.get $start-arg-keys) i))
      (text (list-get (global.get $start-arg-values) i))
      (start-arg-at key (i32.add i 1)))))
(fn start-arg-has? ((key string)) s32 (i32.eq (failed? (start-arg-at key 0)) 0))
; How the start file named by initial_state went (0290): "" before it has run,
; "ready", or "failed REASON". The actor's start-run sets it; (start-outcome) reads
; it, so a daemon that started the actor from a manifest can tell (boot.rs).
(global $start-outcome string mut 0)
(fn start-outcome-set ((s string)) s32 (begin (global.set $start-outcome s) 0))
(fn apply-start-outcome ((args (list value))) value
  (if (i32.ne (list-len args) 0) (failure "start-outcome expects no arguments")
    (text (if (string-len (global.get $start-outcome)) (global.get $start-outcome) ""))))
(fn apply-start-arg ((args (list value))) value
  (if (one-str? args) (start-arg-at (as-string (list-get args 0)) 0)
    (failure "start-arg expects a key string")))

; store verbs (raw-CGRF convention). Each marshals its string args into a CGRF
; tuple, calls the matching raw import, and unmarshals the compound result. The
; import name passed to raw-invoke is a literal (Wasm imports are static), so each
; verb has its own call site — otherwise identical.
(fn all-strings? ((args (list value)) (i s32)) s32
  (if (i32.ge_s i (list-len args)) 1
    (if (string-arg? (list-get args i)) (all-strings? args (i32.add i (i32.const 1))) 0)))
(fn arg-tuple ((args (list value))) any (marshal (sequence args)))

; Convert a REPL string value into a list<u8> value (typed-list of byte-value),
; so string payloads can cross as list<u8> (store content, message bodies). The
; element template is (symbol "u8") — the same descriptor unmarshal-array uses —
; so marshal routes it to the packed Array node (tag-of-type reads symbol-name,
; which is "" for a bare byte-value, so the template must be the symbol). The
; string is byte-indexed; length is the u32 at the head of its [len][bytes] buffer.
(fn str-to-bytes ((v value)) value
  (value-case v
    ; packed: a string already has the [len][data] layout (0157)
    ((text s) (bytes s))
    ; An existing byte list passes through, so the very bytes an on-data event
    ; delivered can be relayed without a lossy round-trip through a string.
    ((typed-list element items) (typed-list (symbol "u8") items))
    ((bytes b) v)
    (else (typed-list (symbol "u8") (list-new value)))))


(fn apply-store-new ((args (list value))) value
  (if (i32.ne (list-len args) 0) (failure "store-new expects no arguments")
    (unmarshal (raw-invoke "theater:simple/store" "new" (arg-tuple (list-new value))))))

(fn apply-store-get ((args (list value))) value
  (if (i32.ne (list-len args) 2) (failure "store-get expects (store-get store-id content-ref)")
    (if (all-strings? args 0) (unmarshal (raw-invoke "theater:simple/store" "get" (arg-tuple args)))
      (failure "store-get expects two strings: store id and content ref"))))

(fn apply-store-get-by-label ((args (list value))) value
  (if (i32.ne (list-len args) 2) (failure "store-get-by-label expects (store-get-by-label store-id label)")
    (if (all-strings? args 0) (unmarshal (raw-invoke "theater:simple/store" "get-by-label" (arg-tuple args)))
      (failure "store-get-by-label expects two strings: store id and label"))))

(fn apply-store-list-labels ((args (list value))) value
  (if (i32.ne (list-len args) 1) (failure "store-list-labels expects (store-list-labels store-id)")
    (if (all-strings? args 0) (unmarshal (raw-invoke "theater:simple/store" "list-labels" (arg-tuple args)))
      (failure "store-list-labels expects one string: store id"))))

(fn apply-store-exists ((args (list value))) value
  (if (i32.ne (list-len args) 2) (failure "store-exists expects (store-exists store-id content-ref)")
    (if (all-strings? args 0) (unmarshal (raw-invoke "theater:simple/store" "exists" (arg-tuple args)))
      (failure "store-exists expects two strings: store id and content ref"))))

(fn apply-store-size ((args (list value))) value
  (if (i32.ne (list-len args) 1) (failure "store-size expects (store-size store-id)")
    (if (all-strings? args 0) (unmarshal (raw-invoke "theater:simple/store" "calculate-total-size" (arg-tuple args)))
      (failure "store-size expects one string: store id"))))

; writers: the content string becomes a list<u8> via str-to-bytes before marshal.
(fn apply-store-put ((args (list value))) value
  (if (i32.ne (list-len args) 2) (failure "store-put expects (store-put store-id content)")
    (if (i32.and (string-arg? (list-get args 0)) (string-arg? (list-get args 1)))
      (unmarshal (raw-invoke "theater:simple/store" "store"
        (marshal (sequence (list-push (list-push (list-new value)
          (list-get args 0)) (str-to-bytes (list-get args 1)))))))
      (failure "store-put expects two strings: store id and content"))))

(fn apply-store-label ((args (list value))) value
  (if (i32.ne (list-len args) 3) (failure "store-label expects (store-label store-id label content-ref)")
    (if (all-strings? args 0) (unmarshal (raw-invoke "theater:simple/store" "label" (arg-tuple args)))
      (failure "store-label expects three strings: store id, label, content ref"))))

(fn apply-store-put-at ((args (list value))) value
  (if (i32.ne (list-len args) 3) (failure "store-put-at expects (store-put-at store-id label content)")
    (if (all-strings? args 0)
      (unmarshal (raw-invoke "theater:simple/store" "store-at-label"
        (marshal (sequence (list-push (list-push (list-push (list-new value)
          (list-get args 0)) (list-get args 1)) (str-to-bytes (list-get args 2)))))))
      (failure "store-put-at expects three strings: store id, label, content"))))

; runtime verbs. list-actors takes no args (empty-tuple blob; host ignores input).
; The single-id verbs marshal the BARE string (runtime's parse_target wants a
; Value::String, not a 1-tuple) — a reminder that arg shaping is per-host, not
; universal. Results unmarshal to inspectable values (actor-info records; a
; runtime-error open-variant on failure).
(fn apply-runtime-list-actors ((args (list value))) value
  (if (i32.ne (list-len args) 0) (failure "list-actors expects no arguments")
    (unmarshal (raw-invoke "theater:simple/runtime" "list-actors" (arg-tuple (list-new value))))))

(fn apply-runtime-status ((args (list value))) value
  (if (i32.ne (list-len args) 1) (failure "actor-status expects (actor-status id)")
    (if (string-arg? (list-get args 0))
      (unmarshal (raw-invoke "theater:simple/runtime" "get-actor-status" (marshal (list-get args 0))))
      (failure "actor-status expects a string actor id"))))

(fn apply-runtime-stop ((args (list value))) value
  (if (i32.ne (list-len args) 1) (failure "stop-actor expects (stop-actor id)")
    (if (string-arg? (list-get args 0))
      (unmarshal (raw-invoke "theater:simple/runtime" "stop-actor" (marshal (list-get args 0))))
      (failure "stop-actor expects a string actor id"))))

(fn apply-runtime-state ((args (list value))) value
  (if (i32.ne (list-len args) 1) (failure "actor-state expects (actor-state id)")
    (if (string-arg? (list-get args 0))
      (if (self? (as-string (list-get args 0)))
        (failure "actor-state on self deadlocks (an actor cannot read its own state mid-eval); query another actor")
        (unmarshal (raw-invoke "theater:simple/runtime" "get-actor-state" (marshal (list-get args 0)))))
      (failure "actor-state expects a string actor id"))))

(fn apply-runtime-manifest ((args (list value))) value
  (if (i32.ne (list-len args) 1) (failure "actor-manifest expects (actor-manifest id)")
    (if (string-arg? (list-get args 0))
      (unmarshal (raw-invoke "theater:simple/runtime" "get-actor-manifest" (marshal (list-get args 0))))
      (failure "actor-manifest expects a string actor id"))))

(fn apply-runtime-kill ((args (list value))) value
  (if (i32.ne (list-len args) 1) (failure "kill-actor expects (kill-actor id)")
    (if (string-arg? (list-get args 0))
      (unmarshal (raw-invoke "theater:simple/runtime" "kill-actor" (marshal (list-get args 0))))
      (failure "kill-actor expects a string actor id"))))

(fn apply-runtime-subscribe ((args (list value))) value
  (if (i32.ne (list-len args) 0) (failure "subscribe-spawns expects no arguments")
    (unmarshal (raw-invoke "theater:simple/runtime" "subscribe-to-spawns" (arg-tuple (list-new value))))))

(fn apply-runtime-unsubscribe ((args (list value))) value
  (if (i32.ne (list-len args) 0) (failure "unsubscribe-spawns expects no arguments")
    (unmarshal (raw-invoke "theater:simple/runtime" "unsubscribe-from-spawns" (arg-tuple (list-new value))))))

(fn apply-runtime-shutdown ((args (list value))) value
  (if (i32.ne (list-len args) 0) (failure "shutdown-runtime expects no arguments")
    (unmarshal (raw-invoke "theater:simple/runtime" "shutdown-runtime" (arg-tuple (list-new value))))))
; option<list<u8>> helpers (init-state / wasm-bytes). none, or some wrapping bytes
; (a string is coerced to bytes via str-to-bytes, so wasm can be passed inline).
(fn opt-bytes-none () value
  (compound (unary-type "option" (unary-type "list" (symbol "u8"))) "none" (list-new value)))
(fn opt-bytes-some ((v value)) value
  (compound (unary-type "option" (unary-type "list" (symbol "u8"))) "some"
    (list-push (list-new value) (str-to-bytes v))))
; (spawn-actor manifest-ref [wasm-bytes]) -> actor-id. Loads a NEW actor into the
; daemon runtime. manifest-ref is a REFERENCE the runtime resolves (a path to a
; .toml — not inline TOML); the manifest's `package` is likewise resolved unless
; wasm-bytes are supplied inline (a byte list, e.g. from fs-read, or a string), which
; bypass package resolution. Relative paths aren't resolved, so use absolute ones.
; init-state is always none here. The actor shares this runtime, so it can message
; REPL sessions (and vice versa) by actor-id. The runtime names the actor after the
; manifest's `name`; if it is an interpreter, that name is how `theater-repl eval
; NAME` reaches it, so give each manifest you spawn its own name (several spawns of
; one manifest share a name, and only their ids tell them apart).
(fn apply-spawn-actor ((args (list value))) value
  (let (n (list-len args))
    (if (i32.or (i32.lt_s n 1) (i32.gt_s n 2)) (failure "spawn-actor expects (spawn-actor manifest-ref [wasm-bytes])")
      (if (i32.eq (string-arg? (list-get args 0)) (i32.const 0)) (failure "spawn-actor expects a manifest reference (path to a .toml)")
        (let (wasm-opt (if (i32.ge_s n 2) (opt-bytes-some (list-get args 1)) (opt-bytes-none)))
          (unmarshal (raw-invoke "theater:simple/runtime" "spawn"
            (marshal (sequence (list-push (list-push (list-push (list-new value)
              (list-get args 0))
              (opt-bytes-none))
              wasm-opt))))))))))

; (sessions) -> #<list session-info ((session-info id name actor age-secs) ...)>,
; every interpreter actor in the runtime, in id order. Can't fail, so no (ok ...) wrapper.
(fn apply-sessions ((args (list value))) value
  (if (i32.ne (list-len args) 0) (failure "sessions expects no arguments")
    (unmarshal (raw-invoke "wisp-sessions" "list-sessions" (arg-tuple (list-new value))))))

; (handler-types) -> ("filesystem" "process" ...), the handler types the daemon gives
; its actors, sorted. A spawner writes a [[handler]] block for each one, since a child
; with no block gets the spawner's own grant (0156). Can't fail.
(fn apply-handler-types ((args (list value))) value
  (if (i32.ne (list-len args) 0) (failure "handler-types expects no arguments")
    (unmarshal (raw-invoke "wisp-sessions" "handler-types" (arg-tuple (list-new value))))))

; --- crypto (granite-crypto, theater:simple/keys, theater:simple/random) -----------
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
(fn apply-verify ((args (list value))) value
  (if (if (i32.eq (list-len args) 3)
        (i32.and (i32.and (string-arg? (list-get args 0)) (string-arg? (list-get args 1))) (crypto-data? (list-get args 2))) 0)
    (let (public (hex->bytes (text-of (list-get args 0))))
      (let (signature (hex->bytes (text-of (list-get args 1))))
        (if (i32.or (failed? public) (failed? signature)) (boolean 0)
          (unmarshal (raw-invoke "granite:crypto/core" "ed25519-verify"
            (marshal (sequence (list-push (list-push (list-push (list-new value) public) signature) (str-to-bytes (list-get args 2))))))))))
    (failure "verify expects (verify public-key-hex sig-hex text)")))

; VAPID (RFC 8292): an ES256 JWT for the audience, good for 12 hours. granite-crypto
; builds the token's public parts (claims as escaped JSON); the key handler signs it.
(fn vapid-claims-exp ((now value)) value
  (value-case now
    ((u64-value ms) (u64-value (i64.add (i64.div_u ms (i64.const 1000)) (i64.const 43200))))
    (else now)))
(fn vapid ((args (list value))) value
  (let (name (list-get args 0))
    (let (exp (vapid-claims-exp (unmarshal (raw-invoke "theater:simple/timer" "now" (arg-tuple (list-new value))))))
      (let (input (unmarshal (raw-invoke "granite:crypto/core" "vapid-signing-input"
                    (marshal (sequence (list-push (list-push (list-push (list-new value) (list-get args 1)) (list-get args 2)) exp))))))
        (let (signed (unmarshal (raw-invoke "theater:simple/keys" "p256-sign"
                       (marshal (sequence (list-push (list-push (list-new value) name) (str-to-bytes input)))))))
          (value-case signed
            ((compound sty scase sitems)
              (if (string=? scase "ok")
                (let (public (unmarshal (raw-invoke "theater:simple/keys" "p256-public" (marshal name))))
                  (value-case public
                    ((compound pty pcase pitems)
                      (if (string=? pcase "ok")
                        (string-result "ok" (unmarshal (raw-invoke "granite:crypto/core" "vapid-header"
                          (marshal (sequence (list-push (list-push (list-push (list-new value) input) (list-get sitems 0)) (list-get pitems 0)))))))
                        (keyed (symbol "string") public)))
                    (else public)))
                (string-result "err" (list-get sitems 0))))
            (else signed)))))))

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
(fn apply-vapid-header ((args (list value))) value
  (if (i32.and (i32.eq (list-len args) 3) (all-strings? args 0))
    (vapid args)
    (failure "vapid-header expects (vapid-header key-name audience subject)")))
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

; Passwords: (scrypt-hash password) -> (ok "scrypt$N$r$p$salt-hex$hash-hex");
; (scrypt-check password line) -> true/false.
(fn apply-scrypt-hash ((args (list value))) value
  (if (if (i32.eq (list-len args) 1) (crypto-data? (list-get args 0)) 0)
    ; the salt is the host's 16 random bytes (a salt isn't secret); the line is
    ; auth-helper's, scrypt$N$r$p$salt-hex$hash-hex
    (let (salt (unmarshal (raw-invoke "theater:simple/random" "random-bytes" (marshal (u32-value 16)))))
      (value-case salt
        ((compound ty case items)
          (if (string=? case "ok")
            (let (line (unmarshal (raw-invoke "granite:crypto/core" "scrypt-line"
                         (marshal (sequence (list-push (list-push (list-new value) (str-to-bytes (list-get args 0))) (list-get items 0)))))))
              (value-case line
                ((compound lty lcase litems)
                  (if (string=? lcase "some") (string-result "ok" (list-get litems 0))
                    (string-result "err" (text "scrypt-hash: no line"))))
                (else line)))
            salt))
        (else salt)))
    (failure "scrypt-hash expects (scrypt-hash password)")))
(fn apply-scrypt-check ((args (list value))) value
  (if (if (i32.eq (list-len args) 2)
        (i32.and (crypto-data? (list-get args 0)) (string-arg? (list-get args 1))) 0)
    (unmarshal (raw-invoke "granite:crypto/core" "scrypt-check-line"
      (marshal (sequence (list-push (list-push (list-new value) (str-to-bytes (list-get args 0))) (list-get args 1))))))
    (failure "scrypt-check expects (scrypt-check password line)")))

; (random-bytes n) -> (ok bytes), n from 1 to 1024. (hmac-sha1 key data) /
; (hmac-sha256 key data) -> lowercase hex, key and data each a string or bytes.
(fn apply-random-bytes ((args (list value))) value
  (if (if (i32.eq (list-len args) 1) (value-case (list-get args 0) ((integer n) 1) (else 0)) 0)
    (let (n (value-case (list-get args 0) ((integer n) n) (else 0)))
      (if (i32.and (i32.ge_s n 1) (i32.le_s n 1024))
        (unmarshal (raw-invoke "theater:simple/random" "random-bytes" (marshal (as-u32 (list-get args 0)))))
        (compound (mk-result-type (sequence (list-push (list-push (list-new value) (symbol "list")) (symbol "u8"))) (symbol "string")) "err"
          (list-push (list-new value) (text (string-append "random-bytes takes 1 to 1024 bytes, not " (show-integer n)))))))
    (failure "random-bytes expects (random-bytes count)")))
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

; --- chain recorder (wisp-chain) ---------------------------------------------
; (chain-watch id) starts recording actor id's chain; (chain-head id) ->
; (ok (chain-head hash count recording)); (chain-tail id n) -> (ok list of
; (chain-event hash parent event-type data-bytes)), oldest first;
; (chain-verify id) -> (ok (chain-check ok count kept dropped breaks from-root));
; (chain-unwatch id) stops and forgets. Each takes a full actor id.
; i32.and evaluates both sides, so check the count before reading an argument.
(fn chain-id-call ((args (list value))) s32
  (if (i32.eq (list-len args) 1) (string-arg? (list-get args 0)) 0))
(fn apply-chain-watch ((args (list value))) value
  (if (chain-id-call args)
    (unmarshal (raw-invoke "wisp-chain" "watch" (marshal (list-get args 0))))
    (failure "chain-watch expects (chain-watch actor-id)")))
(fn apply-chain-unwatch ((args (list value))) value
  (if (chain-id-call args)
    (unmarshal (raw-invoke "wisp-chain" "unwatch" (marshal (list-get args 0))))
    (failure "chain-unwatch expects (chain-unwatch actor-id)")))
(fn apply-chain-head ((args (list value))) value
  (if (chain-id-call args)
    (unmarshal (raw-invoke "wisp-chain" "head" (marshal (list-get args 0))))
    (failure "chain-head expects (chain-head actor-id)")))
(fn apply-chain-tail ((args (list value))) value
  (if (if (i32.eq (list-len args) 2)
        (i32.and (string-arg? (list-get args 0)) (num-arg? (list-get args 1))) 0)
    (unmarshal (raw-invoke "wisp-chain" "tail"
      (marshal (sequence (list-push (list-push (list-new value) (list-get args 0)) (list-get args 1))))))
    (failure "chain-tail expects (chain-tail actor-id n)")))
(fn apply-chain-verify ((args (list value))) value
  (if (chain-id-call args)
    (unmarshal (raw-invoke "wisp-chain" "verify" (marshal (list-get args 0))))
    (failure "chain-verify expects (chain-verify actor-id)")))

; --- message-server --------------------------------------------------------
; Shared shapes: (string, message) -> Tuple(String, list<u8>); a single string
; arg marshals bare (accepted by every host's parser, required by some).
(fn str-bytes-tuple ((a value) (b value)) any
  (marshal (sequence (list-push (list-push (list-new value) a) (str-to-bytes b)))))

(fn apply-msg-register ((args (list value))) value
  (if (i32.ne (list-len args) 0) (failure "msg-register expects no arguments")
    (unmarshal (raw-invoke "theater:simple/message-server-host" "register" (arg-tuple (list-new value))))))
(fn apply-msg-list-requests ((args (list value))) value
  (if (i32.ne (list-len args) 0) (failure "msg-list-requests expects no arguments")
    (unmarshal (raw-invoke "theater:simple/message-server-host" "list-outstanding-requests" (arg-tuple (list-new value))))))
(fn apply-msg-send ((args (list value))) value
  (if (i32.ne (list-len args) 2) (failure "msg-send expects (msg-send actor-id message)")
    (if (i32.and (string-arg? (list-get args 0)) (string-arg? (list-get args 1)))
      (unmarshal (raw-invoke "theater:simple/message-server-host" "send" (str-bytes-tuple (list-get args 0) (list-get args 1))))
      (failure "msg-send expects two strings: actor id and message"))))
(fn apply-msg-request ((args (list value))) value
  (if (i32.ne (list-len args) 2) (failure "msg-request expects (msg-request actor-id message)")
    (if (i32.and (string-arg? (list-get args 0)) (string-arg? (list-get args 1)))
      (unmarshal (raw-invoke "theater:simple/message-server-host" "request" (str-bytes-tuple (list-get args 0) (list-get args 1))))
      (failure "msg-request expects two strings: actor id and message"))))
(fn apply-msg-respond ((args (list value))) value
  (if (i32.ne (list-len args) 2) (failure "msg-respond expects (msg-respond request-id response)")
    (if (i32.and (string-arg? (list-get args 0)) (string-arg? (list-get args 1)))
      (unmarshal (raw-invoke "theater:simple/message-server-host" "respond-to-request" (str-bytes-tuple (list-get args 0) (list-get args 1))))
      (failure "msg-respond expects two strings: request id and response"))))
(fn apply-msg-cancel ((args (list value))) value
  (if (i32.ne (list-len args) 1) (failure "msg-cancel expects (msg-cancel request-id)")
    (if (string-arg? (list-get args 0)) (unmarshal (raw-invoke "theater:simple/message-server-host" "cancel-request" (marshal (list-get args 0))))
      (failure "msg-cancel expects a string request id"))))
(fn apply-msg-open ((args (list value))) value
  (if (i32.ne (list-len args) 2) (failure "msg-open expects (msg-open actor-id initial-message)")
    (if (i32.and (string-arg? (list-get args 0)) (string-arg? (list-get args 1)))
      (unmarshal (raw-invoke "theater:simple/message-server-host" "open-channel" (str-bytes-tuple (list-get args 0) (list-get args 1))))
      (failure "msg-open expects two strings: actor id and initial message"))))
(fn apply-msg-send-channel ((args (list value))) value
  (if (i32.ne (list-len args) 2) (failure "msg-send-channel expects (msg-send-channel channel-id message)")
    (if (i32.and (string-arg? (list-get args 0)) (string-arg? (list-get args 1)))
      (unmarshal (raw-invoke "theater:simple/message-server-host" "send-on-channel" (str-bytes-tuple (list-get args 0) (list-get args 1))))
      (failure "msg-send-channel expects two strings: channel id and message"))))
(fn apply-msg-close-channel ((args (list value))) value
  (if (i32.ne (list-len args) 1) (failure "msg-close-channel expects (msg-close-channel channel-id)")
    (if (string-arg? (list-get args 0)) (unmarshal (raw-invoke "theater:simple/message-server-host" "close-channel" (marshal (list-get args 0))))
      (failure "msg-close-channel expects a string channel id"))))

; --- assembler -------------------------------------------------------------
(fn apply-wat-to-wasm ((args (list value))) value
  (if (i32.ne (list-len args) 1) (failure "wat-to-wasm expects (wat-to-wasm wat-text)")
    (if (string-arg? (list-get args 0)) (unmarshal (raw-invoke "wisp:assembler/runtime" "wat-to-wasm" (marshal (list-get args 0))))
      (failure "wat-to-wasm expects a string of WAT"))))

; (marshal value) -> list<u8>: the Pack `any` CGRF blob ([len:u32][cgrf]) as bytes.
; (unmarshal bytes) -> value: decode such a blob back to a Wisp value. These expose
; the interpreter's own codec so Wisp can speak CGRF v3 wires directly (e.g. framed
; pact payloads over tcp). marshal/read-bytes/write-bytes/any-* live in marshal.wisp.
(fn apply-marshal ((args (list value))) value
  (if (i32.ne (list-len args) 1) (failure "marshal expects (marshal value)")
    (let (addr (any-addr (marshal (list-get args 0))))
      (bytes (bytes-of-region addr (i32.add (i32.const 4) (i32.load addr)))))))
; The blob's [len:u32] prefix says how much to copy, so it must not claim more
; bytes than the list holds; the rest is checked by unmarshal.
(fn unmarshal-bytevals ((items (list value))) value
  (let (buf (heap-alloc (i32.add (list-len items) (i32.const 16))))
    (begin
      (write-bytes buf items (i32.const 0))
      (if (if (i32.ge_s (list-len items) (i32.const 4))
            (i32.le_u (i32.load buf) (i32.sub (list-len items) (i32.const 4))) 0)
        (let (blob (any-from-addr buf))
          (begin (heap-free buf) (unmarshal blob)))
        (begin (heap-free buf) (unmarshal-failed "unmarshal: the length prefix is longer than the bytes"))))))
(fn apply-unmarshal ((args (list value))) value
  (if (i32.ne (list-len args) 1) (failure "unmarshal expects (unmarshal bytes)")
    (value-case (list-get args 0)
      ((typed-list elem items) (unmarshal-bytevals items))
      ((sequence items) (unmarshal-bytevals items))
      ((bytes b) (unmarshal-bytevals (bytes-items b)))
      (else (failure "unmarshal expects a list<u8> (bytes)")))))

; --- timer -----------------------------------------------------------------
(fn as-u64 ((v value)) value
  (value-case v
    ((integer n) (u64-value (i64.extend_i32_s n)))
    ((wide-integer n) (u64-value n))
    ((u64-value n) (u64-value n))
    (else (u64-value (i64.const 0)))))
; Coerce a REPL integer to a CGRF u32 argument (e.g. tcp-receive's max-bytes),
; which the host rejects if it crosses as a plain s32.
(fn as-u32 ((v value)) value
  (value-case v
    ((integer n) (u32-value n))
    ((wide-integer n) (u32-value (i32.wrap_i64 n)))
    ((u64-value n) (u32-value (i32.wrap_i64 n)))
    (else (u32-value (i32.const 0)))))
; Coerce a REPL integer to a CGRF u16 argument (pty cols/rows, process-resize).
(fn as-u16 ((v value)) value
  (value-case v
    ((integer n) (u16-value n))
    ((wide-integer n) (u16-value (i32.wrap_i64 n)))
    ((u64-value n) (u16-value (i32.wrap_i64 n)))
    ((u32-value n) (u16-value n))
    (else (u16-value (i32.const 0)))))
(fn apply-timer-now ((args (list value))) value
  (if (i32.ne (list-len args) 0) (failure "now expects no arguments")
    (unmarshal (raw-invoke "theater:simple/timer" "now" (arg-tuple (list-new value))))))
(fn apply-timer-set ((args (list value))) value
  (if (i32.ne (list-len args) 2) (failure "set-interval expects (set-interval name interval-ms)")
    (if (string-arg? (list-get args 0))
      (unmarshal (raw-invoke "theater:simple/timer" "set-interval"
        (marshal (sequence (list-push (list-push (list-new value)
          (list-get args 0)) (as-u64 (list-get args 1)))))))
      (failure "set-interval expects a string name and an integer interval"))))
(fn apply-timer-clear ((args (list value))) value
  (if (i32.ne (list-len args) 1) (failure "clear-interval expects (clear-interval name)")
    (if (string-arg? (list-get args 0)) (unmarshal (raw-invoke "theater:simple/timer" "clear-interval" (marshal (list-get args 0))))
      (failure "clear-interval expects a string name"))))

; --- filesystem ------------------------------------------------------------
; Single-path verbs marshal the path bare; write/append send (path, list<u8>).
(fn apply-fs-read ((args (list value))) value
  (if (i32.ne (list-len args) 1) (failure "fs-read expects (fs-read path)")
    (if (string-arg? (list-get args 0)) (unmarshal (raw-invoke "theater:simple/filesystem" "read-file" (marshal (list-get args 0))))
      (failure "fs-read expects a string path"))))
; fs-read-text is fs-read with the bytes decoded: (ok "text") or the same (err ...).
; The file's bytes arrive as one string (unmarshal-text), never as a list.
(fn apply-fs-read-text ((args (list value))) value
  (if (i32.ne (list-len args) 1) (failure "fs-read-text expects (fs-read-text path)")
    (let (res (if (string-arg? (list-get args 0))
                (unmarshal-text (raw-invoke "theater:simple/filesystem" "read-file" (marshal (list-get args 0))))
                (failure "fs-read-text expects a string path")))
      (value-case res
        ((compound ty case-name fields)
          (if (i32.and (string=? case-name "ok") (i32.eq (list-len fields) 1))
            (let (decoded (value-case (list-get fields 0)
                            ((text s) (list-get fields 0))
                            (else (apply-bytes-to-string fields))))
              (if (failed? decoded) decoded
                (compound (result-type (symbol "string") (list-get (items-of ty) 2)) "ok"
                  (list-push (list-new value) decoded))))
            res))
        (else res)))))
(fn apply-fs-exists ((args (list value))) value
  (if (i32.ne (list-len args) 1) (failure "fs-exists expects (fs-exists path)")
    (if (string-arg? (list-get args 0)) (unmarshal (raw-invoke "theater:simple/filesystem" "exists" (marshal (list-get args 0))))
      (failure "fs-exists expects a string path"))))
(fn apply-fs-list ((args (list value))) value
  (if (i32.ne (list-len args) 1) (failure "fs-list expects (fs-list path)")
    (if (string-arg? (list-get args 0)) (unmarshal (raw-invoke "theater:simple/filesystem" "list-dir" (marshal (list-get args 0))))
      (failure "fs-list expects a string path"))))
(fn apply-fs-meta ((args (list value))) value
  (if (i32.ne (list-len args) 1) (failure "fs-meta expects (fs-meta path)")
    (if (string-arg? (list-get args 0)) (unmarshal (raw-invoke "theater:simple/filesystem" "metadata" (marshal (list-get args 0))))
      (failure "fs-meta expects a string path"))))
(fn apply-fs-delete ((args (list value))) value
  (if (i32.ne (list-len args) 1) (failure "fs-delete expects (fs-delete path)")
    (if (string-arg? (list-get args 0)) (unmarshal (raw-invoke "theater:simple/filesystem" "delete-file" (marshal (list-get args 0))))
      (failure "fs-delete expects a string path"))))
(fn apply-fs-mkdir ((args (list value))) value
  (if (i32.ne (list-len args) 1) (failure "fs-mkdir expects (fs-mkdir path)")
    (if (string-arg? (list-get args 0)) (unmarshal (raw-invoke "theater:simple/filesystem" "create-dir" (marshal (list-get args 0))))
      (failure "fs-mkdir expects a string path"))))
(fn apply-fs-rmdir ((args (list value))) value
  (if (i32.ne (list-len args) 1) (failure "fs-rmdir expects (fs-rmdir path)")
    (if (string-arg? (list-get args 0)) (unmarshal (raw-invoke "theater:simple/filesystem" "remove-dir" (marshal (list-get args 0))))
      (failure "fs-rmdir expects a string path"))))
(fn apply-fs-write ((args (list value))) value
  (if (i32.ne (list-len args) 2) (failure "fs-write expects (fs-write path content)")
    (if (i32.and (string-arg? (list-get args 0)) (string-arg? (list-get args 1)))
      (unmarshal (raw-invoke "theater:simple/filesystem" "write-file" (str-bytes-tuple (list-get args 0) (list-get args 1))))
      (failure "fs-write expects two strings: path and content"))))
(fn apply-fs-append ((args (list value))) value
  (if (i32.ne (list-len args) 2) (failure "fs-append expects (fs-append path content)")
    (if (i32.and (string-arg? (list-get args 0)) (string-arg? (list-get args 1)))
      (unmarshal (raw-invoke "theater:simple/filesystem" "append-file" (str-bytes-tuple (list-get args 0) (list-get args 1))))
      (failure "fs-append expects two strings: path and content"))))
(fn apply-fs-sync ((args (list value))) value
  (if (i32.ne (list-len args) 1) (failure "fs-sync expects (fs-sync path)")
    (if (string-arg? (list-get args 0)) (unmarshal (raw-invoke "theater:simple/filesystem" "sync-file" (marshal (list-get args 0))))
      (failure "fs-sync expects a string path"))))
(fn apply-fs-sync-dir ((args (list value))) value
  (if (i32.ne (list-len args) 1) (failure "fs-sync-dir expects (fs-sync-dir path)")
    (if (string-arg? (list-get args 0)) (unmarshal (raw-invoke "theater:simple/filesystem" "sync-dir" (marshal (list-get args 0))))
      (failure "fs-sync-dir expects a string path"))))
(fn apply-fs-rename ((args (list value))) value
  (if (i32.ne (list-len args) 2) (failure "fs-rename expects (fs-rename from to)")
    (if (all-strings? args 0) (unmarshal (raw-invoke "theater:simple/filesystem" "rename" (arg-tuple args)))
      (failure "fs-rename expects two strings: from and to"))))
(fn apply-fs-write-durable ((args (list value))) value
  (if (i32.ne (list-len args) 2) (failure "fs-write-durable expects (fs-write-durable path content)")
    (if (i32.and (string-arg? (list-get args 0)) (string-arg? (list-get args 1)))
      (unmarshal (raw-invoke "theater:simple/filesystem" "write-file-durable" (str-bytes-tuple (list-get args 0) (list-get args 1))))
      (failure "fs-write-durable expects two strings: path and content"))))

; --- terminal --------------------------------------------------------------
(fn bool-arg? ((v value)) s32 (value-case v ((boolean b) 1) (else 0)))
(fn apply-term-write ((args (list value))) value
  (if (i32.ne (list-len args) 1) (failure "term-write expects (term-write text)")
    (if (string-arg? (list-get args 0)) (unmarshal (raw-invoke "theater:simple/terminal" "write-stdout" (marshal (str-to-bytes (list-get args 0)))))
      (failure "term-write expects a string"))))
(fn apply-term-write-err ((args (list value))) value
  (if (i32.ne (list-len args) 1) (failure "term-write-err expects (term-write-err text)")
    (if (string-arg? (list-get args 0)) (unmarshal (raw-invoke "theater:simple/terminal" "write-stderr" (marshal (str-to-bytes (list-get args 0)))))
      (failure "term-write-err expects a string"))))
(fn apply-term-raw ((args (list value))) value
  (if (i32.ne (list-len args) 1) (failure "term-raw expects (term-raw true|false)")
    (if (bool-arg? (list-get args 0)) (unmarshal (raw-invoke "theater:simple/terminal" "set-raw-mode" (marshal (list-get args 0))))
      (failure "term-raw expects a boolean"))))
(fn apply-term-size ((args (list value))) value
  (if (i32.ne (list-len args) 0) (failure "term-size expects no arguments")
    (unmarshal (raw-invoke "theater:simple/terminal" "get-size" (arg-tuple (list-new value))))))
(fn apply-term-input ((args (list value))) value
  (if (i32.ne (list-len args) 0) (failure "term-input expects no arguments")
    (unmarshal (raw-invoke "theater:simple/terminal" "enable-input" (arg-tuple (list-new value))))))

; --- http-client -----------------------------------------------------------
; Build an http-request record value and marshal it as the record ARG. Field
; names/order match the pact. headers is a list<http-header> of aggregates (the
; record type self-registers via register-record, the same type a response's
; headers arrive as); body is an option<list<u8>> compound. The element/inner
; type tags are emitted by the codec from the descriptors below.
(fn http-header-names () (list value)
  (list-push (list-push (list-new value) (symbol "name")) (symbol "value")))
; Each Wisp header is a 2-element (name value) list of strings.
(fn build-http-headers ((pairs (list value)) (i s32) (out (list value))) (list value)
  (if (i32.ge_s i (list-len pairs)) out
    (let (vals (items-of (list-get pairs i)))
      (build-http-headers pairs (i32.add i 1)
        (list-push out (aggregate "http-header" (register-record "http-header" (http-header-names) vals) "http-header" vals))))))
(fn http-body-type () value (unary-type "option" (unary-type "list" (symbol "u8"))))
(fn http-request-full ((method string) (url string) (headers (list value)) (body value)) any
  (marshal-record "http-request"
    (list-push (list-push (list-push (list-push (list-new value)
      (symbol "method")) (symbol "url")) (symbol "headers")) (symbol "body"))
    (list-push (list-push (list-push (list-push (list-new value)
      (text method)) (text url))
      (typed-list (symbol "http-header") (build-http-headers headers 0 (list-new value))))
      body)))
(fn http-request-blob ((method string) (url string)) any
  (http-request-full method url (list-new value) (compound (http-body-type) "none" (list-new value))))
(fn bytes-arg? ((v value)) s32 (value-case v ((typed-list element items) 1) ((bytes b) 1) (else 0)))
; (http-req method url [headers [body]]): headers ((name value) ...), body a string
; or bytes.
(fn apply-http-req ((args (list value))) value
  (let (n (list-len args))
    (if (i32.or (i32.lt_s n 2) (i32.gt_s n 4)) (failure "http-req expects (http-req method url [headers [body]])")
      (if (i32.eq (i32.and (string-arg? (list-get args 0)) (string-arg? (list-get args 1))) 0)
        (failure "http-req expects two strings: method and url")
        ; i32.and/or evaluate both sides, so guard each list-get with an if
        (if (if (i32.ge_s n 3) (i32.eq (env-pairs? (list-get args 2)) 0) 0)
          (failure "http-req headers must be a list of (name value) string pairs")
          (if (if (i32.eq n 4) (i32.eq (i32.or (string-arg? (list-get args 3)) (bytes-arg? (list-get args 3))) 0) 0)
            (failure "http-req body must be a string or bytes")
            (unmarshal (raw-invoke "theater:simple/http-client" "request"
              (http-request-full (as-string (list-get args 0)) (as-string (list-get args 1))
                (if (i32.ge_s n 3) (items-of (list-get args 2)) (list-new value))
                (if (i32.eq n 4)
                  (compound (http-body-type) "some" (list-push (list-new value) (str-to-bytes (list-get args 3))))
                  (compound (http-body-type) "none" (list-new value))))))))))))
(fn apply-http-get ((args (list value))) value
  (if (i32.ne (list-len args) 1) (failure "http-get expects (http-get url)")
    (if (string-arg? (list-get args 0))
      (unmarshal (raw-invoke "theater:simple/http-client" "request"
        (http-request-blob "GET" (as-string (list-get args 0)))))
      (failure "http-get expects a string url"))))

; --- tcp -------------------------------------------------------------------
; raw-invoke needs a literal import name, so one verb per import. one-str? and
; two-str? guard the common arg shapes; send/receive handle list<u8> / u32.
(fn one-str? ((args (list value))) s32 (if (i32.eq (list-len args) 1) (string-arg? (list-get args 0)) 0))
(fn two-str? ((args (list value))) s32 (i32.and (i32.eq (list-len args) 2) (all-strings? args 0)))
(fn apply-tcp-connect ((args (list value))) value
  (if (one-str? args) (unmarshal (raw-invoke "theater:simple/tcp" "connect" (marshal (list-get args 0)))) (failure "tcp-connect expects an address")))
(fn apply-tcp-listen ((args (list value))) value
  (if (one-str? args) (unmarshal (raw-invoke "theater:simple/tcp" "listen" (marshal (list-get args 0)))) (failure "tcp-listen expects an address")))
(fn apply-tcp-accept ((args (list value))) value
  (if (one-str? args) (unmarshal (raw-invoke "theater:simple/tcp" "accept" (marshal (list-get args 0)))) (failure "tcp-accept expects a listener id")))
(fn apply-tcp-activate ((args (list value))) value
  (if (one-str? args) (unmarshal (raw-invoke "theater:simple/tcp" "activate" (marshal (list-get args 0)))) (failure "tcp-activate expects a connection id")))
(fn apply-tcp-peer ((args (list value))) value
  (if (one-str? args) (unmarshal (raw-invoke "theater:simple/tcp" "peer-address" (marshal (list-get args 0)))) (failure "tcp-peer expects a connection id")))
(fn apply-tcp-is-tls ((args (list value))) value
  (if (one-str? args) (unmarshal (raw-invoke "theater:simple/tcp" "is-tls" (marshal (list-get args 0)))) (failure "tcp-is-tls expects a connection id")))
(fn apply-tcp-close ((args (list value))) value
  (if (one-str? args) (unmarshal (raw-invoke "theater:simple/tcp" "close" (marshal (list-get args 0)))) (failure "tcp-close expects a connection id")))
(fn apply-tcp-close-listener ((args (list value))) value
  (if (one-str? args) (unmarshal (raw-invoke "theater:simple/tcp" "close-listener" (marshal (list-get args 0)))) (failure "tcp-close-listener expects a listener id")))
(fn apply-tcp-tls-server ((args (list value))) value
  (if (one-str? args) (unmarshal (raw-invoke "theater:simple/tcp" "upgrade-to-tls-server" (marshal (list-get args 0)))) (failure "tcp-tls-server expects a connection id")))
(fn apply-tcp-set-active ((args (list value))) value
  (if (two-str? args) (unmarshal (raw-invoke "theater:simple/tcp" "set-active" (arg-tuple args))) (failure "tcp-set-active expects connection id and mode")))
(fn apply-tcp-transfer ((args (list value))) value
  (if (two-str? args) (unmarshal (raw-invoke "theater:simple/tcp" "transfer" (arg-tuple args))) (failure "tcp-transfer expects connection id and target actor")))
(fn apply-tcp-transfer-async ((args (list value))) value
  (if (two-str? args) (unmarshal (raw-invoke "theater:simple/tcp" "transfer-async" (arg-tuple args))) (failure "tcp-transfer-async expects connection id and target actor")))
(fn apply-tcp-tls-client ((args (list value))) value
  (if (two-str? args) (unmarshal (raw-invoke "theater:simple/tcp" "upgrade-to-tls-client" (arg-tuple args))) (failure "tcp-tls-client expects connection id and server name")))
; The WIT send takes (connection-id string) (data (list u8)), so data may be a
; string (sugar) or a byte list — e.g. the bytes an on-data event just delivered.
(fn tcp-data-arg? ((v value)) s32
  (value-case v ((text s) 1) ((typed-list element items) 1) ((bytes b) 1) (else 0)))
(fn apply-tcp-send ((args (list value))) value
  (if (i32.ne (list-len args) 2) (failure "tcp-send expects (tcp-send conn-id data)")
    (if (i32.and (string-arg? (list-get args 0)) (tcp-data-arg? (list-get args 1)))
      (unmarshal (raw-invoke "theater:simple/tcp" "send" (str-bytes-tuple (list-get args 0) (list-get args 1))))
      (failure "tcp-send expects a connection id (string) and data (string or byte list)"))))
(fn apply-tcp-receive ((args (list value))) value
  (if (i32.ne (list-len args) 2) (failure "tcp-receive expects (tcp-receive conn-id max-bytes)")
    (if (string-arg? (list-get args 0))
      (unmarshal (raw-invoke "theater:simple/tcp" "receive"
        (marshal (sequence (list-push (list-push (list-new value) (list-get args 0)) (as-u32 (list-get args 1)))))))
      (failure "tcp-receive expects a connection id and an integer max-bytes"))))

;; (tcp-set-read-timeout ms): every pull receive of this actor (tcp-receive)
;; returns err "timeout: no data within <ms>ms" when no data arrives in ms; 0
;; turns it off (the default). This actor's only (theater #266; before it,
;; theater kept one value for every actor in the daemon): a synchronous client
;; (field's peer) can't wait forever on a half-open connection.
(fn apply-tcp-set-read-timeout ((args (list value))) value
  (if (i32.ne (list-len args) 1) (failure "tcp-set-read-timeout expects (tcp-set-read-timeout ms)")
    (unmarshal (raw-invoke "theater:simple/tcp" "set-read-timeout"
      (marshal (as-u64 (list-get args 0)))))))

;; (tcp-set-write-timeout ms): every tcp-send of this actor returns err
;; "timeout: ..." when the peer takes no bytes in ms (it stopped reading, or the
;; connection is half-open, as a sleeping browser tab holding a zero window,
;; which the kernel never times out), and theater closes that connection; 0
;; turns it off (the default). This actor's only (theater #266).
(fn apply-tcp-set-write-timeout ((args (list value))) value
  (if (i32.ne (list-len args) 1) (failure "tcp-set-write-timeout expects (tcp-set-write-timeout ms)")
    (unmarshal (raw-invoke "theater:simple/tcp" "set-write-timeout"
      (marshal (as-u64 (list-get args 0)))))))

; --- udp -------------------------------------------------------------------
; raw UDP datagram sockets. Mirrors tcp's arg shapes: one-str?/two-str? guards;
; send/send-to take data as a byte list OR a string (sugar, via str-to-bytes);
; recv-from takes a u32 max-bytes; set-recv-timeout takes a u64 ms.
(fn apply-udp-bind ((args (list value))) value
  (if (one-str? args) (unmarshal (raw-invoke "theater:simple/udp" "bind" (marshal (list-get args 0)))) (failure "udp-bind expects a local address")))
(fn apply-udp-close ((args (list value))) value
  (if (one-str? args) (unmarshal (raw-invoke "theater:simple/udp" "close" (marshal (list-get args 0)))) (failure "udp-close expects a socket id")))
(fn apply-udp-disconnect ((args (list value))) value
  (if (one-str? args) (unmarshal (raw-invoke "theater:simple/udp" "disconnect" (marshal (list-get args 0)))) (failure "udp-disconnect expects a socket id")))
(fn apply-udp-local-addr ((args (list value))) value
  (if (one-str? args) (unmarshal (raw-invoke "theater:simple/udp" "local-addr" (marshal (list-get args 0)))) (failure "udp-local-addr expects a socket id")))
(fn apply-udp-connected-peer ((args (list value))) value
  (if (one-str? args) (unmarshal (raw-invoke "theater:simple/udp" "connected-peer" (marshal (list-get args 0)))) (failure "udp-connected-peer expects a socket id")))
(fn apply-udp-connect ((args (list value))) value
  (if (two-str? args) (unmarshal (raw-invoke "theater:simple/udp" "connect" (arg-tuple args))) (failure "udp-connect expects a socket id and peer")))
(fn apply-udp-set-active ((args (list value))) value
  (if (two-str? args) (unmarshal (raw-invoke "theater:simple/udp" "set-active" (arg-tuple args))) (failure "udp-set-active expects a socket id and mode")))
(fn apply-udp-send ((args (list value))) value
  (if (i32.ne (list-len args) 2) (failure "udp-send expects (udp-send socket-id data)")
    (if (i32.and (string-arg? (list-get args 0)) (tcp-data-arg? (list-get args 1)))
      (unmarshal (raw-invoke "theater:simple/udp" "send" (str-bytes-tuple (list-get args 0) (list-get args 1))))
      (failure "udp-send expects a socket id (string) and data (string or byte list)"))))
(fn apply-udp-send-to ((args (list value))) value
  (if (i32.ne (list-len args) 3) (failure "udp-send-to expects (udp-send-to socket-id peer data)")
    (if (i32.and (i32.and (string-arg? (list-get args 0)) (string-arg? (list-get args 1))) (tcp-data-arg? (list-get args 2)))
      (unmarshal (raw-invoke "theater:simple/udp" "send-to"
        (marshal (sequence (list-push (list-push (list-push (list-new value) (list-get args 0)) (list-get args 1)) (str-to-bytes (list-get args 2)))))))
      (failure "udp-send-to expects socket-id, peer (strings) and data (string or byte list)"))))
(fn apply-udp-recv-from ((args (list value))) value
  (if (i32.ne (list-len args) 2) (failure "udp-recv-from expects (udp-recv-from socket-id max-bytes)")
    (if (string-arg? (list-get args 0))
      (unmarshal (raw-invoke "theater:simple/udp" "recv-from"
        (marshal (sequence (list-push (list-push (list-new value) (list-get args 0)) (as-u32 (list-get args 1)))))))
      (failure "udp-recv-from expects a socket id and an integer max-bytes"))))
(fn apply-udp-set-recv-timeout ((args (list value))) value
  (if (i32.ne (list-len args) 2) (failure "udp-set-recv-timeout expects (udp-set-recv-timeout socket-id timeout-ms)")
    (if (string-arg? (list-get args 0))
      (unmarshal (raw-invoke "theater:simple/udp" "set-recv-timeout"
        (marshal (sequence (list-push (list-push (list-new value) (list-get args 0)) (as-u64 (list-get args 1)))))))
      (failure "udp-set-recv-timeout expects a socket id and an integer ms"))))

; --- podman ----------------------------------------------------------------
; container-spec: image + name, plus env (list<tuple<string,string>>), mounts
; (list<mount-spec>), and cmd (list<string>) forwarded from the REPL; tty/
; interactive off. mount-spec is registered in $types at session init so its
; record values marshal with the field names the handler reads (source/target/
; read-only).
(fn env-tuple-type () value
  (sequence (list-push (list-push (list-push (list-new value) (symbol "tuple")) (symbol "string")) (symbol "string"))))
; Each Wisp env pair is a 2-element (list key value); emit it as a tuple<string,string>.
(fn build-env-items ((pairs (list value)) (i s32) (out (list value))) (list value)
  (if (i32.ge_s i (list-len pairs)) out
    (build-env-items pairs (i32.add i 1)
      (list-push out (compound (env-tuple-type) "tuple" (items-of (list-get pairs i)))))))
(fn all-text-items? ((items (list value)) (i s32)) s32
  (if (i32.ge_s i (list-len items)) 1
    (if (string-arg? (list-get items i)) (all-text-items? items (i32.add i 1)) 0)))
(fn string-list? ((v value)) s32
  (value-case v ((sequence items) (all-text-items? items 0)) (else 0)))
(fn all-string-pairs? ((items (list value)) (i s32)) s32
  (if (i32.ge_s i (list-len items)) 1
    (value-case (list-get items i)
      ((sequence pair)
        (if (if (i32.eq (list-len pair) 2) (i32.and (string-arg? (list-get pair 0)) (string-arg? (list-get pair 1))) 0)
          (all-string-pairs? items (i32.add i 1)) 0))
      (else 0))))
(fn env-pairs? ((v value)) s32
  (value-case v ((sequence items) (all-string-pairs? items 0)) (else 0)))
; Register the mount-spec record type (once) so mount records marshal via the
; aggregate path with field names source/target/read-only.
(fn mount-field ((name string) (ty string)) value
  (sequence (list-push (list-push (list-new value) (symbol name)) (symbol ty))))
(fn register-mount-spec () value
  (if (i32.ge_s (type-index "mount-spec") 0) (nil)
    (begin
      (global.set $types (list-push (global.get $types)
        (named-type "mount-spec" (list-len (global.get $types)) 0
          (list-push (list-push (list-push (list-new value)
            (mount-field "source" "string")) (mount-field "target" "string")) (mount-field "read-only" "bool")))))
      (nil))))
; A Wisp mount is (source target) or (source target read-only-bool); emit a
; mount-spec record value, read-only defaulting to false.
(fn mount-aggregate ((m (list value))) value
  (aggregate "mount-spec" (type-index "mount-spec") "mount-spec"
    (list-push (list-push (list-push (list-new value)
      (list-get m 0)) (list-get m 1))
      (if (i32.ge_s (list-len m) 3) (list-get m 2) (boolean (i32.const 0))))))
(fn build-mount-items ((mounts (list value)) (i s32) (out (list value))) (list value)
  (if (i32.ge_s i (list-len mounts)) out
    (build-mount-items mounts (i32.add i 1)
      (list-push out (mount-aggregate (items-of (list-get mounts i)))))))
(fn valid-mount? ((v value)) s32
  (value-case v
    ((sequence m)
      (if (if (i32.or (i32.eq (list-len m) 2) (i32.eq (list-len m) 3))
            (i32.and (string-arg? (list-get m 0)) (string-arg? (list-get m 1))) 0)
        (if (i32.eq (list-len m) 3) (bool-arg? (list-get m 2)) 1) 0))
    (else 0)))
(fn all-mounts? ((items (list value)) (i s32)) s32
  (if (i32.ge_s i (list-len items)) 1
    (if (valid-mount? (list-get items i)) (all-mounts? items (i32.add i 1)) 0)))
(fn mount-list? ((v value)) s32
  (value-case v ((sequence items) (all-mounts? items 0)) (else 0)))
(fn container-spec-blob ((image string) (nm string) (env-items (list value)) (mount-items (list value)) (cmd-items (list value))) any
  (marshal-record "container-spec"
    (list-push (list-push (list-push (list-push (list-push (list-push (list-push (list-new value)
      (symbol "image")) (symbol "name")) (symbol "env")) (symbol "mounts")) (symbol "cmd")) (symbol "tty")) (symbol "interactive"))
    (list-push (list-push (list-push (list-push (list-push (list-push (list-push (list-new value)
      (text image)) (text nm))
      (typed-list (env-tuple-type) env-items))
      (typed-list (symbol "mount-spec") mount-items))
      (typed-list (symbol "string") cmd-items))
      (boolean (i32.const 0)))
      (boolean (i32.const 0)))))
; (podman-run image name) | (… env) | (… env cmd) | (… env cmd mounts).
; env = ((KEY VAL) …), cmd = (arg …), mounts = ((SRC TGT [read-only]) …). All
; default empty, so the shorter forms are unchanged.
(fn apply-podman-run ((args (list value))) value
  (let (n (list-len args))
    (if (i32.or (i32.lt_s n 2) (i32.gt_s n 5)) (failure "podman-run expects (podman-run image name [env [cmd [mounts]]])")
      (if (i32.eq (i32.and (string-arg? (list-get args 0)) (string-arg? (list-get args 1))) 0)
        (failure "podman-run expects image and name strings")
        (let (env-val (if (i32.ge_s n 3) (list-get args 2) (sequence (list-new value))))
          (let (cmd-val (if (i32.ge_s n 4) (list-get args 3) (sequence (list-new value))))
            (let (mount-val (if (i32.ge_s n 5) (list-get args 4) (sequence (list-new value))))
              (if (i32.eq (env-pairs? env-val) 0) (failure "podman-run env must be a list of (key value) string pairs")
                (if (i32.eq (string-list? cmd-val) 0) (failure "podman-run cmd must be a list of strings")
                  (if (i32.eq (mount-list? mount-val) 0) (failure "podman-run mounts must be a list of (source target [read-only]) entries")
                    (unmarshal (raw-invoke "theater:simple/podman" "run"
                      (container-spec-blob (as-string (list-get args 0)) (as-string (list-get args 1))
                        (build-env-items (items-of env-val) 0 (list-new value))
                        (build-mount-items (items-of mount-val) 0 (list-new value))
                        (items-of cmd-val))))))))))))))
(fn apply-podman-stop ((args (list value))) value
  (if (one-str? args) (unmarshal (raw-invoke "theater:simple/podman" "stop" (marshal (list-get args 0)))) (failure "podman-stop expects a name")))
(fn apply-podman-rm ((args (list value))) value
  (if (i32.ne (list-len args) 2) (failure "podman-rm expects (podman-rm name force)")
    (if (i32.and (string-arg? (list-get args 0)) (bool-arg? (list-get args 1)))
      (unmarshal (raw-invoke "theater:simple/podman" "rm"
        (marshal (sequence (list-push (list-push (list-new value) (list-get args 0)) (list-get args 1))))))
      (failure "podman-rm expects a name string and a boolean force"))))
(fn apply-podman-list ((args (list value))) value
  (if (i32.ne (list-len args) 0) (failure "podman-list expects no arguments")
    (unmarshal (raw-invoke "theater:simple/podman" "list" (arg-tuple (list-new value))))))

; --- lifecycle -------------------------------------------------------------
; Each takes a subject actor id. monitor delivers the subject's chain events to
; the exported handle-actor-event -> (on-actor-event). Self-service: the runtime
; forces subscriber = this actor.
(fn apply-monitor ((args (list value))) value
  (if (one-str? args) (unmarshal (raw-invoke "theater:simple/lifecycle" "monitor" (marshal (list-get args 0)))) (failure "monitor expects a subject actor id")))
(fn apply-unmonitor ((args (list value))) value
  (if (one-str? args) (unmarshal (raw-invoke "theater:simple/lifecycle" "unmonitor" (marshal (list-get args 0)))) (failure "unmonitor expects a subject actor id")))
(fn apply-link ((args (list value))) value
  (if (one-str? args) (unmarshal (raw-invoke "theater:simple/lifecycle" "link" (marshal (list-get args 0)))) (failure "link expects a subject actor id")))
(fn apply-unlink ((args (list value))) value
  (if (one-str? args) (unmarshal (raw-invoke "theater:simple/lifecycle" "unlink" (marshal (list-get args 0)))) (failure "unlink expects a subject actor id")))

; --- process ---------------------------------------------------------------
; Native OS processes. spawn-spec is built field-for-field like container-spec;
; cwd/pty cross as option values, env as list<tuple<string,string>> (reusing the
; podman env helpers). spawn marshals the record alone (marshal-record); run needs
; the spec INSIDE a tuple with stdin bytes + an option timeout, so there it crosses
; as a registered aggregate (the (record spawn-spec ...) decl registers it in $types).
; pty is always none for now — a SOME pty needs a u16 value form the codec lacks.
(fn num-arg? ((v value)) s32 (value-case v ((integer n) 1) ((wide-integer n) 1) (else 0)))
(fn opt-str-none () value (compound (unary-type "option" (symbol "string")) "none" (list-new value)))
(fn opt-str-some ((s string)) value (compound (unary-type "option" (symbol "string")) "some" (list-push (list-new value) (text s))))
; A cwd arg: a non-empty string -> some, anything else (absent/"") -> none (the
; runtime's own cwd).
(fn cwd-opt ((v value)) value
  (value-case v
    ((text s) (if (i32.gt_s (i32.load (string-addr s)) (i32.const 0)) (opt-str-some s) (opt-str-none)))
    (else (opt-str-none))))
(fn opt-u64-none () value (compound (unary-type "option" (symbol "u64")) "none" (list-new value)))
(fn opt-u64-some ((v value)) value (compound (unary-type "option" (symbol "u64")) "some" (list-push (list-new value) (as-u64 v))))
(fn pty-tuple-ty () value
  (sequence (list-push (list-push (list-push (list-new value) (symbol "tuple")) (symbol "u16")) (symbol "u16"))))
(fn pty-none () value (compound (unary-type "option" (pty-tuple-ty)) "none" (list-new value)))
; option<tuple<u16,u16>> = some (cols rows). The inner value is a 2-element tuple of
; u16s; cols/rows coerce from REPL integers via as-u16.
(fn pty-some ((cols value) (rows value)) value
  (compound (unary-type "option" (pty-tuple-ty)) "some"
    (list-push (list-new value)
      (sequence (list-push (list-push (list-new value) (as-u16 cols)) (as-u16 rows))))))
(fn spawn-spec-names () (list value)
  (list-push (list-push (list-push (list-push (list-push (list-push (list-push (list-push (list-push (list-new value)
    (symbol "program")) (symbol "args")) (symbol "cwd")) (symbol "env")) (symbol "clear-env"))
    (symbol "pty")) (symbol "stdin")) (symbol "stdout")) (symbol "stderr")))
; The 9 spawn-spec field VALUES in pact order. clear-env off, stdio piped; `pty` is
; a caller-supplied option value (pty-none, or pty-some cols rows).
(fn spawn-spec-values ((program string) (arg-items (list value)) (cwd value) (env-items (list value)) (pty value)) (list value)
  (list-push (list-push (list-push (list-push (list-push (list-push (list-push (list-push (list-push (list-new value)
    (text program))
    (typed-list (symbol "string") arg-items))
    cwd)
    (typed-list (env-tuple-type) env-items))
    (boolean (i32.const 0)))
    pty)
    (text "pipe")) (text "pipe")) (text "pipe")))
(fn spawn-spec-blob ((program string) (arg-items (list value)) (cwd value) (env-items (list value)) (pty value)) any
  (marshal-record "spawn-spec" (spawn-spec-names) (spawn-spec-values program arg-items cwd env-items pty)))
; spawn-spec as an aggregate VALUE (for run, where the spec is one element of the
; arg tuple rather than the sole arg). The interpreter's top-level (record ...) decls
; don't populate the runtime $types, so register-record self-registers the schema on
; first use (idempotent, returns the id) — the same path unmarshal-record uses to
; rebuild host-returned records. enc-value then emits a proper Record node.
(fn spawn-spec-agg ((program string) (arg-items (list value)) (cwd value) (env-items (list value)) (pty value)) value
  (let (vals (spawn-spec-values program arg-items cwd env-items pty))
    (aggregate "spawn-spec" (register-record "spawn-spec" (spawn-spec-names) vals) "spawn-spec" vals)))

; (process-spawn program [args [cwd [env]]]) -> process-id. args = (a …) strings,
; cwd = "" or a dir, env = ((KEY VAL) …). Shorter forms default empty/none.
(fn apply-process-spawn ((args (list value))) value
  (let (n (list-len args))
    (if (i32.or (i32.lt_s n 1) (i32.gt_s n 4)) (failure "process-spawn expects (process-spawn program [args [cwd [env]]])")
      (if (i32.eq (string-arg? (list-get args 0)) (i32.const 0)) (failure "process-spawn expects a program name string")
        (let (args-val (if (i32.ge_s n 2) (list-get args 1) (sequence (list-new value))))
          (let (cwd-val (if (i32.ge_s n 3) (cwd-opt (list-get args 2)) (opt-str-none)))
            (let (env-val (if (i32.ge_s n 4) (list-get args 3) (sequence (list-new value))))
              (if (i32.eq (string-list? args-val) (i32.const 0)) (failure "process-spawn args must be a list of strings")
                (if (i32.eq (env-pairs? env-val) (i32.const 0)) (failure "process-spawn env must be a list of (key value) string pairs")
                  (unmarshal (raw-invoke "theater:simple/process" "spawn"
                    (spawn-spec-blob (as-string (list-get args 0)) (items-of args-val) cwd-val
                      (build-env-items (items-of env-val) (i32.const 0) (list-new value)) (pty-none)))))))))))))

; (process-run program [args [input [cwd [env]]]]) -> run-output. One-shot: spawn,
; feed `input` (string/bytes) to stdin, collect stdout/stderr, wait. The spec rides
; as element 0 of the (spec, input, timeout-ms) arg tuple (aggregate value).
(fn apply-process-run ((args (list value))) value
  (let (n (list-len args))
    (if (i32.or (i32.lt_s n 1) (i32.gt_s n 5)) (failure "process-run expects (process-run program [args [input [cwd [env]]]])")
      (if (i32.eq (string-arg? (list-get args 0)) (i32.const 0)) (failure "process-run expects a program name string")
        (let (args-val (if (i32.ge_s n 2) (list-get args 1) (sequence (list-new value))))
          (let (input-val (if (i32.ge_s n 3) (list-get args 2) (text "")))
            (let (cwd-val (if (i32.ge_s n 4) (cwd-opt (list-get args 3)) (opt-str-none)))
              (let (env-val (if (i32.ge_s n 5) (list-get args 4) (sequence (list-new value))))
                (if (i32.eq (string-list? args-val) (i32.const 0)) (failure "process-run args must be a list of strings")
                  (if (i32.eq (env-pairs? env-val) (i32.const 0)) (failure "process-run env must be a list of (key value) string pairs")
                    (unmarshal (raw-invoke "theater:simple/process" "run"
                      (marshal (sequence (list-push (list-push (list-push (list-new value)
                        (spawn-spec-agg (as-string (list-get args 0)) (items-of args-val) cwd-val
                          (build-env-items (items-of env-val) (i32.const 0) (list-new value)) (pty-none)))
                        (str-to-bytes input-val))
                        (opt-u64-none))))))))))))))))

(fn apply-process-write-stdin ((args (list value))) value
  (if (i32.ne (list-len args) 2) (failure "process-write-stdin expects (process-write-stdin process-id data)")
    (if (string-arg? (list-get args 0))
      (unmarshal (raw-invoke "theater:simple/process" "write-stdin" (str-bytes-tuple (list-get args 0) (list-get args 1))))
      (failure "process-write-stdin expects a process id (string) and data (string or byte list)"))))
(fn apply-process-close-stdin ((args (list value))) value
  (if (one-str? args) (unmarshal (raw-invoke "theater:simple/process" "close-stdin" (marshal (list-get args 0)))) (failure "process-close-stdin expects a process id")))
(fn apply-process-read ((args (list value))) value
  (let (n (list-len args))
    (if (i32.or (i32.lt_s n 2) (i32.gt_s n 3)) (failure "process-read expects (process-read process-id max-bytes [timeout-ms])")
      (if (i32.and (string-arg? (list-get args 0)) (num-arg? (list-get args 1)))
        (unmarshal (raw-invoke "theater:simple/process" "read"
          (marshal (sequence (list-push (list-push (list-push (list-new value)
            (list-get args 0)) (as-u32 (list-get args 1)))
            (if (i32.ge_s n 3) (opt-u64-some (list-get args 2)) (opt-u64-none)))))))
        (failure "process-read expects a process id and an integer max-bytes")))))
(fn apply-process-set-active ((args (list value))) value
  (if (two-str? args) (unmarshal (raw-invoke "theater:simple/process" "set-active" (arg-tuple args))) (failure "process-set-active expects a process id and mode")))
; (process-spawn-pty program cols rows [args [cwd [env]]]) -> id. Like process-spawn
; but on a PTY of (cols,rows): one combined output stream, stdin via the pty.
(fn apply-process-spawn-pty ((args (list value))) value
  (let (n (list-len args))
    (if (i32.or (i32.lt_s n 3) (i32.gt_s n 6)) (failure "process-spawn-pty expects (process-spawn-pty program cols rows [args [cwd [env]]])")
      (if (i32.eq (i32.and (string-arg? (list-get args 0)) (i32.and (num-arg? (list-get args 1)) (num-arg? (list-get args 2)))) (i32.const 0))
        (failure "process-spawn-pty expects a program (string) and integer cols, rows")
        (let (args-val (if (i32.ge_s n 4) (list-get args 3) (sequence (list-new value))))
          (let (cwd-val (if (i32.ge_s n 5) (cwd-opt (list-get args 4)) (opt-str-none)))
            (let (env-val (if (i32.ge_s n 6) (list-get args 5) (sequence (list-new value))))
              (if (i32.eq (string-list? args-val) (i32.const 0)) (failure "process-spawn-pty args must be a list of strings")
                (if (i32.eq (env-pairs? env-val) (i32.const 0)) (failure "process-spawn-pty env must be a list of (key value) string pairs")
                  (unmarshal (raw-invoke "theater:simple/process" "spawn"
                    (spawn-spec-blob (as-string (list-get args 0)) (items-of args-val) cwd-val
                      (build-env-items (items-of env-val) (i32.const 0) (list-new value))
                      (pty-some (list-get args 1) (list-get args 2))))))))))))))
(fn apply-process-resize ((args (list value))) value
  (if (i32.ne (list-len args) 3) (failure "process-resize expects (process-resize process-id cols rows)")
    (if (i32.and (string-arg? (list-get args 0)) (i32.and (num-arg? (list-get args 1)) (num-arg? (list-get args 2))))
      (unmarshal (raw-invoke "theater:simple/process" "resize"
        (marshal (sequence (list-push (list-push (list-push (list-new value)
          (list-get args 0)) (as-u16 (list-get args 1))) (as-u16 (list-get args 2)))))))
      (failure "process-resize expects a process id and integer cols, rows"))))
(fn apply-process-signal ((args (list value))) value
  (if (i32.ne (list-len args) 2) (failure "process-signal expects (process-signal process-id sig)")
    (if (i32.and (string-arg? (list-get args 0)) (num-arg? (list-get args 1)))
      (unmarshal (raw-invoke "theater:simple/process" "signal"
        (marshal (sequence (list-push (list-push (list-new value) (list-get args 0)) (list-get args 1))))))
      (failure "process-signal expects a process id and an integer signal"))))
(fn apply-process-kill ((args (list value))) value
  (if (one-str? args) (unmarshal (raw-invoke "theater:simple/process" "kill" (marshal (list-get args 0)))) (failure "process-kill expects a process id")))
(fn apply-process-status ((args (list value))) value
  (if (one-str? args) (unmarshal (raw-invoke "theater:simple/process" "status" (marshal (list-get args 0)))) (failure "process-status expects a process id")))
(fn apply-process-wait ((args (list value))) value
  (let (n (list-len args))
    (if (i32.or (i32.lt_s n 1) (i32.gt_s n 2)) (failure "process-wait expects (process-wait process-id [timeout-ms])")
      (if (string-arg? (list-get args 0))
        (unmarshal (raw-invoke "theater:simple/process" "wait"
          (marshal (sequence (list-push (list-push (list-new value) (list-get args 0))
            (if (i32.ge_s n 2) (opt-u64-some (list-get args 1)) (opt-u64-none)))))))
        (failure "process-wait expects a process id")))))
(fn apply-process-os-pid ((args (list value))) value
  (if (one-str? args) (unmarshal (raw-invoke "theater:simple/process" "os-pid" (marshal (list-get args 0)))) (failure "process-os-pid expects a process id")))
(fn apply-process-list ((args (list value))) value
  (if (i32.ne (list-len args) 0) (failure "process-list expects no arguments")
    (unmarshal (raw-invoke "theater:simple/process" "list" (arg-tuple (list-new value))))))
(fn apply-process-close ((args (list value))) value
  (if (one-str? args) (unmarshal (raw-invoke "theater:simple/process" "close" (marshal (list-get args 0)))) (failure "process-close expects a process id")))
(fn apply-process-transfer ((args (list value))) value
  (if (two-str? args) (unmarshal (raw-invoke "theater:simple/process" "transfer" (arg-tuple args))) (failure "process-transfer expects a process id and target actor")))

; --- inbound events --------------------------------------------------------
; Reading the buffer (see $events). Nothing here removes a firing: a reader names
; the last seq it has handled and gets what came after it.

; A seq as a value: a plain integer while it fits, so it reads back as typed.
(fn seq-value ((s s64)) value
  (if (i64.le_s s 2147483647s64) (integer (i32.wrap_i64 s)) (wide-integer s)))

(fn show-seq ((s s64)) string
  (if (i64.eq s 0s64) "0" (wide-digits s "")))

; A seq argument, or -1 when V is not an integer 0 or more.
(fn seq-arg ((v value)) s64
  (value-case v
    ((integer n) (if (i32.lt_s n 0) (i64.sub 0s64 1s64) (i64.extend_i32_s n)))
    ((wide-integer n) (if (i64.lt_s n 0s64) (i64.sub 0s64 1s64) n))
    ((u64-value n) (if (i64.lt_s n 0s64) (i64.sub 0s64 1s64) n))
    (else (i64.sub 0s64 1s64))))

; The window of firings after seq AFTER: the buffer index it starts at, how many
; it holds (at most MAX; MAX < 0 means all), the seq to resume from, and how many
; firings after AFTER the limit already dropped.
(fn window-start ((after s64)) s32
  (let (first (event-first-seq))
    (if (i64.lt_s after first) 0 (i32.wrap_i64 (i64.sub (i64.add after 1s64) first)))))

(fn window-count ((start s32) (max s32)) s32
  (let (avail (i32.sub (list-len (global.get $events)) start))
    (if (i32.lt_s avail 0) 0
      (if (i32.and (i32.ge_s max 0) (i32.lt_s max avail)) max avail))))

; The seq of the last firing in the window, or the head when it is empty (so a
; reader that lost firings moves past them).
(fn window-next ((start s32) (count s32)) s64
  (if (i32.gt_s count 0)
    (i64.add (event-first-seq) (i64.extend_i32_s (i32.sub (i32.add start count) 1)))
    (global.get $event-seq)))

(fn lost-after ((after s64)) s64
  (let (gap (i64.sub (i64.sub (event-first-seq) after) 1s64))
    (if (i64.gt_s gap 0s64) gap 0s64)))

; Firings START..END-1 with their seq in front: (seq handler result) or
; (seq handler event result).
(fn stamp-firings ((evs (list value)) (index s32) (end s32) (out (list value))) (list value)
  (if (i32.ge_s index end) out
    (stamp-firings evs (i32.add index 1) end
      (list-push out (with-seq (i64.add (event-first-seq) (i64.extend_i32_s index)) (list-get evs index))))))

(fn with-seq ((s s64) (f value)) value
  (value-case f
    ((sequence items) (sequence (copy-list items 0 (list-push (list-new value) (seq-value s)))))
    (else f)))

(fn copy-range ((evs (list value)) (index s32) (end s32) (out (list value))) (list value)
  (if (i32.ge_s index end) out
    (copy-range evs (i32.add index 1) end (list-push out (list-get evs index)))))

; The firings after AFTER, in one of three forms:
;   ""      (next lost firing...), each firing with its seq first
;   "text"  the drop line if any, then one "handler: result" line per firing
;   "wire"  "next lost" on the first line, then the text (for the daemon)
; NEXT is the seq to acknowledge once these are handled.
(fn render-events ((after s64) (max s32) (mode string)) value
  (if (i64.lt_s after 0s64) (failure "expected a seq: an integer 0 or more")
    (if (i64.gt_s after (global.get $event-seq))
      (failure (string-append "cursor " (string-append (show-seq after)
        (string-append " is after head " (show-seq (global.get $event-seq))))))
      (begin
        (trim-events)
        (let (start (window-start after))
          (let (count (window-count start max))
            (let (next (window-next start count))
              (let (lost (lost-after after))
                (if (i32.eq (string-len mode) 0)
                  (sequence (stamp-firings (global.get $events) start (i32.add start count)
                    (list-push (list-push (list-new value) (seq-value next)) (seq-value lost))))
                  (let (body (show-firings-range (global.get $events) start (i32.add start count)
                               (dropped-line (i32.wrap_i64 lost))))
                    (if (string=? mode "wire")
                      (text (string-append (show-seq next) (string-append " "
                        (string-append (show-seq lost) (string-append "\n" body)))))
                      (text body))))))))))))

; Optional arguments after the seq or cursor name: a count, and "text" or "wire".
(fn read-events ((after s64) (args (list value)) (i s32) (max s32) (mode string)) value
  (if (i32.ge_s i (list-len args)) (render-events after max mode)
    (value-case (list-get args i)
      ((integer m)
        (if (i32.lt_s m 0) (failure "the count must be 0 or more")
          (read-events after args (i32.add i 1) m mode)))
      ((text s)
        (if (i32.or (string=? s "text") (string=? s "wire"))
          (read-events after args (i32.add i 1) max s)
          (failure "the mode must be \"text\" or \"wire\"")))
      (else (failure "expected a count and/or \"text\" or \"wire\"")))))

; (events-after N [max] ["text"|"wire"]): the firings with seq > N. Removes nothing.
(fn apply-events-after ((args (list value))) value
  (if (i32.or (i32.lt_s (list-len args) 1) (i32.gt_s (list-len args) 3))
    (failure "events-after expects (events-after N [max] [\"text\"|\"wire\"])")
    (read-events (seq-arg (list-get args 0)) args 1 -1 "")))

(fn apply-event-head ((args (list value))) value
  (if (i32.ne (list-len args) 0) (failure "event-head expects no arguments")
    (seq-value (global.get $event-seq))))

; --- cursors ---------------------------------------------------------------
; A cursor is a reader's name and the last seq it acknowledged. Readers each
; keep their own, so they never take firings from one another. At most 16: a
; new name past that replaces the least recently used one (which, if used again,
; starts over at 0: duplicates, not loss).
(record event-cursor (name string) (seq s64) (used s32))
(global $cursors (list event-cursor) mut 0)
(global $cursor-clock s32 mut 0)

(fn cursor-index ((cs (list event-cursor)) (i s32) (name string)) s32
  (if (i32.ge_s i (list-len cs)) -1
    (if (string=? name (event-cursor.name (list-get cs i))) i
      (cursor-index cs (i32.add i 1) name))))

; The index of the least recently used cursor at or after I (BEST so far).
(fn oldest-cursor ((cs (list event-cursor)) (i s32) (best s32)) s32
  (if (i32.ge_s i (list-len cs)) best
    (oldest-cursor cs (i32.add i 1)
      (if (i32.lt_s (event-cursor.used (list-get cs i)) (event-cursor.used (list-get cs best))) i best))))

(fn without-cursor ((cs (list event-cursor)) (i s32) (skip s32) (out (list event-cursor))) (list event-cursor)
  (if (i32.ge_s i (list-len cs)) out
    (without-cursor cs (i32.add i 1) skip (if (i32.eq i skip) out (list-push out (list-get cs i))))))

(fn tick-cursor-clock () s32
  (begin (global.set $cursor-clock (i32.add (global.get $cursor-clock) 1)) (global.get $cursor-clock)))

; Set NAME to SEQ, creating it if needed; returns SEQ.
(fn put-cursor ((name string) (seq s64)) s64
  (let (cs (global.get $cursors))
    (let (at (cursor-index cs 0 name))
      (let (kept (if (i32.ge_s at 0) (without-cursor cs 0 at (list-new event-cursor))
                   (if (i32.ge_s (list-len cs) 16) (without-cursor cs 0 (oldest-cursor cs 1 0) (list-new event-cursor)) cs)))
        (begin
          (global.set $cursors (list-push kept (event-cursor name seq (tick-cursor-clock))))
          seq)))))

; NAME's seq, creating it at 0 (everything still buffered) if it is new.
(fn get-cursor ((name string)) s64
  (let (at (cursor-index (global.get $cursors) 0 name))
    (put-cursor name (if (i32.ge_s at 0) (event-cursor.seq (list-get (global.get $cursors) at)) 0s64))))

(fn cursor-name-arg ((args (list value)) (verb string)) string
  (if (i32.lt_s (list-len args) 1) ""
    (if (string-arg? (list-get args 0)) (as-string (list-get args 0)) "")))

(fn apply-event-cursor ((args (list value))) value
  (if (i32.or (i32.ne (list-len args) 1) (i32.eq (string-len (cursor-name-arg args "")) 0))
    (failure "event-cursor expects (event-cursor NAME)")
    (seq-value (get-cursor (cursor-name-arg args "")))))

; (event-ack NAME SEQ): NAME has handled everything up to SEQ. Never moves back.
(fn apply-event-ack ((args (list value))) value
  (if (i32.or (i32.ne (list-len args) 2) (i32.eq (string-len (cursor-name-arg args "")) 0))
    (failure "event-ack expects (event-ack NAME SEQ)")
    (let (seq (seq-arg (list-get args 1)))
      (if (i64.lt_s seq 0s64) (failure "event-ack expects a seq: an integer 0 or more")
        (if (i64.gt_s seq (global.get $event-seq))
          (failure (string-append "seq " (string-append (show-seq seq)
            (string-append " is after head " (show-seq (global.get $event-seq))))))
          (let (old (get-cursor (cursor-name-arg args "")))
            (seq-value (put-cursor (cursor-name-arg args "") (if (i64.gt_s seq old) seq old)))))))))

; (event-read NAME [max] ["text"|"wire"]): the firings after NAME's cursor.
; Does not move the cursor; acknowledge with event-ack after handling them.
(fn apply-event-read ((args (list value))) value
  (if (i32.or (i32.or (i32.lt_s (list-len args) 1) (i32.gt_s (list-len args) 3))
        (i32.eq (string-len (cursor-name-arg args "")) 0))
    (failure "event-read expects (event-read NAME [max] [\"text\"|\"wire\"])")
    (read-events (get-cursor (cursor-name-arg args "")) args 1 -1 "")))

(fn show-cursors ((cs (list event-cursor)) (i s32) (out (list value))) value
  (if (i32.ge_s i (list-len cs)) (sequence out)
    (show-cursors cs (i32.add i 1)
      (list-push out (sequence (list-push (list-push (list-new value)
        (text (event-cursor.name (list-get cs i)))) (seq-value (event-cursor.seq (list-get cs i)))))))))

(fn apply-event-cursors ((args (list value))) value
  (if (i32.ne (list-len args) 0) (failure "event-cursors expects no arguments")
    (show-cursors (global.get $cursors) 0 (list-new value))))

(fn apply-event-cursor-drop ((args (list value))) value
  (if (i32.or (i32.ne (list-len args) 1) (i32.eq (string-len (cursor-name-arg args "")) 0))
    (failure "event-cursor-drop expects (event-cursor-drop NAME)")
    (let (at (cursor-index (global.get $cursors) 0 (cursor-name-arg args "")))
      (begin
        (if (i32.ge_s at 0)
          (begin (global.set $cursors (without-cursor (global.get $cursors) 0 at (list-new event-cursor))) 0)
          0)
        (nil)))))

; (poll-events) / (poll-events "text"): the firings since the last poll, in the
; shapes they have always had: (firing...), with the count of dropped firings
; first after drops, or "handler: result" lines. It reads through its own cursor,
; "poll", so it no longer takes firings from theater-repl read/follow/wait.
(fn apply-poll-events ((args (list value))) value
  (let (n (list-len args))
    (if (i32.gt_s n 1) (failure "poll-events expects no argument or \"text\"")
      (if (if (i32.eq n 1) (i32.eq (text-mode? (list-get args 0)) 0) 0)
        (failure "poll-events expects no argument or \"text\"")
        (begin
          (trim-events)
          (let (after (get-cursor "poll"))
            (let (start (window-start after))
              (let (end (i32.add start (window-count start -1)))
                (let (lost (i32.wrap_i64 (lost-after after)))
                  (begin
                    (put-cursor "poll" (window-next start (i32.sub end start)))
                    (if (i32.eq n 1)
                      (text (show-firings-range (global.get $events) start end (dropped-line lost)))
                      (sequence (copy-range (global.get $events) start end
                        (if (i32.gt_s lost 0) (list-push (list-new value) (integer lost)) (list-new value)))))))))))))))

(fn dropped-line ((dropped s32)) string
  (if (i32.gt_s dropped 0)
    (string-append "(" (string-append (show-integer dropped) " earlier firings dropped)"))
    ""))

; (event-buffer N) keeps the newest N firings (0 turns buffering off) and returns
; the old limit.
(fn apply-event-buffer ((args (list value))) value
  (if (i32.ne (list-len args) 1) (failure "event-buffer expects (event-buffer N)")
    (value-case (list-get args 0)
      ((integer limit)
        (if (i32.lt_s limit 0) (failure "event-buffer expects a limit of 0 or more")
          (let (old (global.get $event-limit))
            (begin
              (global.set $event-limit limit)
              (trim-events)
              (integer old)))))
      (else (failure "event-buffer expects an integer limit")))))

; (step-limit) is the limit the next evaluation or handler call gets; (step-limit N)
; sets it and returns the old one. The ceiling keeps a runaway loop short enough for
; `theater-repl stop` to reach the actor (it gives up after 15 s; a step took 0.12 to
; 0.5 us when measured, so 20M is 2.5 to 10 s). The floor keeps enough steps to
; evaluate another (step-limit N), so a session cannot lock itself out.
(fn apply-step-limit ((args (list value))) value
  (if (i32.eq (list-len args) 0) (integer (global.get $next-step-limit))
    (if (i32.ne (list-len args) 1) (failure "step-limit expects (step-limit) or (step-limit N)")
      (value-case (list-get args 0)
        ((integer limit)
          (if (i32.or (i32.lt_s limit 1000) (i32.gt_s limit 20000000))
            (failure "step-limit expects a limit from 1000 to 20000000")
            (let (old (global.get $next-step-limit))
              (begin
                (global.set $next-step-limit limit)
                (integer old)))))
        (else (failure "step-limit expects an integer limit"))))))

; (memory-stats): heap bytes in use, and the sizes of the session's long-lived
; tables, as (name count) pairs. heap-bytes is the allocator's live bytes (block
; headers included): what is allocated and not yet freed, which still includes
; garbage nothing frees yet. heap-pages is the linear memory's size in 64 KiB
; pages (the stats record's +12): memory never shrinks, so it is the high-water
; mark, and it is what runs into the session's memory limit. steps-most is the
; most steps a finished evaluation or handler call took; step-limit is (step-limit).
(fn stat ((name string) (n s32)) value
  (sequence (list-push (list-push (list-new value) (text name)) (integer n))))
(fn apply-memory-stats ((args (list value))) value
  (if (i32.ne (list-len args) 0) (failure "memory-stats expects no arguments")
    (begin
      (trim-events)
      (sequence (list-push (list-push (list-push (list-push (list-push (list-push (list-push (list-push (list-push (list-push (list-push (list-push (list-push (list-new value)
        (stat "heap-bytes" (i32.load (heap-stats))))
        (stat "heap-pages" (i32.load (i32.add (heap-stats) 12))))
        (stat "bindings" (list-len (global.get $bindings))))
        (stat "modules" (list-len (global.get $modules))))
        (stat "types" (list-len (global.get $types))))
        (stat "macros" (list-len (global.get $session-macros))))
        (stat "events" (list-len (global.get $events))))
        (stat "events-dropped" (global.get $events-dropped)))
        (stat "handles" (list-len (global.get $handles))))
        (stat "event-seq" (i32.wrap_i64 (global.get $event-seq))))
        (stat "cursors" (list-len (global.get $cursors))))
        (stat "steps-most" (global.get $steps-most)))
        (stat "step-limit" (global.get $next-step-limit)))))))

(fn text-mode? ((v value)) s32
  (if (string-arg? v) (string=? (as-string v) "text") 0))

; One "handler: result" line per firing INDEX..END-1, after OUT (the drop line, or "").
(fn show-firings-range ((evs (list value)) (index s32) (end s32) (out string)) string
  (if (i32.ge_s index end) out
    (show-firings-range evs (i32.add index 1) end
      (string-append (if (string-len out) (string-append out "\n") out)
        (show-firing (list-get evs index))))))

(fn show-firing ((firing value)) string
  (value-case firing
    ((sequence items)
      (if (i32.or (i32.lt_s (list-len items) 2) (i32.gt_s (list-len items) 3)) (show firing)
        (string-append (show-raw (list-get items 0))
          (string-append ": " (show-raw (list-get items (i32.sub (list-len items) 1)))))))
    (else (show firing))))

; A string as its bare contents; any other value as show prints it.
(fn show-raw ((v value)) string
  (if (string-arg? v) (as-string v) (show v)))

; Live catalog of the Theater host verbs, so a session can discover them cold.
; Deeper, in-shell docs for the parts that need more than one line — reachable as
; (help "tcp") / (help "triggers"). Keeps the bare (help) catalog scannable.
(fn help-topic ((topic string)) string
  (cond
    ((string=? topic "tcp")
      "TCP (theater:simple/tcp) — works both directions.\n\nCLIENT (outbound):\n  (tcp-connect \"host:port\")    -> (ok ... conn-id)\n  (tcp-send conn \"text\")       -> bytes sent\n  (tcp-receive conn max-bytes) -> (ok (list u8) ...)   ; pull\n  (tcp-set-read-timeout ms)    ; pull receives give up after ms (0: never); this actor's only\n  (tcp-set-write-timeout ms)   ; a send the peer doesn't take within ms errs and closes (0: never)\n  (tcp-close conn)\n\nSERVER (inbound, event-driven — you do NOT call tcp-accept):\n  Define handlers, then listen:\n    (define on-connection (lambda (cid) cid))   ; a new PENDING connection id\n    (define on-data       (lambda (e) e))       ; e = (conn-id bytes): (car e), (car (cdr e))\n    (define on-close      (lambda (e) e))       ; e = (conn-id reason): (car e), (car (cdr e))\n    (tcp-listen \"127.0.0.1:9000\")             ; starts a background accept loop\n  Theater calls on-connection when a client connects. To read that connection:\n    (tcp-activate cid)              ; PENDING -> active (required first)\n    (tcp-set-active cid \"active\")  ; push mode: on-data fires per read\n    ;; or leave it activated and (tcp-receive cid max) to pull.\n  Drain firings with (poll-events).  See also: (help \"triggers\")")
    ((string=? topic "triggers")
      "Inbound triggers — Theater calls back into this live session by invoking a\nhandler you DEFINE by name. Defining it is all it takes; firings buffer and are\nread with theater-repl read / follow / wait <id> (or (events-after N) here).\n\n  on-tick       (lambda (name) ...)   after (set-interval name ms)\n  on-spawn      (lambda (e) ...)      after (subscribe-spawns); e=(seq id name parent)\n  on-message    (lambda (e) ...)      after (msg-register); e=(bytes) 1-elt list: (bytes->string (car e))\n  on-request    (lambda (e) ...)      after (msg-register); e=(request-id bytes); its answer, a string or bytes,\n                                      is the requester's reply (anything else, or no handler: an error saying why)\n  on-connection (lambda (cid) ...)    after (tcp-listen ...)\n  on-data       (lambda (e) ...)      TCP active mode; e=(conn-id bytes) 2-elt list, use car/cdr\n  on-close      (lambda (e) ...)      TCP closed; e=(conn-id reason) 2-elt list, use car/cdr\n  on-actor-event (lambda (e) ...)     after (monitor id); e=(seq subject event-type data)\n\nEach firing records (handler-name handler-result), or (handler-name event\nhandler-result) when the event was not handled (no handler, or it failed);\n(poll-events) returns those lists. (poll-events \"text\") returns one\n\"handler: result\" line per firing instead (event left out, a string result raw);\ntheater-repl read/follow print that, and read --full / follow --full print the\nlists. Scripts should parse --full: a raw result can span lines.\nBytes that are not UTF-8 show as \\xHH, in any result; in --full they read back as the byte.\n\nThe buffer keeps the newest 256 firings and drops older ones. After drops,\n(poll-events) puts the count first, (N firing ...), and the text form starts with\n\"(N earlier firings dropped)\". (event-buffer N) sets the limit (0 = keep none;\nhandlers still run) and returns the old one.\n\nReading never removes firings. Each has a seq (1, 2, 3, ...):\n  (events-after N [max] [\"text\"])  firings after seq N: (next lost (seq handler result) ...)\n  (event-read NAME [max] [\"text\"])  the same, after cursor NAME (new cursors start at 0)\n  (event-ack NAME SEQ)    NAME has handled up to SEQ (never moves back)\n  (event-cursors) (event-cursor NAME) (event-cursor-drop NAME) (event-head)\nlost counts firings after N that the limit dropped. Acknowledge NEXT once handled.\ntheater-repl read, follow and wait use cursors \"read\", \"follow\" and \"wait\";\n(poll-events) uses \"poll\", so none of them takes firings from another. Redefine any handler mid-stream to change behavior.  See also: (help \"tcp\")")
    ((string=? topic "modules")
      "Modules — load a library with (require NAME \"path\") at top level.\n\n  (require greet \"lib/greet.wisp\")   ; read the file, bind greet's provides\n  (hi \"bob\")                          ; provided names come in UNQUALIFIED (not greet.hi)\n  (require greet)                     ; reuse an already-loaded greet\n  (reload greet)                      ; re-read lib/greet.wisp after editing it\n\nrequire loads a module once per session: requiring an already-loaded NAME does\nnot re-read the file. To pick up an edit, (reload NAME) re-reads the source NAME\nwas loaded from into a fresh module env and rebinds the copies in EVERY module of\nthis session that imported it. It returns the names the new version no longer\nprovides (now unbound; () if none); newly provided names need (require NAME)\nagain. Shallow: NAME's own requires are not reloaded.\n\nNAME's records, variants, globals, traits and instances are declared again.\nAn unchanged record or variant stays the same type, so values made before the\nreload still work; a changed one is a new type, and old values fail its checks.\nA mut global whose type is unchanged KEEPS its value across reload (a const\ntakes its new initializer); to reset one, (global.set $g value) after reload.\nIf the new source fails,\nnothing changes and reload returns the error. A value copied by hand, like\n(define f hi), is not an import and keeps the old code.\n\nIf a require fails (the file cannot be read or parsed, a form in it fails, or it\nprovides a name it does not define), nothing it loaded is kept, and the error\nnames the form that failed: cannot load module web: web.wisp: in (define x ...):\nunbound symbol: y. Fix the file and run the same (require NAME \"path\") again.\n\nA path starting \"./\" or \"../\" names a file next to the module that requires it\n(at top level, from the root), so a library's modules can require one another\nwherever it sits: (require store \"./store.wisp\"). It never climbs above the root.\n\nThe standard library is built into the daemon, whatever its filesystem root; a\nfile at the same path under the root shadows it:\n  (require list \"std/list.wisp\")     ; map filter fold reverse append nth member sort\n  (require str \"std/str.wisp\")       ; split join number->string u64->string string->number index-of index-of-sub ...\n  (require result \"std/result.wisp\") ; is-some is-none opt-or is-ok is-err res-or res-or-else err-or\nA session has one module per NAME, so requiring str after loading another str\nreuses the first.")
    (else (string-append "no such help topic: " (string-append topic "\ntry (help), (help \"tcp\"), (help \"triggers\"), (help \"modules\")")))))

(fn apply-help ((args (list value))) value
  (if (i32.eq (list-len args) 0)
    (text (string-append "Wisp REPL — a live session that drives and observes Theater.\nDefinitions accumulate: (define x ...) / (define f (lambda ...)) persist.\n\n"
      (string-append "self/rpc:  (self) (log msg) (panic reason) (start-arg key) (describe id) (exports id) (implements id iface) (call id fn arg...)\n"
        (string-append "store:     (store-new) (store-put id text) (store-get id ref) (store-label id lbl ref)\n           (store-get-by-label id lbl) (store-list-labels id) (store-exists id ref) (store-size id) (store-put-at id lbl text)\n"
          (string-append "runtime:   (spawn-actor manifest-path [wasm-bytes]) -> actor-id   (list-actors) (actor-status id) (actor-state id) (actor-manifest id)\n           (stop-actor id) (kill-actor id) (subscribe-spawns) (unsubscribe-spawns) (shutdown-runtime)\nsessions:  (sessions) -> typed list of (session-info id name actor age-secs), one per REPL session;\n           actor is the address msg-send takes. Read one: (match (list-get (sessions) 0) ((session-info id name actor age) actor))\n           (handler-types) -> the daemon's handler types, sorted: a spawner writes a [[handler]] block for each\n"
            (string-append "messaging: (msg-register) (msg-send id text) (msg-request id text) (msg-list-requests)\n           (msg-respond req text) (msg-cancel req) (msg-open id text) (msg-send-channel cid text) (msg-close-channel cid)\n"
              (string-append "files:     (fs-read p) -> (ok bytes)   (fs-read-text p) -> (ok \"text\")   (fs-write p text) (fs-exists p) (fs-list p) (fs-meta p) (fs-append p text) (fs-delete p) (fs-mkdir p) (fs-rmdir p)\n           durable: (fs-write-durable p text) replaces p all-or-nothing, on disk when it returns   (fs-sync p) (fs-sync-dir p) (fs-rename from to)\n"
                (string-append "http:      (http-get url) (http-req method url [headers [body]])  headers=((name value)...) body=string|bytes\n           -> (ok (http-response status headers body)); hosts are allowed by config.toml [http] allowed_hosts\nassembler: (wat-to-wasm wat-text)\ncrypto:    (sha256 string-or-bytes) -> 64 hex chars   (verify public-key-hex sig-hex text) -> true/false\n           (key-new name) (key-public name) -> (ok public-key-hex)   (key-list) -> (ok names)   (sign name text) -> (ok sig-hex); keys stay in the daemon, config.toml [keys] dir\n           (p256-key-new name) (p256-public name) -> (ok public-key-base64url)   (vapid-header name audience subject) -> (ok \"vapid t=..., k=...\")\n           (webpush-encrypt p256dh auth payload) -> (ok bytes)   RFC 8291 aes128gcm, for (http-req \"POST\" endpoint headers bytes)\n           (x25519-key-new name) (x25519-public name) -> (ok public-key-hex)   (seal public-key-hex text) -> (ok bytes)   (open name sealed) -> (ok bytes)\n           (scrypt-hash password) -> (ok \"scrypt$N$r$p$salt$hash\")   (scrypt-check password line) -> true/false\n           (random-bytes n) -> (ok bytes), n 1-1024   (hmac-sha1 key data) (hmac-sha256 key data) -> lowercase hex\n"
                  (string-append "timer:     (now) (set-interval name ms) (clear-interval name)        terminal: (term-write s) (term-size) (term-raw bool) ...\n"
                    (string-append "tcp:       (tcp-connect addr) (tcp-send conn data) (tcp-receive conn max) (tcp-close conn) (tcp-listen addr) ...   see (help \"tcp\")\nudp:       (udp-bind addr) (udp-send-to sock peer data) (udp-recv-from sock max) (udp-send sock data) (udp-connect sock peer) (udp-close sock) (udp-set-recv-timeout sock ms) ...\n"
                      (string-append "process:   (process-run prog [args [input [cwd [env]]]]) one-shot -> run-output   (process-spawn prog [args [cwd [env]]]) -> id   (process-spawn-pty prog cols rows [args [cwd [env]]]) -> id\n           (process-read id max [ms]) (process-write-stdin id data) (process-close-stdin id) (process-set-active id mode) (process-resize id cols rows) (process-wait id [ms]) (process-status id) (process-signal id n) (process-kill id) (process-os-pid id) (process-list) (process-close id)\n           active output -> define on-output / on-exit, then (poll-events)\n"
                      (string-append "podman:    (podman-run image name [env [cmd [mounts]]])  env=((K V)...) cmd=(a b...) mounts=((src tgt [ro])...)   (podman-stop name) (podman-rm name force) (podman-list)\n"
                        (string-append "lifecycle: (monitor id) (unmonitor id) (link id) (unlink id)   watch/fate-share another actor; monitor -> on-actor-event\nchain:     (chain-watch id) record actor id's event chain (newest 256, hashes + sizes, never payloads; stops when it stops)\n           (chain-head id) -> (chain-head hash count recording)   (chain-tail id n) -> latest n (chain-event hash parent event-type data-bytes)\n           (chain-verify id) -> (chain-check ok count kept dropped breaks from-root)   (chain-unwatch id); all (ok ...)/(err ...), full actor ids\n"
                        (string-append "core:      (define x v) (lambda (a b) body ...) (let (x v) body ...) (begin a ...)   a body of several forms runs them in order and gives the last value\nnumbers:   (+ a b) (- a b) (* a b) (/ a b) (= a b) (< a b) (> a b) (<= a b) (>= a b)   s32 s64 f32 f64 u64 u32 u16 (unsigned ones wrap)\n           both the same type (literals too: (/ (now) 1000u64))   casts: (s32 x) (s64 x) (f32 x) (f64 x)\nstrings:   (string-append s ...) any number, none gives \"\"   (string-len s) (string-ref s i) (string-index s byte-or-string [from]) -> position or -1   (substring s from to) (string=? a b) (bytes->string bs) (string->bytes s)\n           code points: (utf8-length s) (utf8-offset s k) (utf8-substring s from to)   (string->s32 s) -> (some n) or (none)   (hex? s) lowercase hex\ncontrol:   (if c then else) (cond (test body ...) ... (else body ...)) (and a ...) (or a ...) (not x)\n           and/or stop early and return the deciding value; false, 0 and () are false, all else true\n"
                        (string-append "lists:     (list a ...) (car xs) (cdr xs) (length xs) (null? xs) (cons x quoted-xs)   errors: (error msg) aborts with msg\n           (list-len xs) (list-get xs i) (list-push xs x) take (list ...) and (list-new T) lists alike;\n           list-push returns the new list (use the result; do not count on xs changing)\n"
                        (string-append "vectors:   (vector a ...) (make-vector n fill) (list->vector xs) (vector-ref v i) (vector-set! v i x) (vector-push! v x) (vector-pop! v) (vector-length v) (vector->list v) (vector-copy v)\nmaps:      (hash-map k v ...) (map-get m k) -> (some v)/(none) (map-has? m k) (map-set! m k v) (map-delete! m k) (map-count m) (map-keys m) (map-values m) (map->list m) (map-copy m)\n           vectors and maps change in place and are shared (! verbs); keys: integers, strings, symbols, bytes, bools, lists of these   (equal? a b) compares structure\n"
                        (string-append "triggers:  define on-tick/on-spawn/on-message/on-request/on-connection/on-data/on-close/on-actor-event; (events-after N) (event-read cursor) (event-ack cursor seq) (poll-events)   (event-buffer N) keep N (256)   see (help \"triggers\")\n"
                        (string-append "session:   (handles) open timers/listeners/connections/processes/channels as (kind id)   (memory-stats) heap bytes + table sizes   (step-limit [N]) steps per evaluation or handler call (default 1000000, at most 20000000), from the next one\n"
                        (string-append "modules:   (require NAME \"path\") load once, bind provides unqualified   (reload NAME) re-read an edited module   see (help \"modules\")\n"
                          "topics:    (help \"tcp\")   (help \"triggers\")   (help \"modules\")")))))))))))))))))))
    (if (string-arg? (list-get args 0))
      (text (help-topic (as-string (list-get args 0))))
      (failure "help expects an optional topic string"))))

; Run a host verb, then keep the (handles) table in step with what it opened or closed.
(fn apply-host-builtin ((name string) (args (list value))) value
  (let (result (apply-host-verb name args))
    (begin (track-verb name args result) result)))

(fn apply-host-verb ((name string) (args (list value))) value
  (cond
    ((string=? name "self") (apply-self args))
    ((string=? name "log") (apply-log args))
    ((string=? name "panic") (apply-panic args))
    ((string=? name "start-arg") (apply-start-arg args))
    ((string=? name "start-outcome") (apply-start-outcome args))
    ((string=? name "call") (apply-call args))
    ((string=? name "describe") (apply-describe args))
    ((string=? name "exports") (apply-exports args))
    ((string=? name "implements") (apply-implements args))
    ((string=? name "store-new") (apply-store-new args))
    ((string=? name "store-get") (apply-store-get args))
    ((string=? name "store-get-by-label") (apply-store-get-by-label args))
    ((string=? name "store-list-labels") (apply-store-list-labels args))
    ((string=? name "store-exists") (apply-store-exists args))
    ((string=? name "store-size") (apply-store-size args))
    ((string=? name "store-put") (apply-store-put args))
    ((string=? name "store-label") (apply-store-label args))
    ((string=? name "store-put-at") (apply-store-put-at args))
    ((string=? name "list-actors") (apply-runtime-list-actors args))
    ((string=? name "actor-status") (apply-runtime-status args))
    ((string=? name "actor-state") (apply-runtime-state args))
    ((string=? name "actor-manifest") (apply-runtime-manifest args))
    ((string=? name "stop-actor") (apply-runtime-stop args))
    ((string=? name "kill-actor") (apply-runtime-kill args))
    ((string=? name "subscribe-spawns") (apply-runtime-subscribe args))
    ((string=? name "unsubscribe-spawns") (apply-runtime-unsubscribe args))
    ((string=? name "shutdown-runtime") (apply-runtime-shutdown args))
    ((string=? name "spawn-actor") (apply-spawn-actor args))
    ((string=? name "sessions") (apply-sessions args))
    ((string=? name "handler-types") (apply-handler-types args))
    ((string=? name "sha256") (apply-sha256 args))
    ((string=? name "key-new") (apply-key-new args))
    ((string=? name "key-public") (apply-key-public args))
    ((string=? name "key-list") (apply-key-list args))
    ((string=? name "sign") (apply-sign args))
    ((string=? name "totp-check") (apply-totp-check args))
    ((string=? name "verify") (apply-verify args))
    ((string=? name "p256-key-new") (apply-p256-key-new args))
    ((string=? name "p256-public") (apply-p256-public args))
    ((string=? name "vapid-header") (apply-vapid-header args))
    ((string=? name "webpush-encrypt") (apply-webpush-encrypt args))
    ((string=? name "x25519-key-new") (apply-x25519-key-new args))
    ((string=? name "x25519-public") (apply-x25519-public args))
    ((string=? name "seal") (apply-seal args))
    ((string=? name "open") (apply-open args))
    ((string=? name "scrypt-hash") (apply-scrypt-hash args))
    ((string=? name "scrypt-check") (apply-scrypt-check args))
    ((string=? name "random-bytes") (apply-random-bytes args))
    ((string=? name "hmac-sha1") (apply-hmac-sha1 args))
    ((string=? name "hmac-sha256") (apply-hmac-sha256 args))
    ((string=? name "chain-watch") (apply-chain-watch args))
    ((string=? name "chain-unwatch") (apply-chain-unwatch args))
    ((string=? name "chain-head") (apply-chain-head args))
    ((string=? name "chain-tail") (apply-chain-tail args))
    ((string=? name "chain-verify") (apply-chain-verify args))
    ((string=? name "msg-register") (apply-msg-register args))
    ((string=? name "msg-send") (apply-msg-send args))
    ((string=? name "msg-request") (apply-msg-request args))
    ((string=? name "msg-list-requests") (apply-msg-list-requests args))
    ((string=? name "msg-respond") (apply-msg-respond args))
    ((string=? name "msg-cancel") (apply-msg-cancel args))
    ((string=? name "msg-open") (apply-msg-open args))
    ((string=? name "msg-send-channel") (apply-msg-send-channel args))
    ((string=? name "msg-close-channel") (apply-msg-close-channel args))
    ((string=? name "wat-to-wasm") (apply-wat-to-wasm args))
    ((string=? name "marshal") (apply-marshal args))
    ((string=? name "unmarshal") (apply-unmarshal args))
    ((string=? name "now") (apply-timer-now args))
    ((string=? name "set-interval") (apply-timer-set args))
    ((string=? name "clear-interval") (apply-timer-clear args))
    ((string=? name "fs-read") (apply-fs-read args))
    ((string=? name "fs-read-text") (apply-fs-read-text args))
    ((string=? name "fs-exists") (apply-fs-exists args))
    ((string=? name "fs-list") (apply-fs-list args))
    ((string=? name "fs-meta") (apply-fs-meta args))
    ((string=? name "fs-write") (apply-fs-write args))
    ((string=? name "fs-append") (apply-fs-append args))
    ((string=? name "fs-delete") (apply-fs-delete args))
    ((string=? name "fs-mkdir") (apply-fs-mkdir args))
    ((string=? name "fs-rmdir") (apply-fs-rmdir args))
    ((string=? name "fs-sync") (apply-fs-sync args))
    ((string=? name "fs-sync-dir") (apply-fs-sync-dir args))
    ((string=? name "fs-rename") (apply-fs-rename args))
    ((string=? name "fs-write-durable") (apply-fs-write-durable args))
    ((string=? name "term-write") (apply-term-write args))
    ((string=? name "term-write-err") (apply-term-write-err args))
    ((string=? name "term-raw") (apply-term-raw args))
    ((string=? name "term-size") (apply-term-size args))
    ((string=? name "term-input") (apply-term-input args))
    ((string=? name "http-get") (apply-http-get args))
    ((string=? name "http-req") (apply-http-req args))
    ((string=? name "poll-events") (apply-poll-events args))
    ((string=? name "events-after") (apply-events-after args))
    ((string=? name "event-head") (apply-event-head args))
    ((string=? name "event-cursor") (apply-event-cursor args))
    ((string=? name "event-ack") (apply-event-ack args))
    ((string=? name "event-read") (apply-event-read args))
    ((string=? name "event-cursors") (apply-event-cursors args))
    ((string=? name "event-cursor-drop") (apply-event-cursor-drop args))
    ((string=? name "event-buffer") (apply-event-buffer args))
    ((string=? name "step-limit") (apply-step-limit args))
    ((string=? name "handles") (apply-handles args))
    ((string=? name "memory-stats") (apply-memory-stats args))
    ((string=? name "help") (apply-help args))
    ((string=? name "tcp-connect") (apply-tcp-connect args))
    ((string=? name "udp-bind") (apply-udp-bind args))
    ((string=? name "udp-close") (apply-udp-close args))
    ((string=? name "udp-connect") (apply-udp-connect args))
    ((string=? name "udp-disconnect") (apply-udp-disconnect args))
    ((string=? name "udp-local-addr") (apply-udp-local-addr args))
    ((string=? name "udp-connected-peer") (apply-udp-connected-peer args))
    ((string=? name "udp-send-to") (apply-udp-send-to args))
    ((string=? name "udp-send") (apply-udp-send args))
    ((string=? name "udp-recv-from") (apply-udp-recv-from args))
    ((string=? name "udp-set-active") (apply-udp-set-active args))
    ((string=? name "udp-set-recv-timeout") (apply-udp-set-recv-timeout args))
    ((string=? name "process-spawn") (apply-process-spawn args))
    ((string=? name "process-run") (apply-process-run args))
    ((string=? name "process-write-stdin") (apply-process-write-stdin args))
    ((string=? name "process-close-stdin") (apply-process-close-stdin args))
    ((string=? name "process-read") (apply-process-read args))
    ((string=? name "process-set-active") (apply-process-set-active args))
    ((string=? name "process-spawn-pty") (apply-process-spawn-pty args))
    ((string=? name "process-resize") (apply-process-resize args))
    ((string=? name "process-signal") (apply-process-signal args))
    ((string=? name "process-kill") (apply-process-kill args))
    ((string=? name "process-status") (apply-process-status args))
    ((string=? name "process-wait") (apply-process-wait args))
    ((string=? name "process-os-pid") (apply-process-os-pid args))
    ((string=? name "process-list") (apply-process-list args))
    ((string=? name "process-close") (apply-process-close args))
    ((string=? name "process-transfer") (apply-process-transfer args))
    ((string=? name "tcp-listen") (apply-tcp-listen args))
    ((string=? name "tcp-accept") (apply-tcp-accept args))
    ((string=? name "tcp-activate") (apply-tcp-activate args))
    ((string=? name "tcp-set-active") (apply-tcp-set-active args))
    ((string=? name "tcp-transfer") (apply-tcp-transfer args))
    ((string=? name "tcp-transfer-async") (apply-tcp-transfer-async args))
    ((string=? name "tcp-peer") (apply-tcp-peer args))
    ((string=? name "tcp-is-tls") (apply-tcp-is-tls args))
    ((string=? name "tcp-send") (apply-tcp-send args))
    ((string=? name "tcp-receive") (apply-tcp-receive args))
    ((string=? name "tcp-set-read-timeout") (apply-tcp-set-read-timeout args))
    ((string=? name "tcp-set-write-timeout") (apply-tcp-set-write-timeout args))
    ((string=? name "tcp-close") (apply-tcp-close args))
    ((string=? name "tcp-close-listener") (apply-tcp-close-listener args))
    ((string=? name "tcp-tls-server") (apply-tcp-tls-server args))
    ((string=? name "tcp-tls-client") (apply-tcp-tls-client args))
    ((string=? name "podman-run") (apply-podman-run args))
    ((string=? name "podman-stop") (apply-podman-stop args))
    ((string=? name "podman-rm") (apply-podman-rm args))
    ((string=? name "podman-list") (apply-podman-list args))
    ((string=? name "monitor") (apply-monitor args))
    ((string=? name "unmonitor") (apply-unmonitor args))
    ((string=? name "link") (apply-link args))
    ((string=? name "unlink") (apply-unlink args))
    (else (failure (string-append "unknown host builtin: " name)))))
