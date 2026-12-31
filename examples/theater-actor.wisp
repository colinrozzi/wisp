; A typed Theater actor: it logs, keeps state, answers messages and has a timer.
; docs/TYPED-ACTOR.md explains it; wisp/actor/theater-repl/tests/typed_actor.rs runs it.

(import theater:simple/self log ((msg string)) unit)
(import theater:simple/timer set-interval ((name string) (interval-ms u64)) result<string string>)
(import theater:simple/message-server-host register () result<unit string>)

; State lives in the module. A global starts as an integer constant, so init sets this one.
(global $last-caller string mut 0)

(export "theater:simple/actor.init"
  (fn init ((config any)) result<unit string>
    (begin
      (global.set $last-caller "nobody")
      (log "greeter: started")
      (match (register)
        ((err why) (err unit string why))
        ((ok _)
          (match (set-interval "heartbeat" 60000u64)
            ((err why) (err unit string why))
            ((ok _) (ok unit string (tuple)))))))))

(export "theater:simple/message-server-client.handle-request"
  (fn handle-request ((request-id string) (message list<u8>)) result<option<list<u8>> string>
    (let (name (string-from-bytes message))
    (let (reply (string-append "hello " (string-append name
                  (string-append ", after " (global.get $last-caller)))))
      (begin
        (log (string-append "greeter: " reply))
        (global.set $last-caller name)
        (ok option<list<u8>> string (some list<u8> (string-to-bytes reply))))))))

(export "theater:simple/timer.handle-tick"
  (fn handle-tick ((name string)) result<unit string>
    (begin
      (log (string-append "greeter: tick " name))
      (ok unit string (tuple)))))
