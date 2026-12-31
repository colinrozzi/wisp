; theater:simple/message-server-host: its imports with their typed signatures (so the
; interface hash is Theater's) and the msg-send and msg-request verbs. Who a message may reach
; is the handler's; these check only their arguments. The channel verbs stay in rpc.wisp: they
; open handles the interpreter tracks (track-verb).
; Included by rpc.wisp, and by a compiled package that calls these (wisp-compiler).

(import theater:simple/message-server-host register () (result unit string))
(import theater:simple/message-server-host send ((actor-id string) (msg (list u8))) (result unit string))
(import theater:simple/message-server-host request ((actor-id string) (msg (list u8))) (result (list u8) string))
(import theater:simple/message-server-host list-outstanding-requests () (list string))
(import theater:simple/message-server-host respond-to-request ((request-id string) (response (list u8))) (result unit string))
(import theater:simple/message-server-host cancel-request ((request-id string)) (result unit string))
(import theater:simple/message-server-host open-channel ((actor-id string) (initial-msg (list u8))) (result string string))
(import theater:simple/message-server-host send-on-channel ((channel-id string) (msg (list u8))) (result unit string))
(import theater:simple/message-server-host close-channel ((channel-id string)) (result unit string))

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
