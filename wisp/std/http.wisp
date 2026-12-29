; std/http — an HTTP/1.1 server's requests and replies, over the tcp verbs.
; Load with (require http "std/http.wisp").
;
; A handler takes a request and returns a reply:
;
;   (define server (http-server (lambda (r) (http-text 200 (string-append "hi " (http-path r))))))
;   (define on-connection (lambda (cid) (http-connection server cid)))
;   (define on-data       (lambda (e) (http-data server e)))
;   (define on-close      (lambda (e) (http-closed server e)))
;   (define on-tick       (lambda (name) (http-tick server)))
;   (tcp-listen "127.0.0.1:8080")
;
; A request may arrive over any number of reads; the handler runs once all of it is in.
; One request per connection: every reply says Connection: close. Chunked request bodies
; are refused (411), so a proxy in front must send Content-Length.
;
; on-tick answers 500 for a handler that failed (see http-tick, below).
;
; Strings hold any bytes, so a binary body is a string too: (string->bytes (http-body r)),
; and (bytes->string b) for a reply's.
;
; This module requires no other: require finds a loaded module by name alone, so a
; session with its own module called str would hand that one to a (require str ...) here.
(module http
  (provide http-server http-server-with http-connection http-data http-closed http-tick
           http-request http-parse http-method http-path http-query http-headers http-header http-body
           http-reply http-text http-redirect http-with-header http-render)

  ; ── requests ──────────────────────────────────────────────────────────
  ; (method target headers body), headers a list of (name value) as they came.

  ; Builds one by hand, to try a handler without a connection.
  (define http-request (lambda (method target headers body) (list method target headers body)))
  (define http-method  (lambda (r) (list-get r 0)))
  (define http-headers (lambda (r) (list-get r 2)))
  (define http-body    (lambda (r) (list-get r 3)))
  ; "/a?x=1" is path "/a" and query "x=1", neither of them percent-decoded.
  (define http-path (lambda (r)
    (let (target (list-get r 1))
      (let (q (string-index target "?"))
        (if (= q -1) target (substring target 0 q))))))
  (define http-query (lambda (r)
    (let (target (list-get r 1))
      (let (q (string-index target "?"))
        (if (= q -1) "" (rest-of target (+ q 1)))))))

  (define rest-of (lambda (s i) (substring s i (string-len s))))
  (define lower (lambda (c) (if (< c 65) c (if (> c 90) c (+ c 32)))))
  (define same-from (lambda (a b i n)
    (if (= i n) 1
      (if (= (lower (string-ref a i)) (lower (string-ref b i))) (same-from a b (+ i 1) n) 0))))
  ; Equal but for the case of A-Z?
  (define same-name? (lambda (a b)
    (if (= (string-len a) (string-len b)) (same-from a b 0 (string-len a)) 0)))

  ; The values of every header called `name`, in order.
  (define values-from (lambda (headers name i out)
    (if (= i (length headers)) out
      (values-from headers name (+ i 1)
        (if (same-name? (car (list-get headers i)) name)
          (list-push out (list-get (list-get headers i) 1))
          out)))))
  ; (http-header r name): the first such header's value, in any case, or "" if there is none.
  (define http-header (lambda (r name)
    (let (vs (values-from (http-headers r) name 0 (list)))
      (if (= (length vs) 0) "" (car vs)))))

  ; ── parsing a head ────────────────────────────────────────────────────
  ; A parse gives (ok request) or (err reply), the reply saying what is wrong.
  (define refuse (lambda (status why) (err (http-text status (string-append why "\n")))))

  (define blank? (lambda (c) (or (= c 32) (= c 9))))
  (define trim (lambda (s a b)
    (if (>= a b) ""
      (if (blank? (string-ref s a)) (trim s (+ a 1) b)
        (if (blank? (string-ref s (- b 1))) (trim s a (- b 1))
          (substring s a b))))))
  (define has? (lambda (s part) (>= (string-index s part) 0)))

  ; One "Name: value" line -> (name value), or () if it isn't one. A space in or after the
  ; name, a folded line and a bare CR or LF are errors: a proxy may read them another way.
  (define header-line (lambda (line)
    (let (colon (string-index line ":"))
      (if (< colon 1) (list)
        (let (name (substring line 0 colon))
          (if (or (has? name " ") (has? name "\t") (has? line "\r") (has? line "\n")) (list)
            (list name (trim line (+ colon 1) (string-len line)))))))))

  ; The lines of `head` from `start` -> (ok headers) or (err reply).
  (define header-lines (lambda (head start out)
    (if (>= start (string-len head)) (ok out)
      (let (end (line-end head start))
        (let (h (header-line (substring head start end)))
          (if (= (length h) 0) (refuse 400 "malformed header")
            (header-lines head (+ end 2) (list-push out h))))))))
  (define line-end (lambda (head start)
    (let (end (string-index head "\r\n" start))
      (if (= end -1) (string-len head) end))))

  ; "GET /x HTTP/1.1" -> (method target version), or () if it isn't that.
  (define request-line (lambda (line)
    (let (a (string-index line " "))
      (if (< a 1) (list)
        (let (b (string-index line " " (+ a 1)))
          (if (<= b (+ a 1)) (list)
            (let (version (rest-of line (+ b 1)))
              (if (or (has? version " ") (has? line "\r") (has? line "\n")) (list)
                (list (substring line 0 a) (substring line (+ a 1) b) version)))))))))

  ; A head, without its blank line -> (ok request), its body still "", or (err reply).
  (define parse-head (lambda (head)
    (let (end (line-end head 0))
      (let (first (request-line (substring head 0 end)))
        (if (= (length first) 0) (refuse 400 "malformed request line")
          (if (= (string-index (list-get first 2) "HTTP/1.") 0)
            (match (header-lines head (+ end 2) (list))
              ((ok headers) (ok (http-request (car first) (list-get first 1) headers "")))
              ((err reply) (err reply)))
            (refuse 505 "only HTTP/1.x")))))))

  (define digits-from? (lambda (s i)
    (if (= i (string-len s)) 1
      (if (and (>= (string-ref s i) 48) (<= (string-ref s i) 57)) (digits-from? s (+ i 1)) 0))))
  (define all-same? (lambda (vs i)
    (if (= i (length vs)) 1
      (if (string=? (list-get vs i) (car vs)) (all-same? vs (+ i 1)) 0))))
  ; The body's length by the headers -> (ok n) or (err reply).
  (define body-length (lambda (r max-body)
    (if (> (length (values-from (http-headers r) "Transfer-Encoding" 0 (list))) 0)
      (refuse 411 "send Content-Length, not Transfer-Encoding")
      (let (vs (values-from (http-headers r) "Content-Length" 0 (list)))
        (if (= (length vs) 0) (ok 0)
          (if (or (= (string-len (car vs)) 0) (not? (digits-from? (car vs) 0)) (not? (all-same? vs 0)))
            (refuse 400 "bad Content-Length")
            (match (string->s32 (car vs))
              ((some n) (if (> n max-body) (too-large) (ok n)))
              ((none) (too-large)))))))))   ; more digits than an s32 holds
  (define not? (lambda (x) (if x 0 1)))
  (define too-large (lambda () (refuse 413 "body too large")))

  (define with-body (lambda (r body)
    (http-request (http-method r) (list-get r 1) (http-headers r) body)))

  ; (http-parse raw): one whole request, given as a string -> (ok request) or (err reply).
  (define http-parse (lambda (raw)
    (let (end (string-index raw "\r\n\r\n"))
      (if (= end -1) (refuse 400 "incomplete head")
        (match (parse-head (substring raw 0 end))
          ((err reply) (err reply))
          ((ok r)
            (match (body-length r 2147483647)
              ((err reply) (err reply))
              ((ok n)
                (if (> n (- (string-len raw) (+ end 4))) (refuse 400 "incomplete body")
                  (ok (with-body r (substring raw (+ end 4) (+ (+ end 4) n)))))))))))))

  ; ── replies ───────────────────────────────────────────────────────────
  ; (status headers body). Content-Length and Connection are added as it is sent.

  (define http-reply (lambda (status type body)
    (list status (list (list "Content-Type" type)) body)))
  (define http-text (lambda (status body) (http-reply status "text/plain; charset=utf-8" body)))
  (define http-redirect (lambda (status location)
    (http-with-header (http-text status "") "Location" location)))
  ; The reply with one more header; a second of the same name is sent too (Set-Cookie).
  (define http-with-header (lambda (reply name value)
    (list (car reply) (list-push (list-get reply 1) (list name value)) (list-get reply 2))))

  (define reasons (hash-map
    200 "OK" 201 "Created" 202 "Accepted" 204 "No Content"
    301 "Moved Permanently" 302 "Found" 303 "See Other" 304 "Not Modified"
    307 "Temporary Redirect" 308 "Permanent Redirect"
    400 "Bad Request" 401 "Unauthorized" 403 "Forbidden" 404 "Not Found"
    405 "Method Not Allowed" 409 "Conflict" 411 "Length Required" 413 "Content Too Large"
    415 "Unsupported Media Type" 422 "Unprocessable Content" 429 "Too Many Requests"
    431 "Request Header Fields Too Large"
    500 "Internal Server Error" 502 "Bad Gateway" 503 "Service Unavailable" 504 "Gateway Timeout"
    505 "HTTP Version Not Supported"))
  (define reason (lambda (status) (match (map-get reasons status) ((some text) text) ((none) ""))))

  (define decimal (lambda (n)
    (let (digit (substring "0123456789" (i32.rem_s n 10) (+ (i32.rem_s n 10) 1)))
      (if (< n 10) digit (string-append (decimal (/ n 10)) digit)))))

  ; A CR or LF in a header would start another header, or the body: each becomes a space.
  (define one-line (lambda (s) (swap (swap s "\r" 0) "\n" 0)))
  (define swap (lambda (s old from)
    (let (i (string-index s old from))
      (if (= i -1) s
        (swap (string-append (substring s 0 i) " " (rest-of s (+ i 1))) old (+ i 1))))))
  (define render-headers (lambda (headers i out)
    (if (= i (length headers)) out
      (render-headers headers (+ i 1)
        (string-append out (one-line (car (list-get headers i))) ": "
          (one-line (list-get (list-get headers i) 1)) "\r\n")))))

  ; (http-render reply method): the bytes that answer a `method` request. HEAD, 204 and 304
  ; get no body, and HEAD still says how long it would be.
  (define http-render (lambda (reply method)
    (let ((status (car reply)) (body (list-get reply 2)))
      (string-append "HTTP/1.1 " (decimal status) " " (reason status) "\r\n"
        (render-headers (list-get reply 1) 0 "")
        (if (or (= status 204) (= status 304)) "" (string-append "Content-Length: " (decimal (string-len body)) "\r\n"))
        "Connection: close\r\n\r\n"
        (if (or (string=? method "HEAD") (= status 204) (= status 304)) "" body)))))

  ; ── connections ───────────────────────────────────────────────────────
  ; A server is a vector: HANDLER, the two limits, CONNS (a map from connection id to
  ; its state, until it is answered) and BUSY, the connection an event is being handled
  ; for, or "".
  (define HANDLER 0) (define MAX-HEAD 1) (define MAX-BODY 2) (define CONNS 3) (define BUSY 4)

  ; (http-server handler): at most 8 KiB of head and 1 MiB of body.
  (define http-server (lambda (handler) (http-server-with handler 8192 1048576)))
  ; Limits in bytes. A longer head is answered 431, and a longer body 413 as soon as the
  ; head says so, so no connection holds more than the two and one read (8 KiB).
  (define http-server-with (lambda (handler max-head max-body)
    (vector handler max-head max-body (hash-map) "")))

  ; A connection's state: HEAD, the text so far; then REQUEST (a list of one, once the head
  ; is in), NEED, its body's length, HAVE, the bytes of it here, and CHUNKS, those bytes.
  (define HEAD 0) (define REQUEST 1) (define NEED 2) (define HAVE 3) (define CHUNKS 4)

  ; on-connection
  (define http-connection (lambda (server cid)
    (begin
      (settle server)
      (map-set! (vector-ref server CONNS) cid (vector "" (list) 0 0 (vector)))
      (watch)
      (tcp-activate cid)
      (tcp-set-active cid "active")
      "connected")))
  ; on-close
  (define http-closed (lambda (server e)
    (begin
      (settle server)
      (map-delete! (vector-ref server CONNS) (car e))
      (unwatch server)
      "closed")))

  ; on-data. Returns what the event log should say: "partial", or "GET /path 200"
  ; ("- ? 400" with no request to name).
  ; Data for a connection already answered (the rest of a refused body) is dropped.
  (define http-data (lambda (server e)
    (begin
      (settle server)
      (match (map-get (vector-ref server CONNS) (car e))
        ((none) "ignored")
        ((some conn)
          (begin
            (vector-set! server BUSY (car e))
            (let (label (take server (car e) conn (bytes->string (list-get e 1))))
              (begin (vector-set! server BUSY "") label))))))))

  ; on-tick. Wisp can't catch an error, so a handler that fails (or runs out of steps) ends
  ; the event with its connection still BUSY and nobody answered. Events run one at a time,
  ; so one found BUSY when the next event starts is such a one: it gets a 500. Every
  ; function here looks (settle). So that there is a next event, the timer "http" runs while
  ; there is a connection to answer. on-connection starts it, not on-data: what a failed
  ; event opened is released, its timers too. A tick that finds nothing isn't recorded.
  (define http-tick (lambda (server)
    (if (string=? (vector-ref server BUSY) "") (event-skip) (settle server))))
  (define settle (lambda (server)
    (let (cid (vector-ref server BUSY))
      (if (string=? cid "") "idle"
        (begin
          (vector-set! server BUSY "")
          (answer server cid "-" "?" (http-text 500 "internal server error\n")))))))
  (define watch (lambda () (set-interval "http" 1000)))
  (define unwatch (lambda (server)
    (if (= (map-count (vector-ref server CONNS)) 0) (clear-interval "http") 0)))

  ; Send and close. Theater then reads and drops what the client is still sending, so a body
  ; refused early doesn't cost the client its answer.
  (define answer (lambda (server cid method path reply)
    (let (out (http-render reply method))   ; first: a handler's value may be no reply, and fail here
      (begin
        (map-delete! (vector-ref server CONNS) cid)
        (unwatch server)
        (tcp-send cid out)
        (tcp-close cid)
        (string-append method " " (if (> (string-len path) 80) (substring path 0 80) path)
          " " (decimal (car reply)))))))

  (define take (lambda (server cid conn data)
    (if (= (length (vector-ref conn REQUEST)) 0)
      (take-head server cid conn data)
      (take-body server cid conn data))))

  (define take-head (lambda (server cid conn data)
    (let (old (string-len (vector-ref conn HEAD)))
      (let (text (string-append (vector-ref conn HEAD) data))
        ; the blank line may have begun in the last 3 bytes of what came before
        (let (end (string-index text "\r\n\r\n" (if (< old 3) 0 (- old 3))))
          (if (> (if (= end -1) (string-len text) (+ end 4)) (vector-ref server MAX-HEAD))
            (answer server cid "-" "?" (http-text 431 "head too large\n"))
            (if (= end -1) (begin (vector-set! conn HEAD text) "partial")
              (match (parse-head (substring text 0 end))
                ((err reply) (answer server cid "-" "?" reply))
                ((ok r)
                  (match (body-length r (vector-ref server MAX-BODY))
                    ((err reply) (answer server cid (http-method r) (http-path r) reply))
                    ((ok n)
                      (begin
                        (vector-set! conn HEAD "")
                        (vector-set! conn REQUEST (list r))
                        (vector-set! conn NEED n)
                        ; curl holds back a long body until it is told to go on
                        (if (and (> n (- (string-len text) (+ end 4))) (same-name? (http-header r "Expect") "100-continue"))
                          (tcp-send cid "HTTP/1.1 100 Continue\r\n\r\n") 0)
                        (take-body server cid conn (rest-of text (+ end 4)))))))))))))))

  (define take-body (lambda (server cid conn data)
    (let (have (+ (vector-ref conn HAVE) (string-len data)))
      (begin
        (vector-set! conn HAVE have)
        (push-chunk (vector-ref conn CHUNKS) data)
        (if (< have (vector-ref conn NEED)) "partial"
          (let (r (with-body (car (vector-ref conn REQUEST))
                    (substring (join-chunks (vector-ref conn CHUNKS)) 0 (vector-ref conn NEED))))
            (answer server cid (http-method r) (http-path r) ((vector-ref server HANDLER) r))))))))

  ; Appending each read to one string would copy the whole body every time. Instead a chunk
  ; joins the one before it once it is as long, so a byte is copied about log2(n) times and
  ; there are never more than about log2(n) chunks, however small the reads.
  (define push-chunk (lambda (chunks s)
    (if (= (vector-length chunks) 0) (vector-push! chunks s)
      (if (> (string-len (vector-ref chunks (- (vector-length chunks) 1))) (string-len s)) (vector-push! chunks s)
        (push-chunk chunks (string-append (vector-pop! chunks) s))))))
  (define join-chunks (lambda (chunks)
    (let (last (vector-pop! chunks))
      (if (= (vector-length chunks) 0) last
        (begin
          (vector-push! chunks (string-append (vector-pop! chunks) last))
          (join-chunks chunks)))))))
