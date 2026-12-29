//! `std/http` (`wisp/std/http.wisp`) through the real `theater-repl` binary: its
//! functions evaluated in a session, and its server driven over TCP, by itself and as
//! the example service (`wisp/examples/notes.wisp`).

use std::io::{Read, Write};
use std::net::{TcpListener, TcpStream};
use std::path::Path;
use std::process::{Child, Command, Stdio};
use std::time::{Duration, Instant};

const BIN: &str = env!("CARGO_BIN_EXE_theater-repl");

/// A daemon on a free port with a session `t`, brought down when dropped. Its
/// filesystem root holds the example service and nothing of `std/`.
struct Daemon {
    child: Child,
    port: u16,
}

/// A free port no other test in this process was given.
fn free_port() -> u16 {
    static TAKEN: std::sync::Mutex<Vec<u16>> = std::sync::Mutex::new(Vec::new());
    let mut taken = TAKEN.lock().unwrap();
    loop {
        let listener = TcpListener::bind("127.0.0.1:0").unwrap();
        let port = listener.local_addr().unwrap().port();
        if !taken.contains(&port) {
            taken.push(port);
            return port;
        }
    }
}

impl Daemon {
    fn start(test: &str) -> Self {
        let here = Path::new(env!("CARGO_MANIFEST_DIR"));
        let root = here
            .join("target/std-http-test")
            .join(format!("{}-{test}", std::process::id()));
        let _ = std::fs::remove_dir_all(&root);
        let fs = root.join("fs");
        std::fs::create_dir_all(&fs).unwrap();
        std::fs::copy(
            here.join("../../examples/notes.wisp"),
            fs.join("notes.wisp"),
        )
        .unwrap();
        let config = root.join("config.toml");
        std::fs::write(
            &config,
            format!("[filesystem]\nroot = {:?}\n", fs.display().to_string()),
        )
        .unwrap();
        let port = free_port();
        let child = Command::new(BIN)
            .args(["-p", &port.to_string(), "--config"])
            .arg(&config)
            .arg("serve")
            .current_dir(&root)
            .stdout(Stdio::null())
            .stderr(std::fs::File::create(root.join("daemon.log")).unwrap())
            .spawn()
            .unwrap();
        let daemon = Self { child, port };
        let deadline = Instant::now() + Duration::from_secs(60);
        while !daemon.cli(&["status"]).0 {
            assert!(Instant::now() < deadline, "daemon did not come up");
            std::thread::sleep(Duration::from_millis(200));
        }
        assert!(daemon.cli(&["new", "t"]).0);
        daemon
    }

    fn cli(&self, args: &[&str]) -> (bool, String) {
        let out = Command::new(BIN)
            .args(["-p", &self.port.to_string()])
            .args(args)
            .output()
            .unwrap();
        let mut text = String::from_utf8_lossy(&out.stdout).into_owned();
        text.push_str(&String::from_utf8_lossy(&out.stderr));
        (out.status.success(), text.trim().to_string())
    }

    /// Evaluate each `(form, expected)`, results as Wisp literals.
    fn check(&self, cases: &[(&str, &str)]) {
        for (form, expected) in cases {
            assert_eq!(self.cli(&["eval", "-l", "t", form]).1, *expected, "{form}");
        }
    }

    fn run(&self, form: &str) {
        let (ok, out) = self.cli(&["eval", "t", form]);
        assert!(ok, "{form}: {out}");
    }

    /// Serve `handler`, a Wisp expression, with these limits; the port it listens on.
    fn serve(&self, handler: &str, max_head: u32, max_body: u32) -> u16 {
        let port = free_port();
        self.run(r#"(require http "std/http.wisp")"#);
        self.run(&format!(
            "(define server (http-server-with {handler} {max_head} {max_body}))"
        ));
        self.run("(define on-connection (lambda (cid) (http-connection server cid)))");
        self.run("(define on-data (lambda (e) (http-data server e)))");
        self.run("(define on-close (lambda (e) (http-closed server e)))");
        self.run("(define on-tick (lambda (name) (http-tick server)))");
        self.run(&format!(r#"(tcp-listen "127.0.0.1:{port}")"#));
        port
    }
}

impl Drop for Daemon {
    fn drop(&mut self) {
        let _ = self.cli(&["down"]);
        let _ = self.child.kill();
        let _ = self.child.wait();
    }
}

fn connect(port: u16) -> TcpStream {
    let stream = TcpStream::connect(("127.0.0.1", port)).unwrap();
    stream.set_nodelay(true).unwrap();
    stream
        .set_read_timeout(Some(Duration::from_secs(20)))
        .unwrap();
    stream
}

/// Everything the server sends until it closes, as (head, body).
fn reply(mut stream: TcpStream) -> (String, Vec<u8>) {
    let mut bytes = Vec::new();
    stream.read_to_end(&mut bytes).unwrap();
    let end = bytes.windows(4).position(|w| w == b"\r\n\r\n");
    let end = end.unwrap_or_else(|| panic!("no head: {}", String::from_utf8_lossy(&bytes)));
    let head = String::from_utf8(bytes[..end].to_vec()).unwrap();
    (head, bytes[end + 4..].to_vec())
}

fn send(port: u16, request: &[u8]) -> (String, String) {
    let mut stream = connect(port);
    stream.write_all(request).unwrap();
    let (head, body) = reply(stream);
    (head, String::from_utf8(body).unwrap())
}

/// Send `request` and check the status line.
fn status(port: u16, request: &str, expected: &str) {
    let (head, _) = send(port, request.as_bytes());
    assert_eq!(
        head.lines().next().unwrap(),
        format!("HTTP/1.1 {expected}"),
        "{request:?}"
    );
}

#[test]
fn requests_parse_and_replies_render() {
    let daemon = Daemon::start("functions");
    daemon.check(&[
        (r#"(require http "std/http.wisp")"#, "()"),
        // The first line of what a refused request gets, or how a good one looks.
        (
            r#"(define parsed (lambda (raw) (match (http-parse raw)
                 ((ok r) (list (http-method r) (http-path r) (http-query r) (http-headers r) (http-body r)))
                 ((err reply) (list (car reply) (list-get reply 2))))))"#,
            "#<closure>",
        ),
        (
            r#"(parsed "GET /a/b?x=1&y=? HTTP/1.1\r\nHost: h:80\r\nX:\t two words \r\nEmpty:\r\n\r\n")"#,
            r#"("GET" "/a/b" "x=1&y=?" (("Host" "h:80") ("X" "two words") ("Empty" "")) "")"#,
        ),
        (
            r#"(parsed "POST / HTTP/1.0\r\ncontent-length: 3\r\n\r\nabcd")"#,
            r#"("POST" "/" "" (("content-length" "3")) "abc")"#,
        ),
        // Header names match in any case; the first of several is given.
        (
            r#"(define r (http-request "GET" "/" (list (list "COOKIE" "a=1") (list "cookie" "b=2") (list "Cookies" "no")) ""))"#,
            r#"("GET" "/" (("COOKIE" "a=1") ("cookie" "b=2") ("Cookies" "no")) "")"#,
        ),
        (r#"(http-header r "Cookie")"#, r#""a=1""#),
        (r#"(http-header r "Cooki")"#, r#""""#),
        (r#"(parsed "GET /\r\n\r\n")"#, r#"(400 "malformed request line\n")"#),
        (r#"(parsed "GET / x HTTP/1.1\r\n\r\n")"#, r#"(400 "malformed request line\n")"#),
        (r#"(parsed "GET / HTTP/2\r\n\r\n")"#, r#"(505 "only HTTP/1.x\n")"#),
        (r#"(parsed "GET / HTTP/1.1\r\nA: b\r\n")"#, r#"(400 "incomplete head\n")"#),
        // What another server could read differently is refused.
        (r#"(parsed "GET / HTTP/1.1\r\nA : b\r\n\r\n")"#, r#"(400 "malformed header\n")"#),
        (r#"(parsed "GET / HTTP/1.1\r\nA: b\r\n c: d\r\n\r\n")"#, r#"(400 "malformed header\n")"#),
        (r#"(parsed "GET / HTTP/1.1\r\nA: b\nC: d\r\n\r\n")"#, r#"(400 "malformed header\n")"#),
        (r#"(parsed "GET / HTTP/1.1\r\n: b\r\n\r\n")"#, r#"(400 "malformed header\n")"#),
        (r#"(parsed "GET / HTTP/1.1\r\nContent-Length: -1\r\n\r\n")"#, r#"(400 "bad Content-Length\n")"#),
        (r#"(parsed "GET / HTTP/1.1\r\nContent-Length:\r\n\r\n")"#, r#"(400 "bad Content-Length\n")"#),
        (
            r#"(parsed "GET / HTTP/1.1\r\nContent-Length: 1\r\ncontent-length: 2\r\n\r\nab")"#,
            r#"(400 "bad Content-Length\n")"#,
        ),
        (r#"(parsed "GET / HTTP/1.1\r\nContent-Length: 99999999999\r\n\r\n")"#, r#"(413 "body too large\n")"#),
        (r#"(parsed "GET / HTTP/1.1\r\nContent-Length: 3\r\n\r\nab")"#, r#"(400 "incomplete body\n")"#),
        (
            r#"(parsed "POST / HTTP/1.1\r\nTransfer-Encoding: chunked\r\nContent-Length: 1\r\n\r\na")"#,
            r#"(411 "send Content-Length, not Transfer-Encoding\n")"#,
        ),
        // Replies.
        (
            r#"(http-render (http-with-header (http-reply 200 "text/html" "<p>") "X-A" "b") "GET")"#,
            r#""HTTP/1.1 200 OK\r\nContent-Type: text/html\r\nX-A: b\r\nContent-Length: 3\r\nConnection: close\r\n\r\n<p>""#,
        ),
        // A visitor's text in a header can't add another, or a body.
        (
            r#"(http-render (http-redirect 303 "/a\r\nSet-Cookie: x\n\n") "GET")"#,
            r#""HTTP/1.1 303 See Other\r\nContent-Type: text/plain; charset=utf-8\r\nLocation: /a  Set-Cookie: x  \r\nContent-Length: 0\r\nConnection: close\r\n\r\n""#,
        ),
        (
            r#"(http-render (list 200 (list) "hello") "HEAD")"#,
            r#""HTTP/1.1 200 OK\r\nContent-Length: 5\r\nConnection: close\r\n\r\n""#,
        ),
        (
            r#"(http-render (list 204 (list) "hello") "GET")"#,
            r#""HTTP/1.1 204 No Content\r\nConnection: close\r\n\r\n""#,
        ),
        (
            r#"(http-render (list 299 (list) "") "GET")"#,
            r#""HTTP/1.1 299 \r\nContent-Length: 0\r\nConnection: close\r\n\r\n""#,
        ),
    ]);
}

/// The module works beside a session's own module named `str`.
#[test]
fn another_module_called_str_does_not_break_it() {
    let daemon = Daemon::start("str");
    daemon.run("(module str (provide split) (define split 1))");
    daemon.check(&[
        (r#"(require http "std/http.wisp")"#, "()"),
        (r#"(car (http-text 200 "x"))"#, "200"),
    ]);
}

/// Answers with the body.
const ECHO: &str = r#"(lambda (r) (http-reply 200 "text/plain" (http-body r)))"#;

#[test]
fn a_request_arrives_over_any_reads() {
    let daemon = Daemon::start("reads");
    let port = daemon.serve(ECHO, 4096, 1_000_000);

    // A byte at a time, so the blank line is split every way.
    let mut slow = connect(port);
    // Another connection's request, half sent, keeps its own state.
    let mut other = connect(port);
    other
        .write_all(b"POST /o HTTP/1.1\r\nContent-Length: 6\r\n\r\nabc")
        .unwrap();
    for byte in b"POST /s HTTP/1.1\r\nContent-Length: 5\r\n\r\nhello" {
        slow.write_all(&[*byte]).unwrap();
        std::thread::sleep(Duration::from_millis(3));
    }
    let (head, body) = reply(slow);
    assert!(head.starts_with("HTTP/1.1 200 OK\r\n"), "{head}");
    assert!(head.contains("\r\nContent-Length: 5\r\n"), "{head}");
    assert_eq!(body, b"hello");
    other.write_all(b"def").unwrap();
    assert_eq!(reply(other).1, b"abcdef");

    // Many reads of every byte value, back unchanged. Theater reads 8 KiB at most.
    let big: Vec<u8> = (0..300_000u32).map(|i| (i * 7 % 256) as u8).collect();
    let mut stream = connect(port);
    write!(
        stream,
        "POST / HTTP/1.1\r\nContent-Length: {}\r\n\r\n",
        big.len()
    )
    .unwrap();
    stream.write_all(&big).unwrap();
    let (_, body) = reply(stream);
    assert!(
        body == big,
        "{} bytes came back of {}",
        body.len(),
        big.len()
    );

    // A client that waits to be told to send its body is told.
    let mut waiting = connect(port);
    waiting
        .write_all(b"POST / HTTP/1.1\r\nContent-Length: 2\r\nExpect: 100-continue\r\n\r\n")
        .unwrap();
    let mut told = [0; 25];
    waiting.read_exact(&mut told).unwrap();
    assert_eq!(&told, b"HTTP/1.1 100 Continue\r\n\r\n");
    waiting.write_all(b"ok").unwrap();
    assert_eq!(reply(waiting).1, b"ok");
}

#[test]
fn limits_are_enforced_at_the_byte() {
    let daemon = Daemon::start("limits");
    let port = daemon.serve(ECHO, 100, 10);
    let head = |len: usize| {
        let start = "GET / HTTP/1.1\r\nX: ";
        format!("{start}{}\r\n\r\n", "a".repeat(len - start.len() - 4))
    };
    status(port, &head(100), "200 OK");
    status(port, &head(101), "431 Request Header Fields Too Large");
    // A head that never ends is refused too.
    status(
        port,
        &"a".repeat(101),
        "431 Request Header Fields Too Large",
    );
    let post = |n: usize| format!("POST / HTTP/1.1\r\nContent-Length: {n}\r\n\r\n");
    status(port, &(post(10) + "0123456789"), "200 OK");
    // From the head alone, with none of the body sent.
    status(port, &post(11), "413 Content Too Large");
    // And a client that sends it all first still gets the answer, not a reset.
    let mut stream = connect(port);
    stream.write_all(post(2_000_000).as_bytes()).unwrap();
    stream.write_all(&vec![b'x'; 2_000_000]).unwrap();
    let (head, _) = reply(stream);
    assert!(
        head.starts_with("HTTP/1.1 413 Content Too Large\r\n"),
        "{head}"
    );
    // None of these connections is still held.
    daemon.check(&[("(map-count (vector-ref server 3))", "0")]);
}

#[test]
fn a_failed_handler_is_answered_500() {
    let daemon = Daemon::start("fails");
    daemon.run("(define spin (lambda (x) (spin x)))");
    daemon.run("(step-limit 1000000)");
    let port = daemon.serve(
        r#"(lambda (r)
             (if (string=? (http-path r) "/error") (car 1)
               (if (string=? (http-path r) "/spin") (spin 1)
                 (if (string=? (http-path r) "/no-reply") 7 (http-text 200 "fine")))))"#,
        8192,
        10,
    );
    for path in ["/error", "/spin", "/no-reply"] {
        status(
            port,
            &format!("GET {path} HTTP/1.1\r\n\r\n"),
            "500 Internal Server Error",
        );
        status(port, "GET / HTTP/1.1\r\n\r\n", "200 OK");
    }
    // Too few steps to read a head of many headers: also a 500.
    daemon.run("(step-limit 100000)");
    let many = format!("GET / HTTP/1.1\r\n{}\r\n", "a:\r\n".repeat(2000));
    status(port, &many, "500 Internal Server Error");
    daemon.run("(step-limit 1000000)");
    // The most that the default head limit lets in fits in a twentieth of the default steps.
    status(port, &many, "200 OK");
    // Its timer runs only while there is a connection, and its idle ticks aren't recorded.
    let idle = connect(port);
    std::thread::sleep(Duration::from_millis(1500));
    let (_, held) = daemon.cli(&["eval", "t", "(handles)"]);
    assert!(held.contains(r#"("timer" "http")"#), "{held}");
    drop(idle);
    std::thread::sleep(Duration::from_millis(500));
    let (_, held) = daemon.cli(&["eval", "t", "(handles)"]);
    assert!(!held.contains("timer"), "{held}");
    let (_, fired) = daemon.cli(&["eval", "t", "(events-after 0)"]);
    assert!(!fired.contains("idle"), "{fired}");
    assert!(fired.contains("- ? 500"), "{fired}");
}

#[test]
fn the_example_service_keeps_notes() {
    let daemon = Daemon::start("notes");
    let port = free_port();
    daemon.run(r#"(require notes "notes.wisp")"#);
    daemon.run(&format!(r#"(notes-start "127.0.0.1:{port}")"#));

    let post = "POST /notes HTTP/1.1\r\nHost: x\r\nContent-Length: 10\r\n\r\nhello wisp";
    let (head, note) = send(port, post.as_bytes());
    assert!(head.starts_with("HTTP/1.1 201 Created\r\n"), "{head}");
    let get = format!("GET /notes/{} HTTP/1.1\r\n\r\n", note.trim());
    let (head, body) = send(port, get.as_bytes());
    assert!(head.starts_with("HTTP/1.1 200 OK\r\n"), "{head}");
    assert_eq!(body, "hello wisp");

    status(port, "GET /notes/none HTTP/1.1\r\n\r\n", "404 Not Found");
    status(port, "GET / HTTP/1.1\r\n\r\n", "404 Not Found");
    let (head, _) = send(port, b"PUT /notes HTTP/1.1\r\n\r\n");
    assert!(
        head.starts_with("HTTP/1.1 405 Method Not Allowed\r\n") && head.contains("\r\nAllow: POST"),
        "{head}"
    );
}
