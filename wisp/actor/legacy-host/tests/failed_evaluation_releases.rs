//! An evaluation or handler call that fails releases every resource it opened and still
//! holds, whatever its kind (ticket t-79b90a; connections alone are tcp_abort_closes.rs).
//! What it held before stays, and so does what a successful one opened.
//! Driven through a real actor, so a release is the host's, not only (handles)'s.

use std::net::{TcpListener, TcpStream, UdpSocket};
use std::path::Path;
use std::time::{Duration, Instant};
use theater::pack_bridge::Value;
use wisp_interpreter_actor::{Runtime, Session, source::SourceBundle};

async fn runtime() -> anyhow::Result<(Runtime, Vec<u8>)> {
    let wasm = std::fs::read(Path::new(env!("CARGO_MANIFEST_DIR")).join("../actor.wasm"))?;
    let runtime = Runtime::new(SourceBundle::default(), Default::default()).await?;
    Ok((runtime, wasm))
}

async fn fails(session: &Session, source: &str) -> anyhow::Result<String> {
    let answer = session.evaluate(source).await?;
    assert!(answer.starts_with("error:"), "{source}: {answer}");
    Ok(answer)
}

async fn held(session: &Session) -> anyhow::Result<String> {
    session.evaluate("(handles)").await
}

/// The id in a verb's ok answer, as Wisp source.
fn ok(call: &str) -> String {
    format!("(match {call} ((ok v) v) ((err e) (error (error-text e))))")
}

fn free_port() -> u16 {
    TcpListener::bind("127.0.0.1:0")
        .unwrap()
        .local_addr()
        .unwrap()
        .port()
}

/// `check` holds within a few seconds (a release the host finishes on its own time).
async fn soon(what: &str, check: impl Fn() -> bool) {
    let start = Instant::now();
    while !check() {
        assert!(start.elapsed() < Duration::from_secs(10), "{what}");
        tokio::time::sleep(Duration::from_millis(20)).await;
    }
}

#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn a_failed_evaluation_clears_its_timer() -> anyhow::Result<()> {
    let (runtime, wasm) = runtime().await?;
    let session = runtime.spawn(wasm).await?;
    session.evaluate("(set-interval \"kept\" 600000)").await?;
    fails(&session, "(set-interval \"lost\" 600000) (car 1)").await?;
    assert_eq!(held(&session).await?, r#"(("timer" "kept"))"#);
    // The host let go of it too: the name can be used again.
    let again = session.evaluate("(set-interval \"lost\" 600000)").await?;
    assert!(again.starts_with("(ok"), "{again}");
    // One it had before, and tried to open again, isn't its own to clear.
    fails(&session, "(set-interval \"kept\" 5) (car 1)").await?;
    assert_eq!(
        held(&session).await?,
        r#"(("timer" "kept") ("timer" "lost"))"#
    );
    runtime.shutdown().await
}

#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn a_failed_evaluation_closes_its_sockets() -> anyhow::Result<()> {
    let (runtime, wasm) = runtime().await?;
    let session = runtime.spawn(wasm).await?;
    let (tcp, udp) = (free_port(), free_port());
    fails(
        &session,
        &format!(
            "(begin {} {} (car 1))",
            ok(&format!("(tcp-listen \"127.0.0.1:{tcp}\")")),
            ok(&format!("(udp-bind \"127.0.0.1:{udp}\")"))
        ),
    )
    .await?;
    assert_eq!(held(&session).await?, "()");
    assert!(TcpStream::connect(("127.0.0.1", tcp)).is_err(), "listening");
    soon("the udp port is free", || {
        UdpSocket::bind(("127.0.0.1", udp)).is_ok()
    })
    .await;
    // The verb by itself: a session can close its listener, and listen there again.
    let listen = ok(&format!("(tcp-listen \"127.0.0.1:{tcp}\")"));
    let closed = session
        .evaluate(&format!("(tcp-close-listener {listen})"))
        .await?;
    assert!(closed.starts_with("(ok"), "{closed}");
    session.evaluate(&listen).await?;
    assert!(TcpStream::connect(("127.0.0.1", tcp)).is_ok());
    runtime.shutdown().await
}

#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn a_failed_evaluation_ends_its_processes() -> anyhow::Result<()> {
    let (runtime, wasm) = runtime().await?;
    let session = runtime.spawn(wasm).await?;
    let kept = session
        .evaluate(&format!(
            "(define kept {})",
            ok("(process-spawn \"sleep\" (list \"600\"))")
        ))
        .await?;
    let sleep = ok("(process-spawn \"sleep\" (list \"601\"))");
    let pty = ok("(process-spawn-pty \"sleep\" 80 24 (list \"602\"))");
    // A transfer that fails leaves the process here, still to be ended.
    fails(
        &session,
        &format!("(begin {pty} (process-transfer {sleep} \"no-such-actor\") (car 1))"),
    )
    .await?;
    assert_eq!(held(&session).await?, format!(r#"(("process" {kept}))"#));
    let listed = session.evaluate("(process-list)").await?;
    assert!(
        listed.contains(&kept) && listed.matches('"').count() == 2,
        "only {kept}: {listed}"
    );
    runtime.shutdown().await
}

#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn a_failed_evaluation_ends_its_watches_and_channels() -> anyhow::Result<()> {
    let (runtime, wasm) = runtime().await?;
    let session = runtime.spawn(wasm.clone()).await?;
    let peer = runtime.spawn(wasm.clone()).await?;
    let other = runtime.spawn(wasm.clone()).await?;
    let (peer_id, other_id) = (
        peer.evaluate("(self)").await?,
        other.evaluate("(self)").await?,
    );
    peer.evaluate("(msg-register)").await?;
    session.evaluate("(msg-register)").await?;
    session.evaluate(&format!("(monitor {other_id})")).await?;
    let all = format!(
        "(begin (monitor {other_id}) (monitor {peer_id}) (link {peer_id}) (subscribe-spawns) {} (handles))",
        ok(&format!("(msg-open {peer_id} \"hi\")"))
    );
    // `other` was monitored before: that one is kept.
    fails(&session, &format!("{all} (car 1)")).await?;
    let kept = format!(r#"(("monitor" {other_id}))"#);
    assert_eq!(held(&session).await?, kept);
    // The peer saw the channel close.
    for _ in 0..100 {
        if held(&peer).await? == "()" {
            break;
        }
        tokio::time::sleep(Duration::from_millis(50)).await;
    }
    assert_eq!(held(&peer).await?, "()");
    // No spawn is reported, and the peer's end isn't this session's (link), nor told (monitor).
    let _third = runtime.spawn(wasm).await?;
    session.evaluate(&format!("(kill-actor {peer_id})")).await?;
    session
        .evaluate(&format!("(kill-actor {other_id})"))
        .await?;
    // The kept monitor tells of its actor's end, which is the monitor's too.
    let mut events = String::new();
    for _ in 0..100 {
        events = session.evaluate("(events-after 0)").await?;
        if events.contains("terminated") {
            break;
        }
        tokio::time::sleep(Duration::from_millis(50)).await;
    }
    assert!(events.contains("terminated"), "{events}");
    assert!(events.contains(other_id.trim_matches('"')), "{events}");
    assert!(!events.contains(peer_id.trim_matches('"')), "{events}");
    assert!(!events.contains("on-spawn"), "{events}");
    assert_eq!(held(&session).await?, "()");
    runtime.shutdown().await
}

/// Whatever ends it: a limit, also one that only printing the value meets.
#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn every_way_to_fail_releases() -> anyhow::Result<()> {
    let (runtime, wasm) = runtime().await?;
    let session = runtime.spawn(wasm).await?;
    session
        .evaluate(
            "(define spin (lambda (n) (spin (+ n 1))))
             (define grow (lambda (s) (grow (string-append s s))))
             (define twice (lambda (x n) (if (= n 0) x (twice (list x x) (- n 1)))))",
        )
        .await?;
    for (end, why) in [
        ("(error \"no\")", "no"),
        ("(grow \"xxxxxxxx\")", "memory limit"),
        ("(twice 1 60)", "limit"),
        ("(spin 0)", "step limit"),
    ] {
        let said = fails(&session, &format!("(set-interval \"t\" 600000) {end}")).await?;
        assert!(said.contains(why), "{end}: {said}");
        assert_eq!(held(&session).await?, "()", "{end}");
    }
    // The same in a handler.
    session
        .evaluate("(define on-tick (lambda (name) (begin (set-interval \"t\" 600000) (car name))))")
        .await?;
    let answer = session
        .handle
        .call_function(
            "theater:simple/timer.handle-tick".into(),
            Value::String("x".into()),
        )
        .await?;
    assert!(format!("{answer:?}").contains("error:"), "{answer:?}");
    assert_eq!(held(&session).await?, "()");
    runtime.shutdown().await
}

/// A trap, interpreted or compiled, ends the actor, and Theater releases what it held.
#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn a_trap_releases_everything() -> anyhow::Result<()> {
    let (runtime, wasm) = runtime().await?;
    let session = runtime.spawn(wasm).await?;
    let port = free_port();
    let listen = ok(&format!("(tcp-listen \"127.0.0.1:{port}\")"));
    let spawn = ok("(process-spawn \"sleep\" (list \"603\"))");
    session.evaluate(&format!("(begin {listen} 1)")).await?;
    let pid: u32 = session
        .evaluate(&ok(&format!("(process-os-pid {spawn})")))
        .await?
        .trim_end_matches("u32")
        .parse()?;
    assert!(Path::new(&format!("/proc/{pid}")).exists());
    // Lists nested too deep to free, as in trap.rs.
    let trapped = session
        .evaluate("(define wrap (lambda (x n) (if (= n 0) x (wrap (list x) (- n 1))))) (begin (wrap 1 1000000) 1)")
        .await;
    assert!(trapped.is_err(), "{trapped:?}");
    soon("the listener is closed", || {
        TcpStream::connect(("127.0.0.1", port)).is_err()
    })
    .await;
    soon("the process ended", || {
        !Path::new(&format!("/proc/{pid}")).exists()
    })
    .await;
    runtime.shutdown().await
}
