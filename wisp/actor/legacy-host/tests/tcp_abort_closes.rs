// An evaluation or handler call that fails closes the connections it opened
// and left open (0341). On 2026-12-09 the desktop's node-peer failed every
// minute tick with `evaluation step limit`, and each aborted tick left its
// connection to server2's gate open, until server2 ran out of fds.
// Driven through a real actor, like tcp_read_timeout.rs.

use std::io::Read;
use std::net::TcpListener;
use std::path::Path;
use std::sync::mpsc;
use std::time::Duration;
use theater::pack_bridge::Value;
use wisp_interpreter_actor::{Grants, Runtime, Session, source::SourceBundle};

async fn session() -> anyhow::Result<Session> {
    let wasm = std::fs::read(Path::new(env!("CARGO_MANIFEST_DIR")).join("../actor.wasm"))?;
    let runtime = Runtime::new(SourceBundle::default(), Grants::default()).await?;
    runtime.spawn(wasm).await
}

/// A peer that accepts every connection and reports, per connection, whether the
/// actor closed it (EOF) within a few seconds.
fn peer() -> anyhow::Result<(u16, mpsc::Receiver<bool>)> {
    let listener = TcpListener::bind("127.0.0.1:0")?;
    let port = listener.local_addr()?.port();
    let (tx, rx) = mpsc::channel();
    std::thread::spawn(move || {
        for conn in listener.incoming() {
            let Ok(mut conn) = conn else { return };
            let tx = tx.clone();
            std::thread::spawn(move || {
                conn.set_read_timeout(Some(Duration::from_secs(3))).ok();
                let mut buf = [0u8; 64];
                let closed = matches!(conn.read(&mut buf), Ok(0));
                tx.send(closed).ok();
            });
        }
    });
    Ok((port, rx))
}

fn closed_count(rx: &mpsc::Receiver<bool>, n: usize) -> usize {
    (0..n)
        .filter(|_| rx.recv_timeout(Duration::from_secs(10)).unwrap_or(false))
        .count()
}

#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn a_tick_aborted_by_the_step_limit_closes_its_connection() -> anyhow::Result<()> {
    let (port, rx) = peer()?;
    let session = session().await?;
    session.evaluate("(step-limit 1000)").await?;
    session
        .evaluate(&format!(
            r#"(define spin (lambda (n) (spin (+ n 1))))
               (define on-tick (lambda (name) (begin (tcp-connect "127.0.0.1:{port}") (spin 0))))"#
        ))
        .await?;
    let n = 5;
    for i in 0..n {
        let answer = session
            .handle
            .call_function(
                "theater:simple/timer.handle-tick".into(),
                Value::String(format!("t{i}")),
            )
            .await?;
        assert!(format!("{answer:?}").contains("step limit"), "{answer:?}");
    }
    assert_eq!(session.evaluate("(handles)").await?, "()");
    assert_eq!(
        closed_count(&rx, n),
        n,
        "every aborted tick's connection closed"
    );
    Ok(())
}

#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn a_failed_evaluation_closes_only_its_own_connections() -> anyhow::Result<()> {
    let (port, rx) = peer()?;
    let session = session().await?;
    let addr = format!("127.0.0.1:{port}");
    // opened by an evaluation that succeeds: kept
    let kept = session
        .evaluate(&format!(
            r#"(define kept (match (tcp-connect "{addr}") ((ok v) v) ((err e) e)))"#
        ))
        .await?;
    assert!(!kept.contains("error"), "connect: {kept}");
    // opened by one that fails: closed; one it closed itself stays closed
    let failed = session
        .evaluate(&format!(
            r#"(tcp-close (match (tcp-connect "{addr}") ((ok v) v) ((err e) e)))
               (tcp-connect "{addr}")
               (car 1)"#
        ))
        .await?;
    assert!(failed.starts_with("error:"), "{failed}");
    assert_eq!(closed_count(&rx, 2), 2, "the failed evaluation's two");
    let handles = session.evaluate("(handles)").await?;
    let kept_id = session.evaluate("kept").await?;
    assert_eq!(handles, format!(r#"(("connection" {kept_id}))"#));
    assert_eq!(closed_count(&rx, 1), 0, "the kept one is still open");
    session.evaluate("(tcp-close kept)").await?;
    Ok(())
}
