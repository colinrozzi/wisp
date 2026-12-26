//! A trapped session never runs again (Theater's PRINCIPLES.md, theater #300): it
//! ends, and whoever was using it is told so, plainly.

use std::io::Write;
use std::process::{Command, Stdio};
use wisp_interpreter_actor::{Grants, Runtime, SessionEnded, source::SourceBundle};

/// Runs out of memory in about a second, well inside the step limit: a trap.
const TRAP: &str = "(define grow (lambda (s) (grow (string-append s s)))) (grow \"xxxxxxxx\")";

#[tokio::test(flavor = "multi_thread")]
async fn a_trap_ends_the_session_for_every_caller() -> anyhow::Result<()> {
    let wasm = std::fs::read(concat!(env!("CARGO_MANIFEST_DIR"), "/../actor.wasm"))?;
    let runtime = Runtime::new(SourceBundle::default(), Grants::default()).await?;
    let session = runtime.spawn(wasm.clone()).await?;
    let other = runtime.spawn(wasm).await?;
    assert_eq!(session.evaluate("(define precious 42)").await?, "42");
    // A Wisp error is an answer: the session carries on.
    assert!(session.evaluate("(car 5)").await?.starts_with("error:"));

    // The second evaluation is queued behind the one that traps. It is told why,
    // and never runs in the half-written session.
    let (trapped, queued) = tokio::join!(session.evaluate(TRAP), session.evaluate("precious"));
    for answer in [trapped, queued] {
        let error = answer.expect_err("an answer from a trapped session");
        assert_eq!(
            error.downcast_ref::<SessionEnded>(),
            Some(&SessionEnded::Trapped),
            "{error:#}"
        );
    }
    let later = session
        .evaluate("precious")
        .await
        .expect_err("it ran again");
    assert!(later.is::<SessionEnded>(), "{later:#}");
    // Only that session ended.
    assert_eq!(other.evaluate("(+ 1 2)").await?, "3");
    runtime.shutdown().await
}

#[test]
fn the_repl_says_the_session_ended_and_exits() {
    let mut repl = Command::new(env!("CARGO_BIN_EXE_theater-repl"))
        .arg("repl")
        .env("HOME", env!("CARGO_TARGET_TMPDIR"))
        .env_remove("RUST_LOG")
        .current_dir(env!("CARGO_TARGET_TMPDIR"))
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .spawn()
        .unwrap();
    let lines = format!("(define precious 42)\n(car 5)\n{TRAP}\nprecious\n");
    repl.stdin
        .take()
        .unwrap()
        .write_all(lines.as_bytes())
        .unwrap();
    let out = repl.wait_with_output().unwrap();
    let (stdout, stderr) = (
        String::from_utf8_lossy(&out.stdout),
        String::from_utf8_lossy(&out.stderr),
    );
    assert_eq!(out.status.code(), Some(1), "{stderr}");
    assert_eq!(
        stdout,
        "wisp> 42\nwisp> error: car/cdr expects a list\nwisp> "
    );
    // Two lines after the greeting, and no backtrace or runtime log.
    let said: Vec<&str> = stderr.lines().skip(1).collect();
    assert_eq!(said.len(), 2, "{stderr}");
    assert!(
        said[0].starts_with("session ended: the interpreter trapped"),
        "{stderr}"
    );
    assert_eq!(said[1], "start a new one with: theater-repl repl");
}
