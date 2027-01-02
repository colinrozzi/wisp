//! An actor that imports Theater's `tcp.connect-async` starts in a REPL: a session spawns
//! it, a call to it has an id at once, and its `on-connect` gets the outcome under that id.
//! There is no Wisp verb for connect-async, so the actor is a small Granite one.

use std::path::Path;
use std::time::{Duration, Instant};
use theater_repl::{Grants, Runtime, source::SourceBundle};

const DIALER: &str = r#"
(import theater:simple/tcp connect-async ((address string)) result<string string>)

; What on-connect was last told.
(global $outcome string mut 0)

(export "theater:simple/actor.init"
  (fn init ((config any)) result<unit string>
    (begin
      (global.set $outcome "nothing yet")
      (ok unit string (tuple)))))

(export "example:dialer/dial.dial"
  (fn dial ((address string)) result<string string>
    (connect-async address)))

(export "example:dialer/dial.outcome"
  (fn outcome () string (global.get $outcome)))

(export "theater:simple/tcp-client.on-connect"
  (fn on-connect ((connection-id string) (result result<unit string>)) result<unit string>
    (begin
      (global.set $outcome
        (match result
          ((ok _) (string-append "connected " connection-id))
          ((err why) (string-append "failed " why))))
      (ok unit string (tuple)))))
"#;

#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn an_actor_that_imports_connect_async_starts_and_connects() -> anyhow::Result<()> {
    let dir = Path::new(env!("CARGO_TARGET_TMPDIR"))
        .join(format!("tcp-connect-async-{}", std::process::id()));
    std::fs::create_dir_all(&dir)?;
    let source = dir.join("dialer.wisp");
    std::fs::write(&source, DIALER)?;
    granite::compile(&source, &dir.join("dialer"), Default::default())?;
    let manifest = dir.join("dialer.toml");
    std::fs::write(
        &manifest,
        format!(
            "name = \"dialer\"\nversion = \"0.1.0\"\npackage = {:?}\n",
            dir.join("dialer.wasm")
        ),
    )?;

    let wasm = std::fs::read(Path::new(env!("CARGO_MANIFEST_DIR")).join("../actor.wasm"))?;
    let runtime = Runtime::new(SourceBundle::default(), Grants::default()).await?;
    let session = runtime.spawn(wasm).await?;
    let spawned = session
        .evaluate(&format!(
            "(define spawned (spawn-actor {manifest:?})) spawned"
        ))
        .await?;
    assert!(spawned.starts_with("(ok "), "spawn-actor: {spawned}");
    session
        .evaluate("(define dialer (match spawned ((ok id) id) ((err e) (error e))))")
        .await?;

    let peer = std::net::TcpListener::bind("127.0.0.1:0")?;
    let dialed = session
        .evaluate(&format!(
            r#"(call dialer "example:dialer/dial.dial" "{}")"#,
            peer.local_addr()?
        ))
        .await?;
    // (ok (ok "ID")): the call's own ok, or the answer alone; the id is what is quoted.
    assert!(dialed.starts_with("(ok "), "dial: {dialed}");
    let id = dialed.split('"').nth(1).expect("an id").to_string();

    let deadline = Instant::now() + Duration::from_secs(20);
    loop {
        let outcome = session
            .evaluate(r#"(call dialer "example:dialer/dial.outcome")"#)
            .await?;
        if outcome.contains(&format!("connected {id}")) {
            break;
        }
        assert!(
            outcome.contains("nothing yet") && Instant::now() < deadline,
            "on-connect for {id}: {outcome}"
        );
        tokio::time::sleep(Duration::from_millis(50)).await;
    }
    std::fs::remove_dir_all(&dir)?;
    Ok(())
}
