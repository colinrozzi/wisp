//! Which actors may `call` a session (theater #251). Any by default, so an app's actors
//! can call each other (ticket t-175359); `callers = []` leaves only the host, the daemon
//! serving the CLI.

use std::collections::BTreeMap;
use std::path::Path;
use theater::ManifestConfig;
use wisp_interpreter_actor::{Grants, MANIFEST, Runtime, Session, source::SourceBundle};

/// Two sessions under `grants`, and what alice got for evaluating a definition in bob.
async fn call_between(grants: Grants) -> anyhow::Result<(Runtime, Session, String)> {
    let runtime = Runtime::new(SourceBundle::new(BTreeMap::new())?, grants).await?;
    let wasm = std::fs::read(Path::new(env!("CARGO_MANIFEST_DIR")).join("../actor.wasm"))?;
    let manifest = ManifestConfig::from_toml_str(MANIFEST)?;
    let alice = runtime
        .spawn_named(wasm.clone(), manifest.clone(), "alice".into())
        .await?;
    let bob = runtime.spawn_named(wasm, manifest, "bob".into()).await?;
    let out = alice
        .evaluate(&format!(
            r#"(call "{}" "theater:simple/wisp.evaluate" "(define called 1)")"#,
            bob.id
        ))
        .await?;
    Ok((runtime, bob, out))
}

#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn a_session_can_call_another_by_default() -> anyhow::Result<()> {
    let (runtime, bob, out) = call_between(Grants::default()).await?;
    assert!(!out.contains("refused"), "{out}");
    assert_eq!(bob.evaluate("called").await?, "1");
    runtime.shutdown().await
}

#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn no_callers_leaves_only_the_host() -> anyhow::Result<()> {
    let (runtime, bob, out) = call_between(Grants {
        rpc: theater_handler_rpc::RpcHandlerConfig {
            callers: Some(vec![]),
        },
        ..Default::default()
    })
    .await?;
    assert!(
        out.contains("rpc refused") && out.contains("no actor (only the host)"),
        "{out}"
    );
    // Nothing ran in bob; the host still reaches him.
    assert!(bob.evaluate("called").await?.contains("error"));
    assert_eq!(bob.evaluate("(+ 1 2)").await?, "3");
    runtime.shutdown().await
}
