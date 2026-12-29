//! `(sessions)`: a session reads the session directory through the
//! `wisp-sessions` interface. The directory is the runtime's interpreter actors,
//! so an actor shows up when it is spawned (by the daemon or anyone) and is gone
//! when it stops. The daemon's notes only add an age.

use std::collections::BTreeMap;
use std::path::Path;
use std::time::Instant;
use theater::ManifestConfig;
use wisp_interpreter_actor::{MANIFEST, Runtime, sessions::Note, source::SourceBundle};

#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn sessions_verb_lists_the_runtime_interpreters() -> anyhow::Result<()> {
    let runtime = Runtime::new(SourceBundle::new(BTreeMap::new())?, Default::default()).await?;
    let wasm = std::fs::read(Path::new(env!("CARGO_MANIFEST_DIR")).join("../actor.wasm"))?;
    let manifest = ManifestConfig::from_toml_str(MANIFEST)?;
    let alice = runtime
        .spawn_named(wasm.clone(), manifest.clone(), "alice".into())
        .await?;
    let actor = alice.id.to_string();

    // alice sees herself: the runtime has one interpreter.
    assert_eq!(alice.evaluate("(list-len (sessions))").await?, "1");
    assert_eq!(
        alice
            .evaluate("(match (list-get (sessions) 0) ((session-info id name actor age) (list id name actor age)))")
            .await?,
        format!("(\"{}\" \"alice\" \"{actor}\" 0u64)", &actor[..8])
    );

    // A second interpreter shows up without anyone registering it.
    let bob = runtime.spawn_named(wasm, manifest, "bob".into()).await?;
    assert_eq!(alice.evaluate("(list-len (sessions))").await?, "2");

    // A daemon note adds an age; it does not decide who is listed.
    runtime.sessions.note(
        alice.id,
        Note {
            source: "test".into(),
            since: Instant::now() - std::time::Duration::from_secs(5),
            start: None,
        },
    );
    let ages = alice
        .evaluate("(match (list-get (sessions) 0) ((session-info id name actor age) age))")
        .await?;
    let ages_bob = alice
        .evaluate("(match (list-get (sessions) 1) ((session-info id name actor age) age))")
        .await?;
    let (alice_age, bob_age) = if alice.id.to_string() < bob.id.to_string() {
        (ages, ages_bob)
    } else {
        (ages_bob, ages)
    };
    assert!(
        alice_age.starts_with('5') || alice_age.starts_with('6'),
        "{alice_age}"
    );
    assert_eq!(bob_age, "0u64");

    assert!(alice.evaluate("(sessions 1)").await?.starts_with("error:"));
    assert!(alice.evaluate("(help)").await?.contains("(sessions)"));

    bob.stop().await?;
    assert_eq!(alice.evaluate("(list-len (sessions))").await?, "1");

    alice.stop().await?;
    runtime.shutdown().await?;
    Ok(())
}

/// `(handler-types)`: the daemon's handler types, sorted, so a supervisor can write
/// a [[handler]] block for each one its children would otherwise inherit (0156).
#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn handler_types_lists_the_daemons_handlers_sorted() -> anyhow::Result<()> {
    let runtime = Runtime::new(SourceBundle::new(BTreeMap::new())?, Default::default()).await?;
    let wasm = std::fs::read(Path::new(env!("CARGO_MANIFEST_DIR")).join("../actor.wasm"))?;
    let manifest = ManifestConfig::from_toml_str(MANIFEST)?;
    let session = runtime.spawn_named(wasm, manifest, "types".into()).await?;
    let listed = session.evaluate("(handler-types)").await?;
    // printed as #<list string ("a" "b" ...)>
    let inner = &listed[listed.find('(').unwrap() + 1..listed.rfind(')').unwrap()];
    let names: Vec<&str> = inner
        .split_whitespace()
        .map(|name| name.trim_matches('"'))
        .collect();
    for name in ["keys", "process", "random", "tcp", "wisp-sessions"] {
        assert!(names.contains(&name), "{name} missing from {listed}");
    }
    let mut sorted = names.clone();
    sorted.sort();
    sorted.dedup();
    assert_eq!(names, sorted, "not sorted and unique: {listed}");
    assert!(
        session
            .evaluate("(handler-types 1)")
            .await?
            .contains("handler-types expects no arguments")
    );
    runtime.shutdown().await
}

/// A caller gets its answer when its own call ends, not when the session's next
/// one does. `inspect` asks a session for its `(memory-stats)`; with a long
/// evaluation queued behind that, it hung until the evaluation ended and then
/// said the session wasn't busy (ticket t-a6ed73a96317, fixed in Theater).
#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn an_answer_does_not_wait_for_the_next_call() -> anyhow::Result<()> {
    let runtime = Runtime::new(SourceBundle::new(BTreeMap::new())?, Default::default()).await?;
    let wasm = std::fs::read(Path::new(env!("CARGO_MANIFEST_DIR")).join("../actor.wasm"))?;
    let session = runtime.spawn(wasm).await?;
    session
        .evaluate(
            "(begin (step-limit 20000000) (define f (lambda (n) (if (= n 0) 0 (f (- n 1))))))",
        )
        .await?;

    // On a worker, as the daemon's connections are: `join!` queues the two calls
    // in order before the session can answer the first. Several rounds, as the
    // bug needed the scheduler's luck (2 runs in 3 with one round).
    tokio::spawn(async move {
        for _ in 0..6 {
            let timed = async |source: &str| (session.evaluate(source).await, Instant::now());
            let ((one, short), (zero, long)) = tokio::join!(timed("1"), timed("(f 100000)"));
            assert_eq!((one?.as_str(), zero?.as_str()), ("1", "0"));
            let ahead = long.saturating_duration_since(short);
            assert!(
                ahead > std::time::Duration::from_millis(20),
                "the first answer came only {ahead:?} before the second"
            );
        }
        session.stop().await
    })
    .await??;
    runtime.shutdown().await?;
    Ok(())
}
