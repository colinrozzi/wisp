//! A plain list, from `(list ...)` or a quote, as an argument of `call`: it becomes the list
//! type the callee's parameter declares (t-16ed9b).

use std::path::Path;
use theater_repl::{Runtime, source::SourceBundle};

const CASES: &[(&str, &str)] = &[
    // the ticket's
    (
        r#"(call core "test:lists/core.start" "demo" (list))"#,
        r#"(ok "demo")"#,
    ),
    (
        r#"(call core "test:lists/core.start" "demo" (list "a" "b"))"#,
        r#"(ok "demo|a|b")"#,
    ),
    (
        r#"(call core "test:lists/core.start" "demo" '())"#,
        r#"(ok "demo")"#,
    ),
    (
        r#"(call core "test:lists/core.start" "demo" (cdr (list "a")))"#,
        r#"(ok "demo")"#,
    ),
    // a typed list, as before
    (
        r#"(call core "test:lists/core.start" "demo" (list-push (list-new string) "a"))"#,
        r#"(ok "demo|a")"#,
    ),
    // a vector and a map are sent as lists
    (
        r#"(call core "test:lists/core.start" "demo" (vector "a"))"#,
        r#"(ok "demo|a")"#,
    ),
    (
        r#"(call core "test:lists/core.pairs" (hash-map "a" 1))"#,
        "(ok 1)",
    ),
    // lists of lists, bytes, wide integers, records and tuples
    (
        r#"(call core "test:lists/core.rows" (list (list "a" "b") (list) (list-push (list-new string) "c")))"#,
        r#"(ok "/|a|b//|c")"#,
    ),
    (r#"(call core "test:lists/core.rows" (list))"#, r#"(ok "")"#),
    (
        r#"(call core "test:lists/core.sum" (list 1 2 255))"#,
        "(ok 258)",
    ),
    (r#"(call core "test:lists/core.sum" (list))"#, "(ok 0)"),
    (
        r#"(call core "test:lists/core.count" (list 1s64 2s64))"#,
        "(ok 2)",
    ),
    (
        r#"(call core "test:lists/core.weigh" (list (label "a" 3) (label "b" 4)))"#,
        "(ok 7)",
    ),
    (
        r#"(call core "test:lists/core.pairs" (list (list "a" 1) (list "b" 2)))"#,
        "(ok 2)",
    ),
    // inside an option
    (
        r#"(call core "test:lists/core.maybe" (some (list "a" "b")))"#,
        r#"(ok "|a|b")"#,
    ),
    // a tuple is written as a plain list, and stays a tuple
    (
        r#"(call core "test:lists/core.pair" "demo" (list "a" 1))"#,
        r#"(ok "a pair")"#,
    ),
    // also as the only argument (t-64f9d6)
    (
        r#"(call core "test:lists/core.only-pair" (list "a" 1))"#,
        r#"(ok ("a" 1))"#,
    ),
    // one that doesn't fit is refused, by the parameter's name and type
    (
        r#"(call core "test:lists/core.start" "demo" (list "a" 1))"#,
        r#"(err "call: peers of test:lists/core.start takes list<string>, and got s32 where string goes")"#,
    ),
    (
        r#"(call core "test:lists/core.count" (list 1 2))"#,
        r#"(err "call: numbers of test:lists/core.count takes list<s64>, and got s32 where s64 goes")"#,
    ),
    (
        r#"(call core "test:lists/core.sum" (list 256))"#,
        r#"(err "call: data of test:lists/core.sum takes list<u8>, and got s32 where u8 goes")"#,
    ),
    (
        r#"(call core "test:lists/core.rows" (list "a"))"#,
        r#"(err "call: rows of test:lists/core.rows takes list<list<string>>, and got string where list<string> goes")"#,
    ),
    // asking what the callee takes gives the session no names of its own
    ("param.name", "error: unbound symbol: param.name"),
];

#[tokio::test]
async fn a_plain_list_is_the_list_the_callee_declares() -> anyhow::Result<()> {
    let here = Path::new(env!("CARGO_MANIFEST_DIR"));
    let out = here.join(format!(
        "target/call-lists-test/{}/takes-lists",
        std::process::id()
    ));
    let callee = granite::compiler::compile(
        &here.join("tests/fixtures/takes-lists.wisp"),
        &out,
        Default::default(),
    )
    .unwrap()
    .wasm;
    let runtime = Runtime::new(SourceBundle::new(Default::default())?, Default::default()).await?;
    let callee = runtime.spawn(std::fs::read(callee)?).await?;
    let session = runtime
        .spawn(std::fs::read(here.join("../actor.wasm"))?)
        .await?;
    let setup = format!(
        "(record label (name string) (weight s32)) (define core \"{}\")",
        callee.id
    );
    let made = session.evaluate(&setup).await?;
    assert!(!made.starts_with("error"), "{made}");

    let mut wrong = Vec::new();
    for (source, expected) in CASES {
        let got = session.evaluate(source).await?;
        if got != *expected {
            wrong.push(format!("{source}\n   got {got}\n  want {expected}"));
        }
    }
    // what the callee doesn't describe is the callee's to refuse
    for source in [
        r#"(call core "test:lists/core.nope" (list))"#,
        r#"(call core "test:lists/core.start" (list))"#,
        // two arguments, where the function takes one that is a pair
        r#"(call core "test:lists/core.only-pair" "a" 1)"#,
    ] {
        let got = session.evaluate(source).await?;
        if !got.starts_with("(err \"Call failed") {
            wrong.push(format!("{source}\n   got {got}"));
        }
    }
    // which says so, and not what it last answered (t-27596c3cdfd0)
    for source in [
        r#"(call core "test:lists/core.sum" "x")"#,
        r#"(call core "test:lists/core.start" (list))"#,
    ] {
        session
            .evaluate(r#"(call core "test:lists/core.start" "demo" (list "a"))"#)
            .await?;
        let got = session.evaluate(source).await?;
        if !got.ends_with(
            "returned an error: the input is not a valid value of the parameters' types\")",
        ) {
            wrong.push(format!("{source}\n   got {got}"));
        }
    }
    assert!(wrong.is_empty(), "{}", wrong.join("\n"));
    runtime.shutdown().await?;
    Ok(())
}
