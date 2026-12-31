//! The host-verb table in wisp/actor/README.md is the one written reference. It
//! must have every verb the interpreter dispatches, called as (help) says.
use std::collections::{BTreeMap, BTreeSet};
use std::path::PathBuf;

use granite::{
    compiler,
    interpreter::{Interpreter, InterpreterImage},
};

type Shapes = BTreeMap<String, BTreeSet<String>>;

fn read(path: &str) -> String {
    std::fs::read_to_string(PathBuf::from(env!("CARGO_MANIFEST_DIR")).join(path)).unwrap()
}

fn between<'a>(text: &'a str, start: &str, end: &str) -> &'a str {
    let from = text.find(start).unwrap_or_else(|| panic!("no {start:?}"));
    let rest = &text[from..];
    &rest[..rest.find(end).unwrap_or_else(|| panic!("no {end:?}"))]
}

/// The names `host-builtin?` routes to the bridge.
fn dispatched() -> BTreeSet<String> {
    let source = read("wisp/interpreter/host-names.wisp");
    between(&source, "(fn host-builtin? ", "(else 0)")
        .split("(string=? name \"")
        .skip(1)
        .map(|rest| rest[..rest.find('"').unwrap()].to_string())
        .collect()
}

/// A call's name and shape: each argument is `_`, a repeated one `_...`, and
/// optional ones keep their brackets, so `(f a [b])` is ("f", "_ [ _ ]").
/// TEXT starts at the open parenthesis.
fn call(text: &str) -> Option<(String, String)> {
    let mut depth = 0;
    let end = text.char_indices().find_map(|(at, c)| {
        match c {
            '(' => depth += 1,
            ')' => depth -= 1,
            _ => {}
        }
        (depth == 0).then_some(at)
    })?;
    let spaced = text[1..end].replace('[', " [ ").replace(']', " ] ");
    let mut words = spaced.split_whitespace();
    let name = words.next()?.to_string();
    let shape: Vec<&str> = words
        .map(|word| match word {
            "[" | "]" => word,
            _ if word.ends_with("...") || word.ends_with('…') => "_...",
            _ => "_",
        })
        .collect();
    Some((name, shape.join(" ")))
}

/// Every call in TEXT to one of VERBS.
fn calls(text: &str, verbs: &BTreeSet<String>) -> Shapes {
    let mut found = Shapes::new();
    for (at, _) in text.match_indices('(') {
        if let Some((name, shape)) = call(&text[at..])
            && verbs.contains(&name)
        {
            found.entry(name).or_default().insert(shape);
        }
    }
    found
}

/// The rows of the README's host-verb table.
fn table() -> String {
    let readme = read("wisp/actor/README.md");
    between(&readme, "## Driving Theater — host verbs", "\n## Observing")
        .lines()
        .filter(|line| line.starts_with('|'))
        .collect::<Vec<_>>()
        .join("\n")
}

/// (help), its topics on verbs, and how to call help itself, as the session answers them.
fn help() -> String {
    let wasm = compiler::compile(
        &PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("wisp/interpreter/evaluator.wisp"),
        &PathBuf::from(env!("CARGO_MANIFEST_DIR")).join(format!(
            "target/interpreter-tests/{}/host-verb-docs",
            std::process::id()
        )),
        compiler::EmitOptions::default(),
    )
    .unwrap()
    .wasm;
    let mut session: Interpreter = InterpreterImage::load(wasm).unwrap().session().unwrap();
    [
        "(help)",
        "(help \"tcp\")",
        "(help \"triggers\")",
        "(help \"no such topic\")",
    ]
    .map(|form| {
        let printed = session.evaluate(form).unwrap();
        assert!(printed.starts_with('"'), "{form}: {printed}");
        printed.replace("\\n", "\n").replace("\\\"", "\"")
    })
    .join("\n")
}

#[test]
fn test_readme_table_has_exactly_the_dispatched_verbs() {
    let verbs = dispatched();
    assert!(verbs.contains("self") && verbs.contains("unlink"));
    let table = table();
    let documented = calls(&table, &verbs);
    let missing: Vec<_> = verbs
        .iter()
        .filter(|verb| !documented.contains_key(*verb))
        .collect();
    assert!(missing.is_empty(), "not in the README's table: {missing:?}");

    // Each item starts with a call, which names a verb. Calls later in it show data.
    let unknown: Vec<_> = ["| `(", "· `(", ": `("]
        .iter()
        .flat_map(|start| table.match_indices(start))
        .filter_map(|(at, start)| call(&table[at + start.len() - 1..]))
        .map(|(name, _)| name)
        .filter(|name| !verbs.contains(name))
        .collect();
    assert!(
        unknown.is_empty(),
        "in the table, no such verb: {unknown:?}"
    );
}

#[test]
fn test_readme_table_calls_verbs_as_help_does() {
    let verbs = dispatched();
    let help = calls(&help(), &verbs);
    assert!(help.contains_key("udp-bind") && help.contains_key("process-spawn"));
    let mut wrong = Vec::new();
    for (verb, documented) in calls(&table(), &verbs) {
        // (help) cuts some rows short with "..."; those verbs are only in the table.
        let Some(helped) = help.get(&verb) else {
            continue;
        };
        for shape in documented.difference(helped) {
            wrong.push(format!("{verb}: README ({shape}), help {helped:?}"));
        }
    }
    assert!(wrong.is_empty(), "{}", wrong.join("\n"));
}

/// `tcp-listen`'s connections come to `on-connection`. Theater's `accept` could never find
/// a listener (ticket t-ff57c6), and an actor that imports it won't start on a Theater
/// without it, so neither the verb nor the import may come back.
#[test]
fn test_there_is_no_tcp_accept() {
    assert!(dispatched().contains("tcp-listen"));
    assert!(!dispatched().contains("tcp-accept"));
    let rpc = read("wisp/interpreter/rpc.wisp");
    assert!(rpc.contains("(import theater:simple/tcp listen "));
    assert!(!rpc.contains("(import theater:simple/tcp accept "));
}
