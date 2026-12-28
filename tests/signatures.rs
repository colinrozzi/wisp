//! `(help "NAME")`: a name's signature and module, as data a program reads
//! (wisp/interpreter/signatures.wisp). The catalog is written by hand, so these tests hold
//! it to the verbs, to the host functions they call, and to the builtins there are.
use std::collections::{BTreeMap, BTreeSet};
use std::path::PathBuf;
use std::sync::OnceLock;

use granite::{
    compiler,
    interpreter::{Interpreter, InterpreterImage},
};

fn session() -> Interpreter {
    static IMAGE: OnceLock<InterpreterImage> = OnceLock::new();
    let image = IMAGE.get_or_init(|| {
        let root = PathBuf::from(env!("CARGO_MANIFEST_DIR"));
        let wasm = compiler::compile(
            &root.join("wisp/interpreter/evaluator.wisp"),
            &root.join(format!(
                "target/interpreter-tests/{}/signatures",
                std::process::id()
            )),
            compiler::EmitOptions::default(),
        )
        .unwrap()
        .wasm;
        InterpreterImage::load(wasm).unwrap()
    });
    image.session().unwrap()
}

fn text(session: &mut Interpreter, source: &str) -> String {
    let printed = session.evaluate(source).unwrap();
    let body = printed
        .strip_prefix('"')
        .and_then(|p| p.strip_suffix('"'))
        .unwrap_or_else(|| panic!("{source}: {printed}"));
    body.replace("\\n", "\n").replace("\\\"", "\"")
}

fn help(session: &mut Interpreter, name: &str) -> String {
    text(session, &format!("(help \"{name}\")"))
}

fn read(path: &str) -> String {
    std::fs::read_to_string(PathBuf::from(env!("CARGO_MANIFEST_DIR")).join(path)).unwrap()
}

/// The source of `(fn NAME ...)`, up to the next line that starts a form or a comment.
fn function<'a>(source: &'a str, name: &str) -> &'a str {
    let from = source
        .find(&format!("(fn {name} "))
        .unwrap_or_else(|| panic!("no {name}"));
    let rest = &source[from..];
    let end = rest[1..]
        .match_indices('\n')
        .find(|(at, _)| rest[at + 2..].starts_with(['(', ';']))
        .map_or(rest.len(), |(at, _)| at + 1);
    &rest[..end]
}

fn quoted_after<'a>(text: &'a str, marker: &str) -> Vec<&'a str> {
    text.split(marker)
        .skip(1)
        .map(|rest| &rest[..rest.find('"').unwrap()])
        .collect()
}

/// The end of the parenthesized form that starts TEXT.
fn form(text: &str) -> &str {
    let mut depth = 0;
    let end = text.char_indices().find_map(|(at, c)| {
        depth += match c {
            '(' => 1,
            ')' => -1,
            _ => 0,
        };
        (depth == 0).then_some(at + 1)
    });
    &text[..end.unwrap()]
}

struct Entry {
    module: String,
    required: usize,
    optional: usize,
    repeated: bool,
    returns: String,
}

/// The catalog's entries by name.
fn catalog() -> BTreeMap<String, Entry> {
    let mut found = BTreeMap::new();
    for line in text(&mut session(), "(help \"signatures\")").lines() {
        let (module, call) = line.split_once(' ').unwrap();
        let signature = form(call);
        let returns = call[signature.len()..].strip_prefix(" -> ").expect(line);
        let inside = &signature[1..signature.len() - 1];
        let (name, arguments) = inside.split_once(' ').unwrap_or((inside, ""));
        let count = arguments.matches(['(']).count();
        let optional = arguments.matches("[(").count();
        let repeated = arguments.ends_with("...");
        let entry = Entry {
            module: module.into(),
            required: count - optional - usize::from(repeated),
            optional,
            repeated,
            returns: returns.into(),
        };
        assert!(
            found.insert(name.to_string(), entry).is_none(),
            "twice: {name}"
        );
    }
    found
}

/// Verb name to the function that runs it.
fn verbs() -> BTreeMap<String, String> {
    let rpc = read("wisp/interpreter/rpc.wisp");
    function(&rpc, "apply-host-verb")
        .lines()
        .filter_map(|line| line.trim().strip_prefix("((string=? name \""))
        .map(|rest| {
            let (name, rest) = rest.split_once("\") (").unwrap();
            (
                name.to_string(),
                rest.split(' ').next().unwrap().to_string(),
            )
        })
        .collect()
}

#[test]
fn test_every_host_verb_has_a_signature() {
    let verbs: BTreeSet<_> = verbs().into_keys().collect();
    assert!(verbs.len() > 120);
    let catalog = catalog();
    let missing: Vec<_> = verbs.iter().filter(|v| !catalog.contains_key(*v)).collect();
    assert!(missing.is_empty(), "not in signatures.wisp: {missing:?}");
}

#[test]
fn test_every_builtin_has_a_signature() {
    let mut names: BTreeSet<String> = verbs().into_keys().collect();
    for (file, predicate) in [
        ("runtime-support", "builtin?"),
        ("runtime-support", "comparison?"),
        ("runtime-support", "list-query?"),
        ("primitives", "string-primitive?"),
        ("primitives", "text-primitive?"),
        ("collections", "collection-builtin?"),
        ("containers", "container-builtin?"),
    ] {
        let source = read(&format!("wisp/interpreter/{file}.wisp"));
        let found = quoted_after(function(&source, predicate), "(string=? name \"");
        assert!(found.len() > 1, "{predicate}");
        names.extend(found.into_iter().map(String::from));
    }
    let catalog: BTreeSet<String> = catalog().into_keys().collect();
    assert_eq!(names, catalog);
}

/// The interface is one the verb calls, and the result is what that host function gives.
#[test]
fn test_host_signatures_match_the_imports() {
    let sources: String = [
        "rpc",
        "host-keys",
        "host-crypto",
        "host-messages",
        "host-timer",
        "host-filesystem",
    ]
    .iter()
    .map(|file| read(&format!("wisp/interpreter/{file}.wisp")))
    .collect();
    let mut imports = BTreeMap::new();
    for (at, _) in sources.match_indices("\n(import ") {
        let import = form(&sources[at + 1..]);
        let mut words = import[8..].splitn(3, ' ');
        let (module, name) = (words.next().unwrap(), words.next().unwrap());
        let rest = words.next().unwrap();
        let returns = rest[form(rest).len()..rest.len() - 1].trim();
        imports.insert((module, name), returns);
    }
    // These make something else of what the host gives.
    let converts = [
        "log",
        "fs-read-text",
        "sha256",
        "hmac-sha1",
        "hmac-sha256",
        "scrypt-hash",
    ];
    let catalog = catalog();
    let mut compared = 0;
    for (verb, apply) in verbs() {
        let entry = &catalog[&verb];
        let body = function(&sources, &apply);
        let calls: Vec<(&str, &str)> = body
            .split("(raw-invoke \"")
            .skip(1)
            .map(|rest| {
                let mut quoted = rest.split('"');
                (quoted.next().unwrap(), quoted.nth(1).unwrap())
            })
            .collect();
        if calls.is_empty() {
            // the language's own, or a host call by another way
            assert!(
                entry.module == "wisp"
                    || entry.module == "theater:simple/rpc"
                    || ["self", "vapid-header"].contains(&verb.as_str()),
                "{verb}: {}",
                entry.module
            );
            continue;
        }
        assert!(
            calls.iter().any(|(module, _)| *module == entry.module),
            "{verb} is {}, but calls {calls:?}",
            entry.module
        );
        if converts.contains(&verb.as_str()) {
            continue;
        }
        let returns = imports[&calls[0]];
        assert_eq!(angle(returns), entry.returns, "{verb}");
        compared += 1;
    }
    assert!(compared > 90, "{compared}");
}

/// `(result (list u8) string)` as `result<list<u8> string>`.
fn angle(ty: &str) -> String {
    let Some(inside) = ty.strip_prefix('(').and_then(|t| t.strip_suffix(')')) else {
        return ty.to_string();
    };
    let mut parts = Vec::new();
    let mut rest = inside.trim();
    while !rest.is_empty() {
        let end = match rest.starts_with('(') {
            true => form(rest).len(),
            false => rest.find(' ').unwrap_or(rest.len()),
        };
        parts.push(angle(&rest[..end]));
        rest = rest[end..].trim();
    }
    format!("{}<{}>", parts[0], parts[1..].join(" "))
}

/// The README's table calls each verb with the same arguments.
#[test]
fn test_host_signatures_match_the_readme() {
    let readme = read("wisp/actor/README.md");
    let from = readme.find("## Driving Theater — host verbs").unwrap();
    let table: String = readme[from..]
        .lines()
        .take_while(|line| !line.starts_with("## Observing"))
        .filter(|line| line.starts_with('|'))
        .collect();
    let catalog = catalog();
    for verb in verbs().into_keys() {
        // The meta row leaves out the arguments only scripts give.
        if ["help", "events-after", "event-read", "poll-events"].contains(&verb.as_str()) {
            continue;
        }
        let at = table
            .match_indices(&format!("`({verb}"))
            .find(|(at, m)| table[at + m.len()..].starts_with([' ', ')']))
            .unwrap_or_else(|| panic!("{verb} isn't in the table"))
            .0;
        let call = form(&table[at + 1..]);
        let words: Vec<&str> = call[1..call.len() - 1].split_whitespace().skip(1).collect();
        let optional = words
            .iter()
            .skip_while(|word| !word.starts_with('['))
            .count();
        let repeated = words.iter().any(|word| word.ends_with('…'));
        let entry = &catalog[&verb];
        assert_eq!(
            (entry.required, entry.optional, entry.repeated),
            (
                words.len() - optional - usize::from(repeated),
                optional,
                repeated
            ),
            "{call}"
        );
    }
}

#[test]
fn test_help_gives_one_name() {
    let mut s = session();
    for (name, expected) in [
        (
            "fs-read",
            "theater:simple/filesystem (fs-read (path string)) -> result<list<u8> filesystem-error>",
        ),
        ("now", "theater:simple/timer (now) -> u64"),
        ("list", "wisp (list (item any)...) -> list"),
        (
            "vector->list",
            "wisp (vector->list (vector vector)) -> list",
        ),
        ("i32.add", "wasm (i32.add (a s32) (b s32)) -> s32"),
        ("i64.lt_s", "wasm (i64.lt_s (a s64) (b s64)) -> s32"),
        ("i64.extend_i32_s", "wasm (i64.extend_i32_s (a s32)) -> s64"),
        ("f64.lt", "wasm (f64.lt (a f64) (b f64)) -> s32"),
        ("s64", "wasm (s64 (a number)) -> s64"),
    ] {
        assert_eq!(help(&mut s, name), expected);
    }
    // Where to find a name that isn't here yet, and one nobody has.
    assert!(help(&mut s, "map").starts_with("map: it is in the standard library"));
    assert!(help(&mut s, "nonesuch").starts_with("no such help topic: nonesuch"));
    // The guides keep their names.
    assert!(help(&mut s, "tcp").starts_with("TCP"));
}

#[test]
fn test_help_describes_the_sessions_own_names() {
    let mut s = session();
    for source in [
        "(define (twice f x) (f (f x)))",
        "(fn inc ((x s32)) s32 (+ x 1))",
        "(fn same<T> ((x T)) T x)",
        "(record point (x s32) (label string))",
        "(variant shape (dot) (circle f64))",
        "(define-syntax swap (syntax-rules () ((_ a b) (list b a))))",
        "(define total 3)",
        "(define plus +)",
        "(module m (provide (contract-out (part (-> string s32 (list string)))) free) (define (part s n) (list s)) (define (free a) a))",
        "(require (prefix-in m/ m))",
    ] {
        let printed = s.evaluate(source).unwrap();
        assert!(!printed.starts_with("error:"), "{source}: {printed}");
    }
    for (name, expected) in [
        ("twice", "main (twice (f any) (x any)) -> any"),
        ("inc", "main (inc (x s32)) -> s32"),
        ("same", "main (same (x T)) -> T"),
        ("point", "main (point (x s32) (label string)) -> point"),
        ("point.label", "main (point.label (record point)) -> string"),
        ("circle", "main (circle (arg1 f64)) -> shape"),
        ("swap", "main swap : macro"),
        ("total", "main total : s32"),
        ("plus", "main (plus (a number) (b number)) -> number"),
        ("m/part", "m (m/part (s string) (n s32)) -> list<string>"),
        ("m/free", "m (m/free (a any)) -> any"),
    ] {
        assert_eq!(help(&mut s, name), expected);
    }
    // A definition hides the builtin it is named after, here as in a call.
    s.evaluate("(define (length x) 0)").unwrap();
    assert_eq!(help(&mut s, "length"), "main (length (x any)) -> any");
}
