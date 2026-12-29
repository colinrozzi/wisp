//! An evaluation that would use too much memory ends as an ordinary error, so the session
//! and its definitions survive it (ticket t-fae8e2). Without that, wasm runs out of memory:
//! a trap, after which the actor never runs again.

use granite::compiler;
use granite::interpreter::{Interpreter, InterpreterImage};
use std::path::PathBuf;
use std::sync::OnceLock;

fn session() -> Interpreter {
    static IMAGE: OnceLock<InterpreterImage> = OnceLock::new();
    let image = IMAGE.get_or_init(|| {
        let root = PathBuf::from(env!("CARGO_MANIFEST_DIR"));
        let out = root.join(format!(
            "target/interpreter-tests/{}/memory",
            std::process::id()
        ));
        let source = root.join("wisp/interpreter/evaluator.wisp");
        let wasm = compiler::compile(&source, &out, compiler::EmitOptions::default())
            .unwrap()
            .wasm;
        InterpreterImage::load(wasm).unwrap()
    });
    let mut s = image.session().unwrap();
    for (source, expected) in [
        ("(define precious 42)", "42"),
        // A string of 2^n bytes.
        (
            "(define text (lambda (n) (if (= n 0) \"x\" (let (s (text (- n 1))) (string-append s s)))))",
            "#<closure>",
        ),
        // A tree of 2^n leaves in n small lists: each holds the one below twice.
        (
            "(define tree (lambda (n) (if (= n 0) '(1) (let (t (tree (- n 1))) (list t t)))))",
            "#<closure>",
        ),
    ] {
        assert_eq!(s.evaluate(source).unwrap(), expected);
    }
    s
}

const LIMIT: &str = "error: evaluation memory limit (256 MiB)";

/// What used to unpack packed bytes, taking 28 times their size, works on them as they are.
#[test]
fn packed_bytes_are_read_without_unpacking_them() {
    let mut s = session();
    s.evaluate("(define b (string->bytes (text 25)))").unwrap();
    for (source, expected) in [
        ("(equal? b (string->bytes (text 25)))", "1"),
        ("(equal? b (list-new u8))", "0"),
        ("(begin (map-set! (hash-map) b 1) 1)", "1"),
        (
            "(unmarshal b)",
            "(err \"unmarshal: the length prefix is longer than the bytes\")",
        ),
        ("(unmarshal (marshal '(1 \"a\")))", "(1 \"a\")"),
        // Packed or not, equal bytes are equal, and one key.
        ("(define some-bytes (string->bytes \"abc\"))", ""),
        (
            "(define same (list-push (list-push (list-push (list-new u8) 97) 98) 99))",
            "",
        ),
        (
            "(list (equal? some-bytes same) (equal? same some-bytes))",
            "(1 1)",
        ),
        (
            "(let (m (hash-map some-bytes 5)) (map-get m same))",
            "(some 5)",
        ),
    ] {
        let answer = s.evaluate(source).unwrap();
        if !expected.is_empty() {
            assert_eq!(answer, expected, "{source}");
        }
    }
    assert!(
        s.evaluate("b")
            .unwrap()
            .ends_with("#<u8 120> ... 33554368 more)>")
    );
}

/// Each source ends with the error EXPECTED starts, and its session still answers.
fn fails(cases: &[(&str, &str)]) {
    let mut wrong = String::new();
    for (source, expected) in cases {
        let mut s = session();
        let answer = match s.evaluate(source) {
            Ok(answer) => answer,
            Err(e) => {
                let e = format!("{e:?}");
                let why = e
                    .lines()
                    .find(|l| l.contains("wasm trap") || l.contains("fuel"));
                wrong += &format!("\n{source}\n    trapped: {}", why.unwrap_or(&e));
                continue;
            }
        };
        if !answer.starts_with(expected) {
            let start: String = answer.chars().take(200).collect();
            wrong += &format!("\n{source}\n    {start}");
        }
        let after = s.evaluate("precious").unwrap();
        if after != "42" {
            wrong += &format!("\n{source}\n    then precious is {after}");
        }
    }
    assert!(wrong.is_empty(), "{wrong}");
}

#[test]
fn a_loop_that_keeps_growing_a_value_ends_with_the_memory_limit() {
    fails(&[
        (
            "(define grow (lambda (s) (grow (string-append s s)))) (grow \"xxxxxxxx\")",
            "error: evaluation memory limit (256 MiB) (in grow, module main)",
        ),
        // Kept, not copied: a new 1 MiB string each time.
        (
            "(define v (vector)) (define t (text 20))
             (define keep (lambda (n) (begin (vector-push! v (string-append t \"x\")) (keep (+ n 1))))) (keep 0)",
            "error: evaluation memory limit (256 MiB) (in keep, module main)",
        ),
    ]);
}

#[test]
fn one_call_that_needs_too_much_is_refused() {
    fails(&[
        ("(make-vector 2000000000 0)", LIMIT),
        (
            "(define t (text 25)) (string-append t t t t t t t t t t t t t t t t t t t t t t t t t t t t t t t t t t t t t t t t t t t t t t t t t t t t t t t t t t t t t t t t t t t t t t t t t t t t t t t t t t t t t t t t t t t t t t t t t t t t t t t t t t t t t t t t t t t t t t t t t t)",
            LIMIT,
        ),
        // Packed bytes take a byte each; unpacked, 28.
        ("(list-push (string->bytes (text 26)) 1)", LIMIT),
        ("(list->vector (string->bytes (text 26)))", LIMIT),
    ]);
}

#[test]
fn a_small_value_that_is_huge_written_out_ends_with_the_limit() {
    fails(&[
        ("(tree 40)", LIMIT),
        ("(error (tree 40))", LIMIT),
        ("(begin (ok (tree 40)) 1)", LIMIT),
        ("(begin (marshal (tree 40)) 1)", LIMIT),
        // Each of these bytes prints as four.
        (
            "(define more (lambda (s n) (if (= n 0) s (more (string-append s s) (- n 1)))))
             (more (bytes->string (list-push (list-new u8) 200)) 25)",
            LIMIT,
        ),
    ]);
}

#[test]
fn comparing_and_hashing_a_huge_tree_ends_with_the_step_limit() {
    fails(&[
        (
            "(equal? (tree 50) (tree 50))",
            "error: evaluation step limit",
        ),
        (
            "(begin (map-set! (hash-map) (tree 50) 1) 1)",
            "error: evaluation step limit",
        ),
    ]);
}

#[test]
fn a_full_session_can_still_let_go_of_what_it_holds() {
    let mut s = session();
    // 128 MiB each, so eight fill the session.
    let mut held = 0;
    let refused = loop {
        let answer = s
            .evaluate(&format!("(define held{held} (text 26)) 1"))
            .unwrap();
        if answer != "1" {
            break answer;
        }
        held += 1;
        assert!(held < 16);
    };
    assert!(
        refused.starts_with("error: session memory limit (1 GiB)"),
        "{refused}"
    );
    assert!(held >= 6, "{held}");
    assert_eq!(
        s.evaluate("(+ precious (string-len held0))").unwrap(),
        "67108906"
    );
    assert_eq!(
        s.evaluate("(define held0 0) (define held1 0)").unwrap(),
        "0"
    );
    assert_eq!(s.evaluate("(string-len (text 26))").unwrap(), "67108864");
}

/// A result cut short by the limit is not kept: the name means what it did.
#[test]
fn an_evaluation_past_the_limit_defines_nothing() {
    let mut s = session();
    for source in [
        "(define precious (list->vector (string->bytes (text 26))))",
        "(define precious (ok (tree 40)))",
        "(define precious (equal? (tree 50) (tree 50)))",
    ] {
        let answer = s.evaluate(source).unwrap();
        assert!(
            answer.starts_with("error: evaluation "),
            "{source}: {answer}"
        );
        assert_eq!(s.evaluate("precious").unwrap(), "42", "{source}");
    }
}
