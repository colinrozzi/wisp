//! `wisp/interpreter/check.wisp`, the checker behind `theater-repl check`. Where a test
//! says a call nests or loops, it also runs it in a session, so the checker's idea of tail
//! position can't drift from the evaluator's.
use std::path::{Path, PathBuf};
use std::sync::OnceLock;

use wisp_compiler::interpreter::{Checker, Interpreter, InterpreterImage};

fn compile(source: &str) -> PathBuf {
    let root = Path::new(env!("CARGO_MANIFEST_DIR"));
    let name = Path::new(source).file_stem().unwrap();
    let out = root
        .join("target/wisp-check-tests")
        .join(std::process::id().to_string())
        .join(name);
    granite::compile(&root.join(source), &out, Default::default())
        .unwrap()
        .wasm
}

fn check(source: &str) -> Vec<String> {
    static CHECKER: OnceLock<Checker> = OnceLock::new();
    CHECKER
        .get_or_init(|| {
            let wasm = compile("../interpreter/check.wisp");
            Checker::from_wasm(&std::fs::read(wasm).unwrap()).unwrap()
        })
        .check(source)
        .unwrap()
}

fn session() -> Interpreter {
    static IMAGE: OnceLock<InterpreterImage> = OnceLock::new();
    IMAGE
        .get_or_init(|| InterpreterImage::load(compile("../interpreter/evaluator.wisp")).unwrap())
        .session()
        .unwrap()
}

/// Whether (NAME 5000) hits a nesting guard (the evaluator's, or quasiquote's at 128) once `source` is defined.
fn nests(source: &str, name: &str) -> bool {
    let mut s = session();
    let defined = s.evaluate(source).unwrap();
    assert!(!defined.starts_with("error"), "{source}: {defined}");
    let out = s.evaluate(&format!("({name} 5000)")).unwrap();
    let failed = out.contains(" nesting limit");
    assert!(failed || !out.starts_with("error"), "{source}: {out}");
    failed
}

#[test]
fn unbalanced_files_are_errors_placed_by_the_reader() {
    assert_eq!(check(""), [""; 0]);
    assert_eq!(check("; only a comment )\n\")\""), [""; 0]);
    assert_eq!(
        check("(define a 1)\n(define b (list 1 2)\n"),
        ["error: line 2, column 1: unclosed parenthesis: the one that opens here is never closed"]
    );
    assert_eq!(
        check("(define a 1))\n"),
        ["error: line 1, column 13: unexpected closing parenthesis"]
    );
    // what only the real reader knows: escapes, strings, its nesting limit
    for (source, why) in [
        ("(define a \"\\q\")", "unknown string escape"),
        ("(define a \"b)", "unterminated string"),
        ("(define a #\"b\")", "unterminated raw string"),
        (&"(".repeat(70), "reader nesting limit"),
    ] {
        let found = check(source);
        assert_eq!(found.len(), 1, "{found:?}");
        assert!(found[0].contains(why), "{found:?}");
    }
}

#[test]
fn raw_strings_are_read_and_calls_after_them_placed() {
    let source = "(define page #\"<p class=\"a\">)\n\\\"#)\n";
    assert_eq!(check(source), [""; 0]);
    let source = "(define (f n)\n  (list ##\"(\"#\n\"## (f n)))";
    let found = check(source);
    assert_eq!(found.len(), 1, "{found:?}");
    assert!(
        found[0].starts_with("warning: line 3, column 5: f calls itself"),
        "{found:?}"
    );
}

/// Two branches each add an `if` to one chain and a `)` to its closing line. Git merges
/// them without a conflict, one `)` short.
#[test]
fn a_clean_git_merge_that_lost_a_parenthesis_is_an_error() {
    let file = |arms: &str, close: &str| {
        format!("(define f (lambda (x)\n  (if (= x 1) \"one\"\n{arms}    \"\"{close}\n")
    };
    let two = "  (if (= x 2) \"two\"\n";
    let five = "  (if (= x 5) \"five\"\n";
    assert!(check(&file(two, "))))")).is_empty());
    assert!(check(&file(five, "))))")).is_empty());
    let merged = check(&file(&format!("{two}{five}"), "))))"));
    assert_eq!(merged.len(), 1);
    assert!(merged[0].starts_with("error: line 1, column 1: unclosed parenthesis"));
}

#[test]
fn calls_that_nest_are_warned_about_and_loops_are_not() {
    // (body of f, whether each call nests): n counts down to 0
    for (body, expected) in [
        ("(if (= n 0) 0 (f (- n 1)))", false),
        ("(if (= n 0) 0 (+ 1 (f (- n 1))))", true),
        ("(if (= n 0) 0 (if (= 0 (f (- n 1))) 0 0))", true),
        ("(cond ((= n 0) 0) (else 1 (f (- n 1))))", false),
        ("(cond ((= n 0) 0) ((= 1 (f (- n 1))) 0) (else 0))", true),
        ("(cond ((= n 0) 0) (else (f (- n 1)) 0))", true),
        ("(or (= n 0) (f (- n 1)))", false),
        ("(and (> n 0) (f (- n 1)))", false),
        ("(or (= n 0) (f (- n 1)) 1)", true),
        ("(begin 1 (if (= n 0) 0 (f (- n 1))))", false),
        ("(if (= n 0) 0 (begin (f (- n 1)) 0))", true),
        ("(let (m (- n 1)) 1 (if (= n 0) 0 (f m)))", false),
        ("(if (= n 0) 0 (let (m (f (- n 1))) m))", true),
        ("(if (= n 0) 0 (let (m : s32 (f (- n 1))) m))", true),
        ("(let ((m (- n 1)) (k 0)) (if (= n k) 0 (f m)))", false),
        ("(if (= n 0) 0 (let ((k 1) (m (f (- n 1)))) m))", true),
        (
            "(match (some n) ((some m) (if (= m 0) 0 (f (- m 1)))) ((none) 0))",
            false,
        ),
        (
            "(if (= n 0) (some 0) (match (f (- n 1)) ((some m) (some m)) ((none) (none))))",
            true,
        ),
        ("(if (= n 0) 0 ((lambda (m) (f m)) (- n 1)))", false),
        ("(if (= n 0) 0 ((f (- n 1)) : s32))", true),
        ("(if (= n 0) '() `(1 ,(f (- n 1))))", true),
        ("(if (= n 0) 0 (car '(1 (+ 1 (f 2)))))", false),
        ("(if (= n 0) 0 (car `(1 (f 2) `(f ,(f 3)))))", false),
        ("(let (f (lambda (x) x)) (+ 1 (f n)))", false),
        // a name bound in a nested pattern hides f, as one in a flat pattern does
        (
            "(match (some (some (lambda (x) x))) ((some (some f)) (+ 1 (f n))) ((none) 0))",
            false,
        ),
        (
            "(begin (match (some (some n)) ((some (some m)) (if (= m 0) 0 (+ 1 (f (- m 1))))) ((none) 0)))",
            true,
        ),
    ] {
        for source in [
            format!("(define f (lambda (n) {body}))"),
            format!("(define (f n) {body})"),
        ] {
            let found = check(&source);
            assert_eq!(!found.is_empty(), expected, "{source}: {found:?}");
            assert_eq!(nests(&source, "f"), expected, "{source}");
        }
    }
}

#[test]
fn a_warning_names_the_call_and_its_place() {
    for body in [
        "(if (= n 0) 0 (f (- n 1)))",
        "(lambda (f) 1)",
        "(let (f 1) n)",
        "(+ 1 (f n))",
    ] {
        let program = format!("(define (f n) (let (x) {body}))");
        assert_eq!(
            check(&program),
            ["warning: line 1, column 15: invalid let binding or unsupported type"],
            "{program}"
        );
    }
    for group in [
        "(x (f n))",
        "((x (f n)))",
        "(x : s32 (f n))",
        "((y n) (x : s32 (f n)))",
    ] {
        let program = format!("(define (f n) (let {group} x))");
        let column = program.find("(f n))").unwrap() + 1;
        let warnings = check(&program);
        assert_eq!(warnings.len(), 1, "{program}");
        assert!(
            warnings[0].contains(&format!("line 1, column {column}:")),
            "{warnings:?}"
        );
    }
    let source = "(module m (provide sum)\n  ; add up\n  (define sum (lambda (xs)\n    (if (null? xs) 0\n      (+ (car xs) (sum (cdr xs)))))))\n";
    assert_eq!(
        check(source),
        [
            "warning: line 5, column 19: sum calls itself outside tail position; this fails past 4096 nested levels"
        ]
    );
}

/// apply-typed checks the result after the body returns, so an fn's tail call nests too.
#[test]
fn every_self_call_of_an_fn_nests() {
    let source = "(fn f ((n s32)) s32 (if (= n 0) 0 (f (- n 1))))";
    assert!(nests(source, "f"));
    for source in [source.to_string(), format!("(export {source})")] {
        let found = check(&source);
        assert_eq!(found.len(), 1, "{found:?}");
        assert!(found[0].contains("f is an fn"), "{found:?}");
    }
}

#[test]
fn functions_that_call_each_other_nest_unless_both_calls_are_tail() {
    let loops =
        "(define (f n) (if (= n 0) 0 (g (- n 1)))) (define (g n) (if (= n 0) 0 (f (- n 1))))";
    assert!(check(loops).is_empty());
    assert!(!nests(loops, "f"));
    let nested = "(define (f n) (if (= n 0) 0 (g n)))\n(define (g n) (+ 1 (f (- n 1))))";
    assert!(nests(nested, "f"));
    assert_eq!(
        check(nested),
        [
            "warning: line 2, column 20: g calls f outside tail position, and f calls g; this fails past 4096 nested levels"
        ]
    );
    // g doesn't call back, so nothing repeats
    assert!(check("(define (f n) (+ 1 (g n))) (define (g n) n)").is_empty());
}

/// Odd shapes the reader accepts must not trap the checker.
#[test]
fn malformed_forms_warn_without_inventing_recursive_edges() {
    let odd = "() (define) (define ()) (define () 1) (define (f)) (define f (lambda)) (define f (lambda x)) \
        (fn) (fn f) (fn f ()) (fn (a) b (c)) (define (g) (if) (let) (let x) (let () 1) (let (x)) (let ((x))) \
        (cond) (cond ()) (cond x) (match) (match 1 () x (() 1)) (lambda) (quote) (quasiquote) `,1 ,@x #'x #,@y ((h) 1)) \
        (module) (export) (defmacro) (define-syntax) 'x `(a ,@(g))";
    let diagnostics = check(odd);
    assert!(
        diagnostics
            .iter()
            .all(|d| d.starts_with("warning: ") && !d.contains("calls itself")),
        "{diagnostics:?}"
    );
}

/// A macro's use is passed over: only its expansion says what is tail.
#[test]
fn uses_of_a_files_own_macros_are_passed_over() {
    let source =
        "(defmacro unless (c body) `(if ,c 0 ,body)) (define (f n) (unless (= n 0) (f (- n 1))))";
    assert!(!nests(source, "f"));
    assert!(check(source).is_empty());
    for (name, args) in [
        ("let", "(x (f 1)) n"),
        ("if", "(f 1) n n"),
        ("begin", "(f 1) n"),
        ("match", "(f 1) (_ n)"),
        ("lambda", "(x) (+ 1 (f 1))"),
    ] {
        let code = format!(
            "(define-syntax {name} (syntax-rules () ((_ x ...) 1)))
             (define (f n) ({name} {args}))"
        );
        assert!(check(&code).is_empty(), "{code}");
    }
    // a module's own too
    let source = format!("(module m (provide f) {source})");
    assert!(check(&source).is_empty(), "{:?}", check(&source));
}

#[test]
fn the_standard_library_has_no_errors() {
    let std = Path::new(env!("CARGO_MANIFEST_DIR")).join("../std");
    for entry in std::fs::read_dir(std).unwrap() {
        let path = entry.unwrap().path();
        let found = check(&std::fs::read_to_string(&path).unwrap());
        assert!(
            !found.iter().any(|f| f.starts_with("error")),
            "{}: {found:?}",
            path.display()
        );
    }
}

/// `theater-repl check` finds a form's parts by reading its text again, and the reader
/// adds a where clause that isn't in the text.
#[test]
fn check_places_calls_after_type_parameters() {
    for (angles, lists) in [
        (
            "(fn f<T> ((xs list<T>)) s32\n  (+ 1 (f xs)))",
            "(fn f ((xs (list T))) s32 (where T)\n  (+ 1 (f xs)))",
        ),
        (
            "(fn f<T U> ((g : fn<T -> U>) (x : result<list<T> U>)) : s32\n  (where Convert<T U>)\n  (+ 1 (f g x)))",
            "(fn f ((g : (-> T U)) (x : (result (list T) U))) : s32\n  (where (Convert T U))\n  (+ 1 (f g x)))",
        ),
        (
            "(fn f<T U V> ((x T)) s32\n  (where Convert<T U>)\n  (+ 1 (f x)))",
            "(fn f ((x T)) s32\n  (where V (Convert T U))\n  (+ 1 (f x)))",
        ),
        (
            "(define (f x) (match x\n  (y (+ 1 (f (g result<a list<b> c>))))))",
            "(define (f x) (match x\n  (y (+ 1 (f (g (result a (list b) c)))))))",
        ),
    ] {
        let found = check(angles);
        assert!(found[0].contains("f calls itself"), "{angles}: {found:?}");
        assert_eq!(found, check(lists), "{angles}");
    }
}

#[test]
fn a_parameter_call_is_not_a_recursive_edge_to_another_definition() {
    assert!(check("(define (f g) (+ 1 (g 0))) (define (g n) (f n))").is_empty());
    assert!(check("(fn f ((g s32)) s32 (g 0)) (define (g n) (f n))").is_empty());
}
