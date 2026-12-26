// Nested and compound ellipses in the compiler's `syntax-rules` (and the captures
// `syntax-case` shares with it). Macros expand before either back-end runs, so these
// use the evaluator; `wisp/interpreter/syntax-rules.wisp` follows the same rules.

use granite::compiler::{Value, eval_source};

/// Sums its arguments, so a test can see every element an ellipsis produced.
const SUM: &str = "(define-syntax sum (syntax-rules ()
  ((_) (i32.const 0))
  ((_ x rest ...) (i32.add x (sum rest ...)))))";

/// Folds its arguments as decimal digits, so a test can see their order too.
const DIGITS: &str = "(define-syntax digits (syntax-rules ()
  ((_ acc) acc)
  ((_ acc x rest ...) (digits (i32.add (i32.mul acc 10) x) rest ...))))";

fn program(macros: &str, body: &str) -> String {
    format!("{SUM}\n{DIGITS}\n{macros}\n(export (fn test-func () s32 {body}))")
}

fn check(macros: &str, cases: &[(&str, i64)]) {
    for (body, expected) in cases {
        let value = eval(&program(macros, body)).unwrap_or_else(|e| panic!("{body}: {e}"));
        assert_eq!(value, Value::Int(*expected), "{body}");
    }
}

fn eval(src: &str) -> Result<Value, String> {
    eval_source(src).map_err(|e| format!("{e:#}"))
}

/// The message of an expansion that can't be done, which the expander panics with.
fn expansion_panic(macros: &str, body: &str) -> String {
    let src = program(macros, body);
    let payload =
        std::panic::catch_unwind(|| eval(&src)).expect_err("expected the expansion to fail");
    payload
        .downcast_ref::<String>()
        .cloned()
        .unwrap_or_else(|| payload.downcast_ref::<&str>().unwrap().to_string())
}

#[test]
fn compound_repetition_keeps_every_capture() {
    check(
        "(define-syntax names (syntax-rules () ((_ (a b) ...) (digits 0 a ... b ...))))
         (define-syntax pairs (syntax-rules () ((_ (a b) ...) (sum (i32.mul a b) ...))))",
        &[
            ("(names (1 2) (3 4) (5 6))", 135246),
            ("(names (1 2))", 12),
            ("(names)", 0),
            ("(pairs (2 3) (4 5))", 26),
            ("(pairs)", 0),
        ],
    );
}

#[test]
fn let_star() {
    check(
        "(define-syntax my-let* (syntax-rules ()
           ((_ () body) body)
           ((_ ((name val) more ...) body)
            (let (name val) (my-let* (more ...) body)))))
         (define-syntax my-let-pairs (syntax-rules ()
           ((_ () body) body)
           ((_ ((n v) (n2 v2) ...) body)
            (let (n v) (my-let-pairs ((n2 v2) ...) body)))))",
        &[
            ("(my-let* ((a 1) (b (i32.add a 1))) (i32.add a b))", 3),
            (
                "(my-let-pairs ((a 1) (b (i32.add a 1)) (c (i32.add b 10))) (digits 0 a b c))",
                132,
            ),
            ("(my-let-pairs () 7)", 7),
        ],
    );
}

#[test]
fn cond_with_bodies() {
    check(
        "(define-syntax my-begin (syntax-rules ()
           ((_ e) e)
           ((_ e1 e2 ...) (let (_ e1) (my-begin e2 ...)))))
         (define-syntax my-cond (syntax-rules (else)
           ((_ (else e ...)) (my-begin e ...))
           ((_ (test e ...) (test2 e2 ...) ...)
            (if test (my-begin e ...) (my-cond (test2 e2 ...) ...)))))",
        &[
            ("(my-cond (0 1) (1 5 2) (else 3))", 2),
            ("(my-cond (0 1) (0 2) (else 9 8 3))", 3),
            ("(my-cond (1 4 1) (0 2) (else 3))", 1),
        ],
    );
}

#[test]
fn nested_ellipses_keep_their_groups() {
    check(
        "(define-syntax rows (syntax-rules ()
           ((_ (x ...) ...) (digits 0 (sum x ...) ...))))
         (define-syntax keyed (syntax-rules ()
           ((_ (k v ...) ...) (sum (sum (i32.mul k v) ...) ...))))
         (define-syntax cubes (syntax-rules ()
           ((_ ((x ...) ...) ...) (digits 0 (digits 0 (sum x ...) ...) ...))))
         (define-syntax ends (syntax-rules ()
           ((_ (first mid ... last) ...) (digits 0 first ... last ... (sum mid ...) ...))))",
        &[
            ("(rows (1 2) () (4) (1 1 1))", 3043),
            ("(rows)", 0),
            ("(rows ())", 0),
            // `k` is captured once per group and repeats for each `v` in it.
            ("(keyed (2 1 2 3) (10) (3 5))", 27),
            ("(cubes ((1 2) (3)) () ((4)))", 3304),
            ("(ends (1 2 3 4) (5 6))", 154650),
        ],
    );
}

#[test]
fn mismatched_lengths_are_an_error() {
    let zip = "(define-syntax zip (syntax-rules ()
      ((_ (a ...) (b ...)) (sum (i32.mul a b) ...))))";
    check(zip, &[("(zip (1 2) (3 4))", 11), ("(zip () ())", 0)]);
    for call in ["(zip (1 2) (3))", "(zip () (3))"] {
        let message = expansion_panic(zip, call);
        assert!(
            message.contains("inconsistent ellipsis lengths"),
            "{call}: {message}"
        );
    }
}

#[test]
fn an_element_that_does_not_match_tries_the_next_rule() {
    check(
        "(define-syntax shape (syntax-rules ()
           ((_ (a b) ...) (sum a ... b ...))
           ((_ x ...) (i32.const 99))))",
        &[("(shape (1 2) (3 4))", 10), ("(shape (1 2) (3))", 99)],
    );
}

#[test]
fn a_template_with_the_wrong_ellipses_is_rejected() {
    for (rule, call) in [
        ("((_ x ...) x)", "(bad 1 2)"),
        ("((_ (x ...) ...) (sum x ...))", "(bad (1) (2))"),
        ("((_ x) (sum x ...))", "(bad 1)"),
    ] {
        let src = program(
            &format!("(define-syntax bad (syntax-rules () {rule}))"),
            call,
        );
        assert!(eval(&src).is_err(), "{rule} was accepted");
    }
}

#[test]
fn syntax_case_splices_compound_captures() {
    check(
        "(define-syntax firsts (syntax-case-lambda (stx)
           ((_ (a b) ...) #`(digits 0 #,@a #,@b))))",
        &[("(firsts (1 2) (3 4))", 1324), ("(firsts)", 0)],
    );
}
